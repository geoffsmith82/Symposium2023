unit uWebSocketClient.Apple;

// The WebSocket client of macOS (10.15 and later) and iOS (13 and later)
//   https://developer.apple.com/documentation/foundation/urlsessionwebsockettask
// It is declared here because the units that come with Delphi have it for iOS
// only, and not in every version.

interface

{$IFDEF MACOS}

uses
  System.SysUtils,
  System.Classes,
  uWebSocketClient;

type
  TAppleWebSocketClient = class(TWebSocketClient)
  private
    FLink: TObject;
  protected
    procedure DoOpen(const AURL: string); override;
    procedure DoSend(const AData: TBytes; AText: Boolean); override;
    procedure DoClose; override;
  public
    destructor Destroy; override;
  end;

{$ENDIF}

implementation

{$IFDEF MACOS}

uses
  System.SyncObjs,
  Macapi.ObjectiveC,
  Macapi.ObjCRuntime,
  Macapi.Helpers,
{$IFDEF IOS}
  iOSapi.CocoaTypes,
  iOSapi.Foundation;
{$ELSE}
  Macapi.CocoaTypes,
  Macapi.Foundation;
{$ENDIF}

const
  MESSAGE_TEXT = 1;
  CLOSE_NORMAL = 1000;
  MAX_MESSAGE = 64 * 1024 * 1024; // an answer comes in large pieces of sound

  URL_ERROR_TIMED_OUT = -1001;
  URL_ERROR_HOST_NOT_FOUND = -1003;
  URL_ERROR_NO_CONNECTION = -1004;
  URL_ERROR_CONNECTION_LOST = -1005;
  URL_ERROR_OFFLINE = -1009;
  URL_ERROR_SECURE_FIRST = -1206; // about the encryption and the certificate
  URL_ERROR_SECURE_LAST = -1200;

type
  TSocketErrorHandler = procedure(error: NSError) of object;

  SocketMessageClass = interface(NSObjectClass)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A01}']
  end;
  NSURLSessionWebSocketMessage = interface(NSObject)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A02}']
    function initWithData(data: NSData): Pointer; cdecl;
    function initWithString(&string: NSString): Pointer; cdecl;
    function &type: NSInteger; cdecl;
    function data: NSData; cdecl;
    function &string: NSString; cdecl;
  end;
  TSocketMessage = class(TOCGenericImport<SocketMessageClass, NSURLSessionWebSocketMessage>) end;

  TSocketMessageHandler = procedure(message: NSURLSessionWebSocketMessage; error: NSError) of object;

  SocketTaskClass = interface(NSObjectClass)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A03}']
  end;
  NSURLSessionWebSocketTask = interface(NSObject)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A04}']
    procedure resume; cdecl;
    function response: NSURLResponse; cdecl;
    procedure setMaximumMessageSize(maximumMessageSize: NSInteger); cdecl;
    procedure cancelWithCloseCode(closeCode: NSInteger; reason: NSData); cdecl;
    procedure receiveMessageWithCompletionHandler(completionHandler: TSocketMessageHandler); cdecl;
    procedure sendMessage(message: NSURLSessionWebSocketMessage; completionHandler: TSocketErrorHandler); cdecl;
  end;
  TSocketTask = class(TOCGenericImport<SocketTaskClass, NSURLSessionWebSocketTask>) end;

  SocketConfigurationClass = interface(NSObjectClass)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A05}']
    {class} function ephemeralSessionConfiguration: Pointer; cdecl;
  end;
  NSURLSessionConfiguration = interface(NSObject)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A06}']
  end;
  TSocketConfiguration = class(TOCGenericImport<SocketConfigurationClass, NSURLSessionConfiguration>) end;

  SocketSessionClass = interface(NSObjectClass)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A07}']
    [MethodName('sessionWithConfiguration:delegate:delegateQueue:')]
    {class} function sessionWithConfiguration(configuration: Pointer; delegate: Pointer; queue: Pointer): Pointer; cdecl;
  end;
  NSURLSession = interface(NSObject)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A08}']
    function webSocketTaskWithRequest(request: NSURLRequest): Pointer; cdecl;
    procedure invalidateAndCancel; cdecl;
  end;
  TSocketSession = class(TOCGenericImport<SocketSessionClass, NSURLSession>) end;

  NSURLSessionWebSocketDelegate = interface(IObjectiveC)
    ['{0D7C8C58-4C65-4C0E-8D8B-6D1C1E6F7A09}']
    [MethodName('URLSession:webSocketTask:didOpenWithProtocol:')]
    procedure DidOpen(session: Pointer; webSocketTask: Pointer; didOpenWithProtocol: Pointer); cdecl;
    [MethodName('URLSession:webSocketTask:didCloseWithCode:reason:')]
    procedure DidClose(session: Pointer; webSocketTask: Pointer; didCloseWithCode: NSInteger; reason: Pointer); cdecl;
    [MethodName('URLSession:task:didCompleteWithError:')]
    procedure DidComplete(session: Pointer; task: Pointer; didCompleteWithError: Pointer); cdecl;
    [MethodName('URLSession:task:willPerformHTTPRedirection:newRequest:completionHandler:')]
    procedure WillRedirect(session: Pointer; task: Pointer; willPerformHTTPRedirection: Pointer;
      newRequest: Pointer; completionHandler: Pointer); cdecl;
    [MethodName('URLSession:didBecomeInvalidWithError:')]
    procedure DidBecomeInvalid(session: Pointer; didBecomeInvalidWithError: Pointer); cdecl;
  end;

  // What the system calls, in its own threads. It is apart from the client so
  // that it can outlive it when the system is slow to let go.
  TAppleLink = class(TOCLocal, NSURLSessionWebSocketDelegate)
  private
    FOwner: TAppleWebSocketClient; // nil once it is being freed
    FLock: TCriticalSection;
    FLetGo: TEvent;
    FSession: NSURLSession;
    FTask: NSURLSessionWebSocketTask;
    FOpened: Boolean;
    procedure ReceiveNext;
    procedure MessageReceived(message: NSURLSessionWebSocketMessage; error: NSError);
    procedure Sent(error: NSError);
  public
    constructor Create(AOwner: TAppleWebSocketClient);
    destructor Destroy; override;
    procedure Open(const AURL: string; AHeaders: TStrings);
    // False when the system has not let go of this yet: then it must stay
    function Release: Boolean;
    // The names are needed here as well: it is this class that the system sees
    [MethodName('URLSession:webSocketTask:didOpenWithProtocol:')]
    procedure DidOpen(session: Pointer; webSocketTask: Pointer; didOpenWithProtocol: Pointer); cdecl;
    [MethodName('URLSession:webSocketTask:didCloseWithCode:reason:')]
    procedure DidClose(session: Pointer; webSocketTask: Pointer; didCloseWithCode: NSInteger; reason: Pointer); cdecl;
    [MethodName('URLSession:task:didCompleteWithError:')]
    procedure DidComplete(session: Pointer; task: Pointer; didCompleteWithError: Pointer); cdecl;
    [MethodName('URLSession:task:willPerformHTTPRedirection:newRequest:completionHandler:')]
    procedure WillRedirect(session: Pointer; task: Pointer; willPerformHTTPRedirection: Pointer;
      newRequest: Pointer; completionHandler: Pointer); cdecl;
    [MethodName('URLSession:didBecomeInvalidWithError:')]
    procedure DidBecomeInvalid(session: Pointer; didBecomeInvalidWithError: Pointer); cdecl;
  end;

function BytesOfData(const AData: NSData): TBytes;
begin
  Result := nil;
  if (AData = nil) or (AData.length = 0) then
    Exit;
  SetLength(Result, AData.length);
  Move(AData.bytes^, Result[0], Length(Result));
end;

function DataOfBytes(const ABytes: TBytes): NSData;
begin
  Result := TNSData.Wrap(TNSData.OCClass.dataWithBytes(Pointer(ABytes), Length(ABytes)));
end;

{ TAppleLink }

constructor TAppleLink.Create(AOwner: TAppleWebSocketClient);
begin
  inherited Create;
  FOwner := AOwner;
  FLock := TCriticalSection.Create;
  FLetGo := TEvent.Create(nil, True, False, '');
end;

destructor TAppleLink.Destroy;
begin
  if FTask <> nil then
    FTask.release;
  if FSession <> nil then
    FSession.release;
  FLetGo.Free;
  FLock.Free;
  inherited;
end;

procedure TAppleLink.Open(const AURL: string; AHeaders: TStrings);
var
  LURL: NSURL;
  LRequest: NSMutableURLRequest;
  LHeader: string;
  LColon: Integer;
  LPool: NSAutoreleasePool;
begin
  LPool := TNSAutoreleasePool.Create;
  try
    LURL := TNSURL.Wrap(TNSURL.OCClass.URLWithString(StrToNSStr(AURL)));
    if LURL = nil then
    begin
      FOwner.NoteRefused(0, 'its address is not valid', '');
      FLetGo.SetEvent;
      Exit;
    end;
    LRequest := TNSMutableURLRequest.Wrap(TNSMutableURLRequest.OCClass.requestWithURL(LURL));
    // A conversation can be quiet for a long time
    LRequest.setTimeoutInterval(24 * 60 * 60);
    for LHeader in AHeaders do
    begin
      LColon := LHeader.IndexOf(':');
      if LColon > 0 then
        LRequest.setValue(StrToNSStr(LHeader.Substring(LColon + 1).Trim), StrToNSStr(LHeader.Substring(0, LColon)));
    end;
    FSession := TSocketSession.Wrap(TSocketSession.OCClass.sessionWithConfiguration(
      TSocketConfiguration.OCClass.ephemeralSessionConfiguration, GetObjectID, nil));
    FSession.retain;
    FTask := TSocketTask.Wrap(FSession.webSocketTaskWithRequest(LRequest));
    FTask.retain;
    FTask.setMaximumMessageSize(MAX_MESSAGE);
    FTask.resume;
  finally
    LPool.release;
  end;
end;

function TAppleLink.Release: Boolean;
begin
  FLock.Enter;
  try
    FOwner := nil;
  finally
    FLock.Leave;
  end;
  if FSession <> nil then
    FSession.invalidateAndCancel;
  Result := FLetGo.WaitFor(3000) = wrSignaled;
end;

procedure TAppleLink.ReceiveNext;
begin
  FTask.receiveMessageWithCompletionHandler(MessageReceived);
end;

procedure TAppleLink.MessageReceived(message: NSURLSessionWebSocketMessage; error: NSError);
var
  LText: Boolean;
  LBytes: TBytes;
begin
  if (error <> nil) or (message = nil) then
    Exit; // DidClose or DidComplete tells
  LText := message.&type = MESSAGE_TEXT;
  if LText then
    LBytes := TEncoding.UTF8.GetBytes(NSStrToStr(message.&string))
  else
    LBytes := BytesOfData(message.data);
  FLock.Enter;
  try
    if FOwner = nil then
      Exit;
    FOwner.NoteMessage(LBytes, LText);
  finally
    FLock.Leave;
  end;
  ReceiveNext;
end;

procedure TAppleLink.Sent(error: NSError);
begin
  // DidComplete tells when the connection is of no more use
end;

procedure TAppleLink.DidOpen(session, webSocketTask, didOpenWithProtocol: Pointer);
begin
  FLock.Enter;
  try
    FOpened := True;
    if FOwner = nil then
      Exit;
    FOwner.NoteOpened;
  finally
    FLock.Leave;
  end;
  ReceiveNext;
end;

procedure TAppleLink.DidClose(session, webSocketTask: Pointer; didCloseWithCode: NSInteger; reason: Pointer);
var
  LReason: string;
begin
  LReason := '';
  if reason <> nil then
    LReason := TEncoding.UTF8.GetString(BytesOfData(TNSData.Wrap(reason)));
  FLock.Enter;
  try
    if FOwner <> nil then
      FOwner.NoteClosed(didCloseWithCode, LReason);
  finally
    FLock.Leave;
  end;
end;

procedure TAppleLink.DidComplete(session, task, didCompleteWithError: Pointer);
var
  LError: NSError;
  LReason: string;
  LStatus, LCode: Integer;
  LResponse: NSURLResponse;
begin
  LStatus := 0;
  LReason := 'the connection was broken off';
  if not FOpened then
  begin
    LResponse := FTask.response;
    if LResponse <> nil then
      LStatus := TNSHTTPURLResponse.Wrap(NSObjectToID(LResponse)).statusCode;
    if LStatus <> 0 then
      LReason := Trim(Format('%d %s', [LStatus,
        NSStrToStr(TNSHTTPURLResponse.OCClass.localizedStringForStatusCode(LStatus))]))
    else if didCompleteWithError <> nil then
    begin
      LError := TNSError.Wrap(didCompleteWithError);
      LCode := LError.code;
      case LCode of
        URL_ERROR_TIMED_OUT: LReason := 'there was no answer in time';
        URL_ERROR_HOST_NOT_FOUND, URL_ERROR_OFFLINE:
          LReason := 'its address was not found. Is there an internet connection?';
        URL_ERROR_NO_CONNECTION: LReason := 'no connection could be made';
        URL_ERROR_CONNECTION_LOST: ;
        URL_ERROR_SECURE_FIRST..URL_ERROR_SECURE_LAST: LReason := NO_SECURE_CONNECTION;
      else
        LReason := NSStrToStr(LError.localizedDescription);
      end;
    end;
  end;
  FLock.Enter;
  try
    if FOwner = nil then
      Exit;
    if FOpened then
      FOwner.NoteClosed(0, '') // of no account after DidClose
    else
      FOwner.NoteRefused(LStatus, LReason, '');
  finally
    FLock.Leave;
  end;
end;

// The API key must not go to another address
procedure TAppleLink.WillRedirect(session, task, willPerformHTTPRedirection, newRequest, completionHandler: Pointer);
var
  LAnswer: procedure(ARequest: Pointer); cdecl;
begin
  @LAnswer := imp_implementationWithBlock(completionHandler);
  LAnswer(nil);
  imp_removeBlock(@LAnswer);
end;

procedure TAppleLink.DidBecomeInvalid(session, didBecomeInvalidWithError: Pointer);
begin
  FLetGo.SetEvent;
end;

{ TAppleWebSocketClient }

destructor TAppleWebSocketClient.Destroy;
begin
  if Assigned(FLink) and TAppleLink(FLink).Release then
    FLink.Free;
  inherited;
end;

procedure TAppleWebSocketClient.DoOpen(const AURL: string);
begin
  if Assigned(FLink) then
    raise EWebSocketClient.Create('This connection has been used already');
  FLink := TAppleLink.Create(Self);
  TAppleLink(FLink).Open(AURL, Headers);
end;

procedure TAppleWebSocketClient.DoSend(const AData: TBytes; AText: Boolean);
var
  LMessage: NSURLSessionWebSocketMessage;
  LPool: NSAutoreleasePool;
begin
  // This thread has none of its own
  LPool := TNSAutoreleasePool.Create;
  try
    if AText then
      LMessage := TSocketMessage.Wrap(TSocketMessage.Alloc.initWithString(
        StrToNSStr(TEncoding.UTF8.GetString(AData))))
    else
      LMessage := TSocketMessage.Wrap(TSocketMessage.Alloc.initWithData(DataOfBytes(AData)));
    TAppleLink(FLink).FTask.sendMessage(LMessage, TAppleLink(FLink).Sent);
    LMessage.release;
  finally
    LPool.release;
  end;
end;

procedure TAppleWebSocketClient.DoClose;
begin
  TAppleLink(FLink).FTask.cancelWithCloseCode(CLOSE_NORMAL, nil);
end;

{$ENDIF}

end.
