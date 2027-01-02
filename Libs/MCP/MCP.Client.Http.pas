unit MCP.Client.Http;

// The connection to an MCP server at a web address ("Streamable HTTP"). Each
// message is a request of its own, and the server answers it with JSON or with
// a stream of events. Works on every platform.
//
// Not supported: signing in through a browser (OAuth), and the connection with
// two addresses of revision 2024-11-05 ("HTTP+SSE"), which has been withdrawn.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  System.Net.URLClient,
  System.Net.HttpClient,
  MCP.Client,
  MCP.Client.OAuth;

type
  TMCPHttpTransport = class(TMCPTransport)
  private type
    ISignal = interface
      function Wait(AMilliseconds: Cardinal): Boolean;
      procedure Give;
    end;

    TSignal = class(TInterfacedObject, ISignal)
    private
      FEvent: TEvent;
    public
      constructor Create;
      destructor Destroy; override;
      function Wait(AMilliseconds: Cardinal): Boolean;
      procedure Give;
    end;

    // One message to the server, and what comes back for it
    TExchange = class(TThread)
    private
      FOwner: TMCPHttpTransport;
      FVerb: string;
      FMessage: string;
      FHeaders: TArray<TNetHeader>;
      FMethod: string;
      FId: string;        // '' when no answer is expected
      FSession: string;   // that it was sent with
      FStateless: Boolean;
      FBefore: ISignal;   // has to have been sent first
      FDone: ISignal;
      FRequest: IHTTPRequest; // under the owner's lock
      FCancelled: Boolean;
      FAnswered: Boolean;
      FAnsweredAt: UInt64;
      FFinished: Boolean;
      FHeld: TStringList; // messages that wait for the headers of the reply
      FToken: string;     // from the sign-in, that it was sent with
      function IsCancelled: Boolean;
      // True when it is worth sending again. Otherwise it has failed.
      function CanRenewToken: Boolean;
      procedure Work(AClient: THTTPClient);
      procedure Deliver(const AText: string);
      procedure Fail(ACode: Integer; const AReason: string);
      procedure FailWithStatus(const AResponse: IHTTPResponse; const ABody: string);
      function IsAnswer(AValue: TJSONValue): Boolean;
      procedure Pause(AMilliseconds: Integer);
    protected
      procedure Execute; override;
    public
      constructor Create(AOwner: TMCPHttpTransport);
      destructor Destroy; override;
      procedure Cancel; // may have to be repeated until it has finished
    end;

    TToolHeader = record
      Name: string;
      Path: TArray<string>; // to the argument
    end;
  private
    FURL: string;
    FHeaders, FSecretHeaders: TArray<string>;
    FAllowUnencrypted: Boolean;
    FSigner: TMCPSignIn;
    FLock: TCriticalSection;
    FExchanges: TObjectList<TExchange>;
    FIdleClients: TObjectStack<THTTPClient>;
    FCookies: TCookieManager;
    FIsOpen: Boolean;
    FSession: string;
    FVersion: string;
    FBarrier: ISignal;
    FToolHeaders: TDictionary<string, TArray<TToolHeader>>;
    function TakeClient: THTTPClient;
    procedure GiveClientBack(AClient: THTTPClient);
    procedure Tidy;
    function TryMove(const ALocation: string): Boolean;
    function OwnHeaders: TArray<TNetHeader>;
    procedure AddToolHeaders(const AMessage: TJSONObject; var AHeaders: TArray<TNetHeader>);
    procedure CancelRequest(const AId: string);
  public
    // AHeaders and ASecretHeaders are sent with each request, as Name=value.
    // The secret ones are refused for an address that is not encrypted, unless
    // it is on this computer. With ASigner, which it then owns, the user can
    // sign in through the browser when the server wants that.
    constructor Create(const AURL: string; const AHeaders: TArray<string> = nil;
      const ASecretHeaders: TArray<string> = nil; ASigner: TMCPSignIn = nil);
    destructor Destroy; override;
    procedure Open; override;
    procedure Close; override;
    procedure Send(const AMessage: string); override;
    procedure UseVersion(const AVersion: string); override;
    procedure ForgetSession; override;
    function AcceptTool(const ATool: TMCPTool; out AReason: string): Boolean; override;
    function AlwaysAnswers: Boolean; override;
    procedure SignIn(const AStop: TFunc<Boolean>); override;
    property Signer: TMCPSignIn read FSigner;
    // Sends secrets even when everyone on the way can read them
    property AllowUnencrypted: Boolean read FAllowUnencrypted write FAllowUnencrypted;
    // May change when the server points to another path
    property URL: string read FURL;
  end;

// The value as it has to be in a header: plain, or as =?base64?...?=
function EncodeHeaderValue(const AValue: string): string;

implementation

uses
  {$IFDEF LINUX}
  System.Rtti,
  System.Curl,
  {$ENDIF}
  System.Math,
  System.NetEncoding,
  MCP.OAuth.Common;

const
  STATELESS_VERSION = '2026-07-28';
  META_VERSION = 'io.modelcontextprotocol/protocolVersion';
  CONNECT_TIMEOUT = 20000;
  // The time limit of a request is up to the client
  SILENCE_TIMEOUT = 24 * 60 * 60 * 1000;
  // A server should end the stream after its answer. One that does not is cut
  // off after this long.
  LINGER = 5000;
  END_SESSION_WAIT = 2000;
  MAX_MOVES = 5;
  MAX_RESUMES = 5;
  DEFAULT_RESUME_WAIT = 1000;
  MAX_RESUME_WAIT = 30000;

type
  TOnText = reference to procedure(const AText: string);

  // Takes the body of a reply as it comes in
  TReplyStream = class(TStream)
  private type
    TKind = (rkUnknown, rkWhole, rkEvents);
  private
    FKind: TKind;
    FWhole: TBytesStream; // all of it, or the start of a stream
    FLine: TBytesStream;
    FAfterCR: Boolean;
    FData: string;
    FHasData: Boolean;
    FEventId: string;
    FOnData: TOnText;
    procedure AddByte(AByte: Byte);
    procedure EndLine;
  public
    LastEventId: string;
    RetryWait: Integer; // that the server asks for, or -1
    EventCount: Integer;
    constructor Create(const AOnData: TOnText);
    destructor Destroy; override;
    procedure Reset;
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    procedure SetSize(const NewSize: Int64); override;
    function Text: string;
    function IsWhole: Boolean;
  end;

function IsPlain(const AValue: string): Boolean;
var
  LChar: Char;
begin
  for LChar in AValue do
    if not ((LChar >= ' ') and (LChar <= '~')) then
      Exit(False);
  Result := True;
end;

function EncodeHeaderValue(const AValue: string): string;
begin
  if (AValue <> '') and IsPlain(AValue) and (AValue = AValue.Trim) and
    not (AValue.StartsWith('=?base64?') and AValue.EndsWith('?=')) then
    Result := AValue
  else
    Result := '=?base64?' + TNetEncoding.Base64String.Encode(AValue) + '?=';
end;

function IsHeaderName(const AName: string): Boolean;
var
  LChar: Char;
begin
  for LChar in AName do
    if not CharInSet(LChar, ['a'..'z', 'A'..'Z', '0'..'9', '!', '#', '$', '%', '&', '''', '*', '+', '-', '.',
      '^', '_', '`', '|', '~']) then
      Exit(False);
  Result := AName <> '';
end;

procedure AddHeader(var AHeaders: TArray<TNetHeader>; const AName, AValue: string);
begin
  AHeaders := AHeaders + [TNetHeader.Create(AName, AValue)];
end;

// What the body of a failed reply says, short enough for a message
function Explanation(const ABody: string): string;
var
  LValue, LPart: TJSONValue;
  LName: string;
begin
  Result := '';
  LValue := TJSONObject.ParseJSONValue(ABody);
  try
    if LValue is TJSONObject then
      for LName in ['error.message', 'error_description', 'message', 'detail', 'error'] do
      begin
        LPart := LValue.FindValue(LName);
        if LPart is TJSONString then
        begin
          Result := LPart.Value;
          Break;
        end;
      end
    else if not ABody.TrimLeft.StartsWith('<') then // a web page helps nobody
      Result := ABody;
  finally
    LValue.Free;
  end;
  Result := Result.Replace(#13, ' ').Replace(#10, ' ').Trim;
  if Result.Length > 300 then
    Result := Result.Substring(0, 300) + '...';
end;

{ TReplyStream }

constructor TReplyStream.Create(const AOnData: TOnText);
begin
  inherited Create;
  FOnData := AOnData;
  FWhole := TBytesStream.Create;
  FLine := TBytesStream.Create;
  RetryWait := -1;
end;

destructor TReplyStream.Destroy;
begin
  FLine.Free;
  FWhole.Free;
  inherited;
end;

// For the next reply. What is known about the stream of events stays.
procedure TReplyStream.Reset;
begin
  FKind := rkUnknown;
  FWhole.Clear;
  FLine.Clear;
  FAfterCR := False;
  FData := '';
  FHasData := False;
  FEventId := LastEventId;
end;

function TReplyStream.Read(var Buffer; Count: Longint): Longint;
begin
  Result := 0;
end;

function TReplyStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  Result := 0;
end;

procedure TReplyStream.SetSize(const NewSize: Int64);
begin
  // Nothing to reserve
end;

function TReplyStream.Write(const Buffer; Count: Longint): Longint;
const
  ENOUGH = 4000; // of a stream, in case it turns out to be a message of failure
var
  LBytes: PByte;
  I: Integer;
begin
  Result := Count;
  LBytes := @Buffer;
  for I := 0 to Count - 1 do
  begin
    // JSON and events are told apart by how they start
    if (FKind = rkUnknown) and not (LBytes[I] in [9, 10, 13, 32, $EF, $BB, $BF]) then
      if LBytes[I] in [Ord('{'), Ord('['), Ord('<')] then
        FKind := rkWhole
      else
        FKind := rkEvents;
    if FKind = rkEvents then
      AddByte(LBytes[I]);
  end;
  if (FKind = rkWhole) or (FWhole.Size < ENOUGH) then
    FWhole.WriteBuffer(Buffer, Count);
end;

procedure TReplyStream.AddByte(AByte: Byte);
begin
  // A line ends with CR, LF or both
  if AByte = 13 then
    EndLine
  else if AByte = 10 then
  begin
    if not FAfterCR then
      EndLine;
  end
  else
    FLine.WriteBuffer(AByte, 1);
  FAfterCR := AByte = 13;
end;

procedure TReplyStream.EndLine;
var
  LLine, LField, LValue: string;
  LColon, LWait: Integer;
begin
  LLine := TEncoding.UTF8.GetString(FLine.Bytes, 0, FLine.Size);
  FLine.Clear;
  if LLine = '' then
  begin
    LValue := FData;
    FData := '';
    LastEventId := FEventId;
    if FHasData then
    begin
      FHasData := False;
      Inc(EventCount);
      if LValue.Trim <> '' then // the first may be there for its id only
        FOnData(LValue);
    end;
    Exit;
  end;
  LColon := LLine.IndexOf(':');
  if LColon = 0 then
    Exit; // a sign of life
  if LColon < 0 then
    LField := LLine
  else
  begin
    LField := LLine.Substring(0, LColon);
    LValue := LLine.Substring(LColon + 1);
    if LValue.StartsWith(' ') then
      LValue := LValue.Substring(1);
  end;
  if LField = 'data' then
  begin
    if FHasData then
      FData := FData + #10;
    FData := FData + LValue;
    FHasData := True;
  end
  else if LField = 'id' then
    FEventId := LValue
  else if (LField = 'retry') and TryStrToInt(LValue, LWait) and (LWait >= 0) then
    RetryWait := LWait;
end;

function TReplyStream.IsWhole: Boolean;
begin
  Result := FKind = rkWhole;
end;

function TReplyStream.Text: string;
var
  LStart: Integer;
  LEncoding: TEncoding;
begin
  LEncoding := TEncoding.UTF8;
  LStart := 0;
  if (FWhole.Size >= 3) and (FWhole.Bytes[0] = $EF) and (FWhole.Bytes[1] = $BB) then
    LStart := 3;
  try
    Result := LEncoding.GetString(FWhole.Bytes, LStart, FWhole.Size - LStart);
  except
    on EEncodingError do // the start of a stream may end in the middle of a character
      Result := '';
  end;
end;

{ TMCPHttpTransport.TSignal }

constructor TMCPHttpTransport.TSignal.Create;
begin
  inherited;
  FEvent := TEvent.Create(nil, True, False, '');
end;

destructor TMCPHttpTransport.TSignal.Destroy;
begin
  FEvent.Free;
  inherited;
end;

function TMCPHttpTransport.TSignal.Wait(AMilliseconds: Cardinal): Boolean;
begin
  Result := FEvent.WaitFor(AMilliseconds) = wrSignaled;
end;

procedure TMCPHttpTransport.TSignal.Give;
begin
  FEvent.SetEvent;
end;

{ TMCPHttpTransport.TExchange }

{$IFDEF LINUX}
// On Linux, IHTTPRequest.Cancel frees what the other thread is still using, and
// that thread may never return. Curl asks here instead, at least once a second,
// whether to go on.
function CurlProgress(AExchange: Pointer; A, B, C, D: curl_off_t): Integer; cdecl;
begin
  Result := Ord(TMCPHttpTransport.TExchange(AExchange).FCancelled);
end;

procedure WatchForCancel(const ARequest: IHTTPRequest; AExchange: TMCPHttpTransport.TExchange);
var
  LContext: TRttiContext;
  LField: TRttiField;
  LHandle: PCURL;
begin
  LField := LContext.GetType((ARequest as TObject).ClassType).GetField('FRequest');
  if not Assigned(LField) then
    Exit;
  LField.GetValue(ARequest as TObject).ExtractRawData(@LHandle);
  curl_easy_setopt(LHandle, CURLOPT_XFERINFOFUNCTION, @CurlProgress);
  curl_easy_setopt(LHandle, CURLOPT_PROGRESSDATA, Pointer(AExchange));
  curl_easy_setopt(LHandle, CURLOPT_NOPROGRESS, 0);
end;
{$ENDIF}

constructor TMCPHttpTransport.TExchange.Create(AOwner: TMCPHttpTransport);
begin
  inherited Create(True);
  FOwner := AOwner;
  FVerb := 'POST';
  FDone := TSignal.Create;
  FHeld := TStringList.Create;
end;

destructor TMCPHttpTransport.TExchange.Destroy;
begin
  inherited;
  FHeld.Free;
end;

function TMCPHttpTransport.TExchange.IsCancelled: Boolean;
begin
  Result := FCancelled;
end;

procedure TMCPHttpTransport.TExchange.Cancel;
var
  LRequest: IHTTPRequest;
begin
  FOwner.FLock.Enter;
  try
    FCancelled := True;
    LRequest := FRequest;
  finally
    FOwner.FLock.Leave;
  end;
  {$IFNDEF LINUX}
  if Assigned(LRequest) then
    try
      LRequest.Cancel;
    except
      // It has just ended
    end;
  {$ENDIF}
end;

procedure TMCPHttpTransport.TExchange.Execute;
var
  LClient: THTTPClient;
begin
  LClient := nil;
  try
    try
      if Assigned(FBefore) then
        while not FCancelled and not FBefore.Wait(50) do;
      if not FCancelled then
      begin
        LClient := FOwner.TakeClient;
        Work(LClient);
      end;
    except
      on E: Exception do
        if not FCancelled and not FAnswered then
          Fail(ERROR_NO_ANSWER, 'The MCP server could not be reached: ' + E.Message);
    end;
  finally
    FOwner.FLock.Enter;
    try
      FRequest := nil;
    finally
      FOwner.FLock.Leave;
    end;
    // What is left of a broken connection is not worth keeping
    if FCancelled then
      LClient.Free
    else if Assigned(LClient) then
      FOwner.GiveClientBack(LClient);
    FDone.Give;
    FFinished := True;
  end;
end;

procedure TMCPHttpTransport.TExchange.Pause(AMilliseconds: Integer);
var
  LEnd: UInt64;
begin
  LEnd := TThread.GetTickCount64 + UInt64(AMilliseconds);
  while not FCancelled and (TThread.GetTickCount64 < LEnd) do
    TThread.Sleep(20);
end;

procedure TMCPHttpTransport.TExchange.Work(AClient: THTTPClient);
var
  LReply: TReplyStream;
  LBody: TBytesStream;
  LRequest: IHTTPRequest;
  LResponse: IHTTPResponse;
  LHeader: TNetHeader;
  LMoves, LResumes, LEvents, LStatus, I: Integer;
  LResuming, LRenewed: Boolean;
  LSession: string;
begin
  LRenewed := False;
  LMoves := 0;
  LResumes := 0;
  LResuming := False;
  LBody := nil;
  LReply := TReplyStream.Create(
    procedure(const AText: string)
    begin
      Deliver(AText);
    end);
  try
    LBody := TBytesStream.Create(TEncoding.UTF8.GetBytes(FMessage));
    while not FCancelled do
    begin
      LReply.Reset;
      LEvents := LReply.EventCount;
      if Assigned(FOwner.FSigner) then
        FToken := FOwner.FSigner.Token(IsCancelled);
      if LResuming then
        LRequest := AClient.GetRequest('GET', FOwner.URL)
      else
        LRequest := AClient.GetRequest(FVerb, FOwner.URL);
      for LHeader in FHeaders do
        LRequest.SetHeaderValue(LHeader.Name, LHeader.Value);
      if FToken <> '' then
        LRequest.SetHeaderValue('Authorization', 'Bearer ' + FToken);
      if LResuming then
      begin
        LRequest.SetHeaderValue('Accept', 'text/event-stream');
        LRequest.SetHeaderValue('Last-Event-ID', LReply.LastEventId);
      end
      else if FVerb = 'POST' then
      begin
        LBody.Position := 0;
        LRequest.SourceStream := LBody;
        LRequest.SetHeaderValue('Content-Type', 'application/json');
        LRequest.SetHeaderValue('Accept', 'application/json, text/event-stream');
      end;
      FOwner.FLock.Enter;
      try
        FRequest := LRequest;
      finally
        FOwner.FLock.Leave;
      end;
      if FCancelled then
        Exit;
      {$IFDEF LINUX}
      WatchForCancel(LRequest, Self);
      {$ENDIF}

      LResponse := nil;
      LStatus := 0;
      try
        LResponse := AClient.Execute(LRequest, LReply);
        LStatus := LResponse.StatusCode; // not to be had when the connection was lost
      except
        // It may have lost a stream that can be taken up again
        on E: Exception do
          if FCancelled or FAnswered or FStateless or (LReply.LastEventId = '') then
            raise;
      end;
      if FCancelled then
        Exit;

      if LStatus > 0 then
      begin
        if (LStatus = 301) or (LStatus = 302) or (LStatus = 307) or (LStatus = 308) then
        begin
          Inc(LMoves);
          if (LMoves <= MAX_MOVES) and FOwner.TryMove(LResponse.HeaderValue['Location']) then
            Continue;
          Fail(ERROR_NO_ANSWER, Format('The MCP server has moved to %s. Use that address if you trust it.',
            [LResponse.HeaderValue['Location'].Split(['?'])[0]]));
          Exit;
        end;
        if (LStatus = 401) and not LRenewed and CanRenewToken then
        begin
          LRenewed := True;
          Continue;
        end;
        if (LStatus < 200) or (LStatus > 299) then
        begin
          FailWithStatus(LResponse, LReply.Text);
          Exit;
        end;

        // The session has to be known before anyone acts on the answer
        if FMethod = 'initialize' then
        begin
          LSession := LResponse.HeaderValue['Mcp-Session-Id'];
          FOwner.FLock.Enter;
          try
            FOwner.FSession := LSession;
          finally
            FOwner.FLock.Leave;
          end;
        end;
        FMethod := '';
        for I := 0 to FHeld.Count - 1 do
          Deliver(FHeld[I]);
        FHeld.Clear;
        if LReply.IsWhole and (FId <> '') then
          Deliver(LReply.Text);
      end;
      if (FId = '') or FAnswered then
        Exit;

      // Servers of the older revisions may end a stream early and have us come
      // back for the rest
      if FStateless or (LReply.LastEventId = '') then
        Break;
      if LReply.EventCount > LEvents then
        LResumes := 0;
      Inc(LResumes);
      if LResumes > MAX_RESUMES then
        Break;
      LResuming := True;
      if LReply.RetryWait >= 0 then
        Pause(Min(LReply.RetryWait, MAX_RESUME_WAIT))
      else
        Pause(DEFAULT_RESUME_WAIT);
    end;
    if not FCancelled then
      Fail(ERROR_NO_ANSWER, 'The MCP server ended the connection without an answer');
  finally
    LBody.Free;
    LReply.Free;
  end;
end;

function TMCPHttpTransport.TExchange.CanRenewToken: Boolean;
begin
  Result := (FToken <> '') and Assigned(FOwner.FSigner) and FOwner.FSigner.Renew(FToken, IsCancelled);
end;

function TMCPHttpTransport.TExchange.IsAnswer(AValue: TJSONValue): Boolean;
var
  LObject: TJSONObject;
begin
  if not (AValue is TJSONObject) then
    Exit(False);
  LObject := TJSONObject(AValue);
  Result := (FId <> '') and not Assigned(LObject.GetValue('method')) and
    Assigned(LObject.GetValue('id')) and (LObject.GetValue('id').Value = FId);
end;

procedure TMCPHttpTransport.TExchange.Deliver(const AText: string);
var
  LValue, LItem: TJSONValue;
  LAnswered: Boolean;
begin
  if FCancelled then
    Exit;
  if FMethod = 'initialize' then
  begin
    FHeld.Add(AText);
    Exit;
  end;
  LAnswered := False;
  LValue := TJSONObject.ParseJSONValue(AText);
  try
    LAnswered := IsAnswer(LValue);
    if LValue is TJSONArray then
      for LItem in TJSONArray(LValue) do
        LAnswered := LAnswered or IsAnswer(LItem);
  finally
    LValue.Free;
  end;
  if LAnswered then
  begin
    FAnsweredAt := TThread.GetTickCount64;
    FAnswered := True;
  end;
  FOwner.DoMessage(AText);
end;

// Only this request has failed; the next may go well
procedure TMCPHttpTransport.TExchange.Fail(ACode: Integer; const AReason: string);
var
  LAnswer: TJSONObject;
begin
  if FCancelled or FAnswered then
    Exit;
  if FId = '' then
  begin
    if FVerb = 'POST' then
      FOwner.DoLog(AReason);
    Exit;
  end;
  LAnswer := TJSONObject.Create;
  try
    LAnswer.AddPair('jsonrpc', '2.0');
    LAnswer.AddPair('id', TJSONNumber.Create(FId));
    LAnswer.AddPair('error', TJSONObject.Create
      .AddPair('code', TJSONNumber.Create(ACode)).AddPair('message', AReason));
    FAnswered := True;
    FOwner.DoMessage(LAnswer.ToJSON);
  finally
    LAnswer.Free;
  end;
end;

procedure TMCPHttpTransport.TExchange.FailWithStatus(const AResponse: IHTTPResponse; const ABody: string);
var
  LValue: TJSONValue;
  LObject: TJSONObject;
  LReason, LMore, LHeader: string;
  LStatus: Integer;
begin
  LStatus := AResponse.StatusCode;
  LMore := Explanation(ABody);
  if LMore <> '' then
    LMore := ': ' + LMore;

  if (LStatus = 404) and (FSession <> '') then
  begin
    FOwner.FLock.Enter;
    try
      if FOwner.FSession = FSession then
        FOwner.FSession := ''; // there is nothing left to end
    finally
      FOwner.FLock.Leave;
    end;
    Fail(ERROR_SESSION_ENDED, 'The MCP server has ended the session');
    Exit;
  end;
  LHeader := AResponse.HeaderValue['WWW-Authenticate'];
  if Assigned(FOwner.FSigner) and ((LStatus = 401) or
    (LStatus = 403) and (TMCPChallenge.Parse(LHeader).ErrorCode = 'insufficient_scope')) then
  begin
    FOwner.FSigner.Refused(FToken, LHeader);
    Fail(ERROR_SIGN_IN, 'The MCP server does not accept the sign-in' + LMore);
    Exit;
  end;
  case LStatus of
    401: LReason := 'The MCP server wants a valid key (HTTP 401)' + LMore +
      '. It may also let you sign in through the browser: see SignIn.';
    403: LReason := 'The MCP server refused access (HTTP 403)' + LMore;
    407: LReason := 'The proxy server wants a password (HTTP 407)';
    429: LReason := 'The MCP server is getting too many requests (HTTP 429)' + LMore;
  end;
  if LReason <> '' then
  begin
    Fail(ERROR_NO_ANSWER, LReason);
    Exit;
  end;

  // The server's own error says more than the status. It may come without the
  // id, when the server had not read that far.
  LValue := TJSONObject.ParseJSONValue(ABody);
  try
    if LValue is TJSONObject then
    begin
      LObject := TJSONObject(LValue);
      if (LObject.GetValue('error') is TJSONObject) and
        (TJSONObject(LObject.GetValue('error')).GetValue('code') is TJSONNumber) and (FId <> '') then
      begin
        LObject.RemovePair('id').Free;
        LObject.AddPair('id', TJSONNumber.Create(FId));
        FMethod := ''; // nothing to wait for
        Deliver(LObject.ToJSON);
        Exit;
      end;
    end;
  finally
    LValue.Free;
  end;
  if (LStatus = 404) or (LStatus = 405) then
    LReason := 'There is no MCP server at this address, or only one of a kind that is no longer supported'
  else
    LReason := 'The MCP server failed';
  Fail(0, Format('%s (HTTP %d)%s', [LReason, LStatus, LMore]));
end;

{ TMCPHttpTransport }

constructor TMCPHttpTransport.Create(const AURL: string; const AHeaders, ASecretHeaders: TArray<string>;
  ASigner: TMCPSignIn);
begin
  inherited Create;
  FURL := AURL.Trim;
  FHeaders := AHeaders;
  FSecretHeaders := ASecretHeaders;
  FSigner := ASigner;
  FLock := TCriticalSection.Create;
  FExchanges := TObjectList<TExchange>.Create;
  FIdleClients := TObjectStack<THTTPClient>.Create;
  FCookies := TCookieManager.Create;
  FToolHeaders := TDictionary<string, TArray<TToolHeader>>.Create;
end;

destructor TMCPHttpTransport.Destroy;
begin
  if Assigned(FToolHeaders) then
    Close;
  FToolHeaders.Free;
  FIdleClients.Free;
  FCookies.Free;
  FExchanges.Free;
  FLock.Free;
  FSigner.Free;
  inherited;
end;

procedure TMCPHttpTransport.SignIn(const AStop: TFunc<Boolean>);
begin
  if not Assigned(FSigner) then
    inherited;
  FSigner.Ask(AStop);
end;

function TMCPHttpTransport.AlwaysAnswers: Boolean;
begin
  Result := True;
end;

// A client is for one thread at a time. Those that are done are kept, as it
// takes a while to set up an encrypted connection.
function TMCPHttpTransport.TakeClient: THTTPClient;
begin
  FLock.Enter;
  try
    if FIdleClients.Count > 0 then
      Exit(FIdleClients.Extract);
  finally
    FLock.Leave;
  end;
  Result := THTTPClient.Create;
  Result.CookieManager := FCookies; // a server may need them to recognise us
  Result.HandleRedirects := False;  // it would take the keys along
  Result.ConnectionTimeout := CONNECT_TIMEOUT;
  Result.ResponseTimeout := SILENCE_TIMEOUT;
  Result.UserAgent := 'Delphi-MCP-Client/1.0';
end;

procedure TMCPHttpTransport.GiveClientBack(AClient: THTTPClient);
begin
  FLock.Enter;
  try
    FIdleClients.Push(AClient);
  finally
    FLock.Leave;
  end;
end;

// Follows the server to another path, but not to another server
function TMCPHttpTransport.TryMove(const ALocation: string): Boolean;
var
  LOld, LNew: TURI;
begin
  if ALocation = '' then
    Exit(False);
  FLock.Enter;
  try
    LOld := TURI.Create(FURL);
    LNew := TURI.Create(TURI.PathRelativeToAbs(ALocation, LOld));
    Result := SameText(LOld.Scheme, LNew.Scheme) and SameText(LOld.Host, LNew.Host) and (LOld.Port = LNew.Port);
    if Result then
      FURL := LNew.ToString;
  finally
    FLock.Leave;
  end;
end;

function TMCPHttpTransport.OwnHeaders: TArray<TNetHeader>;
var
  LLine, LName, LValue: string;
begin
  Result := nil;
  for LLine in FHeaders + FSecretHeaders do
    if LLine.Trim <> '' then
    begin
      LName := LLine.Split(['='])[0].Trim;
      LValue := LLine.Substring(LLine.IndexOf('=') + 1).Trim;
      // Not LLine in the message: it may hold a key
      if (LLine.IndexOf('=') < 0) or not IsHeaderName(LName) then
        raise EMCPError.Create('A header for the MCP server has to be written as Name=value');
      if not IsPlain(LValue) then
        raise EMCPError.CreateFmt('The header %s has characters that are not allowed', [LName]);
      AddHeader(Result, LName, LValue);
    end;
end;

procedure TMCPHttpTransport.Open;
var
  LURI: TURI;
begin
  Close;
  try
    LURI := TURI.Create(FURL);
  except
    on E: ENetURIException do
      raise EMCPError.Create('The address of the MCP server is not valid');
  end;
  if not SameText(LURI.Scheme, 'https') and not SameText(LURI.Scheme, 'http') then
    raise EMCPError.Create('The address of an MCP server has to start with https:// or http://');
  if ((Length(FSecretHeaders) > 0) or Assigned(FSigner)) and not SameText(LURI.Scheme, 'https') and
    not IsLocalHost(LURI.Host) and not FAllowUnencrypted then
    raise EMCPError.Create('The key would be sent unencrypted. Use an address that starts with https://');
  OwnHeaders; // raises when something is wrong with them
  if Assigned(FSigner) then
    FSigner.AllowAsking;
  FLock.Enter;
  try
    FIsOpen := True;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPHttpTransport.UseVersion(const AVersion: string);
begin
  FLock.Enter;
  try
    FVersion := AVersion;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPHttpTransport.ForgetSession;
begin
  FLock.Enter;
  try
    FSession := '';
    FVersion := '';
    FBarrier := nil;
  finally
    FLock.Leave;
  end;
end;

// Under the lock
procedure TMCPHttpTransport.Tidy;
var
  I: Integer;
begin
  for I := FExchanges.Count - 1 downto 0 do
    if FExchanges[I].FFinished then
      FExchanges.Delete(I)
    else if FExchanges[I].FCancelled or FExchanges[I].FAnswered and (TThread.GetTickCount64 - FExchanges[I].FAnsweredAt > LINGER) then
      FExchanges[I].Cancel;
end;

// To the server, the end of the connection means that we no longer want it
procedure TMCPHttpTransport.CancelRequest(const AId: string);
var
  LExchange: TExchange;
begin
  FLock.Enter;
  try
    for LExchange in FExchanges do
      if (LExchange.FId = AId) and not LExchange.FFinished then
        LExchange.Cancel;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPHttpTransport.Send(const AMessage: string);
var
  LValue, LId, LVersion: TJSONValue;
  LMessage: TJSONObject;
  LExchange: TExchange;
  LMethod, LStateless: string;
  LHeaders: TArray<TNetHeader>;
  LTooEarly: Boolean;
begin
  LTooEarly := False;
  LValue := TJSONObject.ParseJSONValue(AMessage);
  LMessage := LValue as TJSONObject;
  try
    LMethod := LMessage.GetValue<string>('method', '');
    LStateless := '';
    if LMessage.FindValue('params._meta') is TJSONObject then
    begin
      LVersion := TJSONObject(LMessage.FindValue('params._meta')).GetValue(META_VERSION);
      if Assigned(LVersion) then
        LStateless := LVersion.Value;
    end;

    LHeaders := OwnHeaders;
    FLock.Enter;
    try
      if not FIsOpen then
        Exit;
      Tidy;
      if LMethod = 'notifications/cancelled' then
        CancelRequest(LMessage.GetValue<string>('params.requestId', ''));
      // The new revision knows no messages from us but requests
      if (LStateless = '') and (FVersion = STATELESS_VERSION) then
        Exit;
      // Another thread is at work on a new session
      if (LStateless = '') and (FVersion = '') and (LMethod <> 'initialize') then
      begin
        LTooEarly := True;
        Exit;
      end;

      LExchange := TExchange.Create(Self);
      LExchange.FMessage := AMessage;
      LExchange.FMethod := LMethod;
      LExchange.FStateless := LStateless <> '';
      LId := LMessage.GetValue('id');
      if Assigned(LId) and (LMethod <> '') then
        LExchange.FId := LId.Value;
      if LStateless <> '' then
      begin
        AddHeader(LHeaders, 'MCP-Protocol-Version', LStateless);
        AddHeader(LHeaders, 'Mcp-Method', LMethod);
        if LMethod = 'tools/call' then
        begin
          AddHeader(LHeaders, 'Mcp-Name', EncodeHeaderValue(LMessage.GetValue<string>('params.name', '')));
          AddToolHeaders(LMessage, LHeaders);
        end
        else if LMethod = 'prompts/get' then
          AddHeader(LHeaders, 'Mcp-Name', EncodeHeaderValue(LMessage.GetValue<string>('params.name', '')))
        else if LMethod = 'resources/read' then
          AddHeader(LHeaders, 'Mcp-Name', EncodeHeaderValue(LMessage.GetValue<string>('params.uri', '')));
      end
      else if LMethod <> 'initialize' then
      begin
        AddHeader(LHeaders, 'MCP-Protocol-Version', FVersion);
        LExchange.FSession := FSession;
        if FSession <> '' then
          AddHeader(LHeaders, 'Mcp-Session-Id', FSession);
      end;
      LExchange.FHeaders := LHeaders;
      LExchange.FBefore := FBarrier;
      // The server may refuse requests until it has this
      if LMethod = 'notifications/initialized' then
        FBarrier := LExchange.FDone;
      FExchanges.Add(LExchange);
      LExchange.Start;
    finally
      FLock.Leave;
    end;
  finally
    if LTooEarly and Assigned(LMessage.GetValue('id')) and (LMethod <> '') then
      DoMessage(Format('{"jsonrpc":"2.0","id":%s,"error":{"code":%d,"message":"There is no session yet"}}',
        [LMessage.GetValue('id').ToJSON, ERROR_SESSION_ENDED]));
    LValue.Free;
  end;
end;

procedure TMCPHttpTransport.Close;
var
  LLast, LExchange: TExchange;
  LHeaders: TArray<TNetHeader>;
  LGiveUp: UInt64;
  LBusy: Boolean;
begin
  LLast := nil;
  FLock.Enter;
  try
    if FSession <> '' then
    begin
      LHeaders := OwnHeaders;
      AddHeader(LHeaders, 'MCP-Protocol-Version', FVersion);
      AddHeader(LHeaders, 'Mcp-Session-Id', FSession);
      LLast := TExchange.Create(Self);
      LLast.FVerb := 'DELETE';
      LLast.FHeaders := LHeaders;
      FExchanges.Add(LLast);
      LLast.Start;
    end;
    FIsOpen := False;
    FSession := '';
    FVersion := '';
    FBarrier := nil;
    FToolHeaders.Clear;
  finally
    FLock.Leave;
  end;

  LGiveUp := TThread.GetTickCount64 + END_SESSION_WAIT;
  repeat
    LBusy := False;
    FLock.Enter;
    try
      for LExchange in FExchanges do
        if not LExchange.FFinished then
        begin
          LBusy := True;
          if (LExchange <> LLast) or (TThread.GetTickCount64 > LGiveUp) then
            LExchange.Cancel;
        end;
    finally
      FLock.Leave;
    end;
    if LBusy then
      TThread.Sleep(10);
  until not LBusy;
  FExchanges.Clear;
  FIdleClients.Clear;
end;

{ --- Arguments in headers --- }

// A server can ask for arguments to be repeated in a header. Returns False for
// a tool that does so in a way that is not allowed: it must not be used.
function TMCPHttpTransport.AcceptTool(const ATool: TMCPTool; out AReason: string): Boolean;
var
  LFound: TArray<TToolHeader>;
  LReason: string;

  function IsSimple(AType: TJSONValue): Boolean;
  var
    LItem: TJSONValue;
  begin
    if AType is TJSONArray then // such as ["string", "null"], for one that may be left out
    begin
      Result := TJSONArray(AType).Count > 0;
      for LItem in TJSONArray(AType) do
        Result := Result and ((LItem.Value = 'null') or IsSimple(LItem));
    end
    else
      Result := (AType is TJSONString) and
        ((AType.Value = 'string') or (AType.Value = 'integer') or (AType.Value = 'boolean'));
  end;

  procedure Look(ASchema: TJSONValue; const APath: TArray<string>; AReachable: Boolean);
  var
    LPair, LProperty: TJSONPair;
    LName: TJSONValue;
    LHeader: TToolHeader;
    LItem: TJSONValue;
    LKey: string;
  begin
    if ASchema is TJSONArray then
      for LItem in TJSONArray(ASchema) do
        Look(LItem, nil, False);
    if not (ASchema is TJSONObject) then
      Exit;
    LName := TJSONObject(ASchema).GetValue('x-mcp-header');
    if Assigned(LName) then
    begin
      if not AReachable or (Length(APath) = 0) then
        LReason := 'it has an x-mcp-header in a place where that is not allowed'
      else if not (LName is TJSONString) or not IsHeaderName(LName.Value) then
        LReason := 'the name in an x-mcp-header is not valid'
      else if not IsSimple(TJSONObject(ASchema).GetValue('type')) then
        LReason := 'the argument with x-mcp-header "' + LName.Value + '" is not a string, integer or boolean';
      for LHeader in LFound do
        if SameText(LHeader.Name, LName.Value) then
          LReason := 'x-mcp-header "' + LName.Value + '" is there more than once';
      LHeader.Name := LName.Value;
      LHeader.Path := APath;
      LFound := LFound + [LHeader];
    end;
    for LPair in TJSONObject(ASchema) do
    begin
      LKey := LPair.JsonString.Value;
      // These hold data, and not schemas
      if (LKey = 'default') or (LKey = 'const') or (LKey = 'enum') or (LKey = 'examples') then
        Continue;
      if (LKey = 'properties') and (LPair.JsonValue is TJSONObject) then
      begin
        for LProperty in TJSONObject(LPair.JsonValue) do
          Look(LProperty.JsonValue, APath + [LProperty.JsonString.Value], AReachable);
      end
      else
        Look(LPair.JsonValue, nil, False);
    end;
  end;

var
  LSchema: TJSONValue;
begin
  AReason := '';
  FLock.Enter;
  try
    FToolHeaders.Remove(ATool.Name);
    if FVersion <> STATELESS_VERSION then
      Exit(True); // older revisions do not have this
  finally
    FLock.Leave;
  end;
  LFound := nil;
  LReason := '';
  LSchema := TJSONObject.ParseJSONValue(ATool.InputSchema);
  try
    Look(LSchema, nil, True);
  finally
    LSchema.Free;
  end;
  AReason := LReason;
  Result := LReason = '';
  if Result and (Length(LFound) > 0) then
  begin
    FLock.Enter;
    try
      FToolHeaders.AddOrSetValue(ATool.Name, LFound);
    finally
      FLock.Leave;
    end;
  end;
end;

// Under the lock
procedure TMCPHttpTransport.AddToolHeaders(const AMessage: TJSONObject; var AHeaders: TArray<TNetHeader>);
var
  LFound: TArray<TToolHeader>;
  LHeader: TToolHeader;
  LValue: TJSONValue;
  LName, LText: string;
  LNumber: Double;
begin
  if not FToolHeaders.TryGetValue(AMessage.GetValue<string>('params.name', ''), LFound) then
    Exit;
  for LHeader in LFound do
  begin
    LValue := AMessage.FindValue('params.arguments');
    for LName in LHeader.Path do // not FindValue, as a name may have dots
      if LValue is TJSONObject then
        LValue := TJSONObject(LValue).GetValue(LName)
      else
        LValue := nil;
    if not Assigned(LValue) or (LValue is TJSONNull) or (LValue is TJSONObject) or (LValue is TJSONArray) then
      Continue;
    LText := LValue.Value;
    if (LValue is TJSONNumber) and TryStrToFloat(LText, LNumber, TFormatSettings.Invariant) and
      (Frac(LNumber) = 0) and (Abs(LNumber) < 9007199254740992.0) then
      LText := Trunc(LNumber).ToString; // 42, also for 42.0 and 4.2e1
    AddHeader(AHeaders, 'Mcp-Param-' + LHeader.Name, EncodeHeaderValue(LText));
  end;
end;

end.
