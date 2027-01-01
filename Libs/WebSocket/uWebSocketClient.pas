unit uWebSocketClient;

// A WebSocket connection made by the system itself: WinHTTP on Windows, and
// NSURLSession on macOS and iOS. It needs no library and no framework, so it
// serves VCL, FMX and console programs alike. The system checks certificates,
// which matters: API keys go out in the first request.
//
//   FSocket := TWebSocketClient.CreateForSystem;
//   FSocket.Headers.Add('Authorization: Bearer ' + LKey);
//   FSocket.OnMessage := Received;
//   FSocket.Open('wss://...');         // returns at once
//   while not FSocket.Connected do ... // ProcessMessages, and look at Refused
//
// Use one from a single thread. Its events come from ProcessMessages.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.Generics.Collections;

type
  EWebSocketClient = class(Exception);

  TWebSocketMessageEvent = procedure(Sender: TObject; const AText: string; ABinary: Boolean) of object;
  // ACode is 0 when the connection was lost without a word
  TWebSocketClosedEvent = procedure(Sender: TObject; ACode: Integer; const AReason: string) of object;

  TWebSocketClient = class abstract
  private type
    TArrivalKind = (akOpened, akText, akBinary, akClosed, akRefused);
    TArrival = record
      Kind: TArrivalKind;
      Text: string;
      Code: Integer;
      Body: string;
    end;
  private
    FHeaders: TStringList;
    FArrivals: TQueue<TArrival>;
    FLock: TCriticalSection;
    FConnected: Boolean;
    FRefused: Boolean;
    FStatusCode: Integer;
    FReason: string;
    FBody: string;
    FOnMessage: TWebSocketMessageEvent;
    FOnConnected: TNotifyEvent;
    FOnClosed: TWebSocketClosedEvent;
    procedure Arrived(AKind: TArrivalKind; const AText: string; ACode: Integer = 0; const ABody: string = '');
    function NextArrival(out AArrival: TArrival): Boolean;
  protected
    // --- What each system supplies ---
    procedure DoOpen(const AURL: string); virtual; abstract;
    procedure DoSend(const AData: TBytes; AText: Boolean); virtual; abstract;
    procedure DoClose; virtual; abstract;

    // --- What it reports, from any thread ---
    procedure NoteOpened;
    procedure NoteMessage(const AData: TBytes; AText: Boolean);
    procedure NoteClosed(ACode: Integer; const AReason: string);
    // AStatusCode is 0 when there was no answer, and AReason then tells why
    procedure NoteRefused(AStatusCode: Integer; const AReason, ABody: string);
  public
    constructor Create; virtual;
    // Ends the connection at once
    destructor Destroy; override;
    // Raises on a system that is not supported yet
    class function CreateForSystem: TWebSocketClient;
    procedure Open(const AURL: string);
    // Calls the events for what has arrived
    procedure ProcessMessages;
    // These do nothing when the connection has ended
    procedure SendText(const AText: string);
    procedure SendBinary(AData: TStream);
    // Says goodbye; OnClosed follows when the other side answers
    procedure Close;
    // For after Refused
    procedure RaiseRefused(const AService: string);

    // As "Name: value"
    property Headers: TStringList read FHeaders;
    property Connected: Boolean read FConnected;
    // Open did not succeed
    property Refused: Boolean read FRefused;
    // The answer that refused it. 0 when there was none.
    property StatusCode: Integer read FStatusCode;
    property Reason: string read FReason;
    // '' where the system does not pass it on
    property Body: string read FBody;
    property OnConnected: TNotifyEvent read FOnConnected write FOnConnected;
    property OnMessage: TWebSocketMessageEvent read FOnMessage write FOnMessage;
    property OnClosed: TWebSocketClosedEvent read FOnClosed write FOnClosed;
  end;

const
  NO_SECURE_CONNECTION = 'no secure connection could be made, or its certificate is not trusted';

implementation

{$IF Defined(MSWINDOWS)}
uses
  uWebSocketClient.Windows;
{$ELSEIF Defined(MACOS)}
uses
  uWebSocketClient.Apple; // iOS too
{$ENDIF}

constructor TWebSocketClient.Create;
begin
  inherited;
  FHeaders := TStringList.Create;
  FArrivals := TQueue<TArrival>.Create;
  FLock := TCriticalSection.Create;
end;

destructor TWebSocketClient.Destroy;
begin
  FLock.Free;
  FArrivals.Free;
  FHeaders.Free;
  inherited;
end;

class function TWebSocketClient.CreateForSystem: TWebSocketClient;
begin
{$IF Defined(MSWINDOWS)}
  Result := TWindowsWebSocketClient.Create;
{$ELSEIF Defined(MACOS)}
  Result := TAppleWebSocketClient.Create;
{$ELSE}
  raise EWebSocketClient.Create('WebSocket connections are not supported on this system yet');
{$ENDIF}
end;

procedure TWebSocketClient.Open(const AURL: string);
begin
  DoOpen(AURL);
end;

procedure TWebSocketClient.Arrived(AKind: TArrivalKind; const AText: string; ACode: Integer; const ABody: string);
var
  LArrival: TArrival;
begin
  LArrival.Kind := AKind;
  LArrival.Text := AText;
  LArrival.Code := ACode;
  LArrival.Body := ABody;
  FLock.Enter;
  try
    FArrivals.Enqueue(LArrival);
  finally
    FLock.Leave;
  end;
end;

procedure TWebSocketClient.NoteOpened;
begin
  Arrived(akOpened, '');
end;

procedure TWebSocketClient.NoteMessage(const AData: TBytes; AText: Boolean);
const
  KINDS: array[Boolean] of TArrivalKind = (akBinary, akText);
begin
  Arrived(KINDS[AText], TEncoding.UTF8.GetString(AData));
end;

procedure TWebSocketClient.NoteClosed(ACode: Integer; const AReason: string);
begin
  Arrived(akClosed, AReason, ACode);
end;

procedure TWebSocketClient.NoteRefused(AStatusCode: Integer; const AReason, ABody: string);
begin
  Arrived(akRefused, AReason, AStatusCode, ABody);
end;

function TWebSocketClient.NextArrival(out AArrival: TArrival): Boolean;
begin
  FLock.Enter;
  try
    Result := FArrivals.Count > 0;
    if Result then
      AArrival := FArrivals.Dequeue;
  finally
    FLock.Leave;
  end;
end;

procedure TWebSocketClient.ProcessMessages;
var
  LArrival: TArrival;
begin
  while NextArrival(LArrival) do
    case LArrival.Kind of
      akOpened:
        begin
          FConnected := True;
          if Assigned(FOnConnected) then
            FOnConnected(Self);
        end;
      akText, akBinary:
        if Assigned(FOnMessage) then
          FOnMessage(Self, LArrival.Text, LArrival.Kind = akBinary);
      akClosed:
        if FConnected then
        begin
          FConnected := False;
          if Assigned(FOnClosed) then
            FOnClosed(Self, LArrival.Code, LArrival.Text);
        end;
      akRefused:
        begin
          FRefused := True;
          FStatusCode := LArrival.Code;
          FReason := LArrival.Text;
          FBody := LArrival.Body;
        end;
    end;
end;

procedure TWebSocketClient.SendText(const AText: string);
begin
  if FConnected then
    DoSend(TEncoding.UTF8.GetBytes(AText), True);
end;

procedure TWebSocketClient.SendBinary(AData: TStream);
var
  LBytes: TBytes;
begin
  if not FConnected then
    Exit;
  SetLength(LBytes, AData.Size);
  AData.Position := 0;
  AData.ReadBuffer(LBytes, Length(LBytes));
  DoSend(LBytes, False);
end;

procedure TWebSocketClient.Close;
begin
  if FConnected then
    DoClose;
end;

procedure TWebSocketClient.RaiseRefused(const AService: string);
begin
  if FStatusCode = 0 then
    raise EWebSocketClient.CreateFmt('%s could not be reached: %s', [AService, FReason]);
  if FStatusCode = 401 then
    raise EWebSocketClient.CreateFmt('%s did not accept the API key (%s)', [AService, FReason]);
  raise EWebSocketClient.CreateFmt('%s refused the connection (%s)', [AService, FReason]);
end;

end.
