unit uWebSocketSpeechRecognition;

// The WebSocket behind live speech recognition. A service supplies its address,
// its headers, and what it makes of the messages.

interface

uses
  System.SysUtils,
  System.Classes,
  OverbyteIcsTypes,
  OverbyteIcsWebSocketCli,
  uSecureWebSocket,
  uBaseSpeechRecognition;

type
  TWebSocketSendThread = class(TBaseSendThread)
  private
    FApiKey : string;
    FWebSocket : TSecureWebSocket;
    FRequestDone : Boolean;
    procedure WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
    procedure WSOnConnected(Sender: TObject);
    procedure WSOnDisconnected(Sender: TObject);
    procedure WSOnRequestDone(Sender: TObject; RqType: THttpRequest; ErrCode: Word);
  protected
    property ApiKey: string read FApiKey;
    class function ServiceName: string; virtual; abstract;
    function ConnectURL: string; virtual; abstract;
    procedure AddHeaders(AHeaders: TStrings); virtual;
    // Sees each message before HandlePacket does, in the thread itself
    procedure NoteMessage(const APacket: string); virtual;
    // For a service that is not ready as soon as the connection is open
    procedure WaitUntilReady; virtual;
    // Adds name=value to an address
    class function WithParam(const AURL, AName, AValue: string): string;

    function Connected: Boolean; override;
    procedure Connect; override;
    procedure Disconnect; override;
    procedure ProcessMessages; override;
  public
    constructor Create(CreateSuspended: Boolean; const AApiKey: string); reintroduce; virtual;
    procedure WriteData(data: string); override;
    procedure WriteDataStream(m: TStream); override;
  end;

implementation

uses
  System.NetEncoding;

const
  CONNECT_TIMEOUT_MS = 15000;

constructor TWebSocketSendThread.Create(CreateSuspended: Boolean; const AApiKey: string);
begin
  inherited Create(CreateSuspended);
  FApiKey := AApiKey;
end;

class function TWebSocketSendThread.WithParam(const AURL, AName, AValue: string): string;
begin
  Result := AURL;
  if Result.Contains('?') then
    Result := Result + '&'
  else
    Result := Result + '?';
  Result := Result + AName + '=' + TNetEncoding.URL.Encode(AValue);
end;

procedure TWebSocketSendThread.AddHeaders(AHeaders: TStrings);
begin
  // Some need none
end;

procedure TWebSocketSendThread.NoteMessage(const APacket: string);
begin
  // Most need not know
end;

procedure TWebSocketSendThread.WaitUntilReady;
begin
  // Most are ready at once
end;

procedure TWebSocketSendThread.Connect;
var
  LStart: UInt64;
begin
  FreeAndNil(FWebSocket);
  FWebSocket := TSecureWebSocket.Create(nil);
  AddHeaders(FWebSocket.ExtraHeaders);
  FWebSocket.Connection := 'Upgrade';
  FWebSocket.OnWSFrameRcvd := WSOnRecv;
  FWebSocket.OnWSConnected := WSOnConnected;
  FWebSocket.OnWSDisconnected := WSOnDisconnected;
  FWebSocket.OnRestRequestDone := WSOnRequestDone;

  // Not the blocking kind of connect: freeing this must not wait for it
  FRequestDone := False;
  LStart := TThread.GetTickCount64;
  FWebSocket.WSConnect(ConnectURL, True);
  while not Connected do
  begin
    if Terminated then
      Abort;
    if FRequestDone then
      FWebSocket.RaiseRefused(ServiceName);
    if TThread.GetTickCount64 - LStart > CONNECT_TIMEOUT_MS then
      raise ESecureWebSocket.CreateFmt('%s did not answer in time', [ServiceName]);
    FWebSocket.ProcessMessages;
    Sleep(5);
  end;
  WaitUntilReady;
end;

procedure TWebSocketSendThread.WSOnRequestDone(Sender: TObject; RqType: THttpRequest; ErrCode: Word);
begin
  FRequestDone := True;
end;

procedure TWebSocketSendThread.WSOnConnected(Sender: TObject);
begin
  if not (Sender as TSslWebSocketCli).IsWSConnected then
    Exit; // this event also reports a refusal
  TThread.Queue(Self, procedure()
  begin
    if Assigned(OnConnect) then
      OnConnect(Self);
  end);
end;

procedure TWebSocketSendThread.WSOnDisconnected(Sender: TObject);
begin
  TThread.Queue(Self, procedure()
  begin
    if Assigned(OnDisconnect) then
      OnDisconnect(Self);
  end);
end;

procedure TWebSocketSendThread.WSOnRecv(Sender: TSslWebSocketCli; const APacket: String;
  var AFrame: TWebSocketReceivedFrame);
var
  LPacket: string;
begin
  if AFrame.Kind = wsfkClose then
  begin
    NoteClose(AFrame.Data);
    Exit;
  end;
  if AFrame.Kind <> wsfkText then
    Exit;
  LPacket := APacket;
  NoteMessage(LPacket);
  TThread.Queue(Self, procedure()
  begin
    HandlePacket(LPacket);
  end);
end;

function TWebSocketSendThread.Connected: Boolean;
begin
  Result := Assigned(FWebSocket) and FWebSocket.IsWSConnected;
end;

procedure TWebSocketSendThread.Disconnect;
begin
  FreeAndNil(FWebSocket);
end;

procedure TWebSocketSendThread.ProcessMessages;
begin
  if Assigned(FWebSocket) then
    FWebSocket.ProcessMessages;
end;

procedure TWebSocketSendThread.WriteData(data: string);
begin
  if Assigned(FWebSocket) then
    FWebSocket.WSSendText(nil, data);
end;

procedure TWebSocketSendThread.WriteDataStream(m: TStream);
begin
  if Assigned(FWebSocket) then
    FWebSocket.WSSendBinaryStream(nil, m);
end;

end.
