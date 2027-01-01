unit uWebSocketSpeechRecognition;

// The WebSocket behind live speech recognition. A service supplies its address,
// its headers, and what it makes of the messages.

interface

uses
  System.SysUtils,
  System.Classes,
  uWebSocketClient,
  uBaseSpeechRecognition;

type
  TWebSocketSendThread = class(TBaseSendThread)
  private
    FApiKey : string;
    FWebSocket : TWebSocketClient;
    FReady : Boolean; // the service has said so
    procedure SocketMessage(Sender: TObject; const AText: string; ABinary: Boolean);
    procedure ReportConnected;
    procedure SocketClosed(Sender: TObject; ACode: Integer; const AReason: string);
  protected
    property ApiKey: string read FApiKey;
    class function ServiceName: string; virtual; abstract;
    function ConnectURL: string; virtual; abstract;
    procedure AddHeaders(AHeaders: TStrings); virtual;
    // Sees each message before HandlePacket does, in the thread itself
    procedure NoteMessage(const APacket: string); virtual;
    // For a service that is not ready as soon as the connection is open
    procedure WaitUntilReady; virtual;
    // For use in those two: waits until NoteReady is called
    procedure WaitForReady;
    procedure NoteReady;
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

procedure TWebSocketSendThread.NoteReady;
begin
  FReady := True;
end;

procedure TWebSocketSendThread.WaitForReady;
const
  READY_TIMEOUT_MS = 5000;
var
  LStart: UInt64;
begin
  LStart := TThread.GetTickCount64;
  while not FReady and (FProblem = '') and Connected and not Terminated and
    (TThread.GetTickCount64 - LStart < READY_TIMEOUT_MS) do
  begin
    FWebSocket.ProcessMessages;
    Sleep(20);
  end;
  if Terminated then
    Abort;
  if not FReady and (FProblem = '') then
    FProblem := ServiceName + ' did not start the session';
  if FProblem <> '' then
    raise Exception.Create(FProblem);
end;

procedure TWebSocketSendThread.Connect;
var
  LStart: UInt64;
begin
  FreeAndNil(FWebSocket);
  FReady := False;
  FWebSocket := TWebSocketClient.CreateForSystem;
  AddHeaders(FWebSocket.Headers);
  FWebSocket.OnMessage := SocketMessage;
  FWebSocket.OnClosed := SocketClosed;

  LStart := TThread.GetTickCount64;
  FWebSocket.Open(ConnectURL);
  while not Connected do
  begin
    if Terminated then
      Abort;
    if FWebSocket.Refused then
      FWebSocket.RaiseRefused(ServiceName);
    if TThread.GetTickCount64 - LStart > CONNECT_TIMEOUT_MS then
      raise EWebSocketClient.CreateFmt('%s did not answer in time', [ServiceName]);
    FWebSocket.ProcessMessages;
    Sleep(5);
  end;
  WaitUntilReady;
  ReportConnected;
end;

procedure TWebSocketSendThread.ReportConnected;
begin
  TThread.Queue(Self, procedure()
  begin
    if Assigned(OnConnect) then
      OnConnect(Self);
  end);
end;

procedure TWebSocketSendThread.SocketClosed(Sender: TObject; ACode: Integer; const AReason: string);
begin
  NoteClose(ACode, AReason);
  TThread.Queue(Self, procedure()
  begin
    if Assigned(OnDisconnect) then
      OnDisconnect(Self);
  end);
end;

procedure TWebSocketSendThread.SocketMessage(Sender: TObject; const AText: string; ABinary: Boolean);
var
  LPacket: string;
begin
  if ABinary then
    Exit;
  LPacket := AText;
  NoteMessage(LPacket);
  TThread.Queue(Self, procedure()
  begin
    HandlePacket(LPacket);
  end);
end;

function TWebSocketSendThread.Connected: Boolean;
begin
  Result := Assigned(FWebSocket) and FWebSocket.Connected;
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
    FWebSocket.SendText(data);
end;

procedure TWebSocketSendThread.WriteDataStream(m: TStream);
begin
  if Assigned(FWebSocket) then
    FWebSocket.SendBinary(m);
end;

end.
