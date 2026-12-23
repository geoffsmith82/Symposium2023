unit uAssemblyAI.SpeechToText;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.NetEncoding,
  System.JSON,
  System.SyncObjs,
  OverbyteIcsWebSocketCli,
  uBaseSpeechRecognition
  ;

type
  TAssemblyAiSendThread = class(TBaseSendThread)
  strict private
    FAssemblyai_key : string;
    FWebSocket : TSslWebSocketCli;
    procedure NoteError(const APacket: string);
    procedure WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
    procedure WSOnConnected(Sender: TObject);
    procedure WSOnDisconnected(Sender: TObject);
    procedure WSOnSent(Sender: TSslWebSocketCli; var AFrame: TWebSocketOutgoingFrame);
  protected
    function Connected: Boolean; override;
    procedure Connect; override;
    procedure Disconnect; override;
    procedure ProcessMessages; override;
    function EndMessage: string; override;
    function SmallestChunk: Integer; override;
  public
    procedure WriteData(data: string); override;
    procedure WriteDataStream(m: TStream); override;
    procedure HandlePacket(const APacket: string); override;
    constructor Create(CreateSuspended: Boolean; const assemblyai_key: string); reintroduce;
  end;

  TAssemblyAiRecognition = class(TBaseSpeechRecognition)
  public
    constructor Create(const AResourceKey: string);
  end;

implementation

uses
  FMX.Types
  ;


{ TTSendThread }

procedure TAssemblyAiSendThread.WriteData(data: string);
begin
  if Assigned(FWebSocket) then
    FWebSocket.WSSendText(nil, data);
end;

procedure TAssemblyAiSendThread.WriteDataStream(m: TStream);
begin
  if Assigned(FWebSocket) then
    FWebSocket.WSSendBinaryStream(nil, m);
end;

procedure TAssemblyAiSendThread.WSOnConnected(Sender: TObject);
begin
  if not (Sender as TSslWebSocketCli).IsWSConnected then
    Exit; // this event also reports a refusal
  TThread.Queue(Self, procedure()
  begin
    if Assigned(OnConnect) then
    begin
      OnConnect(Sender);
    end;    
  end);
end;

procedure TAssemblyAiSendThread.WSOnDisconnected(Sender: TObject);
begin
  TThread.Queue(Self, procedure
  begin
    if Assigned(OnDisconnect) then
    begin
      OnDisconnect(Sender);
    end;
  end);
end;

constructor TAssemblyAiSendThread.Create(CreateSuspended: Boolean; const assemblyai_key: string);
begin
  inherited Create(CreateSuspended);
  FAssemblyai_key := assemblyai_key;
end;

procedure TAssemblyAiSendThread.Connect;
const
  ASSEMBLYAI_WS_URL = 'wss://streaming.assemblyai.com/v3/ws?sample_rate=16000';
begin
  FreeAndNil(FWebSocket);
  FWebSocket := TSslWebSocketCli.Create(nil);

  FWebSocket.ExtraHeaders.Add('Authorization: ' + FAssemblyai_key);
  FWebSocket.ExtraHeaders.Add('Origin: streaming.assemblyai.com');
  FWebSocket.Connection := 'Upgrade';
  FWebSocket.OnWSFrameRcvd := WSOnRecv;
  FWebSocket.OnWSFrameSent := WSOnSent;
  FWebSocket.OnWSConnected := WSOnConnected;
  FWebSocket.OnWSDisconnected := WSOnDisconnected;
  // ICS 9.6+ takes the URL directly (blocking connect when AsyncReq=False)
  if not FWebSocket.WSConnect(ASSEMBLYAI_WS_URL) then
    RaiseRefused('AssemblyAI', FWebSocket.StatusCode, FWebSocket.ReasonPhrase);
end;

procedure TAssemblyAiSendThread.WSOnSent(Sender: TSslWebSocketCli; var AFrame: TWebSocketOutgoingFrame);
begin
  Log.d('Sent');
end;

// {"type":"Error","error":"..."} comes just before the connection is closed
procedure TAssemblyAiSendThread.NoteError(const APacket: string);
var
  LMessage: TJSONValue;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if LMessage is TJSONObject then
      FErrorMessage := LMessage.GetValue<string>('error', FErrorMessage);
  finally
    LMessage.Free;
  end;
end;

procedure TAssemblyAiSendThread.WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
var
  LPacket: string;
begin
  if AFrame.Kind = wsfkClose then
  begin
    NoteClose(AFrame.Data);
    Exit;
  end;
  LPacket := APacket;
  NoteError(LPacket);
  TThread.Queue(Self, procedure()
  begin
    HandlePacket(LPacket);
  end);
end;

procedure TAssemblyAiSendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
  LText: string;
begin
  Log.d('Packet' + APacket);
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if (LMessage is TJSONObject) and LMessage.GetValue<Boolean>('end_of_turn', False) then
    begin
      LText := LMessage.GetValue<string>('transcript', '');
      if (LText <> '') and Assigned(OnHandleSpeechRecognitionCompletion) then
        OnHandleSpeechRecognitionCompletion(LText);
    end;
  finally
    LMessage.Free;
  end;
end;

function TAssemblyAiSendThread.Connected: Boolean;
begin
  Result := Assigned(FWebSocket) and FWebSocket.IsWSConnected;
end;

procedure TAssemblyAiSendThread.Disconnect;
begin
  FreeAndNil(FWebSocket);
end;

procedure TAssemblyAiSendThread.ProcessMessages;
begin
  if Assigned(FWebSocket) then
    FWebSocket.ProcessMessages;
end;

function TAssemblyAiSendThread.EndMessage: string;
begin
  Result := '{"type":"Terminate"}';
end;

// A message must hold between 20 and 1000 ms
function TAssemblyAiSendThread.SmallestChunk: Integer;
begin
  Result := 640;
end;

{ TAssemblyAiRecognition }

constructor TAssemblyAiRecognition.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, '');
  FSendThread := TAssemblyAiSendThread.Create(True, AResourceKey);
end;

end.
