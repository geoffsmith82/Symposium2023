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
    procedure WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
    procedure WSOnConnected(Sender: TObject);
    procedure WSOnDisconnected(Sender: TObject);
    procedure WSOnSent(Sender: TSslWebSocketCli; var AFrame: TWebSocketOutgoingFrame);
  private
    procedure SetupWebSocket;
  public
    procedure WriteData(data: string); override;
    procedure WriteDataStream(m: TStream); override;
    procedure Execute; override;
    constructor Create(CreateSuspended: Boolean; const assemblyai_key: string); reintroduce;
    destructor Destroy; override;
  end;

  TAssemblyAiRecognition = class(TBaseSpeechRecognition)
  public
    constructor Create(const AResourceKey: string);
    destructor Destroy; override;
    procedure Resume; override;
    procedure Finish; override;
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
  TThread.Queue(nil, procedure()
  begin
    if Assigned(OnConnect) then
    begin
      OnConnect(Sender);
    end;    
  end);
end;

procedure TAssemblyAiSendThread.WSOnDisconnected(Sender: TObject);
begin
  TThread.Queue(nil, procedure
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

destructor TAssemblyAiSendThread.Destroy;
begin
  inherited;
end;

procedure TAssemblyAiSendThread.SetupWebSocket;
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
  FWebSocket.WSConnect(ASSEMBLYAI_WS_URL);
end;

procedure TAssemblyAiSendThread.WSOnSent(Sender: TSslWebSocketCli; var AFrame: TWebSocketOutgoingFrame);
begin
  Log.d('Sent');
end;

procedure TAssemblyAiSendThread.WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
begin
  TThread.Queue(nil, procedure()
  var
    msg : TJSONObject;
    endofturn : Boolean;
    finalText : string;
  begin
    Log.d('Packet' + APacket);
    msg := TJSONObject.ParseJSONValue(APacket) as TJSONObject;
    if msg.TryGetValue('end_of_turn', endofturn) then
    begin
      if endofturn and (msg.Values['transcript'].Value <> '') and
        Assigned(OnHandleSpeechRecognitionCompletion) then
      begin
        finalText := msg.Values['transcript'].Value;
        OnHandleSpeechRecognitionCompletion(finalText);
      end;
    end;
  end);
end;

procedure TAssemblyAiSendThread.Execute;
var
  m : TMemoryStream;
  mm : TMemoryStream;
begin
  inherited;
  FWebSocket := nil;
  NameThreadForDebugging('Assembly.Ai');
  try
    mm := TMemoryStream.Create;
    while not Terminated do
    begin
      m := FQueueItems.PopItem;
      if m.ClassName = 'TExitStream' then
      begin
        Exit;
      end;
      if mm.Size < 17000 then // Assembly AI needs chunks of audio of 1 second in size minimum
      begin
        m.Position := 0;
        mm.CopyFrom(m, m.Size);
        FreeAndNil(m);
        continue;
      end;
      mm.Position := 0;
      Log.d('Size:' + mm.Size.ToString);
      try
        if not Assigned(FWebSocket) or not FWebSocket.Connected then
          SetupWebSocket;

          WriteDataStream(mm);
          FWebSocket.ProcessMessages;
      finally
        FreeandNil(m);
        mm.Clear;
      end;
    end;
  finally
    FreeAndNil(mm);
    FreeAndNil(FWebSocket);
    FreeAndNil(FQueueItems);
  end;
end;

{ TAssemblyAiRecognition }

constructor TAssemblyAiRecognition.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, '');
  FSendThread := TAssemblyAiSendThread.Create(True, AResourceKey);
end;

destructor TAssemblyAiRecognition.Destroy;
var
  x : TExitStream;
begin
  x := TExitStream.Create;
  FSendThread.Add(x);
  FSendThread.Terminate;
  FSendThread.WaitFor;
  FreeAndNil(FSendThread);
  inherited;
end;

procedure TAssemblyAiRecognition.Finish;
begin
  inherited;
  TThread.Queue(FSendThread, procedure
  begin
    FSendThread.WriteData('{ "type": True }');
  end);
end;


procedure TAssemblyAiRecognition.Resume;
begin
  inherited;
  FSendThread.Resume;
end;


end.
