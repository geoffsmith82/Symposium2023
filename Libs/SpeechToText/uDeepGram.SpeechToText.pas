unit uDeepGram.SpeechToText;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.NetEncoding,
  System.IniFiles,
  System.JSON,
  System.SyncObjs,
  OverbyteIcsWebSocketCli,
  uBaseSpeechRecognition
  ;

type
  TDeepGramSendThread = class(TBaseSendThread)
  strict private
    FDeepGram_Key : string;
    FWebSocket : TSslWebSocketCli;
    FUtterance : string; // the final parts of what is being said
    procedure CompleteUtterance;
    procedure WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
    procedure WSOnConnected(Sender: TObject);
    procedure WSOnDisconnected(Sender: TObject);
  protected
    function Connected: Boolean; override;
    procedure Connect; override;
    procedure Disconnect; override;
    procedure ProcessMessages; override;
    function EndMessage: string; override;
  public
    URL : string;
    procedure WriteData(data: string); override;
    procedure WriteDataStream(m: TStream); override;
    procedure HandlePacket(const APacket: string); override;
    constructor Create(CreateSuspended: Boolean; const deepgram_key: string); reintroduce;
  end;

  TDeepGramRecognition = class(TBaseSpeechRecognition)
  public
    constructor Create(const AResourceKey: string);
  end;

implementation

uses
  FMX.Types
  ;

{ TTSendThread }

procedure TDeepGramSendThread.WSOnRecv(Sender: TSslWebSocketCli;
  const APacket: String; var AFrame: TWebSocketReceivedFrame);
var
  LPacket: string;
begin
  if AFrame.Kind = wsfkClose then
  begin
    NoteClose(AFrame.Data);
    Exit;
  end;
  LPacket := APacket;
  TThread.Queue(Self, procedure()
  begin
    HandlePacket(LPacket);
  end);
end;

procedure TDeepGramSendThread.CompleteUtterance;
var
  LText: string;
begin
  LText := FUtterance.Trim;
  FUtterance := '';
  if (LText <> '') and Assigned(OnHandleSpeechRecognitionCompletion) then
    OnHandleSpeechRecognitionCompletion(LText);
end;

// Long speech arrives as several parts with is_final set. Only the last one
// has speech_final too, so its text alone is not the whole utterance.
procedure TDeepGramSendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if not (LMessage is TJSONObject) then
      Exit;
    if LMessage.GetValue<Boolean>('is_final', False) then
      FUtterance := FUtterance + ' ' + LMessage.GetValue<string>('channel.alternatives[0].transcript', '');
    // Metadata is the last message of a stream
    if LMessage.GetValue<Boolean>('speech_final', False) or
       (LMessage.GetValue<string>('type', '') = 'Metadata') then
      CompleteUtterance;
  finally
    LMessage.Free;
  end;
end;

procedure TDeepGramSendThread.WSOnConnected(Sender: TObject);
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

procedure TDeepGramSendThread.WSOnDisconnected(Sender: TObject);
begin
  TThread.Queue(Self, procedure()
  begin
    if Assigned(OnDisconnect) then
    begin
      OnDisconnect(Sender);
    end;
  end);
end;

constructor TDeepGramSendThread.Create(CreateSuspended: Boolean; const deepgram_key: string);
begin
  inherited Create(CreateSuspended);
  FDeepGram_Key := deepgram_key;
  URL := 'wss://api.deepgram.com/v1/listen?sample_rate=16000&encoding=linear16';
end;

procedure TDeepGramSendThread.Connect;
begin
  FreeAndNil(FWebSocket);
  FWebSocket := TSslWebSocketCli.Create(nil);
  FWebSocket.ExtraHeaders.Add('Authorization: Token ' + FDeepGram_Key);
  FWebSocket.ExtraHeaders.Add('Origin: api.deepgram.com');
  FWebSocket.Connection := 'Upgrade';
  FWebSocket.OnWSFrameRcvd := WSOnRecv;
  FWebSocket.OnWSConnected := WSOnConnected;
  FWebSocket.OnWSDisconnected := WSOnDisconnected;
  // ICS 9.6+ takes the URL directly (blocking connect when AsyncReq=False)
  if not FWebSocket.WSConnect(URL) then
    RaiseRefused('Deepgram', FWebSocket.StatusCode, FWebSocket.ReasonPhrase);
end;

procedure TDeepGramSendThread.WriteData(data: string);
begin
  if Assigned(FWebSocket) then
    FWebSocket.WSSendText(nil, data);
end;

procedure TDeepGramSendThread.WriteDataStream(m: TStream);
begin
  FWebSocket.WSSendBinaryStream(nil, m);
end;

function TDeepGramSendThread.Connected: Boolean;
begin
  Result := Assigned(FWebSocket) and FWebSocket.IsWSConnected;
end;

procedure TDeepGramSendThread.Disconnect;
begin
  FreeAndNil(FWebSocket);
end;

procedure TDeepGramSendThread.ProcessMessages;
begin
  if Assigned(FWebSocket) then
    FWebSocket.ProcessMessages;
end;

function TDeepGramSendThread.EndMessage: string;
begin
  Result := '{"type":"CloseStream"}';
end;

{ TDeepGramRecognition }

constructor TDeepGramRecognition.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, '');
  FSendThread := TDeepGramSendThread.Create(True, AResourceKey);
end;

end.
