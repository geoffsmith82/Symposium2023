unit uRevAI.SpeechToText;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.NetEncoding,
  System.IniFiles,
  System.JSON,
  System.SyncObjs,
  System.Net.URLClient,
  OverbyteIcsWebSocketCli,
  uSecureWebSocket,
  uBaseSpeechRecognition
  ;

type
  TRevAiSendThread = class(TBaseSendThread)
  strict private
    FRevAi_Key : string;
    FWebSocket : TSecureWebSocket;
    FReady : Boolean; // the service has said it is connected
    procedure WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
    procedure WSOnConnected(Sender: TObject);
    procedure WSOnDisconnected(Sender: TObject);
  protected
    function Connected: Boolean; override;
    procedure Connect; override;
    procedure Disconnect; override;
    procedure ProcessMessages; override;
    function EndMessage: string; override;
    function MinChunk: Integer; override;
  public
    URL : string;
    function CreateFinalResult(jsonA : TJSONArray):string;
    procedure WriteData(data: string); override;
    procedure WriteDataStream(m: TStream); override;
    procedure HandlePacket(const APacket: string); override;
    constructor Create(CreateSuspended: Boolean; const revai_key: string); reintroduce;
  end;

  TRevAiRecognition = class(TBaseSpeechRecognition)
  public
    constructor Create(const AResourceKey: string);
  end;

implementation


{ TTSendThread }

procedure TRevAiSendThread.WriteData(data: string);
begin
  if Assigned(FWebSocket) then
    FWebSocket.WSSendText(nil, data);
end;

procedure TRevAiSendThread.WriteDataStream(m: TStream);
begin
  inherited;
  FWebSocket.WSSendBinaryStream(nil, m);
end;

procedure TRevAiSendThread.WSOnConnected(Sender: TObject);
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

procedure TRevAiSendThread.WSOnDisconnected(Sender: TObject);
begin
  TThread.Queue(Self, procedure
  begin
    if Assigned(OnDisconnect) then
    begin
      OnDisconnect(Sender);
    end;
  end);
end;

constructor TRevAiSendThread.Create(CreateSuspended: Boolean; const revai_key: string);
begin
  URL := 'https://api.rev.ai/speechtotext/v1/stream';
  inherited Create(CreateSuspended);
  FRevAi_Key := revai_key;
end;

procedure TRevAiSendThread.Connect;
var
  wsURL : TURI;
  params : TStringList;
  param : string;
  LContentType : string;
  LConnectURL : string;
  LWaited : Integer;
begin
  FreeAndNil(FWebSocket);
  FWebSocket := TSecureWebSocket.Create(nil);

  params := TStringList.Create;
  try
  params.Add('audio/x-raw');
  params.AddPair('layout', 'interleaved');
  params.AddPair('rate', '16000');
  params.AddPair('format', 'S16LE');
  params.AddPair('channels', '1');

  for param in params do
  begin
    LContentType := LContentType + param + ';';
  end;

  wsURL := TURI.Create(URL);
  wsURL.AddParameter('access_token', FRevAi_Key);
  wsURL.AddParameter('content_type', '<REPLACEME>');
  finally
    FreeAndNil(params);
  end;

  LConnectURL := wsURL.ToString.TrimRight([';']).Replace('%3CREPLACEME%3E', LContentType).TrimRight([';']);

  FWebSocket.ExtraHeaders.Add('Origin: http://api.rev.ai');

  FWebSocket.Connection := 'Upgrade';
  FWebSocket.OnWSFrameRcvd := WSOnRecv;
  FWebSocket.OnWSConnected := WSOnConnected;
  FWebSocket.OnWSDisconnected := WSOnDisconnected;
  // ICS 9.6+ takes the URL directly (blocking connect when AsyncReq=False)
  FReady := False;
  if not FWebSocket.WSConnect(LConnectURL) then
    FWebSocket.RaiseRefused('Rev AI');
  // No audio may be sent before the "connected" message
  LWaited := 0;
  while not FReady and Connected and not Terminated and (LWaited < 5000) do
  begin
    FWebSocket.ProcessMessages;
    Sleep(20);
    Inc(LWaited, 20);
  end;
  if not FReady and (FProblem = '') then
    FProblem := 'Rev AI did not start the session';
  if FProblem <> '' then
    raise Exception.Create(FProblem);
end;

function TRevAiSendThread.CreateFinalResult(jsonA : TJSONArray):string;
var
  element: TJSONValue;
begin
  Result := '';
  for element in jsonA do
  begin
    Result := Result + (element as TJSONObject).Values['value'].Value;
  end;
end;


procedure TRevAiSendThread.WSOnRecv(Sender: TSslWebSocketCli; const APacket: String; var AFrame: TWebSocketReceivedFrame);
var
  LPacket: string;
begin
  if AFrame.Kind = wsfkClose then
  begin
    NoteClose(AFrame.Data);
    Exit;
  end;
  LPacket := APacket;
  if LPacket.Contains('"connected"') then
    FReady := True;
  TThread.Queue(Self, procedure()
  begin
    HandlePacket(LPacket);
  end);
end;

procedure TRevAiSendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
  LElements: TJSONArray;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if (LMessage is TJSONObject) and (LMessage.GetValue<string>('type', '') = 'final') and
       LMessage.TryGetValue<TJSONArray>('elements', LElements) and
       Assigned(OnHandleSpeechRecognitionCompletion) then
      OnHandleSpeechRecognitionCompletion(CreateFinalResult(LElements));
  finally
    LMessage.Free;
  end;
end;

function TRevAiSendThread.Connected: Boolean;
begin
  Result := Assigned(FWebSocket) and FWebSocket.IsWSConnected;
end;

procedure TRevAiSendThread.Disconnect;
begin
  FreeAndNil(FWebSocket);
end;

procedure TRevAiSendThread.ProcessMessages;
begin
  if Assigned(FWebSocket) then
    FWebSocket.ProcessMessages;
end;

function TRevAiSendThread.EndMessage: string;
begin
  Result := 'EOS';
end;

// Rev AI asks for at least 250 ms in a message
function TRevAiSendThread.MinChunk: Integer;
begin
  Result := 8000;
end;

{ TRevAiRecognition }

constructor TRevAiRecognition.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, '');
  FSendThread := TRevAiSendThread.Create(True, AResourceKey);
end;

end.
