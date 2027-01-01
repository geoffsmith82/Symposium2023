unit uAssemblyAI.SpeechToText;

// Live speech recognition by AssemblyAI:
// https://www.assemblyai.com/docs/api-reference/streaming-api/streaming-api

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  uBaseSpeechRecognition,
  uWebSocketSpeechRecognition;

type
  TAssemblyAiSendThread = class(TWebSocketSendThread)
  protected
    class function ServiceName: string; override;
    function ConnectURL: string; override;
    procedure AddHeaders(AHeaders: TStrings); override;
    procedure NoteMessage(const APacket: string); override;
    function EndMessage: string; override;
    function SmallestChunk: Integer; override;
  public
    procedure HandlePacket(const APacket: string); override;
    constructor Create(CreateSuspended: Boolean; const AApiKey: string); override;
  end;

  TAssemblyAiRecognition = class(TBaseSpeechRecognition)
  protected
    function CreateSendThread: TBaseSendThread; override;
  public
    class function ProviderName: string; override;
    class function Models: TArray<string>; override;
  end;

implementation

{ TAssemblyAiSendThread }

constructor TAssemblyAiSendThread.Create(CreateSuspended: Boolean; const AApiKey: string);
begin
  inherited;
  URL := 'wss://streaming.assemblyai.com/v3/ws?sample_rate=16000';
end;

class function TAssemblyAiSendThread.ServiceName: string;
begin
  Result := 'AssemblyAI';
end;

function TAssemblyAiSendThread.ConnectURL: string;
begin
  Result := URL;
  if Model <> '' then
    Result := WithParam(Result, 'speech_model', Model);
  // Without this it listens for several languages
  if Language <> '' then
    Result := WithParam(Result, 'language_codes', '["' + Language + '"]');
end;

procedure TAssemblyAiSendThread.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('Authorization: ' + ApiKey);
  AHeaders.Add('Origin: streaming.assemblyai.com');
end;

// {"type":"Error","error":"..."} comes just before the connection is closed
procedure TAssemblyAiSendThread.NoteMessage(const APacket: string);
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

procedure TAssemblyAiSendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
  LText: string;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if not (LMessage is TJSONObject) or (LMessage.GetValue<string>('type', '') <> 'Turn') then
      Exit;
    LText := LMessage.GetValue<string>('transcript', '');
    if (LText <> '') and LMessage.GetValue<Boolean>('end_of_turn', False) then
      ReportText(LText)
    else
      ReportPartial(LText); // all of the turn so far
  finally
    LMessage.Free;
  end;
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

function TAssemblyAiRecognition.CreateSendThread: TBaseSendThread;
begin
  Result := TAssemblyAiSendThread.Create(True, FResourceKey);
end;

class function TAssemblyAiRecognition.ProviderName: string;
begin
  Result := 'AssemblyAI';
end;

class function TAssemblyAiRecognition.Models: TArray<string>;
begin
  Result := ['assemblyai-stt-3-7-realtime-agent', 'assemblyai-stt-3-7-realtime', 'universal-3-6-pro'];
end;

end.
