unit uRevAI.SpeechToText;

// Live speech recognition by Rev AI:
// https://docs.rev.ai/api/streaming/requests/

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  uBaseSpeechRecognition,
  uWebSocketSpeechRecognition;

type
  TRevAiSendThread = class(TWebSocketSendThread)
  strict private
    FReady : Boolean; // the service has said it is connected
  protected
    class function ServiceName: string; override;
    function ConnectURL: string; override;
    procedure AddHeaders(AHeaders: TStrings); override;
    procedure NoteMessage(const APacket: string); override;
    procedure WaitUntilReady; override;
    procedure Connect; override;
    function EndMessage: string; override;
    function MinChunk: Integer; override;
  public
    function CreateFinalResult(jsonA : TJSONArray):string;
    // The words of a partial result come without the spaces between them
    function CreatePartialResult(AElements: TJSONArray): string;
    procedure HandlePacket(const APacket: string); override;
    constructor Create(CreateSuspended: Boolean; const AApiKey: string); override;
  end;

  TRevAiRecognition = class(TBaseSpeechRecognition)
  protected
    function CreateSendThread: TBaseSendThread; override;
  public
    class function ProviderName: string; override;
    class function Models: TArray<string>; override;
  end;

implementation

{ TRevAiSendThread }

constructor TRevAiSendThread.Create(CreateSuspended: Boolean; const AApiKey: string);
begin
  inherited;
  URL := 'https://api.rev.ai/speechtotext/v1/stream';
end;

class function TRevAiSendThread.ServiceName: string;
begin
  Result := 'Rev AI';
end;

function TRevAiSendThread.ConnectURL: string;
begin
  Result := WithParam(URL, 'access_token', ApiKey);
  if Model <> '' then
    Result := WithParam(Result, 'transcriber', Model);
  if SameText(Language, 'zh') then
    Result := WithParam(Result, 'language', 'cmn') // its own code for Chinese
  else if Language <> '' then
    Result := WithParam(Result, 'language', Language);
  // Last, and not encoded
  Result := Result + '&content_type=audio/x-raw;layout=interleaved;rate=16000;format=S16LE;channels=1';
end;

procedure TRevAiSendThread.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('Origin: http://api.rev.ai');
end;

procedure TRevAiSendThread.Connect;
begin
  FReady := False;
  inherited;
end;

procedure TRevAiSendThread.NoteMessage(const APacket: string);
begin
  if APacket.Contains('"connected"') then
    FReady := True;
end;

// No audio may be sent before the "connected" message
procedure TRevAiSendThread.WaitUntilReady;
var
  LStart: UInt64;
begin
  LStart := TThread.GetTickCount64;
  while not FReady and Connected and not Terminated and (TThread.GetTickCount64 - LStart < 5000) do
  begin
    ProcessMessages;
    Sleep(20);
  end;
  if Terminated then
    Abort;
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
    Result := Result + element.GetValue<string>('value', '');
end;

function TRevAiSendThread.CreatePartialResult(AElements: TJSONArray): string;
var
  LElement: TJSONValue;
  LIsWord, LAfterWord: Boolean;
begin
  Result := '';
  LAfterWord := False;
  for LElement in AElements do
  begin
    LIsWord := LElement.GetValue<string>('type', '') = 'text';
    if LIsWord and LAfterWord then
      Result := Result + ' ';
    Result := Result + LElement.GetValue<string>('value', '');
    LAfterWord := LIsWord;
  end;
end;

procedure TRevAiSendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
  LElements: TJSONArray;
  LType: string;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if not (LMessage is TJSONObject) or not LMessage.TryGetValue<TJSONArray>('elements', LElements) then
      Exit;
    LType := LMessage.GetValue<string>('type', '');
    if LType = 'final' then
      ReportText(CreateFinalResult(LElements))
    else if LType = 'partial' then
      ReportPartial(CreatePartialResult(LElements));
  finally
    LMessage.Free;
  end;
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

function TRevAiRecognition.CreateSendThread: TBaseSendThread;
begin
  Result := TRevAiSendThread.Create(True, FResourceKey);
end;

class function TRevAiRecognition.ProviderName: string;
begin
  Result := 'RevAI';
end;

class function TRevAiRecognition.Models: TArray<string>;
begin
  Result := ['machine', 'machine_v2'];
end;

end.
