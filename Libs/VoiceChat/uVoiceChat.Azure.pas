unit uVoiceChat.Azure;

// OpenAI's models in your own Azure resource. It uses the OpenAI protocol, but
// the address is that of the resource, and models go by the name that they
// were deployed under:
//   https://learn.microsoft.com/azure/foundry/openai/how-to/realtime-audio-websockets
// Testing needed: not tried with a real Azure resource yet.

interface

uses
  System.Classes,
  System.JSON,
  uVoiceChat.Realtime;

type
  TAzureVoiceChat = class(TRealtimeVoiceChat)
  private
    FTranscriptionDeployment: string;
    procedure SetEndpoint(const AValue: string);
  protected
    procedure AddHeaders(AHeaders: TStrings); override;
    procedure AddSettings(ASession, AInput, AOutput: TJSONObject); override;
  public
    constructor Create(const AApiKey: string); override;
    class function ProviderName: string; override;
    class function DefaultBaseURL: string; override;
    // Azure's own names, which are what a deployment is called unless another
    // name is chosen for it
    class function Models: TArray<string>; override;
    class function Voices: TArray<string>; override;
    class function SampleRates: TArray<Integer>; override;
    // Endpoint and TranscriptionDeployment
    procedure ApplySettings(ASettings: TStrings); override;
    // As the Azure portal shows it, https://<resource>.openai.azure.com.
    // Sets BaseURL.
    property Endpoint: string write SetEndpoint;
    // What writes down what the user says. Empty leaves that out, which does
    // not affect the conversation.
    property TranscriptionDeployment: string read FTranscriptionDeployment write FTranscriptionDeployment;
  end;

implementation

uses
  System.SysUtils,
  uVoiceChat.OpenAI;

const
  // The one in Microsoft's examples
  DEFAULT_TRANSCRIPTION = 'whisper-1';

constructor TAzureVoiceChat.Create(const AApiKey: string);
begin
  inherited;
  FTranscriptionDeployment := DEFAULT_TRANSCRIPTION;
end;

class function TAzureVoiceChat.ProviderName: string;
begin
  Result := 'Azure OpenAI';
end;

// There is none: every resource has its own
class function TAzureVoiceChat.DefaultBaseURL: string;
begin
  Result := '';
end;

class function TAzureVoiceChat.Models: TArray<string>;
begin
  Result := ['gpt-realtime-2.1', 'gpt-realtime-2.1-mini', 'gpt-realtime-2', 'gpt-realtime-1.5',
    'gpt-realtime', 'gpt-realtime-mini'];
end;

class function TAzureVoiceChat.Voices: TArray<string>;
begin
  Result := TOpenAIVoiceChat.Voices;
end;

class function TAzureVoiceChat.SampleRates: TArray<Integer>;
begin
  Result := [24000];
end;

procedure TAzureVoiceChat.SetEndpoint(const AValue: string);
var
  LHost: string;
  LStart: Integer;
begin
  // Only the host counts: the portal also shows addresses with a path
  LHost := Trim(AValue);
  LStart := Pos('://', LHost);
  if LStart > 0 then
    Delete(LHost, 1, LStart + 2);
  LStart := Pos('/', LHost);
  if LStart > 0 then
    SetLength(LHost, LStart - 1);
  if LHost = '' then
    BaseURL := ''
  else
    BaseURL := 'wss://' + LHost + '/openai/v1/realtime';
end;

procedure TAzureVoiceChat.ApplySettings(ASettings: TStrings);
begin
  inherited;
  Endpoint := ASettings.Values['Endpoint'];
  if ASettings.Values['TranscriptionDeployment'] <> '' then
    TranscriptionDeployment := ASettings.Values['TranscriptionDeployment'];
end;

procedure TAzureVoiceChat.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('api-key: ' + ApiKey);
end;

procedure TAzureVoiceChat.AddSettings(ASession, AInput, AOutput: TJSONObject);
var
  LTurns, LTranscription: TJSONObject;
begin
  ASession.AddPair('type', 'realtime');
  ASession.AddPair('output_modalities', TJSONArray.Create.Add('audio'));

  // The only kind that Microsoft documents
  LTurns := TJSONObject.Create;
  LTurns.AddPair('type', 'server_vad');
  AInput.AddPair('turn_detection', LTurns);

  if TranscriptionDeployment <> '' then
  begin
    LTranscription := TJSONObject.Create;
    LTranscription.AddPair('model', TranscriptionDeployment);
    AInput.AddPair('transcription', LTranscription);
  end;

  AOutput.AddPair('voice', Voice);
end;

end.
