unit uVoiceChat.OpenAI;

// https://developers.openai.com/api/docs/guides/realtime-conversations

interface

uses
  System.Classes,
  System.JSON,
  uVoiceChat.Realtime;

type
  TOpenAIVoiceChat = class(TRealtimeVoiceChat)
  protected
    procedure AddHeaders(AHeaders: TStrings); override;
    procedure AddSettings(ASession, AInput, AOutput: TJSONObject); override;
  public
    class function ProviderName: string; override;
    class function DefaultBaseURL: string; override;
    class function Models: TArray<string>; override;
    class function Voices: TArray<string>; override;
    class function SampleRates: TArray<Integer>; override;
  end;

implementation

class function TOpenAIVoiceChat.ProviderName: string;
begin
  Result := 'OpenAI';
end;

class function TOpenAIVoiceChat.DefaultBaseURL: string;
begin
  Result := 'wss://api.openai.com/v1/realtime';
end;

class function TOpenAIVoiceChat.Models: TArray<string>;
begin
  Result := ['gpt-realtime-2.1', 'gpt-realtime-2.1-mini'];
end;

// OpenAI recommends the first two
class function TOpenAIVoiceChat.Voices: TArray<string>;
begin
  Result := ['marin', 'cedar', 'alloy', 'ash', 'ballad', 'coral', 'echo', 'sage', 'shimmer', 'verse'];
end;

class function TOpenAIVoiceChat.SampleRates: TArray<Integer>;
begin
  Result := [24000];
end;

procedure TOpenAIVoiceChat.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('Authorization: Bearer ' + ApiKey);
end;

procedure TOpenAIVoiceChat.AddSettings(ASession, AInput, AOutput: TJSONObject);
var
  LTurns, LTranscription: TJSONObject;
begin
  ASession.AddPair('type', 'realtime');
  ASession.AddPair('output_modalities', TJSONArray.Create.Add('audio'));

  // Decides by what is said, not only by silence, that the user has finished
  LTurns := TJSONObject.Create;
  LTurns.AddPair('type', 'semantic_vad');
  AInput.AddPair('turn_detection', LTurns);

  // The model works on the sound itself. Without this there is no text of what
  // the user said.
  LTranscription := TJSONObject.Create;
  LTranscription.AddPair('model', 'gpt-transcribe');
  AInput.AddPair('transcription', LTranscription);

  AOutput.AddPair('voice', Voice);
end;

end.
