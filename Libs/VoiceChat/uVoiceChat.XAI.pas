unit uVoiceChat.XAI;

// https://docs.x.ai/developers/model-capabilities/audio/speech-to-speech

interface

uses
  System.Classes,
  System.JSON,
  uVoiceChat.Realtime;

type
  TXAIVoiceChat = class(TRealtimeVoiceChat)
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

class function TXAIVoiceChat.ProviderName: string;
begin
  Result := 'xAI Grok';
end;

class function TXAIVoiceChat.DefaultBaseURL: string;
begin
  Result := 'wss://api.grok.com/v1/realtime';
end;

class function TXAIVoiceChat.Models: TArray<string>;
begin
  Result := ['grok-voice-latest', 'grok-voice-3.0'];
end;

class function TXAIVoiceChat.Voices: TArray<string>;
begin
  Result := ['eve', 'ara', 'leo', 'rex', 'sal'];
end;

class function TXAIVoiceChat.SampleRates: TArray<Integer>;
begin
  Result := [24000, 8000, 16000, 22050, 32000, 44100, 48000];
end;

procedure TXAIVoiceChat.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('Authorization: Bearer ' + ApiKey);
end;

// The voice and the turn detection belong to the session here, not to the audio
procedure TXAIVoiceChat.AddSettings(ASession, AInput, AOutput: TJSONObject);
var
  LTurns, LTranscription: TJSONObject;
begin
  ASession.AddPair('voice', Voice);

  LTurns := TJSONObject.Create;
  LTurns.AddPair('type', 'server_vad');
  ASession.AddPair('turn_detection', LTurns);

  // Shows what the user says while it is being said
  LTranscription := TJSONObject.Create;
  LTranscription.AddPair('model', 'grok-transcribe');
  AInput.AddPair('transcription', LTranscription);
end;

end.
