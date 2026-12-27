program VoiceChatDemo;

uses
  Vcl.Forms,
  ufrmVoiceChat in 'ufrmVoiceChat.pas' {frmVoiceChat},
  uSecureWebSocket in '..\Libs\WebSocket\uSecureWebSocket.pas',
  uVoiceChat in '..\Libs\VoiceChat\uVoiceChat.pas',
  uVoiceChat.Realtime in '..\Libs\VoiceChat\uVoiceChat.Realtime.pas',
  uVoiceChat.OpenAI in '..\Libs\VoiceChat\uVoiceChat.OpenAI.pas',
  uVoiceChat.Gemini in '..\Libs\VoiceChat\uVoiceChat.Gemini.pas',
  uVoiceChat.XAI in '..\Libs\VoiceChat\uVoiceChat.XAI.pas',
  uAudioStream in '..\Libs\Audio\uAudioStream.pas',
  uAudioStream.Windows in '..\Libs\Audio\uAudioStream.Windows.pas',
  uAutoVolume in '..\Libs\Audio\uAutoVolume.pas',
  uEchoFreeRecorder in '..\Libs\Audio\uEchoFreeRecorder.pas',
  uAudioRecorder in '..\Libs\SpeechToText\uAudioRecorder.pas',
  uLLM in '..\Libs\LLM\uLLM.pas',
  uLLM.Functions in '..\Libs\LLM\uLLM.Functions.pas',
  uAttributes in '..\Libs\LLM\uAttributes.pas',
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TfrmVoiceChat, frmVoiceChat);
  Application.Run;
end.
