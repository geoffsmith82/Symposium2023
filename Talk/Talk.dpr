program Talk;

uses
  System.StartUpCopy,
  FMX.Forms,
  ufrmTalk in 'ufrmTalk.pas' {frmTalk},
  uTTS.Amazon.Polly in '..\Libs\TextToSpeech\uTTS.Amazon.Polly.pas',
  uTTS.Coqui in '..\Libs\TextToSpeech\uTTS.Coqui.pas',
  uTTS.ElevenLabs in '..\Libs\TextToSpeech\uTTS.ElevenLabs.pas',
  uTTS.GoogleSpeech.DTO in '..\Libs\TextToSpeech\uTTS.GoogleSpeech.DTO.pas',
  uTTS.GoogleSpeech in '..\Libs\TextToSpeech\uTTS.GoogleSpeech.pas',
  uTTS.Microsoft.Cognitive in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.pas',
  uTTS.Microsoft.Cognitive.Voices.DTO in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.Voices.DTO.pas',
  uTTS.OpenAI in '..\Libs\TextToSpeech\uTTS.OpenAI.pas',
  uTTS in '..\Libs\TextToSpeech\uTTS.pas',
  {$IFDEF MSWINDOWS}
  uTTS.Windows.Engine in '..\Libs\TextToSpeech\uTTS.Windows.Engine.pas',
  {$ENDIF}
  uLLM in '..\Libs\LLM\uLLM.pas',
  uAIRequest in '..\Libs\LLM\uAIRequest.pas',
  uLLM.Functions in '..\Libs\LLM\uLLM.Functions.pas',
  uAttributes in '..\Libs\LLM\uAttributes.pas',
  uLLM.OpenAICompatible in '..\Libs\LLM\uLLM.OpenAICompatible.pas',
  uLLM.OpenAI in '..\Libs\LLM\uLLM.OpenAI.pas',
  uLLM.Anthropic in '..\Libs\LLM\uLLM.Anthropic.pas',
  uLLM.Bedrock in '..\Libs\LLM\uLLM.Bedrock.pas',
  uLLM.Azure in '..\Libs\LLM\uLLM.Azure.pas',
  uLLM.Google.Gemini in '..\Libs\LLM\uLLM.Google.Gemini.pas',
  uLLM.Groq in '..\Libs\LLM\uLLM.Groq.pas',
  uLLM.X.Ai in '..\Libs\LLM\uLLM.X.Ai.pas',
  uLLM.OpenRouter in '..\Libs\LLM\uLLM.OpenRouter.pas',
  uLLM.DeepSeek in '..\Libs\LLM\uLLM.DeepSeek.pas',
  uLLM.HuggingFace in '..\Libs\LLM\uLLM.HuggingFace.pas',
  uLLM.Mistral in '..\Libs\LLM\uLLM.Mistral.pas',
  uLLM.Ollama in '..\Libs\LLM\uLLM.Ollama.pas',
  uAudioPlayer in '..\Libs\Audio\uAudioPlayer.pas',
  // Windows uses the built-in MCI player; macOS gets NSSound, which avoids
  // FMX.Media's dependency on the AVRouting framework that a default Delphi
  // macOS SDK import does not copy.
  {$IFDEF MACOS}
  uAudioPlayer.Mac in '..\Libs\Audio\uAudioPlayer.Mac.pas',
  {$ENDIF}
  uSTT in '..\Libs\SpeechToText\uSTT.pas',
  uSTT.OpenAI.Whisper.Online in '..\Libs\SpeechToText\uSTT.OpenAI.Whisper.Online.pas',
  uSTT.Microsoft in '..\Libs\SpeechToText\uSTT.Microsoft.pas',
  uElevenLabs.Voices.DTO in '..\Libs\TextToSpeech\uElevenLabs.Voices.DTO.pas',
  uEmbeddings in '..\Libs\Embeddings\uEmbeddings.pas',
  uEmbeddings.OpenAI in '..\Libs\Embeddings\uEmbeddings.OpenAI.pas',
  uEmbeddings.Microsoft.OpenAI in '..\Libs\Embeddings\uEmbeddings.Microsoft.OpenAI.pas',
  uEmbeddings.Ollama in '..\Libs\Embeddings\uEmbeddings.Ollama.pas',
  uImageGeneration in '..\Libs\ImageGeneration\uImageGeneration.pas',
  uDALLe2.DTO in '..\Libs\ImageGeneration\uDALLe2.DTO.pas',
  uImageGeneration.OpenAI in '..\Libs\ImageGeneration\uImageGeneration.OpenAI.pas',
  uImageGeneration.XAI in '..\Libs\ImageGeneration\uImageGeneration.XAI.pas',
  uImageGeneration.Recraft in '..\Libs\ImageGeneration\uImageGeneration.Recraft.pas',
  uImageGeneration.Replicate in '..\Libs\ImageGeneration\uImageGeneration.Replicate.pas',
  uLLM.OpenAI.Responses.Types in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.pas',
  uLLM.X.Ai.Responses in '..\Libs\LLM\Responses\uLLM.X.Ai.Responses.pas',
  uLLM.Azure.Responses in '..\Libs\LLM\Responses\uLLM.Azure.Responses.pas',
  uLLM.OpenAI.Responses.Streaming in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Streaming.pas',
  Intelligence.Types in '..\Libs\Intelligence\Intelligence.Types.pas',
  Intelligence.Providers in '..\Libs\Intelligence\Intelligence.Providers.pas',
  Intelligence.Providers.Builtin in '..\Libs\Intelligence\Intelligence.Providers.Builtin.pas',
  Intelligence.Connection in '..\Libs\Intelligence\Intelligence.Connection.pas',
  Intelligence.Chat in '..\Libs\Intelligence\Intelligence.Chat.pas',
  Intelligence.Speech in '..\Libs\Intelligence\Intelligence.Speech.pas',
  REST.Authenticator.EnhancedOAuth in '..\Libs\REST.Authenticator.EnhancedOAuth.pas',
  uBrowserSignIn in '..\Libs\uBrowserSignIn.pas',
  uGoogleSignIn in '..\Libs\uGoogleSignIn.pas',
  {$IFDEF MSWINDOWS}
  SpeechLib_TLB in '..\Libs\TextToSpeech\SpeechLib_TLB.pas', // SAPI type library
  {$ENDIF}
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  FMX.frmApiKeyStore in '..\Libs\ApiKeyStore\FMX.frmApiKeyStore.pas' {frmApiKeyStores},
  // ApiKeyStore picks its platform implementation itself; list them here so
  // each is part of the project on the platform that uses it.
  {$IFDEF MSWINDOWS}
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  {$ENDIF}
  {$IFDEF MACOS}
  ApiKeyStore.OSX in '..\Libs\ApiKeyStore\ApiKeyStore.OSX.pas',
  DW.Keychain.Mac in '..\Libs\ApiKeyStore\DW.Keychain.Mac.pas',
  {$ENDIF}
  {$IFDEF ANDROID}
  ApiKeyStore.Android in '..\Libs\ApiKeyStore\ApiKeyStore.Android.pas',
  {$ENDIF}
  uAPIKeyNameList in '..\Libs\ApiKeyStore\uAPIKeyNameList.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TfrmTalk, frmTalk);
  Application.Run;
end.


