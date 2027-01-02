program SpeechToTextDemo;

uses
  System.StartUpCopy,
  FMX.Forms,
  ufrmSpeechToText in 'ufrmSpeechToText.pas' {frmSpeechToText},
  // Cross-platform playback: including this unit replaces the default
  // Windows MCI player with FMX.Media, which also covers macOS/iOS/Android.
  uAudioPlayer in '..\Libs\Audio\uAudioPlayer.pas',
  uAudioPlayer.FMX in '..\Libs\Audio\uAudioPlayer.FMX.pas',
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  {$IFDEF MSWINDOWS}
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  {$ENDIF}
  {$IFDEF MACOS}
  ApiKeyStore.OSX in '..\Libs\ApiKeyStore\ApiKeyStore.OSX.pas',
  DW.Keychain.Mac in '..\Libs\ApiKeyStore\DW.Keychain.Mac.pas',
  {$ENDIF}
  {$IFDEF LINUX}
  ApiKeyStore.Linux in '..\Libs\ApiKeyStore\ApiKeyStore.Linux.pas',
  {$ENDIF}
  uAPIKeyNameList in '..\Libs\ApiKeyStore\uAPIKeyNameList.pas',
  Intelligence.Types in '..\Libs\Intelligence\Intelligence.Types.pas',
  Intelligence.Providers in '..\Libs\Intelligence\Intelligence.Providers.pas',
  Intelligence.Providers.Builtin in '..\Libs\Intelligence\Intelligence.Providers.Builtin.pas',
  Intelligence.Connection in '..\Libs\Intelligence\Intelligence.Connection.pas',
  Intelligence.Chat in '..\Libs\Intelligence\Intelligence.Chat.pas',
  Intelligence.Embeddings in '..\Libs\Intelligence\Intelligence.Embeddings.pas',
  Intelligence.Images in '..\Libs\Intelligence\Intelligence.Images.pas',
  Intelligence.Speech in '..\Libs\Intelligence\Intelligence.Speech.pas',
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
  uLLM.OpenAI.Responses.Types in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.pas',
  uLLM.X.Ai.Responses in '..\Libs\LLM\Responses\uLLM.X.Ai.Responses.pas',
  uLLM.Azure.Responses in '..\Libs\LLM\Responses\uLLM.Azure.Responses.pas',
  uLLM.OpenAI.Responses.Streaming in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Streaming.pas',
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
  uTTS in '..\Libs\TextToSpeech\uTTS.pas',
  uTTS.OpenAI in '..\Libs\TextToSpeech\uTTS.OpenAI.pas',
  uElevenLabs.Voices.DTO in '..\Libs\TextToSpeech\uElevenLabs.Voices.DTO.pas',
  uTTS.ElevenLabs in '..\Libs\TextToSpeech\uTTS.ElevenLabs.pas',
  uTTS.Microsoft.Cognitive.Voices.DTO in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.Voices.DTO.pas',
  uTTS.Microsoft.Cognitive in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.pas',
  uSTT in '..\Libs\SpeechToText\uSTT.pas',
  uSTT.OpenAI.Whisper.Online in '..\Libs\SpeechToText\uSTT.OpenAI.Whisper.Online.pas',
  uSTT.Microsoft in '..\Libs\SpeechToText\uSTT.Microsoft.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TfrmSpeechToText, frmSpeechToText);
  Application.Run;
end.
