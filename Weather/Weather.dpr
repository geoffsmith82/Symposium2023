program Weather;

uses
  Vcl.Forms,
  frmWeatherMain in 'frmWeatherMain.pas' {frmWeatherWindow},
  udmWeather in 'udmWeather.pas' {dmWeather: TDataModule},
  uXMLBOMPrecis in 'uXMLBOMPrecis.pas',
  SpeechLib_TLB in '..\Libs\TextToSpeech\SpeechLib_TLB.pas',
  uTTS.Amazon.Polly in '..\Libs\TextToSpeech\uTTS.Amazon.Polly.pas',
  uTTS in '..\Libs\TextToSpeech\uTTS.pas',
  uTTS.ElevenLabs in '..\Libs\TextToSpeech\uTTS.ElevenLabs.pas',
  uElevenLabs.Voices.DTO in '..\Libs\TextToSpeech\uElevenLabs.Voices.DTO.pas',
  uTTS.GoogleSpeech.DTO in '..\Libs\TextToSpeech\uTTS.GoogleSpeech.DTO.pas',
  uTTS.GoogleSpeech in '..\Libs\TextToSpeech\uTTS.GoogleSpeech.pas',
  uTTS.Microsoft.Cognitive in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.pas',
  uTTS.Microsoft.Cognitive.Voices.DTO in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.Voices.DTO.pas',
  uTTS.Windows.Engine in '..\Libs\TextToSpeech\uTTS.Windows.Engine.pas',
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
  uAudioPlayer in '..\Libs\Audio\uAudioPlayer.pas',
  uTTS.OpenAI in '..\Libs\TextToSpeech\uTTS.OpenAI.pas',
  uSTT in '..\Libs\SpeechToText\uSTT.pas',
  uSTT.OpenAI.Whisper.Online in '..\Libs\SpeechToText\uSTT.OpenAI.Whisper.Online.pas',
  uSTT.Microsoft in '..\Libs\SpeechToText\uSTT.Microsoft.pas',
  uImageGeneration.Replicate in '..\Libs\ImageGeneration\uImageGeneration.Replicate.pas',
  Intelligence.Types in '..\Libs\Intelligence\Intelligence.Types.pas',
  Intelligence.Providers in '..\Libs\Intelligence\Intelligence.Providers.pas',
  Intelligence.Providers.Builtin in '..\Libs\Intelligence\Intelligence.Providers.Builtin.pas',
  Intelligence.Connection in '..\Libs\Intelligence\Intelligence.Connection.pas',
  Intelligence.Chat in '..\Libs\Intelligence\Intelligence.Chat.pas',
  REST.Authenticator.EnhancedOAuth in '..\Libs\REST.Authenticator.EnhancedOAuth.pas',
  uLLM in '..\Libs\LLM\uLLM.pas',
  uAIRequest in '..\Libs\LLM\uAIRequest.pas',
  uAttributes in '..\Libs\LLM\uAttributes.pas',
  uLLM.Functions in '..\Libs\LLM\uLLM.Functions.pas',
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  uAPIKeyNameList in '..\Libs\ApiKeyStore\uAPIKeyNameList.pas',
  frmApiKeyStore in '..\Libs\ApiKeyStore\frmApiKeyStore.pas' {frmApiKeyStores};

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TfrmWeatherWindow, frmWeatherWindow);
  Application.Run;
end.

