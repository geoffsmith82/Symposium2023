program IntelligenceDemoFMX;

uses
  System.StartUpCopy,
  FMX.Forms,
  ufrmIntelligenceDemoFMX in 'ufrmIntelligenceDemoFMX.pas' {frmIntelligenceDemoFMX},
  FMX.frmApiKeyStore in '..\..\Libs\ApiKeyStore\FMX.frmApiKeyStore.pas' {frmApiKeyStores},
  ApiKeyStore in '..\..\Libs\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  uAPIKeyNameList in '..\..\Libs\ApiKeyStore\uAPIKeyNameList.pas',
  Intelligence.Types in '..\..\Libs\Intelligence\Intelligence.Types.pas',
  Intelligence.Providers in '..\..\Libs\Intelligence\Intelligence.Providers.pas',
  Intelligence.Providers.Builtin in '..\..\Libs\Intelligence\Intelligence.Providers.Builtin.pas',
  Intelligence.Connection in '..\..\Libs\Intelligence\Intelligence.Connection.pas',
  Intelligence.Chat in '..\..\Libs\Intelligence\Intelligence.Chat.pas',
  Intelligence.Embeddings in '..\..\Libs\Intelligence\Intelligence.Embeddings.pas',
  uLLM in '..\..\Libs\LLM\uLLM.pas',
  uLLM.Functions in '..\..\Libs\LLM\uLLM.Functions.pas',
  uAttributes in '..\..\Libs\LLM\uAttributes.pas',
  uLLM.OpenAICompatible in '..\..\Libs\LLM\uLLM.OpenAICompatible.pas',
  uLLM.OpenAI in '..\..\Libs\LLM\uLLM.OpenAI.pas',
  uLLM.OpenAI.Responses.Types in '..\..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\..\Libs\LLM\Responses\uLLM.OpenAI.Responses.pas',
  uLLM.OpenAI.Responses.Streaming in '..\..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Streaming.pas',
  uLLM.Anthropic in '..\..\Libs\LLM\uLLM.Anthropic.pas',
  uLLM.Azure in '..\..\Libs\LLM\uLLM.Azure.pas',
  uLLM.Google.Gemini in '..\..\Libs\LLM\uLLM.Google.Gemini.pas',
  uLLM.Groq in '..\..\Libs\LLM\uLLM.Groq.pas',
  uLLM.X.Ai in '..\..\Libs\LLM\uLLM.X.Ai.pas',
  uLLM.OpenRouter in '..\..\Libs\LLM\uLLM.OpenRouter.pas',
  uLLM.DeepSeek in '..\..\Libs\LLM\uLLM.DeepSeek.pas',
  uLLM.HuggingFace in '..\..\Libs\LLM\uLLM.HuggingFace.pas',
  uLLM.Mistral in '..\..\Libs\LLM\uLLM.Mistral.pas',
  uLLM.Ollama in '..\..\Libs\LLM\uLLM.Ollama.pas',
  uEmbeddings in '..\..\Libs\Embeddings\uEmbeddings.pas',
  uEmbeddings.OpenAI in '..\..\Libs\Embeddings\uEmbeddings.OpenAI.pas',
  uEmbeddings.Microsoft.OpenAI in '..\..\Libs\Embeddings\uEmbeddings.Microsoft.OpenAI.pas',
  uEmbeddings.Ollama in '..\..\Libs\Embeddings\uEmbeddings.Ollama.pas',
  uImageGeneration in '..\..\Libs\ImageGeneration\uImageGeneration.pas',
  uDALLe2.DTO in '..\..\Libs\ImageGeneration\uDALLe2.DTO.pas',
  uImageGeneration.OpenAI in '..\..\Libs\ImageGeneration\uImageGeneration.OpenAI.pas',
  uImageGeneration.XAI in '..\..\Libs\ImageGeneration\uImageGeneration.XAI.pas',
  uImageGeneration.Replicate in '..\..\Libs\ImageGeneration\uImageGeneration.Replicate.pas',
  Intelligence.Images in '..\..\Libs\Intelligence\Intelligence.Images.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TfrmIntelligenceDemoFMX, frmIntelligenceDemoFMX);
  Application.Run;
end.
