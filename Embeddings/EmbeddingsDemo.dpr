program EmbeddingsDemo;

uses
  Vcl.Forms,
  ufrmEmbeddings in 'ufrmEmbeddings.pas' {frmEmbeddings},
  uGoogleCustomSearch in '..\Libs\Search\uGoogleCustomSearch.pas',
  uLLM.OpenAICompatible in '..\Libs\LLM\uLLM.OpenAICompatible.pas',
  uLLM.OpenAI in '..\Libs\LLM\uLLM.OpenAI.pas',
  uLLM in '..\Libs\LLM\uLLM.pas',
  udmEmbeddings in 'udmEmbeddings.pas' {dmEmbeddings: TDataModule},
  uLLM.Anthropic in '..\Libs\LLM\uLLM.Anthropic.pas',
  uLLM.Azure in '..\Libs\LLM\uLLM.Azure.pas',
  uLLM.Google.Gemini in '..\Libs\LLM\uLLM.Google.Gemini.pas',
  uLLM.Groq in '..\Libs\LLM\uLLM.Groq.pas',
  uLLM.X.Ai in '..\Libs\LLM\uLLM.X.Ai.pas',
  uLLM.OpenRouter in '..\Libs\LLM\uLLM.OpenRouter.pas',
  uLLM.DeepSeek in '..\Libs\LLM\uLLM.DeepSeek.pas',
  uLLM.HuggingFace in '..\Libs\LLM\uLLM.HuggingFace.pas',
  uLLM.Mistral in '..\Libs\LLM\uLLM.Mistral.pas',
  uLLM.Ollama in '..\Libs\LLM\uLLM.Ollama.pas',
  uEmbeddings in '..\Libs\Embeddings\uEmbeddings.pas',
  uEmbeddings.OpenAI in '..\Libs\Embeddings\uEmbeddings.OpenAI.pas',
  uEmbeddings.Microsoft.OpenAI in '..\Libs\Embeddings\uEmbeddings.Microsoft.OpenAI.pas',
  uAttributes in '..\Libs\LLM\uAttributes.pas',
  uLLM.Functions in '..\Libs\LLM\uLLM.Functions.pas',
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  uAPIKeyNameList in '..\Libs\ApiKeyStore\uAPIKeyNameList.pas',
  uEmbeddings.Ollama in '..\Libs\Embeddings\uEmbeddings.Ollama.pas',
  uImageGeneration in '..\Libs\ImageGeneration\uImageGeneration.pas',
  uDALLe2.DTO in '..\Libs\ImageGeneration\uDALLe2.DTO.pas',
  uImageGeneration.OpenAI in '..\Libs\ImageGeneration\uImageGeneration.OpenAI.pas',
  uImageGeneration.XAI in '..\Libs\ImageGeneration\uImageGeneration.XAI.pas',
  uImageGeneration.Replicate in '..\Libs\ImageGeneration\uImageGeneration.Replicate.pas',
  uLLM.OpenAI.Responses.Types in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.pas',
  uLLM.OpenAI.Responses.Streaming in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Streaming.pas',
  Intelligence.Types in '..\Libs\Intelligence\Intelligence.Types.pas',
  Intelligence.Providers in '..\Libs\Intelligence\Intelligence.Providers.pas',
  Intelligence.Providers.Builtin in '..\Libs\Intelligence\Intelligence.Providers.Builtin.pas',
  Intelligence.Connection in '..\Libs\Intelligence\Intelligence.Connection.pas',
  Intelligence.Chat in '..\Libs\Intelligence\Intelligence.Chat.pas',
  Intelligence.Embeddings in '..\Libs\Intelligence\Intelligence.Embeddings.pas',
  frmApiKeyStore in '..\Libs\ApiKeyStore\frmApiKeyStore.pas' {frmApiKeyStores};

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TdmEmbeddings, dmEmbeddings);
  Application.CreateForm(TfrmEmbeddings, frmEmbeddings);
  Application.Run;
end.
