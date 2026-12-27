unit uLLM.OpenRouter;

interface

uses
  System.JSON,
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EOpenRouterError = class(ELLMException);

  TOpenRouter = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function MaxTokensParamName: string; override;
    function ChatCompletionsResource: string; override;
    function ModelsResource: string; override;
    function DocumentPart(AAttachment: TChatAttachment): TJSONObject; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // Works with every model. When the model cannot read a PDF itself,
    // OpenRouter converts it with mistral-ocr and charges for each page.
    // https://openrouter.ai/docs/guides/overview/multimodal/pdfs
    class function SupportsDocuments: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
  end;

implementation

uses
  System.SysUtils;

{ TOpenRouter }

function TOpenRouter.BaseURL: string;
begin
  Result := 'https://openrouter.ai';
end;

function TOpenRouter.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_OPENROUTER;
end;

class function TOpenRouter.ErrorClass: ELLMExceptionClass;
begin
  Result := EOpenRouterError;
end;

function TOpenRouter.ChatCompletionsResource: string;
begin
  Result := '/api/v1/chat/completions';
end;

function TOpenRouter.ModelsResource: string;
begin
  Result := '/api/v1/models';
end;

function TOpenRouter.MaxTokensParamName: string;
begin
  Result := 'max_completion_tokens';
end;

class function TOpenRouter.SupportsDocuments: Boolean;
begin
  Result := True;
end;

class function TOpenRouter.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if (Result <> '') or AAttachment.IsTextDocument then
    Exit;
  if AAttachment.data.IsEmpty then
    Result := 'OpenRouter needs the file itself, not a web address'
  else if not SameText(AAttachment.mimeType, MIME_PDF) then
    Result := 'OpenRouter accepts PDF and plain text files';
end;

function TOpenRouter.DocumentPart(AAttachment: TChatAttachment): TJSONObject;
begin
  CheckDocument(AAttachment);
  Result := FileDataPart(AAttachment);
end;

function TOpenRouter.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  // When a model does not support a setting, OpenRouter leaves it out itself
  Result := inherited SettingProblem(ASetting, AModel);
  case ASetting of
    csTopK: Result := '';
    csN: Result := NO_SUCH_SETTING;
  end;
  // It does so without saying, but these are known
  if (Result = '') and AModel.StartsWith('openai/') then
    Result := OpenAIModelProblem(ASetting, AModel.Substring(Length('openai/')));
end;

class function TOpenRouter.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
