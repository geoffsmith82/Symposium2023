unit uLLM.OpenRouter;

interface

uses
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
  public
    class function SupportsStructuredOutput: Boolean; override;
  end;

implementation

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

class function TOpenRouter.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
