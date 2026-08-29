unit uLLM.OpenAI;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EOpenAIError = class(ELLMException);

  TOpenAI = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function MaxTokensParamName: string; override;
    function SupportsStoreParam: Boolean; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
  end;

implementation

{ TOpenAI }

function TOpenAI.BaseURL: string;
begin
  Result := 'https://api.openai.com';
end;

function TOpenAI.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_OPENAI;
end;

class function TOpenAI.ErrorClass: ELLMExceptionClass;
begin
  Result := EOpenAIError;
end;

function TOpenAI.MaxTokensParamName: string;
begin
  // Newer OpenAI models reject the legacy max_tokens parameter
  Result := 'max_completion_tokens';
end;

function TOpenAI.SupportsStoreParam: Boolean;
begin
  Result := True;
end;

class function TOpenAI.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
