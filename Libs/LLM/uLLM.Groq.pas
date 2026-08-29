unit uLLM.Groq;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EGroqError = class(ELLMException);

  TGroqLLM = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
  end;

implementation

{ TGroqLLM }

function TGroqLLM.BaseURL: string;
begin
  Result := 'https://api.groq.com/openai/';
end;

function TGroqLLM.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_GROQ;
end;

class function TGroqLLM.ErrorClass: ELLMExceptionClass;
begin
  Result := EGroqError;
end;

class function TGroqLLM.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
