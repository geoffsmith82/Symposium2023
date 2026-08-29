unit uLLM.DeepSeek;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EDeepSeekError = class(ELLMException);

  TDeepSeek = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function ModelsResource: string; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
  end;

implementation

{ TDeepSeek }

function TDeepSeek.BaseURL: string;
begin
  Result := 'https://api.deepseek.com';
end;

function TDeepSeek.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_DEEPSEEK;
end;

class function TDeepSeek.ErrorClass: ELLMExceptionClass;
begin
  Result := EDeepSeekError;
end;

function TDeepSeek.ModelsResource: string;
begin
  Result := '/models';
end;

class function TDeepSeek.SupportsStructuredOutput: Boolean;
begin
  // DeepSeek API does not currently support json_schema response_format
  Result := False;
end;

end.
