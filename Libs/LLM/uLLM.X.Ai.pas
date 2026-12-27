unit uLLM.X.Ai;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EXAiError = class(ELLMException);

  TXGrokAI = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function MaxTokensParamName: string; override;
    function UseStrictFunctionSchema: Boolean; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
  end;

implementation

{ TXGrokAI }

function TXGrokAI.BaseURL: string;
begin
  Result := 'https://api.x.ai';
end;

function TXGrokAI.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_XAI;
end;

class function TXGrokAI.ErrorClass: ELLMExceptionClass;
begin
  Result := EXAiError;
end;

function TXGrokAI.UseStrictFunctionSchema: Boolean;
begin
  Result := False;
end;

function TXGrokAI.MaxTokensParamName: string;
begin
  Result := 'max_completion_tokens';
end;

class function TXGrokAI.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if Result <> '' then
    Result := 'Grok only accepts plain text documents here. The XAIResponses provider accepts PDF files';
end;

class function TXGrokAI.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
