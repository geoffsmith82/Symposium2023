unit uLLM.HuggingFace;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EHuggingFaceError = class(ELLMException);

  THuggingFaceLLM = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
  end;

implementation

{ THuggingFaceLLM }

function THuggingFaceLLM.BaseURL: string;
begin
  Result := 'https://router.huggingface.co';
end;

function THuggingFaceLLM.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_HUGGINGFACE;
end;

class function THuggingFaceLLM.ErrorClass: ELLMExceptionClass;
begin
  Result := EHuggingFaceError;
end;

end.
