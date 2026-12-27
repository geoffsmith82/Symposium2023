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
    function UserParamName: string; override;
  public
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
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

function THuggingFaceLLM.UserParamName: string;
begin
  Result := ''; // none documented
end;

function THuggingFaceLLM.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  if ASetting = csN then
    Result := NO_SUCH_SETTING;
end;

class function THuggingFaceLLM.ErrorClass: ELLMExceptionClass;
begin
  Result := EHuggingFaceError;
end;

end.
