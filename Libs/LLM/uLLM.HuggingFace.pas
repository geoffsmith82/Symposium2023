unit uLLM.HuggingFace;

interface

uses
  System.Generics.Collections,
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
    // HuggingFace has no OpenAI-style /models listing on the inference host,
    // so a small curated list is returned instead.
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  end;

implementation

{ THuggingFaceLLM }

function THuggingFaceLLM.BaseURL: string;
begin
  Result := 'https://api-inference.huggingface.co';
end;

function THuggingFaceLLM.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_HUGGINGFACE;
end;

class function THuggingFaceLLM.ErrorClass: ELLMExceptionClass;
begin
  Result := EHuggingFaceError;
end;

function THuggingFaceLLM.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  LModel: TBaseModelInfo;
begin
  {TODO: Convert to a REST API call against the HF hub}

  FModelInfo.Clear;
  LModel := TBaseModelInfo.Create;
  LModel.ModelName := DEFAULT_MODEL_HUGGINGFACE;
  FModelInfo.Add(LModel);

  LModel := TBaseModelInfo.Create;
  LModel.ModelName := 'meta-llama/Llama-3.2-1B-Instruct';
  FModelInfo.Add(LModel);

  LModel := TBaseModelInfo.Create;
  LModel.ModelName := 'mistralai/Mistral-7B-Instruct-v0.3';
  FModelInfo.Add(LModel);

  Result := FModelInfo;
end;

end.
