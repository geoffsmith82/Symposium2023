unit uLLM.Azure.Responses;

// Azure OpenAI through the Responses API. Unlike chat completions, which
// TMicrosoftOpenAI uses, it reads PDF files and lets GPT-6 models call
// functions.
//
//   https://learn.microsoft.com/azure/foundry/openai/how-to/responses
//   https://learn.microsoft.com/azure/foundry/openai/how-to/reasoning
//
// Testing needed: written from the documentation and not yet tried with a
// real Azure resource.

interface

uses
  System.JSON,
  System.Net.URLClient,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types
  ;

type
  EAzureResponsesError = class(EOpenAIResponsesError);

  TAzureResponses = class(TOpenAIResponses)
  private
    FDeploymentId: string;
  protected
    function ResponsesResource: string; override;
    function FilesResource: string; override;
    function AuthHeader: TNetHeader; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function CreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject; override;
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  public
    constructor Create(const APIKey, AEndpoint, ADeploymentId: string);
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
    // Used instead of the model name. When empty, the model name is used, and
    // has to be the name of a deployment.
    property DeploymentId: string read FDeploymentId write FDeploymentId;
  end;

implementation

uses
  System.SysUtils,
  uLLM.Azure;

{ TAzureResponses }

constructor TAzureResponses.Create(const APIKey, AEndpoint, ADeploymentId: string);
begin
  inherited Create(APIKey);
  BaseURL := AEndpoint.TrimRight(['/']); // the portal shows it with a slash
  FDeploymentId := ADeploymentId;
end;

function TAzureResponses.ResponsesResource: string;
begin
  Result := '/openai/v1/responses';
end;

function TAzureResponses.FilesResource: string;
begin
  Result := '/openai/v1/files';
end;

function TAzureResponses.AuthHeader: TNetHeader;
begin
  Result := TNetHeader.Create('api-key', FAPIKey);
end;

class function TAzureResponses.ErrorClass: ELLMExceptionClass;
begin
  Result := EAzureResponsesError;
end;

class function TAzureResponses.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if Result = '' then
    Result := PDFOnlyProblem(AAttachment, 'Azure');
end;

function TAzureResponses.CreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject;
var
  LModel: string;
begin
  LModel := FDeploymentId;
  if LModel = '' then
    LModel := AParams.Model;
  if LModel = '' then
    LModel := DEFAULT_MODEL_AZURE;
  Result := inherited CreateBody(AParams, AStream);
  Result.RemovePair('model').Free;
  Result.AddPair('model', LModel);
end;

function TAzureResponses.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  LChat: TMicrosoftOpenAI;
  LModel, LCopy: TBaseModelInfo;
begin
  Result := FModelInfo;
  if FModelInfo.Count > 0 then
    Exit;
  LChat := TMicrosoftOpenAI.Create(FAPIKey, BaseURL, FDeploymentId);
  try
    for LModel in LChat.ModelInfo do
    begin
      LCopy := TBaseModelInfo.Create;
      FModelInfo.Add(LCopy);
      LCopy.modelName := LModel.modelName;
      LCopy.version := LModel.version;
    end;
  finally
    LChat.Free;
  end;
end;

end.
