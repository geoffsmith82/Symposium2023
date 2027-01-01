unit uLLM.Azure;

interface
uses
  System.Classes,
  System.JSON,
  System.SysUtils,
  System.Generics.Collections,
  System.Net.URLClient,
  System.Net.HttpClient,
  REST.Client,
  REST.Types,
  REST.Json,
  uLLM,
  uLLM.OpenAICompatible
  ;

const
  AZURE_OPENAI_API_VERSION = '2024-10-21'; // for the list of models; chat uses the v1 API

type
  EAzureOpenAIError = class(ELLMException);

  TCapabilities = class
    fine_tune: Boolean;
    inference: Boolean;
    completion: Boolean;
    chat_completion: Boolean;
    embeddings: Boolean;
  end;

  TDeprecation = class
    fine_tune: Int64;
    inference: Int64;
  end;

  TModelData = class
    capabilities: TCapabilities;
    lifecycle_status: string;
    deprecation: TDeprecation;
    id: string;
    status: string;
    created_at: Int64;
    updated_at: Int64;
    object_type: string;
    constructor Create;
    destructor Destroy; override;
  end;

  TModelsResponse = class
    data: TArray<TModelData>;
    destructor Destroy; override;
  end;

  TMicrosoftOpenAI = class(TOpenAICompatibleLLM)
  private
    FEndpoint : string;
    FDeploymentId: string;
    function GetAzureModels: TModelsResponse;
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function ChatCompletionsResource: string; override;
    function MaxTokensParamName: string; override;
    function BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject; override;
    // Azure authenticates with an api-key header, not a Bearer token
    procedure ConfigureStreamRequest(ARequest: IHTTPRequest); override;
    procedure CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse); override;
    // Azure error bodies use "code" rather than "type"
    procedure HandleErrorResponse(AResponse: TRESTResponse); override;
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  public
    constructor Create(const APIKey: string; const Endpoint: string; const DeploymentId: string);
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
    property Endpoint: string read FEndpoint;
    property DeploymentId: string read FDeploymentId write FDeploymentId;
  end;

implementation

{ TMicrosoftOpenAI }

constructor TMicrosoftOpenAI.Create(const APIKey: string; const Endpoint: string; const DeploymentId: string);
begin
  inherited Create(APIKey);
  FEndpoint := Endpoint;
  FDeploymentId := DeploymentId;
end;

function TMicrosoftOpenAI.BaseURL: string;
begin
  Result := FEndpoint.TrimRight(['/']); // the portal shows it with a slash
end;

function TMicrosoftOpenAI.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_AZURE;
end;

class function TMicrosoftOpenAI.ErrorClass: ELLMExceptionClass;
begin
  Result := EAzureOpenAIError;
end;

function TMicrosoftOpenAI.ChatCompletionsResource: string;
begin
  Result := '/openai/v1/chat/completions';
end;

function TMicrosoftOpenAI.MaxTokensParamName: string;
begin
  // Reasoning models, which replace gpt-4o, do not accept max_tokens
  Result := 'max_completion_tokens';
end;

function TMicrosoftOpenAI.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  // The v1 API finds the deployment by the model name in the body
  if FDeploymentId <> '' then
    ChatConfig.model := FDeploymentId;
  Result := inherited BuildRequestBodyJSON(ChatConfig, AMessages);
end;

procedure TMicrosoftOpenAI.ConfigureStreamRequest(ARequest: IHTTPRequest);
begin
  ARequest.AddHeader('api-key', FAPIKey);
end;

procedure TMicrosoftOpenAI.CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse);
begin
  AClient := TRESTClient.Create(nil);
  ARequest := TRESTRequest.Create(nil);
  AResponse := TRESTResponse.Create(nil);

  AClient.BaseURL := BaseURL;
  AClient.Accept := 'application/json';
  AClient.AcceptCharset := 'UTF-8';

  ARequest.Client := AClient;
  ARequest.Response := AResponse;
  ARequest.Method := TRESTRequestMethod.rmPOST;
  ARequest.Timeout := 80000;
  ARequest.Resource := ChatCompletionsResource;
  ARequest.Params.AddItem('Content-Type', 'application/json', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  ARequest.AddParameter('api-key', FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER);
  NotifyRESTClientCreated(AClient, ARequest);
end;

procedure TMicrosoftOpenAI.HandleErrorResponse(AResponse: TRESTResponse);
var
  LJSONResponse: TJSONObject;
  LJSONMsg: TJSONObject;
begin
  LJSONResponse := TJSONObject.ParseJSONValue(AResponse.Content) as TJSONObject;
  if Assigned(LJSONResponse) then
  try
    if LJSONResponse.TryGetValue<TJSONObject>('error', LJSONMsg) then
      raise EAzureOpenAIError.CreateFmt(
        LJSONMsg.GetValue<string>('code', ''),
        AResponse.StatusCode,
        LJSONMsg.GetValue<string>('message', AResponse.StatusText))
    else
      raise EAzureOpenAIError.CreateFmt('', AResponse.StatusCode, AResponse.StatusText);
  finally
    LJSONResponse.Free;
  end
  else
    raise EAzureOpenAIError.CreateFmt('', AResponse.StatusCode, AResponse.StatusText);
end;

class function TMicrosoftOpenAI.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if Result <> '' then
    Result := 'Azure only accepts plain text documents here. The AzureResponses provider accepts PDF files';
end;

function TMicrosoftOpenAI.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  // AModel is the name of the deployment, often that of its model.
  // Microsoft's own pages disagree about temperature, top_p and the penalties
  // on GPT-6, so this follows what OpenAI's models do.
  Result := inherited SettingProblem(ASetting, AModel);
  if Result = '' then
    Result := OpenAIModelProblem(ASetting, AModel);
end;

class function TMicrosoftOpenAI.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

function TMicrosoftOpenAI.GetAzureModels: TModelsResponse;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJsonResponse: TJSONObject;
  LJSONValue: TJSONValue;
begin
  Result := nil;
  LRestClient := TRESTClient.Create(nil);
  LRestRequest := TRESTRequest.Create(nil);
  LRestResponse := TRESTResponse.Create(nil);

  try
    LRestClient.BaseURL := FEndpoint;
    LRestClient.Accept := 'application/json';
    LRestClient.AcceptCharset := 'UTF-8';

    LRestRequest.Client := LRestClient;
    LRestRequest.Response := LRestResponse;
    LRestRequest.Method := rmGET;
    LRestRequest.Resource := 'openai/models';
    LRestRequest.Params.AddItem('api-version', AZURE_OPENAI_API_VERSION, TRESTRequestParameterKind.pkQUERY);
    LRestRequest.AddParameter('api-key', FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER);

    NotifyRESTClientCreated(LRestClient, LRestRequest);
    ExecuteRequest(LRestRequest);

    if LRestResponse.StatusCode = 200 then
    begin
      LJSONValue := TJSONObject.ParseJSONValue(LRestResponse.Content);
      try
        if LJSONValue is TJSONObject then
        begin
          LJsonResponse := LJSONValue as TJSONObject;
          Result := TJSON.JsonToObject<TModelsResponse>(LJsonResponse);
        end;
      finally
        LJSONValue.Free;
      end;
    end
    else
      raise EAzureOpenAIError.CreateFmt('', LRestResponse.StatusCode, LRestResponse.StatusText);
  finally
    LRestClient.Free;
    LRestRequest.Free;
    LRestResponse.Free;
  end;
end;

function TMicrosoftOpenAI.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  LModelList : TModelsResponse;
  LModelObj: TBaseModelInfo;
  LModelData: TModelData;
begin
  Result := FModelInfo;
  if FModelInfo.Count <> 0 then
    Exit;

  LModelList := GetAzureModels;
  try
    if Assigned(LModelList) then
      for LModelData in LModelList.data do
      begin
        LModelObj := TBaseModelInfo.Create;
        LModelObj.modelName := LModelData.id;
        FModelInfo.Add(LModelObj);
      end;
  finally
    FreeAndNil(LModelList);
  end;
end;

{ TModelData }

constructor TModelData.Create;
begin

end;

destructor TModelData.Destroy;
begin
  FreeAndNil(capabilities);
  FreeAndNil(deprecation);
end;

{ TModelsResponse }

destructor TModelsResponse.Destroy;
var
  i : Integer;
begin
  for i := 0 to High(data) do
  begin
    FreeAndNil(data[i]);
  end;
end;

end.
