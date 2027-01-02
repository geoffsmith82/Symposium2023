unit uLLM.OpenAI.Responses;

interface

uses
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.Math,
  System.Generics.Collections,
  System.Net.HttpClient,
  System.Net.URLClient,
  System.Net.Mime,
  REST.Client,
  REST.Types,
  uLLM,
  uLLM.Functions,
  uLLM.OpenAI.Responses.Types
  ;

type
  EOpenAIResponsesError = class(ELLMException);

  // Also the base class for the other providers of this API: see
  // uLLM.X.Ai.Responses and uLLM.Azure.Responses
  TOpenAIResponses = class(TBaseLLM)
  protected
    // --- what differs between providers ---
    function ResponsesResource: string; virtual;
    function FilesResource: string; virtual;
    function AuthHeader: TNetHeader; virtual;
    class function ErrorClass: ELLMExceptionClass; virtual;
    function UseStrictFunctionSchema: Boolean; virtual;
    // The request body; the last chance to change it
    function CreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject; virtual;
    // Adds a document that is not plain text
    procedure AddDocument(AItem: TResponseInputItem; AAttachment: TChatAttachment); virtual;
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  private
    FBaseURL: string;
    procedure CreateRESTClientAndRequest(const AMethod: TRESTRequestMethod;
      const AResource: string; out AClient: TRESTClient;
      out ARequest: TRESTRequest; out AResponse: TRESTResponse);
    procedure HandleErrorResponse(AResponse: TRESTResponse);
    function ExecuteAndParse(ARequest: TRESTRequest; AResponse: TRESTResponse): TResponseObject;
    function InvokeFunctionCall(AItem: TResponseOutputItem): string;
    // Prepares AParams for the request that carries function results. AOutput
    // is the output of the response that asked for them.
    procedure ContinueFrom(AParams: TResponseCreateParams; const AResponseID: string; AOutput: TJSONArray);
    // Translates the generic chat contract into Responses API params
    // (shared by ChatCompletion and ChatCompletionStream); caller owns the
    // result.
    function BuildParamsFromChat(const ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TResponseCreateParams;
  public
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    procedure PopulateToolsFromRegistry(AParams: TResponseCreateParams);
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    class function BuildCreateBody(AParams: TResponseCreateParams; AStream: Boolean = False): TJSONObject;

    function CreateResponse(AParams: TResponseCreateParams): TResponseObject;
    // Runs CreateResponse, invokes any function_call output items via
    // Functions, feeds the outputs back using previous_response_id (or by
    // sending the whole conversation again when Store is off), and
    // repeats until the model produces a response with no function_call
    // items. Raises an error when the model still asks for functions after
    // AMaxIterations rounds of them; 0 means MaxToolCallDepth.
    // Caller owns the returned TResponseObject.
    function RunWithTools(AParams: TResponseCreateParams; const AMaxIterations: Integer = 0): TResponseObject;
    function RetrieveResponse(const AResponseID: string): TResponseObject;
    procedure DeleteResponse(const AResponseID: string);
    function CancelResponse(const AResponseID: string): TResponseObject;
    function ListInputItems(const AResponseID: string;
      const ALimit: Integer = 20;
      const AAfter: string = '';
      const ABefore: string = ''): TResponseInputItemList; // ABefore: not in the API, ignored
    // Uploads a file via the Files API and returns its file_id, for use with
    // TResponseInputItem.AddFile (e.g. PDFs as input_file content parts).
    // Azure does not accept 'user_data': use 'assistants' there.
    function UploadFile(const AFilePath: string; const APurpose: string = 'user_data'): string;

    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; override;
    // SSE streaming via TOpenAIResponsesStream. Falls back to the base
    // single-chunk behaviour while functions are registered (the tool loop
    // needs whole responses).
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    function Completion(const AQuestion, AModel: string): string; override;
    class function SupportsStructuredOutput: Boolean; override;
    // PDF, Office and other files, as data or by address
    // https://developers.openai.com/api/docs/guides/file-inputs
    class function SupportsDocuments: Boolean; override;
    // Server-side conversation state: ChatCompletion honors
    // TChatSettings.PreviousResponseID (chains onto that stored response,
    // forcing store=true) and returns the new response id in Log_Id.
    // Stateless here - callers own the id, so many sessions can fork off
    // one stored context.
    class function SupportsServerSideHistory: Boolean; override;

    property BaseURL: string read FBaseURL write FBaseURL;
  end;

implementation

uses
  uLLM.OpenAI.Responses.Streaming; // implementation-level: Streaming's own
                                   // implementation uses this unit back

type
  // A function_call accumulated from streaming deltas.
  TResponsesPendingCall = record
    CallID: string;
    Name: string;
    Args: string;
  end;

{ TOpenAIResponses }

constructor TOpenAIResponses.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FBaseURL := 'https://api.openai.com';
  FFunctions := NewFunctionRegistry;
end;

destructor TOpenAIResponses.Destroy;
begin
  FreeAndNil(FFunctions);
  inherited;
end;

function TOpenAIResponses.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  if ASetting in [csTopK, csSeed, csN, csStop, csPresencePenalty, csFrequencyPenalty] then
    Result := 'the Responses API has no such setting';
  if Result = '' then
    Result := OpenAIModelProblem(ASetting, AModel);
end;

function TOpenAIResponses.ResponsesResource: string;
begin
  Result := '/v1/responses';
end;

function TOpenAIResponses.FilesResource: string;
begin
  Result := '/v1/files';
end;

function TOpenAIResponses.AuthHeader: TNetHeader;
begin
  Result := TNetHeader.Create('Authorization', 'Bearer ' + FAPIKey);
end;

class function TOpenAIResponses.ErrorClass: ELLMExceptionClass;
begin
  Result := EOpenAIResponsesError;
end;

function TOpenAIResponses.UseStrictFunctionSchema: Boolean;
begin
  Result := True;
end;

function TOpenAIResponses.CreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject;
begin
  Result := BuildCreateBody(AParams, AStream);
end;

procedure TOpenAIResponses.AddDocument(AItem: TResponseInputItem; AAttachment: TChatAttachment);
begin
  if AAttachment.data <> '' then
    AItem.AddFileData(AAttachment.FileName, AAttachment.DataURL)
  else
    AItem.AddFileURL(AAttachment.url);
end;

function TOpenAIResponses.GetModelInfo: TObjectList<TBaseModelInfo>;
const
  // Minimal static list of Responses-API-capable models. The real /v1/models
  // endpoint returns everything including embeddings/audio models, so this
  // keeps the list focused on models you'd actually pass to CreateResponse.
  // Shutdown dates: https://developers.openai.com/api/docs/deprecations
  SeedModels: array[0..4] of string = (
    'gpt-6.3-astra',
    'gpt-6.2-sol',
    'gpt-6.1-terra',
    'gpt-6-luna',
    'gpt-5.2'
  );
var
  i: Integer;
  LModel: TBaseModelInfo;
begin
  if (FModelInfo <> nil) and (FModelInfo.Count = 0) then
  begin
    for i := Low(SeedModels) to High(SeedModels) do
    begin
      LModel := TBaseModelInfo.Create;
      LModel.modelName := SeedModels[i];
      FModelInfo.Add(LModel);
    end;
  end;
  Result := FModelInfo;
end;

class function TOpenAIResponses.SupportsServerSideHistory: Boolean;
begin
  Result := True;
end;

class function TOpenAIResponses.SupportsDocuments: Boolean;
begin
  Result := True;
end;

class function TOpenAIResponses.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

procedure TOpenAIResponses.CreateRESTClientAndRequest(
  const AMethod: TRESTRequestMethod; const AResource: string;
  out AClient: TRESTClient; out ARequest: TRESTRequest;
  out AResponse: TRESTResponse);
begin
  AClient := TRESTClient.Create(nil);
  ARequest := TRESTRequest.Create(nil);
  AResponse := TRESTResponse.Create(nil);

  AClient.BaseURL := FBaseURL;
  AClient.Accept := 'application/json';
  AClient.AcceptCharset := 'UTF-8';

  ARequest.Client := AClient;
  ARequest.Response := AResponse;
  ARequest.Method := AMethod;
  ARequest.Timeout := 120000;
  ARequest.Resource := AResource;
  ARequest.Params.AddItem(AuthHeader.Name, AuthHeader.Value,
    TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  ARequest.Params.AddItem('Content-Type', 'application/json',
    TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  NotifyRESTClientCreated(AClient, ARequest);
end;

procedure TOpenAIResponses.HandleErrorResponse(AResponse: TRESTResponse);
var
  LJSON: TJSONObject;
  LErrorVal: TJSONValue;
  LError: TJSONObject;
  LMessage, LErrType: string;
  LVal: TJSONValue;
begin
  LMessage := ApiErrorMessage(AResponse.Content, AResponse.StatusText);
  LErrType := '';
  if Assigned(AResponse.JSONValue) and (AResponse.JSONValue is TJSONObject) then
  begin
    LJSON := TJSONObject(AResponse.JSONValue);
    LErrorVal := LJSON.GetValue('error');
    if (LErrorVal <> nil) and (LErrorVal is TJSONObject) then
    begin
      LError := TJSONObject(LErrorVal);
      LVal := LError.GetValue('type');
      if (LVal = nil) or (LVal is TJSONNull) then
        LVal := LError.GetValue('code'); // Azure
      if (LVal <> nil) and not (LVal is TJSONNull) then LErrType := LVal.Value;
    end;
  end;
  raise ErrorClass.CreateFmt(LErrType, AResponse.StatusCode, LMessage);
end;

function TOpenAIResponses.ExecuteAndParse(ARequest: TRESTRequest; AResponse: TRESTResponse): TResponseObject;
begin
  ExecuteRequest(ARequest);
  if (AResponse.StatusCode >= 200) and (AResponse.StatusCode < 300) then
  begin
    if not (AResponse.JSONValue is TJSONObject) then
      raise ErrorClass.Create('Unexpected response body from Responses API');
    Result := TResponseObject.FromJSON(TJSONObject(AResponse.JSONValue));
  end
  else
  begin
    HandleErrorResponse(AResponse);
    Result := nil;
  end;
end;

class function TOpenAIResponses.BuildCreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject;
var
  LInputArr: TJSONArray;
  LToolsArr: TJSONArray;
  LMeta: TJSONObject;
  LItem: TResponseInputItem;
  LTool: TResponseTool;
  i: Integer;
begin
  Result := TJSONObject.Create;
  try
    if AParams.Model = '' then
      Result.AddPair('model', DEFAULT_MODEL_OPENAI)
    else
      Result.AddPair('model', AParams.Model);

    if AParams.Instructions <> '' then
      Result.AddPair('instructions', AParams.Instructions);

    if (AParams.Input.Count = 0) and (AParams.InputText <> '') then
    begin
      Result.AddPair('input', AParams.InputText);
    end
    else
    begin
      LInputArr := TJSONArray.Create;
      for i := 0 to AParams.Input.Count - 1 do
      begin
        LItem := AParams.Input[i];
        LInputArr.AddElement(LItem.AsJSON);
      end;
      Result.AddPair('input', LInputArr);
    end;

    if AParams.PreviousResponseID <> '' then
      Result.AddPair('previous_response_id', AParams.PreviousResponseID);

    if AParams.HasStore then
      Result.AddPair('store', TJSONBool.Create(AParams.Store));

    if AParams.HasTemperature then
      Result.AddPair('temperature', TJSONNumber.Create(AParams.Temperature));

    if AParams.HasTopP then
      Result.AddPair('top_p', TJSONNumber.Create(AParams.TopP));

    if AParams.TopK > 0 then
      Result.AddPair('top_k', TJSONNumber.Create(AParams.TopK));

    if AParams.MaxOutputTokens > 0 then
      Result.AddPair('max_output_tokens', TJSONNumber.Create(AParams.MaxOutputTokens));

    if AParams.Tools.Count > 0 then
    begin
      LToolsArr := TJSONArray.Create;
      for i := 0 to AParams.Tools.Count - 1 do
      begin
        LTool := AParams.Tools[i];
        LToolsArr.AddElement(LTool.AsJSON);
      end;
      Result.AddPair('tools', LToolsArr);
    end;

    if AParams.ToolChoice <> '' then
    begin
      if (AParams.ToolChoice = 'auto') or (AParams.ToolChoice = 'none') or
         (AParams.ToolChoice = 'required') then
        Result.AddPair('tool_choice', AParams.ToolChoice)
      else
        Result.AddPair('tool_choice',
          TJSONObject.Create
            .AddPair('type', 'function')
            .AddPair('name', AParams.ToolChoice));
    end;

    if AParams.TextFormat.Kind <> rtfText then
      Result.AddPair('text', AParams.TextFormat.AsJSON);

    if AParams.Reasoning.IsSet then
      Result.AddPair('reasoning', AParams.Reasoning.AsJSON);

    if AParams.HasParallelToolCalls then
      Result.AddPair('parallel_tool_calls', TJSONBool.Create(AParams.ParallelToolCalls));

    if AStream then
      Result.AddPair('stream', TJSONBool.Create(True));

    if AParams.Include.Count > 0 then
    begin
      var LIncludeArr := TJSONArray.Create;
      for i := 0 to AParams.Include.Count - 1 do
        LIncludeArr.Add(AParams.Include[i]);
      Result.AddPair('include', LIncludeArr);
    end;

    if AParams.HasBackground then
      Result.AddPair('background', TJSONBool.Create(AParams.Background));

    if AParams.Truncation <> '' then
      Result.AddPair('truncation', AParams.Truncation);

    if AParams.ServiceTier <> '' then
      Result.AddPair('service_tier', AParams.ServiceTier);

    if AParams.User <> '' then
      Result.AddPair('user', AParams.User);

    if AParams.SafetyIdentifier <> '' then
      Result.AddPair('safety_identifier', AParams.SafetyIdentifier);

    if AParams.PromptCacheKey <> '' then
      Result.AddPair('prompt_cache_key', AParams.PromptCacheKey);

    if AParams.MaxToolCalls > 0 then
      Result.AddPair('max_tool_calls', TJSONNumber.Create(AParams.MaxToolCalls));

    if AParams.HasTopLogprobs then
      Result.AddPair('top_logprobs', TJSONNumber.Create(AParams.TopLogprobs));

    if AParams.PromptID <> '' then
      raise ErrorClass.Create('OpenAI shut down saved prompts on ' +
        '30 November 2026. Put the prompt text in Instructions or Input instead.');

    if AParams.Metadata.Count > 0 then
    begin
      LMeta := TJSONObject.Create;
      for i := 0 to AParams.Metadata.Count - 1 do
        LMeta.AddPair(AParams.Metadata.Names[i], AParams.Metadata.ValueFromIndex[i]);
      Result.AddPair('metadata', LMeta);
    end;
  except
    FreeAndNil(Result);
    raise;
  end;
end;

procedure TOpenAIResponses.PopulateToolsFromRegistry(AParams: TResponseCreateParams);
var
  LRegistryJSON: TJSONArray;
  LToolValue: TJSONValue;
  LWrapper: TJSONObject;
  LInner: TJSONObject;
  LName, LDescription: string;
  LParamsSchema: TJSONObject;
  LTool: TResponseTool;
  LStrict: Boolean;
  LVal: TJSONValue;
  i: Integer;
begin
  if (Functions = nil) or (Functions.Count = 0) then Exit;
  if AParams.Tools.Count > 0 then Exit; // caller has already configured tools

  LRegistryJSON := Functions.GetAvailableFunctionsJSON(UseStrictFunctionSchema);
  try
    // TFunctionRegistry emits the chat-completions shape:
    //   { type: "function", function: { name, description, parameters, strict } }
    // Responses API wants the flat shape:
    //   { type: "function", name, description, parameters, strict }
    for i := 0 to LRegistryJSON.Count - 1 do
    begin
      LToolValue := LRegistryJSON.Items[i];
      if not (LToolValue is TJSONObject) then Continue;
      LWrapper := TJSONObject(LToolValue);
      LInner := LWrapper.GetValue('function') as TJSONObject;
      if LInner = nil then Continue;

      LName := '';
      LDescription := '';
      LStrict := UseStrictFunctionSchema;
      LParamsSchema := nil;

      LVal := LInner.GetValue('name');
      if (LVal <> nil) and not (LVal is TJSONNull) then LName := LVal.Value;
      LVal := LInner.GetValue('description');
      if (LVal <> nil) and not (LVal is TJSONNull) then LDescription := LVal.Value;
      LVal := LInner.GetValue('strict');
      if LVal is TJSONBool then LStrict := TJSONBool(LVal).AsBoolean;
      LVal := LInner.GetValue('parameters');
      if LVal is TJSONObject then
        LParamsSchema := TJSONObject(LVal).Clone as TJSONObject;

      LTool := AParams.AddFunctionTool(LName, LDescription, LParamsSchema, LStrict);
      LTool.Kind := rtkFunction;
    end;
  finally
    LRegistryJSON.Free;
  end;
end;

function TOpenAIResponses.InvokeFunctionCall(AItem: TResponseOutputItem): string;
var
  LCallObj: TJSONObject;
begin
  // TFunctionRegistry.InvokeFunction expects {name, arguments} JSON.
  LCallObj := TJSONObject.Create;
  try
    LCallObj.AddPair('name', AItem.Name);
    LCallObj.AddPair('arguments', AItem.Arguments);
    Functions.InvokeFunction(LCallObj, Result);
  finally
    LCallObj.Free;
  end;
end;

procedure TOpenAIResponses.ContinueFrom(AParams: TResponseCreateParams; const AResponseID: string; AOutput: TJSONArray);
var
  LItem: TJSONValue;
begin
  // The instructions stay, as the server does not carry them over
  if AParams.Store or not AParams.HasStore then // stored unless told not to
  begin
    AParams.ClearInput;
    AParams.PreviousResponseID := AResponseID;
    Exit;
  end;

  // The provider kept nothing, so everything goes back: what was sent, and
  // each output item unchanged. That includes the encrypted reasoning.
  // https://developers.openai.com/api/docs/guides/conversation-state
  if (AParams.Input.Count = 0) and (AParams.InputText <> '') then
    AParams.AddInputMessage('user', AParams.InputText);
  AParams.InputText := '';
  for LItem in AOutput do
    if LItem is TJSONObject then
      AParams.AddOutputItem(TJSONObject(LItem));
end;

function TOpenAIResponses.RunWithTools(AParams: TResponseCreateParams; const AMaxIterations: Integer): TResponseObject;
var
  LCurrent: TResponseObject;
  LIter, LMaxIterations: Integer;
  LHasFnCall: Boolean;
  LItem: TResponseOutputItem;
  LResultText: string;
  i: Integer;
  LCallOutputs: TList<TPair<string, string>>;
  LPair: TPair<string, string>;
  LOutput: TJSONArray;
  LTokens: TTokenUsage;
  LCalls: TArray<TChatToolCall>;
begin
  // First pass — honour whatever the caller set up and add tools if needed.
  PopulateToolsFromRegistry(AParams);
  LMaxIterations := AMaxIterations;
  if LMaxIterations <= 0 then
    LMaxIterations := MaxToolCallDepth;

  LCurrent := CreateResponse(AParams);
  LTokens := LCurrent.TokenUsage;
  LCallOutputs := TList<TPair<string, string>>.Create;
  try
    LIter := 0;
    while True do
    begin
      Inc(LIter);
      LHasFnCall := False;
      LCallOutputs.Clear;
      for i := 0 to LCurrent.Output.Count - 1 do
      begin
        LItem := LCurrent.Output[i];
        if SameText(LItem.ItemType, 'function_call') then
        begin
          if LIter > LMaxIterations then
            raise ErrorClass.Create(Format(
              'Tool-call loop exceeded MaxToolCallDepth (%d) iterations', [LMaxIterations]));
          LHasFnCall := True;
          LResultText := InvokeFunctionCall(LItem);
          LCallOutputs.Add(TPair<string, string>.Create(LItem.CallID, LResultText));
          AddToolCall(LCalls, LItem.CallID, LItem.Name, LItem.Arguments);
        end;
      end;

      if not LHasFnCall then
      begin
        Result := LCurrent;
        Result.ToolCalls := LCalls;
        LCallOutputs.Free;
        Exit;
      end;

      LOutput := TJSONArray.Create;
      try
        for LItem in LCurrent.Output do
          if Assigned(LItem.RawItem) then
            LOutput.AddElement(LItem.RawItem.Clone as TJSONObject);
        ContinueFrom(AParams, LCurrent.ID, LOutput);
      finally
        LOutput.Free;
      end;
      for LPair in LCallOutputs do
        AParams.AddFunctionCallOutput(LPair.Key, LPair.Value);

      FreeAndNil(LCurrent);
      LCurrent := CreateResponse(AParams);
      LTokens := LTokens + LCurrent.TokenUsage;
      LCurrent.TokenUsage := LTokens;
    end;
  except
    LCurrent.Free;
    LCallOutputs.Free;
    raise;
  end;
  LCallOutputs.Free;
end;

function TOpenAIResponses.UploadFile(const AFilePath: string; const APurpose: string): string;
var
  LHttp: THTTPClient;
  LForm: TMultipartFormData;
  LResp: IHTTPResponse;
  LJSON: TJSONObject;
begin
  LForm := nil;
  LHttp := THTTPClient.Create;
  try
    LForm := TMultipartFormData.Create;
    LForm.AddField('purpose', APurpose);
    LForm.AddFile('file', AFilePath);

    LResp := LHttp.Post(FBaseURL + FilesResource, LForm, nil, [AuthHeader]);
    if (LResp.StatusCode < 200) or (LResp.StatusCode >= 300) then
      raise ErrorClass.CreateFmt('', LResp.StatusCode,
        'File upload failed: ' + LResp.ContentAsString);

    LJSON := TJSONObject.ParseJSONValue(LResp.ContentAsString) as TJSONObject;
    if not Assigned(LJSON) then
      raise ErrorClass.Create('File upload returned invalid JSON');
    try
      Result := LJSON.GetValue<string>('id');
    finally
      LJSON.Free;
    end;
  finally
    FreeAndNil(LForm);
    FreeAndNil(LHttp);
  end;
end;

function TOpenAIResponses.CreateResponse(AParams: TResponseCreateParams): TResponseObject;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LBody: TJSONObject;
begin
  CreateRESTClientAndRequest(rmPOST, ResponsesResource, LClient, LRequest, LResponse);
  try
    LBody := CreateBody(AParams, False);
    try
      LRequest.AddBody(LBody.ToJSON, ctAPPLICATION_JSON);
    finally
      LBody.Free;
    end;
    Result := ExecuteAndParse(LRequest, LResponse);
    ReportUsage(Result.TokenUsage);
  finally
    FreeAndNil(LRequest);
    FreeAndNil(LResponse);
    FreeAndNil(LClient);
  end;
end;

function TOpenAIResponses.RetrieveResponse(const AResponseID: string): TResponseObject;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
begin
  CreateRESTClientAndRequest(rmGET, ResponsesResource + '/' + AResponseID,
    LClient, LRequest, LResponse);
  try
    Result := ExecuteAndParse(LRequest, LResponse);
  finally
    FreeAndNil(LRequest);
    FreeAndNil(LResponse);
    FreeAndNil(LClient);
  end;
end;

procedure TOpenAIResponses.DeleteResponse(const AResponseID: string);
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
begin
  CreateRESTClientAndRequest(rmDELETE, ResponsesResource + '/' + AResponseID,
    LClient, LRequest, LResponse);
  try
    LRequest.Execute;
    if (LResponse.StatusCode < 200) or (LResponse.StatusCode >= 300) then
      HandleErrorResponse(LResponse);
  finally
    FreeAndNil(LRequest);
    FreeAndNil(LResponse);
    FreeAndNil(LClient);
  end;
end;

function TOpenAIResponses.CancelResponse(const AResponseID: string): TResponseObject;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
begin
  CreateRESTClientAndRequest(rmPOST, ResponsesResource + '/' + AResponseID + '/cancel',
    LClient, LRequest, LResponse);
  try
    Result := ExecuteAndParse(LRequest, LResponse);
  finally
    FreeAndNil(LRequest);
    FreeAndNil(LResponse);
    FreeAndNil(LClient);
  end;
end;

function TOpenAIResponses.ListInputItems(const AResponseID: string;
  const ALimit: Integer; const AAfter, ABefore: string): TResponseInputItemList;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
begin
  CreateRESTClientAndRequest(rmGET,
    ResponsesResource + '/' + AResponseID + '/input_items',
    LClient, LRequest, LResponse);
  try
    if ALimit > 0 then
      LRequest.Params.AddItem('limit', IntToStr(ALimit), pkQUERY);
    if AAfter <> '' then
      LRequest.Params.AddItem('after', AAfter, pkQUERY);


    LRequest.Execute;
    if (LResponse.StatusCode >= 200) and (LResponse.StatusCode < 300) then
    begin
      if not (LResponse.JSONValue is TJSONObject) then
        raise ErrorClass.Create('Unexpected list response body');
      Result := TResponseInputItemList.FromJSON(TJSONObject(LResponse.JSONValue));
    end
    else
    begin
      HandleErrorResponse(LResponse);
      Result := nil;
    end;
  finally
    FreeAndNil(LRequest);
    FreeAndNil(LResponse);
    FreeAndNil(LClient);
  end;
end;

function TOpenAIResponses.BuildParamsFromChat(const ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TResponseCreateParams;
var
  LParams: TResponseCreateParams;
  LMsg: TChatMessage;
  LItem: TResponseInputItem;
  LVision: TChatVisionMessage;
  i: Integer;
  LSchemaJSON: TJSONObject;
  LInner: TJSONObject;
  LInnerSchema: TJSONObject;
begin
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := ChatConfig.model;

    LogUnusedSettings(ChatConfig);
    if UseSetting(csTemperature, ChatConfig) then
    begin
      LParams.Temperature := ChatConfig.temperature;
      LParams.HasTemperature := True;
    end;
    if UseSetting(csTopK, ChatConfig) then
      LParams.TopK := Round(ChatConfig.top_k);
    if UseSetting(csUser, ChatConfig) then
      LParams.User := ChatConfig.user;
    if UseSetting(csTopP, ChatConfig) then
    begin
      LParams.TopP := ChatConfig.top_p;
      LParams.HasTopP := True;
    end;
    if ChatConfig.max_tokens > 0 then
      LParams.MaxOutputTokens := ChatConfig.max_tokens;
    // Always said, as the provider keeps a response unless told not to
    LParams.Store := ChatConfig.store;
    LParams.HasStore := True;
    if ChatConfig.PreviousResponseID <> '' then
    begin
      // Chain onto a stored response; the server supplies the earlier turns
      LParams.PreviousResponseID := ChatConfig.PreviousResponseID;
      LParams.Store := True;
    end;

    for i := 0 to AMessages.Count - 1 do
    begin
      LMsg := AMessages[i];
      if SameText(LMsg.Role, 'system') or SameText(LMsg.Role, 'developer') then
      begin
        if LParams.Instructions = '' then
          LParams.Instructions := LMsg.Content
        else
          LParams.Instructions := LParams.Instructions + sLineBreak + LMsg.Content;
        Continue;
      end;

      LItem := TResponseInputItem.Create;
      LParams.Input.Add(LItem);
      LItem.Role := LMsg.Role.ToLower;
      if LMsg is TChatVisionMessage then
      begin
        LVision := TChatVisionMessage(LMsg);
        LItem.AddText(LVision.Content);
        for var j := 0 to LVision.Attachments.Count - 1 do
        begin
          var LAtt := LVision.Attachments[j];
          if LAtt.Kind = cakDocument then
          begin
            CheckDocument(LAtt);
            if LAtt.IsTextDocument then
              LItem.AddText(LAtt.AsTextBlock)
            else
              AddDocument(LItem, LAtt);
          end
          else if LAtt.url <> '' then
            LItem.AddImageURL(LAtt.url)
          else if LAtt.data <> '' then
            LItem.AddImageURL('data:' + LAtt.mimeType + ';base64,' + LAtt.data);
        end;
      end
      else
      begin
        LItem.AddText(LMsg.Content);
      end;
    end;

    if Assigned(ChatConfig.ResponseSchema) then
    begin
      LSchemaJSON := BuildResponseFormatJSON(ChatConfig.ResponseSchema,
        ChatConfig.ResponseSchemaName);
      try
        // BuildResponseFormatJSON returns the chat-completions shape
        // { type: json_schema, json_schema: { name, strict, schema } }
        // Extract the inner schema for the Responses API text.format shape.
        LParams.TextFormat.Kind := rtfJSONSchema;
        LParams.TextFormat.SchemaName := ChatConfig.ResponseSchemaName;
        LParams.TextFormat.StrictMode := True;
        LInner := LSchemaJSON.GetValue<TJSONObject>('json_schema');
        if Assigned(LInner) then
        begin
          LInnerSchema := LInner.GetValue<TJSONObject>('schema');
          if Assigned(LInnerSchema) then
            LParams.TextFormat.Schema := LInnerSchema.Clone as TJSONObject;
        end;
      finally
        LSchemaJSON.Free;
      end;
    end
    else if ChatConfig.json_mode then
    begin
      LParams.TextFormat.Kind := rtfJSONObject;
    end;
  except
    LParams.Free;
    raise;
  end;
  Result := LParams;
end;

function TOpenAIResponses.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LParams: TResponseCreateParams;
  LResponseObj: TResponseObject;
begin
  Result := Default(TChatResponse);
  LParams := BuildParamsFromChat(ChatConfig, AMessages);
  try
    if (Functions <> nil) and (Functions.Count > 0) then
      LResponseObj := RunWithTools(LParams)
    else
      LResponseObj := CreateResponse(LParams);
    try
      if SameText(LResponseObj.Status, 'failed') then
        raise ErrorClass.Create(LResponseObj.ErrorCode, LResponseObj.ErrorMessage);
      Result.Content := LResponseObj.OutputText;
      Result.Role := 'assistant';
      Result.Model := LResponseObj.Model;
      Result.Log_Id := LResponseObj.ID;
      Result.Finish_Reason := LResponseObj.Status;
      Result.Usage := LResponseObj.TokenUsage;
      Result.Tool_Calls := LResponseObj.ToolCalls;
      Result.ChatConfig := ChatConfig;
    finally
      LResponseObj.Free;
    end;
  finally
    LParams.Free;
  end;
end;

function TOpenAIResponses.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LParams: TResponseCreateParams;
  LStream: TOpenAIResponsesStream;
  LPending: TList<TResponsesPendingCall>;
  LCurrent: TResponsesPendingCall;
  LText: string;
  LFinal: TChatResponse;
  LErrorMsg: string;
  LHasCalls: Boolean;
  LIteration, LMaxIterations, i: Integer;
  LCallObj: TJSONObject;
  LResultText: string;
  LOutput: TJSONArray;
begin
  LFinal := Default(TChatResponse);
  LFinal.Role := 'assistant';

  LMaxIterations := MaxToolCallDepth;
  if LMaxIterations < 1 then
    LMaxIterations := 1;

  LPending := TList<TResponsesPendingCall>.Create;
  LOutput := TJSONArray.Create; // the output items of the current turn
  try
    LParams := BuildParamsFromChat(ChatConfig, AMessages);
    try
      if (Functions <> nil) and (Functions.Count > 0) then
        PopulateToolsFromRegistry(LParams);

      // One more turn than tool rounds, so the reply to the last permitted
      // round is still read.
      for LIteration := 1 to LMaxIterations + 1 do
      begin
        // Per-iteration state: the text of the LAST turn is the reply, and
        // usage/id always come from that turn's completed event.
        LText := '';
        LErrorMsg := '';
        LHasCalls := False;
        LCurrent := Default(TResponsesPendingCall);
        LPending.Clear;
        while LOutput.Count > 0 do
          LOutput.Remove(0).Free;

        LStream := TOpenAIResponsesStream.Create(FAPIKey);
        try
          LStream.BaseURL := FBaseURL;
          LStream.LLM := Self;
          LStream.Resource := ResponsesResource;
          LStream.AuthHeader := AuthHeader;
          LStream.OnEvent :=
            procedure(const AEvent: TResponseStreamEvent)
            var
              LItem: TJSONValue;
              LObj: TJSONObject;
              LType, LName, LCallID, LMsg: TJSONValue;
              LIndex: Integer;
              LOutputItem: TResponseOutputItem;
            begin
              case AEvent.Kind of
                rseOutputTextDelta, rseRefusalDelta:
                  begin
                    LText := LText + AEvent.Delta;
                    if Assigned(AOnChunk) then
                      AOnChunk(AEvent.Delta, False);
                  end;
                rseOutputItemAdded:
                  if Assigned(AEvent.Data) then
                  begin
                    LItem := AEvent.Data.GetValue('item');
                    if LItem is TJSONObject then
                    begin
                      LObj := TJSONObject(LItem);
                      LType := LObj.GetValue('type');
                      if (LType <> nil) and (LType.Value = 'function_call') then
                      begin
                        LHasCalls := True;
                        LCurrent := Default(TResponsesPendingCall);
                        LName := LObj.GetValue('name');
                        LCallID := LObj.GetValue('call_id');
                        if LName <> nil then
                          LCurrent.Name := LName.Value;
                        if LCallID <> nil then
                          LCurrent.CallID := LCallID.Value;
                      end;
                    end;
                  end;
                rseFunctionCallArgumentsDelta:
                  LCurrent.Args := LCurrent.Args + AEvent.Delta;
                rseFunctionCallArgumentsDone:
                  begin
                    if LCurrent.CallID <> '' then
                      LPending.Add(LCurrent);
                    LCurrent := Default(TResponsesPendingCall);
                  end;
                rseOutputItemDone:
                  if Assigned(AEvent.Data) then
                  begin
                    // The whole call. Grok sends only this, without its
                    // arguments bit by bit.
                    LItem := AEvent.Data.GetValue('item');
                    if LItem is TJSONObject then
                      LOutput.AddElement(LItem.Clone as TJSONObject);
                    if (LItem is TJSONObject) and
                       (LItem.GetValue<string>('type', '') = 'function_call') then
                    begin
                      LHasCalls := True;
                      LCurrent.Name := LItem.GetValue<string>('name', '');
                      LCurrent.CallID := LItem.GetValue<string>('call_id', '');
                      LCurrent.Args := LItem.GetValue<string>('arguments', '');
                      LIndex := LPending.Count - 1;
                      while (LIndex >= 0) and (LPending[LIndex].CallID <> LCurrent.CallID) do
                        Dec(LIndex);
                      if LIndex >= 0 then
                        LPending[LIndex] := LCurrent
                      else if LCurrent.CallID <> '' then
                        LPending.Add(LCurrent);
                      LCurrent := Default(TResponsesPendingCall);
                    end;
                  end;
                rseCompleted, rseIncomplete, rseFailed:
                  begin
                    if Assigned(AEvent.FinalResponse) then
                    begin
                      // Copy scalars now - FinalResponse is freed after the event
                      LFinal.Log_Id := AEvent.FinalResponse.ID;
                      if LOutput.Count = 0 then
                        for LOutputItem in AEvent.FinalResponse.Output do
                          if Assigned(LOutputItem.RawItem) then
                            LOutput.AddElement(LOutputItem.RawItem.Clone as TJSONObject);
                      if AEvent.FinalResponse.Model <> '' then
                        LFinal.Model := AEvent.FinalResponse.Model;
                      LFinal.Finish_Reason := AEvent.FinalResponse.Status;
                      ReportUsage(AEvent.FinalResponse.TokenUsage);
                      LFinal.Usage := LFinal.Usage + AEvent.FinalResponse.TokenUsage;
                    end;
                    if (AEvent.Kind = rseFailed) and (LErrorMsg = '') then
                    begin
                      if Assigned(AEvent.FinalResponse) then
                        LErrorMsg := AEvent.FinalResponse.ErrorMessage;
                      if LErrorMsg = '' then
                        LErrorMsg := 'Responses stream failed';
                    end;
                  end;
                rseError:
                  if LErrorMsg = '' then
                  begin
                    LMsg := nil;
                    if Assigned(AEvent.Data) then
                      LMsg := AEvent.Data.GetValue('message');
                    if (LMsg <> nil) and not (LMsg is TJSONNull) then
                      LErrorMsg := LMsg.Value
                    else
                      LErrorMsg := 'Responses stream reported ' + AEvent.EventName;
                  end;
              end;
            end;
          LStream.RunBody(CreateBody(LParams, True));
        finally
          LStream.Free;
        end;

        if LErrorMsg <> '' then
          raise ErrorClass.Create(LErrorMsg);

        // No tool calls: this turn's text is the reply.
        if not LHasCalls or (LPending.Count = 0) then
          Break;

        if LIteration > LMaxIterations then
          raise ErrorClass.Create(Format(
            'Tool-call loop exceeded MaxToolCallDepth (%d) iterations', [LMaxIterations]));

        // Invoke the tools and send their results in a follow-up turn
        ContinueFrom(LParams, LFinal.Log_Id, LOutput);
        for i := 0 to LPending.Count - 1 do
        begin
          LCallObj := TJSONObject.Create;
          try
            LCallObj.AddPair('name', LPending[i].Name);
            LCallObj.AddPair('arguments', LPending[i].Args);
            LResultText := '';
            Functions.InvokeFunction(LCallObj, LResultText);
            LParams.AddFunctionCallOutput(LPending[i].CallID, LResultText);
            AddToolCall(LFinal.Tool_Calls, LPending[i].CallID, LPending[i].Name, LPending[i].Args);
          finally
            LCallObj.Free;
          end;
        end;
      end;
    finally
      LParams.Free;
    end;
  finally
    LOutput.Free;
    LPending.Free;
  end;

  LFinal.Content := LText;
  LFinal.ChatConfig := ChatConfig;
  Result := LFinal;
  if Assigned(AOnChunk) then
    AOnChunk('', True);
end;

function TOpenAIResponses.Completion(const AQuestion, AModel: string): string;
var
  LParams: TResponseCreateParams;
  LResponseObj: TResponseObject;
begin
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := AModel;
    LParams.InputText := AQuestion;
    LResponseObj := CreateResponse(LParams);
    try
      Result := LResponseObj.OutputText;
    finally
      LResponseObj.Free;
    end;
  finally
    LParams.Free;
  end;
end;

end.
