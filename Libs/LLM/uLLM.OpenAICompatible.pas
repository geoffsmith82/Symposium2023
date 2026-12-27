unit uLLM.OpenAICompatible;

interface

uses
  System.Classes,
  System.JSON,
  System.SysUtils,
  System.Generics.Collections,
  System.Net.HttpClient,
  System.Net.URLClient,
  REST.Client,
  REST.Types,
  uLLM,
  uLLM.Functions
  ;

type
  // Shared implementation for every provider that exposes an OpenAI-compatible
  // chat completions API (OpenAI, Groq, X.AI, OpenRouter, DeepSeek,
  // HuggingFace...). Subclasses supply the endpoint knobs; the REST plumbing,
  // request body, tool-call loop, response parsing, error handling and model
  // listing live here once.
  TOpenAICompatibleLLM = class abstract(TBaseLLM)
  protected
    // --- endpoint knobs ---
    function BaseURL: string; virtual; abstract;
    function DefaultModel: string; virtual; abstract;
    class function ErrorClass: ELLMExceptionClass; virtual;
    function ChatCompletionsResource: string; virtual;
    function ModelsResource: string; virtual;
    function MaxTokensParamName: string; virtual;
    // Names of the seed and end-user parameters; '' when there is none
    function SeedParamName: string; virtual;
    function UserParamName: string; virtual;
    function SupportsStoreParam: Boolean; virtual;
    function UseStrictFunctionSchema: Boolean; virtual;
    function SupportsStreamUsageOption: Boolean; virtual;
    // --- shared plumbing (virtual so a subclass can still deviate) ---
    // Authentication for the streaming HTTP request (default: Bearer token)
    procedure ConfigureStreamRequest(ARequest: IHTTPRequest); virtual;
    procedure CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse); virtual;
    function BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject; virtual;
    procedure BuildJSONRequestBody(ARequest: TRESTRequest; ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>); virtual;
    procedure ProcessResponse(LJSONResponse: TJSONObject; var AResponse: TChatResponse; out FunctionReturnValue: string; AMessages: TObjectList<TChatMessage>); virtual;
    procedure HandleErrorResponse(AResponse: TRESTResponse); virtual;
    // The content part for a document that is not plain text. A provider that
    // returns True from SupportsDocuments overrides this.
    function DocumentPart(AAttachment: TChatAttachment): TJSONObject; virtual;
    // OpenAI's form of it, for a document held in memory
    function FileDataPart(AAttachment: TChatAttachment): TJSONObject;
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  public
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; override;
    // Server-side SSE streaming. Falls back to the non-streaming path when
    // functions are registered (the tool-call loop needs whole responses).
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // Convenience wrapper over ChatCompletion. (The legacy /v1/completions
    // endpoint this used to call has been retired by the providers.)
    function Completion(const AQuestion: string; const AModel: string): string; override;
  end;

const
  NO_SUCH_SETTING = 'this provider has no such setting';

implementation

{ TOpenAICompatibleLLM }

constructor TOpenAICompatibleLLM.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FFunctions := TFunctionRegistry.Create;
  FFunctions.OnLog :=
    procedure(const AMessage: string)
    begin
      Log(AMessage);
    end;
end;

destructor TOpenAICompatibleLLM.Destroy;
begin
  FreeAndNil(FFunctions);
  inherited;
end;

class function TOpenAICompatibleLLM.ErrorClass: ELLMExceptionClass;
begin
  Result := ELLMException;
end;

function TOpenAICompatibleLLM.ChatCompletionsResource: string;
begin
  Result := '/v1/chat/completions';
end;

function TOpenAICompatibleLLM.ModelsResource: string;
begin
  Result := '/v1/models';
end;

function TOpenAICompatibleLLM.MaxTokensParamName: string;
begin
  Result := 'max_tokens';
end;

function TOpenAICompatibleLLM.SeedParamName: string;
begin
  Result := 'seed';
end;

function TOpenAICompatibleLLM.UserParamName: string;
begin
  Result := 'user';
end;

function TOpenAICompatibleLLM.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  if (ASetting = csTopK) or
     ((ASetting = csSeed) and (SeedParamName = '')) or
     ((ASetting = csUser) and (UserParamName = '')) or
     ((ASetting = csStore) and not SupportsStoreParam) then
    Result := NO_SUCH_SETTING;
end;

function TOpenAICompatibleLLM.SupportsStoreParam: Boolean;
begin
  Result := False;
end;

function TOpenAICompatibleLLM.UseStrictFunctionSchema: Boolean;
begin
  Result := True;
end;

function TOpenAICompatibleLLM.SupportsStreamUsageOption: Boolean;
begin
  Result := True;
end;

procedure TOpenAICompatibleLLM.ConfigureStreamRequest(ARequest: IHTTPRequest);
begin
  ARequest.AddHeader('Authorization', 'Bearer ' + FAPIKey);
end;

function TOpenAICompatibleLLM.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJSONResponse: TJSONObject;
  FunctionReturnValue: string;
begin
  Result := Default(TChatResponse);

  CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse);
  try
    BuildJSONRequestBody(LRESTRequest, ChatConfig, AMessages);
    ExecuteRequest(LRESTRequest);

    if LRESTResponse.StatusCode = 200 then
    begin
      LJSONResponse := LRESTResponse.JSONValue as TJSONObject;
      ProcessResponse(LJSONResponse, Result, FunctionReturnValue, AMessages);
      if Result.Finish_Reason = 'tool_calls' then
      begin
        EnterToolCall;
        try
          Result := ChatCompletion(ChatConfig, AMessages);
        finally
          LeaveToolCall;
        end;
      end;
    end
    else
      HandleErrorResponse(LRESTResponse);
  finally
    FreeAndNil(LRESTClient);
    FreeAndNil(LRESTRequest);
    FreeAndNil(LRESTResponse);
  end;
end;

procedure TOpenAICompatibleLLM.CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse);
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
  ARequest.Params.AddItem('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  ARequest.Params.AddItem('Content-Type', 'application/json', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  NotifyRESTClientCreated(AClient, ARequest);
end;

function TOpenAICompatibleLLM.DocumentPart(AAttachment: TChatAttachment): TJSONObject;
begin
  CheckDocument(AAttachment);
  raise ErrorClass.Create(ClassName + ' does not implement documents');
end;

function TOpenAICompatibleLLM.FileDataPart(AAttachment: TChatAttachment): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('type', 'file');
  Result.AddPair('file', TJSONObject.Create
    .AddPair('filename', AAttachment.FileName)
    .AddPair('file_data', AAttachment.DataURL));
end;

function TOpenAICompatibleLLM.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
var
  LJSONMessages: TJSONArray;
  LJSONFormat: TJSONObject;
  LMessage: TChatMessage;
begin
  Result := TJSONObject.Create;
  try
    LJSONMessages := TJSONArray.Create;
    try
      for LMessage in AMessages do
        if LMessage is TChatVisionMessage then
          LJSONMessages.AddElement(TChatVisionMessage(LMessage).BuildJSON(DocumentPart))
        else
          LJSONMessages.AddElement(LMessage.AsJSON);
    except
      LJSONMessages.Free;
      raise;
    end;

    if ChatConfig.model.IsEmpty then
      ChatConfig.model := DefaultModel;

    Result.AddPair('model', ChatConfig.model);
    Result.AddPair('messages', LJSONMessages);
    if ChatConfig.max_tokens > 0 then
      Result.AddPair(MaxTokensParamName, ChatConfig.max_tokens);
    LogUnusedSettings(ChatConfig);
    if UseSetting(csTemperature, ChatConfig) then
      Result.AddPair('temperature', TJSONNumber.Create(ChatConfig.temperature));
    if UseSetting(csTopP, ChatConfig) then
      Result.AddPair('top_p', TJSONNumber.Create(ChatConfig.top_p));
    if UseSetting(csTopK, ChatConfig) then
      Result.AddPair('top_k', TJSONNumber.Create(Round(ChatConfig.top_k)));
    if UseSetting(csPresencePenalty, ChatConfig) then
      Result.AddPair('presence_penalty', TJSONNumber.Create(ChatConfig.presence_penalty));
    if UseSetting(csFrequencyPenalty, ChatConfig) then
      Result.AddPair('frequency_penalty', TJSONNumber.Create(ChatConfig.frequency_penalty));
    // Some providers take only a list
    if UseSetting(csStop, ChatConfig) then
      Result.AddPair('stop', TJSONArray.Create.Add(ChatConfig.stop));
    if UseSetting(csUser, ChatConfig) then
      Result.AddPair(UserParamName, ChatConfig.user);
    // Newer OpenAI models reject n=1
    if UseSetting(csN, ChatConfig) then
      Result.AddPair('n', ChatConfig.n);
    if UseSetting(csSeed, ChatConfig) then
      Result.AddPair(SeedParamName, ChatConfig.seed);
    if UseSetting(csStore, ChatConfig) then
      Result.AddPair('store', TJSONBool.Create(ChatConfig.store));

    if Assigned(ChatConfig.ResponseSchema) then
      Result.AddPair('response_format', BuildResponseFormatJSON(ChatConfig.ResponseSchema, ChatConfig.ResponseSchemaName))
    else if ChatConfig.json_mode then
    begin
      LJSONFormat := TJSONObject.Create;
      LJSONFormat.AddPair('type', 'json_object');
      Result.AddPair('response_format', LJSONFormat);
    end;

    if Functions.Count > 0 then
    begin
      Result.AddPair('tools', Functions.GetAvailableFunctionsJSON(UseStrictFunctionSchema));
      Result.AddPair('tool_choice', 'auto');
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TOpenAICompatibleLLM.BuildJSONRequestBody(ARequest: TRESTRequest; ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>);
var
  LJSONBody: TJSONObject;
begin
  LJSONBody := BuildRequestBodyJSON(ChatConfig, AMessages);
  try
    Log(LJSONBody.ToJSON);
    ARequest.AddBody(LJSONBody.ToJSON, TRESTContentType.ctAPPLICATION_JSON);
  finally
    FreeAndNil(LJSONBody);
  end;
end;

function TOpenAICompatibleLLM.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LHttp: THTTPClient;
  LResp: IHTTPResponse;
  LBody: TJSONObject;
  LOpts: TJSONObject;
  LReqStream: TStringStream;
  LSink: TSSEParserStream;
  LUrl: string;
  LContent: string;
  LError: string;
  LModel: string;
  LId: string;
  LFinish: string;
  LPromptTokens: Cardinal;
  LCompletionTokens: Cardinal;
  LTotalTokens: Cardinal;
  // Accumulated tool-call fragments, indexed by the deltas' "index" field
  LCallIds: TArray<string>;
  LCallNames: TArray<string>;
  LCallArgs: TArray<string>;
  LToolCallsArr: TJSONArray;
  LCallObj: TJSONObject;
  LFuncObj: TJSONObject;
  LFuncPayload: TJSONObject;
  LReturnValue: string;
  i: Integer;
begin
  Result := Default(TChatResponse);
  LContent := '';
  LError := '';
  LModel := '';
  LId := '';
  LFinish := '';
  LPromptTokens := 0;
  LCompletionTokens := 0;
  LTotalTokens := 0;
  LCallIds := nil;
  LCallNames := nil;
  LCallArgs := nil;

  LBody := BuildRequestBodyJSON(ChatConfig, AMessages);
  LBody.AddPair('stream', TJSONBool.Create(True));
  if SupportsStreamUsageOption then
  begin
    LOpts := TJSONObject.Create;
    LOpts.AddPair('include_usage', TJSONBool.Create(True));
    LBody.AddPair('stream_options', LOpts);
  end;
  Log(LBody.ToJSON);

  LSink := nil;
  LReqStream := nil;
  LHttp := THTTPClient.Create;
  try
    LHttp.ConnectionTimeout := 60000;
    LHttp.ResponseTimeout := 300000;

    LUrl := BaseURL;
    if LUrl.EndsWith('/') then
      LUrl := LUrl.Substring(0, LUrl.Length - 1);
    LUrl := LUrl + ChatCompletionsResource;

    LReqStream := TStringStream.Create(LBody.ToJSON, TEncoding.UTF8);

    LSink := TSSEParserStream.Create(
      procedure(const AEventName, AData: string)
      var
        LJSON: TJSONObject;
        LChoices: TJSONArray;
        LChoice: TJSONObject;
        LDelta: TJSONObject;
        LUsage: TJSONObject;
        LToolDeltas: TJSONArray;
        LToolDelta: TJSONObject;
        LToolFunc: TJSONObject;
        LToolVal: TJSONValue;
        LIdx: Integer;
        LChunk: string;
        LStr: string;
      begin
        if AData = '[DONE]' then
          Exit;
        LJSON := TJSONObject.ParseJSONValue(AData) as TJSONObject;
        if not Assigned(LJSON) then
          Exit;
        try
          // A failure after the stream has started arrives as an event
          if (LError = '') and (LJSON.GetValue('error') is TJSONObject) then
            LError := ApiErrorMessage(AData, 'The provider reported an error');
          LStr := '';
          if LJSON.TryGetValue<string>('model', LStr) and (LStr <> '') then
            LModel := LStr;
          LStr := '';
          if LJSON.TryGetValue<string>('id', LStr) and (LStr <> '') then
            LId := LStr;
          if LJSON.TryGetValue<TJSONObject>('usage', LUsage) then
          begin
            LUsage.TryGetValue('prompt_tokens', LPromptTokens);
            LUsage.TryGetValue('completion_tokens', LCompletionTokens);
            LUsage.TryGetValue('total_tokens', LTotalTokens);
          end;
          if LJSON.TryGetValue<TJSONArray>('choices', LChoices) and (LChoices.Count > 0) then
          begin
            LChoice := LChoices.Items[0] as TJSONObject;
            // With n above 1 the answers arrive mixed together, each piece in
            // an event of its own. Only the first answer is kept.
            if LChoice.GetValue<Integer>('index', 0) <> 0 then
              Exit;
            LStr := '';
            if LChoice.TryGetValue<string>('finish_reason', LStr) and (LStr <> '') then
              LFinish := LStr;
            if LChoice.TryGetValue<TJSONObject>('delta', LDelta) then
            begin
              LChunk := '';
              LDelta.TryGetValue<string>('content', LChunk);
              if LChunk = '' then
                LDelta.TryGetValue<string>('refusal', LChunk);
              if LChunk <> '' then
              begin
                LContent := LContent + LChunk;
                if Assigned(AOnChunk) then
                  AOnChunk(LChunk, False);
              end;
              // Accumulate tool-call fragments (id/name arrive once, the
              // arguments string arrives in pieces)
              if LDelta.TryGetValue<TJSONArray>('tool_calls', LToolDeltas) then
                for LToolVal in LToolDeltas do
                begin
                  LToolDelta := LToolVal as TJSONObject;
                  LIdx := LToolDelta.GetValue<Integer>('index', Length(LCallIds));
                  if LIdx >= Length(LCallIds) then
                  begin
                    SetLength(LCallIds, LIdx + 1);
                    SetLength(LCallNames, LIdx + 1);
                    SetLength(LCallArgs, LIdx + 1);
                  end;
                  LStr := '';
                  if LToolDelta.TryGetValue<string>('id', LStr) and (LStr <> '') then
                    LCallIds[LIdx] := LStr;
                  if LToolDelta.TryGetValue<TJSONObject>('function', LToolFunc) then
                  begin
                    LStr := '';
                    if LToolFunc.TryGetValue<string>('name', LStr) and (LStr <> '') then
                      LCallNames[LIdx] := LCallNames[LIdx] + LStr;
                    LStr := '';
                    if LToolFunc.TryGetValue<string>('arguments', LStr) and (LStr <> '') then
                      LCallArgs[LIdx] := LCallArgs[LIdx] + LStr;
                  end;
                end;
            end;
          end;
        finally
          LJSON.Free;
        end;
      end);

    LResp := ExecuteStream(LSink,
      function: IHTTPResponse
      var
        LReq: IHTTPRequest;
      begin
        LReq := LHttp.GetRequest('POST', LUrl);
        ConfigureStreamRequest(LReq);
        LReq.AddHeader('Content-Type', 'application/json');
        LReq.AddHeader('Accept', 'text/event-stream');
        LReqStream.Position := 0;
        LReq.SourceStream := LReqStream;
        Result := LHttp.Execute(LReq, LSink);
      end);
    if (LResp.StatusCode < 200) or (LResp.StatusCode >= 300) then
    begin
      LSink.Flush;
      raise ErrorClass.CreateFmt('', LResp.StatusCode,
        ApiErrorMessage(LSink.OtherText, LResp.StatusText));
    end;
    LSink.Flush;
    if LError <> '' then
      raise ErrorClass.Create(LError);

    // The model asked for tool calls: replay the assistant turn, invoke the
    // functions, and continue the (streamed) conversation.
    if (LFinish = 'tool_calls') and (Length(LCallIds) > 0) then
    begin
      LToolCallsArr := TJSONArray.Create;
      for i := 0 to High(LCallIds) do
      begin
        LCallObj := TJSONObject.Create;
        LCallObj.AddPair('id', LCallIds[i]);
        LCallObj.AddPair('type', 'function');
        LFuncObj := TJSONObject.Create;
        LFuncObj.AddPair('name', LCallNames[i]);
        LFuncObj.AddPair('arguments', LCallArgs[i]);
        LCallObj.AddPair('function', LFuncObj);
        LToolCallsArr.AddElement(LCallObj);
      end;
      var LFuncCallMsg := TFunctionCallMessage.Create(LToolCallsArr);
      LFuncCallMsg.Content := LContent;
      AMessages.Add(LFuncCallMsg);

      for i := 0 to High(LCallIds) do
      begin
        LFuncPayload := TJSONObject.Create;
        try
          LFuncPayload.AddPair('name', LCallNames[i]);
          LFuncPayload.AddPair('arguments', LCallArgs[i]);
          Functions.InvokeFunction(LFuncPayload, LReturnValue);
        finally
          FreeAndNil(LFuncPayload);
        end;
        var LFuncMsg := TFunctionMessage.Create;
        LFuncMsg.function_name := LCallNames[i];
        LFuncMsg.Content := LReturnValue;
        LFuncMsg.Id := LCallIds[i];
        AMessages.Add(LFuncMsg);
      end;

      EnterToolCall;
      try
        // The recursive call fires the final done chunk
        Exit(ChatCompletionStream(ChatConfig, AMessages, AOnChunk));
      finally
        LeaveToolCall;
      end;
    end;

    Result.Content := LContent;
    Result.Model := LModel;
    Result.Log_Id := LId;
    Result.Finish_Reason := LFinish;
    Result.Prompt_Tokens := LPromptTokens;
    Result.Completion_Tokens := LCompletionTokens;
    Result.Total_Tokens := LTotalTokens;
    if (Result.Total_Tokens = 0) and (LPromptTokens + LCompletionTokens > 0) then
      Result.Total_Tokens := LPromptTokens + LCompletionTokens;

    if Assigned(AOnChunk) then
      AOnChunk('', True);
  finally
    FreeAndNil(LSink);
    FreeAndNil(LReqStream);
    FreeAndNil(LBody);
    FreeAndNil(LHttp);
  end;
end;

procedure TOpenAICompatibleLLM.ProcessResponse(LJSONResponse: TJSONObject; var AResponse: TChatResponse; out FunctionReturnValue: string; AMessages: TObjectList<TChatMessage>);
var
  LChoices: TJSONArray;
  LChoice: TJSONObject;
  LUsage: TJSONObject;
  LMessageJSON: TJSONObject;
  ToolCallsArray: TJSONArray;
  ToolValue: TJSONValue;
  ToolCall: TJSONObject;
  FunctionCallObj: TJSONObject;
  FunctionId: string;
  FunctionName: string;
  Content: string;
begin
  // OpenRouter, for one, reports some failures inside a 200 response
  if LJSONResponse.GetValue('error') is TJSONObject then
    raise ErrorClass.Create(ApiErrorMessage(LJSONResponse.ToJSON, 'The provider reported an error'));
  if not LJSONResponse.TryGetValue<TJSONArray>('choices', LChoices) then
    raise ErrorClass.Create('Invalid response: missing choices array');
  LJSONResponse.TryGetValue<string>('model', AResponse.Model);
  LJSONResponse.TryGetValue<string>('id', AResponse.Log_Id);

  if LJSONResponse.TryGetValue<TJSONObject>('usage', LUsage) then
  begin
    LUsage.TryGetValue('completion_tokens', AResponse.Completion_Tokens);
    LUsage.TryGetValue('prompt_tokens', AResponse.Prompt_Tokens);
    LUsage.TryGetValue('total_tokens', AResponse.Total_Tokens);
  end;

  if LChoices.Count = 0 then
    raise ErrorClass.Create('Invalid response: empty choices array');
  LChoice := LChoices.Items[0] as TJSONObject;
  if LChoice.GetValue('error') is TJSONObject then
    raise ErrorClass.Create(ApiErrorMessage(LChoice.ToJSON, 'The provider reported an error'));
  if not LChoice.TryGetValue<TJSONObject>('message', LMessageJSON) then
    raise ErrorClass.Create('Invalid response: missing message');
  Content := '';
  LMessageJSON.TryGetValue<string>('content', Content);
  if Content = '' then
    LMessageJSON.TryGetValue<string>('refusal', Content);
  AResponse.Content := Content;
  LChoice.TryGetValue<string>('finish_reason', AResponse.Finish_Reason);

  // Handle tool calls
  if LMessageJSON.TryGetValue<TJSONArray>('tool_calls', ToolCallsArray) then
  begin
    var funcCall := TFunctionCallMessage.Create(ToolCallsArray.Clone as TJSONArray);
    funcCall.Content := Content;
    AMessages.Add(funcCall);

    for ToolValue in ToolCallsArray do
    begin
      ToolCall := ToolValue as TJSONObject;
      FunctionCallObj := ToolCall.GetValue<TJSONObject>('function');
      FunctionId := ToolCall.GetValue<string>('id');
      FunctionName := FunctionCallObj.GetValue<string>('name');
      Functions.InvokeFunction(FunctionCallObj, FunctionReturnValue);
      var funcMsg := TFunctionMessage.Create;
      funcMsg.function_name := FunctionName;
      funcMsg.Content := FunctionReturnValue;
      funcMsg.Id := FunctionId;
      AMessages.Add(funcMsg);
    end;
  end;

  LJSONResponse.TryGetValue<string>('system_fingerprint', AResponse.System_Fingerprint);
end;

procedure TOpenAICompatibleLLM.HandleErrorResponse(AResponse: TRESTResponse);
var
  LJSONResponse: TJSONObject;
  LJSONMsg: TJSONObject;
  LErrorStr: string;
begin
  LJSONResponse := TJSONObject.ParseJSONValue(AResponse.Content) as TJSONObject;
  if Assigned(LJSONResponse) then
  try
    if LJSONResponse.TryGetValue<TJSONObject>('error', LJSONMsg) then
    begin
      raise ErrorClass.CreateFmt(
        LJSONMsg.GetValue<string>('type', ''),
        AResponse.StatusCode,
        LJSONMsg.GetValue<string>('message', AResponse.StatusText));
    end
    else if LJSONResponse.TryGetValue<string>('error', LErrorStr) then
      raise ErrorClass.CreateFmt('', AResponse.StatusCode, LErrorStr)
    else
      raise ErrorClass.CreateFmt('', AResponse.StatusCode, AResponse.StatusText);
  finally
    LJSONResponse.Free;
  end
  else
    raise ErrorClass.CreateFmt('', AResponse.StatusCode, AResponse.StatusText);
end;

function TOpenAICompatibleLLM.Completion(const AQuestion: string; const AModel: string): string;
var
  LChatConfig: TChatSettings;
  LMessages: TObjectList<TChatMessage>;
  LMsg: TChatMessage;
begin
  LChatConfig := Default(TChatSettings);
  LChatConfig.model := AModel;
  LMessages := TObjectList<TChatMessage>.Create(True);
  try
    LMsg := TChatMessage.Create;
    LMsg.Role := 'user';
    LMsg.Content := AQuestion;
    LMessages.Add(LMsg);
    Result := ChatCompletion(LChatConfig, LMessages).Content;
  finally
    FreeAndNil(LMessages);
  end;
end;

function TOpenAICompatibleLLM.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJSONArray: TJSONArray;
  LJSONModel: TJSONObject;
  LBaseJSONObject: TJSONObject;
  LModelObj: TBaseModelInfo;
  i: Integer;
begin
  Result := FModelInfo;
  if FModelInfo.Count > 0 then
    Exit;

  LRESTClient := TRESTClient.Create(BaseURL);
  LRESTRequest := TRESTRequest.Create(nil);
  LRESTResponse := TRESTResponse.Create(nil);
  try
    LRESTRequest.Client := LRESTClient;
    LRESTRequest.Response := LRESTResponse;
    LRESTRequest.Resource := ModelsResource;
    LRESTRequest.Method := rmGET;
    LRESTRequest.Params.AddItem('Authorization', 'Bearer ' + FAPIKey, pkHTTPHEADER, [poDoNotEncode]);
    NotifyRESTClientCreated(LRESTClient, LRESTRequest);

    LRESTRequest.Execute;

    if LRESTResponse.StatusCode = 200 then
    begin
      LBaseJSONObject := TJSONObject.ParseJSONValue(LRESTResponse.JSONText) as TJSONObject;
      try
        if Assigned(LBaseJSONObject) and LBaseJSONObject.TryGetValue<TJSONArray>('data', LJSONArray) then
        begin
          for i := 0 to LJSONArray.Count - 1 do
          begin
            LJSONModel := LJSONArray.Items[i] as TJSONObject;
            LModelObj := TBaseModelInfo.Create;
            LModelObj.modelName := LJSONModel.GetValue<string>('id');
            FModelInfo.Add(LModelObj);
          end;
        end;
      finally
        FreeAndNil(LBaseJSONObject);
      end;
    end;
  finally
    FreeAndNil(LRESTResponse);
    FreeAndNil(LRESTRequest);
    FreeAndNil(LRESTClient);
  end;
end;

end.
