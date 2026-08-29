unit uLLM.Anthropic;

interface

uses
  System.Classes,
  REST.Response.Adapter,
  System.JSON,
  System.SysUtils,
  System.Rtti,
  System.TypInfo,
  System.Generics.Collections,
  System.Net.HttpClient,
  System.Net.URLClient,
  REST.Client,
  REST.Types,
  uLLM,
  uLLM.OpenAICompatible,
  uLLM.Functions
  ;

type
  EAnthropicError = class(ELLMException);

  TClaudeJSONFunctionMessage = class(TChatMessage)
  private
    FJson: TJSONObject;
  public
    constructor Create(json:TJSONObject);
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  end;

{$M+}
  TClaudeFunctionMessage = class(TChatMessage)
  private
    FId : string;
  public
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  published
    property Id : string read FId write FId;
  end;
{$M-}

  TClaudeVisionMessage = class(TChatVisionMessage)
    function AsJSON: TJSONObject; override;
  end;

  TClaudeFunctionRegistry = class(TFunctionRegistry)
  protected
    // Anthropic tool_use blocks carry the arguments in "input" as an object
    function ExtractArguments(const AJSONObject: TJSONObject): TJSONObject; override;
  public
    function GetAvailableFunctionsJSON(UseStrict: Boolean = True): TJSONArray; override;
  end;

  TAnthropic = class(TBaseLLM)
  protected
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  private
    FStructuredToolName: string;
    procedure CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse);
    function BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
    procedure BuildJSONRequestBody(ARequest: TRESTRequest; ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>);
    procedure ProcessResponse(LJSONResponse: TJSONObject; var AResponse: TChatResponse; out FunctionReturnValue: string; AMessages : TObjectList<TChatMessage>);
    procedure HandleErrorResponse(AResponse: TRESTResponse);
  public
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; override;
    // Server-side SSE streaming. Falls back to the non-streaming path when
    // functions are registered (the tool-use loop needs whole responses).
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    function Completion(const AQuestion: string; const AModel: string): string; override;

    class function CreateChatVisionMessage: TChatVisionMessage; override;
    class function SupportsStructuredOutput: Boolean; override;
  end;

implementation

{ TAnthropic }

function TAnthropic.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJSONResponse: TJSONObject;
  FunctionReturnValue: string;
begin
  Result := Default(TChatResponse);
  Result.Content := '';
  Result.Completion_Tokens := 0;
  Result.Prompt_Tokens := 0;
  Result.Total_Tokens := 0;

  CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse);

  try
    BuildJSONRequestBody(LRESTRequest, ChatConfig, AMessages);
    LRESTRequest.Execute;

    if LRESTResponse.StatusCode = 200 then
    begin
      LJSONResponse := LRESTResponse.JSONValue as TJSONObject;
      ProcessResponse(LJSONResponse, Result, FunctionReturnValue, AMessages);
      if Result.Finish_Reason = 'tool_use' then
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
    begin
      HandleErrorResponse(LRESTResponse);
    end;
  finally
    FreeAndNil(LRESTClient);
    FreeAndNil(LRESTRequest);
    FreeAndNil(LRESTResponse);
  end;
end;

procedure TAnthropic.CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse);
begin
  AClient := TRESTClient.Create(nil);
  ARequest := TRESTRequest.Create(nil);
  AResponse := TRESTResponse.Create(nil);

  AClient.BaseURL := 'https://api.anthropic.com/';
  AClient.Accept := 'application/json';
  AClient.AcceptCharset := 'UTF-8';

  ARequest.Client := AClient;
  ARequest.Response := AResponse;
  ARequest.Method := TRESTRequestMethod.rmPOST;
  ARequest.Timeout := 80000; // Set the timeout as needed
  ARequest.Resource := '/v1/messages';

  ARequest.Params.AddItem('anthropic-version', '2023-06-01', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  ARequest.Params.AddItem('content-type', 'application/json', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  ARequest.Params.AddItem('x-api-key', FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  NotifyRESTClientCreated(AClient, ARequest);
end;

function TAnthropic.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
var
  LJSONMessages: TJSONArray;
  LMessage: TChatMessage;
  LMsgNo: Integer;
begin
  Result := TJSONObject.Create;
  try
    LJSONMessages := TJSONArray.Create;
    Result.AddPair('messages', LJSONMessages);
    LMsgNo := 0;
    for LMessage in AMessages do
    begin
      if (LMsgNo = 0) and (LMessage.Role.ToLower = 'system') then
        Result.AddPair('system', LMessage.Content)
      else
        LJSONMessages.AddElement(LMessage.AsJSON);
      Inc(LMsgNo);
    end;

    if ChatConfig.model.IsEmpty then
      ChatConfig.model := DEFAULT_MODEL_ANTHROPIC;
    Result.AddPair('model', ChatConfig.model);
    if ChatConfig.max_tokens > 0 then
      Result.AddPair('max_tokens', ChatConfig.max_tokens)
    else
      Result.AddPair('max_tokens', 20000);
    if ChatConfig.user.Length > 0 then
      Result.AddPair('user', ChatConfig.user);

    if ChatConfig.seed > 0 then
      Result.AddPair('seed', ChatConfig.seed);
    // The Anthropic messages API has no response_format parameter. Structured
    // output is enforced by forcing a single tool whose input_schema is the
    // requested schema; the model's tool_use input becomes the answer.
    if Assigned(ChatConfig.ResponseSchema) then
    begin
      if ChatConfig.ResponseSchemaName.IsEmpty then
        FStructuredToolName := 'structured_output'
      else
        FStructuredToolName := ChatConfig.ResponseSchemaName;

      var LTool := TJSONObject.Create;
      LTool.AddPair('name', FStructuredToolName);
      LTool.AddPair('description', 'Record the answer using the required structure.');
      LTool.AddPair('input_schema', BuildSchemaJSON(ChatConfig.ResponseSchema));
      var LTools := TJSONArray.Create;
      LTools.AddElement(LTool);
      Result.AddPair('tools', LTools);

      var LToolChoice := TJSONObject.Create;
      LToolChoice.AddPair('type', 'tool');
      LToolChoice.AddPair('name', FStructuredToolName);
      Result.AddPair('tool_choice', LToolChoice);
    end
    else
    begin
      FStructuredToolName := '';
      // Include available functions in the request
      if Functions.Count > 0 then
        Result.AddPair('tools', Functions.GetAvailableFunctionsJSON(False));
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TAnthropic.BuildJSONRequestBody(ARequest: TRESTRequest; ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>);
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

function TAnthropic.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LHttp: THTTPClient;
  LReq: IHTTPRequest;
  LResp: IHTTPResponse;
  LBody: TJSONObject;
  LReqStream: TStringStream;
  LSink: TSSEParserStream;
  LContent: string;
  LModel: string;
  LId: string;
  LStopReason: string;
  LInputTokens: Cardinal;
  LOutputTokens: Cardinal;
  // Accumulated tool_use blocks, indexed by the stream's content-block index
  LToolIds: TArray<string>;
  LToolNames: TArray<string>;
  LToolInputs: TArray<string>;
  LBlock: TJSONObject;
  LInputObj: TJSONObject;
  LReturnValue: string;
  LHadToolCall: Boolean;
  i: Integer;
begin
  Result := Default(TChatResponse);
  LContent := '';
  LModel := '';
  LId := '';
  LStopReason := '';
  LInputTokens := 0;
  LOutputTokens := 0;
  LToolIds := nil;
  LToolNames := nil;
  LToolInputs := nil;

  LBody := BuildRequestBodyJSON(ChatConfig, AMessages);
  LBody.AddPair('stream', TJSONBool.Create(True));
  Log(LBody.ToJSON);

  LSink := nil;
  LReqStream := nil;
  LHttp := THTTPClient.Create;
  try
    LHttp.ConnectionTimeout := 60000;
    LHttp.ResponseTimeout := 300000;

    LReq := LHttp.GetRequest('POST', 'https://api.anthropic.com/v1/messages');
    LReq.AddHeader('x-api-key', FAPIKey);
    LReq.AddHeader('anthropic-version', '2023-06-01');
    LReq.AddHeader('Content-Type', 'application/json');
    LReq.AddHeader('Accept', 'text/event-stream');

    LReqStream := TStringStream.Create(LBody.ToJSON, TEncoding.UTF8);
    LReq.SourceStream := LReqStream;

    LSink := TSSEParserStream.Create(
      procedure(const AEventName, AData: string)
      var
        LJSON: TJSONObject;
        LMsg: TJSONObject;
        LDelta: TJSONObject;
        LUsage: TJSONObject;
        LChunk: string;
        LStr: string;
      begin
        LJSON := TJSONObject.ParseJSONValue(AData) as TJSONObject;
        if not Assigned(LJSON) then
          Exit;
        try
          if AEventName = 'message_start' then
          begin
            if LJSON.TryGetValue<TJSONObject>('message', LMsg) then
            begin
              LMsg.TryGetValue<string>('model', LModel);
              LMsg.TryGetValue<string>('id', LId);
              if LMsg.TryGetValue<TJSONObject>('usage', LUsage) then
                LUsage.TryGetValue('input_tokens', LInputTokens);
            end;
          end
          else if AEventName = 'content_block_start' then
          begin
            // tool_use blocks announce their id/name here; the input JSON
            // follows as input_json_delta fragments
            var LIdx := LJSON.GetValue<Integer>('index', 0);
            var LCB: TJSONObject;
            if LJSON.TryGetValue<TJSONObject>('content_block', LCB) and
               (LCB.GetValue<string>('type', '') = 'tool_use') then
            begin
              if LIdx >= Length(LToolIds) then
              begin
                SetLength(LToolIds, LIdx + 1);
                SetLength(LToolNames, LIdx + 1);
                SetLength(LToolInputs, LIdx + 1);
              end;
              LToolIds[LIdx] := LCB.GetValue<string>('id', '');
              LToolNames[LIdx] := LCB.GetValue<string>('name', '');
            end;
          end
          else if AEventName = 'content_block_delta' then
          begin
            var LIdx := LJSON.GetValue<Integer>('index', 0);
            if LJSON.TryGetValue<TJSONObject>('delta', LDelta) then
            begin
              LChunk := '';
              LDelta.TryGetValue<string>('text', LChunk);
              if LChunk <> '' then
              begin
                LContent := LContent + LChunk;
                if Assigned(AOnChunk) then
                  AOnChunk(LChunk, False);
              end;
              // Tool input arrives as JSON fragments
              LChunk := '';
              if LDelta.TryGetValue<string>('partial_json', LChunk) and (LChunk <> '') and
                 (LIdx < Length(LToolNames)) then
              begin
                LToolInputs[LIdx] := LToolInputs[LIdx] + LChunk;
                // A forced structured-output tool IS the answer: stream it
                if (FStructuredToolName <> '') and (LToolNames[LIdx] = FStructuredToolName) and
                   Assigned(AOnChunk) then
                  AOnChunk(LChunk, False);
              end;
            end;
          end
          else if AEventName = 'message_delta' then
          begin
            if LJSON.TryGetValue<TJSONObject>('delta', LDelta) then
            begin
              LStr := '';
              if LDelta.TryGetValue<string>('stop_reason', LStr) and (LStr <> '') then
                LStopReason := LStr;
            end;
            if LJSON.TryGetValue<TJSONObject>('usage', LUsage) then
              LUsage.TryGetValue('output_tokens', LOutputTokens);
          end
          else if AEventName = 'error' then
          begin
            LStr := 'Anthropic stream error';
            LJSON.TryGetValue<string>('error.message', LStr);
            raise EAnthropicError.Create(LStr);
          end;
        finally
          LJSON.Free;
        end;
      end);

    LResp := LHttp.Execute(LReq, LSink);
    if (LResp.StatusCode < 200) or (LResp.StatusCode >= 300) then
      raise EAnthropicError.CreateFmt('', LResp.StatusCode, LResp.StatusText);
    LSink.Flush;

    if LStopReason = 'tool_use' then
    begin
      // Forced structured-output tool: its input IS the answer
      if FStructuredToolName <> '' then
      begin
        for i := 0 to High(LToolNames) do
          if LToolNames[i] = FStructuredToolName then
          begin
            LContent := LToolInputs[i];
            LStopReason := 'end_turn';
            Break;
          end;
      end
      else
      begin
        // Replay the tool_use blocks, invoke the functions and continue the
        // streamed conversation.
        LHadToolCall := False;
        for i := 0 to High(LToolNames) do
        begin
          if LToolNames[i] = '' then
            Continue;
          LHadToolCall := True;
          if LToolInputs[i] = '' then
            LToolInputs[i] := '{}';
          LInputObj := TJSONObject.ParseJSONValue(LToolInputs[i]) as TJSONObject;
          if not Assigned(LInputObj) then
            LInputObj := TJSONObject.Create;
          LBlock := TJSONObject.Create;
          try
            LBlock.AddPair('type', 'tool_use');
            LBlock.AddPair('id', LToolIds[i]);
            LBlock.AddPair('name', LToolNames[i]);
            LBlock.AddPair('input', LInputObj);
            AMessages.Add(TClaudeJSONFunctionMessage.Create(LBlock));
            Functions.InvokeFunction(LBlock, LReturnValue);
          finally
            FreeAndNil(LBlock);
          end;
          var LFuncMsg := TClaudeFunctionMessage.Create;
          LFuncMsg.Content := LReturnValue;
          LFuncMsg.Id := LToolIds[i];
          AMessages.Add(LFuncMsg);
        end;
        if LHadToolCall then
        begin
          EnterToolCall;
          try
            // The recursive call fires the final done chunk
            Exit(ChatCompletionStream(ChatConfig, AMessages, AOnChunk));
          finally
            LeaveToolCall;
          end;
        end;
      end;
    end;

    Result.Content := LContent;
    Result.Model := LModel;
    Result.Log_Id := LId;
    Result.Finish_Reason := LStopReason;
    Result.Prompt_Tokens := LInputTokens;
    Result.Completion_Tokens := LOutputTokens;
    Result.Total_Tokens := LInputTokens + LOutputTokens;

    if Assigned(AOnChunk) then
      AOnChunk('', True);
  finally
    FreeAndNil(LSink);
    FreeAndNil(LReqStream);
    FreeAndNil(LBody);
    FreeAndNil(LHttp);
  end;
end;

procedure TAnthropic.ProcessResponse(LJSONResponse: TJSONObject; var AResponse: TChatResponse; out FunctionReturnValue: string; AMessages : TObjectList<TChatMessage>);
var
  LChoices: TJSONArray;
  LChoice: TJSONValue;
  LUsage: TJSONObject;
  FunctionId: string;
  FunctionName: string;
  txt : string;
begin
  if not LJSONResponse.TryGetValue<TJSONArray>('content', LChoices) then
    raise EAnthropicError.Create('Invalid response: missing content array');
  if LJSONResponse.TryGetValue<string>('model', txt) then
    AResponse.Model := txt;
  Log('Choices  ' + LChoices.ToJSON);

  Log('');
  Log('');
  Log(LJSONResponse.ToJSON);

  if LJSONResponse.TryGetValue<string>('id', txt) then
    AResponse.Log_Id := txt;

  LUsage := LJSONResponse.GetValue<TJSONObject>('usage');
  LUsage.TryGetValue('input_tokens', AResponse.Prompt_Tokens);
  LUsage.TryGetValue('output_tokens', AResponse.Completion_Tokens);
  AResponse.Total_Tokens := AResponse.Prompt_Tokens + AResponse.Completion_Tokens;
  if LChoices.Count > 0 then      
  begin
    if (LChoices.Items[0] as TJSONObject).TryGetValue<string>('text', txt) then
      AResponse.Content := txt;
    LChoice := LChoices.Items[0] as TJSONObject;
  end;

  LJSONResponse.TryGetValue<string>('stop_reason', AResponse.Finish_Reason);
  for LChoice in LChoices do
  begin
      var msgType : string;
      if LChoice.TryGetValue<string>('type', msgType) then
      begin
        if msgType = 'tool_use' then
        begin
          FunctionName := LChoice.GetValue<string>('name');
          // Forced structured-output tool: its input IS the answer
          if (FStructuredToolName <> '') and (FunctionName = FStructuredToolName) then
          begin
            AResponse.Content := LChoice.GetValue<TJSONObject>('input').ToJSON;
            AResponse.Finish_Reason := 'end_turn';
            Continue;
          end;
          var msg := TClaudeJSONFunctionMessage.Create(LChoice as TJSONObject);
          AMessages.Add(msg);
          FunctionId := LChoice.GetValue<string>('id');
          // Invoke the function with the arguments
          Functions.InvokeFunction(LChoice as TJSONObject, FunctionReturnValue);
          var funcMsg := TClaudeFunctionMessage.Create;
          funcMsg.Content := FunctionReturnValue;
          funcMsg.Id := FunctionId;
          AMessages.Add(funcMsg);
        end;
      end;
  end;
end;

procedure TAnthropic.HandleErrorResponse(AResponse: TRESTResponse);
var
  LJSONResponse: TJSONObject;
  LJSONMsg: TJSONObject;
  param : string;
begin
  LJSONResponse := TJSONObject.ParseJSONValue(AResponse.Content) as TJSONObject;
  if Assigned(LJSONResponse) then
  try
    if LJSONResponse.TryGetValue<TJSONObject>('error', LJSONMsg) then
    begin
      LJSONMsg.TryGetValue<string>('param', param);
      raise EAnthropicError.CreateFmt(LJSONMsg.GetValue<string>('type'), AResponse.StatusCode, LJSONMsg.GetValue<string>('message'))
    end
    else
      raise EAnthropicError.CreateFmt('', AResponse.StatusCode, AResponse.StatusText);
  finally
    LJSONResponse.Free;
  end
  else
    raise EAnthropicError.CreateFmt('', AResponse.StatusCode, AResponse.StatusText);
end;

constructor TAnthropic.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FFunctions := TClaudeFunctionRegistry.Create;
  FFunctions.OnLog :=
    procedure(const AMessage: string)
    begin
      Log(AMessage);
    end;
end;

class function TAnthropic.CreateChatVisionMessage: TChatVisionMessage;
begin
  Result := TClaudeVisionMessage.Create;
end;

class function TAnthropic.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

destructor TAnthropic.Destroy;
begin
  FreeAndNil(FFunctions);
  inherited;
end;

function TAnthropic.Completion(const AQuestion, AModel: string): string;
var
  LChatConfig: TChatSettings;
  LMessages: TObjectList<TChatMessage>;
  LMsg: TChatMessage;
begin
  LChatConfig.model := AModel;
  LMessages := nil;
  LMsg := nil;
  try
    LMessages := TObjectList<TChatMessage>.Create;
    LMsg := TChatMessage.Create;
    LMsg.Role := 'Human';
    LMsg.Content := AQuestion;
    LMessages.Add(LMsg);
    Result := ChatCompletion(LChatConfig, LMessages).Content;
  finally
    FreeAndNil(LMessages);
  end;
end;

function TAnthropic.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJSONArray: TJSONArray;
  LJSONModel: TJSONObject;
  LBaseJSONObject: TJSONObject;
  i: Integer;
  LModelObj : TBaseModelInfo;
begin
  Result := nil;
  if FModelInfo.Count > 0 then
  begin
    Result := FModelInfo;
    Exit;
  end;
  
  LRESTClient := nil;
  LRESTRequest := nil;
  LRESTResponse := nil;
  LBaseJSONObject := nil;

  try
    CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse);
    LRESTRequest.Resource := '/v1/models';
    LRESTRequest.Method := rmGET;
    LRESTRequest.Response := LRESTResponse;

    // Add your API key to the request header
    LRESTRequest.Params.AddItem('Authorization', 'Bearer ' + FAPIKey, pkHTTPHEADER, [poDoNotEncode]);

    LRESTRequest.Execute;

    if LRESTResponse.StatusCode = 200 then
    begin
      LBaseJSONObject := TJSONObject.ParseJSONValue(LRESTResponse.JSONText) as TJSONObject;
      try
        if LBaseJSONObject.TryGetValue<TJSONArray>('data', LJSONArray) then
        begin
          for i := 0 to LJSONArray.Count - 1 do
          begin
            LJSONModel := LJSONArray.Items[i] as TJSONObject;
            LModelObj := TBaseModelInfo.Create;
            LModelObj.modelName := LJSONModel.GetValue<string>('id');
            LModelObj.version := LJSONModel.GetValue<string>('created_at');
            FModelInfo.Add(LModelObj);
          end;
          Result := FModelInfo;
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

{ TClaudeVisionMessage }

function TClaudeVisionMessage.AsJSON: TJSONObject;
var
  msg : TJSONObject;
  source: TJSONObject;
  contentObj: TJSONObject;
  contentArr: TJSONArray;
  I: Integer;
begin
  msg := TJSONObject.Create;
  if FImageURLs.Count = 0 then
  begin
    msg.AddPair('role', Role);
    msg.AddPair('content', content);
  end
  else
  begin
    contentArr := TJSONArray.Create;
    for I := 0 to FImageURLs.Count -1 do
    begin
      contentObj:= TJSONObject.Create;
      contentObj.AddPair('type', 'image');
      source := TJSONObject.Create;
      source.AddPair('type', 'base64');
      source.AddPair('media_type', FImageURLs[i].mimeType);
      source.AddPair('data', FImageURLs[i].data);
      contentObj.AddPair('source', source);
      contentArr.AddElement(contentObj);
    end;
    contentObj:= TJSONObject.Create;
    contentObj.AddPair('type', 'text');
    contentObj.AddPair('text', content);
    contentArr.AddElement(contentObj);
    msg.AddPair('role', 'user');
    msg.AddPair('content', contentArr);
  end;

  Result := msg;
end;

{ TClaudeFunctionMessage }

function TClaudeFunctionMessage.AsJSON: TJSONObject;
var
  LJSONMsg : TJSONObject;
  LSubMsg : TJSONObject;
  Arr: TJSONArray;
begin
  LJSONMsg := TJSONObject.Create;
  LJSONMsg.AddPair('role', 'user');
  LSubMsg := TJSONObject.Create;
  LSubMsg.AddPair('type', 'tool_result');
  LSubMsg.AddPair('tool_use_id', FId);
  LSubMsg.AddPair('content', Content);
  Arr := TJSONArray.Create;
  Arr.AddElement(LSubMsg);
  LJSONMsg.AddPair('content', Arr);

  Result := LJSONMsg;
end;

constructor TClaudeFunctionMessage.Create;
begin
  inherited;
end;

destructor TClaudeFunctionMessage.Destroy;
begin

  inherited;
end;

{ TClaudeJSONFunctionMessage }

function TClaudeJSONFunctionMessage.AsJSON: TJSONObject;
begin
  Result := FJSON.Clone as TJSONObject;
end;

constructor TClaudeJSONFunctionMessage.Create(json: TJSONObject);
var
  content : TJSONObject;
  arr : TJSONArray;
  c : TJSONOBject;
begin
  inherited Create;
  content := TJSONObject.Create;
  arr := TJSONArray.Create;
  content.AddPair('content', arr);
  content.AddPair('role', 'assistant');
  c := TJSONOBject.Create;
  c.AddPair('type', 'text');
  c.AddPair('text', 'Thinking');
  arr.AddElement(c);
  FJSON := content;
  arr.AddElement(json.Clone as TJSONObject);
end;

destructor TClaudeJSONFunctionMessage.Destroy;
begin
  FreeAndNil(FJSON);
  inherited;
end;

function TClaudeFunctionRegistry.ExtractArguments(const AJSONObject: TJSONObject): TJSONObject;
var
  LInput: TJSONObject;
begin
  if not AJSONObject.TryGetValue<TJSONObject>('input', LInput) then
    raise ELLMFunctionError.Create('Invalid JSON: "input" field is missing or not a valid JSON object');
  Result := LInput.Clone as TJSONObject;
end;

function TClaudeFunctionRegistry.GetAvailableFunctionsJSON(UseStrict: Boolean): TJSONArray;
var
  ToolsArray: TJSONArray;
  FuncDesc: TFunctionDescription;
  ToolObject: TJSONObject;
  functionArray: TArray<string>;
  functionName: string;
begin
  ToolsArray := TJSONArray.Create;
  functionArray := FMethods.Keys.ToArray;

  for functionName in functionArray do
  begin
    if FMethods.TryGetValue(functionName, FuncDesc) then
    begin
      ToolObject := TJSONObject.Create;
      try
        ToolObject.AddPair('name', FuncDesc.Name);
        ToolObject.AddPair('description', FuncDesc.Description);
        if UseStrict then
          ToolObject.AddPair('strict', TJSONBool.Create(True));
        ToolObject.AddPair('input_schema', FuncDesc.Parameters.Clone as TJSONObject);

        ToolsArray.AddElement(ToolObject);
      except
        FreeAndNil(ToolObject);
        raise;
      end;
    end;
  end;

  Result := ToolsArray;
end;


end.
