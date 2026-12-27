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

  // One turn made of content blocks: an assistant turn exactly as the model
  // produced it, or the user turn that carries the tool results.
  TClaudeBlocksMessage = class(TChatMessage)
  private
    FBlocks: TJSONArray;
  public
    // Keeps its own copy of ABlocks
    constructor Create(const ARole: string; ABlocks: TJSONArray);
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  end;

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
    FBaseURL: string;
    procedure CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse);
    function BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
    procedure BuildJSONRequestBody(ARequest: TRESTRequest; ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>);
    procedure ProcessResponse(LJSONResponse: TJSONObject; var AResponse: TChatResponse; AMessages: TObjectList<TChatMessage>; out AHadToolCall: Boolean);
    class function FunctionRegistryClass: TFunctionRegistryClass; override;
    function RunTools(ABlocks: TJSONArray; AMessages: TObjectList<TChatMessage>): Boolean;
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
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // PDF files, as data or by address. Office files are not accepted.
    // https://platform.claude.com/docs/en/build-with-claude/pdf-support
    class function SupportsDocuments: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
    property BaseURL: string read FBaseURL write FBaseURL;
  end;

implementation

type
  // As Claude counts them
  TClaudeUsage = record
    Input, CacheRead, CacheWrite, Output, Thinking: Int64;
  end;

{ TAnthropic }

function TAnthropic.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJSONResponse: TJSONObject;
  LHadToolCall: Boolean;
  LEarlier: TTokenUsage;
begin
  Result := Default(TChatResponse);

  CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse);

  try
    BuildJSONRequestBody(LRESTRequest, ChatConfig, AMessages);
    ExecuteRequest(LRESTRequest);

    if LRESTResponse.StatusCode = 200 then
    begin
      LJSONResponse := LRESTResponse.JSONValue as TJSONObject;
      ProcessResponse(LJSONResponse, Result, AMessages, LHadToolCall);
      if LHadToolCall then
      begin
        EnterToolCall;
        try
          LEarlier := Result.Usage;
          Result := ChatCompletion(ChatConfig, AMessages);
          Result.Usage := LEarlier + Result.Usage;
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

  AClient.BaseURL := FBaseURL;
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

// The API rejects numeric limits and most array limits in a schema. As its
// SDKs do, tell the model about them in the description instead.
// https://platform.claude.com/docs/en/build-with-claude/structured-outputs/schema-rules
procedure MoveLimitsToDescription(ASchema: TJSONValue);
const
  LIMITS: array[0..5] of string = ('minimum', 'maximum', 'multipleOf', 'minItems', 'maxItems', 'uniqueItems');
var
  LObject: TJSONObject;
  LPair: TJSONPair;
  LItem: TJSONValue;
  LName, LText: string;
begin
  if ASchema is TJSONArray then
    for LItem in TJSONArray(ASchema) do
      MoveLimitsToDescription(LItem);
  if not (ASchema is TJSONObject) then
    Exit;
  LObject := TJSONObject(ASchema);

  LText := '';
  for LName in LIMITS do
    if Assigned(LObject.GetValue(LName)) then
    begin
      LPair := LObject.RemovePair(LName);
      if LText <> '' then
        LText := LText + ', ';
      LText := LText + LName + ' ' + LPair.JsonValue.ToJSON;
      LPair.Free;
    end;
  if LText <> '' then
  begin
    LPair := LObject.RemovePair('description');
    if Assigned(LPair) then
      LText := LPair.JsonValue.Value + ' (' + LText + ')';
    LPair.Free;
    LObject.AddPair('description', LText);
  end;

  // Property names are the caller's, so look at the schemas, not the names
  if LObject.GetValue('properties') is TJSONObject then
    for LPair in TJSONObject(LObject.GetValue('properties')) do
      MoveLimitsToDescription(LPair.JsonValue);
  MoveLimitsToDescription(LObject.GetValue('items'));
  MoveLimitsToDescription(LObject.GetValue('anyOf'));
end;

function TAnthropic.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
var
  LJSONMessages: TJSONArray;
  LMessage: TChatMessage;
  LMsgNo: Integer;
  LFormat: TJSONObject;
  LSchema: TJSONObject;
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
    LogUnusedSettings(ChatConfig);
    if UseSetting(csTemperature, ChatConfig) then
    begin
      Result.AddPair('temperature', TJSONNumber.Create(ChatConfig.temperature));
      if UseSetting(csTopP, ChatConfig) then
        Log('Setting top_p was not sent: Claude does not accept it together with temperature');
    end
    else if UseSetting(csTopP, ChatConfig) then
      Result.AddPair('top_p', TJSONNumber.Create(ChatConfig.top_p));
    if UseSetting(csTopK, ChatConfig) then
      Result.AddPair('top_k', TJSONNumber.Create(Round(ChatConfig.top_k)));
    if UseSetting(csStop, ChatConfig) then
      Result.AddPair('stop_sequences', TJSONArray.Create.Add(ChatConfig.stop));
    // The user id has its own object
    if UseSetting(csUser, ChatConfig) then
      Result.AddPair('metadata', TJSONObject.Create.AddPair('user_id', ChatConfig.user));

    if Assigned(ChatConfig.ResponseSchema) then
    begin
      LFormat := TJSONObject.Create;
      Result.AddPair('output_config', TJSONObject.Create.AddPair('format', LFormat));
      LFormat.AddPair('type', 'json_schema');
      LSchema := BuildSchemaJSON(ChatConfig.ResponseSchema);
      LFormat.AddPair('schema', LSchema);
      MoveLimitsToDescription(LSchema);
    end;
    if Functions.Count > 0 then
      Result.AddPair('tools', Functions.GetAvailableFunctionsJSON(False));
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

// Puts what the deltas delivered into the blocks they belong to.
procedure CompleteBlocks(ABlocks: TJSONArray; const ATexts, ASignatures: TArray<string>);

  procedure Put(ABlock: TJSONObject; const AName: string; AValue: TJSONValue);
  var
    LPair: TJSONPair;
  begin
    LPair := ABlock.Get(AName);
    if Assigned(LPair) then
      LPair.JsonValue := AValue
    else
      ABlock.AddPair(AName, AValue);
  end;

var
  LBlock: TJSONObject;
  LInput: TJSONValue;
  LKind: string;
  I: Integer;
begin
  for I := 0 to ABlocks.Count - 1 do
  begin
    LBlock := ABlocks.Items[I] as TJSONObject;
    LKind := LBlock.GetValue<string>('type', '');
    if ATexts[I] <> '' then
    begin
      if (LKind = 'text') or (LKind = 'thinking') then
        Put(LBlock, LKind, TJSONString.Create(ATexts[I]))
      else if LKind = 'tool_use' then
      begin
        LInput := TJSONObject.ParseJSONValue(ATexts[I]);
        if not (LInput is TJSONObject) then
        begin
          LInput.Free;
          raise EAnthropicError.Create('Anthropic sent tool input that is not a JSON object');
        end;
        Put(LBlock, 'input', LInput);
      end;
    end;
    if ASignatures[I] <> '' then
      Put(LBlock, 'signature', TJSONString.Create(ASignatures[I]));
  end;
end;

// Counts that AUsage does not mention stay as they are: a stream gives those of
// the input first, and the output later.
procedure ReadUsage(AUsage: TJSONObject; var ACounts: TClaudeUsage);

  procedure Read(const AName: string; var ACount: Int64);
  var
    LCount: Int64;
  begin
    // TryGetValue clears its result when there is no such value
    if AUsage.TryGetValue<Int64>(AName, LCount) then
      ACount := LCount;
  end;

begin
  Read('input_tokens', ACounts.Input);
  Read('cache_read_input_tokens', ACounts.CacheRead);
  Read('cache_creation_input_tokens', ACounts.CacheWrite);
  Read('output_tokens', ACounts.Output);
  Read('output_tokens_details.thinking_tokens', ACounts.Thinking);
end;

// Claude's input_tokens leaves out what was read from or written to the cache
function ToTokenUsage(const ACounts: TClaudeUsage): TTokenUsage;
begin
  Result := Default(TTokenUsage);
  Result.Requests := 1;
  Result.InputTokens := ACounts.Input + ACounts.CacheRead + ACounts.CacheWrite;
  Result.CachedTokens := ACounts.CacheRead;
  Result.CacheWriteTokens := ACounts.CacheWrite;
  Result.OutputTokens := ACounts.Output;
  Result.ReasoningTokens := ACounts.Thinking;
end;

function TAnthropic.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LHttp: THTTPClient;
  LResp: IHTTPResponse;
  LBody: TJSONObject;
  LReqStream: TStringStream;
  LSink: TSSEParserStream;
  LContent: string;
  LModel: string;
  LId: string;
  LStopReason: string;
  LCounts: TClaudeUsage;
  LTokens: TTokenUsage;
  // The content blocks so far, and what their deltas have added to each
  LBlocks: TJSONArray;
  LTexts: TArray<string>;
  LSignatures: TArray<string>;
begin
  Result := Default(TChatResponse);
  LContent := '';
  LModel := '';
  LId := '';
  LStopReason := '';
  LCounts := Default(TClaudeUsage);
  LTexts := nil;
  LSignatures := nil;

  LBody := BuildRequestBodyJSON(ChatConfig, AMessages);
  LBody.AddPair('stream', TJSONBool.Create(True));
  Log(LBody.ToJSON);

  LSink := nil;
  LReqStream := nil;
  LBlocks := TJSONArray.Create;
  LHttp := THTTPClient.Create;
  try
    LHttp.ConnectionTimeout := 60000;
    LHttp.ResponseTimeout := 300000;

    LReqStream := TStringStream.Create(LBody.ToJSON, TEncoding.UTF8);

    LSink := TSSEParserStream.Create(
      procedure(const AEventName, AData: string)
      var
        LJSON: TJSONObject;
        LMsg: TJSONObject;
        LDelta: TJSONObject;
        LUsage: TJSONObject;
        LCB: TJSONObject;
        LIdx: Integer;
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
                ReadUsage(LUsage, LCounts);
            end;
          end
          else if AEventName = 'content_block_start' then
          begin
            // The block as it starts out; its text, reasoning or tool input
            // follows in deltas
            if LJSON.TryGetValue<TJSONObject>('content_block', LCB) then
            begin
              LBlocks.AddElement(LCB.Clone as TJSONObject);
              SetLength(LTexts, LBlocks.Count);
              SetLength(LSignatures, LBlocks.Count);
            end;
          end
          else if AEventName = 'content_block_delta' then
          begin
            LIdx := LJSON.GetValue<Integer>('index', 0);
            if LJSON.TryGetValue<TJSONObject>('delta', LDelta) and
               (LIdx >= 0) and (LIdx < LBlocks.Count) then
            begin
              LStr := LDelta.GetValue<string>('type', '');
              if LStr = 'text_delta' then
              begin
                LChunk := LDelta.GetValue<string>('text', '');
                LTexts[LIdx] := LTexts[LIdx] + LChunk;
                LContent := LContent + LChunk;
                if (LChunk <> '') and Assigned(AOnChunk) then
                  AOnChunk(LChunk, False);
              end
              else if LStr = 'thinking_delta' then
                LTexts[LIdx] := LTexts[LIdx] + LDelta.GetValue<string>('thinking', '')
              else if LStr = 'signature_delta' then
                LSignatures[LIdx] := LSignatures[LIdx] + LDelta.GetValue<string>('signature', '')
              else if LStr = 'input_json_delta' then
                LTexts[LIdx] := LTexts[LIdx] + LDelta.GetValue<string>('partial_json', '');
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
              ReadUsage(LUsage, LCounts);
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

    LResp := ExecuteStream(LSink,
      function: IHTTPResponse
      var
        LReq: IHTTPRequest;
      begin
        LReq := LHttp.GetRequest('POST', FBaseURL + '/v1/messages');
        LReq.AddHeader('x-api-key', FAPIKey);
        LReq.AddHeader('anthropic-version', '2023-06-01');
        LReq.AddHeader('Content-Type', 'application/json');
        LReq.AddHeader('Accept', 'text/event-stream');
        LReqStream.Position := 0;
        LReq.SourceStream := LReqStream;
        Result := LHttp.Execute(LReq, LSink);
      end);
    if (LResp.StatusCode < 200) or (LResp.StatusCode >= 300) then
    begin
      LSink.Flush;
      raise EAnthropicError.CreateFmt('', LResp.StatusCode,
        ApiErrorMessage(LSink.OtherText, LResp.StatusText));
    end;
    LSink.Flush;
    LTokens := ToTokenUsage(LCounts);
    ReportUsage(LTokens);

    if LStopReason = 'tool_use' then
    begin
      CompleteBlocks(LBlocks, LTexts, LSignatures);
      if RunTools(LBlocks, AMessages) then
      begin
        EnterToolCall;
        try
          // The recursive call fires the final done chunk
          Result := ChatCompletionStream(ChatConfig, AMessages, AOnChunk);
          Result.Usage := LTokens + Result.Usage;
          Exit;
        finally
          LeaveToolCall;
        end;
      end;
    end;

    Result.Content := LContent;
    Result.Model := LModel;
    Result.Log_Id := LId;
    Result.Finish_Reason := LStopReason;
    Result.Usage := LTokens;

    if Assigned(AOnChunk) then
      AOnChunk('', True);
  finally
    FreeAndNil(LSink);
    FreeAndNil(LBlocks);
    FreeAndNil(LReqStream);
    FreeAndNil(LBody);
    FreeAndNil(LHttp);
  end;
end;

// Runs every tool the model asked for in one assistant turn. That turn and the
// results are added to AMessages together, once all the tools have succeeded:
// the API rejects a tool_use without its tool_result.
function TAnthropic.RunTools(ABlocks: TJSONArray; AMessages: TObjectList<TChatMessage>): Boolean;
var
  LBlock: TJSONValue;
  LResults: TJSONArray;
  LResult: TJSONObject;
  LReturnValue: string;
begin
  LResults := TJSONArray.Create;
  try
    for LBlock in ABlocks do
      if LBlock.GetValue<string>('type', '') = 'tool_use' then
      begin
        Functions.InvokeFunction(LBlock as TJSONObject, LReturnValue);
        LResult := TJSONObject.Create;
        LResults.AddElement(LResult);
        LResult.AddPair('type', 'tool_result');
        LResult.AddPair('tool_use_id', LBlock.GetValue<string>('id'));
        LResult.AddPair('content', LReturnValue);
      end;
    Result := LResults.Count > 0;
    if Result then
    begin
      AMessages.Add(TClaudeBlocksMessage.Create('assistant', ABlocks));
      AMessages.Add(TClaudeBlocksMessage.Create('user', LResults));
    end;
  finally
    LResults.Free;
  end;
end;

procedure TAnthropic.ProcessResponse(LJSONResponse: TJSONObject; var AResponse: TChatResponse; AMessages: TObjectList<TChatMessage>; out AHadToolCall: Boolean);
var
  LBlocks: TJSONArray;
  LBlock: TJSONValue;
  LUsage: TJSONObject;
  LCounts: TClaudeUsage;
begin
  AHadToolCall := False;
  if not LJSONResponse.TryGetValue<TJSONArray>('content', LBlocks) then
    raise EAnthropicError.Create('Invalid response: missing content array');
  Log(LJSONResponse.ToJSON);

  AResponse.Model := LJSONResponse.GetValue<string>('model', '');
  AResponse.Log_Id := LJSONResponse.GetValue<string>('id', '');
  AResponse.Finish_Reason := LJSONResponse.GetValue<string>('stop_reason', '');

  LCounts := Default(TClaudeUsage);
  if LJSONResponse.TryGetValue<TJSONObject>('usage', LUsage) then
    ReadUsage(LUsage, LCounts);
  AResponse.Usage := ToTokenUsage(LCounts);
  ReportUsage(AResponse.Usage);

  // Thinking and tool_use blocks may come before, between or after the text
  for LBlock in LBlocks do
    if LBlock.GetValue<string>('type', '') = 'text' then
      AResponse.Content := AResponse.Content + LBlock.GetValue<string>('text', '');

  // With any other stop reason a tool call may be cut short
  if AResponse.Finish_Reason = 'tool_use' then
    AHadToolCall := RunTools(LBlocks, AMessages);
end;

procedure TAnthropic.HandleErrorResponse(AResponse: TRESTResponse);
var
  LJSON: TJSONValue;
  LType: string;
begin
  LType := '';
  LJSON := TJSONObject.ParseJSONValue(AResponse.Content);
  try
    if LJSON is TJSONObject then
      LJSON.TryGetValue<string>('error.type', LType);
  finally
    LJSON.Free;
  end;
  raise EAnthropicError.CreateFmt(LType, AResponse.StatusCode,
    ApiErrorMessage(AResponse.Content, AResponse.StatusText));
end;

class function TAnthropic.FunctionRegistryClass: TFunctionRegistryClass;
begin
  Result := TClaudeFunctionRegistry;
end;

constructor TAnthropic.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FBaseURL := 'https://api.anthropic.com';
  FFunctions := NewFunctionRegistry;
end;

class function TAnthropic.CreateChatVisionMessage: TChatVisionMessage;
begin
  Result := TClaudeVisionMessage.Create;
end;

class function TAnthropic.SupportsDocuments: Boolean;
begin
  Result := True;
end;

class function TAnthropic.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if Result = '' then
    Result := PDFOnlyProblem(AAttachment, 'Claude');
end;

// https://platform.claude.com/docs/en/build-with-claude/thinking/reference/configuration
function TAnthropic.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  case ASetting of
    csTemperature, csTopP, csTopK:
      // Later models answer any value but their default with a 400
      if not (AModel.Contains('-4-5') or AModel.Contains('-4-6')) then
        Result := 'Claude 4.7 and later choose it themselves';
    csSeed, csN, csPresencePenalty, csFrequencyPenalty, csStore:
      Result := 'Claude has no such setting';
    csJsonMode:
      Result := 'Claude needs a class to describe the JSON: use structured output';
  end;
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
    LMsg.Role := 'user';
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
  LAfter: string;
  LMore: Boolean;
begin
  if FModelInfo.Count > 0 then
  begin
    Result := FModelInfo;
    Exit;
  end;
  
  LAfter := '';
  repeat
    LMore := False;
    CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse);
    LBaseJSONObject := nil;
    try
      LRESTRequest.Resource := '/v1/models';
      LRESTRequest.Method := rmGET;
      LRESTRequest.AddParameter('limit', '1000', pkQUERY); // the maximum
      if LAfter <> '' then
        LRESTRequest.AddParameter('after_id', LAfter, pkQUERY);
      LRESTRequest.Execute;
      if LRESTResponse.StatusCode <> 200 then
        HandleErrorResponse(LRESTResponse);

      LBaseJSONObject := TJSONObject.ParseJSONValue(LRESTResponse.JSONText) as TJSONObject;
      if Assigned(LBaseJSONObject) and LBaseJSONObject.TryGetValue<TJSONArray>('data', LJSONArray) then
      begin
        for i := 0 to LJSONArray.Count - 1 do
        begin
          LJSONModel := LJSONArray.Items[i] as TJSONObject;
          LModelObj := TBaseModelInfo.Create;
          LModelObj.modelName := LJSONModel.GetValue<string>('id');
          LModelObj.version := LJSONModel.GetValue<string>('created_at');
          FModelInfo.Add(LModelObj);
        end;
        LAfter := LBaseJSONObject.GetValue<string>('last_id', '');
        LMore := LBaseJSONObject.GetValue<Boolean>('has_more', False) and
          (LAfter <> '') and (LJSONArray.Count > 0);
      end;
    finally
      FreeAndNil(LBaseJSONObject);
      FreeAndNil(LRESTResponse);
      FreeAndNil(LRESTRequest);
      FreeAndNil(LRESTClient);
    end;
  until not LMore;
  Result := FModelInfo;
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
  for I := 0 to FImageURLs.Count - 1 do
    if FImageURLs[I].Kind = cakDocument then
      TAnthropic.CheckDocument(FImageURLs[I]);

  msg := TJSONObject.Create;
  if FImageURLs.Count = 0 then
  begin
    msg.AddPair('role', Role.ToLower);
    msg.AddPair('content', content);
  end
  else
  begin
    contentArr := TJSONArray.Create;
    for I := 0 to FImageURLs.Count -1 do
    begin
      contentObj:= TJSONObject.Create;
      if FImageURLs[I].IsTextDocument then
      begin
        contentObj.AddPair('type', 'text');
        contentObj.AddPair('text', FImageURLs[I].AsTextBlock);
        contentArr.AddElement(contentObj);
        Continue;
      end;
      if FImageURLs[I].Kind = cakDocument then
      begin
        contentObj.AddPair('type', 'document');
        if FImageURLs[I].FileName <> '' then
          contentObj.AddPair('title', FImageURLs[I].FileName);
      end
      else
        contentObj.AddPair('type', 'image');
      source := TJSONObject.Create;
      if (FImageURLs[i].url <> '') and (FImageURLs[i].data = '') then
      begin
        source.AddPair('type', 'url');
        source.AddPair('url', FImageURLs[i].url);
      end
      else
      begin
        source.AddPair('type', 'base64');
        source.AddPair('media_type', FImageURLs[i].mimeType);
        source.AddPair('data', FImageURLs[i].data);
      end;
      contentObj.AddPair('source', source);
      contentArr.AddElement(contentObj);
    end;
    if content <> '' then // an empty text block is not allowed
    begin
      contentObj:= TJSONObject.Create;
      contentObj.AddPair('type', 'text');
      contentObj.AddPair('text', content);
      contentArr.AddElement(contentObj);
    end;
    msg.AddPair('role', 'user');
    msg.AddPair('content', contentArr);
  end;

  Result := msg;
end;

{ TClaudeBlocksMessage }

constructor TClaudeBlocksMessage.Create(const ARole: string; ABlocks: TJSONArray);
begin
  inherited Create;
  Role := ARole;
  FBlocks := ABlocks.Clone as TJSONArray;
end;

destructor TClaudeBlocksMessage.Destroy;
begin
  FBlocks.Free;
  inherited;
end;

function TClaudeBlocksMessage.AsJSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('role', Role);
  Result.AddPair('content', FBlocks.Clone as TJSONArray);
end;

{ TClaudeFunctionRegistry }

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
