unit Test.ApiDocs.AnthropicGemini;

// Checks the Anthropic and Gemini clients against the published
// documentation, read on 2026-12-23. No network and no API key: the provider
// is played by TLocalServer.
//
//   Anthropic  https://platform.claude.com/docs/en/api/messages/create
//              https://platform.claude.com/docs/en/api/versioning
//              https://platform.claude.com/docs/en/agents-and-tools/tool-use/handle-tool-calls
//              https://platform.claude.com/docs/en/build-with-claude/structured-outputs/schema-rules
//   Gemini     https://ai.google.dev/gemini-api/docs/function-calling
//              https://ai.google.dev/gemini-api/docs/thought-signatures
//              https://ai.google.dev/api/generate-content

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TAnthropicDocTests = class
  public
    [Test] procedure Text_After_Thinking_Is_The_Answer;
    [Test] procedure Completion_Uses_The_User_Role;
    [Test] procedure User_Goes_In_Metadata_And_Seed_Is_Not_Sent;
    [Test] procedure Image_Url_Is_Sent_As_A_Url_Source;
    [Test] procedure Tool_Turn_Is_Replayed_Unchanged;
    [Test] procedure Streamed_Tool_Turn_Is_Replayed_Unchanged;
    [Test] procedure Cut_Off_Tool_Call_Is_Not_Run;
    [Test] procedure Failing_Tool_Leaves_The_History_Valid;
    [Test] procedure Structured_Output_Uses_Output_Config;
    [Test] procedure Every_Request_Names_The_Api_Version;
    [Test] procedure All_Pages_Of_Models_Are_Listed;
    [Test] procedure Streaming_Http_Error_Carries_The_Api_Message;
  end;

  [TestFixture]
  TGeminiDocTests = class
  public
    [Test] procedure Parallel_Calls_Are_All_Run_And_Replayed_Together;
    [Test] procedure Streamed_Parallel_Calls_Are_All_Run_And_Replayed_Together;
    [Test] procedure System_Prompt_Is_A_System_Instruction;
    [Test] procedure Image_File_Gets_Its_Mime_Type;
    [Test] procedure Image_Url_Is_Sent_As_File_Data;
    [Test] procedure Usage_And_Model_Are_Reported;
    [Test] procedure Function_Limit_Is_An_Error;
    [Test] procedure Failed_Function_Is_An_Error;
    [Test] procedure Blocked_Prompt_Is_Explained;
    [Test] procedure All_Pages_Of_Models_Are_Listed;
    [Test] procedure Streaming_Http_Error_Carries_The_Api_Message;
  end;

  [TestFixture]
  TStrictSchemaDocTests = class
  public
    // https://developers.openai.com/api/docs/guides/structured-outputs
    [Test] procedure Optional_Field_May_Be_Null;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.NetEncoding,
  System.Generics.Collections,
  PasDantic.Attributes,
  Test.LocalServer,
  uLLM,
  uLLM.Functions,
  uLLM.OpenAI,
  uLLM.Anthropic,
  uLLM.Google.Gemini;

type
  TSample = class
  public
    [Range(1, 5)]
    Stars: Integer;
    [Optional]
    Nickname: string;
    [Optional]
    [AllowedValues('red,blue')]
    Colour: string;
  end;

  TOpenGemini = class(TGemini)
  public
    function Body(const AConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
  end;

  TOpenOpenAI = class(TOpenAI)
  public
    function Body(const AConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
  end;

const
  CLAUDE_USAGE = '"model":"claude-x","id":"msg_1","usage":{"input_tokens":1,"output_tokens":2}';
  CLAUDE_DONE = '{"content":[{"type":"text","text":"done"}],"stop_reason":"end_turn",' + CLAUDE_USAGE + '}';
  CLAUDE_BLOCKS = '[{"type":"thinking","thinking":"hmm","signature":"sig=="},' +
    '{"type":"text","text":"Let me look"},' +
    '{"type":"tool_use","id":"t1","name":"ping","input":{"a":1}},' +
    '{"type":"tool_use","id":"t2","name":"ping","input":{}}]';
  CLAUDE_RESULTS = '{"role":"user","content":[' +
    '{"type":"tool_result","tool_use_id":"t1","content":"pong"},' +
    '{"type":"tool_result","tool_use_id":"t2","content":"pong"}]}';
  GEMINI_CALLS = '[{"functionCall":{"id":"g1","name":"ping","args":{"a":1}},"thoughtSignature":"sig=="},' +
    '{"functionCall":{"id":"g2","name":"ping","args":{}}}]';
  GEMINI_DONE = '{"candidates":[{"content":{"role":"model","parts":[{"text":"done"}]},"finishReason":"STOP"}],' +
    '"usageMetadata":{"promptTokenCount":3,"candidatesTokenCount":4,"thoughtsTokenCount":2,"totalTokenCount":9},"modelVersion":"gemini-x"}';

function TOpenGemini.Body(const AConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  Result := BuildJSONRequestBody(AConfig, AMessages);
end;

function TOpenOpenAI.Body(const AConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  Result := BuildRequestBodyJSON(AConfig, AMessages);
end;

function NewMessages(const ASystem: string = ''): TObjectList<TChatMessage>;
var
  LMessage: TChatMessage;
begin
  Result := TObjectList<TChatMessage>.Create;
  if ASystem <> '' then
  begin
    LMessage := TChatMessage.Create;
    LMessage.Role := 'system';
    LMessage.Content := ASystem;
    Result.Add(LMessage);
  end;
  LMessage := TChatMessage.Create;
  LMessage.Role := 'user';
  LMessage.Content := 'go';
  Result.Add(LMessage);
end;

// Registers 'ping', which appends to ACalls each time it runs.
procedure RegisterPing(ALLM: TBaseLLM; ACalls: TStrings);
begin
  ALLM.Functions.RegisterFunction('ping', 'Answers pong',
    TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
    function(const AArgs: TJSONObject): string
    begin
      ACalls.Add(AArgs.ToJSON);
      Result := 'pong';
    end);
end;

function Compact(const AJSON: string): string;
var
  LValue: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AJSON);
  try
    Assert.IsNotNull(LValue, 'not JSON: ' + AJSON);
    Result := LValue.ToJSON;
  finally
    LValue.Free;
  end;
end;

function Part(const AJSON, APath: string): string;
var
  LValue, LFound: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AJSON);
  try
    LFound := LValue.FindValue(APath);
    if Assigned(LFound) then
      Result := LFound.ToJSON
    else
      Result := '';
  finally
    LValue.Free;
  end;
end;

function InTurn(const AReplies: TArray<string>): TLocalResponder;
var
  LTurn: Integer;
begin
  LTurn := 0;
  Result :=
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := AReplies[LTurn];
      Inc(LTurn);
    end;
end;

type
  // Given to each scenario ready to use, and freed afterwards
  TClaudeScenario = reference to procedure(AServer: TLocalServer; ALLM: TAnthropic;
    AMessages: TObjectList<TChatMessage>; ACalls: TStringList);
  TGeminiScenario = reference to procedure(AServer: TLocalServer; ALLM: TOpenGemini;
    AMessages: TObjectList<TChatMessage>; ACalls: TStringList);

procedure WithClaude(const AResponder: TLocalResponder; const AScenario: TClaudeScenario);
var
  LServer: TLocalServer;
  LLLM: TAnthropic;
  LMessages: TObjectList<TChatMessage>;
  LCalls: TStringList;
begin
  LServer := TLocalServer.Create(AResponder);
  LLLM := TAnthropic.Create('dummy-key');
  LMessages := NewMessages;
  LCalls := TStringList.Create;
  try
    LLLM.BaseURL := LServer.URL;
    AScenario(LServer, LLLM, LMessages, LCalls);
  finally
    LCalls.Free;
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure WithGemini(const AResponder: TLocalResponder; const AScenario: TGeminiScenario);
var
  LServer: TLocalServer;
  LLLM: TOpenGemini;
  LMessages: TObjectList<TChatMessage>;
  LCalls: TStringList;
begin
  LServer := TLocalServer.Create(AResponder);
  LLLM := TOpenGemini.Create('dummy-key');
  LMessages := NewMessages('be brief');
  LCalls := TStringList.Create;
  try
    LLLM.BaseURL := LServer.URL;
    AScenario(LServer, LLLM, LMessages, LCalls);
  finally
    LCalls.Free;
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

function Sse(const AEvent, AData: string): string;
begin
  Result := 'event: ' + AEvent + #10 + 'data: ' + AData + #10#10;
end;

{ TAnthropicDocTests }

procedure TAnthropicDocTests.Text_After_Thinking_Is_The_Answer;
begin
  WithClaude(InTurn(['{"content":[{"type":"thinking","thinking":"","signature":"x"},' +
    '{"type":"text","text":"Hi "},{"type":"text","text":"there"}],"stop_reason":"end_turn",' + CLAUDE_USAGE + '}']),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      Assert.AreEqual('Hi there', ALLM.ChatCompletion(LSettings, AMessages).Content);
    end);
end;

procedure TAnthropicDocTests.Completion_Uses_The_User_Role;
begin
  WithClaude(InTurn([CLAUDE_DONE]),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    begin
      Assert.AreEqual('done', ALLM.Completion('hi', ''));
      Assert.AreEqual('"user"', Part(AServer.Body(0), 'messages[0].role'));
    end);
end;

procedure TAnthropicDocTests.User_Goes_In_Metadata_And_Seed_Is_Not_Sent;
begin
  WithClaude(InTurn([CLAUDE_DONE]),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      LSettings.user := 'u-1';
      LSettings.seed := 5;
      ALLM.ChatCompletion(LSettings, AMessages);
      Assert.AreEqual('{"user_id":"u-1"}', Part(AServer.Body(0), 'metadata'));
      Assert.AreEqual('', Part(AServer.Body(0), 'user'));
      Assert.AreEqual('', Part(AServer.Body(0), 'seed'));
    end);
end;

procedure TAnthropicDocTests.Image_Url_Is_Sent_As_A_Url_Source;
var
  LMessage: TChatVisionMessage;
  LJSON: TJSONObject;
begin
  LJSON := nil;
  LMessage := TAnthropic.CreateChatVisionMessage;
  try
    LMessage.Role := 'user';
    LMessage.AddImageURL('https://example.com/a.png');
    LJSON := LMessage.AsJSON;
    // No text was given, and an empty text block is not allowed
    Assert.AreEqual('{"role":"user","content":[{"type":"image","source":' +
      '{"type":"url","url":"https://example.com/a.png"}}]}', LJSON.ToJSON.Replace('\/', '/'));
  finally
    LJSON.Free;
    LMessage.Free;
  end;
end;

procedure CheckClaudeReplay(AServer: TLocalServer; ACalls: TStringList);
begin
  Assert.AreEqual(2, ACalls.Count);
  Assert.AreEqual('{"a":1}', ACalls[0]);
  // One assistant turn, unchanged, then one user turn with every result
  Assert.AreEqual(Compact('{"role":"assistant","content":' + CLAUDE_BLOCKS + '}'),
    Part(AServer.Body(1), 'messages[1]'));
  Assert.AreEqual(Compact(CLAUDE_RESULTS), Part(AServer.Body(1), 'messages[2]'));
  Assert.AreEqual('', Part(AServer.Body(1), 'messages[3]'));
end;

procedure TAnthropicDocTests.Tool_Turn_Is_Replayed_Unchanged;
begin
  WithClaude(InTurn(['{"content":' + CLAUDE_BLOCKS + ',"stop_reason":"tool_use",' + CLAUDE_USAGE + '}', CLAUDE_DONE]),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      RegisterPing(ALLM, ACalls);
      Assert.AreEqual('done', ALLM.ChatCompletion(LSettings, AMessages).Content);
      CheckClaudeReplay(AServer, ACalls);
    end);
end;

procedure TAnthropicDocTests.Streamed_Tool_Turn_Is_Replayed_Unchanged;
begin
  WithClaude(InTurn([
    Sse('message_start', '{"message":{"id":"m","model":"claude-x","usage":{"input_tokens":1}}}') +
    Sse('content_block_start', '{"index":0,"content_block":{"type":"thinking","thinking":"","signature":""}}') +
    Sse('content_block_delta', '{"index":0,"delta":{"type":"thinking_delta","thinking":"hm"}}') +
    Sse('content_block_delta', '{"index":0,"delta":{"type":"thinking_delta","thinking":"m"}}') +
    Sse('content_block_delta', '{"index":0,"delta":{"type":"signature_delta","signature":"sig=="}}') +
    Sse('content_block_start', '{"index":1,"content_block":{"type":"text","text":""}}') +
    Sse('content_block_delta', '{"index":1,"delta":{"type":"text_delta","text":"Let me look"}}') +
    Sse('content_block_start', '{"index":2,"content_block":{"type":"tool_use","id":"t1","name":"ping","input":{}}}') +
    Sse('content_block_delta', '{"index":2,"delta":{"type":"input_json_delta","partial_json":"{\"a\""}}') +
    Sse('content_block_delta', '{"index":2,"delta":{"type":"input_json_delta","partial_json":":1}"}}') +
    Sse('content_block_start', '{"index":3,"content_block":{"type":"tool_use","id":"t2","name":"ping","input":{}}}') +
    Sse('message_delta', '{"delta":{"stop_reason":"tool_use"},"usage":{"output_tokens":9}}'),
    Sse('message_start', '{"message":{"id":"m2","model":"claude-x","usage":{"input_tokens":1}}}') +
    Sse('content_block_start', '{"index":0,"content_block":{"type":"text","text":""}}') +
    Sse('content_block_delta', '{"index":0,"delta":{"type":"text_delta","text":"done"}}') +
    Sse('message_delta', '{"delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":9}}')]),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
      LResponse: TChatResponse;
    begin
      RegisterPing(ALLM, ACalls);
      LResponse := ALLM.ChatCompletionStream(LSettings, AMessages, nil);
      Assert.AreEqual('done', LResponse.Content);
      Assert.AreEqual(2, Integer(Length(LResponse.Tool_Calls)));
      Assert.AreEqual('t1', LResponse.Tool_Calls[0].Id);
      Assert.AreEqual('t2', LResponse.Tool_Calls[1].Id);
      CheckClaudeReplay(AServer, ACalls);
    end);
end;

procedure TAnthropicDocTests.Cut_Off_Tool_Call_Is_Not_Run;
begin
  WithClaude(InTurn(['{"content":' + CLAUDE_BLOCKS + ',"stop_reason":"max_tokens",' + CLAUDE_USAGE + '}']),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      RegisterPing(ALLM, ACalls);
      Assert.AreEqual('max_tokens', ALLM.ChatCompletion(LSettings, AMessages).Finish_Reason);
      Assert.AreEqual(0, ACalls.Count);
      Assert.AreEqual(1, Integer(AMessages.Count));
    end);
end;

procedure TAnthropicDocTests.Failing_Tool_Leaves_The_History_Valid;
begin
  // Every tool_use must be followed by its tool_result, so a turn whose tool
  // raised must not stay in the caller's history.
  WithClaude(InTurn(['{"content":[{"type":"tool_use","id":"t1","name":"boom","input":{}}],"stop_reason":"tool_use",' +
    CLAUDE_USAGE + '}']),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    begin
      ALLM.Functions.RegisterFunction('boom', 'Fails',
        TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
        function(const AArgs: TJSONObject): string
        begin
          raise EInOutError.Create('disk on fire');
        end);
      Assert.WillRaiseAny(
        procedure
        var
          LSettings: TChatSettings;
        begin
          ALLM.ChatCompletion(LSettings, AMessages);
        end);
      Assert.AreEqual(1, Integer(AMessages.Count));
    end);
end;

procedure TAnthropicDocTests.Structured_Output_Uses_Output_Config;
begin
  // Forcing a tool is rejected by current models, and so are minimum/maximum
  WithClaude(InTurn([CLAUDE_DONE]),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
      LBody: string;
    begin
      LSettings.ResponseSchema := TSample;
      ALLM.ChatCompletion(LSettings, AMessages);
      LBody := AServer.Body(0);
      Assert.AreEqual('"json_schema"', Part(LBody, 'output_config.format.type'));
      Assert.AreEqual('"integer"', Part(LBody, 'output_config.format.schema.properties.Stars.type'));
      Assert.AreEqual('false', Part(LBody, 'output_config.format.schema.additionalProperties'));
      Assert.AreEqual('', Part(LBody, 'tool_choice'));
      Assert.DoesNotContain(LBody, '"minimum"');
      Assert.DoesNotContain(LBody, '"maximum"');
      // The limits are still told to the model
      Assert.Contains(Part(LBody, 'output_config.format.schema.properties.Stars.description'), '5');
    end);
end;

procedure TAnthropicDocTests.Every_Request_Names_The_Api_Version;
begin
  WithClaude(InTurn([CLAUDE_DONE, Sse('message_stop', '{}'),
    '{"data":[{"id":"claude-a","created_at":"x"}],"has_more":false}']),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LConfig: TChatSettings;
      I: Integer;
    begin
      ALLM.ChatCompletion(LConfig, AMessages);
      ALLM.ChatCompletionStream(LConfig, AMessages, procedure(const AChunk: string; ADone: Boolean) begin end);
      Assert.AreEqual(1, Integer(ALLM.ModelInfo.Count));
      for I := 0 to 2 do
        Assert.AreEqual('2026-10-21', AServer.Header(I, 'anthropic-version'), I.ToString);
    end);
end;

procedure TAnthropicDocTests.All_Pages_Of_Models_Are_Listed;
begin
  WithClaude(InTurn([
    '{"data":[{"id":"claude-a","created_at":"x"}],"has_more":true,"last_id":"claude-a"}',
    '{"data":[{"id":"claude-b","created_at":"x"}],"has_more":false,"last_id":"claude-b"}']),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    begin
      Assert.AreEqual(2, Integer(ALLM.ModelInfo.Count));
      Assert.Contains(AServer.Query(1), 'after_id=claude-a');
      // One credential per request
      Assert.AreEqual('dummy-key', AServer.Header(0, 'x-api-key'));
      Assert.AreEqual('', AServer.Header(0, 'Authorization'));
    end);
end;

procedure CheckStreamError(const AProc: TProc);
var
  LMessage: string;
begin
  LMessage := '';
  try
    AProc();
  except
    on E: Exception do
      LMessage := E.Message;
  end;
  Assert.Contains(LMessage, 'no such model');
end;

function NoSuchModel: TLocalResponder;
begin
  Result :=
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 404;
      Result := '{"error":{"message":"no such model"}}';
    end;
end;

procedure TAnthropicDocTests.Streaming_Http_Error_Carries_The_Api_Message;
begin
  WithClaude(NoSuchModel(),
    procedure(AServer: TLocalServer; ALLM: TAnthropic; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    begin
      CheckStreamError(
        procedure
        var
          LSettings: TChatSettings;
        begin
          ALLM.ChatCompletionStream(LSettings, AMessages, nil);
        end);
    end);
end;

{ TGeminiDocTests }

procedure CheckGeminiReplay(AServer: TLocalServer; ACalls: TStringList);
begin
  Assert.AreEqual(2, ACalls.Count);
  // "FC1 + signature, FC2" then "FR1, FR2"; interleaving them is a 400
  Assert.AreEqual(Compact('{"role":"model","parts":' + GEMINI_CALLS + '}'),
    Part(AServer.Body(1), 'contents[1]'));
  Assert.AreEqual('{"role":"user","parts":[' +
    '{"functionResponse":{"id":"g1","name":"ping","response":{"result":"pong"}}},' +
    '{"functionResponse":{"id":"g2","name":"ping","response":{"result":"pong"}}}]}',
    Part(AServer.Body(1), 'contents[2]'));
  Assert.AreEqual('', Part(AServer.Body(1), 'contents[3]'));
end;

procedure TGeminiDocTests.Parallel_Calls_Are_All_Run_And_Replayed_Together;
begin
  WithGemini(InTurn(['{"candidates":[{"content":{"role":"model","parts":' + GEMINI_CALLS +
    '},"finishReason":"STOP"}]}', GEMINI_DONE]),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      RegisterPing(ALLM, ACalls);
      Assert.AreEqual('done', ALLM.ChatCompletion(LSettings, AMessages).Content);
      CheckGeminiReplay(AServer, ACalls);
    end);
end;

procedure TGeminiDocTests.Streamed_Parallel_Calls_Are_All_Run_And_Replayed_Together;
begin
  WithGemini(InTurn([
    Sse('x', '{"candidates":[{"content":{"role":"model","parts":' +
      '[{"functionCall":{"id":"g1","name":"ping","args":{"a":1}},"thoughtSignature":"sig=="}]}}]}') +
    Sse('x', '{"candidates":[{"content":{"role":"model","parts":' +
      '[{"functionCall":{"id":"g2","name":"ping","args":{}}}]},"finishReason":"STOP"}]}'),
    Sse('x', GEMINI_DONE)]),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      RegisterPing(ALLM, ACalls);
      Assert.AreEqual('done', ALLM.ChatCompletionStream(LSettings, AMessages, nil).Content);
      CheckGeminiReplay(AServer, ACalls);
    end);
end;

procedure TGeminiDocTests.System_Prompt_Is_A_System_Instruction;
begin
  WithGemini(InTurn([GEMINI_DONE]),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
    begin
      ALLM.ChatCompletion(LSettings, AMessages);
      Assert.AreEqual('{"parts":[{"text":"be brief"}]}', Part(AServer.Body(0), 'systemInstruction'));
      Assert.AreEqual('[{"role":"user","parts":[{"text":"go"}]}]', Part(AServer.Body(0), 'contents'));
    end);
end;

function GeminiImagePart(const AURL: string): string;
var
  LLLM: TOpenGemini;
  LMessages: TObjectList<TChatMessage>;
  LMessage: TChatVisionMessage;
  LSettings: TChatSettings;
  LBody: TJSONObject;
begin
  LBody := nil;
  LMessages := TObjectList<TChatMessage>.Create;
  LLLM := TOpenGemini.Create('dummy-key');
  try
    LMessage := TGemini.CreateChatVisionMessage;
    LMessages.Add(LMessage);
    LMessage.Role := 'user';
    LMessage.Content := 'what is it';
    LMessage.AddImageURL(AURL);
    LBody := LLLM.Body(LSettings, LMessages);
    Result := Part(LBody.ToJSON, 'contents[0].parts[1]').Replace('\/', '/');
  finally
    LBody.Free;
    LLLM.Free;
    LMessages.Free;
  end;
end;

procedure TGeminiDocTests.Image_File_Gets_Its_Mime_Type;
var
  LFile, LPart: string;
  LBytes: TBytes;
begin
  LFile := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.png');
  SetLength(LBytes, 200); // long enough for an encoder that wraps lines to wrap
  TFile.WriteAllBytes(LFile, LBytes);
  try
    LPart := GeminiImagePart(LFile);
    Assert.Contains(LPart, '"mimeType":"image/png"');
    Assert.DoesNotContain(LPart, '\n');
  finally
    TFile.Delete(LFile);
  end;
end;

procedure TGeminiDocTests.Image_Url_Is_Sent_As_File_Data;
begin
  Assert.AreEqual('{"fileData":{"mimeType":"image/png","fileUri":"https://example.com/a.png?w=9"}}',
    GeminiImagePart('https://example.com/a.png?w=9'));
end;

procedure TGeminiDocTests.Function_Limit_Is_An_Error;
const
  CALL = '{"candidates":[{"content":{"role":"model","parts":[{"functionCall":{"name":"ping","args":{}}}]},"finishReason":"STOP"}]}';

  procedure Check(AStream: Boolean; const AReplies: TArray<string>; AFails: Boolean);
  begin
    WithGemini(InTurn(AReplies),
      procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
      var
        LSettings: TChatSettings;
        LContent, LError: string;
      begin
        RegisterPing(ALLM, ACalls);
        ALLM.MaxToolCallDepth := 2;
        try
          if AStream then
            LContent := ALLM.ChatCompletionStream(LSettings, AMessages, nil).Content
          else
            LContent := ALLM.ChatCompletion(LSettings, AMessages).Content;
        except
          on E: ELLMFunctionError do
            LError := E.Message;
        end;
        if AFails then
          Assert.Contains(LError, 'MaxToolCallDepth (2)')
        else
          Assert.AreEqual('done', LContent, LError);
        Assert.AreEqual(3, AServer.CountOf('POST'));
      end);
  end;

begin
  // Without streaming it used to answer 'Exceeded function call limit.', and a round early
  Check(False, [CALL, CALL, GEMINI_DONE], False);
  Check(False, [CALL, CALL, CALL], True);
  Check(True, [Sse('x', CALL), Sse('x', CALL), Sse('x', GEMINI_DONE)], False);
  Check(True, [Sse('x', CALL), Sse('x', CALL), Sse('x', CALL)], True);
end;

procedure TGeminiDocTests.Failed_Function_Is_An_Error;
const
  CALL = '{"candidates":[{"content":{"role":"model","parts":[{"functionCall":{"name":"ping","args":{}}}]},"finishReason":"STOP"}]}';

  procedure Check(AStream: Boolean; const AReply: string);
  begin
    WithGemini(InTurn([AReply]),
      procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
      var
        LSettings: TChatSettings;
        LResult: string;
      begin
        ALLM.Functions.RegisterFunction('ping', 'x',
          TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
          function(const AArgs: TJSONObject): string
          begin
            raise EFileNotFoundException.Create('no such file');
          end);
        try
          if AStream then
            LResult := ALLM.ChatCompletionStream(LSettings, AMessages, nil).Content
          else
            LResult := ALLM.ChatCompletion(LSettings, AMessages).Content;
        except
          on E: EFileNotFoundException do
            LResult := 'raised ' + E.Message;
        end;
        Assert.AreEqual('raised no such file', LResult);
      end);
  end;

begin
  // Without streaming it used to be the answer: 'Error invoking function: ...'
  Check(False, CALL);
  Check(True, Sse('x', CALL));
end;

procedure TGeminiDocTests.Usage_And_Model_Are_Reported;
begin
  WithGemini(InTurn([GEMINI_DONE]),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
      LResponse: TChatResponse;
    begin
      LResponse := ALLM.ChatCompletion(LSettings, AMessages);
      Assert.AreEqual('gemini-x', LResponse.Model);
      Assert.AreEqual(3, Integer(LResponse.Prompt_Tokens));
      Assert.AreEqual(6, Integer(LResponse.Completion_Tokens), 'thinking is output');
      Assert.AreEqual(9, Integer(LResponse.Total_Tokens));
    end);
end;

procedure TGeminiDocTests.Blocked_Prompt_Is_Explained;
begin
  WithGemini(InTurn(['{"promptFeedback":{"blockReason":"SAFETY"}}',
    Sse('x', '{"promptFeedback":{"blockReason":"SAFETY"}}')]),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    var
      LSettings: TChatSettings;
      LResponse: TChatResponse;
    begin
      LResponse := ALLM.ChatCompletion(LSettings, AMessages);
      Assert.AreEqual('SAFETY', LResponse.Finish_Reason);
      Assert.Contains(LResponse.Content, 'blocked');
      LResponse := ALLM.ChatCompletionStream(LSettings, AMessages, nil);
      Assert.AreEqual('SAFETY', LResponse.Finish_Reason);
      Assert.Contains(LResponse.Content, 'blocked');
    end);
end;

procedure TGeminiDocTests.All_Pages_Of_Models_Are_Listed;
begin
  WithGemini(InTurn([
    '{"models":[{"name":"models/a","version":"1"}],"nextPageToken":"p2"}',
    '{"models":[{"name":"models/b","version":"1"}]}']),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    begin
      Assert.AreEqual(2, Integer(ALLM.ModelInfo.Count));
      Assert.Contains(AServer.Query(1), 'pageToken=p2');
    end);
end;

procedure TGeminiDocTests.Streaming_Http_Error_Carries_The_Api_Message;
begin
  WithGemini(NoSuchModel(),
    procedure(AServer: TLocalServer; ALLM: TOpenGemini; AMessages: TObjectList<TChatMessage>; ACalls: TStringList)
    begin
      CheckStreamError(
        procedure
        var
          LSettings: TChatSettings;
        begin
          ALLM.ChatCompletionStream(LSettings, AMessages, nil);
        end);
    end);
end;

{ TStrictSchemaDocTests }

procedure TStrictSchemaDocTests.Optional_Field_May_Be_Null;
const
  PROPS = 'response_format.json_schema.schema.properties.';
var
  LLLM: TOpenOpenAI;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LJSON: TJSONObject;
  LBody: string;
begin
  // Strict mode makes every field required, so an optional one has to allow
  // null; without that the model must invent a value.
  LMessages := NewMessages;
  LLLM := TOpenOpenAI.Create('dummy-key');
  try
    LSettings.ResponseSchema := TSample;
    LSettings.ResponseSchemaName := 'sample';
    LJSON := LLLM.Body(LSettings, LMessages);
    try
      LBody := LJSON.ToJSON;
    finally
      LJSON.Free;
    end;
    Assert.AreEqual('"integer"', Part(LBody, PROPS + 'Stars.type'));
    Assert.AreEqual('["string","null"]', Part(LBody, PROPS + 'Nickname.type'));
    Assert.AreEqual('{"anyOf":[{"type":"string","enum":["red","blue"]},{"type":"null"}]}', Part(LBody, PROPS + 'Colour'));
  finally
    LLLM.Free;
    LMessages.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TAnthropicDocTests);
  TDUnitX.RegisterTestFixture(TGeminiDocTests);
  TDUnitX.RegisterTestFixture(TStrictSchemaDocTests);

end.
