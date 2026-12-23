unit Test.ApiDocs.OpenAI;

// Checks requests and response handling against the published OpenAI and Azure
// OpenAI documentation, read on 2026-12-23. No network and no API key: the
// provider is played by TLocalServer.
//
//   Spec          https://github.com/openai/openai-openapi (openapi.yaml)
//   Deprecations  https://developers.openai.com/api/docs/deprecations
//   Tools         https://developers.openai.com/api/docs/guides/function-calling
//   Azure         https://learn.microsoft.com/azure/foundry/openai/reference

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TOpenAIChatDocTests = class
  public
    [Test] procedure Single_Choice_Is_Not_Requested_Explicitly;
    [Test] procedure Optional_Parameter_Is_Not_Sent_As_Strict;
    [Test] procedure Nested_Object_Is_Not_Sent_As_Strict;
    [Test] procedure Conforming_Schema_Is_Sent_As_Strict;
    [Test] procedure Refusal_Is_Returned_As_The_Answer;
    [Test] procedure Streaming_Http_Error_Carries_The_Api_Message;
  end;

  [TestFixture]
  TOpenAIResponsesDocTests = class
  public
    [Test] procedure Code_Interpreter_Has_A_Container;
    [Test] procedure Computer_Tool_Uses_The_Released_Form;
    [Test] procedure Stream_Has_No_Include_Usage_Option;
    [Test] procedure Saved_Prompt_Is_Refused_With_An_Explanation;
    [Test] procedure Empty_Model_Uses_The_Default;
    [Test] procedure Instructions_Are_Resent_After_A_Tool_Call;
    [Test] procedure Streamed_Instructions_Are_Resent_After_A_Tool_Call;
    [Test] procedure Multi_Byte_Character_Survives_A_Buffer_Edge;
    [Test] procedure Web_Search_Queries_Are_Read_From_The_Action;
    [Test] procedure Failed_Response_Raises_The_Api_Message;
    [Test] procedure Failed_Stream_Raises_The_Api_Message;
    [Test] procedure Refusal_Is_Returned_As_The_Answer;
    [Test] procedure File_Citation_Keeps_Its_File_Name;
    [Test] procedure Assistant_History_Is_Sent_As_A_String;
    [Test] procedure Listed_Models_Are_Not_Shut_Down;
  end;

  [TestFixture]
  TOpenAIMediaDocTests = class
  public
    [Test] procedure Image_Models_Are_Not_Shut_Down;
    [Test] procedure Speech_Request_Always_Names_A_Voice;
    [Test] procedure Transcription_Returns_The_Text;
    [Test] procedure Transcription_Error_Raises;
    [Test] procedure Transcription_Accepts_Flac_And_Ogg;
    [Test] procedure Default_Transcription_Model_Is_Current;
    [Test] procedure Azure_Embeddings_Send_The_Api_Key_Header;
    [Test] procedure Azure_Embeddings_Use_The_Chosen_Deployment;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.Generics.Collections,
  Test.LocalServer,
  Test.Offline,
  uLLM,
  uLLM.Functions,
  uLLM.OpenAI,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types,
  uImageGeneration,
  uImageGeneration.OpenAI,
  uEmbeddings,
  uEmbeddings.Microsoft.OpenAI,
  uTTS.OpenAI,
  uSTT.OpenAI.Whisper.Online,
  Intelligence.Providers,
  Intelligence.Providers.Builtin;

type
  TLocalOpenAI = class(TOpenAI)
  public
    URL: string;
    function BaseURL: string; override;
    function Body(const AConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
  end;

const
  MESSAGE_RESPONSE = '{"id":"r2","object":"response","status":"completed","model":"m","output":[' +
    '{"type":"message","role":"assistant","content":[{"type":"output_text","text":"done","annotations":[]}]}]}';
  TOOL_RESPONSE = '{"id":"r1","object":"response","status":"completed","model":"m","output":[' +
    '{"type":"function_call","call_id":"c1","name":"ping","arguments":"{}"}]}';
  FAILED_RESPONSE = '{"id":"r3","object":"response","status":"failed","model":"m","output":[],' +
    '"error":{"code":"server_error","message":"the model overheated"}}';

function TLocalOpenAI.BaseURL: string;
begin
  Result := URL;
end;

function TLocalOpenAI.Body(const AConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  Result := BuildRequestBodyJSON(AConfig, AMessages);
end;

function OneMessage(const AText: string; const ASystem: string = ''): TObjectList<TChatMessage>;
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
  LMessage.Content := AText;
  Result.Add(LMessage);
end;

procedure RegisterPing(AFunctions: TFunctionRegistry);
begin
  AFunctions.RegisterFunction('ping', 'Answers pong',
    TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
    function(const AArgs: TJSONObject): string
    begin
      Result := 'pong';
    end);
end;

function FindTool(ATools: TJSONArray; const AName: string): TJSONObject;
var
  LTool: TJSONValue;
begin
  for LTool in ATools do
  begin
    Result := LTool.GetValue<TJSONObject>('function');
    if Result.GetValue<string>('name') = AName then
      Exit;
  end;
  raise Exception.Create('No such tool: ' + AName);
end;

function StrictOf(const AName: string): Boolean;
var
  LRegistry: TFunctionRegistry;
  LHost: TRichRegistryHost;
  LTools: TJSONArray;
begin
  LTools := nil;
  LHost := TRichRegistryHost.Create;
  LRegistry := TFunctionRegistry.Create;
  try
    LRegistry.RegisterFunctions(LHost);
    LTools := LRegistry.GetAvailableFunctionsJSON(True);
    Result := FindTool(LTools, AName).GetValue<Boolean>('strict');
  finally
    LTools.Free;
    LRegistry.Free;
    LHost.Free;
  end;
end;

function ResponsesBody(AParams: TResponseCreateParams; AStream: Boolean = False): string;
var
  LBody: TJSONObject;
begin
  LBody := TOpenAIResponses.BuildCreateBody(AParams, AStream);
  try
    Result := LBody.ToJSON;
  finally
    LBody.Free;
  end;
end;

// Sends one chat to a Responses server that gives AReplies in turn.
function RunResponses(const AReplies: TArray<string>; AStream: Boolean;
  out ABodies: TArray<string>; const AModel: string = 'm'): TChatResponse;
var
  LServer: TLocalServer;
  LLLM: TOpenAIResponses;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LTurn, I: Integer;
begin
  LTurn := 0;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := AReplies[LTurn];
      Inc(LTurn);
    end);
  LLLM := TOpenAIResponses.Create('dummy-key');
  LMessages := OneMessage('go', 'answer in French');
  try
    LLLM.BaseURL := LServer.URL;
    RegisterPing(LLLM.Functions);
    LSettings.model := AModel;
    if AStream then
      Result := LLLM.ChatCompletionStream(LSettings, LMessages, nil)
    else
      Result := LLLM.ChatCompletion(LSettings, LMessages);
    SetLength(ABodies, LTurn);
    for I := 0 to LTurn - 1 do
      ABodies[I] := LServer.Body(I);
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

function Sse(const AEvent, AData: string): string;
begin
  Result := 'event: ' + AEvent + #10 + 'data: ' + AData + #10#10;
end;

function StreamedToolCall: string;
begin
  Result :=
    Sse('response.output_item.added', '{"item":{"type":"function_call","name":"ping","call_id":"c1"}}') +
    Sse('response.function_call_arguments.delta', '{"delta":"{}"}') +
    Sse('response.function_call_arguments.done', '{"arguments":"{}"}') +
    Sse('response.completed', '{"response":' + TOOL_RESPONSE + '}');
end;

function StreamedText(const AText: string): string;
begin
  Result :=
    Sse('response.output_text.delta', '{"delta":"' + AText + '"}') +
    Sse('response.completed', '{"response":' + MESSAGE_RESPONSE + '}');
end;

function MessageOf(const AProc: TProc): string;
begin
  Result := '';
  try
    AProc();
  except
    on E: Exception do
      Result := E.Message;
  end;
end;

{ TOpenAIChatDocTests }

procedure TOpenAIChatDocTests.Single_Choice_Is_Not_Requested_Explicitly;
var
  LLLM: TLocalOpenAI;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LBody: TJSONObject;
begin
  // "Newer models reject an explicit n, even n=1."
  LBody := nil;
  LLLM := TLocalOpenAI.Create('dummy-key');
  LMessages := OneMessage('hi');
  try
    LBody := LLLM.Body(LSettings, LMessages);
    Assert.IsNull(LBody.GetValue('n'));
    FreeAndNil(LBody);
    LSettings.n := 2;
    LBody := LLLM.Body(LSettings, LMessages);
    Assert.AreEqual(2, LBody.GetValue<Integer>('n'));
  finally
    LBody.Free;
    LMessages.Free;
    LLLM.Free;
  end;
end;

procedure TOpenAIChatDocTests.Optional_Parameter_Is_Not_Sent_As_Strict;
begin
  // Strict needs every property in "required"; otherwise the call is rejected.
  Assert.IsFalse(StrictOf('Greet'));
end;

procedure TOpenAIChatDocTests.Nested_Object_Is_Not_Sent_As_Strict;
begin
  // Strict needs additionalProperties:false on every object, nested ones too.
  Assert.IsFalse(StrictOf('FormatAddress'));
end;

procedure TOpenAIChatDocTests.Conforming_Schema_Is_Sent_As_Strict;
var
  LRegistry: TFunctionRegistry;
  LTools: TJSONArray;
begin
  LTools := nil;
  LRegistry := TFunctionRegistry.Create;
  try
    LRegistry.RegisterFunction('f', 'd', TJSONObject.ParseJSONValue(
      '{"type":"object","properties":{"a":{"type":"string"}},"required":["a"],"additionalProperties":false}')
      as TJSONObject,
      function(const AArgs: TJSONObject): string
      begin
        Result := '';
      end);
    LTools := LRegistry.GetAvailableFunctionsJSON(True);
    Assert.IsTrue(FindTool(LTools, 'f').GetValue<Boolean>('strict'));
  finally
    LTools.Free;
    LRegistry.Free;
  end;
end;

procedure TOpenAIChatDocTests.Refusal_Is_Returned_As_The_Answer;
var
  LServer: TLocalServer;
  LLLM: TLocalOpenAI;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ABody.Contains('"stream":true') then
        Result := 'event: x'#10'data: {"choices":[{"index":0,"delta":{"refusal":"I cannot help"},"finish_reason":"stop"}]}'#10#10
      else
        Result := '{"choices":[{"message":{"role":"assistant","content":null,"refusal":"I cannot help"},"finish_reason":"stop"}]}';
    end);
  LLLM := TLocalOpenAI.Create('dummy-key');
  LMessages := OneMessage('hi');
  try
    LLLM.URL := LServer.URL;
    Assert.AreEqual('I cannot help', LLLM.ChatCompletion(LSettings, LMessages).Content);
    Assert.AreEqual('I cannot help', LLLM.ChatCompletionStream(LSettings, LMessages, nil).Content);
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TOpenAIChatDocTests.Streaming_Http_Error_Carries_The_Api_Message;
var
  LServer: TLocalServer;
  LLLM: TLocalOpenAI;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LMessage: string;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 400;
      Result := '{'#10'  "error": {'#10'    "message": "model does not exist",'#10'    "type": "invalid_request_error"'#10'  }'#10'}';
    end);
  LLLM := TLocalOpenAI.Create('dummy-key');
  LMessages := OneMessage('hi');
  try
    LLLM.URL := LServer.URL;
    LMessage := MessageOf(
      procedure
      begin
        LLLM.ChatCompletionStream(LSettings, LMessages, nil);
      end);
    Assert.Contains(LMessage, 'model does not exist');
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

{ TOpenAIResponsesDocTests }

procedure TOpenAIResponsesDocTests.Code_Interpreter_Has_A_Container;
var
  LParams: TResponseCreateParams;
begin
  LParams := TResponseCreateParams.Create;
  try
    LParams.AddBuiltInTool(rtkCodeInterpreter);
    Assert.Contains(ResponsesBody(LParams), '"container":{"type":"auto"}');
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Computer_Tool_Uses_The_Released_Form;
var
  LParams: TResponseCreateParams;
begin
  // computer_use_preview was shut down on 2026-07-23; "computer" has no options
  LParams := TResponseCreateParams.Create;
  try
    LParams.AddBuiltInTool(rtkComputerUse);
    Assert.Contains(ResponsesBody(LParams), '"tools":[{"type":"computer"}]');
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Stream_Has_No_Include_Usage_Option;
var
  LParams: TResponseCreateParams;
begin
  // That option belongs to Chat Completions. Here usage always arrives in
  // response.completed.
  LParams := TResponseCreateParams.Create;
  try
    LParams.HasStreamIncludeUsage := True;
    LParams.StreamIncludeUsage := True;
    Assert.DoesNotContain(ResponsesBody(LParams, True), 'include_usage');
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Saved_Prompt_Is_Refused_With_An_Explanation;
var
  LParams: TResponseCreateParams;
begin
  // Saved prompts were shut down on 2026-11-30
  LParams := TResponseCreateParams.Create;
  try
    LParams.PromptID := 'pmpt_1';
    Assert.WillRaise(procedure begin ResponsesBody(LParams); end, EOpenAIResponsesError);
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Empty_Model_Uses_The_Default;
var
  LBodies: TArray<string>;
begin
  RunResponses([MESSAGE_RESPONSE], False, LBodies, '');
  Assert.Contains(LBodies[0], '"model":"' + DEFAULT_MODEL_OPENAI + '"');
end;

procedure TOpenAIResponsesDocTests.Instructions_Are_Resent_After_A_Tool_Call;
var
  LBodies: TArray<string>;
begin
  // Instructions are not carried over by previous_response_id
  Assert.AreEqual('done', RunResponses([TOOL_RESPONSE, MESSAGE_RESPONSE], False, LBodies).Content);
  Assert.Contains(LBodies[1], '"previous_response_id":"r1"');
  Assert.Contains(LBodies[1], '"instructions":"answer in French"');
end;

procedure TOpenAIResponsesDocTests.Streamed_Instructions_Are_Resent_After_A_Tool_Call;
var
  LBodies: TArray<string>;
begin
  Assert.AreEqual('fini', RunResponses([StreamedToolCall, StreamedText('fini')], True, LBodies).Content);
  Assert.Contains(LBodies[1], '"instructions":"answer in French"');
end;

procedure TOpenAIResponsesDocTests.Multi_Byte_Character_Survives_A_Buffer_Edge;
const
  LEAD = 'event: response.output_text.delta'#10'data: {"delta":"';
var
  LBodies: TArray<string>;
  LText: string;
begin
  // Puts the two bytes of the accented letter either side of byte 4096
  LText := StringOfChar('a', 4095 - Length(LEAD)) + #$00E9 + 'z';
  Assert.AreEqual(LText, RunResponses([StreamedText(LText)], True, LBodies).Content);
end;

procedure TOpenAIResponsesDocTests.Web_Search_Queries_Are_Read_From_The_Action;
var
  LItem: TResponseOutputItem;
  LJSON: TJSONObject;
begin
  // action.query is deprecated in favour of action.queries
  LItem := nil;
  LJSON := TJSONObject.ParseJSONValue('{"type":"web_search_call","id":"w","status":"completed",' +
    '"action":{"type":"search","query":"one","queries":["one","two"]}}') as TJSONObject;
  try
    LItem := TResponseOutputItem.FromJSON(LJSON);
    Assert.AreEqual('one,two', LItem.WebSearchQueries.CommaText);
  finally
    LItem.Free;
    LJSON.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Failed_Response_Raises_The_Api_Message;
var
  LMessage: string;
begin
  LMessage := MessageOf(
    procedure
    var
      LBodies: TArray<string>;
    begin
      RunResponses([FAILED_RESPONSE], False, LBodies);
    end);
  Assert.Contains(LMessage, 'the model overheated');
end;

procedure TOpenAIResponsesDocTests.Failed_Stream_Raises_The_Api_Message;
var
  LMessage: string;
begin
  LMessage := MessageOf(
    procedure
    var
      LBodies: TArray<string>;
    begin
      RunResponses([Sse('response.failed', '{"response":' + FAILED_RESPONSE + '}')], True, LBodies);
    end);
  Assert.Contains(LMessage, 'the model overheated');
end;

procedure TOpenAIResponsesDocTests.Refusal_Is_Returned_As_The_Answer;
var
  LBodies: TArray<string>;
begin
  Assert.AreEqual('I cannot help', RunResponses(['{"id":"r","status":"completed","model":"m","output":[' +
    '{"type":"message","role":"assistant","content":[{"type":"refusal","refusal":"I cannot help"}]}]}'],
    False, LBodies).Content);
  Assert.AreEqual('I cannot help', RunResponses([
    Sse('response.refusal.delta', '{"delta":"I cannot help"}') +
    Sse('response.completed', '{"response":' + MESSAGE_RESPONSE + '}')], True, LBodies).Content);
end;

procedure TOpenAIResponsesDocTests.File_Citation_Keeps_Its_File_Name;
var
  LAnnotation: TResponseAnnotation;
  LJSON: TJSONObject;
begin
  LAnnotation := nil;
  LJSON := TJSONObject.ParseJSONValue(
    '{"type":"file_citation","file_id":"f","index":7,"filename":"a.pdf"}') as TJSONObject;
  try
    LAnnotation := TResponseAnnotation.FromJSON(LJSON);
    Assert.AreEqual('a.pdf', LAnnotation.FileName);
    Assert.AreEqual(7, LAnnotation.Index);
  finally
    LAnnotation.Free;
    LJSON.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Assistant_History_Is_Sent_As_A_String;
var
  LParams: TResponseCreateParams;
begin
  // The simple message form takes a string or input_* parts, not output_text
  LParams := TResponseCreateParams.Create;
  try
    LParams.AddInputMessage('assistant', 'earlier answer');
    Assert.Contains(ResponsesBody(LParams), '{"role":"assistant","content":"earlier answer"}');
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesDocTests.Listed_Models_Are_Not_Shut_Down;
const
  // Shut down, or due to be by 2027-01-14
  GONE = ',o3,o4-mini,gpt-5,gpt-4o,gpt-4o-mini,gpt-4.1,gpt-4.1-mini,';
var
  LLLM: TOpenAIResponses;
  LModel: uLLM.TBaseModelInfo;
begin
  LLLM := TOpenAIResponses.Create('dummy-key');
  try
    Assert.IsTrue(LLLM.ModelInfo.Count > 0);
    for LModel in LLLM.ModelInfo do
      Assert.IsFalse(GONE.Contains(',' + LModel.modelName + ','), LModel.modelName);
  finally
    LLLM.Free;
  end;
end;

{ TOpenAIMediaDocTests }

procedure TOpenAIMediaDocTests.Image_Models_Are_Not_Shut_Down;
const
  GONE = ',gpt-image-1,gpt-image-1-mini,gpt-image-1.5,dall-e-2,dall-e-3,';
var
  LGen: TImageGenerationOpenAI;
  LModel: TImageModelInfo;
  LInfo: TIntelligenceProviderInfo;
begin
  LGen := TImageGenerationOpenAI.Create('dummy-key');
  try
    for LModel in LGen.ModelInfo do
      Assert.IsFalse(GONE.Contains(',' + LModel.modelName + ','), LModel.modelName);
    Assert.IsTrue(TIntelligenceProviders.TryGetProvider('OpenAI', LInfo));
    Assert.IsNotNull(LGen.FindModel(LInfo.DefaultImageModel),
      'the default must be a listed model: ' + LInfo.DefaultImageModel);
  finally
    LGen.Free;
  end;
end;

procedure TOpenAIMediaDocTests.Speech_Request_Always_Names_A_Voice;
var
  LServer: TLocalServer;
  LTTS: TOpenAITextToSpeech;
begin
  // model, input and voice are all required
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := 'mp3';
    end);
  LTTS := TOpenAITextToSpeech.Create('dummy-key');
  try
    LTTS.BaseURL := LServer.URL;
    LTTS.TextToSpeech('hello').Free;
    Assert.AreEqual('POST /v1/audio/speech', LServer.Request(0));
    Assert.Contains(LServer.Body(0), '"voice":"nova"');
  finally
    LTTS.Free;
    LServer.Free;
  end;
end;

function Transcribe(AStatusCode: Integer; const AReply: string): string;
var
  LServer: TLocalServer;
  LSTT: TOpenAiWhisperOnline;
  LFile: string;
begin
  LFile := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.wav');
  TFile.WriteAllText(LFile, 'RIFF');
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := AStatusCode;
      Result := AReply;
    end);
  LSTT := TOpenAiWhisperOnline.Create('dummy-key', '', '');
  try
    LSTT.BaseURL := LServer.URL;
    Result := LSTT.TranscribeAudio(LFile, 'gpt-transcribe');
  finally
    LSTT.Free;
    LServer.Free;
    TFile.Delete(LFile);
  end;
end;

procedure TOpenAIMediaDocTests.Transcription_Returns_The_Text;
begin
  Assert.AreEqual('hello world', Transcribe(200, '{"text":"hello world","usage":{"type":"tokens"}}'));
end;

procedure TOpenAIMediaDocTests.Transcription_Error_Raises;
var
  LMessage: string;
begin
  LMessage := MessageOf(
    procedure
    begin
      Transcribe(401, '{"error":{"message":"bad key"}}');
    end);
  Assert.Contains(LMessage, 'bad key');
end;

procedure TOpenAIMediaDocTests.Transcription_Accepts_Flac_And_Ogg;
var
  LSTT: TOpenAiWhisperOnline;
begin
  LSTT := TOpenAiWhisperOnline.Create('dummy-key', '', '');
  try
    Assert.IsTrue(LSTT.IsFileSupported('a.flac'));
    Assert.IsTrue(LSTT.IsFileSupported('a.ogg'));
  finally
    LSTT.Free;
  end;
end;

procedure TOpenAIMediaDocTests.Default_Transcription_Model_Is_Current;
var
  LInfo: TIntelligenceProviderInfo;
begin
  // whisper-1 shuts down on 2027-02-26
  Assert.IsTrue(TIntelligenceProviders.TryGetProvider('OpenAI', LInfo));
  Assert.AreEqual('gpt-transcribe', LInfo.DefaultTranscribeModel);
end;

procedure CheckAzureEmbeddings(const AModel: string; const ACheck: TProc<TLocalServer>);
var
  LServer: TLocalServer;
  LService: TEmbeddingMicrosoftOpenAI;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := '{"data":[{"embedding":[0.5,0.25]}]}';
    end);
  LService := TEmbeddingMicrosoftOpenAI.Create('azure-key', LServer.URL);
  try
    LService.Model := AModel;
    Assert.AreEqual(1, Integer(Length(LService.Embeddings(['a']))));
    ACheck(LServer);
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TOpenAIMediaDocTests.Azure_Embeddings_Send_The_Api_Key_Header;
begin
  // Authorization: Bearer is for Entra tokens; a key goes in api-key
  CheckAzureEmbeddings('',
    procedure(AServer: TLocalServer)
    begin
      Assert.AreEqual('azure-key', AServer.Header(0, 'api-key'));
      Assert.AreEqual('', AServer.Header(0, 'Authorization'));
      Assert.AreEqual('api-version=2024-10-21', AServer.Query(0));
    end);
end;

procedure TOpenAIMediaDocTests.Azure_Embeddings_Use_The_Chosen_Deployment;
begin
  CheckAzureEmbeddings('my-embeddings',
    procedure(AServer: TLocalServer)
    begin
      Assert.AreEqual('POST /openai/deployments/my-embeddings/embeddings', AServer.Request(0));
    end);
end;

initialization
  TDUnitX.RegisterTestFixture(TOpenAIChatDocTests);
  TDUnitX.RegisterTestFixture(TOpenAIResponsesDocTests);
  TDUnitX.RegisterTestFixture(TOpenAIMediaDocTests);

end.
