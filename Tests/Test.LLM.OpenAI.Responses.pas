unit Test.LLM.OpenAI.Responses;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types,
  uLLM.OpenAI.Responses.Streaming,
  ApiKeyStore,
  TestBase.LLM;

type
  [TestFixture]
  TOpenAIResponsesLLMTests = class(TBaseLLMTests)
  protected
    function CreateLLM: TBaseLLM; override;
    function DefaultModel: string; override;
    function DefaultVisionModel: string; override;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;

    // Responses-API-specific tests (no inheritance)
    [Test] procedure BuildCreateBody_MinimalShape;
    [Test] procedure BuildCreateBody_FullParams;
    [Test] procedure BuildCreateBody_StreamFlag;
    [Test] procedure ParseResponseObject_FromJSON;
    [Test] procedure ParseAnnotations_URLCitation;
    [Test] procedure ParseWebSearchCallItem;
    [Test] procedure InputItem_FunctionCallOutput_Shape;
    [Test] procedure CreateResponse_Live;
    [Test] procedure Streaming_Live;
    [Test] procedure RunWithTools_Live;
  end;

implementation

{ TOpenAIResponsesLLMTests }

function TOpenAIResponsesLLMTests.DefaultModel: string;
begin
  Result := 'gpt-4o-mini';
end;

function TOpenAIResponsesLLMTests.DefaultVisionModel: string;
begin
  Result := 'gpt-4o-mini';
end;

procedure TOpenAIResponsesLLMTests.Setup;
begin
  FKeys := TApiKeyStore.GetInstance;
end;

procedure TOpenAIResponsesLLMTests.TearDown;
begin
end;

function TOpenAIResponsesLLMTests.CreateLLM: TBaseLLM;
begin
  Result := TOpenAIResponses.Create(RequireApiKey('chatgpt_apikey'));
end;

// ---------- serialization tests (no network) ----------

procedure TOpenAIResponsesLLMTests.BuildCreateBody_MinimalShape;
var
  LParams: TResponseCreateParams;
  LBody: TJSONObject;
  LVal: TJSONValue;
begin
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := 'gpt-4o-mini';
    LParams.InputText := 'hello';

    LBody := TOpenAIResponses.BuildCreateBody(LParams, False);
    try
      Assert.AreEqual('gpt-4o-mini', LBody.GetValue('model').Value);
      LVal := LBody.GetValue('input');
      Assert.IsNotNull(LVal);
      Assert.AreEqual('hello', LVal.Value);
      Assert.IsNull(LBody.GetValue('stream'), 'stream should be absent when AStream=False');
      Assert.IsNull(LBody.GetValue('temperature'), 'temperature should be absent when unset');
    finally
      LBody.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.BuildCreateBody_FullParams;
var
  LParams: TResponseCreateParams;
  LBody: TJSONObject;
  LInputArr: TJSONArray;
  LFirst: TJSONObject;
  LContentArr: TJSONArray;
  LPart: TJSONObject;
  LTools: TJSONArray;
  LTool: TJSONObject;
begin
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := 'gpt-4o';
    LParams.Instructions := 'be brief';
    LParams.AddInputMessage('user', 'hi there');
    LParams.Temperature := 0.2;
    LParams.HasTemperature := True;
    LParams.MaxOutputTokens := 256;
    LParams.Truncation := 'auto';
    LParams.Include.Add('reasoning.encrypted_content');
    LParams.PromptCacheKey := 'session-42';
    LParams.AddBuiltInTool(rtkWebSearch);
    LParams.Tools[0].WebSearchContextSize := 'low';
    LParams.Tools[0].WebUserCountry := 'AU';

    LBody := TOpenAIResponses.BuildCreateBody(LParams, False);
    try
      Assert.AreEqual('gpt-4o', LBody.GetValue('model').Value);
      Assert.AreEqual('be brief', LBody.GetValue('instructions').Value);
      Assert.AreEqual('auto', LBody.GetValue('truncation').Value);
      Assert.AreEqual('session-42', LBody.GetValue('prompt_cache_key').Value);
      Assert.AreEqual<Integer>(256, StrToInt(LBody.GetValue('max_output_tokens').Value));

      // input[0].role = "user" and content[0].type = "input_text"
      LInputArr := LBody.GetValue('input') as TJSONArray;
      Assert.IsNotNull(LInputArr);
      Assert.AreEqual<Integer>(1, LInputArr.Count);
      LFirst := LInputArr.Items[0] as TJSONObject;
      Assert.AreEqual('user', LFirst.GetValue('role').Value);
      LContentArr := LFirst.GetValue('content') as TJSONArray;
      Assert.AreEqual<Integer>(1, LContentArr.Count);
      LPart := LContentArr.Items[0] as TJSONObject;
      Assert.AreEqual('input_text', LPart.GetValue('type').Value);
      Assert.AreEqual('hi there', LPart.GetValue('text').Value);

      // include[] survives
      Assert.IsNotNull(LBody.GetValue<TJSONArray>('include'));

      // tools[0] = web_search with nested user_location + search_context_size
      LTools := LBody.GetValue('tools') as TJSONArray;
      Assert.AreEqual<Integer>(1, LTools.Count);
      LTool := LTools.Items[0] as TJSONObject;
      Assert.AreEqual('web_search', LTool.GetValue('type').Value);
      Assert.AreEqual('low', LTool.GetValue('search_context_size').Value);
      Assert.AreEqual('AU',
        (LTool.GetValue('user_location') as TJSONObject).GetValue('country').Value);
    finally
      LBody.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.BuildCreateBody_StreamFlag;
var
  LParams: TResponseCreateParams;
  LBody: TJSONObject;
  LOpts: TJSONObject;
begin
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := 'gpt-4o-mini';
    LParams.InputText := 'hi';
    LParams.HasStreamIncludeUsage := True;
    LParams.StreamIncludeUsage := True;

    LBody := TOpenAIResponses.BuildCreateBody(LParams, True);
    try
      Assert.AreEqual('true', LBody.GetValue('stream').Value);
      LOpts := LBody.GetValue('stream_options') as TJSONObject;
      Assert.IsNotNull(LOpts);
      Assert.AreEqual('true', LOpts.GetValue('include_usage').Value);
    finally
      LBody.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.ParseResponseObject_FromJSON;
const
  SAMPLE =
    '{"id":"resp_abc","object":"response","created_at":1700000000,' +
    '"status":"completed","model":"gpt-4o-mini","previous_response_id":null,' +
    '"error":null,"incomplete_details":null,' +
    '"usage":{"input_tokens":11,"output_tokens":22,"total_tokens":33,' +
      '"output_tokens_details":{"reasoning_tokens":5}},' +
    '"output":[{"type":"message","id":"msg_1","status":"completed",' +
      '"role":"assistant","content":[{"type":"output_text","text":"hi",' +
        '"annotations":[]}]}]}';
var
  LJSON: TJSONObject;
  LResp: TResponseObject;
begin
  LJSON := TJSONObject.ParseJSONValue(SAMPLE) as TJSONObject;
  Assert.IsNotNull(LJSON);
  try
    LResp := TResponseObject.FromJSON(LJSON);
    try
      Assert.AreEqual('resp_abc', LResp.ID);
      Assert.AreEqual('completed', LResp.Status);
      Assert.AreEqual('gpt-4o-mini', LResp.Model);
      Assert.AreEqual('', LResp.PreviousResponseID, 'null should parse as empty');
      Assert.AreEqual<Cardinal>(11, LResp.Usage.InputTokens);
      Assert.AreEqual<Cardinal>(22, LResp.Usage.OutputTokens);
      Assert.AreEqual<Cardinal>(33, LResp.Usage.TotalTokens);
      Assert.AreEqual<Cardinal>(5, LResp.Usage.ReasoningTokens);
      Assert.AreEqual<Integer>(1, LResp.Output.Count);
      Assert.AreEqual('message', LResp.Output[0].ItemType);
      Assert.AreEqual('hi', LResp.OutputText);
    finally
      LResp.Free;
    end;
  finally
    LJSON.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.ParseAnnotations_URLCitation;
const
  SAMPLE =
    '{"type":"output_text","text":"Apple ships new phone.","annotations":[' +
      '{"type":"url_citation","url":"https://example.com/news",' +
        '"title":"Breaking","start_index":0,"end_index":24}]}';
var
  LJSON: TJSONObject;
  LPart: TResponseContentPart;
begin
  LJSON := TJSONObject.ParseJSONValue(SAMPLE) as TJSONObject;
  Assert.IsNotNull(LJSON);
  try
    LPart := TResponseContentPart.FromJSON(LJSON);
    try
      Assert.AreEqual<Integer>(1, LPart.Annotations.Count);
      Assert.IsTrue(LPart.Annotations[0].Kind = rakURLCitation);
      Assert.AreEqual('https://example.com/news', LPart.Annotations[0].URL);
      Assert.AreEqual('Breaking', LPart.Annotations[0].Title);
      Assert.AreEqual<Integer>(24, LPart.Annotations[0].EndIndex);
    finally
      LPart.Free;
    end;
  finally
    LJSON.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.ParseWebSearchCallItem;
const
  SAMPLE =
    '{"type":"web_search_call","id":"ws_1","status":"completed",' +
    '"action":{"type":"search","query":"delphi responses api"}}';
var
  LJSON: TJSONObject;
  LItem: TResponseOutputItem;
begin
  LJSON := TJSONObject.ParseJSONValue(SAMPLE) as TJSONObject;
  Assert.IsNotNull(LJSON);
  try
    LItem := TResponseOutputItem.FromJSON(LJSON);
    try
      Assert.AreEqual('web_search_call', LItem.ItemType);
      Assert.AreEqual<Integer>(1, LItem.WebSearchQueries.Count);
      Assert.AreEqual('delphi responses api', LItem.WebSearchQueries[0]);
    finally
      LItem.Free;
    end;
  finally
    LJSON.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.InputItem_FunctionCallOutput_Shape;
var
  LItem: TResponseInputItem;
  LJSON: TJSONObject;
begin
  LItem := TResponseInputItem.Create;
  try
    LItem.ItemType := 'function_call_output';
    LItem.CallID := 'call_xyz';
    LItem.Output := '{"result":42}';
    LJSON := LItem.AsJSON;
    try
      Assert.AreEqual('function_call_output', LJSON.GetValue('type').Value);
      Assert.AreEqual('call_xyz', LJSON.GetValue('call_id').Value);
      Assert.AreEqual('{"result":42}', LJSON.GetValue('output').Value);
      Assert.IsNull(LJSON.GetValue('role'),
        'function_call_output must not carry a role');
    finally
      LJSON.Free;
    end;
  finally
    LItem.Free;
  end;
end;

// ---------- live tests (require OpenAI key) ----------

procedure TOpenAIResponsesLLMTests.CreateResponse_Live;
var
  LSvc: TOpenAIResponses;
  LParams: TResponseCreateParams;
  LResp: TResponseObject;
begin
  RequireLiveTests;
  LSvc := TOpenAIResponses.Create(RequireApiKey('chatgpt_apikey'));
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := DefaultModel;
    LParams.InputText := 'Reply with the word OK and nothing else.';
    LResp := LSvc.CreateResponse(LParams);
    try
      Assert.AreEqual('completed', LResp.Status);
      Assert.IsNotEmpty(LResp.OutputText);
      Assert.IsTrue(LResp.Usage.TotalTokens > 0);

      // round-trip retrieve then delete
      var LRetrieved := LSvc.RetrieveResponse(LResp.ID);
      try
        Assert.AreEqual('completed', LRetrieved.Status);
      finally
        LRetrieved.Free;
      end;
      LSvc.DeleteResponse(LResp.ID);
    finally
      LResp.Free;
    end;
  finally
    LParams.Free;
    LSvc.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.Streaming_Live;
var
  LStream: TOpenAIResponsesStream;
  LParams: TResponseCreateParams;
  LDeltaCount: Integer;
  LCompleted: Boolean;
  LAccum: string;
begin
  RequireLiveTests;
  LDeltaCount := 0;
  LCompleted := False;
  LAccum := '';

  LStream := TOpenAIResponsesStream.Create(RequireApiKey('chatgpt_apikey'));
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := DefaultModel;
    LParams.InputText := 'Say the word streaming exactly once.';
    LStream.OnEvent :=
      procedure(const E: TResponseStreamEvent)
      begin
        case E.Kind of
          rseOutputTextDelta:
            begin
              Inc(LDeltaCount);
              LAccum := LAccum + E.Delta;
            end;
          rseCompleted:
            LCompleted := True;
        end;
      end;
    LStream.Run(LParams);

    Assert.IsTrue(LCompleted, 'response.completed event never fired');
    Assert.IsTrue(LDeltaCount > 0, 'no delta events received');
    Assert.IsNotEmpty(LAccum);
  finally
    LParams.Free;
    LStream.Free;
  end;
end;

procedure TOpenAIResponsesLLMTests.RunWithTools_Live;
var
  LSvc: TOpenAIResponses;
  LParams: TResponseCreateParams;
  LResp: TResponseObject;
begin
  RequireLiveTests;
  LSvc := TOpenAIResponses.Create(RequireApiKey('chatgpt_apikey'));
  LParams := TResponseCreateParams.Create;
  try
    LSvc.Functions.RegisterFunction(@TBaseLLMTests.GetWeather, Self);
    LParams.Model := DefaultModel;
    LParams.Instructions := 'Use the tools when relevant.';
    LParams.InputText := 'What is the weather in Melbourne, Victoria right now?';
    LResp := LSvc.RunWithTools(LParams);
    try
      Assert.AreEqual('completed', LResp.Status);
      Assert.IsNotEmpty(LResp.OutputText);
      // The stub GetWeather returns "28 degrees" — ensure the model used it.
      Assert.IsTrue(LResp.OutputText.Contains('28'),
        'Expected the model to relay the 28-degree value from GetWeather. Got: ' + LResp.OutputText);
    finally
      LResp.Free;
    end;
  finally
    LParams.Free;
    LSvc.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TOpenAIResponsesLLMTests);

end.
