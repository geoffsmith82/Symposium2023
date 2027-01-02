unit Test.TokenUsage;

// Tokens are counted the same way for every provider, over all the requests a
// reply takes, and priced. The field names and what they include are from the
// providers' documentation, read on 2026-12-28. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  DUnitX.TestFramework,
  uLLM,
  Test.LocalServer,
  Intelligence.Connection,
  Intelligence.Chat;

type
  [TestFixture]
  TTokenUsageTests = class
  private
    FServer: TLocalServer;
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    FFailAt: Integer;  // the request that gets an error, from 1
    FUsage: string;    // for chat completions
    FModel: string;    // in the answers
    FErrors: Integer;
    function Reply(const ARequest, ABody: string; var AStatus: Integer): string;
    procedure ResolveKey(Sender: TObject; const AKeyName: string; var AApiKey: string);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure Use(const AProvider: string);
    procedure AddPing;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Chat_Completions_Fields;
    [Test] procedure Reasoning_Outside_The_Output_Is_Added;
    [Test] procedure Every_Provider_Adds_Up_All_Rounds;
    [Test] procedure Total_Runs_Until_Reset;
    [Test] procedure A_Failed_Reply_Still_Counts;
    [Test] procedure Cost_Uses_Each_Price;
    [Test] procedure Prices_Are_Read;
    [Test] procedure Price_Follows_The_Model;
    [Test] procedure Component_Estimates_The_Cost;
    [Test] procedure Reported_Cost_Comes_First;
    [Test] procedure Unknown_Cost_Is_Not_Zero;
    [Test] procedure Prices_Survive_A_Form_File;
  end;

implementation

uses
  System.JSON,
  uLLM.Anthropic,
  uLLM.Bedrock,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses,
  Intelligence.Types;

const
  // 100 in, of which 40 cached and 10 written; 30 out, of which 20 reasoning
  CHAT_USAGE = '{"prompt_tokens":100,"completion_tokens":30,"total_tokens":130,' +
    '"prompt_tokens_details":{"cached_tokens":40,"cache_write_tokens":10},' +
    '"completion_tokens_details":{"reasoning_tokens":20}}';
  RESPONSE_USAGE = '{"input_tokens":100,"output_tokens":30,"total_tokens":130,' +
    '"input_tokens_details":{"cached_tokens":40,"cache_write_tokens":10},' +
    '"output_tokens_details":{"reasoning_tokens":20}}';
  // Leaves the cached and written tokens out of the input
  CLAUDE_USAGE = '{"input_tokens":50,"cache_read_input_tokens":40,"cache_creation_input_tokens":10,' +
    '"output_tokens":30,"output_tokens_details":{"thinking_tokens":20}}';
  // The same, and does not count the reasoning
  BEDROCK_USAGE = '{"inputTokens":50,"cacheReadInputTokens":40,"cacheWriteInputTokens":10,"outputTokens":30,"totalTokens":130}';
  // Leaves the reasoning out of the output. Has no count for cache writes.
  GEMINI_USAGE = '{"promptTokenCount":90,"toolUsePromptTokenCount":10,"cachedContentTokenCount":40,' +
    '"candidatesTokenCount":10,"thoughtsTokenCount":20,"totalTokenCount":130}';

function Sse(const AData: string; const AEvent: string = ''): string;
begin
  Result := 'data: ' + AData + #10#10;
  if AEvent <> '' then
    Result := 'event: ' + AEvent + #10 + Result;
end;

// Asks for the function when there is one and it has not run yet
function TTokenUsageTests.Reply(const ARequest, ABody: string; var AStatus: Integer): string;
var
  LCall, LStream: Boolean;
  LMessage: string;
begin
  if (FFailAt > 0) and (FServer.CountOf('POST') = FFailAt) then
  begin
    AStatus := 400;
    Exit('{"error":{"message":"no"}}');
  end;
  LCall := ABody.Contains('ping') and not ABody.Contains('pong');
  LStream := ABody.Contains('"stream":true') or ARequest.Contains('streamGenerate');

  if ARequest.Contains('/v1/messages') then
  begin
    if LCall then
      LMessage := '{"type":"tool_use","id":"c1","name":"ping","input":{}}'
    else
      LMessage := '{"type":"text","text":"' + BoolToStr(LStream, True).Replace('True', '').Replace('False', 'hi') + '"}';
    if LStream then
      Exit(Sse('{"message":{"id":"a","model":"' + FModel + '","usage":{"input_tokens":50,' +
          '"cache_read_input_tokens":40,"cache_creation_input_tokens":10,"output_tokens":1}}}', 'message_start') +
        Sse('{"index":0,"content_block":' + LMessage + '}', 'content_block_start') +
        Sse('{"index":0,"delta":{"type":"text_delta","text":"' + BoolToStr(LCall, True).Replace('True', '').Replace('False', 'hi') +
          '"}}', 'content_block_delta') +
        Sse('{"delta":{"stop_reason":"' + BoolToStr(LCall, True).Replace('True', 'tool_use').Replace('False', 'end_turn') +
          '"},"usage":{"output_tokens":30,"output_tokens_details":{"thinking_tokens":20}}}', 'message_delta'));
    Result := '{"id":"a","model":"' + FModel + '","content":[' + LMessage + '],"usage":' + CLAUDE_USAGE;
    if LCall then
      Exit(Result + ',"stop_reason":"tool_use"}');
    Exit(Result + ',"stop_reason":"end_turn"}');
  end;

  if ARequest.Contains('/converse') then
  begin
    LMessage := '{"text":"hi"}';
    if LCall then
      LMessage := '{"toolUse":{"toolUseId":"c1","name":"ping","input":{}}}';
    Result := BoolToStr(LCall, True).Replace('True', 'tool_use').Replace('False', 'end_turn');
    if not ARequest.Contains('-stream') then
      Exit('{"output":{"message":{"role":"assistant","content":[' + LMessage + ']}},"stopReason":"' + Result + '","usage":' +
        BEDROCK_USAGE + '}');
    if LCall then
      LMessage := 'contentBlockStart {"contentBlockIndex":0,"start":' + LMessage + '}'
    else
      LMessage := 'contentBlockDelta {"contentBlockIndex":0,"delta":' + LMessage + '}';
    Exit(AwsStream([LMessage, 'messageStop {"stopReason":"' + Result + '"}', 'metadata {"usage":' + BEDROCK_USAGE + '}']));
  end;

  if ARequest.Contains('enerateContent') then
  begin
    if LCall then
      LMessage := '{"functionCall":{"name":"ping","args":{}}}'
    else
      LMessage := '{"text":"hi"}';
    Result := '{"candidates":[{"content":{"role":"model","parts":[' + LMessage +
      ']},"finishReason":"STOP"}],"modelVersion":"' + FModel + '","usageMetadata":' + GEMINI_USAGE + '}';
    if LStream then // each event has the count so far
      Result := Sse('{"candidates":[],"usageMetadata":{"promptTokenCount":90,"totalTokenCount":90}}') + Sse(Result);
    Exit;
  end;

  if ARequest.Contains('/responses') then
  begin
    if LCall then
      LMessage := '{"type":"function_call","id":"f","call_id":"c1","name":"ping","arguments":"{}","status":"completed"}'
    else
      LMessage := '{"type":"message","id":"i","role":"assistant","status":"completed",' +
        '"content":[{"type":"output_text","text":"hi","annotations":[]}]}';
    Result := '{"id":"r","object":"response","status":"completed","model":"' + FModel + '","output":[' + LMessage +
      '],"usage":' + RESPONSE_USAGE + '}';
    if LStream and not LCall then
      Exit(Sse('{"delta":"hi"}', 'response.output_text.delta') +
        Sse('{"response":' + Result + '}', 'response.completed'));
    if LStream then
      Result := Sse('{"item":' + LMessage + '}', 'response.output_item.done') +
        Sse('{"response":' + Result + '}', 'response.completed');
    Exit;
  end;

  LMessage := '"content":"hi"},"finish_reason":"stop"';
  if LCall then
    LMessage := '"content":null,"tool_calls":[{"index":0,"id":"c1","type":"function",' +
      '"function":{"name":"ping","arguments":"{}"}}]},"finish_reason":"tool_calls"';
  if LStream then // the counts come by themselves, after the answer
    Exit(Sse('{"id":"a","model":"' + FModel + '","usage":null,"choices":[{"index":0,"delta":{' + LMessage + '}]}') +
      Sse('{"id":"a","model":"' + FModel + '","choices":[],"usage":' + FUsage + '}') + Sse('[DONE]'));
  Result := '{"id":"a","model":"' + FModel + '","choices":[{"index":0,"message":{"role":"assistant",' +
    LMessage + '}],"usage":' + FUsage + '}';
end;

{ TTokenUsageTests }

procedure TTokenUsageTests.Setup;
begin
  FFailAt := 0;
  FErrors := 0;
  FUsage := CHAT_USAGE;
  FModel := 'm';
  FServer := TLocalServer.Create(Reply);
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.OnResolveApiKey := ResolveKey;
  FChat := TIntelligenceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.Model := 'm';
  FChat.OnError := NoteError;
  Use('Ollama');
end;

procedure TTokenUsageTests.TearDown;
begin
  FreeAndNil(FChat);
  FreeAndNil(FConnection);
  FreeAndNil(FServer);
end;

procedure TTokenUsageTests.ResolveKey(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := 'k';
end;

procedure TTokenUsageTests.NoteError(Sender: TObject; AException: Exception);
begin
  Inc(FErrors);
end;

procedure TTokenUsageTests.Use(const AProvider: string);
begin
  FConnection.Close;
  FConnection.Provider := AProvider;
  if AProvider = 'Ollama' then
    FConnection.Params.Values['Endpoint'] := FServer.URL;
  if AProvider = 'Bedrock' then
    FConnection.Params.Values['Region'] := 'us-east-1'; // not from the real key store
  FConnection.Open;
  if FConnection.LLM is TAnthropic then
    TAnthropic(FConnection.LLM).BaseURL := FServer.URL
  else if FConnection.LLM is TGemini then
    TGemini(FConnection.LLM).BaseURL := FServer.URL
  else if FConnection.LLM is TBedrock then
    TBedrock(FConnection.LLM).BaseURL := FServer.URL
  else if FConnection.LLM is TOpenAIResponses then
    TOpenAIResponses(FConnection.LLM).BaseURL := FServer.URL;
end;

procedure TTokenUsageTests.AddPing;
begin
  FChat.RegisterFunction('ping', 'x', '{"type":"object","properties":{}}',
    function(const AArgs: TJSONObject): string
    begin
      Result := 'pong';
    end);
end;

function Parse(const AUsage: string): TTokenUsage;
var
  LJSON: TJSONObject;
begin
  LJSON := TJSONObject.ParseJSONValue(AUsage) as TJSONObject;
  try
    Result := TTokenUsage.FromOpenAI(LJSON);
  finally
    LJSON.Free;
  end;
end;

// 'input/cached/written/output/reasoning x requests'
function AsText(const AUsage: TTokenUsage): string;
begin
  Result := Format('%d/%d/%d/%d/%d x%d', [AUsage.InputTokens, AUsage.CachedTokens,
    AUsage.CacheWriteTokens, AUsage.OutputTokens, AUsage.ReasoningTokens, AUsage.Requests]);
end;

procedure TTokenUsageTests.Chat_Completions_Fields;
begin
  Assert.AreEqual('100/40/10/30/20 x1', AsText(Parse(CHAT_USAGE)));
  Assert.AreEqual('100/40/10/30/20 x1', AsText(Parse(RESPONSE_USAGE)));
  Assert.AreEqual('7/5/0/2/0 x1', AsText(Parse(
    '{"prompt_tokens":7,"prompt_cache_hit_tokens":5,"prompt_cache_miss_tokens":2,"completion_tokens":2}')), 'DeepSeek');
  Assert.AreEqual('7/0/0/2/0 x1', AsText(Parse(
    '{"prompt_tokens":7,"completion_tokens":2,"total_tokens":9,"prompt_tokens_details":null}')));
end;

procedure TTokenUsageTests.Reasoning_Outside_The_Output_Is_Added;
begin
  // The two examples in xAI's documentation, which count it differently
  Assert.AreEqual('32/6/0/103/94 x1', AsText(Parse('{"prompt_tokens":32,"completion_tokens":9,"total_tokens":135,' +
    '"prompt_tokens_details":{"cached_tokens":6},"completion_tokens_details":{"reasoning_tokens":94}}')));
  Assert.AreEqual('1270/1152/0/294/252 x1', AsText(Parse('{"input_tokens":1270,"output_tokens":294,"total_tokens":1564,' +
    '"input_tokens_details":{"cached_tokens":1152},"output_tokens_details":{"reasoning_tokens":252}}')));
end;

procedure TTokenUsageTests.Every_Provider_Adds_Up_All_Rounds;
var
  LProvider, LWhat, LExpected: string;
  LStream: Boolean;
begin
  AddPing;
  for LProvider in TArray<string>.Create('Ollama', 'Anthropic', 'Bedrock', 'Gemini', 'OpenAIResponses') do
    for LStream := False to True do
    begin
      LWhat := LProvider + ' stream ' + BoolToStr(LStream, True);
      Use(LProvider);
      FChat.ClearHistory;
      FChat.ResetUsage;
      FChat.Streaming := LStream;
      Assert.AreEqual('hi', FChat.Ask('go'), LWhat);
      LExpected := '200/80/20/60/40 x2';
      if LProvider = 'Gemini' then
        LExpected := '200/80/0/60/40 x2'
      else if LProvider = 'Bedrock' then
        LExpected := '200/80/20/60/0 x2';
      Assert.AreEqual(LExpected, AsText(FChat.LastResponse.Usage), LWhat);
      Assert.AreEqual(LExpected, AsText(FChat.TotalUsage), LWhat);
      Assert.AreEqual(260, Integer(FChat.LastResponse.Total_Tokens), LWhat);
      Assert.AreEqual(200, Integer(FChat.LastResponse.Prompt_Tokens), LWhat);
      Assert.AreEqual(1, Integer(Length(FChat.LastResponse.Tool_Calls)), LWhat);
      Assert.AreEqual('ping {}', FChat.LastResponse.Tool_Calls[0].FunctionCall + ' ' +
        FChat.LastResponse.Tool_Calls[0].Arguments, LWhat);
    end;
  Assert.AreEqual(0, FErrors);
end;

procedure TTokenUsageTests.Total_Runs_Until_Reset;
begin
  FChat.Ask('one');
  FChat.Ask('two');
  FChat.ClearHistory;
  FChat.Ask('three');
  Assert.AreEqual('100/40/10/30/20 x1', AsText(FChat.LastResponse.Usage));
  Assert.AreEqual('300/120/30/90/60 x3', AsText(FChat.TotalUsage));
  FChat.ResetUsage;
  Assert.AreEqual('0/0/0/0/0 x0', AsText(FChat.TotalUsage));
end;

procedure TTokenUsageTests.A_Failed_Reply_Still_Counts;
var
  LCost: Double;
begin
  // The first round went through, and has to be paid for
  FConnection.Prices.Add('m=1,1');
  AddPing;
  FFailAt := 2;
  FChat.Ask('go');
  Assert.AreEqual(1, FErrors);
  Assert.AreEqual('100/40/10/30/20 x1', AsText(FChat.TotalUsage));
  Assert.IsTrue(FChat.TryGetTotalCost(LCost));
  Assert.AreEqual(0.00013, LCost, 1E-12);

  // Nothing was used here
  FFailAt := 3;
  FChat.Ask('go');
  Assert.AreEqual(2, FErrors);
  Assert.AreEqual(1, FChat.TotalUsage.Requests);
  Assert.IsTrue(FChat.TryGetTotalCost(LCost));
end;

procedure TTokenUsageTests.Cost_Uses_Each_Price;
var
  LPrice: TTokenPrice;
begin
  Assert.IsTrue(TTokenPrice.TryParse('2,10,0.5,3', LPrice));
  // 50 * 2 + 40 * 0.5 + 10 * 3 + 30 * 10
  Assert.AreEqual(450 / 1000000, Parse(CHAT_USAGE).Cost(LPrice), 1E-12);
  Assert.IsTrue(TTokenPrice.TryParse('2,10', LPrice));
  Assert.AreEqual(500 / 1000000, Parse(CHAT_USAGE).Cost(LPrice), 1E-12);
end;

procedure TTokenUsageTests.Prices_Are_Read;
var
  LPrice: TTokenPrice;
  LBad: string;
begin
  Assert.IsTrue(TTokenPrice.TryParse(' 2.50 , 15, 0.25', LPrice));
  Assert.AreEqual(2.5, LPrice.Input, 0);
  Assert.AreEqual(15.0, LPrice.Output, 0);
  Assert.AreEqual(0.25, LPrice.CachedInput, 0);
  Assert.AreEqual(2.5, LPrice.CacheWrite, 0);
  for LBad in TArray<string>.Create('', '2', '2;3', 'a,b', '-1,2', '1,2,3,4,5', '1,,2') do
    Assert.IsFalse(TTokenPrice.TryParse(LBad, LPrice), LBad);
end;

procedure TTokenUsageTests.Price_Follows_The_Model;

  function InputPrice(const AModel: string): Double;
  var
    LPrice: TTokenPrice;
  begin
    Result := -1;
    if FConnection.TryGetPrice(AModel, LPrice) then
      Result := LPrice.Input;
  end;

begin
  FConnection.Prices.Add('gpt-5.4=1,1');
  FConnection.Prices.Add('gpt-5.4-2026-03-05=2,1');
  FConnection.Prices.Add('gpt-5.4-mini=3,1');
  FConnection.Prices.Add('deepseek/deepseek-r1:free=0,0');
  FConnection.Prices.Add('broken=x');
  Assert.AreEqual(1.0, InputPrice('gpt-5.4'), 0);
  Assert.AreEqual(1.0, InputPrice('GPT-5.4-2026-11-01'), 0);
  Assert.AreEqual(2.0, InputPrice('gpt-5.4-2026-03-05'), 0);
  Assert.AreEqual(3.0, InputPrice('gpt-5.4-mini-2026-03-05'), 0);
  Assert.AreEqual(0.0, InputPrice('deepseek/deepseek-r1:free'), 0);
  // Other models, at prices of their own
  Assert.AreEqual(-1.0, InputPrice('gpt-5.4-pro'), 0);
  Assert.AreEqual(-1.0, InputPrice('gpt-5.41'), 0);
  Assert.AreEqual(-1.0, InputPrice('gpt-5'), 0);
  Assert.AreEqual(-1.0, InputPrice('broken'), 0);
  Assert.AreEqual(-1.0, InputPrice(''), 0);
end;

procedure TTokenUsageTests.Component_Estimates_The_Cost;
var
  LCost: Double;
begin
  FConnection.Prices.Add('alias=2,10,0.5,3');
  FModel := 'the-real-name'; // an alias, so the answer names another model
  FChat.Model := 'alias';
  AddPing;
  FChat.Ask('go'); // two requests
  Assert.IsTrue(FChat.TryGetCost(LCost));
  Assert.AreEqual(0.0009, LCost, 1E-12);
  FConnection.Prices.Add('the-real-name=4,20,1,6');
  FChat.ClearHistory;
  FChat.Ask('go');
  Assert.IsTrue(FChat.TryGetCost(LCost));
  Assert.AreEqual(0.0018, LCost, 1E-12, 'the model that answered comes first');
  Assert.IsTrue(FChat.TryGetTotalCost(LCost));
  Assert.AreEqual(0.0027, LCost, 1E-12);
end;

procedure TTokenUsageTests.Reported_Cost_Comes_First;
var
  LCost: Double;
begin
  FConnection.Prices.Add('m=1000,1000');
  FUsage := '{"prompt_tokens":1,"completion_tokens":1,"cost":0.00014}'; // OpenRouter
  AddPing;
  FChat.Ask('go');
  Assert.IsTrue(FChat.TryGetCost(LCost));
  Assert.AreEqual(0.00028, LCost, 1E-12);
  FUsage := '{"prompt_tokens":1,"completion_tokens":1,"cost_in_usd_ticks":37756000}'; // xAI
  FChat.Ask('go');
  Assert.IsTrue(FChat.TryGetCost(LCost));
  Assert.AreEqual(2 * 0.0037756, LCost, 1E-12);
end;

procedure TTokenUsageTests.Unknown_Cost_Is_Not_Zero;
var
  LCost: Double;
begin
  Assert.IsFalse(FChat.TryGetCost(LCost), 'nothing sent yet');
  Assert.IsTrue(FChat.TryGetTotalCost(LCost), 'nothing used costs nothing');
  FChat.Ask('go');
  Assert.IsFalse(FChat.TryGetCost(LCost));
  FConnection.Prices.Add('m=1,1');
  FChat.Ask('go');
  Assert.IsTrue(FChat.TryGetCost(LCost));
  Assert.IsFalse(FChat.TryGetTotalCost(LCost), 'part of it is unknown');
  FChat.ResetUsage;
  FChat.Ask('go');
  Assert.IsTrue(FChat.TryGetTotalCost(LCost));
  FUsage := 'null'; // the provider does not say what was used
  FChat.Ask('go');
  Assert.IsFalse(FChat.TryGetCost(LCost));
end;

procedure TTokenUsageTests.Prices_Survive_A_Form_File;
var
  LStream: TMemoryStream;
  LCopy: TIntelligenceConnection;
begin
  FConnection.Close;
  FConnection.Prices.Add('m=1,2');
  LCopy := nil;
  LStream := TMemoryStream.Create;
  try
    LStream.WriteComponent(FConnection);
    LStream.Position := 0;
    LCopy := TIntelligenceConnection.Create(nil);
    LStream.ReadComponent(LCopy);
    Assert.AreEqual('m=1,2', LCopy.Prices.Text.Trim);
  finally
    LCopy.Free;
    LStream.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTokenUsageTests);

end.
