unit Test.ChatFunctions;

// Chat components that share a connection each have their own functions.
// A server on this machine plays the provider. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  DUnitX.TestFramework,
  Test.LocalServer,
  Intelligence.Connection,
  Intelligence.Chat;

type
  [TestFixture]
  TChatFunctionTests = class
  private
    FServer: TLocalServer;
    FConnection: TIntelligenceConnection;
    FFirst, FSecond: TIntelligenceChat;
    FCalls: TStringList;
    FCallsLock: TCriticalSection;
    procedure Use(const AProvider: string);
    procedure Add(AChat: TIntelligenceChat; const AName, AAnswer: string);
    procedure NoteError(Sender: TObject; E: Exception);
    procedure NoteAnswer(Sender: TObject; const AMessage: string);
    // The names of the functions offered in a request, such as 'ping,pong'
    function Offered(ARequest: Integer): string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Same_Name_In_Two_Chats;
    [Test] procedure A_Chat_Sees_Only_Its_Own;
    [Test] procedure Functions_Can_Be_Added_After_The_First_Message;
    [Test] procedure A_Freed_Chat_Leaves_Nothing_Behind;
    [Test] procedure Same_Name_Twice_In_One_Chat_Is_Reported;
    [Test] procedure Every_Kind_Of_Provider;
    [Test] procedure Calls_Of_All_Rounds_Are_Reported_In_Order;
    [Test] procedure Chats_Running_Together;
    [Test] procedure Each_Chat_Has_Its_Own_Limit;
    [Test] procedure A_Function_May_Ask_Another_Chat;
    [Test] procedure Without_Any_The_LLMs_Own_Are_Used;
    [Test] procedure Calls_Are_Reported_By_The_Right_Chat;
  end;

implementation

uses
  System.JSON,
  System.Diagnostics,
  uLLM,
  uLLM.Functions,
  uLLM.Anthropic,
  uLLM.Bedrock,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses,
  Intelligence.Types;

const
  SCHEMA = '{"type":"object","properties":{}}';

  CHAT_CALL = '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"tool_calls",' +
    '"message":{"role":"assistant","content":null,"tool_calls":[{"id":"c1","type":"function",' +
    '"function":{"name":"%s","arguments":"{}"}}]}}]}';
  CHAT_TEXT = '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"stop",' +
    '"message":{"role":"assistant","content":"%s"}}]}';
  CLAUDE_CALL = '{"content":[{"type":"tool_use","id":"c1","name":"%s","input":{}}],' +
    '"stop_reason":"tool_use","model":"m","id":"a","usage":{"input_tokens":1,"output_tokens":2}}';
  CLAUDE_TEXT = '{"content":[{"type":"text","text":"%s"}],"stop_reason":"end_turn","model":"m",' +
    '"id":"a","usage":{"input_tokens":1,"output_tokens":2}}';
  BEDROCK_CALL = '{"output":{"message":{"role":"assistant","content":[{"toolUse":{"toolUseId":"c1","name":"%s","input":{}}}]}},' +
    '"stopReason":"tool_use"}';
  BEDROCK_TEXT = '{"output":{"message":{"role":"assistant","content":[{"text":"%s"}]}},"stopReason":"end_turn"}';
  GEMINI_CALL = '{"candidates":[{"content":{"role":"model","parts":[' +
    '{"functionCall":{"name":"%s","args":{}}}]},"finishReason":"STOP"}],"modelVersion":"m"}';
  GEMINI_TEXT = '{"candidates":[{"content":{"role":"model","parts":[{"text":"%s"}]},' +
    '"finishReason":"STOP"}],"modelVersion":"m"}';
  RESPONSE_CALL = '{"id":"r","object":"response","status":"completed","model":"m","output":[' +
    '{"type":"function_call","id":"f","call_id":"c1","name":"%s","arguments":"{}","status":"completed"}]}';
  RESPONSE_TEXT = '{"id":"r","object":"response","status":"completed","model":"m","output":[' +
    '{"type":"message","id":"i","role":"assistant","status":"completed",' +
    '"content":[{"type":"output_text","text":"%s","annotations":[]}]}]}';

// The model calls the function named in the question, 'call ping', and then
// answers with what it returned
function PlayModel(const ARequest, ABody: string; var AStatus: Integer): string;
var
  LName, LAnswer: string;
  LFrom: Integer;
  LDone: Boolean;
begin
  LFrom := ABody.LastIndexOf('call ');
  LName := '';
  if LFrom >= 0 then
    LName := ABody.Substring(LFrom + 5, 4);
  LFrom := ABody.LastIndexOf('answer-');
  LDone := LFrom >= 0;
  LAnswer := 'none';
  if LDone then
    LAnswer := ABody.Substring(LFrom, 8);
  LDone := LDone or (LName = '');

  if ARequest.Contains('/v1/messages') then
  begin
    if LDone then Result := Format(CLAUDE_TEXT, [LAnswer]) else Result := Format(CLAUDE_CALL, [LName]);
  end
  else if ARequest.Contains('/converse') then
  begin
    if LDone then Result := Format(BEDROCK_TEXT, [LAnswer]) else Result := Format(BEDROCK_CALL, [LName]);
  end
  else if ARequest.Contains('generateContent') then
  begin
    if LDone then Result := Format(GEMINI_TEXT, [LAnswer]) else Result := Format(GEMINI_CALL, [LName]);
  end
  else if ARequest.Contains('/responses') then
  begin
    if LDone then Result := Format(RESPONSE_TEXT, [LAnswer]) else Result := Format(RESPONSE_CALL, [LName]);
  end
  else
  begin
    if LDone then Result := Format(CHAT_TEXT, [LAnswer]) else Result := Format(CHAT_CALL, [LName]);
  end;
end;

{ TChatFunctionTests }

procedure TChatFunctionTests.Setup;
begin
  FCalls := TStringList.Create;
  FCallsLock := TCriticalSection.Create;
  FServer := TLocalServer.Create(PlayModel);
  FConnection := TIntelligenceConnection.Create(nil);
  FFirst := TIntelligenceChat.Create(nil);
  FSecond := TIntelligenceChat.Create(nil);
  FFirst.Name := 'First';
  FSecond.Name := 'Second';
  FFirst.Connection := FConnection;
  FSecond.Connection := FConnection;
  FFirst.Model := 'm';
  FSecond.Model := 'm';
  FFirst.KeepHistory := False;
  FSecond.KeepHistory := False;
  Use('Ollama');
end;

procedure TChatFunctionTests.TearDown;
begin
  FreeAndNil(FFirst);
  FreeAndNil(FSecond);
  FreeAndNil(FConnection);
  FreeAndNil(FServer);
  FreeAndNil(FCallsLock);
  FreeAndNil(FCalls);
end;

type
  TKeys = class
    class procedure Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
  end;

class procedure TKeys.Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := 'k';
end;

procedure TChatFunctionTests.Use(const AProvider: string);
begin
  FConnection.Close;
  FConnection.Provider := AProvider;
  FConnection.OnResolveApiKey := TKeys.Resolve;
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

procedure TChatFunctionTests.Add(AChat: TIntelligenceChat; const AName, AAnswer: string);
begin
  AChat.RegisterFunction(AName, 'Answers', SCHEMA,
    function(const AArgs: TJSONObject): string
    begin
      FCallsLock.Enter;
      try
        FCalls.Add(AAnswer);
      finally
        FCallsLock.Leave;
      end;
      Result := AAnswer;
    end);
end;

// Without this a background error ends up in a message box
procedure TChatFunctionTests.NoteError(Sender: TObject; E: Exception);
begin
  FCalls.Add('error: ' + E.Message);
end;

procedure TChatFunctionTests.NoteAnswer(Sender: TObject; const AMessage: string);
begin
  FCalls.Add(TComponent(Sender).Name);
end;

function TChatFunctionTests.Offered(ARequest: Integer): string;
const
  NAMES: array[0..1] of string = ('ping', 'pong');
var
  LName: string;
begin
  Result := '';
  for LName in NAMES do
    if FServer.Body(ARequest).Contains('"name":"' + LName + '","description"') then
      Result := Result + ',' + LName;
  Result := Result.TrimLeft([',']);
end;

procedure TChatFunctionTests.Same_Name_In_Two_Chats;
begin
  Add(FFirst, 'ping', 'answer-1');
  Add(FSecond, 'ping', 'answer-2');
  Assert.AreEqual('answer-1', FFirst.Ask('call ping'));
  Assert.AreEqual('answer-2', FSecond.Ask('call ping'));
  Assert.AreEqual('answer-1', FFirst.Ask('call ping'));
  Assert.AreEqual('answer-1,answer-2,answer-1', FCalls.CommaText);
end;

procedure TChatFunctionTests.A_Chat_Sees_Only_Its_Own;
begin
  Add(FFirst, 'ping', 'answer-1');
  Add(FSecond, 'pong', 'answer-2');
  FFirst.Ask('hello');
  FSecond.Ask('hello');
  FFirst.Ask('hello');
  Assert.AreEqual('ping', Offered(0));
  Assert.AreEqual('pong', Offered(1));
  Assert.AreEqual('ping', Offered(2));
end;

procedure TChatFunctionTests.Functions_Can_Be_Added_After_The_First_Message;
begin
  // This used to register the first function again, and fail
  Add(FFirst, 'ping', 'answer-1');
  FFirst.Ask('hello');
  Add(FFirst, 'pong', 'answer-2');
  Assert.AreEqual('answer-2', FFirst.Ask('call pong'));
  Assert.AreEqual('ping', Offered(0));
  Assert.AreEqual('ping,pong', Offered(1));
end;

procedure TChatFunctionTests.A_Freed_Chat_Leaves_Nothing_Behind;
begin
  // Its functions used to stay, ready to be called on whatever was freed
  Add(FFirst, 'ping', 'answer-1');
  FFirst.Ask('hello');
  FreeAndNil(FFirst);
  FSecond.Ask('hello');
  Assert.AreEqual('ping', Offered(0));
  Assert.AreEqual('', Offered(1));
  Assert.IsFalse(FServer.Body(1).Contains('"tools"'));
end;

procedure TChatFunctionTests.Same_Name_Twice_In_One_Chat_Is_Reported;
begin
  Add(FFirst, 'ping', 'answer-1');
  Add(FFirst, 'ping', 'answer-2');
  Assert.WillRaiseWithMessageRegex(procedure begin FFirst.Ask('hello'); end,
    ELLMFunctionError, 'already registered');
  Assert.IsFalse(FFirst.Busy);
end;

procedure TChatFunctionTests.Every_Kind_Of_Provider;
var
  LProvider: string;
  LCall: TChatToolCall;
begin
  Add(FFirst, 'ping', 'answer-1');
  Add(FSecond, 'ping', 'answer-2');
  for LProvider in TArray<string>.Create('Ollama', 'Anthropic', 'Bedrock', 'Gemini', 'OpenAIResponses') do
  begin
    Use(LProvider);
    Assert.AreEqual('answer-1', FFirst.Ask('call ping'), LProvider);
    Assert.AreEqual(1, Integer(Length(FFirst.LastResponse.Tool_Calls)), LProvider);
    LCall := FFirst.LastResponse.Tool_Calls[0];
    Assert.AreEqual('ping {} function', LCall.FunctionCall + ' ' + LCall.Arguments + ' ' + LCall.&Type, LProvider);
    if LProvider <> 'Gemini' then // it gives no id here
      Assert.AreEqual('c1', LCall.Id, LProvider);
    Assert.AreEqual('answer-2', FSecond.Ask('call ping'), LProvider);
    FSecond.Ask('hello');
    Assert.AreEqual(0, Integer(Length(FSecond.LastResponse.Tool_Calls)), LProvider);
    Assert.AreEqual(0, FConnection.LLM.Functions.Count, LProvider);
  end;
  Assert.AreEqual(10, FCalls.Count);
end;

procedure TChatFunctionTests.Calls_Of_All_Rounds_Are_Reported_In_Order;
var
  LProvider, LNames: string;
  LRound: Integer;
  LCall: TChatToolCall;
begin
  FreeAndNil(FServer);
  FServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Inc(LRound);
      if LRound = 1 then
        Result := PlayModel(ARequest, 'call ping', AStatus)
      else if LRound = 2 then
        Result := PlayModel(ARequest, 'call pong', AStatus)
      else
        Result := PlayModel(ARequest, 'answer-1', AStatus);
    end);
  Add(FFirst, 'ping', 'one');
  Add(FFirst, 'pong', 'two');
  for LProvider in TArray<string>.Create('Ollama', 'Anthropic', 'Bedrock', 'Gemini', 'OpenAIResponses') do
  begin
    Use(LProvider);
    LRound := 0;
    Assert.AreEqual('answer-1', FFirst.Ask('go'), LProvider);
    LNames := '';
    for LCall in FFirst.LastResponse.Tool_Calls do
      LNames := LNames + LCall.FunctionCall + ' ';
    Assert.AreEqual('ping pong ', LNames, LProvider);
  end;
end;

procedure TChatFunctionTests.Chats_Running_Together;
const
  ROUNDS = 20;
var
  I, LOnes, LTwos: Integer;
  LWatch: TStopwatch;
begin
  Add(FFirst, 'ping', 'answer-1');
  Add(FSecond, 'ping', 'answer-2');
  FFirst.OnError := NoteError;
  FSecond.OnError := NoteError;
  // The requests used to share one limit, so that busy chats stopped each other
  FConnection.LLM.MaxToolCallDepth := 1;
  for I := 1 to ROUNDS do
  begin
    FFirst.Send('call ping');
    FSecond.Send('call ping');
  end;
  LWatch := TStopwatch.StartNew;
  while (FFirst.Busy or FSecond.Busy) and (LWatch.ElapsedMilliseconds < 30000) do
    CheckSynchronize(10);
  Assert.IsFalse(FFirst.Busy or FSecond.Busy, 'did not finish');
  LOnes := 0;
  LTwos := 0;
  for I := 0 to FCalls.Count - 1 do
    if FCalls[I] = 'answer-1' then
      Inc(LOnes)
    else if FCalls[I] = 'answer-2' then
      Inc(LTwos)
    else
      Assert.Fail(FCalls[I]);
  Assert.AreEqual(ROUNDS, LOnes);
  Assert.AreEqual(ROUNDS, LTwos);
  Assert.AreEqual('answer-1', FFirst.LastResponse.Content);
  Assert.AreEqual('answer-2', FSecond.LastResponse.Content);
end;

procedure TChatFunctionTests.Each_Chat_Has_Its_Own_Limit;
var
  LRounds: Integer;
begin
  // Never satisfied: asks for the function again and again
  LRounds := 0;
  FreeAndNil(FServer);
  FServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := Format(CHAT_CALL, ['ping']);
    end);
  Use('Ollama');
  for var LChat in TArray<TIntelligenceChat>.Create(FFirst, FSecond) do
    LChat.RegisterFunction('ping', 'x', SCHEMA,
      function(const AArgs: TJSONObject): string
      begin
        Inc(LRounds);
        Result := 'again';
      end);
  FFirst.MaxToolCallDepth := 2;
  Assert.WillRaise(procedure begin FFirst.Ask('go').Trim; end, EIntelligenceError);
  Assert.AreEqual(3, LRounds);
  LRounds := 0;
  Assert.WillRaise(procedure begin FSecond.Ask('go').Trim; end, EIntelligenceError);
  Assert.AreEqual(11, LRounds, 'the default, whatever the other chat uses');
end;

procedure TChatFunctionTests.A_Function_May_Ask_Another_Chat;
begin
  Add(FFirst, 'ping', 'answer-1');
  FSecond.RegisterFunction('pong', 'Asks the first chat', SCHEMA,
    function(const AArgs: TJSONObject): string
    begin
      Result := FFirst.Ask('call ping');
    end);
  Add(FSecond, 'ping', 'answer-2');
  Assert.AreEqual('answer-1', FSecond.Ask('call pong'));
  Assert.AreEqual('answer-1', FCalls.CommaText);
  Assert.AreEqual('ping,pong', Offered(0));
  Assert.AreEqual('ping', Offered(1));
  Assert.AreEqual('ping', Offered(2));
  Assert.AreEqual('ping,pong', Offered(3), 'the outer chat has its own again');
end;

procedure TChatFunctionTests.Without_Any_The_LLMs_Own_Are_Used;
begin
  FConnection.LLM.Functions.RegisterFunction('pong', 'Answers',
    TJSONObject.ParseJSONValue(SCHEMA) as TJSONObject,
    function(const AArgs: TJSONObject): string
    begin
      Result := 'answer-9';
    end);
  Add(FFirst, 'ping', 'answer-1');
  Assert.AreEqual('answer-9', FSecond.Ask('call pong'));
  FFirst.Ask('hello');
  Assert.AreEqual('pong', Offered(0));
  Assert.AreEqual('ping', Offered(2));
end;

procedure TChatFunctionTests.Calls_Are_Reported_By_The_Right_Chat;
var
  I: Integer;
begin
  FFirst.OnFunctionCall := NoteAnswer;
  FSecond.OnFunctionCall := NoteAnswer;
  FFirst.RegisterFunction('ping', 'x', SCHEMA,
    function(const AArgs: TJSONObject): string begin Result := 'answer-1' end);
  FSecond.RegisterFunction('ping', 'x', SCHEMA,
    function(const AArgs: TJSONObject): string begin Result := 'answer-2' end);
  // The second used to take over the reports of the first
  FSecond.Ask('hello');
  FCalls.Clear;
  FFirst.Ask('call ping');
  Assert.IsTrue(FCalls.Count > 0);
  for I := 0 to FCalls.Count - 1 do
    Assert.AreEqual('First', FCalls[I]);
end;

initialization
  TDUnitX.RegisterTestFixture(TChatFunctionTests);

end.
