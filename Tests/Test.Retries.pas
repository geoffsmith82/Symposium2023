unit Test.Retries;

// Every chat provider tries again when it is busy or has a brief fault, and
// only then. The rules are from the providers' documentation, read on
// 2026-12-28. No network and no API key.

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TRetryTests = class
  public
    [Test] procedure Only_Passing_Problems_Are_Retried;
    [Test] procedure The_Provider_Decides_The_Wait;
    [Test] procedure Waits_Grow_When_The_Provider_Does_Not_Say;
    [Test] procedure Every_Provider_Recovers;
    [Test] procedure Every_Provider_Gives_Up;
    [Test] procedure No_Credit_Fails_At_Once;
    [Test] procedure A_Long_Wait_Fails_At_Once;
    [Test] procedure Tools_Run_Once;
    [Test] procedure Uploads_Are_Retried;
    [Test] procedure Replicate_Recovers;
    [Test] procedure Component_Retries_And_Can_Be_Turned_Off;
    [Test] procedure Freeing_The_Component_Ends_The_Wait;
    [Test] procedure An_Unreadable_Reply_Is_An_Error;
    [Test] procedure Ask_Gives_No_Old_Answer;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.DateUtils,
  System.Diagnostics,
  System.Generics.Collections,
  Test.LocalServer,
  Intelligence.Types,
  Intelligence.Connection,
  Intelligence.Chat,
  uLLM,
  uAIRequest,
  uLLM.OpenAI,
  uLLM.Azure,
  uLLM.Mistral,
  uLLM.Replicate,
  uLLM.Anthropic,
  uLLM.Bedrock,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses,
  uLLM.X.Ai.Responses,
  uLLM.Azure.Responses;

type
  TOpenAIHere = class(TOpenAI)
  public
    URL: string;
    function BaseURL: string; override;
  end;

  // Has its own error handling
  TMistralHere = class(TMistral)
  public
    URL: string;
    function BaseURL: string; override;
  end;

const
  // The other chat providers share the code of OpenAI's
  PROVIDERS: array[0..8] of string = ('Bedrock', 'OpenAI', 'Mistral', 'Azure', 'Anthropic', 'Gemini',
    'OpenAIResponses', 'XAIResponses', 'AzureResponses');

  CHAT = '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"stop",' +
    '"message":{"role":"assistant","content":"hello"}}],' +
    '"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}';
  CHAT_STREAM =
    'data: {"id":"a","model":"m","choices":[{"index":0,"delta":{"content":"hello"}}]}'#10#10 +
    'data: {"id":"a","model":"m","choices":[{"index":0,"delta":{},"finish_reason":"stop"}]}'#10#10 +
    'data: [DONE]'#10#10;
  CHAT_CALL = '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"tool_calls",' +
    '"message":{"role":"assistant","content":null,"tool_calls":[{"id":"c1","type":"function",' +
    '"function":{"name":"ping","arguments":"{}"}}]}}],' +
    '"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}';
  CLAUDE = '{"content":[{"type":"text","text":"hello"}],"stop_reason":"end_turn","model":"m",' +
    '"id":"a","usage":{"input_tokens":1,"output_tokens":2}}';
  CLAUDE_STREAM =
    'event: message_start'#10 +
    'data: {"type":"message_start","message":{"id":"a","model":"m","usage":{"input_tokens":1}}}'#10#10 +
    'event: content_block_start'#10 +
    'data: {"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}'#10#10 +
    'event: content_block_delta'#10 +
    'data: {"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"hello"}}'#10#10 +
    'event: message_delta'#10 +
    'data: {"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":2}}'#10#10;
  GEMINI = '{"candidates":[{"content":{"role":"model","parts":[{"text":"hello"}]},"finishReason":"STOP"}],' +
    '"usageMetadata":{"promptTokenCount":1,"candidatesTokenCount":1,"totalTokenCount":2},"modelVersion":"m"}';
  RESPONSE = '{"id":"r","object":"response","status":"completed","model":"m","output":[' +
    '{"type":"message","id":"i","role":"assistant","status":"completed",' +
    '"content":[{"type":"output_text","text":"hello","annotations":[]}]}],' +
    '"usage":{"input_tokens":1,"output_tokens":1,"total_tokens":2}}';
  RESPONSE_STREAM =
    'event: response.output_text.delta'#10 +
    'data: {"type":"response.output_text.delta","delta":"hello"}'#10#10 +
    'event: response.completed'#10 +
    'data: {"type":"response.completed","response":' + RESPONSE + '}'#10#10;

  BUSY = '{"error":{"message":"busy","type":"rate_limit_error","code":"rate_limit_exceeded"}}';
  NO_CREDIT = '{"error":{"message":"You exceeded your current quota","type":"insufficient_quota",' +
    '"code":"insufficient_quota"}}';

function TOpenAIHere.BaseURL: string;
begin
  Result := URL + '/';
end;

function TMistralHere.BaseURL: string;
begin
  Result := URL + '/';
end;

function CreateLLM(const AProvider, AURL: string): TBaseLLM;
begin
  Result := nil;
  if AProvider = 'OpenAI' then
  begin
    Result := TOpenAIHere.Create('k');
    TOpenAIHere(Result).URL := AURL;
  end
  else if AProvider = 'Mistral' then
  begin
    Result := TMistralHere.Create('k');
    TMistralHere(Result).URL := AURL;
  end
  else if AProvider = 'Azure' then
    Result := TMicrosoftOpenAI.Create('k', AURL, 'm')
  else if AProvider = 'Anthropic' then
  begin
    Result := TAnthropic.Create('k');
    TAnthropic(Result).BaseURL := AURL;
  end
  else if AProvider = 'Gemini' then
  begin
    Result := TGemini.Create('k');
    TGemini(Result).BaseURL := AURL;
  end
  else if AProvider = 'Bedrock' then
  begin
    Result := TBedrock.Create('k');
    TBedrock(Result).BaseURL := AURL;
  end
  else if AProvider = 'OpenAIResponses' then
    Result := TOpenAIResponses.Create('k')
  else if AProvider = 'XAIResponses' then
    Result := TXAIResponses.Create('k')
  else if AProvider = 'AzureResponses' then
    Result := TAzureResponses.Create('k', AURL, 'm')
  else
    Assert.Fail(AProvider);
  if Result is TOpenAIResponses then
    TOpenAIResponses(Result).BaseURL := AURL;
end;

function Answer(const AProvider: string; AStream: Boolean): string;
begin
  if AProvider = 'Anthropic' then
  begin
    if AStream then Result := CLAUDE_STREAM else Result := CLAUDE;
  end
  else if AProvider = 'Bedrock' then
  begin
    if AStream then
      Result := AwsStream(['contentBlockDelta {"contentBlockIndex":0,"delta":{"text":"hello"}}',
        'messageStop {"stopReason":"end_turn"}'])
    else
      Result := '{"output":{"message":{"role":"assistant","content":[{"text":"hello"}]}},"stopReason":"end_turn"}';
  end
  else if AProvider = 'Gemini' then
  begin
    if AStream then Result := 'data: ' + GEMINI + #10#10 else Result := GEMINI;
  end
  else if AProvider.EndsWith('Responses') then
  begin
    if AStream then Result := RESPONSE_STREAM else Result := RESPONSE;
  end
  else
  begin
    if AStream then Result := CHAT_STREAM else Result := CHAT;
  end;
end;

type
  TOutcome = record
    Requests: Integer;
    Content: string;     // of the answer
    Chunks: string;      // everything streamed
    Error: string;
    Status: Integer;     // in the error, when it has one
    SameBodies: Boolean; // every try sent the same, complete request
    Log: string;
    Milliseconds: Int64;
  end;

  // Answers try number ATry, from 1. '' is the provider's normal answer.
  TTry = reference to function(ATry: Integer; AHeaders: TStrings; var AStatus: Integer): string;

function RunChat(const AProvider: string; AStream: Boolean; const AReply: TTry;
  const ASetup: TProc<TBaseLLM> = nil): TOutcome;
var
  LServer: TLocalServer;
  LLLM: TBaseLLM;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LTry, I: Integer;
  LChunks, LLog: string;
  LWatch: TStopwatch;
begin
  Result := Default(TOutcome);
  LTry := 0;
  LServer := nil;
  LLLM := nil;
  LMessages := TObjectList<TChatMessage>.Create;
  try
    LServer := TLocalServer.Create(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Inc(LTry);
        Result := AReply(LTry, LServer.ReplyHeaders, AStatus);
        if Result = '' then
          Result := Answer(AProvider, AStream);
      end);
    LMessages.Add(TChatMessage.Create);
    LMessages[0].Role := 'user';
    LMessages[0].Content := 'go';
    LLLM := CreateLLM(AProvider, LServer.URL);
    LLLM.OnLog :=
      procedure(AText: string)
      begin
        if AText.StartsWith('The provider is busy') then
          LLog := LLog + AText + #10;
      end;
    if Assigned(ASetup) then
      ASetup(LLLM);
    LSettings.model := 'm';
    LWatch := TStopwatch.StartNew;
    try
      if AStream then
        Result.Content := LLLM.ChatCompletionStream(LSettings, LMessages,
          procedure(const AChunk: string; ADone: Boolean)
          begin
            LChunks := LChunks + AChunk;
          end).Content
      else
        Result.Content := LLLM.ChatCompletion(LSettings, LMessages).Content;
    except
      on E: Exception do
      begin
        Result.Error := E.ClassName + ': ' + E.Message;
        if E is ELLMException then
          Result.Status := ELLMException(E).StatusCode;
      end;
    end;
    Result.Milliseconds := LWatch.ElapsedMilliseconds;
    Result.Chunks := LChunks;
    Result.Log := LLog;
    Result.Requests := LTry;
    Result.SameBodies := LServer.Body(0) <> '';
    for I := 1 to LTry - 1 do
      Result.SameBodies := Result.SameBodies and (LServer.Body(I) = LServer.Body(0));
  finally
    LLLM.Free;
    LServer.Free;
    LMessages.Free;
  end;
end;

// RetryDelay with the headers as 'name=value' lines
function Delay(AStatus: Integer; const AHeaders: string = ''; const ABody: string = '';
  ARetry: Integer = 0): Int64;
var
  LHeaders: TStringList;
begin
  LHeaders := TStringList.Create;
  try
    LHeaders.Text := AHeaders;
    Result := RetryDelay(AStatus,
      function(AName: string): string
      begin
        Result := LHeaders.Values[AName];
      end, ABody, ARetry);
  finally
    LHeaders.Free;
  end;
end;

procedure IsNear(AExpected, AActual: Int64; const AWhat: string);
begin
  Assert.IsTrue((AActual >= AExpected - 1500) and (AActual <= AExpected + 1500),
    Format('%s: %d ms, expected about %d', [AWhat, AActual, AExpected]));
end;

{ TRetryTests }

procedure TRetryTests.Only_Passing_Problems_Are_Retried;
var
  LStatus: Integer;
  LBody: string;
begin
  for LStatus in [408, 429, 500, 502, 503, 504] do
    Assert.IsTrue(Delay(LStatus) >= 0, LStatus.ToString);
  Assert.IsTrue(Delay(529) >= 0, 'Anthropic is overloaded');
  for LStatus in [400, 401, 402, 403, 404, 413, 422, 501] do
    Assert.AreEqual(Int64(-1), Delay(LStatus), LStatus.ToString);

  Assert.AreEqual(Int64(-1), Delay(503, 'x-should-retry=false'));
  Assert.IsTrue(Delay(409, 'x-should-retry=true') >= 0);

  // Limits that waiting does not lift
  for LBody in TArray<string>.Create(NO_CREDIT,
    '{"error":{"type":"insufficient_quota","code":"credit_balance_exhausted"}}',
    '{"error":{"code":"billing_not_active"}}',
    '{"error":{"code":"project_spend_limit_exceeded"}}',
    '{"error":{"code":"organization_usage_limit_exceeded"}}',
    '{"error":{"type":"rate_limit_error","details":{"error_code":"enforced_spend_limit_reached"}}}',
    '{"error":{"code":"quota_exceeded"}}',
    '{"error":{"details":[{"violations":[{"quotaId":"GenerateRequestsPerDayPerProjectPerModel-FreeTier"}]},' +
      '{"retryDelay":"3s"}]}}',
    '{"error":{"message":"Request too large for model m"}}') do
    Assert.AreEqual(Int64(-1), Delay(429, '', LBody), LBody);
  Assert.AreEqual(Int64(-1), Delay(429, 'x-ratelimit-limit-req-minute=0'), 'Mistral, no subscription');
  Assert.IsTrue(Delay(429, 'x-ratelimit-limit-req-minute=60', BUSY) >= 0);
end;

procedure TRetryTests.The_Provider_Decides_The_Wait;
const
  DAYS: array[1..7] of string = ('Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat');
var
  LThen: TDateTime;
  LFormat: TFormatSettings;
begin
  IsNear(7000, Delay(429, 'Retry-After=7'), 'seconds');
  IsNear(2500, Delay(429, 'retry-after=2.5'), 'part of a second');
  IsNear(400, Delay(429, 'retry-after-ms=400'#10'retry-after=9'), 'milliseconds come first');
  LFormat := TFormatSettings.Invariant;
  LThen := IncSecond(TTimeZone.Local.ToUniversalTime(Now), 20);
  IsNear(20000, Delay(503, 'retry-after=' + DAYS[DayOfWeek(LThen)] + ', ' +
    FormatDateTime('dd mmm yyyy hh:nn:ss', LThen, LFormat) + ' GMT'), 'a date');
  IsNear(0, Delay(503, 'retry-after=Wed, 21 Oct 2015 07:28:00 GMT'), 'a date gone by');
  IsNear(34000, Delay(429, '', '{"error":{"details":[{"retryDelay": "34.07s"}]}}'), 'Gemini');
  IsNear(12000, Delay(429, 'x-ratelimit-reset=' +
    IntToStr((DateTimeToUnix(Now, False) + 12) * 1000)), 'OpenRouter');
end;

procedure TRetryTests.Waits_Grow_When_The_Provider_Does_Not_Say;
var
  LRetry, I: Integer;
  LDelay, LLeast: Int64;
begin
  // Also when it says something unreadable
  for LRetry := 0 to 3 do
    for I := 1 to 20 do
    begin
      LDelay := Delay(503, 'retry-after=soon', '', LRetry);
      LLeast := 1000 shl LRetry;
      Assert.IsTrue((LDelay >= LLeast) and (LDelay < LLeast + LLeast div 2),
        Format('retry %d waits %d ms', [LRetry, LDelay]));
    end;
end;

procedure TRetryTests.Every_Provider_Recovers;
var
  LProvider, LWhat: string;
  LStream: Boolean;
  LOutcome: TOutcome;
begin
  for LProvider in PROVIDERS do
    for LStream := False to True do
    begin
      LWhat := LProvider + ' stream ' + BoolToStr(LStream, True);
      LOutcome := RunChat(LProvider, LStream,
        function(ATry: Integer; AHeaders: TStrings; var AStatus: Integer): string
        begin
          Result := '';
          if ATry > 2 then
            Exit;
          AHeaders.Add('retry-after=0');
          if ATry = 1 then
          begin
            AStatus := 429;
            Result := BUSY;
          end
          else
          begin
            AStatus := 503;
            Result := '<html>Service Unavailable</html>'; // from a proxy
          end;
        end);
      Assert.AreEqual('', LOutcome.Error, LWhat);
      Assert.AreEqual('hello', LOutcome.Content, LWhat);
      if LStream then
        Assert.AreEqual('hello', LOutcome.Chunks, LWhat);
      Assert.AreEqual(3, LOutcome.Requests, LWhat);
      Assert.IsTrue(LOutcome.SameBodies, LWhat + ' sent something else');
      Assert.Contains(LOutcome.Log, '(429). Trying again', LWhat);
      Assert.Contains(LOutcome.Log, '(503). Trying again', LWhat);
    end;
end;

procedure TRetryTests.Every_Provider_Gives_Up;
var
  LProvider, LWhat: string;
  LStream: Boolean;
  LOutcome: TOutcome;
begin
  for LProvider in PROVIDERS do
    for LStream := False to True do
    begin
      LWhat := LProvider + ' stream ' + BoolToStr(LStream, True);
      LOutcome := RunChat(LProvider, LStream,
        function(ATry: Integer; AHeaders: TStrings; var AStatus: Integer): string
        begin
          AHeaders.Add('retry-after=0');
          AStatus := 500;
          Result := '{"error":{"message":"it broke"}}';
        end,
        procedure(ALLM: TBaseLLM)
        begin
          ALLM.MaxRetries := 1;
        end);
      Assert.AreEqual(2, LOutcome.Requests, LWhat);
      // The provider's own message, and not just 'HTTP/1.1 500'
      Assert.Contains(LOutcome.Error, 'it broke', LWhat);
      if not (LStream and LProvider.EndsWith('Responses')) then
        Assert.AreEqual(500, LOutcome.Status, LWhat);
    end;
end;

procedure TRetryTests.No_Credit_Fails_At_Once;
var
  LProvider: string;
  LStream: Boolean;
  LOutcome: TOutcome;
begin
  for LProvider in PROVIDERS do
    for LStream := False to True do
    begin
      LOutcome := RunChat(LProvider, LStream,
        function(ATry: Integer; AHeaders: TStrings; var AStatus: Integer): string
        begin
          AStatus := 429;
          Result := NO_CREDIT;
        end);
      Assert.AreEqual(1, LOutcome.Requests, LProvider);
      Assert.Contains(LOutcome.Error, 'You exceeded your current quota', LProvider);
      Assert.AreEqual('', LOutcome.Log, LProvider);
    end;
end;

procedure TRetryTests.A_Long_Wait_Fails_At_Once;
var
  LOutcome: TOutcome;
begin
  LOutcome := RunChat('OpenAI', False,
    function(ATry: Integer; AHeaders: TStrings; var AStatus: Integer): string
    begin
      AHeaders.Add('retry-after=3600');
      AStatus := 429;
      Result := BUSY;
    end);
  Assert.AreEqual(1, LOutcome.Requests);
  Assert.AreEqual(429, LOutcome.Status);
  Assert.Contains(LOutcome.Log, 'too long');
  Assert.IsTrue(LOutcome.Milliseconds < 5000, 'waited');
end;

procedure TRetryTests.Tools_Run_Once;
var
  LCalls: Integer;
  LOutcome: TOutcome;
begin
  LCalls := 0;
  LOutcome := RunChat('OpenAI', False,
    function(ATry: Integer; AHeaders: TStrings; var AStatus: Integer): string
    begin
      Result := '';
      if ATry = 1 then
        Result := CHAT_CALL
      else if ATry < 4 then
      begin
        AHeaders.Add('retry-after=0');
        AStatus := 429;
        Result := BUSY;
      end;
    end,
    procedure(ALLM: TBaseLLM)
    begin
      ALLM.Functions.RegisterFunction('ping', 'Answers pong',
        TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
        function(const AArgs: TJSONObject): string
        begin
          Inc(LCalls);
          Result := 'pong';
        end);
    end);
  Assert.AreEqual('hello', LOutcome.Content, LOutcome.Error);
  Assert.AreEqual(4, LOutcome.Requests);
  Assert.AreEqual(1, LCalls);
end;

procedure TRetryTests.Uploads_Are_Retried;
var
  LServer: TLocalServer;
  LLLM: TBaseLLM;
  LUploads: TDocumentUploads;
  LAttachment: TChatAttachment;
  LTry: Integer;
begin
  LTry := 0;
  LServer := nil;
  LLLM := nil;
  LUploads := TDocumentUploads.Create;
  LAttachment := TChatAttachment.Create;
  try
    LServer := TLocalServer.Create(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Inc(LTry);
        Result := '{"id":"file-1"}';
        if LTry = 1 then
        begin
          LServer.ReplyHeaders.Add('retry-after=0');
          AStatus := 503;
          Result := BUSY;
        end;
      end);
    LLLM := CreateLLM('OpenAI', LServer.URL);
    LAttachment.Kind := cakDocument;
    LAttachment.FileName := 'a.pdf';
    LAttachment.mimeType := 'application/pdf';
    LAttachment.data := 'c29tZSBkb2N1bWVudA==';
    Assert.AreEqual('file-1', LUploads.FileID(LLLM, LAttachment, LServer.URL + '/files', 'k',
      ELLMException, ['purpose=user_data']));
    Assert.AreEqual(2, LTry);
    // The multipart boundary is in the header and stays the same
    Assert.Contains(LServer.Body(1), 'some document');
    Assert.AreEqual(LServer.Body(0), LServer.Body(1));
  finally
    LAttachment.Free;
    LUploads.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TRetryTests.Replicate_Recovers;
const
  PREDICTION = '{"id":"p1","version":"v1","input":{"prompt":"x"},"logs":"","status":"%s",' +
    '"error":null,"created_at":"2026-01-01T00:00:00Z","urls":{"cancel":"c","get":"g"},"output":["hel","lo"]}';
var
  LServer: TLocalServer;
  LLLM: TReplicateLLM;
  LPosts, LGets: Integer;
begin
  LPosts := 0;
  LGets := 0;
  LServer := nil;
  LLLM := nil;
  try
    LServer := TLocalServer.Create(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        if ARequest.StartsWith('GET /v1/collections') then
          Exit('{"models":[{"name":"m","latest_version":{"id":"v1"}}]}');
        if ARequest.StartsWith('POST') then
        begin
          Inc(LPosts);
          AStatus := 201;
          Result := Format(PREDICTION, ['starting']);
          if LPosts > 1 then
            Exit;
        end
        else
        begin
          Inc(LGets);
          Result := Format(PREDICTION, ['succeeded']);
          if LGets > 1 then
            Exit;
        end;
        LServer.ReplyHeaders.Add('retry-after=0');
        AStatus := 429;
        Result := '{"detail":"Request was throttled."}';
      end);
    LLLM := TReplicateLLM.Create('k', LServer.URL);
    Assert.AreEqual('hello', LLLM.Completion('go', 'm'));
    Assert.AreEqual(2, LPosts);
    Assert.AreEqual(2, LGets);
  finally
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TRetryTests.Component_Retries_And_Can_Be_Turned_Off;
var
  LServer: TLocalServer;
  LConnection, LCopy: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LStream: TMemoryStream;
  LTry: Integer;
begin
  LTry := 0;
  LServer := nil;
  LChat := nil;
  LCopy := nil;
  LStream := TMemoryStream.Create;
  LConnection := TIntelligenceConnection.Create(nil);
  try
    LServer := TLocalServer.Create(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Inc(LTry);
        Result := CHAT;
        if LTry mod 2 = 1 then
        begin
          LServer.ReplyHeaders.Add('retry-after=0');
          AStatus := 429;
          Result := BUSY;
        end;
      end);
    Assert.AreEqual(3, LConnection.MaxRetries);
    LConnection.Provider := 'Ollama';
    LConnection.Params.Values['Endpoint'] := LServer.URL;
    LChat := TIntelligenceChat.Create(nil);
    LChat.Connection := LConnection;
    LChat.Model := 'm';
    Assert.AreEqual('hello', LChat.Ask('go'));
    Assert.AreEqual(2, LTry);

    // Changed while connected
    LConnection.MaxRetries := 0;
    Assert.WillRaise(procedure begin LChat.Ask('go').Trim; end, EIntelligenceError);
    Assert.AreEqual(3, LTry);

    // Survives a form file and a new connection
    LConnection.Close;
    LStream.WriteComponent(LConnection);
    LStream.Position := 0;
    LCopy := TIntelligenceConnection.Create(nil);
    LStream.ReadComponent(LCopy);
    Assert.AreEqual(0, LCopy.MaxRetries);
    LCopy.Open;
    Assert.AreEqual(0, LCopy.LLM.MaxRetries);
  finally
    LChat.Free;
    LCopy.Free;
    LConnection.Free;
    LServer.Free;
    LStream.Free;
  end;
end;

procedure TRetryTests.Freeing_The_Component_Ends_The_Wait;
var
  LServer: TLocalServer;
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LWatch: TStopwatch;
begin
  LServer := nil;
  LChat := nil;
  LConnection := TIntelligenceConnection.Create(nil);
  try
    LServer := TLocalServer.Create(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        LServer.ReplyHeaders.Add('retry-after=30');
        AStatus := 429;
        Result := BUSY;
      end);
    LConnection.Provider := 'Ollama';
    LConnection.Params.Values['Endpoint'] := LServer.URL;
    LChat := TIntelligenceChat.Create(nil);
    LChat.Connection := LConnection;
    LChat.Model := 'm';
    LChat.Send('go');
    LWatch := TStopwatch.StartNew;
    while (LServer.CountOf('POST') = 0) and (LWatch.ElapsedMilliseconds < 10000) do
      Sleep(10);
    Assert.AreEqual(1, LServer.CountOf('POST'), 'never sent');
    Sleep(200); // into the wait
    LWatch := TStopwatch.StartNew;
    FreeAndNil(LChat);
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 5000,
      Format('took %d ms', [LWatch.ElapsedMilliseconds]));
  finally
    LChat.Free;
    LConnection.Free;
    LServer.Free;
  end;
end;

procedure TRetryTests.An_Unreadable_Reply_Is_An_Error;
var
  LServer: TLocalServer;
  LLLM: TBaseLLM;
  LMessages: TObjectList<TChatMessage>;
  LMessage: TChatMessage;
  LProvider, LReply, LGot: string;
  LSettings: TChatSettings;
  LStream: Boolean;
begin
  // Such as the sign-in page of a hotel, which comes with status 200
  LMessages := TObjectList<TChatMessage>.Create;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := LReply;
    end);
  try
    LMessage := TChatMessage.Create;
    LMessage.Role := 'user';
    LMessage.Content := 'go';
    LMessages.Add(LMessage);
    LSettings.model := 'm';
    for LProvider in PROVIDERS do
      for LReply in TArray<string>.Create('<html>Please sign in</html>', '[1]') do
      for LStream := False to True do
      begin
        LLLM := CreateLLM(LProvider, LServer.URL);
        try
          try
            if LStream then
              LGot := 'answer: ' + LLLM.ChatCompletionStream(LSettings, LMessages, nil).Content
            else
              LGot := 'answer: ' + LLLM.ChatCompletion(LSettings, LMessages).Content;
          except
            on E: ELLMException do
              LGot := E.Message;
            on E: Exception do
              LGot := E.ClassName + ' ' + E.Message;
          end;
          // The Responses providers have a message of their own without streaming
          if LStream or not LProvider.EndsWith('Responses') then
            Assert.AreEqual('The reply could not be read: ' + LReply, LGot, LProvider)
          else
            Assert.AreEqual('Unexpected response body from Responses API', LGot, LProvider);
        finally
          LLLM.Free;
        end;
      end;
  finally
    LServer.Free;
    LMessages.Free;
  end;
end;

type
  TErrorCounter = class
    Count: Integer;
    procedure Note(Sender: TObject; AException: Exception);
  end;

procedure TErrorCounter.Note(Sender: TObject; AException: Exception);
begin
  Inc(Count);
end;

procedure TRetryTests.Ask_Gives_No_Old_Answer;
var
  LServer: TLocalServer;
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LErrors: TErrorCounter;
  LFail: Boolean;
begin
  LFail := False;
  LErrors := TErrorCounter.Create;
  LConnection := TIntelligenceConnection.Create(nil);
  LChat := TIntelligenceChat.Create(nil);
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := CHAT;
      if LFail then
      begin
        AStatus := 400;
        Result := BUSY;
      end;
    end);
  try
    LConnection.Provider := 'Ollama';
    LConnection.Params.Values['Endpoint'] := LServer.URL;
    LChat.Connection := LConnection;
    LChat.Model := 'm';
    LChat.OnError := LErrors.Note;
    Assert.AreEqual('hello', LChat.Ask('one'));
    LFail := True;
    Assert.AreEqual('', LChat.Ask('two'));
    Assert.AreEqual(1, LErrors.Count);
    Assert.AreEqual('hello', LChat.LastResponse.Content, 'the last one there was');
    LFail := False;
    Assert.AreEqual('hello', LChat.Ask('three'));
    LFail := True;
    LChat.OnError := nil;
    Assert.WillRaise(procedure begin LChat.Ask('four').Trim; end, EIntelligenceError);
  finally
    LChat.Free;
    LConnection.Free;
    LServer.Free;
    LErrors.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRetryTests);

end.
