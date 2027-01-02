unit Test.Cancel;

// A chat request can be cancelled, and has a time limit, with every provider.
// Servers on this machine play one that never answers, or only slowly. No
// network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.Diagnostics,
  DUnitX.TestFramework,
  IdContext,
  IdTCPServer,
  uLLM,
  Test.LocalServer,
  Intelligence.Connection,
  Intelligence.Chat;

type
  // Starts a streamed reply and sends a piece of it every 100 ms, for ever
  TDripServer = class
  private
    FServer: TIdTCPServer;
    FStop: TEvent;
    procedure Serve(AContext: TIdContext);
  public
    constructor Create;
    destructor Destroy; override;
    function URL: string;
  end;

  [TestFixture]
  TCancelTests = class
  private
    FServer: TLocalServer;
    FArrived, FRelease: TEvent;
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    FCancelled, FErrors, FResponses, FChunks: Integer;
    FErrorClass: TClass;
    FBusyInCancelled: Boolean;
    FCancelAtChunk: Integer;
    procedure ResolveKey(Sender: TObject; const AKeyName: string; var AApiKey: string);
    procedure NoteCancelled(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure NoteResponse(Sender: TObject; const AResponse: TChatResponse);
    procedure NoteChunk(Sender: TObject; const AChunk: string; ADone: Boolean);
    procedure Serve(const AResponder: TLocalResponder);
    procedure ServeSilence;
    procedure Use(const AProvider, AURL: string);
    procedure ResetNotes;
    // Runs the events until the request is over. Returns how long it took.
    function Finish: Int64;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Every_Provider_Can_Be_Cancelled;
    [Test] procedure Every_Provider_Has_The_Time_Limit;
    [Test] procedure An_Upload_Can_Be_Cancelled;
    [Test] procedure A_Stream_Stops_Half_Way;
    [Test] procedure A_Slow_Stream_Runs_Out_Of_Time;
    [Test] procedure The_Wait_For_A_Retry_Stops;
    [Test] procedure No_More_Functions_Are_Called;
    [Test] procedure The_Limit_Covers_All_Rounds;
    [Test] procedure Cancelling_At_Any_Moment_Works;
    [Test] procedure A_Reply_That_Just_Arrived_Is_Dropped;
    [Test] procedure Ask_Raises;
    [Test] procedure The_Chat_Goes_On_Afterwards;
    [Test] procedure Freeing_The_Chat_Does_Not_Wait;
    [Test] procedure Cancel_Without_A_Request_Does_Nothing;
    [Test] procedure The_Limit_Is_Kept;
  end;

implementation

uses
  System.JSON,
  IdGlobal,
  uLLM.Anthropic,
  uLLM.Bedrock,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses,
  Intelligence.Types;

const
  SOON = 3000; // ms. Nothing here ends by itself before 20 seconds
  CHAT = '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"stop",' +
    '"message":{"role":"assistant","content":"hello"}}],' +
    '"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}';
  CALL = '{"id":"%s","type":"function","function":{"name":"ping","arguments":"{}"}}';
  CALLS = '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"tool_calls",' +
    '"message":{"role":"assistant","content":null,"tool_calls":[%s]}}],' +
    '"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}';
  PROVIDERS: array[0..4] of string = ('Bedrock', 'Ollama', 'Anthropic', 'Gemini', 'OpenAIResponses');

{ TDripServer }

constructor TDripServer.Create;
begin
  inherited;
  FStop := TEvent.Create(nil, True, False, '');
  FServer := TIdTCPServer.Create(nil);
  FServer.OnExecute := Serve;
  with FServer.Bindings.Add do
  begin
    IP := '127.0.0.1';
    Port := 0;
  end;
  FServer.Active := True;
end;

destructor TDripServer.Destroy;
begin
  FStop.SetEvent;
  FServer.Active := False;
  FServer.Free;
  FStop.Free;
  inherited;
end;

function TDripServer.URL: string;
begin
  Result := 'http://127.0.0.1:' + FServer.Bindings[0].Port.ToString;
end;

procedure TDripServer.Serve(AContext: TIdContext);
var
  LLine: string;
  LLength: Integer;
begin
  LLength := 0;
  repeat
    LLine := AContext.Connection.IOHandler.ReadLn;
    if LLine.ToLower.StartsWith('content-length:') then
      LLength := LLine.Substring(15).Trim.ToInteger;
  until LLine = '';
  AContext.Connection.IOHandler.ReadString(LLength);
  AContext.Connection.IOHandler.Write('HTTP/1.1 200 OK'#13#10'Content-Type: text/event-stream'#13#10 +
    'Connection: close'#13#10#13#10);
  repeat
    AContext.Connection.IOHandler.Write(
      'data: {"id":"a","model":"m","choices":[{"index":0,"delta":{"content":"x"}}]}'#10#10);
  until FStop.WaitFor(100) = wrSignaled;
  AContext.Connection.Disconnect;
end;

{ TCancelTests }

procedure TCancelTests.Setup;
begin
  FServer := nil;
  FArrived := TEvent.Create(nil, True, False, '');
  FRelease := TEvent.Create(nil, True, False, '');
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.OnResolveApiKey := ResolveKey;
  FChat := TIntelligenceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.Model := 'm';
  FChat.OnCancelled := NoteCancelled;
  FChat.OnError := NoteError;
  FChat.OnResponse := NoteResponse;
  FChat.OnChunk := NoteChunk;
  ResetNotes;
end;

procedure TCancelTests.TearDown;
begin
  FRelease.SetEvent;
  FreeAndNil(FChat);
  FreeAndNil(FConnection);
  FreeAndNil(FServer);
  FreeAndNil(FRelease);
  FreeAndNil(FArrived);
end;

procedure TCancelTests.ResetNotes;
begin
  FCancelled := 0;
  FErrors := 0;
  FResponses := 0;
  FChunks := 0;
  FErrorClass := nil;
  FBusyInCancelled := False;
  FCancelAtChunk := 0;
end;

procedure TCancelTests.ResolveKey(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := 'k';
end;

procedure TCancelTests.NoteCancelled(Sender: TObject);
begin
  Inc(FCancelled);
  FBusyInCancelled := FChat.Busy;
end;

procedure TCancelTests.NoteError(Sender: TObject; AException: Exception);
begin
  Inc(FErrors);
  FErrorClass := AException.ClassType;
end;

procedure TCancelTests.NoteResponse(Sender: TObject; const AResponse: TChatResponse);
begin
  Inc(FResponses);
end;

procedure TCancelTests.NoteChunk(Sender: TObject; const AChunk: string; ADone: Boolean);
begin
  Inc(FChunks);
  if FChunks = FCancelAtChunk then
    FChat.Cancel;
end;

procedure TCancelTests.Serve(const AResponder: TLocalResponder);
begin
  FRelease.SetEvent;
  FreeAndNil(FServer);
  FArrived.ResetEvent;
  FRelease.ResetEvent;
  FServer := TLocalServer.Create(AResponder);
end;

procedure TCancelTests.ServeSilence;
var
  LArrived, LRelease: TEvent;
begin
  LArrived := FArrived;
  LRelease := FRelease;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      LArrived.SetEvent;
      LRelease.WaitFor(20000);
      Result := '{}';
    end);
end;

procedure TCancelTests.Use(const AProvider, AURL: string);
begin
  FConnection.Close;
  FConnection.Provider := AProvider;
  if AProvider = 'Ollama' then
    FConnection.Params.Values['Endpoint'] := AURL;
  if AProvider = 'Bedrock' then
    FConnection.Params.Values['Region'] := 'us-east-1'; // not from the real key store
  FConnection.Open;
  if FConnection.LLM is TAnthropic then
    TAnthropic(FConnection.LLM).BaseURL := AURL
  else if FConnection.LLM is TGemini then
    TGemini(FConnection.LLM).BaseURL := AURL
  else if FConnection.LLM is TBedrock then
    TBedrock(FConnection.LLM).BaseURL := AURL
  else if FConnection.LLM is TOpenAIResponses then
    TOpenAIResponses(FConnection.LLM).BaseURL := AURL;
end;

function TCancelTests.Finish: Int64;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while FChat.Busy and (LWatch.ElapsedMilliseconds < 15000) do
    CheckSynchronize(5);
  Result := LWatch.ElapsedMilliseconds;
  CheckSynchronize;
  Assert.IsFalse(FChat.Busy, 'never ended');
end;

procedure TCancelTests.Every_Provider_Can_Be_Cancelled;
var
  LProvider, LWhat: string;
  LStream: Boolean;
  LTime: Int64;
begin
  for LProvider in PROVIDERS do
    for LStream := False to True do
    begin
      LWhat := LProvider + ' stream ' + BoolToStr(LStream, True);
      ResetNotes;
      ServeSilence;
      Use(LProvider, FServer.URL);
      FChat.Streaming := LStream;
      FChat.Send('go');
      Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000), LWhat);
      FChat.Cancel;
      LTime := Finish;
      Assert.IsTrue(LTime < SOON, Format('%s took %d ms', [LWhat, LTime]));
      Assert.AreEqual(1, FCancelled, LWhat);
      Assert.IsFalse(FBusyInCancelled, LWhat);
      Assert.AreEqual(0, FErrors + FResponses + FChunks, LWhat);
      Assert.AreEqual(0, Integer(FChat.History.Count), LWhat);
    end;
end;

procedure TCancelTests.Every_Provider_Has_The_Time_Limit;
var
  LProvider, LWhat: string;
  LStream: Boolean;
  LTime: Int64;
begin
  FConnection.TimeLimit := 1;
  for LProvider in PROVIDERS do
    for LStream := False to True do
    begin
      LWhat := LProvider + ' stream ' + BoolToStr(LStream, True);
      ResetNotes;
      ServeSilence;
      Use(LProvider, FServer.URL);
      FChat.Streaming := LStream;
      FChat.Send('go');
      LTime := Finish;
      Assert.IsTrue((LTime > 800) and (LTime < 1000 + SOON), Format('%s took %d ms', [LWhat, LTime]));
      Assert.AreEqual(1, FErrors, LWhat);
      Assert.AreEqual('ELLMTimeLimit', FErrorClass.ClassName, LWhat);
      Assert.AreEqual(0, FCancelled + FResponses, LWhat);
    end;
end;

procedure TCancelTests.An_Upload_Can_Be_Cancelled;
var
  LFile: TStringStream;
begin
  ServeSilence;
  Use('XAIResponses', FServer.URL);
  LFile := TStringStream.Create('%PDF-1.4 x');
  try
    FChat.AddUserDocument(LFile, 'a.pdf');
  finally
    LFile.Free;
  end;
  FChat.Send('go');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FChat.Cancel;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, FCancelled);
  FRelease.SetEvent;
  Assert.AreEqual(1, FServer.CountOf('POST'));
  Assert.Contains(FServer.Request(0), 'files');
end;

procedure TCancelTests.A_Stream_Stops_Half_Way;
var
  LDrip: TDripServer;
begin
  LDrip := TDripServer.Create;
  try
    Use('Ollama', LDrip.URL);
    FChat.Streaming := True;
    FCancelAtChunk := 3;
    FChat.Send('go');
    Assert.IsTrue(Finish < SOON);
    Assert.AreEqual(3, FChunks, 'nothing comes after Cancel');
    Assert.AreEqual(1, FCancelled);
    Assert.AreEqual(0, FErrors + FResponses);
    FConnection.Close;
  finally
    LDrip.Free;
  end;
end;

procedure TCancelTests.A_Slow_Stream_Runs_Out_Of_Time;
var
  LDrip: TDripServer;
  LTime: Int64;
begin
  // The server is never silent for long, so its own limit does not help
  LDrip := TDripServer.Create;
  try
    FConnection.TimeLimit := 1;
    Use('Ollama', LDrip.URL);
    FChat.Streaming := True;
    FChat.Send('go');
    LTime := Finish;
    Assert.IsTrue((LTime < 1000 + SOON) and (FChunks > 1), Format('%d ms, %d chunks', [LTime, FChunks]));
    Assert.AreEqual('ELLMTimeLimit', FErrorClass.ClassName);
    FConnection.Close;
  finally
    LDrip.Free;
  end;
end;

procedure TCancelTests.The_Wait_For_A_Retry_Stops;
var
  LWatch: TStopwatch;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      FServer.ReplyHeaders.Add('retry-after=10');
      AStatus := 429;
      Result := '{"error":{"message":"busy"}}';
    end);
  Use('Ollama', FServer.URL);
  FChat.Send('go');
  LWatch := TStopwatch.StartNew;
  while (FServer.CountOf('POST') = 0) and (LWatch.ElapsedMilliseconds < 5000) do
    Sleep(5);
  Sleep(200); // into the wait
  FChat.Cancel;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(1, FServer.CountOf('POST'));

  // No point in waiting for longer than there is time
  FConnection.TimeLimit := 5;
  FChat.Send('go');
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, FErrors);
  Assert.AreNotEqual('ELLMTimeLimit', FErrorClass.ClassName, 'the provider''s own error says more');
end;

procedure TCancelTests.No_More_Functions_Are_Called;
var
  LRan: Integer;
  LChat: TIntelligenceChat;
begin
  LRan := 0;
  LChat := FChat;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := Format(CALLS, [Format(CALL, ['c1']) + ',' + Format(CALL, ['c2'])]);
    end);
  Use('Ollama', FServer.URL);
  FChat.RegisterFunction('ping', 'x', '{"type":"object","properties":{}}',
    function(const AArgs: TJSONObject): string
    begin
      Inc(LRan);
      TThread.Synchronize(nil,
        procedure
        begin
          LChat.Cancel;
        end);
      Result := 'pong';
    end);
  FChat.Send('go');
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, LRan);
  Assert.AreEqual(1, FServer.CountOf('POST'));
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(1, FChat.TotalUsage.Requests, 'the round before it was paid for');
end;

procedure TCancelTests.The_Limit_Covers_All_Rounds;
var
  LRounds: Integer;
begin
  LRounds := 0;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Sleep(400);
      Result := Format(CALLS, [Format(CALL, ['c1'])]);
    end);
  FConnection.TimeLimit := 1;
  Use('Ollama', FServer.URL);
  FChat.RegisterFunction('ping', 'x', '{"type":"object","properties":{}}',
    function(const AArgs: TJSONObject): string
    begin
      Inc(LRounds);
      Result := 'pong';
    end);
  FChat.Send('go');
  Assert.IsTrue(Finish < 1000 + SOON);
  Assert.AreEqual('ELLMTimeLimit', FErrorClass.ClassName);
  Assert.IsTrue((LRounds > 0) and (LRounds < 4), LRounds.ToString);
end;

procedure TCancelTests.Cancelling_At_Any_Moment_Works;
var
  I: Integer;
begin
  // Delphi drops a cancel that comes just before the request starts
  ServeSilence;
  Use('Ollama', FServer.URL);
  for I := 0 to 39 do
  begin
    FChat.Streaming := Odd(I);
    FChat.Send('go');
    Sleep(I div 2);
    FChat.Cancel;
    Assert.IsTrue(Finish < SOON, 'try ' + I.ToString);
  end;
  Assert.AreEqual(40, FCancelled);
  Assert.AreEqual(0, FErrors + FResponses);
end;

procedure TCancelTests.A_Reply_That_Just_Arrived_Is_Dropped;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := CHAT;
    end);
  Use('Ollama', FServer.URL);
  FConnection.Prices.Add('m=1,1');
  FChat.Send('go');
  Sleep(1000); // it is in, but its events have not run
  FChat.Cancel;
  Finish;
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(0, FResponses);
  Assert.AreEqual(0, Integer(FChat.History.Count));
  Assert.AreEqual(1, FChat.TotalUsage.Requests, 'it still has to be paid for');
end;

procedure TCancelTests.Ask_Raises;
var
  LDrip: TDripServer;
begin
  LDrip := TDripServer.Create;
  try
    Use('Ollama', LDrip.URL);
    FChat.Streaming := True;
    FCancelAtChunk := 2;
    Assert.WillRaise(procedure begin FChat.Ask('go').Trim; end, EIntelligenceCancelled);
    Assert.AreEqual(2, FChunks);
    Assert.AreEqual(1, FCancelled);
    Assert.IsFalse(FChat.Busy);
    FConnection.Close;
  finally
    LDrip.Free;
  end;
end;

procedure TCancelTests.The_Chat_Goes_On_Afterwards;
var
  LCost: Double;
  LSlow: Boolean;
  LArrived, LRelease: TEvent;
begin
  LSlow := False;
  LArrived := FArrived;
  LRelease := FRelease;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if LSlow then
      begin
        LArrived.SetEvent;
        LRelease.WaitFor(20000);
      end;
      Result := CHAT;
    end);
  FConnection.Prices.Add('m=1,1');
  FConnection.TimeLimit := 60;
  Use('Ollama', FServer.URL);
  Assert.AreEqual('hello', FChat.Ask('first'));
  Assert.IsTrue(FChat.TryGetTotalCost(LCost));
  LSlow := True;
  FChat.Send('second');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FChat.Cancel;
  Finish;
  Assert.AreEqual(2, Integer(FChat.History.Count), 'only the first question and its answer');
  Assert.IsFalse(FChat.TryGetTotalCost(LCost), 'what the cancelled one cost is not known');
  LSlow := False;
  FRelease.SetEvent;
  Assert.AreEqual('hello', FChat.Ask('third'));
  Assert.Contains(FServer.Body(2), 'first');
  Assert.DoesNotContain(FServer.Body(2), 'second');
  Assert.AreEqual(1, FCancelled);
end;

procedure TCancelTests.Freeing_The_Chat_Does_Not_Wait;
var
  LWatch: TStopwatch;
begin
  ServeSilence;
  Use('Ollama', FServer.URL);
  FChat.Send('go');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  LWatch := TStopwatch.StartNew;
  FreeAndNil(FChat);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < SOON, LWatch.ElapsedMilliseconds.ToString);
  CheckSynchronize;
  Assert.AreEqual(0, FCancelled + FErrors + FResponses);
end;

procedure TCancelTests.Cancel_Without_A_Request_Does_Nothing;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := CHAT;
    end);
  Use('Ollama', FServer.URL);
  FChat.Cancel;
  Assert.AreEqual(0, FCancelled);
  Assert.AreEqual('hello', FChat.Ask('go'));
  FChat.Cancel;
  FChat.Send('go');
  Finish;
  Assert.AreEqual(2, FResponses);
  Assert.AreEqual(0, FCancelled);
end;

procedure TCancelTests.The_Limit_Is_Kept;
var
  LStream: TMemoryStream;
  LCopy: TIntelligenceConnection;
begin
  FConnection.Provider := 'Ollama';
  Assert.AreEqual(0, FConnection.TimeLimit);
  FConnection.TimeLimit := 90;
  FConnection.Open;
  Assert.AreEqual(90, FConnection.LLM.TimeLimit);
  FConnection.TimeLimit := 30; // while connected
  Assert.AreEqual(30, FConnection.LLM.TimeLimit);
  FConnection.Close;
  LCopy := nil;
  LStream := TMemoryStream.Create;
  try
    LStream.WriteComponent(FConnection);
    LStream.Position := 0;
    LCopy := TIntelligenceConnection.Create(nil);
    LStream.ReadComponent(LCopy);
    Assert.AreEqual(30, LCopy.TimeLimit);
  finally
    LCopy.Free;
    LStream.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TCancelTests);

end.
