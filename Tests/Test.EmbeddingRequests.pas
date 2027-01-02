unit Test.EmbeddingRequests;

// Embeddings and lists of models are tried again when the provider is busy,
// can be cancelled, and have a time limit, with every provider. Servers on this
// machine play the provider. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  DUnitX.TestFramework,
  uEmbeddings,
  uLLM,
  Test.LocalServer,
  Intelligence.Connection,
  Intelligence.Embeddings;

type
  TRequestTestBase = class
  private
    FServer: TLocalServer;
    FArrived, FRelease: TEvent;
    FConnection: TIntelligenceConnection;
    FEmbeddings: TIntelligenceEmbeddings;
    FCancelled, FErrors, FResults: Integer;
    FErrorClass, FErrorText, FLastContext: string;
    FVectors: TEmbeddings;
    FModels: TArray<string>;
    procedure NoteCancelled(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure NoteEmbeddings(Sender: TObject; const ATexts: TArray<string>; const AEmbeddings: TEmbeddings);
    procedure NoteModels(Sender: TObject; const AModels: TArray<string>);
    procedure Serve(const AResponder: TLocalResponder);
    procedure ServeSilence;
    procedure ServeBusy(const AWait: string);
    function CreateEmbedder(const AProvider: string): TEmbeddingService;
    function CreateLLM(const AProvider: string): TBaseLLM;
    // Connects the components to the server, as AProvider
    procedure Use(const AProvider: string);
    // Runs the events until ACount requests have ended. Returns how long it took.
    function Finish(ACount: Integer = 1): Int64;
    procedure Register(const AName, AProvider: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
  end;

  [TestFixture]
  TEmbeddingRequestTests = class(TRequestTestBase)
  private
    // 'ok', or the class name and message of the exception
    function Embed(AService: TEmbeddingService): string;
    procedure CancelOnLog(Sender: TObject; const AMessage: string);
  public
    [Test] procedure Every_Provider_Recovers;
    [Test] procedure Every_Provider_Gives_Up_And_Says_Why;
    [Test] procedure Every_Provider_Has_The_Time_Limit;
    [Test] procedure Every_Provider_Can_Be_Cancelled;
    [Test] procedure All_Requests_Are_Cancelled;
    [Test] procedure The_Component_Has_The_Settings;
    [Test] procedure Synchronous_Embed_Raises;
    [Test] procedure Vectors_That_Just_Arrived_Are_Dropped;
    [Test] procedure An_Unreadable_Reply_Is_An_Error;
    [Test] procedure It_Goes_On_Afterwards;
  end;

  [TestFixture]
  TModelListRequestTests = class(TRequestTestBase)
  private
    procedure NoteUnhandled(Sender: TObject);
  public
    [Test] procedure Every_Provider_Recovers;
    [Test] procedure Every_Provider_Reports_A_Failure;
    [Test] procedure Every_Provider_Has_The_Time_Limit;
    [Test] procedure Every_Provider_Can_Be_Cancelled;
    [Test] procedure GetModels_Has_The_Time_Limit;
    [Test] procedure The_Limit_Is_For_All_Pages_Together;
    [Test] procedure A_Part_Of_The_List_Is_Not_Kept;
    [Test] procedure A_New_List_Replaces_The_One_On_Its_Way;
    [Test] procedure Another_Provider_Stops_The_List;
    [Test] procedure Freeing_The_Connection_Stops_The_List;
    [Test] procedure A_Failure_Without_An_Event_Is_Raised;
    [Test] procedure The_Connection_Stays_As_It_Is;
    [Test] procedure Settings_From_OnBeforeConnect_Count;
  end;

implementation

uses
  System.Diagnostics,
  System.Generics.Collections,
  uAIRequest,
  uEmbeddings.OpenAI,
  uEmbeddings.Ollama,
  uEmbeddings.Microsoft.OpenAI,
  uLLM.Anthropic,
  uLLM.Azure,
  uLLM.Google.Gemini,
  uLLM.Bedrock,
  uLLM.Ollama,
  uLLM.Replicate,
  uLLM.Azure.Responses,
  Intelligence.Types,
  Intelligence.Providers;

const
  SOON = 3000; // ms. Nothing here ends by itself before 20 seconds
  EMBEDDERS: array[0..2] of string = ('OpenAI', 'Azure', 'Ollama');
  LISTERS: array[0..6] of string = ('Bedrock', 'Anthropic', 'Gemini', 'Ollama', 'Azure', 'AzureResponses', 'Replicate');
  TEST_PROVIDER = 'EmbeddingRequestTest';
  OTHER_PROVIDER = 'EmbeddingRequestTest2';
  BUSY = '{"error":{"message":"far too busy"}}';

// What the provider answers when all is well
function GoodReply(const ARequest: string): string;
begin
  if ARequest.Contains('/api/embed') then
    Result := '{"embeddings":[[1,0.5],[2,0.25]]}'
  else if ARequest.Contains('/embeddings') then
    Result := '{"data":[{"embedding":[1,0.5]},{"embedding":[2,0.25]}]}'
  else if ARequest.Contains('/collections/') then
    Result := '{"models":[{"name":"m1"},{"name":"m2"}]}'
  else if ARequest.Contains('/foundation-models') then
    Result := '{"modelSummaries":[{"modelId":"m1","inputModalities":["TEXT"],"inferenceTypesSupported":["ON_DEMAND"]}]}'
  else if ARequest.Contains('/inference-profiles') then
    Result := '{"inferenceProfileSummaries":[{"inferenceProfileId":"m2","models":[{"modelArn":"arn:aws:bedrock:x::foundation-model/m1"}]}]}'
  else if ARequest.Contains('/v1beta/') then
    Result := '{"models":[{"name":"m1"},{"name":"m2"}]}'
  else
    Result := '{"data":[{"id":"m1","created_at":"x"},{"id":"m2","created_at":"x"}]}';
end;

{ TRequestTestBase }

procedure TRequestTestBase.Setup;
begin
  FServer := nil;
  FArrived := TEvent.Create(nil, True, False, '');
  FRelease := TEvent.Create(nil, True, False, '');
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.OnModels := NoteModels;
  FConnection.OnModelsCancelled := NoteCancelled;
  FConnection.OnModelsError := NoteError;
  FEmbeddings := TIntelligenceEmbeddings.Create(nil);
  FEmbeddings.Connection := FConnection;
  FEmbeddings.Model := 'm';
  FEmbeddings.OnCancelled := NoteCancelled;
  FEmbeddings.OnError := NoteError;
  FEmbeddings.OnEmbeddings := NoteEmbeddings;
  FCancelled := 0;
  FErrors := 0;
  FResults := 0;
  FErrorClass := '';
  FErrorText := '';
  FLastContext := '';
  FVectors := nil;
  FModels := nil;
end;

procedure TRequestTestBase.TearDown;
begin
  FRelease.SetEvent;
  FreeAndNil(FEmbeddings);
  FreeAndNil(FConnection);
  FreeAndNil(FServer);
  FreeAndNil(FRelease);
  FreeAndNil(FArrived);
  TIntelligenceProviders.UnregisterProvider(TEST_PROVIDER);
  TIntelligenceProviders.UnregisterProvider(OTHER_PROVIDER);
end;

procedure TRequestTestBase.NoteCancelled(Sender: TObject);
begin
  Inc(FCancelled);
  if Sender = FEmbeddings then
    FLastContext := FLastContext + FEmbeddings.Context.ToString;
end;

procedure TRequestTestBase.NoteError(Sender: TObject; AException: Exception);
begin
  Inc(FErrors);
  FErrorClass := AException.ClassName;
  FErrorText := AException.Message;
end;

procedure TRequestTestBase.NoteEmbeddings(Sender: TObject; const ATexts: TArray<string>;
  const AEmbeddings: TEmbeddings);
begin
  Inc(FResults);
  FVectors := AEmbeddings;
end;

procedure TRequestTestBase.NoteModels(Sender: TObject; const AModels: TArray<string>);
begin
  Inc(FResults);
  FModels := AModels;
end;

procedure TRequestTestBase.Serve(const AResponder: TLocalResponder);
begin
  FRelease.SetEvent;
  FreeAndNil(FServer);
  FArrived.ResetEvent;
  FRelease.ResetEvent;
  FServer := TLocalServer.Create(AResponder);
end;

procedure TRequestTestBase.ServeSilence;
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

procedure TRequestTestBase.ServeBusy(const AWait: string);
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      FServer.ReplyHeaders.Values['retry-after-ms'] := AWait;
      AStatus := 503;
      Result := BUSY;
    end);
end;

function TRequestTestBase.CreateEmbedder(const AProvider: string): TEmbeddingService;
begin
  if AProvider = 'OpenAI' then
  begin
    Result := TEmbeddingsOpenAI.Create('k');
    TEmbeddingsOpenAI(Result).BaseURL := FServer.URL;
  end
  else if AProvider = 'Azure' then
    Result := TEmbeddingMicrosoftOpenAI.Create('k', FServer.URL)
  else
    Result := TEmbeddingsOllama.Create(FServer.URL);
end;

function TRequestTestBase.CreateLLM(const AProvider: string): TBaseLLM;
begin
  if AProvider = 'Anthropic' then
  begin
    Result := TAnthropic.Create('k');
    TAnthropic(Result).BaseURL := FServer.URL;
  end
  else if AProvider = 'Gemini' then
  begin
    Result := TGemini.Create('k');
    TGemini(Result).BaseURL := FServer.URL;
  end
  else if AProvider = 'Bedrock' then
  begin
    Result := TBedrock.Create('k');
    TBedrock(Result).ControlURL := FServer.URL;
  end
  else if AProvider = 'Azure' then
    Result := TMicrosoftOpenAI.Create('k', FServer.URL, 'd')
  else if AProvider = 'AzureResponses' then
    Result := TAzureResponses.Create('k', FServer.URL, 'd')
  else if AProvider = 'Replicate' then
    Result := TReplicateLLM.Create('k', FServer.URL)
  else
    Result := TOllama.Create(FServer.URL);
end;

procedure TRequestTestBase.Register(const AName, AProvider: string);
var
  LInfo: TIntelligenceProviderInfo;
  LProvider: string;
begin
  LProvider := AProvider;
  TIntelligenceProviders.UnregisterProvider(AName);
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := AName;
  LInfo.Capabilities := [icChat, icEmbeddings];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := CreateLLM(LProvider);
    end;
  LInfo.EmbeddingFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TEmbeddingService
    begin
      Result := CreateEmbedder(LProvider);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);
end;

procedure TRequestTestBase.Use(const AProvider: string);
begin
  FConnection.Close;
  Register(TEST_PROVIDER, AProvider);
  FConnection.Provider := TEST_PROVIDER;
  FCancelled := 0;
  FErrors := 0;
  FResults := 0;
end;

function TRequestTestBase.Finish(ACount: Integer): Int64;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while (FCancelled + FErrors + FResults < ACount) and (LWatch.ElapsedMilliseconds < 15000) do
    CheckSynchronize(5);
  Result := LWatch.ElapsedMilliseconds;
  CheckSynchronize(50); // would show one too many
  Assert.AreEqual(ACount, FCancelled + FErrors + FResults, 'requests that ended');
end;

{ TEmbeddingRequestTests }

function TEmbeddingRequestTests.Embed(AService: TEmbeddingService): string;
var
  LVectors: TEmbeddings;
begin
  try
    LVectors := AService.Embeddings(['a', 'b']);
    Result := 'wrong vectors';
    if (Length(LVectors) = 2) and (Length(LVectors[1]) = 2) and
      (LVectors[0][1] = 0.5) and (LVectors[1][0] = 2) then
      Result := 'ok';
  except
    on E: Exception do
      Result := E.ClassName + ' ' + E.Message;
  end;
end;

procedure TEmbeddingRequestTests.CancelOnLog(Sender: TObject; const AMessage: string);
begin
  FEmbeddings.Cancel;
end;

procedure TEmbeddingRequestTests.Every_Provider_Recovers;
var
  LProvider: string;
  LCount: Integer;
  LService: TEmbeddingService;
begin
  for LProvider in EMBEDDERS do
  begin
    LCount := 0;
    Serve(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Inc(LCount);
        if LCount > 2 then
          Exit(GoodReply(ARequest));
        FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
        AStatus := 503;
        Result := BUSY;
      end);
    LService := CreateEmbedder(LProvider);
    try
      Assert.AreEqual('ok', Embed(LService), LProvider);
      Assert.AreEqual(3, FServer.CountOf('POST'), LProvider);
      Assert.AreEqual(FServer.Body(0), FServer.Body(2), LProvider);
      Assert.Contains(FServer.Body(2), '"input":["a","b"]', LProvider);
    finally
      LService.Free;
    end;
  end;
end;

procedure TEmbeddingRequestTests.Every_Provider_Gives_Up_And_Says_Why;
var
  LProvider, LResult: string;
  LService: TEmbeddingService;
begin
  for LProvider in EMBEDDERS do
  begin
    ServeBusy('1');
    LService := CreateEmbedder(LProvider);
    try
      LService.MaxRetries := 1;
      LResult := Embed(LService);
      Assert.Contains(LResult, '503', LProvider);
      Assert.Contains(LResult, 'far too busy', LProvider);
      Assert.AreEqual(2, FServer.CountOf('POST'), LProvider);
    finally
      LService.Free;
    end;
  end;
end;

procedure TEmbeddingRequestTests.Every_Provider_Has_The_Time_Limit;
var
  LProvider: string;
  LService: TEmbeddingService;
  LWatch: TStopwatch;
begin
  for LProvider in EMBEDDERS do
  begin
    ServeSilence;
    LService := CreateEmbedder(LProvider);
    try
      LService.TimeLimit := 1;
      LWatch := TStopwatch.StartNew;
      Assert.StartsWith('ELLMTimeLimit', Embed(LService), LProvider);
      Assert.IsTrue((LWatch.ElapsedMilliseconds > 800) and (LWatch.ElapsedMilliseconds < 1000 + SOON),
        Format('%s took %d ms', [LProvider, LWatch.ElapsedMilliseconds]));
    finally
      LService.Free;
    end;
  end;
end;

procedure TEmbeddingRequestTests.Every_Provider_Can_Be_Cancelled;
var
  LProvider: string;
  LTime: Int64;
begin
  for LProvider in EMBEDDERS do
  begin
    ServeSilence;
    Use(LProvider);
    FEmbeddings.Embed('a');
    Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000), LProvider);
    FEmbeddings.Cancel;
    LTime := Finish;
    Assert.IsTrue(LTime < SOON, Format('%s took %d ms', [LProvider, LTime]));
    Assert.AreEqual(1, FCancelled, LProvider);
    Assert.IsFalse(FEmbeddings.Busy, LProvider);
  end;
end;

procedure TEmbeddingRequestTests.All_Requests_Are_Cancelled;
begin
  ServeSilence;
  Use('OpenAI');
  FEmbeddings.Embed('a', 'x');
  FEmbeddings.Embed('b', 'x');
  FEmbeddings.Embed('c', 'x');
  FEmbeddings.Cancel;
  Assert.IsTrue(Finish(3) < SOON);
  Assert.AreEqual(3, FCancelled);
  Assert.AreEqual('xxx', FLastContext);
end;

procedure TEmbeddingRequestTests.The_Component_Has_The_Settings;
begin
  ServeBusy('1');
  Use('OpenAI');
  FConnection.MaxRetries := 1;
  FEmbeddings.Embed('a');
  Finish;
  Assert.AreEqual(1, FErrors);
  Assert.AreEqual(2, FServer.CountOf('POST'));

  ServeSilence;
  FConnection.TimeLimit := 1;
  FEmbeddings.Embed('a');
  Finish(2);
  Assert.AreEqual('ELLMTimeLimit', FErrorClass);
  Assert.WillRaise(
    procedure
    begin
      FEmbeddings.EmbedSync(['a']);
    end, ELLMTimeLimit);
end;

procedure TEmbeddingRequestTests.Synchronous_Embed_Raises;
begin
  ServeBusy('20000');
  Use('OpenAI');
  FConnection.OnLog := CancelOnLog;
  FEmbeddings.Asynchronous := False;
  Assert.WillRaise(
    procedure
    begin
      FEmbeddings.Embed('a');
    end, EIntelligenceCancelled);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(0, FErrors + FResults);
end;

procedure TEmbeddingRequestTests.Vectors_That_Just_Arrived_Are_Dropped;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply(ARequest);
    end);
  Use('OpenAI');
  FEmbeddings.Embed('a');
  Sleep(500); // ready, but the event has not been delivered
  FEmbeddings.Cancel;
  Finish;
  Assert.AreEqual(1, FCancelled);
end;

procedure TEmbeddingRequestTests.An_Unreadable_Reply_Is_An_Error;
var
  LReply, LResult: string;
  LService: TEmbeddingService;
begin
  for LReply in TArray<string>.Create('<html>Sign in</html>', '', '[]', '{"error":"no such model"}') do
  begin
    Serve(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Result := LReply;
      end);
    LService := CreateEmbedder('Ollama');
    try
      LResult := Embed(LService);
      Assert.Contains(LResult, 'has no embeddings', LReply);
      if LReply.Contains('model') then
        Assert.Contains(LResult, 'no such model');
    finally
      LService.Free;
    end;
  end;
end;

procedure TEmbeddingRequestTests.It_Goes_On_Afterwards;
begin
  FEmbeddings.Cancel; // nothing to cancel
  ServeSilence;
  Use('OpenAI');
  FEmbeddings.Embed('a');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FEmbeddings.Cancel;
  Finish;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply(ARequest);
    end);
  FEmbeddings.Embed(['a', 'b']);
  Finish(2);
  Assert.AreEqual(1, FResults);
  Assert.AreEqual(2, Integer(Length(FVectors)));
end;

{ TModelListRequestTests }

procedure TModelListRequestTests.NoteUnhandled(Sender: TObject);
begin
  NoteError(Sender, ExceptObject as Exception);
end;

procedure TModelListRequestTests.Every_Provider_Recovers;
var
  LProvider: string;
  LCount, LExpected: Integer;
begin
  for LProvider in LISTERS do
  begin
    LCount := 0;
    Serve(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Inc(LCount);
        if LCount > 1 then
          Exit(GoodReply(ARequest));
        FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
        AStatus := 503;
        Result := BUSY;
      end);
    Use(LProvider);
    FConnection.ListModels;
    Finish;
    Assert.AreEqual(1, FResults, LProvider + ' ' + FErrorText);
    Assert.AreEqual('m1,m2', string.Join(',', FModels), LProvider);
    LExpected := 2;
    if LProvider = 'Bedrock' then
      LExpected := 3; // has two lists
    Assert.AreEqual(LExpected, FServer.CountOf('GET'), LProvider);
  end;
end;

procedure TModelListRequestTests.Every_Provider_Reports_A_Failure;
var
  LProvider: string;
begin
  for LProvider in LISTERS do
  begin
    ServeBusy('1');
    Use(LProvider);
    FConnection.MaxRetries := 2; // also for the class that AzureResponses asks
    FConnection.ListModels;
    Finish;
    Assert.AreEqual(1, FErrors, LProvider);
    Assert.AreNotEqual('', FErrorText, LProvider);
    Assert.AreEqual(3, FServer.CountOf('GET'), LProvider);
  end;
end;

procedure TModelListRequestTests.Every_Provider_Has_The_Time_Limit;
var
  LProvider: string;
  LTime: Int64;
begin
  FConnection.TimeLimit := 1;
  for LProvider in LISTERS do
  begin
    ServeSilence;
    Use(LProvider);
    FConnection.ListModels;
    LTime := Finish;
    Assert.AreEqual('ELLMTimeLimit', FErrorClass, LProvider);
    Assert.IsTrue(LTime < 1000 + SOON, Format('%s took %d ms', [LProvider, LTime]));
  end;
end;

procedure TModelListRequestTests.Every_Provider_Can_Be_Cancelled;
var
  LProvider: string;
  LTime: Int64;
begin
  FConnection.CancelListModels; // nothing to cancel
  for LProvider in LISTERS do
  begin
    ServeSilence;
    Use(LProvider);
    FConnection.ListModels;
    Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000), LProvider);
    FConnection.CancelListModels;
    LTime := Finish;
    Assert.IsTrue(LTime < SOON, Format('%s took %d ms', [LProvider, LTime]));
    Assert.AreEqual(1, FCancelled, LProvider);
  end;
end;

procedure TModelListRequestTests.GetModels_Has_The_Time_Limit;
var
  LList: TStringList;
begin
  ServeSilence;
  Use('Ollama');
  FConnection.TimeLimit := 1;
  LList := TStringList.Create;
  try
    Assert.WillRaise(
      procedure
      begin
        FConnection.GetModels(LList);
      end, ELLMTimeLimit);
  finally
    LList.Free;
  end;
end;

procedure TModelListRequestTests.The_Limit_Is_For_All_Pages_Together;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Sleep(400);
      Result := '{"data":[{"id":"m","created_at":"x"}],"has_more":true,"last_id":"m"}';
    end);
  Use('Anthropic');
  FConnection.TimeLimit := 1;
  FConnection.ListModels;
  Assert.IsTrue(Finish < 1000 + SOON);
  Assert.AreEqual('ELLMTimeLimit', FErrorClass);
end;

procedure TModelListRequestTests.A_Part_Of_The_List_Is_Not_Kept;
var
  LProvider: string;
  LCount: Integer;
  LLLM: TBaseLLM;
begin
  for LProvider in TArray<string>.Create('Anthropic', 'Gemini') do
  begin
    LCount := 0;
    Serve(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Inc(LCount);
        case LCount of
          1: Result := '{"data":[{"id":"m1","created_at":"x"}],"has_more":true,"last_id":"m1",' +
            '"models":[{"name":"m1"}],"nextPageToken":"p2"}';
          2:
            begin
              AStatus := 400;
              Result := BUSY;
            end;
        else
          Result := GoodReply(ARequest);
        end;
      end);
    LLLM := CreateLLM(LProvider);
    try
      Assert.WillRaiseAny(
        procedure
        begin
          LLLM.ModelInfo;
        end, LProvider);
      Assert.AreEqual(2, Integer(LLLM.ModelInfo.Count), LProvider);
      Assert.AreEqual(3, FServer.CountOf('GET'), LProvider);
    finally
      LLLM.Free;
    end;
  end;
end;

procedure TModelListRequestTests.A_New_List_Replaces_The_One_On_Its_Way;
var
  LSilent: TLocalServer;
begin
  ServeSilence;
  Use('Ollama');
  FConnection.ListModels;
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  // A second server, as one answers a single request at a time
  LSilent := FServer;
  try
    FServer := TLocalServer.Create(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        Result := GoodReply(ARequest);
      end);
    FConnection.ListModels;
    Assert.IsTrue(Finish(2) < SOON);
    Assert.AreEqual(1, FCancelled);
    Assert.AreEqual(1, FResults);
    Assert.AreEqual('m1,m2', string.Join(',', FModels));
  finally
    FRelease.SetEvent;
    LSilent.Free;
  end;
end;

procedure TModelListRequestTests.Another_Provider_Stops_The_List;
begin
  ServeSilence;
  Use('Ollama');
  Register(OTHER_PROVIDER, 'Azure');
  FConnection.ListModels;
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FConnection.Provider := OTHER_PROVIDER;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, FCancelled);
end;

procedure TModelListRequestTests.Freeing_The_Connection_Stops_The_List;
var
  LWatch: TStopwatch;
begin
  ServeSilence;
  Use('Ollama');
  FConnection.ListModels;
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  LWatch := TStopwatch.StartNew;
  FreeAndNil(FConnection);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < SOON);
  CheckSynchronize(50);
  Assert.AreEqual(0, FCancelled + FErrors + FResults);
end;

procedure TModelListRequestTests.A_Failure_Without_An_Event_Is_Raised;
var
  LOld: procedure(Sender: TObject) of object;
  LWatch: TStopwatch;
begin
  ServeBusy('1');
  Use('Ollama');
  FConnection.MaxRetries := 0;
  FConnection.OnModelsError := nil;
  LOld := ApplicationHandleException; // which would show a box
  ApplicationHandleException := NoteUnhandled;
  try
    FConnection.ListModels;
    LWatch := TStopwatch.StartNew;
    while (FErrors = 0) and (LWatch.ElapsedMilliseconds < 5000) do
      CheckSynchronize(5);
  finally
    ApplicationHandleException := LOld;
  end;
  Assert.AreEqual(1, FErrors);
  Assert.AreEqual('EIntelligenceError', FErrorClass);
  Assert.Contains(FErrorText, 'far too busy');
end;

procedure TModelListRequestTests.The_Connection_Stays_As_It_Is;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply(ARequest);
    end);
  Use('Ollama');
  FConnection.ListModels;
  Finish;
  Assert.IsFalse(FConnection.Connected);
  FConnection.ListModels; // not from memory
  Finish(2);
  Assert.AreEqual(2, FServer.CountOf('GET'));
end;

type
  TSettingsHandler = class
    procedure BeforeConnect(Sender: TObject);
  end;

procedure TSettingsHandler.BeforeConnect(Sender: TObject);
begin
  TIntelligenceConnection(Sender).MaxRetries := 7;
  TIntelligenceConnection(Sender).TimeLimit := 8;
end;

procedure TModelListRequestTests.Settings_From_OnBeforeConnect_Count;
var
  LHandler: TSettingsHandler;
begin
  ServeBusy('1');
  Use('Ollama');
  LHandler := TSettingsHandler.Create;
  try
    FConnection.OnBeforeConnect := LHandler.BeforeConnect;
    FConnection.Open;
    Assert.AreEqual(7, FConnection.LLM.MaxRetries);
    Assert.AreEqual(8, FConnection.LLM.TimeLimit);
  finally
    LHandler.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TEmbeddingRequestTests);
  TDUnitX.RegisterTestFixture(TModelListRequestTests);

end.
