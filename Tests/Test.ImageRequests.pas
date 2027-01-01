unit Test.ImageRequests;

// Image requests are tried again when the provider is busy, can be cancelled,
// and have a time limit, with every provider. Servers on this machine play the
// provider. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  DUnitX.TestFramework,
  uImageGeneration,
  uDALLe2.DTO,
  Test.LocalServer,
  Intelligence.Connection,
  Intelligence.Images;

type
  [TestFixture]
  TImageRequestTests = class
  private
    FServer: TLocalServer;
    FArrived, FRelease: TEvent;
    FConnection: TIntelligenceConnection;
    FImageGen: TIntelligenceImageGen;
    FCancelled, FErrors, FImages: Integer;
    FErrorClass: string;
    FContexts: string;
    FLog: string;
    procedure NoteCancelled(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure NoteImages(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass);
    procedure NoteLog(Sender: TObject; const AMessage: string);
    procedure CancelOnLog(Sender: TObject; const AMessage: string);
    procedure Serve(const AResponder: TLocalResponder);
    procedure ServeSilence;
    // Replicate, with a prediction that never finishes
    procedure ServeEndlessPrediction;
    function CreateGenerator(const AProvider: string): TBaseImageGeneration;
    // The class name and message of the exception, or 'ok' and the image
    function Outcome(AGenerator: TBaseImageGeneration): string;
    // Connects the component to the server, as AProvider
    procedure Use(const AProvider: string);
    // Runs the events until the requests are over. Returns how long it took.
    function Finish: Int64;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Every_Provider_Recovers;
    [Test] procedure Every_Provider_Gives_Up;
    [Test] procedure No_Credit_Fails_At_Once;
    [Test] procedure Every_Provider_Has_The_Time_Limit;
    [Test] procedure The_Limit_Covers_The_Retries;
    [Test] procedure Every_Provider_Can_Be_Cancelled;
    [Test] procedure Replicate_Stops_The_Model_After_Cancel;
    [Test] procedure Replicate_Stops_The_Model_At_The_Limit;
    [Test] procedure Replicate_Stops_The_Model_When_It_Gives_Up;
    [Test] procedure The_Component_Passes_The_Settings_On;
    [Test] procedure GenerateSync_Has_The_Time_Limit;
    [Test] procedure All_Requests_Are_Cancelled;
    [Test] procedure The_Wait_For_A_Retry_Stops;
    [Test] procedure Synchronous_Generate_Raises;
    [Test] procedure Images_That_Nobody_Gets_Are_Freed;
    [Test] procedure Freeing_The_Component_Does_Not_Wait;
    [Test] procedure It_Goes_On_Afterwards;
  end;

implementation

uses
  System.Diagnostics,
  System.Generics.Collections,
  uAIRequest,
  uImageGeneration.OpenAI,
  uImageGeneration.XAI,
  uImageGeneration.Gemini,
  uImageGeneration.Recraft,
  uImageGeneration.Replicate,
  Intelligence.Types,
  Intelligence.Providers;

const
  SOON = 3000; // ms. Nothing here ends by itself before 20 seconds
  PROVIDERS: array[0..4] of string = ('OpenAI', 'XAI', 'Gemini', 'Recraft', 'Replicate');
  TEST_PROVIDER = 'ImageRequestTest';

  BUSY = '{"error":{"message":"busy","type":"server_error"}}';
  NO_CREDIT = '{"error":{"message":"You exceeded your current quota","type":"insufficient_quota",' +
    '"code":"insufficient_quota"}}';
  LINKED = '{"created":1,"data":[{"url":"http://x/a.png"}]}';
  GEMINI = '{"status":"completed","steps":[{"type":"model_output","content":[' +
    '{"type":"image","mime_type":"image/png","data":"AAAA"}]}]}';
  MODELS = '{"models":[{"name":"m","latest_version":{"id":"v1"}}]}';
  PREDICTION = '{"id":"p1","version":"v1","input":{"prompt":"x"},"logs":"","status":"%s",' +
    '"output":%s,"error":null,"created_at":"2026-01-01T00:00:00Z","completed_at":"2026-01-01T00:00:01Z",' +
    '"metrics":{"predict_time":1},"urls":{"cancel":"c","get":"g"}}';

type
  TCountedImages = class(TGeneratedImagesClass)
  public
    class var Alive: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

  // Ready at once
  TQuickGenerator = class(TBaseImageGeneration)
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  public
    function Generate(const prompt: string; n: Integer; size: TDALLESize;
      const modelVersion: string): TGeneratedImagesClass; override;
  end;

constructor TCountedImages.Create;
begin
  inherited;
  TInterlocked.Increment(Alive);
end;

destructor TCountedImages.Destroy;
begin
  TInterlocked.Decrement(Alive);
  inherited;
end;

function TQuickGenerator.GetModelInfo: TObjectList<TImageModelInfo>;
begin
  Result := FModelInfo;
end;

function TQuickGenerator.Generate(const prompt: string; n: Integer; size: TDALLESize;
  const modelVersion: string): TGeneratedImagesClass;
begin
  Result := TCountedImages.Create;
end;

// What the provider answers when all is well
function GoodReply(const AProvider, ARequest: string; var AStatus: Integer): string;
begin
  if AProvider = 'Gemini' then
    Result := GEMINI
  else if AProvider <> 'Replicate' then
    Result := LINKED
  else if ARequest.Contains('/collections/') then
    Result := MODELS
  else if ARequest.StartsWith('POST') then
  begin
    AStatus := 201;
    Result := Format(PREDICTION, ['starting', 'null']);
  end
  else
    Result := Format(PREDICTION, ['succeeded', '["http://x/a.png"]']);
end;

{ TImageRequestTests }

procedure TImageRequestTests.Setup;
begin
  FServer := nil;
  FArrived := TEvent.Create(nil, True, False, '');
  FRelease := TEvent.Create(nil, True, False, '');
  FConnection := TIntelligenceConnection.Create(nil);
  FImageGen := TIntelligenceImageGen.Create(nil);
  FImageGen.Connection := FConnection;
  FImageGen.Model := 'm';
  FImageGen.OnCancelled := NoteCancelled;
  FImageGen.OnError := NoteError;
  FImageGen.OnImages := NoteImages;
  FCancelled := 0;
  FErrors := 0;
  FImages := 0;
  FErrorClass := '';
  FContexts := '';
  FLog := '';
end;

procedure TImageRequestTests.TearDown;
begin
  FRelease.SetEvent;
  FreeAndNil(FImageGen);
  FreeAndNil(FConnection);
  FreeAndNil(FServer);
  FreeAndNil(FRelease);
  FreeAndNil(FArrived);
  TIntelligenceProviders.UnregisterProvider(TEST_PROVIDER);
end;

procedure TImageRequestTests.NoteCancelled(Sender: TObject);
begin
  Inc(FCancelled);
  if not FImageGen.Context.IsEmpty then
    FContexts := FContexts + FImageGen.Context.ToString;
end;

procedure TImageRequestTests.NoteError(Sender: TObject; AException: Exception);
begin
  Inc(FErrors);
  FErrorClass := AException.ClassName;
end;

procedure TImageRequestTests.NoteImages(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass);
begin
  Inc(FImages);
end;

procedure TImageRequestTests.NoteLog(Sender: TObject; const AMessage: string);
begin
  FLog := FLog + AMessage;
end;

procedure TImageRequestTests.CancelOnLog(Sender: TObject; const AMessage: string);
begin
  FImageGen.Cancel;
end;

procedure TImageRequestTests.Serve(const AResponder: TLocalResponder);
begin
  FRelease.SetEvent;
  FreeAndNil(FServer);
  FArrived.ResetEvent;
  FRelease.ResetEvent;
  FServer := TLocalServer.Create(AResponder);
end;

procedure TImageRequestTests.ServeSilence;
var
  LArrived, LRelease: TEvent;
begin
  LArrived := FArrived;
  LRelease := FRelease;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.Contains('/collections/') then
        Exit(MODELS); // Replicate asks for these first
      LArrived.SetEvent;
      LRelease.WaitFor(20000);
      Result := '{}';
    end);
end;

procedure TImageRequestTests.ServeEndlessPrediction;
var
  LArrived: TEvent;
begin
  LArrived := FArrived;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.Contains('/collections/') then
        Exit(MODELS);
      if ARequest.StartsWith('POST') then
        AStatus := 201
      else
        LArrived.SetEvent;
      Result := Format(PREDICTION, ['processing', 'null']);
    end);
end;

function TImageRequestTests.CreateGenerator(const AProvider: string): TBaseImageGeneration;
begin
  if AProvider = 'OpenAI' then
    Result := TImageGenerationOpenAI.Create('k', FServer.URL)
  else if AProvider = 'XAI' then
    Result := TImageGenerationXAI.Create('k', FServer.URL)
  else if AProvider = 'Gemini' then
    Result := TImageGenerationGemini.Create('k', FServer.URL)
  else if AProvider = 'Recraft' then
    Result := TImageGenerationRecraft.Create('k', FServer.URL)
  else if AProvider = 'Replicate' then
    Result := TImageGenerationReplicate.Create('k', FServer.URL)
  else
    Result := TQuickGenerator.Create('k');
end;

function TImageRequestTests.Outcome(AGenerator: TBaseImageGeneration): string;
var
  LImages: TGeneratedImagesClass;
begin
  try
    LImages := AGenerator.Generate('x', 1, DALLE1024, 'm');
    try
      Result := 'ok ' + Length(LImages.data).ToString;
    finally
      LImages.Free;
    end;
  except
    on E: Exception do
      Result := E.ClassName + ' ' + E.Message;
  end;
end;

procedure TImageRequestTests.Use(const AProvider: string);
var
  LInfo: TIntelligenceProviderInfo;
  LProvider: string;
begin
  LProvider := AProvider;
  TIntelligenceProviders.UnregisterProvider(TEST_PROVIDER);
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := TEST_PROVIDER;
  LInfo.Capabilities := [icImageGeneration];
  LInfo.ImageFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration
    begin
      Result := CreateGenerator(LProvider);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);
  FConnection.Provider := TEST_PROVIDER;
end;

function TImageRequestTests.Finish: Int64;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while FImageGen.Busy and (LWatch.ElapsedMilliseconds < 15000) do
    CheckSynchronize(5);
  Result := LWatch.ElapsedMilliseconds;
  CheckSynchronize;
  Assert.IsFalse(FImageGen.Busy, 'never ended');
end;

procedure TImageRequestTests.Every_Provider_Recovers;
var
  LProvider: string;
  LFailed: TStringList;
  LGenerator: TBaseImageGeneration;
begin
  LFailed := TStringList.Create;
  try
    for LProvider in PROVIDERS do
    begin
      LFailed.Clear;
      Serve(
        function(const ARequest, ABody: string; var AStatus: Integer): string
        begin
          // Each kind of request fails the first time
          if LFailed.IndexOf(ARequest) < 0 then
          begin
            LFailed.Add(ARequest);
            FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
            AStatus := 503;
            Exit(BUSY);
          end;
          Result := GoodReply(LProvider, ARequest, AStatus);
        end);
      LGenerator := CreateGenerator(LProvider);
      try
        Assert.AreEqual('ok 1', Outcome(LGenerator), LProvider);
        Assert.AreEqual(2, FServer.CountOf('POST'), LProvider);
      finally
        LGenerator.Free;
      end;
    end;
  finally
    LFailed.Free;
  end;
end;

procedure TImageRequestTests.Every_Provider_Gives_Up;
var
  LProvider, LOutcome: string;
  LGenerator: TBaseImageGeneration;
begin
  for LProvider in PROVIDERS do
  begin
    Serve(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        if ARequest.Contains('/collections/') then
          Exit(MODELS);
        FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
        AStatus := 500;
        Result := BUSY;
      end);
    LGenerator := CreateGenerator(LProvider);
    try
      LGenerator.MaxRetries := 2;
      LOutcome := Outcome(LGenerator);
      Assert.Contains(LOutcome, '500', LProvider);
      Assert.AreEqual(3, FServer.CountOf('POST'), LProvider);
    finally
      LGenerator.Free;
    end;
  end;
end;

procedure TImageRequestTests.No_Credit_Fails_At_Once;
var
  LGenerator: TBaseImageGeneration;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 429;
      Result := NO_CREDIT;
    end);
  LGenerator := CreateGenerator('OpenAI');
  try
    Assert.Contains(Outcome(LGenerator), 'You exceeded your current quota');
    Assert.AreEqual(1, FServer.CountOf('POST'));
  finally
    LGenerator.Free;
  end;
end;

procedure TImageRequestTests.Every_Provider_Has_The_Time_Limit;
var
  LProvider: string;
  LGenerator: TBaseImageGeneration;
  LWatch: TStopwatch;
begin
  for LProvider in PROVIDERS do
  begin
    ServeSilence;
    LGenerator := CreateGenerator(LProvider);
    try
      LGenerator.TimeLimit := 1;
      LWatch := TStopwatch.StartNew;
      Assert.StartsWith('ELLMTimeLimit', Outcome(LGenerator), LProvider);
      Assert.IsTrue((LWatch.ElapsedMilliseconds > 800) and (LWatch.ElapsedMilliseconds < 1000 + SOON),
        Format('%s took %d ms', [LProvider, LWatch.ElapsedMilliseconds]));
    finally
      LGenerator.Free;
    end;
  end;
end;

procedure TImageRequestTests.The_Limit_Covers_The_Retries;
var
  LGenerator: TBaseImageGeneration;
  LWatch: TStopwatch;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Sleep(400);
      FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
      AStatus := 503;
      Result := BUSY;
    end);
  LGenerator := CreateGenerator('OpenAI');
  try
    LGenerator.TimeLimit := 1;
    LGenerator.MaxRetries := 50;
    LWatch := TStopwatch.StartNew;
    // The limit, or the last error when there was no time for another try
    Assert.DoesNotContain(Outcome(LGenerator), 'ok');
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 1000 + SOON);
    Assert.IsTrue(FServer.CountOf('POST') in [2..4]);
  finally
    LGenerator.Free;
  end;
end;

procedure TImageRequestTests.Every_Provider_Can_Be_Cancelled;
var
  LProvider: string;
  LTime: Int64;
  I: Integer;
begin
  I := 0;
  for LProvider in PROVIDERS do
  begin
    Inc(I);
    ServeSilence;
    Use(LProvider);
    FImageGen.Generate('x');
    Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000), LProvider);
    FImageGen.Cancel;
    LTime := Finish;
    Assert.IsTrue(LTime < SOON, Format('%s took %d ms', [LProvider, LTime]));
    Assert.AreEqual(I, FCancelled, LProvider);
    Assert.AreEqual(0, FErrors + FImages, LProvider);
  end;
end;

procedure TImageRequestTests.Replicate_Stops_The_Model_After_Cancel;
begin
  ServeEndlessPrediction;
  Use('Replicate');
  FImageGen.Generate('x');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FImageGen.Cancel;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(1, FServer.CountOf('POST /v1/predictions/p1/cancel'));
end;

procedure TImageRequestTests.Replicate_Stops_The_Model_At_The_Limit;
var
  LGenerator: TBaseImageGeneration;
begin
  ServeEndlessPrediction;
  LGenerator := CreateGenerator('Replicate');
  try
    LGenerator.TimeLimit := 1;
    Assert.StartsWith('ELLMTimeLimit', Outcome(LGenerator));
    Assert.AreEqual(1, FServer.CountOf('POST /v1/predictions/p1/cancel'));
  finally
    LGenerator.Free;
  end;
end;

procedure TImageRequestTests.Replicate_Stops_The_Model_When_It_Gives_Up;
var
  LGenerator: TBaseImageGeneration;
begin
  ServeEndlessPrediction;
  LGenerator := CreateGenerator('Replicate');
  try
    TImageGenerationReplicate(LGenerator).PollTimeoutMs := 600;
    Assert.Contains(Outcome(LGenerator), 'did not finish');
    Assert.AreEqual(1, FServer.CountOf('POST /v1/predictions/p1/cancel'));
  finally
    LGenerator.Free;
  end;
end;

procedure TImageRequestTests.The_Component_Passes_The_Settings_On;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
      AStatus := 503;
      Result := BUSY;
    end);
  Use('OpenAI');
  FConnection.OnLog := NoteLog;
  FConnection.MaxRetries := 1;
  FImageGen.Generate('x');
  Finish;
  Assert.AreEqual(1, FErrors);
  Assert.AreEqual(2, FServer.CountOf('POST'));
  Assert.Contains(FLog, '(1 of 1)');

  FConnection.MaxRetries := 0;
  FImageGen.Generate('x');
  Finish;
  Assert.AreEqual(3, FServer.CountOf('POST'));

  ServeSilence;
  FConnection.TimeLimit := 1;
  FImageGen.Generate('x');
  Assert.IsTrue(Finish < 1000 + SOON);
  Assert.AreEqual('ELLMTimeLimit', FErrorClass);
  Assert.AreEqual(0, FCancelled + FImages);
end;

procedure TImageRequestTests.GenerateSync_Has_The_Time_Limit;
begin
  ServeSilence;
  Use('OpenAI');
  FConnection.TimeLimit := 1;
  Assert.WillRaise(
    procedure
    begin
      FImageGen.GenerateSync('x').Free;
    end, ELLMTimeLimit);
end;

procedure TImageRequestTests.All_Requests_Are_Cancelled;
begin
  ServeSilence;
  Use('OpenAI');
  FImageGen.Generate('x', 'a');
  FImageGen.Generate('y', 'b');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FImageGen.Cancel;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(2, FCancelled);
  Assert.IsTrue((FContexts = 'ab') or (FContexts = 'ba'), FContexts);
end;

procedure TImageRequestTests.The_Wait_For_A_Retry_Stops;
var
  LWatch: TStopwatch;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      FServer.ReplyHeaders.Values['retry-after'] := '20';
      AStatus := 503;
      Result := BUSY;
      FArrived.SetEvent;
    end);
  Use('OpenAI');
  FImageGen.Generate('x');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  LWatch := TStopwatch.StartNew;
  while LWatch.ElapsedMilliseconds < 300 do
    CheckSynchronize(5);
  Assert.IsTrue(FImageGen.Busy);
  FImageGen.Cancel;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(1, FServer.CountOf('POST'));
end;

procedure TImageRequestTests.Synchronous_Generate_Raises;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      FServer.ReplyHeaders.Values['retry-after'] := '20';
      AStatus := 503;
      Result := BUSY;
    end);
  Use('OpenAI');
  FImageGen.Asynchronous := False;
  FConnection.OnLog := CancelOnLog;
  Assert.WillRaise(
    procedure
    begin
      FImageGen.Generate('x');
    end, EIntelligenceCancelled);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(0, FErrors + FImages);
end;

procedure TImageRequestTests.Images_That_Nobody_Gets_Are_Freed;
begin
  TCountedImages.Alive := 0;
  Use('Quick');
  // Ready, but the event has not been delivered
  FImageGen.Generate('x');
  Sleep(200);
  Assert.AreEqual(1, TCountedImages.Alive, 'the image should be waiting');
  FImageGen.Cancel;
  Finish;
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(0, FImages);
  Assert.AreEqual(0, TCountedImages.Alive, 'after Cancel');

  FImageGen.Generate('x');
  Finish;
  Assert.AreEqual(1, FImages);
  Assert.AreEqual(0, TCountedImages.Alive, 'after the event');

  FImageGen.Generate('x');
  Sleep(200);
  FreeAndNil(FImageGen);
  CheckSynchronize;
  Assert.AreEqual(0, TCountedImages.Alive, 'after freeing the component');
end;

procedure TImageRequestTests.Freeing_The_Component_Does_Not_Wait;
var
  LWatch: TStopwatch;
begin
  ServeSilence;
  Use('OpenAI');
  FImageGen.Generate('x');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  LWatch := TStopwatch.StartNew;
  FreeAndNil(FImageGen);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < SOON);
  CheckSynchronize;
  Assert.AreEqual(0, FCancelled + FErrors + FImages);
end;

procedure TImageRequestTests.It_Goes_On_Afterwards;
begin
  FImageGen.Cancel; // nothing to cancel
  ServeSilence;
  Use('OpenAI');
  FImageGen.Generate('x');
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FImageGen.Cancel;
  Finish;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := LINKED;
    end);
  FImageGen.Generate('x');
  Finish;
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(1, FImages);
  Assert.AreEqual(0, FErrors);
end;

initialization
  TDUnitX.RegisterTestFixture(TImageRequestTests);

end.
