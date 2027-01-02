unit Test.Intelligence;

// Offline tests for the Intelligence component layer using the mock
// providers. Async tests pump the main-thread queue with CheckSynchronize.
// Events are classic 'of object' events, so the fixtures provide method
// handlers that record into fields.

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.StrUtils,
  System.Classes,
  System.IOUtils,
  System.JSON,
  System.Generics.Collections,
  Intelligence.Types,
  Intelligence.Providers,
  Intelligence.Connection,
  Intelligence.Chat,
  Intelligence.Embeddings,
  Intelligence.Images,
  Intelligence.Speech,
  Test.Intelligence.Mock,
  uSchemaModels,
  uEmbeddings,
  uImageGeneration,
  uDALLe2.DTO,
  uLLM;

type
  [TestFixture]
  TIntelligenceRegistryTests = class
  public
    [Test] procedure Builtin_Providers_Registered;
    [Test] procedure Lookup_Is_Case_Insensitive;
    [Test] procedure Duplicate_Registration_Raises;
    [Test] procedure Embedding_Provider_Subset;
  end;

  [TestFixture]
  TIntelligenceConnectionTests = class
  private
    FConnection: TIntelligenceConnection;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Empty_Provider_Raises_With_Names;
    [Test] procedure Unknown_Provider_Raises_With_Names;
    [Test] procedure Missing_Key_Names_The_Key;
    [Test] procedure ApiKeyName_Override_Is_Used;
    [Test] procedure Missing_Required_Param_Raises;
    [Test] procedure Open_Creates_LLM_Once;
    [Test] procedure Provider_Change_Closes;
    [Test] procedure Default_Model_From_Registry;
    [Test] procedure Embeddings_Unsupported_Provider_Raises;
  end;

  [TestFixture]
  TIntelligenceChatTests = class
  private
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    // recorded by the event handlers
    FResponses: Integer;
    FResponseContent: string;
    FResponseThreadID: TThreadID;
    FBusyChanges: Integer;
    FChunks: TArray<string>;
    FDoneChunks: Integer;
    FErrors: TArray<string>;
    FStructuredClass: string;
    FStructuredName: string;
    FStructuredSteps: Integer;
    FPairs: TArray<string>; // 'context=content' per OnResponse with a context
    procedure HandleResponse(Sender: TObject; const AResponse: TChatResponse);
    procedure HandleBusyChanged(Sender: TObject);
    procedure HandleChunk(Sender: TObject; const AChunk: string; ADone: Boolean);
    procedure HandleError(Sender: TObject; AException: Exception);
    procedure HandleStructured(Sender: TObject; const AResponse: TChatResponse; AParsed: TObject);
    procedure Pump;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Ask_Returns_Content_And_Builds_History;
    [Test] procedure SystemPrompt_Is_First_Message;
    [Test] procedure Settings_Reach_The_Provider;
    [Test] procedure Model_Falls_Back_To_Provider_Default;
    [Test] procedure Async_Send_Fires_Events_On_Main_Thread;
    [Test] procedure Streaming_Chunks_Concatenate_To_Content;
    [Test] procedure Error_Fires_OnError_And_Clears_Busy;
    [Test] procedure Function_Registrations_Replay_Across_Providers;
    [Test] procedure Structured_Response_Parses_Into_Schema_Class;
    [Test] procedure Structured_Invalid_JSON_Fires_OnError;
    [Test] procedure KeepHistory_False_Sends_Only_Current_Turn;
    [Test] procedure Multi_Turn_History_Grows;
    [Test] procedure Busy_Send_Raises;
    [Test] procedure Close_While_Busy_Raises;
    [Test] procedure Destroy_While_Busy_Is_Safe;
    [Test] procedure Context_Available_In_OnResponse;
    [Test] procedure Concurrent_OneShots_When_KeepHistory_False;
    [Test] procedure ServerSideHistory_Sends_Only_Newest_Turn;
    [Test] procedure ServerSideHistory_ClearHistory_Resets_Conversation;
    [Test] procedure ServerSideHistory_Fork_Shares_Stored_Context;
  end;

  [TestFixture]
  TIntelligenceEmbeddingsTests = class
  private
    FConnection: TIntelligenceConnection;
    FEmbeddings: TIntelligenceEmbeddings;
    FReceived: TEmbeddings;
    FReceivedTexts: TArray<string>;
    FEventCount: Integer;
    FCtxPairs: TArray<string>; // 'text|context' per event
    procedure HandleEmbeddings(Sender: TObject; const ATexts: TArray<string>; const AEmbeddings: TEmbeddings);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure EmbedSync_Returns_Vectors;
    [Test] procedure Async_Embed_Fires_OnEmbeddings;
    [Test] procedure Model_Property_Reaches_Service;
    [Test] procedure Concurrent_Embeds_Correlate_By_Context;
  end;

  [TestFixture]
  TIntelligenceSpeechTests = class
  private
    FConnection: TIntelligenceConnection;
    FTTS: TIntelligenceTextToSpeech;
    FSTT: TIntelligenceSpeechToText;
    FSpeechEvents: Integer;
    FSpeechBytes: Int64;
    FSpeechFile: string;
    FTranscripts: TArray<string>;
    FErrors: TArray<string>;
    procedure HandleSpeech(Sender: TObject; const AText: string;
      ASpeech: TMemoryStream; const AFileName: string);
    procedure HandleTranscription(Sender: TObject; const AFileName, ATranscript: string);
    procedure HandleError(Sender: TObject; AException: Exception);
    function WriteTempAudio: string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure SpeakSync_Returns_Audio;
    [Test] procedure Voice_Falls_Back_To_Provider_Default;
    [Test] procedure Speak_Saves_To_File;
    [Test] procedure Async_Speak_Fires_OnSpeech;
    [Test] procedure TranscribeSync_Returns_Text;
    [Test] procedure Transcribe_Model_Falls_Back_To_Default;
    [Test] procedure Async_Transcribe_Fires_OnTranscription;
    [Test] procedure Transcribe_Missing_File_Raises;
    [Test] procedure Unsupported_Provider_Raises;
  end;

  // Demonstrates the chaining idiom: the context passed with a request is
  // readable as Context inside its completion event, where the handler
  // decides the next hop.
  [TestFixture]
  TIntelligenceChainTests = class
  private
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    FImageGen: TIntelligenceImageGen;
    FImageStage: string;
    FImagePrompt: string;
    FImageCount: Integer;
    FErrors: TArray<string>;
    procedure HandleChatResponse(Sender: TObject; const AResponse: TChatResponse);
    procedure HandleImages(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass);
    procedure HandleError(Sender: TObject; AException: Exception);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Chat_Response_Chains_Into_Image_Generation;
  end;

  [TestFixture]
  TIntelligenceImageGenTests = class
  private
    FConnection: TIntelligenceConnection;
    FImageGen: TIntelligenceImageGen;
    FReceivedPrompt: string;
    FReceivedUrls: TArray<string>;
    FEventCount: Integer;
    FErrors: TArray<string>;
    procedure HandleImages(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass);
    procedure HandleError(Sender: TObject; AException: Exception);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure GenerateSync_Returns_Images;
    [Test] procedure Model_N_Size_Reach_Generator;
    [Test] procedure Empty_Model_Uses_Provider_Default;
    [Test] procedure Async_Generate_Fires_OnImages;
    [Test] procedure Unsupported_Provider_Reports_Error;
  end;

implementation

{ TIntelligenceRegistryTests }

procedure TIntelligenceRegistryTests.Builtin_Providers_Registered;
var
  LNames: TArray<string>;
  LName: string;
  LFound: Integer;
begin
  LNames := TIntelligenceProviders.ProviderNames;
  LFound := 0;
  for LName in LNames do
    if MatchText(LName, ['OpenAI', 'Anthropic', 'Gemini', 'Azure', 'Groq', 'XAI',
      'OpenRouter', 'DeepSeek', 'HuggingFace', 'Mistral', 'Ollama', 'Bedrock']) then
      Inc(LFound);
  Assert.AreEqual(12, LFound, 'All built-in providers should be registered');
end;

procedure TIntelligenceRegistryTests.Lookup_Is_Case_Insensitive;
var
  LInfo: TIntelligenceProviderInfo;
begin
  Assert.IsTrue(TIntelligenceProviders.TryGetProvider('openai', LInfo));
  Assert.AreEqual('OpenAI', LInfo.Name, 'Display casing should be preserved');
end;

procedure TIntelligenceRegistryTests.Duplicate_Registration_Raises;
var
  LInfo: TIntelligenceProviderInfo;
begin
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'MOCK'; // case-insensitive clash with 'Mock'
  Assert.WillRaise(
    procedure
    begin
      TIntelligenceProviders.RegisterProvider(LInfo);
    end,
    EIntelligenceError);
end;

procedure TIntelligenceRegistryTests.Embedding_Provider_Subset;
var
  LNames: TArray<string>;
begin
  LNames := TIntelligenceProviders.EmbeddingProviderNames;
  Assert.IsTrue(MatchText('OpenAI', LNames), 'OpenAI supports embeddings');
  Assert.IsTrue(MatchText('Ollama', LNames), 'Ollama supports embeddings');
  Assert.IsFalse(MatchText('Anthropic', LNames), 'Anthropic has no embedding service');
end;

{ TIntelligenceConnectionTests }

procedure TIntelligenceConnectionTests.Setup;
begin
  FConnection := TIntelligenceConnection.Create(nil);
end;

procedure TIntelligenceConnectionTests.TearDown;
begin
  FreeAndNil(FConnection);
end;

procedure TIntelligenceConnectionTests.Empty_Provider_Raises_With_Names;
begin
  try
    FConnection.Open;
    Assert.Fail('Open with no provider should raise');
  except
    on E: EIntelligenceError do
      Assert.IsTrue(E.Message.Contains('OpenAI'), 'Error should list available providers: ' + E.Message);
  end;
end;

procedure TIntelligenceConnectionTests.Unknown_Provider_Raises_With_Names;
begin
  FConnection.Provider := 'NoSuchProvider';
  try
    FConnection.Open;
    Assert.Fail('Open with unknown provider should raise');
  except
    on E: EIntelligenceError do
    begin
      Assert.IsTrue(E.Message.Contains('NoSuchProvider'));
      Assert.IsTrue(E.Message.Contains('Ollama'), 'Error should list available providers');
    end;
  end;
end;

procedure TIntelligenceConnectionTests.Missing_Key_Names_The_Key;
begin
  FConnection.Provider := 'MockKeyRequired';
  try
    FConnection.Open;
    Assert.Fail('Open without the key should raise');
  except
    on E: EIntelligenceError do
      Assert.IsTrue(E.Message.Contains('__intelligence_test_missing_key__'),
        'Error should name the missing key: ' + E.Message);
  end;
end;

procedure TIntelligenceConnectionTests.ApiKeyName_Override_Is_Used;
begin
  FConnection.Provider := 'Mock'; // normally needs no key
  FConnection.ApiKeyName := '__intelligence_test_other_missing_key__';
  try
    FConnection.Open;
    Assert.Fail('Override key name should be resolved and fail');
  except
    on E: EIntelligenceError do
      Assert.IsTrue(E.Message.Contains('__intelligence_test_other_missing_key__'), E.Message);
  end;
end;

procedure TIntelligenceConnectionTests.Missing_Required_Param_Raises;
begin
  FConnection.Provider := 'MockParamRequired';
  try
    FConnection.Open;
    Assert.Fail('Missing required param should raise');
  except
    on E: EIntelligenceError do
      Assert.IsTrue(E.Message.Contains('Endpoint'), 'Error should name the parameter: ' + E.Message);
  end;
end;

procedure TIntelligenceConnectionTests.Open_Creates_LLM_Once;
var
  LFirst: TBaseLLM;
begin
  FConnection.Provider := 'Mock';
  FConnection.Open;
  Assert.IsTrue(FConnection.Connected);
  LFirst := FConnection.LLM;
  Assert.AreSame(LFirst, FConnection.LLM, 'Repeated access returns the same instance');
end;

procedure TIntelligenceConnectionTests.Provider_Change_Closes;
begin
  FConnection.Provider := 'Mock';
  FConnection.Open;
  Assert.IsTrue(FConnection.Connected);
  FConnection.Provider := 'Mock2';
  Assert.IsFalse(FConnection.Connected, 'Changing provider should close the connection');
end;

procedure TIntelligenceConnectionTests.Default_Model_From_Registry;
begin
  FConnection.Provider := 'Mock';
  Assert.AreEqual('mock-model', FConnection.DefaultModel);
end;

procedure TIntelligenceConnectionTests.Embeddings_Unsupported_Provider_Raises;
begin
  FConnection.Provider := 'Mock2'; // chat only
  try
    FConnection.CreateEmbeddingService;
    Assert.Fail('Mock2 has no embedding factory');
  except
    on E: EIntelligenceError do
      Assert.IsTrue(E.Message.Contains('does not support embeddings'), E.Message);
  end;
end;

{ TIntelligenceChatTests }

procedure TIntelligenceChatTests.Setup;
begin
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Provider := 'Mock';
  FChat := TIntelligenceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.Asynchronous := False; // individual tests opt into async
  FChat.OnResponse := HandleResponse;
  FChat.OnBusyChanged := HandleBusyChanged;
  FChat.OnChunk := HandleChunk;
  FChat.OnError := HandleError;
  FChat.OnStructuredResponse := HandleStructured;
  FResponses := 0;
  FResponseContent := '';
  FResponseThreadID := 0;
  FBusyChanges := 0;
  FChunks := nil;
  FDoneChunks := 0;
  FErrors := nil;
  FStructuredClass := '';
  FStructuredName := '';
  FStructuredSteps := 0;
  FPairs := nil;
end;

procedure TIntelligenceChatTests.TearDown;
begin
  FreeAndNil(FChat);
  FreeAndNil(FConnection);
  CheckSynchronize; // drain anything left queued
end;

procedure TIntelligenceChatTests.HandleResponse(Sender: TObject; const AResponse: TChatResponse);
begin
  Inc(FResponses);
  FResponseContent := AResponse.Content;
  FResponseThreadID := TThread.Current.ThreadID;
  if not FChat.Context.IsEmpty then
    FPairs := FPairs + [FChat.Context.AsString + '=' + AResponse.Content];
end;

procedure TIntelligenceChatTests.HandleBusyChanged(Sender: TObject);
begin
  Inc(FBusyChanges);
end;

procedure TIntelligenceChatTests.HandleChunk(Sender: TObject; const AChunk: string; ADone: Boolean);
begin
  if ADone then
    Inc(FDoneChunks)
  else
    FChunks := FChunks + [AChunk];
end;

procedure TIntelligenceChatTests.HandleError(Sender: TObject; AException: Exception);
begin
  FErrors := FErrors + [AException.Message];
end;

procedure TIntelligenceChatTests.HandleStructured(Sender: TObject; const AResponse: TChatResponse; AParsed: TObject);
begin
  FStructuredClass := AParsed.ClassName;
  if AParsed is TRecipe then
  begin
    FStructuredName := TRecipe(AParsed).Name;
    if Assigned(TRecipe(AParsed).Steps) then
      FStructuredSteps := TRecipe(AParsed).Steps.Count;
  end;
end;

procedure TIntelligenceChatTests.Pump;
var
  LDeadline: TDateTime;
begin
  LDeadline := Now + (10 / SecsPerDay); // 10 second safety net
  while FChat.Busy and (Now < LDeadline) do
    CheckSynchronize(10);
  CheckSynchronize;
  Assert.IsFalse(FChat.Busy, 'Request should have completed within the timeout');
end;

procedure TIntelligenceChatTests.Ask_Returns_Content_And_Builds_History;
var
  LAnswer: string;
begin
  LAnswer := FChat.Ask('hello there');
  Assert.AreEqual('ECHO:hello there', LAnswer);
  Assert.AreEqual(2, Integer(FChat.History.Count), 'History should hold user + assistant');
  Assert.AreEqual('user', FChat.History[0].Role);
  Assert.AreEqual('assistant', FChat.History[1].Role);
  Assert.AreEqual('ECHO:hello there', FChat.History[1].Content);
  Assert.AreEqual(1, FResponses, 'OnResponse fires for Ask too');
end;

procedure TIntelligenceChatTests.SystemPrompt_Is_First_Message;
begin
  FChat.SystemPrompt.Text := 'You are HAL';
  FChat.Ask('open the pod bay doors');
  Assert.IsTrue(Length(LastMockLLM.LastRoles) >= 2);
  Assert.AreEqual('system', LastMockLLM.LastRoles[0]);
  Assert.AreEqual('You are HAL', LastMockLLM.LastContents[0]);
end;

procedure TIntelligenceChatTests.Settings_Reach_The_Provider;
begin
  FChat.Settings.Temperature := 0.5;
  FChat.Settings.MaxTokens := 1234;
  FChat.Model := 'my-model';
  FChat.Ask('x');
  Assert.AreEqual(0.5, LastMockLLM.LastSettings.temperature, 0.0001);
  Assert.AreEqual(1234, LastMockLLM.LastSettings.max_tokens);
  Assert.AreEqual('my-model', LastMockLLM.LastSettings.model);
end;

procedure TIntelligenceChatTests.Model_Falls_Back_To_Provider_Default;
begin
  FChat.Ask('x');
  Assert.AreEqual('mock-model', LastMockLLM.LastSettings.model);
end;

procedure TIntelligenceChatTests.Async_Send_Fires_Events_On_Main_Thread;
begin
  FChat.Asynchronous := True;
  FChat.Send('async hello');
  Assert.IsTrue(FChat.Busy or (FResponses = 1), 'Send should return before completion (or already done)');
  Pump;
  Assert.AreEqual(1, FResponses);
  Assert.AreEqual('ECHO:async hello', FResponseContent);
  Assert.AreEqual(MainThreadID, FResponseThreadID, 'OnResponse must fire on the main thread');
  Assert.AreNotEqual(MainThreadID, LastMockLLM.CallThreadID, 'The provider call must run on a worker thread');
  Assert.AreEqual(2, FBusyChanges, 'Busy toggled on and off');
end;

procedure TIntelligenceChatTests.Streaming_Chunks_Concatenate_To_Content;
var
  LJoined: string;
  LChunk: string;
begin
  FChat.Streaming := True;
  FChat.Asynchronous := True;
  FChat.Send('stream me');
  Pump;
  Assert.IsTrue(Length(FChunks) >= 2, 'Expected multiple chunks');
  LJoined := '';
  for LChunk in FChunks do
    LJoined := LJoined + LChunk;
  Assert.AreEqual('ECHO:stream me', LJoined, 'Chunks should concatenate to the full content');
  Assert.AreEqual(1, FDoneChunks, 'Done chunk fires exactly once');
  Assert.AreEqual(1, FResponses, 'OnResponse still fires after streaming');
end;

procedure TIntelligenceChatTests.Error_Fires_OnError_And_Clears_Busy;
begin
  FChat.Asynchronous := True;
  FConnection.Open;
  (FConnection.LLM as TMockLLM).FailWith := 'boom';
  FChat.Send('x');
  Pump;
  Assert.AreEqual(1, Integer(Length(FErrors)));
  Assert.AreEqual('boom', FErrors[0]);
  Assert.IsFalse(FChat.Busy);
  Assert.AreEqual(0, FResponses, 'No OnResponse after an error');
  Assert.AreEqual(1, Integer(FChat.History.Count), 'No assistant message appended on error');
end;

procedure TIntelligenceChatTests.Function_Registrations_Replay_Across_Providers;
begin
  FChat.RegisterFunction('get_x', 'gets x',
    '{"type":"object","properties":{},"required":[]}',
    function(const AArguments: TJSONObject): string
    begin
      Result := '42';
    end);
  FChat.Ask('a');
  Assert.AreEqual(1, LastMockLLM.FunctionsCountAtCall, 'Function replayed onto the first provider');

  FConnection.Provider := 'Mock2'; // closes + new LLM on next use
  FChat.Ask('b');
  Assert.AreEqual(1, LastMockLLM.FunctionsCountAtCall, 'Function replayed onto the new provider');
end;

procedure TIntelligenceChatTests.Structured_Response_Parses_Into_Schema_Class;
begin
  FConnection.Open;
  (FConnection.LLM as TMockLLM).CannedContent :=
    '{"Name":"Carbonara","Description":"Classic Roman pasta dish","Servings":4,' +
    '"Steps":[{"StepNumber":1,"Instruction":"Boil the pasta"},' +
    '{"StepNumber":2,"Instruction":"Mix eggs and cheese"}]}';
  FChat.SendStructured('give me a recipe', TRecipe);
  Assert.AreEqual('TRecipe', FStructuredClass);
  Assert.AreEqual('Carbonara', FStructuredName);
  Assert.AreEqual(2, FStructuredSteps);
  Assert.IsTrue(LastMockLLM.LastSettings.ResponseSchema = TRecipe,
    'The schema class should reach the provider settings');
end;

procedure TIntelligenceChatTests.Structured_Invalid_JSON_Fires_OnError;
begin
  FConnection.Open;
  (FConnection.LLM as TMockLLM).CannedContent := 'this is not json';
  FChat.SendStructured('x', TRecipe);
  Assert.AreEqual(1, Integer(Length(FErrors)), 'Unparseable structured response should surface via OnError');
  Assert.AreEqual('', FStructuredClass, 'OnStructuredResponse must not fire');
end;

procedure TIntelligenceChatTests.KeepHistory_False_Sends_Only_Current_Turn;
begin
  FChat.KeepHistory := False;
  FChat.Ask('one');
  FChat.Ask('two');
  Assert.AreEqual(1, Integer(Length(LastMockLLM.LastRoles)), 'Only the current user turn is sent');
  Assert.AreEqual('two', LastMockLLM.LastContents[0]);
end;

procedure TIntelligenceChatTests.Multi_Turn_History_Grows;
begin
  FChat.Ask('one');
  FChat.Ask('two');
  Assert.AreEqual(4, Integer(FChat.History.Count), 'user+assistant per turn');
  Assert.AreEqual(3, Integer(Length(LastMockLLM.LastRoles)), 'Second call carried the prior turn');
end;

procedure TIntelligenceChatTests.Busy_Send_Raises;
begin
  FChat.Asynchronous := True;
  FConnection.Open;
  (FConnection.LLM as TMockLLM).DelayMS := 200;
  FChat.Send('slow');
  try
    Assert.WillRaise(
      procedure
      begin
        FChat.Send('too soon');
      end,
      EIntelligenceBusy);
  finally
    Pump;
  end;
end;

procedure TIntelligenceChatTests.Close_While_Busy_Raises;
begin
  FChat.Asynchronous := True;
  FConnection.Open;
  (FConnection.LLM as TMockLLM).DelayMS := 200;
  FChat.Send('slow');
  try
    Assert.WillRaise(
      procedure
      begin
        FConnection.Close;
      end,
      EIntelligenceBusy);
  finally
    Pump;
  end;
end;

procedure TIntelligenceChatTests.Destroy_While_Busy_Is_Safe;
begin
  FChat.Asynchronous := True;
  FConnection.Open;
  (FConnection.LLM as TMockLLM).DelayMS := 200;
  FChat.Send('slow');
  Assert.IsTrue(FChat.Busy);
  FreeAndNil(FChat); // waits out the worker, detaches queued events
  CheckSynchronize;
  CheckSynchronize;
  Assert.AreEqual(0, FResponses, 'No events after destruction');
end;

procedure TIntelligenceChatTests.Context_Available_In_OnResponse;
begin
  FChat.Asynchronous := True;
  FChat.Send('hello', 'step-one');
  Pump;
  Assert.AreEqual(1, FResponses);
  Assert.AreEqual(1, Integer(Length(FPairs)));
  Assert.AreEqual('step-one=ECHO:hello', FPairs[0]);
end;

procedure TIntelligenceChatTests.Concurrent_OneShots_When_KeepHistory_False;
var
  LDeadline: TDateTime;
  LFound1, LFound2: Boolean;
  LPair: string;
begin
  FChat.Asynchronous := True;
  FChat.KeepHistory := False; // stateless one-shots may overlap
  FConnection.Open;
  (FConnection.LLM as TMockLLM).DelayMS := 100;

  FChat.Send('first', 'req1');
  FChat.Send('second', 'req2'); // starts while req1 is still in flight
  Assert.IsTrue(FChat.Busy);

  LDeadline := Now + (10 / SecsPerDay);
  while (FResponses < 2) and (Now < LDeadline) do
    CheckSynchronize(10);
  CheckSynchronize;

  Assert.AreEqual(2, FResponses, 'both overlapping requests completed');
  // Each completion saw its own context, regardless of completion order
  LFound1 := False;
  LFound2 := False;
  for LPair in FPairs do
  begin
    if LPair = 'req1=ECHO:first' then
      LFound1 := True;
    if LPair = 'req2=ECHO:second' then
      LFound2 := True;
  end;
  Assert.IsTrue(LFound1, 'req1 correlated to its response');
  Assert.IsTrue(LFound2, 'req2 correlated to its response');
  Assert.IsFalse(FChat.Busy);
end;

procedure TIntelligenceChatTests.ServerSideHistory_Sends_Only_Newest_Turn;
var
  LMock: TMockLLM;
begin
  FChat.ServerSideHistory := True;
  FConnection.Open;
  LMock := FConnection.LLM as TMockLLM;

  // First turn: no handle yet - full (well, whole so far) history + store
  FChat.Ask('one');
  Assert.AreEqual(1, Integer(Length(LMock.LastContents)));
  Assert.AreEqual('one', LMock.LastContents[0]);
  Assert.AreEqual('', LMock.LastSettings.PreviousResponseID);
  Assert.IsTrue(LMock.LastSettings.store, 'first turn asks the server to store');
  Assert.AreEqual('mock-resp-1', FChat.ConversationHandle, 'handle captured');

  // Second turn: the server holds the earlier turns - only the newest user
  // message goes over the wire, chained by previous response id
  FChat.Ask('two');
  Assert.AreEqual(4, Integer(FChat.History.Count), 'local history keeps every turn');
  Assert.AreEqual(1, Integer(Length(LMock.LastContents)), 'only the new turn was sent');
  Assert.AreEqual('two', LMock.LastContents[0]);
  Assert.AreEqual('mock-resp-1', LMock.LastSettings.PreviousResponseID);
  Assert.AreEqual('mock-resp-2', FChat.ConversationHandle, 'handle advanced');

  // Switching the mode off again resends the full conversation
  FChat.ServerSideHistory := False;
  FChat.Ask('three');
  Assert.AreEqual(5, Integer(Length(LMock.LastContents)), 'full history transmitted again');
  Assert.AreEqual('', LMock.LastSettings.PreviousResponseID);
end;

procedure TIntelligenceChatTests.ServerSideHistory_ClearHistory_Resets_Conversation;
begin
  FChat.ServerSideHistory := True;
  FChat.Ask('hello');
  Assert.AreNotEqual('', FChat.ConversationHandle);
  FChat.ClearHistory;
  Assert.AreEqual('', FChat.ConversationHandle, 'ClearHistory starts a fresh server thread');
end;

procedure TIntelligenceChatTests.ServerSideHistory_Fork_Shares_Stored_Context;
var
  LMock: TMockLLM;
  LSeedHandle: string;
  LFork: TIntelligenceChat;
begin
  FChat.ServerSideHistory := True;
  FConnection.Open;
  LMock := FConnection.LLM as TMockLLM;

  // Seed the shared context once
  FChat.Ask('here is a large shared context');
  LSeedHandle := FChat.ConversationHandle;

  // A second session forks from the stored context: it never retransmits
  // the seed, just chains its own turns off the same handle
  LFork := TIntelligenceChat.Create(nil);
  try
    LFork.Connection := FConnection;
    LFork.Asynchronous := False;
    LFork.ServerSideHistory := True;
    LFork.ConversationHandle := LSeedHandle;

    LFork.Ask('branch question');
    Assert.AreEqual(1, Integer(Length(LMock.LastContents)), 'fork sent only its new turn');
    Assert.AreEqual('branch question', LMock.LastContents[0]);
    Assert.AreEqual(LSeedHandle, LMock.LastSettings.PreviousResponseID,
      'fork chained off the seed handle');
    Assert.AreNotEqual(LSeedHandle, LFork.ConversationHandle,
      'fork continues on its own branch');
    Assert.AreEqual(LSeedHandle, FChat.ConversationHandle,
      'the original session''s handle is untouched');
  finally
    LFork.Free;
  end;
end;

{ TIntelligenceEmbeddingsTests }

procedure TIntelligenceEmbeddingsTests.Setup;
begin
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Provider := 'Mock';
  FEmbeddings := TIntelligenceEmbeddings.Create(nil);
  FEmbeddings.Connection := FConnection;
  FEmbeddings.Asynchronous := False;
  FEmbeddings.OnEmbeddings := HandleEmbeddings;
  FReceived := nil;
  FReceivedTexts := nil;
  FEventCount := 0;
  FCtxPairs := nil;
end;

procedure TIntelligenceEmbeddingsTests.TearDown;
begin
  FreeAndNil(FEmbeddings);
  FreeAndNil(FConnection);
  CheckSynchronize;
end;

procedure TIntelligenceEmbeddingsTests.HandleEmbeddings(Sender: TObject; const ATexts: TArray<string>; const AEmbeddings: TEmbeddings);
var
  LCtx: string;
begin
  Inc(FEventCount);
  FReceivedTexts := Copy(ATexts);
  FReceived := AEmbeddings;
  if not FEmbeddings.Context.IsEmpty then
    LCtx := FEmbeddings.Context.AsString;
  if Length(ATexts) > 0 then
    FCtxPairs := FCtxPairs + [ATexts[0] + '|' + LCtx];
end;

procedure TIntelligenceEmbeddingsTests.EmbedSync_Returns_Vectors;
var
  LResult: TEmbeddings;
begin
  LResult := FEmbeddings.EmbedSync(['alpha', 'beta']);
  Assert.AreEqual(2, Integer(Length(LResult)));
  Assert.AreEqual(1.0, LResult[0][0], 0.0001);
  Assert.AreEqual(2.0, LResult[1][0], 0.0001);
end;

procedure TIntelligenceEmbeddingsTests.Async_Embed_Fires_OnEmbeddings;
var
  LDeadline: TDateTime;
begin
  FEmbeddings.Asynchronous := True;
  FEmbeddings.Embed(['gamma']);
  LDeadline := Now + (10 / SecsPerDay);
  while FEmbeddings.Busy and (Now < LDeadline) do
    CheckSynchronize(10);
  CheckSynchronize;
  Assert.AreEqual(1, FEventCount);
  Assert.AreEqual(1, Integer(Length(FReceivedTexts)));
  Assert.AreEqual('gamma', FReceivedTexts[0]);
  Assert.AreEqual(1, Integer(Length(FReceived)));
end;

procedure TIntelligenceEmbeddingsTests.Model_Property_Reaches_Service;
begin
  FEmbeddings.Model := 'my-embed-model';
  FEmbeddings.EmbedSync(['x']);
  Assert.AreEqual('my-embed-model', MockEmbedLastModel);
end;

procedure TIntelligenceEmbeddingsTests.Concurrent_Embeds_Correlate_By_Context;
var
  LDeadline: TDateTime;
  LFoundA, LFoundB: Boolean;
  LPair: string;
begin
  FEmbeddings.Asynchronous := True;
  MockEmbedDelayMS := 100;
  try
    FEmbeddings.Embed(TArray<string>.Create('alpha'), 'ctx-a');
    FEmbeddings.Embed(TArray<string>.Create('beta'), 'ctx-b'); // overlaps
    Assert.IsTrue(FEmbeddings.Busy);

    LDeadline := Now + (10 / SecsPerDay);
    while (FEventCount < 2) and (Now < LDeadline) do
      CheckSynchronize(10);
    CheckSynchronize;
  finally
    MockEmbedDelayMS := 0;
  end;

  Assert.AreEqual(2, FEventCount, 'both overlapping embeds completed');
  LFoundA := False;
  LFoundB := False;
  for LPair in FCtxPairs do
  begin
    if LPair = 'alpha|ctx-a' then
      LFoundA := True;
    if LPair = 'beta|ctx-b' then
      LFoundB := True;
  end;
  Assert.IsTrue(LFoundA, 'first embed correlated to its context');
  Assert.IsTrue(LFoundB, 'second embed correlated to its context');
  Assert.IsFalse(FEmbeddings.Busy);
end;

{ TIntelligenceSpeechTests }

procedure TIntelligenceSpeechTests.Setup;
begin
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Provider := 'Mock';
  FTTS := TIntelligenceTextToSpeech.Create(nil);
  FTTS.Connection := FConnection;
  FTTS.Asynchronous := False;
  FTTS.AutoPlay := False; // tests must not make noise or block on a device
  FTTS.OnSpeech := HandleSpeech;
  FTTS.OnError := HandleError;
  FSTT := TIntelligenceSpeechToText.Create(nil);
  FSTT.Connection := FConnection;
  FSTT.Asynchronous := False;
  FSTT.OnTranscription := HandleTranscription;
  FSTT.OnError := HandleError;
  FSpeechEvents := 0;
  FSpeechBytes := 0;
  FSpeechFile := '';
  FTranscripts := nil;
  FErrors := nil;
  MockTTSLastText := '';
  MockTTSLastVoice := '';
  MockSTTLastFile := '';
  MockSTTLastModel := '';
end;

procedure TIntelligenceSpeechTests.TearDown;
begin
  FreeAndNil(FTTS);
  FreeAndNil(FSTT);
  FreeAndNil(FConnection);
  CheckSynchronize;
end;

procedure TIntelligenceSpeechTests.HandleSpeech(Sender: TObject; const AText: string;
  ASpeech: TMemoryStream; const AFileName: string);
begin
  Inc(FSpeechEvents);
  if Assigned(ASpeech) then
    FSpeechBytes := ASpeech.Size;
  FSpeechFile := AFileName;
end;

procedure TIntelligenceSpeechTests.HandleTranscription(Sender: TObject;
  const AFileName, ATranscript: string);
begin
  FTranscripts := FTranscripts + [ATranscript];
end;

procedure TIntelligenceSpeechTests.HandleError(Sender: TObject; AException: Exception);
begin
  FErrors := FErrors + [AException.Message];
end;

function TIntelligenceSpeechTests.WriteTempAudio: string;
begin
  Result := TPath.Combine(TPath.GetTempPath, 'intelligence_test_audio.wav');
  TFile.WriteAllText(Result, 'not really audio, the mock never reads it');
end;

procedure TIntelligenceSpeechTests.SpeakSync_Returns_Audio;
var
  LStream: TMemoryStream;
begin
  LStream := FTTS.SpeakSync('hello there');
  try
    Assert.IsTrue(LStream.Size > 0, 'audio came back');
    Assert.AreEqual('hello there', MockTTSLastText);
  finally
    LStream.Free;
  end;
end;

procedure TIntelligenceSpeechTests.Voice_Falls_Back_To_Provider_Default;
var
  LStream: TMemoryStream;
begin
  LStream := FTTS.SpeakSync('x');
  LStream.Free;
  Assert.AreEqual('mock-voice', MockTTSLastVoice, 'provider default voice used');

  FTTS.Voice := 'chosen-voice';
  LStream := FTTS.SpeakSync('x');
  LStream.Free;
  Assert.AreEqual('chosen-voice', MockTTSLastVoice, 'explicit voice wins');
end;

procedure TIntelligenceSpeechTests.Speak_Saves_To_File;
var
  LPath: string;
begin
  LPath := TPath.Combine(TPath.GetTempPath, 'intelligence_test_speech');
  FTTS.SaveToFile := LPath;
  try
    FTTS.Speak('save me'); // synchronous in this fixture
    Assert.AreEqual(1, FSpeechEvents);
    // the provider's extension is appended when the path has none
    Assert.AreEqual(LPath + '.wav', FSpeechFile);
    Assert.IsTrue(TFile.Exists(FSpeechFile), 'audio written to disk');
    Assert.IsTrue(FSpeechBytes > 0, 'stream still readable in the event');
  finally
    if TFile.Exists(LPath + '.wav') then
      TFile.Delete(LPath + '.wav');
  end;
end;

procedure TIntelligenceSpeechTests.Async_Speak_Fires_OnSpeech;
var
  LDeadline: TDateTime;
begin
  FTTS.Asynchronous := True;
  FTTS.Speak('async words');
  LDeadline := Now + (10 / SecsPerDay);
  while FTTS.Busy and (Now < LDeadline) do
    CheckSynchronize(10);
  CheckSynchronize;
  Assert.AreEqual(0, Integer(Length(FErrors)), 'no errors');
  Assert.AreEqual(1, FSpeechEvents);
  Assert.AreEqual('async words', MockTTSLastText);
end;

procedure TIntelligenceSpeechTests.TranscribeSync_Returns_Text;
var
  LFile, LText: string;
begin
  LFile := WriteTempAudio;
  try
    LText := FSTT.TranscribeSync(LFile);
    Assert.AreEqual('TRANSCRIPT:intelligence_test_audio.wav', LText);
    Assert.AreEqual(LText, FSTT.LastTranscript);
  finally
    TFile.Delete(LFile);
  end;
end;

procedure TIntelligenceSpeechTests.Transcribe_Model_Falls_Back_To_Default;
var
  LFile: string;
begin
  LFile := WriteTempAudio;
  try
    FSTT.TranscribeSync(LFile);
    Assert.AreEqual('mock-transcribe', MockSTTLastModel, 'provider default model used');
    FSTT.Model := 'my-model';
    FSTT.TranscribeSync(LFile);
    Assert.AreEqual('my-model', MockSTTLastModel, 'explicit model wins');
  finally
    TFile.Delete(LFile);
  end;
end;

procedure TIntelligenceSpeechTests.Async_Transcribe_Fires_OnTranscription;
var
  LFile: string;
  LDeadline: TDateTime;
begin
  LFile := WriteTempAudio;
  try
    FSTT.Asynchronous := True;
    FSTT.Transcribe(LFile);
    LDeadline := Now + (10 / SecsPerDay);
    while FSTT.Busy and (Now < LDeadline) do
      CheckSynchronize(10);
    CheckSynchronize;
    Assert.AreEqual(0, Integer(Length(FErrors)), 'no errors');
    Assert.AreEqual(1, Integer(Length(FTranscripts)));
    Assert.AreEqual('TRANSCRIPT:intelligence_test_audio.wav', FTranscripts[0]);
  finally
    TFile.Delete(LFile);
  end;
end;

procedure TIntelligenceSpeechTests.Transcribe_Missing_File_Raises;
begin
  Assert.WillRaise(
    procedure
    begin
      FSTT.TranscribeSync(TPath.Combine(TPath.GetTempPath, 'no_such_audio_file.wav'));
    end, EIntelligenceError);
end;

procedure TIntelligenceSpeechTests.Unsupported_Provider_Raises;
begin
  FConnection.Provider := 'Mock2'; // chat-only mock
  Assert.WillRaise(
    procedure
    begin
      FTTS.SpeakSync('x');
    end, EIntelligenceError);
  Assert.WillRaise(
    procedure
    begin
      FSTT.TranscribeSync(WriteTempAudio);
    end, EIntelligenceError);
end;

{ TIntelligenceChainTests }

procedure TIntelligenceChainTests.Setup;
begin
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Provider := 'Mock';
  FChat := TIntelligenceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.OnResponse := HandleChatResponse;
  FChat.OnError := HandleError;
  FImageGen := TIntelligenceImageGen.Create(nil);
  FImageGen.Connection := FConnection;
  FImageGen.OnImages := HandleImages;
  FImageGen.OnError := HandleError;
  FImageStage := '';
  FImagePrompt := '';
  FImageCount := 0;
  FErrors := nil;
end;

procedure TIntelligenceChainTests.TearDown;
begin
  FreeAndNil(FImageGen);
  FreeAndNil(FChat);
  FreeAndNil(FConnection);
  CheckSynchronize;
end;

procedure TIntelligenceChainTests.HandleChatResponse(Sender: TObject; const AResponse: TChatResponse);
begin
  // The context tells the handler where it is in the flow and what's next
  if FChat.Context.AsString = 'make-prompt' then
    FImageGen.Generate(AResponse.Content, 'make-image');
end;

procedure TIntelligenceChainTests.HandleImages(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass);
begin
  FImageStage := FImageGen.Context.AsString;
  FImagePrompt := APrompt;
  FImageCount := Length(AImages.data);
end;

procedure TIntelligenceChainTests.HandleError(Sender: TObject; AException: Exception);
begin
  FErrors := FErrors + [AException.Message];
end;

procedure TIntelligenceChainTests.Chat_Response_Chains_Into_Image_Generation;
var
  LDeadline: TDateTime;
begin
  FChat.Send('describe a picture', 'make-prompt');
  LDeadline := Now + (10 / SecsPerDay);
  while (FImageCount = 0) and (Length(FErrors) = 0) and (Now < LDeadline) do
    CheckSynchronize(10);
  CheckSynchronize;

  Assert.AreEqual(0, Integer(Length(FErrors)), 'no errors in the chain');
  Assert.AreEqual('make-image', FImageStage, 'image step saw its own context');
  Assert.AreEqual('ECHO:describe a picture', FImagePrompt,
    'the chat reply became the image prompt');
  Assert.AreEqual(1, FImageCount);
end;

{ TIntelligenceImageGenTests }

procedure TIntelligenceImageGenTests.Setup;
begin
  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Provider := 'Mock';
  FImageGen := TIntelligenceImageGen.Create(nil);
  FImageGen.Connection := FConnection;
  FImageGen.Asynchronous := False;
  FImageGen.OnImages := HandleImages;
  FImageGen.OnError := HandleError;
  FReceivedPrompt := '';
  FReceivedUrls := nil;
  FEventCount := 0;
  FErrors := nil;
end;

procedure TIntelligenceImageGenTests.TearDown;
begin
  FreeAndNil(FImageGen);
  FreeAndNil(FConnection);
  CheckSynchronize;
end;

procedure TIntelligenceImageGenTests.HandleImages(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass);
var
  LData: TDataClass;
begin
  Inc(FEventCount);
  FReceivedPrompt := APrompt;
  // AImages is freed after the event returns - copy what we assert on
  FReceivedUrls := nil;
  for LData in AImages.data do
    FReceivedUrls := FReceivedUrls + [LData.url];
end;

procedure TIntelligenceImageGenTests.HandleError(Sender: TObject; AException: Exception);
begin
  FErrors := FErrors + [AException.Message];
end;

procedure TIntelligenceImageGenTests.GenerateSync_Returns_Images;
var
  LImages: TGeneratedImagesClass;
begin
  FImageGen.N := 2;
  LImages := FImageGen.GenerateSync('a delphi mascot');
  try
    Assert.AreEqual(2, Integer(Length(LImages.data)));
    Assert.AreEqual('mock://image/1', LImages.data[0].url);
    Assert.AreEqual('mock://image/2', LImages.data[1].url);
    Assert.AreEqual('a delphi mascot', MockImageLastPrompt);
  finally
    LImages.Free;
  end;
end;

procedure TIntelligenceImageGenTests.Model_N_Size_Reach_Generator;
var
  LImages: TGeneratedImagesClass;
begin
  FImageGen.Model := 'my-image-model';
  FImageGen.N := 3;
  FImageGen.Size := DALLE512;
  LImages := FImageGen.GenerateSync('x');
  LImages.Free;
  Assert.AreEqual('my-image-model', MockImageLastModel);
  Assert.AreEqual(3, MockImageLastN);
  Assert.IsTrue(MockImageLastSize = DALLE512, 'size reaches the generator');
end;

procedure TIntelligenceImageGenTests.Empty_Model_Uses_Provider_Default;
var
  LImages: TGeneratedImagesClass;
begin
  LImages := FImageGen.GenerateSync('x');
  LImages.Free;
  Assert.AreEqual('mock-image', MockImageLastModel);
end;

procedure TIntelligenceImageGenTests.Async_Generate_Fires_OnImages;
var
  LDeadline: TDateTime;
begin
  FImageGen.Asynchronous := True;
  FImageGen.N := 2;
  FImageGen.Generate('sunset over water');
  LDeadline := Now + (10 / SecsPerDay);
  while FImageGen.Busy and (Now < LDeadline) do
    CheckSynchronize(10);
  CheckSynchronize;
  Assert.AreEqual(1, FEventCount);
  Assert.AreEqual('sunset over water', FReceivedPrompt);
  Assert.AreEqual(2, Integer(Length(FReceivedUrls)));
  Assert.AreEqual('mock://image/1', FReceivedUrls[0]);
end;

procedure TIntelligenceImageGenTests.Unsupported_Provider_Reports_Error;
begin
  FConnection.Provider := 'Mock2'; // chat-only mock
  Assert.WillRaise(
    procedure
    begin
      FImageGen.GenerateSync('x');
    end, EIntelligenceError);
end;

initialization
  TDUnitX.RegisterTestFixture(TIntelligenceRegistryTests);
  TDUnitX.RegisterTestFixture(TIntelligenceConnectionTests);
  TDUnitX.RegisterTestFixture(TIntelligenceChatTests);
  TDUnitX.RegisterTestFixture(TIntelligenceEmbeddingsTests);
  TDUnitX.RegisterTestFixture(TIntelligenceImageGenTests);
  TDUnitX.RegisterTestFixture(TIntelligenceSpeechTests);
  TDUnitX.RegisterTestFixture(TIntelligenceChainTests);

end.
