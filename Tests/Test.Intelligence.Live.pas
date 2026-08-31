unit Test.Intelligence.Live;

// One gated end-to-end smoke test for the Intelligence component layer:
// a real OpenAI round trip through TIntelligenceConnection + TIntelligenceChat,
// plus a GetModels call. Runs only with RUN_LIVE_API_TESTS=1 and a configured
// chatgpt_apikey.

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  TestBase.AI;

type
  [TestFixture]
  TIntelligenceLiveTests = class(TBaseAITest)
  private
    FChunks: TArray<string>;
    FDoneCount: Integer;
    procedure HandleChunk(Sender: TObject; const AChunk: string; ADone: Boolean);
  public
    [Test]
    procedure OpenAI_Ask_And_GetModels_Smoke;
    [Test]
    procedure OpenAIResponses_ServerSideHistory_Remembers_Across_Turns;
    [Test]
    procedure OpenAIResponses_Streaming_Chunks_Concatenate;
    [Test]
    procedure OpenAIResponses_Streaming_Tool_Loop;
    [Test]
    procedure Speech_RoundTrip_TTS_Then_STT;
  end;

implementation

uses
  Intelligence.Connection,
  Intelligence.Chat,
  Intelligence.Speech;

procedure TIntelligenceLiveTests.OpenAI_Ask_And_GetModels_Smoke;
var
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LModels: TStringList;
  LAnswer: string;
begin
  RequireLiveTests;
  RequireApiKey('chatgpt_apikey');

  LConnection := TIntelligenceConnection.Create(nil);
  LChat := TIntelligenceChat.Create(nil);
  LModels := TStringList.Create;
  try
    LConnection.Provider := 'OpenAI';
    LChat.Connection := LConnection;

    LAnswer := LChat.Ask('Reply with exactly the single word: pong');
    Assert.Contains(LAnswer.ToLower, 'pong', 'live chat round trip');

    LConnection.GetModels(LModels);
    Assert.IsTrue(LModels.Count > 0, 'GetModels returned at least one model');
  finally
    LModels.Free;
    LChat.Free;
    LConnection.Free;
  end;
end;

procedure TIntelligenceLiveTests.OpenAIResponses_ServerSideHistory_Remembers_Across_Turns;
var
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LFork: TIntelligenceChat;
  LSeedHandle: string;
  LAnswer: string;
begin
  RequireLiveTests;
  RequireApiKey('chatgpt_apikey');

  LConnection := TIntelligenceConnection.Create(nil);
  LChat := TIntelligenceChat.Create(nil);
  LFork := TIntelligenceChat.Create(nil);
  try
    LConnection.Provider := 'OpenAIResponses';
    LChat.Connection := LConnection;
    LChat.ServerSideHistory := True;

    LChat.Ask('My magic number is 7. Reply with exactly: OK');
    LSeedHandle := LChat.ConversationHandle;
    Assert.AreNotEqual('', LSeedHandle, 'a stored response id came back');

    // The second turn transmits only this message; the server-side thread
    // (previous_response_id) must supply the context of the first turn
    LAnswer := LChat.Ask('What is my magic number? Reply with just the digit.');
    Assert.Contains(LAnswer, '7', 'server-side conversation carried the context');

    // Fork: a separate session chains off the SEED response without ever
    // having sent (or locally holding) the seed turn itself
    LFork.Connection := LConnection;
    LFork.ServerSideHistory := True;
    LFork.ConversationHandle := LSeedHandle;
    LAnswer := LFork.Ask('What is my magic number? Reply with just the digit.');
    Assert.Contains(LAnswer, '7', 'forked session shares the stored context');
  finally
    LFork.Free;
    LChat.Free;
    LConnection.Free;
  end;
end;

procedure TIntelligenceLiveTests.HandleChunk(Sender: TObject; const AChunk: string; ADone: Boolean);
begin
  if ADone then
    Inc(FDoneCount)
  else
    FChunks := FChunks + [AChunk];
end;

procedure TIntelligenceLiveTests.OpenAIResponses_Streaming_Chunks_Concatenate;
var
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LAssembled, LChunk: string;
begin
  RequireLiveTests;
  RequireApiKey('chatgpt_apikey');
  FChunks := nil;
  FDoneCount := 0;

  LConnection := TIntelligenceConnection.Create(nil);
  LChat := TIntelligenceChat.Create(nil);
  try
    LConnection.Provider := 'OpenAIResponses';
    LChat.Connection := LConnection;
    LChat.Streaming := True;
    LChat.ServerSideHistory := True;
    LChat.OnChunk := HandleChunk;

    LChat.Ask('Count from 1 to 10 as words, comma separated.');

    Assert.IsTrue(Length(FChunks) > 1, 'received multiple SSE chunks');
    Assert.AreEqual(1, FDoneCount, 'done fired exactly once');
    LAssembled := '';
    for LChunk in FChunks do
      LAssembled := LAssembled + LChunk;
    Assert.AreEqual(LChat.LastResponse.Content, LAssembled,
      'chunks concatenate to the final content');
    Assert.AreNotEqual('', LChat.ConversationHandle,
      'streaming still returns the stored response id for chaining');
    Assert.IsTrue(LChat.LastResponse.Total_Tokens > 0, 'usage arrived from the completed event');
  finally
    LChat.Free;
    LConnection.Free;
  end;
end;

procedure TIntelligenceLiveTests.OpenAIResponses_Streaming_Tool_Loop;
var
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
  LToolCalls: Integer;
  LAnswer: string;
  LChunk, LAssembled: string;
begin
  RequireLiveTests;
  RequireApiKey('chatgpt_apikey');
  FChunks := nil;
  FDoneCount := 0;
  LToolCalls := 0;

  LConnection := TIntelligenceConnection.Create(nil);
  LChat := TIntelligenceChat.Create(nil);
  try
    LConnection.Provider := 'OpenAIResponses';
    LChat.Connection := LConnection;
    LChat.Streaming := True;
    LChat.OnChunk := HandleChunk;
    LChat.RegisterFunction('get_vault_code',
      'Returns the current vault access code.',
      '{"type":"object","properties":{},"required":[],"additionalProperties":false}',
      function(const AArguments: TJSONObject): string
      begin
        Inc(LToolCalls);
        Result := '{"code":"ZX-4417"}';
      end);

    LAnswer := LChat.Ask('Call get_vault_code and tell me the code verbatim.');

    Assert.AreEqual(1, LToolCalls, 'the tool was invoked during the streamed turn');
    Assert.Contains(LAnswer, 'ZX-4417', 'the reply relays the tool result');
    // The continuation turn must still stream rather than arrive in one lump
    Assert.IsTrue(Length(FChunks) > 1, 'text streamed while tools were registered');
    LAssembled := '';
    for LChunk in FChunks do
      LAssembled := LAssembled + LChunk;
    Assert.AreEqual(LChat.LastResponse.Content, LAssembled,
      'streamed chunks concatenate to the final content');
    Assert.AreEqual(1, FDoneCount, 'done fired exactly once');
  finally
    LChat.Free;
    LConnection.Free;
  end;
end;

procedure TIntelligenceLiveTests.Speech_RoundTrip_TTS_Then_STT;
const
  SPOKEN = 'The quick brown fox jumps over the lazy dog.';
var
  LConnection: TIntelligenceConnection;
  LTTS: TIntelligenceTextToSpeech;
  LSTT: TIntelligenceSpeechToText;
  LPath, LTranscript: string;
begin
  RequireLiveTests;
  RequireApiKey('chatgpt_apikey');

  LPath := TPath.Combine(TPath.GetTempPath, 'intelligence_live_speech');
  LConnection := TIntelligenceConnection.Create(nil);
  LTTS := TIntelligenceTextToSpeech.Create(nil);
  LSTT := TIntelligenceSpeechToText.Create(nil);
  try
    LConnection.Provider := 'OpenAI';
    LTTS.Connection := LConnection;
    LTTS.Asynchronous := False;
    LTTS.AutoPlay := False; // a test run should stay silent
    LTTS.SaveToFile := LPath;
    LSTT.Connection := LConnection;
    LSTT.Asynchronous := False;

    // Synthesise to a file...
    LTTS.Speak(SPOKEN);
    LPath := LPath + '.mp3';
    Assert.IsTrue(TFile.Exists(LPath), 'speech written to disk');
    Assert.IsTrue(TFile.GetSize(LPath) > 1000, 'audio file has content');

    // ...then read it back with Whisper and check the words survived
    LTranscript := LSTT.TranscribeSync(LPath).ToLower;
    Assert.Contains(LTranscript, 'quick brown fox', 'round trip preserved the words');
  finally
    LSTT.Free;
    LTTS.Free;
    LConnection.Free;
    if TFile.Exists(LPath) then
      TFile.Delete(LPath);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TIntelligenceLiveTests);

end.
