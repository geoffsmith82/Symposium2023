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
  TestBase.AI;

type
  [TestFixture]
  TIntelligenceLiveTests = class(TBaseAITest)
  public
    [Test]
    procedure OpenAI_Ask_And_GetModels_Smoke;
    [Test]
    procedure OpenAIResponses_ServerSideHistory_Remembers_Across_Turns;
  end;

implementation

uses
  Intelligence.Connection,
  Intelligence.Chat;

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

initialization
  TDUnitX.RegisterTestFixture(TIntelligenceLiveTests);

end.
