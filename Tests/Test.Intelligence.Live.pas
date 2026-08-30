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

initialization
  TDUnitX.RegisterTestFixture(TIntelligenceLiveTests);

end.
