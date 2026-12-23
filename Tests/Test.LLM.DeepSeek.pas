unit Test.LLM.DeepSeek;

interface

uses
  DUnitX.TestFramework,
  uLLM,
  uLLM.DeepSeek,
  ApiKeyStore,
  TestBase.LLM;

type
  [TestFixture]
  TDeepSeekLLMTests = class(TBaseLLMTests)
  protected
    function CreateLLM: TBaseLLM; override;
    function DefaultModel: string; override;
    function DefaultVisionModel: string; override;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    // Vision is not supported by deepseek.com; DefaultVisionModel returns ''
    // and the base Chat_Vision_Test ignores itself.
  end;

implementation

function TDeepSeekLLMTests.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_DEEPSEEK;
end;

function TDeepSeekLLMTests.DefaultVisionModel: string;
begin
  Result := '';
end;

procedure TDeepSeekLLMTests.Setup;
begin
end;

procedure TDeepSeekLLMTests.TearDown;
begin
end;

function TDeepSeekLLMTests.CreateLLM: TBaseLLM;
begin
  Result := TDeepSeek.Create(RequireApiKey('Deepseek_Key'));
end;

initialization
  TDUnitX.RegisterTestFixture(TDeepSeekLLMTests);

end.

