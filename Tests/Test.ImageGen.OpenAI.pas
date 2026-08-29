unit Test.ImageGen.OpenAI;

interface

uses
  DUnitX.TestFramework,
  uImageGeneration,
  uImageGeneration.OpenAI,
  ApiKeyStore,
  TestBase.ImageGen;

type
  [TestFixture]
  TOpenAIImageGenTests = class(TBaseImageGenTests)
  protected
    function CreateImageGen: TBaseImageGeneration; override;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
  end;

implementation

procedure TOpenAIImageGenTests.Setup;
begin

end;

procedure TOpenAIImageGenTests.TearDown;
begin

end;

function TOpenAIImageGenTests.CreateImageGen: TBaseImageGeneration;
begin
  Result := TImageGenerationOpenAI.Create(RequireApiKey('chatgpt_apikey'));
end;

initialization
  TDUnitX.RegisterTestFixture(TOpenAIImageGenTests);

end.
