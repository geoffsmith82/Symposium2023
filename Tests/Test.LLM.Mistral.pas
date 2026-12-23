unit Test.LLM.Mistral;

interface

uses
  DUnitX.TestFramework,
  uLLM,
  uLLM.Mistral,
  ApiKeyStore,
  TestBase.LLM;

type
  [TestFixture]
  TMistralLLMTests = class(TBaseLLMTests)
  protected
    function CreateLLM: TBaseLLM; override;
    function DefaultModel: string; override;
    function DefaultVisionModel: string; override;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
  end;

implementation

function TMistralLLMTests.DefaultModel: string;
begin
  Result := 'mistral-small-latest';
end;

function TMistralLLMTests.DefaultVisionModel: string;
begin
  Result := 'ministral-14b-latest';
end;

procedure TMistralLLMTests.Setup;
begin
end;

procedure TMistralLLMTests.TearDown;
begin
end;

function TMistralLLMTests.CreateLLM: TBaseLLM;
begin
  Result := TMistral.Create(RequireApiKey('Mistral_APIKey'));
end;

initialization
  TDUnitX.RegisterTestFixture(TMistralLLMTests);

end.

