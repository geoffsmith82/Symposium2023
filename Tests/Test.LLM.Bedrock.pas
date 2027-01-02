unit Test.LLM.Bedrock;

interface

uses
  DUnitX.TestFramework,
  uLLM,
  uLLM.Bedrock,
  ApiKeyStore,
  TestBase.LLM;

type
  [TestFixture]
  TBedrockLLMTests = class(TBaseLLMTests)
  protected
    function CreateLLM: TBaseLLM; override;
    function DefaultModel: string; override;
    function DefaultVisionModel: string; override;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
  end;

implementation

function TBedrockLLMTests.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_BEDROCK;
end;

function TBedrockLLMTests.DefaultVisionModel: string;
begin
  Result := DEFAULT_MODEL_BEDROCK;
end;

procedure TBedrockLLMTests.Setup;
begin
end;

procedure TBedrockLLMTests.TearDown;
begin
end;

function TBedrockLLMTests.CreateLLM: TBaseLLM;
begin
  Result := TBedrock.Create(RequireApiKey('Bedrock_APIKey'), TApiKeyStore.GetInstance.LoadSetting('AWSRegion'));
end;

initialization
  TDUnitX.RegisterTestFixture(TBedrockLLMTests);

end.

