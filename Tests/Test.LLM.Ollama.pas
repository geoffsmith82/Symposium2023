unit Test.LLM.Ollama;

interface

uses
  DUnitX.TestFramework,
  uLLM,
  uLLM.Ollama,
  ApiKeyStore,
  TestBase.LLM;

type
  // Runs only when live tests are enabled AND the 'OllamaEndpoint' setting is
  // configured in the ApiKeyStore (e.g. http://localhost:11434), since it
  // needs a local Ollama server with the default model pulled.
  [TestFixture]
  TOllamaLLMTests = class(TBaseLLMTests)
  protected
    function CreateLLM: TBaseLLM; override;
    function DefaultModel: string; override;
    function DefaultVisionModel: string; override;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
  end;

implementation

function TOllamaLLMTests.DefaultModel: string;
begin
  Result := ''; // use the provider default
end;

function TOllamaLLMTests.DefaultVisionModel: string;
begin
  Result := ''; // vision depends on the locally pulled model; skip
end;

procedure TOllamaLLMTests.Setup;
begin
end;

procedure TOllamaLLMTests.TearDown;
begin
end;

function TOllamaLLMTests.CreateLLM: TBaseLLM;
begin
  Result := TOllama.Create(RequireSetting('OllamaEndpoint'));
end;

initialization
  TDUnitX.RegisterTestFixture(TOllamaLLMTests);

end.
