unit Test.ApiDocs.Providers;

// Checks the smaller LLM and image providers against their published
// documentation, read on 2026-12-23. No network and no API key: the provider
// is played by TLocalServer.
//
//   DeepSeek     https://api-docs.deepseek.com/guides/thinking_mode
//                https://api-docs.deepseek.com/api/create-chat-completion
//   Mistral      https://docs.mistral.ai/openapi.yaml
//                https://docs.mistral.ai/resources/error-glossary
//   Groq         https://console.groq.com/docs/structured-outputs
//   xAI          https://docs.grok.com/developers/rest-api-reference/inference/chat-completions
//   OpenRouter   https://openrouter.ai/docs/api_reference/errors-and-debugging
//   HuggingFace  https://huggingface.co/docs/inference-providers/en/index
//   Replicate    https://replicate.com/docs/reference/http
//   Recraft      https://www.recraft.ai/docs/api-reference/appendix

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TProviderDocTests = class
  public
    [Test] procedure DeepSeek_Tools_Turn_Thinking_Off;
    [Test] procedure DeepSeek_Uses_Its_Documented_Names;
    [Test] procedure Mistral_Seed_Is_Random_Seed;
    [Test] procedure Mistral_Errors_Carry_The_Detail;
    [Test] procedure Token_Limit_Uses_The_Current_Name;
    [Test] procedure Groq_Does_Not_Stream_Structured_Output;
    [Test] procedure Groq_Refuses_Structured_Output_With_Tools;
    [Test] procedure XAI_Default_Image_Model_Is_Current;
    [Test] procedure HuggingFace_Uses_The_Router;
    [Test] procedure Error_Inside_A_200_Is_Raised;
    [Test] procedure Error_During_A_Stream_Is_Raised;
  end;

  [TestFixture]
  TReplicateDocTests = class
  public
    [Test] procedure Completion_Returns_The_Output;
    [Test] procedure Failed_Prediction_Is_Raised_At_Once;
    [Test] procedure Model_Without_A_Version_Does_Not_Break_The_List;
  end;

  [TestFixture]
  TRecraftDocTests = class
  public
    [Test] procedure Size_Is_Always_A_Ratio;
    [Test] procedure Raster_Output_Is_Png;
    [Test] procedure Style_Is_Only_Sent_To_V2_And_V3;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Diagnostics,
  System.Generics.Collections,
  Test.LocalServer,
  uLLM,
  uLLM.Functions,
  uLLM.OpenAICompatible,
  uLLM.DeepSeek,
  uLLM.Mistral,
  uLLM.Groq,
  uLLM.X.Ai,
  uLLM.OpenRouter,
  uLLM.HuggingFace,
  uLLM.Ollama,
  uLLM.Replicate,
  uDALLe2.DTO,
  uImageGeneration,
  uImageGeneration.Recraft,
  uImageGeneration.Replicate,
  Intelligence.Providers,
  Intelligence.Providers.Builtin;

type
  // Reaches the protected members the tests look at
  TOpenLLM = class(TOpenAICompatibleLLM);

  TLocalMistral = class(TMistral)
  public
    URL: string;
    function BaseURL: string; override;
  end;

  TLocalGroq = class(TGroqLLM)
  public
    URL: string;
    function BaseURL: string; override;
  end;

  TSample = class
  public
    Name: string;
  end;

function TLocalMistral.BaseURL: string;
begin
  Result := URL;
end;

function TLocalGroq.BaseURL: string;
begin
  Result := URL;
end;

function UserMessage: TObjectList<TChatMessage>;
var
  LMessage: TChatMessage;
begin
  Result := TObjectList<TChatMessage>.Create;
  LMessage := TChatMessage.Create;
  LMessage.Role := 'user';
  LMessage.Content := 'go';
  Result.Add(LMessage);
end;

procedure RegisterPing(ALLM: TBaseLLM);
begin
  ALLM.Functions.RegisterFunction('ping', 'Answers pong', TJSONObject.ParseJSONValue(
    '{"type":"object","properties":{},"additionalProperties":false}') as TJSONObject,
    function(const AArgs: TJSONObject): string
    begin
      Result := 'pong';
    end);
end;

// The request body ALLM would send. Frees ALLM.
function BodyOf(ALLM: TOpenAICompatibleLLM; const ASettings: TChatSettings; ATools: Boolean = False): string;
var
  LMessages: TObjectList<TChatMessage>;
  LBody: TJSONObject;
begin
  LBody := nil;
  LMessages := UserMessage;
  try
    if ATools then
      RegisterPing(ALLM);
    LBody := TOpenLLM(ALLM).BuildRequestBodyJSON(ASettings, LMessages);
    Result := LBody.ToJSON;
  finally
    LBody.Free;
    LMessages.Free;
    ALLM.Free;
  end;
end;

function Always(AStatusCode: Integer; const AReply: string): TLocalResponder;
begin
  Result :=
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := AStatusCode;
      Result := AReply;
    end;
end;

function MessageOf(const AProc: TProc): string;
begin
  Result := '';
  try
    AProc();
  except
    on E: Exception do
      Result := E.Message;
  end;
end;

{ TProviderDocTests }

procedure TProviderDocTests.DeepSeek_Tools_Turn_Thinking_Off;
var
  LSettings: TChatSettings;
begin
  // Thinking is on by default, and with tools every later request must repeat
  // the reasoning_content of all turns or fail with a 400. The message classes
  // cannot carry that, so thinking has to be off.
  Assert.Contains(BodyOf(TDeepSeek.Create('k'), LSettings, True), '"thinking":{"type":"disabled"}');
  Assert.DoesNotContain(BodyOf(TDeepSeek.Create('k'), LSettings), 'thinking');
  // strict needs the beta address
  Assert.DoesNotContain(BodyOf(TDeepSeek.Create('k'), LSettings, True), '"strict"');
end;

procedure TProviderDocTests.DeepSeek_Uses_Its_Documented_Names;
var
  LSettings: TChatSettings;
  LLLM: TDeepSeek;
begin
  LSettings.user := 'u1';
  Assert.Contains(BodyOf(TDeepSeek.Create('k'), LSettings), '"user_id":"u1"');
  // deepseek-v4-flash is retired; the name is only routed for the time being
  Assert.AreEqual('deepseek-flash', DEFAULT_MODEL_DEEPSEEK);
  LLLM := TDeepSeek.Create('k');
  try
    Assert.AreEqual('/chat/completions', TOpenLLM(LLLM).ChatCompletionsResource);
  finally
    LLLM.Free;
  end;
end;

procedure TProviderDocTests.Mistral_Seed_Is_Random_Seed;
var
  LSettings: TChatSettings;
  LBody: string;
begin
  // Unknown fields are refused: "Extra inputs are not permitted"
  LSettings.seed := 7;
  LSettings.user := 'u1';
  LBody := BodyOf(TMistral.Create('k'), LSettings);
  Assert.Contains(LBody, '"random_seed":7');
  Assert.DoesNotContain(LBody, '"seed"');
  Assert.DoesNotContain(LBody, '"user":');
end;

function MistralError(AStatusCode: Integer; const AReply: string): string;
var
  LServer: TLocalServer;
  LLLM: TLocalMistral;
  LMessages: TObjectList<TChatMessage>;
begin
  LServer := TLocalServer.Create(Always(AStatusCode, AReply));
  LLLM := TLocalMistral.Create('k');
  LMessages := UserMessage;
  try
    LLLM.URL := LServer.URL;
    Result := MessageOf(
      procedure
      var
        LSettings: TChatSettings;
      begin
        LLLM.ChatCompletion(LSettings, LMessages);
      end);
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TProviderDocTests.Mistral_Errors_Carry_The_Detail;
begin
  Assert.Contains(MistralError(401, '{"detail":"Invalid API Key"}'), 'Invalid API Key');
  Assert.Contains(MistralError(422, '{"detail":[{"loc":["body","x"],"msg":"Extra inputs are not permitted"}]}'),
    'Extra inputs are not permitted');
  Assert.Contains(MistralError(400, '{"message":"Invalid model","type":"invalid_model"}'), 'Invalid model');
end;

procedure TProviderDocTests.Token_Limit_Uses_The_Current_Name;
var
  LSettings: TChatSettings;
begin
  LSettings.max_tokens := 9;
  Assert.Contains(BodyOf(TXGrokAI.Create('k'), LSettings), '"max_completion_tokens":9');
  Assert.Contains(BodyOf(TGroqLLM.Create('k'), LSettings), '"max_completion_tokens":9');
  Assert.Contains(BodyOf(TOpenRouter.Create('k'), LSettings), '"max_completion_tokens":9');
  // These document only the old name
  Assert.Contains(BodyOf(TMistral.Create('k'), LSettings), '"max_tokens":9');
  Assert.Contains(BodyOf(TDeepSeek.Create('k'), LSettings), '"max_tokens":9');
end;

procedure TProviderDocTests.Groq_Does_Not_Stream_Structured_Output;
var
  LServer: TLocalServer;
  LLLM: TLocalGroq;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LStreamed: string;
begin
  LServer := TLocalServer.Create(Always(200,
    '{"choices":[{"message":{"role":"assistant","content":"{}"},"finish_reason":"stop"}]}'));
  LLLM := TLocalGroq.Create('k');
  LMessages := UserMessage;
  try
    LLLM.URL := LServer.URL;
    LSettings.ResponseSchema := TSample;
    LSettings.ResponseSchemaName := 'sample';
    LStreamed := '';
    Assert.AreEqual('{}', LLLM.ChatCompletionStream(LSettings, LMessages,
      procedure(const AText: string; ADone: Boolean)
      begin
        LStreamed := LStreamed + AText;
      end).Content);
    Assert.AreEqual('{}', LStreamed);
    Assert.DoesNotContain(LServer.Body(0), '"stream":true');
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TProviderDocTests.Groq_Refuses_Structured_Output_With_Tools;
begin
  Assert.WillRaise(
    procedure
    var
      LSettings: TChatSettings;
    begin
      LSettings.ResponseSchema := TSample;
      BodyOf(TGroqLLM.Create('k'), LSettings, True);
    end, EGroqError);
end;

procedure TProviderDocTests.XAI_Default_Image_Model_Is_Current;
var
  LInfo: TIntelligenceProviderInfo;
begin
  Assert.IsTrue(TIntelligenceProviders.TryGetProvider('xAI', LInfo));
  Assert.AreEqual('grok-imagine-image-2.0', LInfo.DefaultImageModel);
end;

procedure TProviderDocTests.HuggingFace_Uses_The_Router;
var
  LLLM: THuggingFaceLLM;
begin
  LLLM := THuggingFaceLLM.Create('k');
  try
    Assert.AreEqual('https://router.huggingface.co', TOpenLLM(LLLM).BaseURL);
  finally
    LLLM.Free;
  end;
end;

function OllamaError(const AReply: string; AStream: Boolean): string;
var
  LServer: TLocalServer;
  LLLM: TOllama;
  LMessages: TObjectList<TChatMessage>;
begin
  LServer := TLocalServer.Create(Always(200, AReply));
  LLLM := TOllama.Create(LServer.URL);
  LMessages := UserMessage;
  try
    Result := MessageOf(
      procedure
      var
        LSettings: TChatSettings;
      begin
        if AStream then
          LLLM.ChatCompletionStream(LSettings, LMessages, nil)
        else
          LLLM.ChatCompletion(LSettings, LMessages);
      end);
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TProviderDocTests.Error_Inside_A_200_Is_Raised;
begin
  Assert.Contains(OllamaError('{"error":{"code":502,"message":"upstream down"}}', False), 'upstream down');
  Assert.Contains(OllamaError('{"choices":[{"finish_reason":"error","error":{"message":"upstream down"},' +
    '"message":{"role":"assistant","content":"par"}}]}', False), 'upstream down');
end;

procedure TProviderDocTests.Error_During_A_Stream_Is_Raised;
begin
  Assert.Contains(OllamaError('event: x'#10 +
    'data: {"choices":[{"index":0,"delta":{"content":"par"}}]}'#10#10 +
    'data: {"error":{"code":"server_error","message":"upstream down"},' +
    '"choices":[{"index":0,"delta":{"content":""},"finish_reason":"error"}]}'#10#10, True), 'upstream down');
end;

{ TReplicateDocTests }

const
  REPLICATE_MODELS = '{"models":[{"name":"new","latest_version":null},{"name":"m","latest_version":{"id":"v1"}}]}';
  // 'logs' is not among the fields the schema guarantees
  REPLICATE_STARTED = '{"id":"p1","version":"v1","input":{"prompt":"x"},"status":"starting",' +
    '"created_at":"2026-12-23T00:00:00Z","urls":{"cancel":"c","get":"g"}}';

function ReplicateServer(const APrediction: string): TLocalServer;
begin
  Result := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.StartsWith('POST') then
        Result := REPLICATE_STARTED
      else if ARequest.Contains('/collections/') then
        Result := REPLICATE_MODELS
      else
        Result := APrediction;
    end);
end;

procedure TReplicateDocTests.Completion_Returns_The_Output;
var
  LServer: TLocalServer;
  LLLM: TReplicateLLM;
begin
  LServer := ReplicateServer('{"id":"p1","status":"succeeded","output":["Hel","lo"]}');
  LLLM := TReplicateLLM.Create('k', LServer.URL);
  try
    Assert.AreEqual('Hello', LLLM.Completion('hi', 'm'));
    Assert.AreEqual('Bearer k', LServer.Header(0, 'Authorization'));
  finally
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TReplicateDocTests.Failed_Prediction_Is_Raised_At_Once;
var
  LServer: TLocalServer;
  LLLM: TReplicateLLM;
  LWatch: TStopwatch;
begin
  LServer := ReplicateServer('{"id":"p1","status":"failed","error":"out of memory"}');
  LLLM := TReplicateLLM.Create('k', LServer.URL);
  try
    LWatch := TStopwatch.StartNew;
    Assert.Contains(MessageOf(
      procedure
      begin
        LLLM.Completion('hi', 'm');
      end), 'out of memory');
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 5000);
  finally
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TReplicateDocTests.Model_Without_A_Version_Does_Not_Break_The_List;
var
  LServer: TLocalServer;
  LLLM: TReplicateLLM;
  LImages: TImageGenerationReplicate;
begin
  LServer := ReplicateServer('');
  LLLM := TReplicateLLM.Create('k', LServer.URL);
  LImages := TImageGenerationReplicate.Create('k', LServer.URL);
  try
    Assert.AreEqual(2, Integer(LLLM.ModelInfo.Count));
    Assert.AreEqual(2, Integer(LImages.ModelInfo.Count));
  finally
    LImages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

{ TRecraftDocTests }

function RecraftBody(const AModel: string): string;
var
  LServer: TLocalServer;
  LGen: TImageGenerationRecraft;
begin
  LServer := TLocalServer.Create(Always(200, '{"created":1,"data":[]}'));
  LGen := TImageGenerationRecraft.Create('k', LServer.URL);
  try
    LGen.Aspect := iaLandscape16x9;
    LGen.Style := 'Illustration';
    LGen.NegativePrompt := 'text';
    // An empty result is refused, but by then the request has been made
    MessageOf(
      procedure
      begin
        LGen.Generate('x', 1, DALLE1024, AModel).Free;
      end);
    Result := LServer.Body(0).Replace('\/', '/');
  finally
    LGen.Free;
    LServer.Free;
  end;
end;

procedure TRecraftDocTests.Size_Is_Always_A_Ratio;
begin
  // An exact size must be one from the model's own list, so 1024x576 is
  // rejected; a ratio works with every model
  Assert.Contains(RecraftBody('recraftv4_1'), '"size":"16:9"');
  Assert.Contains(RecraftBody('recraftv4_1_pro'), '"size":"16:9"');
  Assert.Contains(RecraftBody('recraftv3'), '"size":"16:9"');
end;

procedure TRecraftDocTests.Raster_Output_Is_Png;
begin
  // The default is WebP, which the VCL cannot show without a codec
  Assert.Contains(RecraftBody('recraftv4_1'), '"image_format":"png"');
  Assert.DoesNotContain(RecraftBody('recraftv4_1_vector'), 'image_format');
end;

procedure TRecraftDocTests.Style_Is_Only_Sent_To_V2_And_V3;
var
  LBody: string;
begin
  LBody := RecraftBody('recraftv4_1');
  Assert.DoesNotContain(LBody, '"style"');
  Assert.DoesNotContain(LBody, '"negative_prompt"');
  LBody := RecraftBody('recraftv3');
  Assert.Contains(LBody, '"style"');
  Assert.Contains(LBody, '"negative_prompt"');
end;

initialization
  TDUnitX.RegisterTestFixture(TProviderDocTests);
  TDUnitX.RegisterTestFixture(TReplicateDocTests);
  TDUnitX.RegisterTestFixture(TRecraftDocTests);

end.
