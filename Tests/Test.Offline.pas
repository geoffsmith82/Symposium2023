unit Test.Offline;

// Offline unit tests for pure logic: the SSE parser used by streaming, the
// RTTI function registry, and schema generation. No network, no API keys.

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAICompatible,
  uLLM.Ollama,
  uLLM.Functions,
  ApiKeyStore,
  uAttributes;

type
  [TestFixture]
  TSSEParserTests = class
  private
    FFrames: TList<TPair<string, string>>;
    FSink: TSSEParserStream;
    procedure Feed(const AText: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Single_Frame;
    [Test] procedure Multiple_Frames_One_Write;
    [Test] procedure Frame_Split_Across_Writes;
    [Test] procedure UTF8_Split_Across_Writes;
    [Test] procedure CRLF_Line_Endings;
    [Test] procedure Comments_Are_Ignored;
    [Test] procedure Event_Names_Are_Captured;
    [Test] procedure MultiLine_Data_Joined_With_LF;
    [Test] procedure Flush_Dispatches_Trailing_Frame;
  end;

  TRegistryHost = class
  public
    [FunctionDescription('Adds two numbers together')]
    function AddNumbers(
      [ParamDescription('First number')] const a: Integer;
      [ParamDescription('Second number')] const b: Integer): string;
  end;

  [TestFixture]
  TFunctionRegistryTests = class
  private
    FHost: TRegistryHost;
    FRegistry: TFunctionRegistry;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Available_Functions_JSON_Shape;
    [Test] procedure Invoke_Function_With_String_Arguments;
    [Test] procedure Invoke_Unregistered_Function_Raises;
  end;

  TFlagModel = class
  public
    Name: string;
    Active: Boolean;
    Count: Int64;
  end;

  [TestFixture]
  TSchemaJSONTests = class
  public
    [Test] procedure Boolean_And_Int64_Fields_Have_Types;
    [Test] procedure Strict_Mode_Enforces_AdditionalProperties_And_Required;
  end;

  [TestFixture]
  TChatSettingsTests = class
  public
    // Regression: a bare local TChatSettings runs the custom Initialize
    // operator, which gets NO automatic zero-fill - uninitialised doubles
    // were sent to providers as stack garbage (Gemini 400'd on topK).
    [Test] procedure Initialize_Zeroes_All_Numeric_Fields;
  end;

  // Round-trips through the platform-encrypted store (DPAPI on Windows)
  // using throwaway names, cleaned up afterwards.
  [TestFixture]
  TApiKeyStoreTests = class
  public
    [Test] procedure ApiKey_RoundTrip;
    [Test] procedure Setting_RoundTrip;
  end;

implementation

{ TSSEParserTests }

procedure TSSEParserTests.Setup;
begin
  FFrames := TList<TPair<string, string>>.Create;
  FSink := TSSEParserStream.Create(
    procedure(const AEventName, AData: string)
    begin
      FFrames.Add(TPair<string, string>.Create(AEventName, AData));
    end);
end;

procedure TSSEParserTests.TearDown;
begin
  FreeAndNil(FSink);
  FreeAndNil(FFrames);
end;

procedure TSSEParserTests.Feed(const AText: string);
var
  LBytes: TBytes;
begin
  LBytes := TEncoding.UTF8.GetBytes(AText);
  if Length(LBytes) > 0 then
    FSink.Write(LBytes[0], Length(LBytes));
end;

procedure TSSEParserTests.Single_Frame;
begin
  Feed('data: {"a":1}'#10#10);
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('{"a":1}', FFrames[0].Value);
  Assert.AreEqual('', FFrames[0].Key);
end;

procedure TSSEParserTests.Multiple_Frames_One_Write;
begin
  Feed('data: one'#10#10'data: two'#10#10'data: three'#10#10);
  Assert.AreEqual(3, FFrames.Count);
  Assert.AreEqual('one', FFrames[0].Value);
  Assert.AreEqual('two', FFrames[1].Value);
  Assert.AreEqual('three', FFrames[2].Value);
end;

procedure TSSEParserTests.Frame_Split_Across_Writes;
begin
  Feed('data: hel');
  Assert.AreEqual(0, FFrames.Count, 'No frame until the blank line arrives');
  Feed('lo world'#10);
  Assert.AreEqual(0, FFrames.Count);
  Feed(#10);
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('hello world', FFrames[0].Value);
end;

procedure TSSEParserTests.UTF8_Split_Across_Writes;
var
  LBytes: TBytes;
  LMid: Integer;
begin
  // 'café' - the e-acute is a two-byte UTF-8 sequence; split inside it
  LBytes := TEncoding.UTF8.GetBytes('data: caf'#$00E9#10#10);
  LMid := Length(LBytes) - 3; // splits inside the trailing bytes
  FSink.Write(LBytes[0], LMid);
  FSink.Write(LBytes[LMid], Length(LBytes) - LMid);
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('caf'#$00E9, FFrames[0].Value);
end;

procedure TSSEParserTests.CRLF_Line_Endings;
begin
  Feed('data: crlf'#13#10#13#10);
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('crlf', FFrames[0].Value);
end;

procedure TSSEParserTests.Comments_Are_Ignored;
begin
  Feed(': keep-alive'#10'data: real'#10#10);
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('real', FFrames[0].Value);
end;

procedure TSSEParserTests.Event_Names_Are_Captured;
begin
  Feed('event: message_start'#10'data: {"x":1}'#10#10'event: message_stop'#10'data: {}'#10#10);
  Assert.AreEqual(2, FFrames.Count);
  Assert.AreEqual('message_start', FFrames[0].Key);
  Assert.AreEqual('message_stop', FFrames[1].Key);
end;

procedure TSSEParserTests.MultiLine_Data_Joined_With_LF;
begin
  Feed('data: line1'#10'data: line2'#10#10);
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('line1'#10'line2', FFrames[0].Value);
end;

procedure TSSEParserTests.Flush_Dispatches_Trailing_Frame;
begin
  Feed('data: tail'#10);
  Assert.AreEqual(0, FFrames.Count);
  FSink.Flush;
  Assert.AreEqual(1, FFrames.Count);
  Assert.AreEqual('tail', FFrames[0].Value);
end;

{ TRegistryHost }

function TRegistryHost.AddNumbers(const a, b: Integer): string;
begin
  Result := IntToStr(a + b);
end;

{ TFunctionRegistryTests }

procedure TFunctionRegistryTests.Setup;
begin
  FHost := TRegistryHost.Create;
  FRegistry := TFunctionRegistry.Create;
  FRegistry.RegisterFunction(@TRegistryHost.AddNumbers, FHost);
end;

procedure TFunctionRegistryTests.TearDown;
begin
  FreeAndNil(FRegistry);
  FreeAndNil(FHost);
end;

procedure TFunctionRegistryTests.Available_Functions_JSON_Shape;
var
  LTools: TJSONArray;
  LTool: TJSONObject;
  LFunc: TJSONObject;
  LParams: TJSONObject;
  LProps: TJSONObject;
begin
  LTools := FRegistry.GetAvailableFunctionsJSON(False);
  try
    Assert.AreEqual(1, LTools.Count);
    LTool := LTools.Items[0] as TJSONObject;
    Assert.AreEqual('function', LTool.GetValue<string>('type'));
    LFunc := LTool.GetValue<TJSONObject>('function');
    Assert.AreEqual('AddNumbers', LFunc.GetValue<string>('name'));
    Assert.AreEqual('Adds two numbers together', LFunc.GetValue<string>('description'));
    LParams := LFunc.GetValue<TJSONObject>('parameters');
    Assert.AreEqual('object', LParams.GetValue<string>('type'));
    LProps := LParams.GetValue<TJSONObject>('properties');
    Assert.IsNotNull(LProps.GetValue('a'), 'parameter a should be present');
    Assert.IsNotNull(LProps.GetValue('b'), 'parameter b should be present');
    Assert.AreEqual('integer', (LProps.GetValue('a') as TJSONObject).GetValue<string>('type'));
  finally
    LTools.Free;
  end;
end;

procedure TFunctionRegistryTests.Invoke_Function_With_String_Arguments;
var
  LCall: TJSONObject;
  LResult: string;
begin
  // The wire shape used by the OpenAI-compatible providers: arguments is a
  // JSON-encoded string.
  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'AddNumbers');
    LCall.AddPair('arguments', '{"a": 19, "b": 23}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('42', LResult);
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Invoke_Unregistered_Function_Raises;
var
  LCall: TJSONObject;
begin
  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'NoSuchFunction');
    LCall.AddPair('arguments', '{}');
    Assert.WillRaise(
      procedure
      var
        LResult: string;
      begin
        FRegistry.InvokeFunction(LCall, LResult);
      end,
      ELLMFunctionError);
  finally
    LCall.Free;
  end;
end;

{ TSchemaJSONTests }

type
  // Same-unit descendant to reach the protected BuildSchemaJSON
  TLLMAccess = class(TOllama);

procedure TSchemaJSONTests.Boolean_And_Int64_Fields_Have_Types;
var
  LLLM: TOllama;
  LSchema: TJSONObject;
  LProps: TJSONObject;
begin
  LLLM := TOllama.Create;
  try
    LSchema := TLLMAccess(LLLM).BuildSchemaJSON(TFlagModel, False);
    try
      LProps := LSchema.GetValue<TJSONObject>('properties');
      Assert.AreEqual('string', (LProps.GetValue('Name') as TJSONObject).GetValue<string>('type'));
      Assert.AreEqual('boolean', (LProps.GetValue('Active') as TJSONObject).GetValue<string>('type'),
        'Boolean fields must carry type:boolean (OpenAI strict mode rejects typeless properties)');
      Assert.AreEqual('integer', (LProps.GetValue('Count') as TJSONObject).GetValue<string>('type'));
    finally
      LSchema.Free;
    end;
  finally
    LLLM.Free;
  end;
end;

procedure TSchemaJSONTests.Strict_Mode_Enforces_AdditionalProperties_And_Required;
var
  LLLM: TOllama;
  LSchema: TJSONObject;
  LRequired: TJSONArray;
begin
  LLLM := TOllama.Create;
  try
    LSchema := TLLMAccess(LLLM).BuildSchemaJSON(TFlagModel, True);
    try
      Assert.IsFalse(LSchema.GetValue<Boolean>('additionalProperties'),
        'strict mode requires additionalProperties:false');
      LRequired := LSchema.GetValue<TJSONArray>('required');
      Assert.AreEqual(3, LRequired.Count, 'strict mode requires every property listed in required');
    finally
      LSchema.Free;
    end;
  finally
    LLLM.Free;
  end;
end;

{ TChatSettingsTests }

procedure TChatSettingsTests.Initialize_Zeroes_All_Numeric_Fields;
var
  LSettings: TChatSettings;
begin
  Assert.AreEqual(0.0, LSettings.temperature, 0.0, 'temperature');
  Assert.AreEqual(0.0, LSettings.top_p, 0.0, 'top_p');
  Assert.AreEqual(0.0, LSettings.top_k, 0.0, 'top_k');
  Assert.AreEqual(0.0, LSettings.presence_penalty, 0.0, 'presence_penalty');
  Assert.AreEqual(0.0, LSettings.frequency_penalty, 0.0, 'frequency_penalty');
  Assert.AreEqual(0, LSettings.seed, 'seed');
  Assert.AreEqual(0, LSettings.max_tokens, 'max_tokens');
  Assert.AreEqual(1, LSettings.n, 'n defaults to 1');
  Assert.IsFalse(LSettings.json_mode, 'json_mode');
  Assert.IsFalse(LSettings.store, 'store');
  Assert.AreEqual('', LSettings.model, 'model');
  Assert.IsNull(TObject(LSettings.ResponseSchema), 'ResponseSchema');
end;

{ TApiKeyStoreTests }

procedure TApiKeyStoreTests.ApiKey_RoundTrip;
var
  LStore: TApiKeyStore;
  LValue: string;
begin
  LStore := TApiKeyStore.GetInstance;
  LValue := 'test-' + TGUID.NewGuid.ToString;
  LStore.SaveApiKey('unit_test_key', LValue);
  try
    Assert.AreEqual(LValue, LStore.LoadApiKey('unit_test_key'),
      'The encrypted store should round-trip the key');
  finally
    LStore.SaveApiKey('unit_test_key', '');
  end;
end;

procedure TApiKeyStoreTests.Setting_RoundTrip;
var
  LStore: TApiKeyStore;
begin
  LStore := TApiKeyStore.GetInstance;
  LStore.SaveSetting('unit_test_setting', 'hello world');
  try
    Assert.AreEqual('hello world', LStore.LoadSetting('unit_test_setting'));
  finally
    LStore.SaveSetting('unit_test_setting', '');
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSSEParserTests);
  TDUnitX.RegisterTestFixture(TFunctionRegistryTests);
  TDUnitX.RegisterTestFixture(TSchemaJSONTests);
  TDUnitX.RegisterTestFixture(TChatSettingsTests);
  TDUnitX.RegisterTestFixture(TApiKeyStoreTests);

end.
