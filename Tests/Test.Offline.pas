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

  TToolColor = (tcRed, tcGreen, tcBlue);

  TToolAddress = class
  public
    Street: string;
    City: string;
    Number: Integer;
  end;

  // Exercises the rich parameter marshalling: enums, arrays, nested classes,
  // optional parameters, wire names. NotATool must not be scanned.
  TRichRegistryHost = class
  public
    [FunctionDescription('Sums a list of integers')]
    function SumNumbers([ParamDescription('Numbers to add')] const numbers: TArray<Integer>): string;

    [FunctionDescription('Averages a list of numbers')]
    function Average(const values: TArray<Double>): string;

    [FunctionDescription('Names a colour')]
    [FunctionName('pick_colour')]
    function PickColour(const colour: TToolColor): string;

    [FunctionDescription('Formats a postal address')]
    function FormatAddress(const address: TToolAddress): string;

    [FunctionDescription('Greets someone')]
    function Greet(const name: string; [OptionalParam] const greeting: string): string;

    function NotATool: string;
  end;

  [TestFixture]
  TFunctionRegistryTests = class
  private
    FHost: TRegistryHost;
    FRichHost: TRichRegistryHost;
    FRegistry: TFunctionRegistry;
    function FindTool(ATools: TJSONArray; const AName: string): TJSONObject;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Available_Functions_JSON_Shape;
    [Test] procedure Invoke_Function_With_String_Arguments;
    [Test] procedure Invoke_Unregistered_Function_Raises;
    [Test] procedure RegisterFunction_Unknown_Pointer_Raises;
    [Test] procedure Duplicate_Registration_Raises;
    [Test] procedure RegisterFunctions_Scans_Only_Attributed_Methods;
    [Test] procedure WireName_Attribute_Renames_Tool;
    [Test] procedure Enum_Parameter_Schema_And_Invocation;
    [Test] procedure Integer_Array_Parameter;
    [Test] procedure Double_Array_Parameter;
    [Test] procedure Class_Parameter_Schema_And_Invocation;
    [Test] procedure Optional_Parameter_Not_Required_And_Defaults;
    [Test] procedure Anonymous_Handler_Registration;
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
  Assert.AreEqual(1, Integer(FFrames.Count));
  Assert.AreEqual('{"a":1}', FFrames[0].Value);
  Assert.AreEqual('', FFrames[0].Key);
end;

procedure TSSEParserTests.Multiple_Frames_One_Write;
begin
  Feed('data: one'#10#10'data: two'#10#10'data: three'#10#10);
  Assert.AreEqual(3, Integer(FFrames.Count));
  Assert.AreEqual('one', FFrames[0].Value);
  Assert.AreEqual('two', FFrames[1].Value);
  Assert.AreEqual('three', FFrames[2].Value);
end;

procedure TSSEParserTests.Frame_Split_Across_Writes;
begin
  Feed('data: hel');
  Assert.AreEqual(0, Integer(FFrames.Count), 'No frame until the blank line arrives');
  Feed('lo world'#10);
  Assert.AreEqual(0, Integer(FFrames.Count));
  Feed(#10);
  Assert.AreEqual(1, Integer(FFrames.Count));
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
  Assert.AreEqual(1, Integer(FFrames.Count));
  Assert.AreEqual('caf'#$00E9, FFrames[0].Value);
end;

procedure TSSEParserTests.CRLF_Line_Endings;
begin
  Feed('data: crlf'#13#10#13#10);
  Assert.AreEqual(1, Integer(FFrames.Count));
  Assert.AreEqual('crlf', FFrames[0].Value);
end;

procedure TSSEParserTests.Comments_Are_Ignored;
begin
  Feed(': keep-alive'#10'data: real'#10#10);
  Assert.AreEqual(1, Integer(FFrames.Count));
  Assert.AreEqual('real', FFrames[0].Value);
end;

procedure TSSEParserTests.Event_Names_Are_Captured;
begin
  Feed('event: message_start'#10'data: {"x":1}'#10#10'event: message_stop'#10'data: {}'#10#10);
  Assert.AreEqual(2, Integer(FFrames.Count));
  Assert.AreEqual('message_start', FFrames[0].Key);
  Assert.AreEqual('message_stop', FFrames[1].Key);
end;

procedure TSSEParserTests.MultiLine_Data_Joined_With_LF;
begin
  Feed('data: line1'#10'data: line2'#10#10);
  Assert.AreEqual(1, Integer(FFrames.Count));
  Assert.AreEqual('line1'#10'line2', FFrames[0].Value);
end;

procedure TSSEParserTests.Flush_Dispatches_Trailing_Frame;
begin
  Feed('data: tail'#10);
  Assert.AreEqual(0, Integer(FFrames.Count));
  FSink.Flush;
  Assert.AreEqual(1, Integer(FFrames.Count));
  Assert.AreEqual('tail', FFrames[0].Value);
end;

{ TRegistryHost }

function TRegistryHost.AddNumbers(const a, b: Integer): string;
begin
  Result := IntToStr(a + b);
end;

{ TRichRegistryHost }

function TRichRegistryHost.SumNumbers(const numbers: TArray<Integer>): string;
var
  LSum, N: Integer;
begin
  LSum := 0;
  for N in numbers do
    Inc(LSum, N);
  Result := IntToStr(LSum);
end;

function TRichRegistryHost.Average(const values: TArray<Double>): string;
var
  LSum, V: Double;
begin
  if Length(values) = 0 then
    Exit('0');
  LSum := 0;
  for V in values do
    LSum := LSum + V;
  Result := FloatToStr(LSum / Length(values), TFormatSettings.Invariant);
end;

function TRichRegistryHost.PickColour(const colour: TToolColor): string;
begin
  case colour of
    tcRed: Result := 'red';
    tcGreen: Result := 'green';
    tcBlue: Result := 'blue';
  else
    Result := '?';
  end;
end;

function TRichRegistryHost.FormatAddress(const address: TToolAddress): string;
begin
  Result := Format('%d %s, %s', [address.Number, address.Street, address.City]);
end;

function TRichRegistryHost.Greet(const name, greeting: string): string;
begin
  if greeting = '' then
    Result := 'Hello ' + name
  else
    Result := greeting + ' ' + name;
end;

function TRichRegistryHost.NotATool: string;
begin
  Result := 'not registered';
end;

{ TFunctionRegistryTests }

procedure TFunctionRegistryTests.Setup;
begin
  FHost := TRegistryHost.Create;
  FRichHost := TRichRegistryHost.Create;
  FRegistry := TFunctionRegistry.Create;
  FRegistry.RegisterFunction(@TRegistryHost.AddNumbers, FHost);
end;

procedure TFunctionRegistryTests.TearDown;
begin
  FreeAndNil(FRegistry);
  FreeAndNil(FRichHost);
  FreeAndNil(FHost);
end;

function TFunctionRegistryTests.FindTool(ATools: TJSONArray; const AName: string): TJSONObject;
var
  LItem: TJSONValue;
  LFunc: TJSONObject;
begin
  for LItem in ATools do
    if (LItem as TJSONObject).TryGetValue<TJSONObject>('function', LFunc) and
       (LFunc.GetValue<string>('name', '') = AName) then
      Exit(LFunc);
  Result := nil;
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
    Assert.AreEqual(1, Integer(LTools.Count));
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

procedure TFunctionRegistryTests.RegisterFunction_Unknown_Pointer_Raises;
begin
  // A bogus pointer must fail loudly instead of silently not registering
  Assert.WillRaise(
    procedure
    begin
      FRegistry.RegisterFunction(Pointer(1), FHost);
    end,
    ELLMFunctionError);
end;

procedure TFunctionRegistryTests.Duplicate_Registration_Raises;
begin
  Assert.WillRaise(
    procedure
    begin
      FRegistry.RegisterFunction(@TRegistryHost.AddNumbers, FHost);
    end,
    ELLMFunctionError);
end;

procedure TFunctionRegistryTests.RegisterFunctions_Scans_Only_Attributed_Methods;
begin
  FRegistry.RegisterFunctions(FRichHost);
  // AddNumbers (from Setup) + the five attributed methods; NotATool skipped
  Assert.AreEqual(6, Integer(FRegistry.Count),
    'RegisterFunctions should register exactly the [FunctionDescription] methods');
end;

procedure TFunctionRegistryTests.WireName_Attribute_Renames_Tool;
var
  LTools: TJSONArray;
  LCall: TJSONObject;
  LResult: string;
begin
  FRegistry.RegisterFunctions(FRichHost);
  LTools := FRegistry.GetAvailableFunctionsJSON(False);
  try
    Assert.IsNotNull(FindTool(LTools, 'pick_colour'),
      'The [FunctionName] wire name should be advertised');
    Assert.IsNull(FindTool(LTools, 'PickColour'),
      'The Delphi method name should not leak to the wire');
  finally
    LTools.Free;
  end;

  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'pick_colour');
    LCall.AddPair('arguments', '{"colour": "tcBlue"}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('blue', LResult, 'Invocation by wire name should reach the method');
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Enum_Parameter_Schema_And_Invocation;
var
  LTools: TJSONArray;
  LFunc: TJSONObject;
  LEnum: TJSONArray;
  LCall: TJSONObject;
  LResult: string;
begin
  FRegistry.RegisterFunctions(FRichHost);

  LTools := FRegistry.GetAvailableFunctionsJSON(False);
  try
    LFunc := FindTool(LTools, 'pick_colour');
    Assert.IsNotNull(LFunc);
    LEnum := LFunc.GetValue<TJSONArray>('parameters.properties.colour.enum');
    Assert.IsNotNull(LEnum, 'Enum parameters should advertise their values');
    Assert.AreEqual(3, Integer(LEnum.Count));
    Assert.AreEqual('string', LFunc.GetValue<string>('parameters.properties.colour.type'));
  finally
    LTools.Free;
  end;

  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'pick_colour');
    LCall.AddPair('arguments', '{"colour": "tcGreen"}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('green', LResult);

    // An invalid enum value must raise, not silently coerce
    LCall.RemovePair('arguments').Free;
    LCall.AddPair('arguments', '{"colour": "purple"}');
    Assert.WillRaise(
      procedure
      var
        R: string;
      begin
        FRegistry.InvokeFunction(LCall, R);
      end,
      ELLMFunctionError);
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Integer_Array_Parameter;
var
  LTools: TJSONArray;
  LFunc: TJSONObject;
  LCall: TJSONObject;
  LResult: string;
begin
  FRegistry.RegisterFunctions(FRichHost);

  LTools := FRegistry.GetAvailableFunctionsJSON(False);
  try
    LFunc := FindTool(LTools, 'SumNumbers');
    Assert.AreEqual('array', LFunc.GetValue<string>('parameters.properties.numbers.type'));
    Assert.AreEqual('integer', LFunc.GetValue<string>('parameters.properties.numbers.items.type'));
  finally
    LTools.Free;
  end;

  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'SumNumbers');
    LCall.AddPair('arguments', '{"numbers": [1, 2, 39]}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('42', LResult);
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Double_Array_Parameter;
var
  LCall: TJSONObject;
  LResult: string;
begin
  FRegistry.RegisterFunctions(FRichHost);
  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'Average');
    LCall.AddPair('arguments', '{"values": [1.5, 2.5]}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('2', LResult);
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Class_Parameter_Schema_And_Invocation;
var
  LTools: TJSONArray;
  LFunc: TJSONObject;
  LCall: TJSONObject;
  LResult: string;
begin
  FRegistry.RegisterFunctions(FRichHost);

  LTools := FRegistry.GetAvailableFunctionsJSON(False);
  try
    LFunc := FindTool(LTools, 'FormatAddress');
    Assert.AreEqual('object', LFunc.GetValue<string>('parameters.properties.address.type'),
      'Class parameters should be described as nested object schemas');
    Assert.IsNotNull(LFunc.FindValue('parameters.properties.address.properties.Street'),
      'The nested class schema should describe its fields');
  finally
    LTools.Free;
  end;

  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'FormatAddress');
    LCall.AddPair('arguments',
      '{"address": {"Street": "View St", "City": "Bendigo", "Number": 42}}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('42 View St, Bendigo', LResult,
      'The nested object should be constructed, populated and passed in');
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Optional_Parameter_Not_Required_And_Defaults;
var
  LTools: TJSONArray;
  LFunc: TJSONObject;
  LRequired: TJSONArray;
  LItem: TJSONValue;
  LCall: TJSONObject;
  LResult: string;
  LHasGreeting: Boolean;
begin
  FRegistry.RegisterFunctions(FRichHost);

  LTools := FRegistry.GetAvailableFunctionsJSON(False);
  try
    LFunc := FindTool(LTools, 'Greet');
    LRequired := LFunc.GetValue<TJSONArray>('parameters.required');
    LHasGreeting := False;
    for LItem in LRequired do
      if LItem.Value = 'greeting' then
        LHasGreeting := True;
    Assert.IsFalse(LHasGreeting, '[OptionalParam] parameters must not be required');
  finally
    LTools.Free;
  end;

  LCall := TJSONObject.Create;
  try
    // Missing optional argument becomes the type default
    LCall.AddPair('name', 'Greet');
    LCall.AddPair('arguments', '{"name": "Geoff"}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('Hello Geoff', LResult);

    LCall.RemovePair('arguments').Free;
    LCall.AddPair('arguments', '{"name": "Geoff", "greeting": "G''day"}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('G''day Geoff', LResult);
  finally
    LCall.Free;
  end;
end;

procedure TFunctionRegistryTests.Anonymous_Handler_Registration;
var
  LSchema: TJSONObject;
  LCall: TJSONObject;
  LResult: string;
begin
  LSchema := TJSONObject.ParseJSONValue(
    '{"type":"object","properties":{"msg":{"type":"string"}},"required":["msg"]}') as TJSONObject;
  FRegistry.RegisterFunction('echo', 'Echoes the message back', LSchema,
    function(const AArguments: TJSONObject): string
    begin
      Result := 'echo:' + AArguments.GetValue<string>('msg');
    end);

  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', 'echo');
    LCall.AddPair('arguments', '{"msg": "hi"}');
    FRegistry.InvokeFunction(LCall, LResult);
    Assert.AreEqual('echo:hi', LResult);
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
      Assert.AreEqual(3, Integer(LRequired.Count), 'strict mode requires every property listed in required');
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
  Assert.AreEqual(Double(TEMPERATURE_NOT_SET), LSettings.temperature, 0.0, 'temperature');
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
