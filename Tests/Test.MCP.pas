unit Test.MCP;

// Offline tests for the MCP JSON-RPC service: protocol version negotiation,
// resources/read, prompts/get and tools/list, exercised end-to-end through
// ProcessRequest with no transport involved.

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.JSON,
  MCP.BaseService;

type
  // Exposes the protected request pipeline and seed data for testing
  TTestMCPService = class(TMCPBaseService)
  public
    constructor Create;
    procedure Process(const ARequest: string; out AResponse: string);
    procedure SeedData;
  end;

  [TestFixture]
  TMCPServiceTests = class
  private
    FService: TTestMCPService;
    function Call(const AMethod, AParamsJSON: string): TJSONObject;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Initialize_Echoes_Known_Protocol_Version;
    [Test] procedure Initialize_Offers_Latest_For_Unknown_Version;
    [Test] procedure Tools_List_Returns_Tools_Array;
    [Test] procedure Resources_Read_Falls_Back_To_Description;
    [Test] procedure Resources_Read_Unknown_Uri_Returns_Error;
    [Test] procedure Prompts_Get_Substitutes_Variables;
    [Test] procedure Prompts_Get_Unknown_Name_Returns_Error;
  end;

implementation

{ TTestMCPService }

constructor TTestMCPService.Create;
begin
  inherited Create('TestService', '1.0', 'Service used by unit tests');
end;

procedure TTestMCPService.Process(const ARequest: string; out AResponse: string);
begin
  ProcessRequest(ARequest, AResponse);
end;

procedure TTestMCPService.SeedData;
var
  LResource: TJSONObject;
  LPrompt: TJSONObject;
begin
  LResource := TJSONObject.Create;
  LResource.AddPair('id', 'res-1');
  LResource.AddPair('name', 'Greeting resource');
  LResource.AddPair('description', 'A friendly greeting');
  LResource.AddPair('url', 'memory://greeting');
  FResources.AddElement(LResource);

  LPrompt := TJSONObject.Create;
  LPrompt.AddPair('id', 'prompt-1');
  LPrompt.AddPair('name', 'greet');
  LPrompt.AddPair('description', 'Greets someone by name');
  LPrompt.AddPair('prompt_text', 'Hello {name}, welcome to {place}!');
  FPrompts.AddElement(LPrompt);
end;

{ TMCPServiceTests }

procedure TMCPServiceTests.Setup;
begin
  FService := TTestMCPService.Create;
  FService.SeedData;
end;

procedure TMCPServiceTests.TearDown;
begin
  FService := nil; // TInterfacedObject descendant; drop our reference
end;

function TMCPServiceTests.Call(const AMethod, AParamsJSON: string): TJSONObject;
var
  LRequest: string;
  LResponse: string;
begin
  LRequest := '{"jsonrpc":"2.0","id":"1","method":"' + AMethod + '"';
  if AParamsJSON <> '' then
    LRequest := LRequest + ',"params":' + AParamsJSON;
  LRequest := LRequest + '}';
  FService.Process(LRequest, LResponse);
  Result := TJSONObject.ParseJSONValue(LResponse) as TJSONObject;
  Assert.IsNotNull(Result, 'Response should be valid JSON');
end;

procedure TMCPServiceTests.Initialize_Echoes_Known_Protocol_Version;
var
  LResp: TJSONObject;
begin
  LResp := Call('initialize', '{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"test","version":"1"}}');
  try
    Assert.AreEqual('2025-03-26', LResp.GetValue<string>('result.protocolVersion'),
      'A known protocol revision should be echoed back');
  finally
    LResp.Free;
  end;
end;

procedure TMCPServiceTests.Initialize_Offers_Latest_For_Unknown_Version;
var
  LResp: TJSONObject;
begin
  LResp := Call('initialize', '{"protocolVersion":"2099-01-01","capabilities":{},"clientInfo":{"name":"test","version":"1"}}');
  try
    Assert.AreEqual(MCP_LATEST_HANDSHAKE_VERSION, LResp.GetValue<string>('result.protocolVersion'),
      'An unknown revision should be answered with the newest that has a handshake');
  finally
    LResp.Free;
  end;
end;

procedure TMCPServiceTests.Tools_List_Returns_Tools_Array;
var
  LResp: TJSONObject;
  LTools: TJSONArray;
begin
  LResp := Call('tools/list', '');
  try
    Assert.IsTrue(LResp.TryGetValue<TJSONArray>('result.tools', LTools),
      'tools/list should return a tools array');
  finally
    LResp.Free;
  end;
end;

procedure TMCPServiceTests.Resources_Read_Falls_Back_To_Description;
var
  LResp: TJSONObject;
  LContents: TJSONArray;
  LContent: TJSONObject;
begin
  LResp := Call('resources/read', '{"uri":"memory://greeting"}');
  try
    Assert.IsTrue(LResp.TryGetValue<TJSONArray>('result.contents', LContents),
      'resources/read should return contents');
    Assert.AreEqual(1, Integer(LContents.Count));
    LContent := LContents.Items[0] as TJSONObject;
    Assert.AreEqual('memory://greeting', LContent.GetValue<string>('uri'));
    Assert.AreEqual('text/plain', LContent.GetValue<string>('mimeType'));
    Assert.AreEqual('A friendly greeting', LContent.GetValue<string>('text'),
      'With no readable file the resource description is served');
  finally
    LResp.Free;
  end;
end;

procedure TMCPServiceTests.Resources_Read_Unknown_Uri_Returns_Error;
var
  LResp: TJSONObject;
begin
  LResp := Call('resources/read', '{"uri":"memory://nope"}');
  try
    Assert.AreEqual(-32002, LResp.GetValue<Integer>('error.code'),
      'Unknown resource should return the resource-not-found error code');
  finally
    LResp.Free;
  end;
end;

procedure TMCPServiceTests.Prompts_Get_Substitutes_Variables;
var
  LResp: TJSONObject;
  LMessages: TJSONArray;
  LText: string;
begin
  LResp := Call('prompts/get', '{"name":"greet","arguments":{"name":"Geoff","place":"Bendigo"}}');
  try
    Assert.IsTrue(LResp.TryGetValue<TJSONArray>('result.messages', LMessages));
    Assert.AreEqual(1, Integer(LMessages.Count));
    LText := (LMessages.Items[0] as TJSONObject).GetValue<string>('content.text');
    Assert.AreEqual('Hello Geoff, welcome to Bendigo!', LText,
      'Prompt {variables} should be substituted from arguments');
  finally
    LResp.Free;
  end;
end;

procedure TMCPServiceTests.Prompts_Get_Unknown_Name_Returns_Error;
var
  LResp: TJSONObject;
begin
  LResp := Call('prompts/get', '{"name":"nope"}');
  try
    Assert.AreEqual(-32602, LResp.GetValue<Integer>('error.code'));
  finally
    LResp.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPServiceTests);

end.
