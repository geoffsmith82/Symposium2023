unit Test.ApiDocs.MCP;

// Checks the MCP server against revision 2025-06-18 of the specification,
// https://modelcontextprotocol.io/specification/2025-06-18, and the weather
// client behind the sample server against https://www.weatherapi.com/docs/.

interface

uses
  DUnitX.TestFramework,
  System.JSON,
  MCP.Attributes,
  MCP.BaseService;

type
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished])}
  TDocMCPService = class(TMCPBaseService)
  public
    constructor Create;
    function Process(const ARequest: string): string;
    [MCPTool('listThings', 'Returns data that is an array')]
    function ListThings: TJSONArray;
    [MCPTool('showThing', 'Returns ready-made content')]
    function ShowThing: TJSONArray;
    [MCPTool('sayHello', 'Returns a string')]
    function SayHello: string;
  end;

  [TestFixture]
  TMCPDocTests = class
  private
    FService: TDocMCPService;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Response_Has_The_Same_Id;
    [Test] procedure Notification_Gets_No_Response;
    [Test] procedure Resource_Has_Uri_And_Mime_Type;
    [Test] procedure Listed_Uri_Can_Be_Read;
    [Test] procedure Prompt_Lists_Its_Arguments;
    [Test] procedure Missing_Prompt_Argument_Is_An_Error;
    [Test] procedure Array_Result_Is_Wrapped_In_Text;
    [Test] procedure String_Result_Has_No_Quotes;
    [Test] procedure Unknown_Tool_Is_A_Protocol_Error;
    [Test] procedure Invalid_JSON_Is_A_Parse_Error;
    [Test] procedure Batch_Gets_A_Batch_Of_Responses;
    [Test] procedure Stream_Is_Utf8_And_Stops_At_The_End;
  end;

  [TestFixture]
  TWeatherDocTests = class
  public
    [Test] procedure Failure_Is_Raised;
    [Test] procedure Time_Of_The_Reading_Is_Reported;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Test.LocalServer,
  WeatherAPI;

{ TDocMCPService }

constructor TDocMCPService.Create;
begin
  inherited Create('Doc', '1.0', 'Service used by unit tests');
  FResources.AddElement(TJSONObject.ParseJSONValue('{"id":"r1","name":"One","description":"First",' +
    '"type":"data","url":"https://example.com/a","content_type":"application/json","tags":["x"]}'));
  FResources.AddElement(TJSONObject.ParseJSONValue('{"id":"r2","name":"Two","description":"Second","type":"data"}'));
  FPrompts.AddElement(TJSONObject.ParseJSONValue('{"id":"p1","name":"greet","description":"Greets",' +
    '"prompt_text":"Hello {who} from {place}","variables":[' +
    '{"name":"who","description":"Name","required":true},' +
    '{"name":"place","description":"Place","required":false,"default_value":"Perth"}]}'));
end;

function TDocMCPService.Process(const ARequest: string): string;
begin
  ProcessRequest(ARequest, Result);
end;

function TDocMCPService.ListThings: TJSONArray;
begin
  Result := TJSONObject.ParseJSONValue('[{"id":1,"name":"a"}]') as TJSONArray;
end;

function TDocMCPService.ShowThing: TJSONArray;
begin
  Result := TJSONObject.ParseJSONValue('[{"type":"text","text":"ready"}]') as TJSONArray;
end;

function TDocMCPService.SayHello: string;
begin
  Result := 'hello "you"';
end;

{ TMCPDocTests }

procedure TMCPDocTests.Setup;
begin
  FService := TDocMCPService.Create;
end;

procedure TMCPDocTests.TearDown;
begin
  FreeAndNil(FService);
end;

// The JSON text of one value in AJSON, or '' if it is not there.
function Part(const AJSON, APath: string): string;
var
  LValue, LFound: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AJSON);
  try
    Assert.IsNotNull(LValue, 'not JSON: ' + AJSON);
    LFound := LValue.FindValue(APath);
    if Assigned(LFound) then
      Result := LFound.ToJSON.Replace('\/', '/')
    else
      Result := '';
  finally
    LValue.Free;
  end;
end;

function Request(const AMethod: string; const AParams: string = '{}'): string;
begin
  Result := '{"jsonrpc":"2.0","id":1,"method":"' + AMethod + '","params":' + AParams + '}';
end;

procedure TMCPDocTests.Response_Has_The_Same_Id;
begin
  // A client that sent the number 1 does not recognise the string "1"
  Assert.AreEqual('1', Part(FService.Process(Request('ping')), 'id'));
  Assert.AreEqual('"a"', Part(FService.Process('{"jsonrpc":"2.0","id":"a","method":"ping"}'), 'id'));
  Assert.AreEqual('1', Part(FService.Process(Request('initialize')), 'id'));
  Assert.AreEqual('1', Part(FService.Process(Request('no/such')), 'id'));
end;

procedure TMCPDocTests.Notification_Gets_No_Response;
begin
  Assert.AreEqual('', FService.Process('{"jsonrpc":"2.0","method":"notifications/initialized"}'));
  Assert.AreEqual('', FService.Process('{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}'));
end;

procedure TMCPDocTests.Resource_Has_Uri_And_Mime_Type;
var
  LResponse: string;
begin
  LResponse := FService.Process(Request('resources/list'));
  Assert.AreEqual('{"uri":"https://example.com/a","name":"One","description":"First","mimeType":"application/json"}',
    Part(LResponse, 'result.resources[0]'));
  // uri is required, so one is made up for a resource that has no address
  Assert.AreNotEqual('', Part(LResponse, 'result.resources[1].uri'));
end;

procedure TMCPDocTests.Listed_Uri_Can_Be_Read;
var
  LUri: string;
begin
  LUri := Part(FService.Process(Request('resources/list')), 'result.resources[1].uri');
  Assert.AreNotEqual('', LUri);
  Assert.AreEqual('"Second"', Part(FService.Process(Request('resources/read', '{"uri":' + LUri + '}')),
    'result.contents[0].text'));
end;

procedure TMCPDocTests.Prompt_Lists_Its_Arguments;
var
  LResponse: string;
begin
  LResponse := FService.Process(Request('prompts/list'));
  Assert.AreEqual('{"name":"greet","description":"Greets","arguments":[' +
    '{"name":"who","description":"Name","required":true},' +
    '{"name":"place","description":"Place","required":false}]}', Part(LResponse, 'result.prompts[0]'));
end;

procedure TMCPDocTests.Missing_Prompt_Argument_Is_An_Error;
begin
  Assert.AreEqual('-32602', Part(FService.Process(Request('prompts/get', '{"name":"greet"}')), 'error.code'));
  Assert.AreEqual('"Hello Ann from Perth"', Part(FService.Process(
    Request('prompts/get', '{"name":"greet","arguments":{"who":"Ann"}}')), 'result.messages[0].content.text'));
end;

procedure TMCPDocTests.Array_Result_Is_Wrapped_In_Text;
var
  LResponse: string;
begin
  // Every element of "content" needs a type
  LResponse := FService.Process(Request('tools/call', '{"name":"listThings","arguments":{}}'));
  Assert.AreEqual('"text"', Part(LResponse, 'result.content[0].type'));
  Assert.Contains(Part(LResponse, 'result.content[0].text'), 'name');
  LResponse := FService.Process(Request('tools/call', '{"name":"showThing","arguments":{}}'));
  Assert.AreEqual('"ready"', Part(LResponse, 'result.content[0].text'));
end;

procedure TMCPDocTests.String_Result_Has_No_Quotes;
begin
  Assert.AreEqual('"hello \"you\""', Part(FService.Process(
    Request('tools/call', '{"name":"sayHello","arguments":{}}')), 'result.content[0].text'));
end;

procedure TMCPDocTests.Unknown_Tool_Is_A_Protocol_Error;
begin
  Assert.AreEqual('-32602', Part(FService.Process(
    Request('tools/call', '{"name":"noSuchTool","arguments":{}}')), 'error.code'));
end;

procedure TMCPDocTests.Invalid_JSON_Is_A_Parse_Error;
var
  LResponse: string;
begin
  LResponse := FService.Process('{oops');
  Assert.AreEqual('-32700', Part(LResponse, 'error.code'));
  Assert.DoesNotContain(LResponse, 'Access violation');
end;

procedure TMCPDocTests.Batch_Gets_A_Batch_Of_Responses;
var
  LResponse: string;
begin
  // Revision 2025-03-26, which this server accepts, requires it
  LResponse := FService.Process('[' + Request('ping') +
    ',{"jsonrpc":"2.0","method":"notifications/initialized"},{"jsonrpc":"2.0","id":2,"method":"ping"}]');
  Assert.AreEqual('1', Part(LResponse, '[0].id'));
  Assert.AreEqual('2', Part(LResponse, '[1].id'));
  Assert.AreEqual('', Part(LResponse, '[2]'));
end;

procedure TMCPDocTests.Stream_Is_Utf8_And_Stops_At_The_End;
var
  LInName, LOutName, LText: string;
  LIn, LOut: TextFile;
  LReply: TJSONValue;
begin
  LInName := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.txt');
  LOutName := LInName + '.out';
  // With one wrong code page for both directions raw text survives by luck, so
  // half of it is sent as JSON escapes
  LText := 'Z' + #$00FC + 'rich ' + #$6771 + #$4EAC;
  TFile.WriteAllBytes(LInName, TEncoding.UTF8.GetBytes(
    Request('prompts/get', '{"name":"greet","arguments":{"who":"' + LText + ' \u6771\u4eac"}}') + #10));
  try
    // Redirected handles come with the ANSI code page
    AssignFile(LIn, LInName, 1252);
    Reset(LIn);
    AssignFile(LOut, LOutName, 1252);
    Rewrite(LOut);
    try
      // Returns only because the input ends
      FService.Serve(LIn, LOut);
    finally
      CloseFile(LOut);
      CloseFile(LIn);
    end;
    LReply := TJSONObject.ParseJSONValue(TFile.ReadAllText(LOutName, TEncoding.UTF8));
    try
      Assert.AreEqual('Hello ' + LText + ' ' + #$6771 + #$4EAC + ' from Perth',
        LReply.GetValue<string>('result.messages[0].content.text'));
    finally
      LReply.Free;
    end;
  finally
    TFile.Delete(LInName);
    TFile.Delete(LOutName);
  end;
end;

{ TWeatherDocTests }

function Weather(AStatusCode: Integer; const AReply: string): TWeatherData;
var
  LServer: TLocalServer;
  LAPI: TWeatherAPI;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := AStatusCode;
      Result := AReply;
    end);
  LAPI := TWeatherAPI.Create('k', LServer.URL);
  try
    Result := LAPI.GetCurrentWeather('Perth');
  finally
    LAPI.Free;
    LServer.Free;
  end;
end;

procedure TWeatherDocTests.Failure_Is_Raised;
begin
  // The server turns an exception into a tool result with isError, which is
  // how a client can tell a failure from a weather report
  Assert.WillRaise(
    procedure
    begin
      Weather(400, '{"error":{"code":1006,"message":"No matching location found."}}').Free;
    end, Exception);
end;

procedure TWeatherDocTests.Time_Of_The_Reading_Is_Reported;
var
  LData: TWeatherData;
begin
  LData := Weather(200, '{"location":{"name":"Perth","region":"WA","country":"Australia"},' +
    '"current":{"last_updated":"2026-12-01 09:30","temp_c":31.5,"humidity":20,"wind_kph":9.5,' +
    '"condition":{"text":"Sunny"}}}');
  try
    Assert.AreEqual('2026-12-01 09:30', FormatDateTime('yyyy-mm-dd hh:nn', LData.LastUpdated));
  finally
    LData.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPDocTests);
  TDUnitX.RegisterTestFixture(TWeatherDocTests);

end.
