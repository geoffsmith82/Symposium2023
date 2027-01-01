unit Test.ApiDocs.MCP;

// Checks the MCP server against revisions 2025-06-18 and 2026-07-28 of the
// specification, https://modelcontextprotocol.io/specification, and the weather
// client behind the sample server against https://www.weatherapi.com/docs/.

interface

uses
  DUnitX.TestFramework,
  System.JSON,
  MCP.Attributes,
  MCP.BaseService;

type
  TThingMood = (tmHappy, tmSad);

  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished])}
  TDocMCPService = class(TMCPBaseService)
  protected
    procedure GetCaching(const AMethod: string; AParams: TJSONObject;
      var AMilliseconds: Int64; var AShared: Boolean); override;
  public
    CacheTime: Int64;
    Calls: Integer;
    constructor Create;
    function Process(const ARequest: string): string;
    [MCPTool('listThings', 'Returns data that is an array')]
    function ListThings: TJSONArray;
    [MCPTool('showThing', 'Returns ready-made content')]
    function ShowThing: TJSONArray;
    [MCPTool('sayHello', 'Returns a string')]
    function SayHello: string;
    [MCPTool('whoAsks', 'Describes the client')]
    function WhoAsks: string;
    [MCPTool('repeat', 'Takes one argument of each kind')]
    function RepeatText([MCPParameter('Text')] const Text: string;
      [MCPParameter('Times')] Times: Integer;
      [MCPParameter('Scale', False)] Scale: Double;
      [MCPParameter('Loud', False)] Loud: Boolean;
      [MCPParameter('Mood', False)] Mood: TThingMood;
      [MCPParameter('Big', False)] Big: Int64): string;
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

  // Revision 2026-07-28, which has no handshake
  [TestFixture]
  TMCPStatelessTests = class
  private
    FService: TDocMCPService;
    function Send(const AMethod: string; const AParams: string = ''): string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Discover_Describes_The_Server;
    [Test] procedure Every_Result_Is_Marked_Complete;
    [Test] procedure Only_Lists_And_Resources_Can_Be_Kept;
    [Test] procedure The_Service_Sets_The_Caching_Time;
    [Test] procedure Unsupported_Version_Is_Refused;
    [Test] procedure Incomplete_Meta_Is_Refused;
    [Test] procedure Unknown_Resource_Has_The_New_Code;
    [Test] procedure Removed_Methods_Are_Unknown;
    [Test] procedure Each_Request_Has_Its_Own_Client;
    [Test] procedure Old_Clients_Get_The_Old_Answers;
    [Test] procedure Initialize_Never_Offers_The_New_Revision;
  end;

  [TestFixture]
  TMCPArgumentTests = class
  private
    FService: TDocMCPService;
    function CallWith(const AArguments: string): string;
    procedure CheckRefused(const AArguments, AMessage: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Good_Arguments_Arrive;
    [Test] procedure Optional_Arguments_Can_Be_Left_Out;
    [Test] procedure Missing_Arguments_Are_Refused;
    [Test] procedure Wrong_Arguments_Are_Refused;
    [Test] procedure Arguments_Must_Be_An_Object;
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

procedure TDocMCPService.GetCaching(const AMethod: string; AParams: TJSONObject;
  var AMilliseconds: Int64; var AShared: Boolean);
begin
  if CacheTime = 0 then
    Exit;
  AMilliseconds := CacheTime;
  AShared := AMethod = 'tools/list';
end;

function TDocMCPService.WhoAsks: string;
begin
  Result := ProtocolVersion;
  if Assigned(ClientInfo) then
    Result := Result + ' ' + ClientInfo.GetValue<string>('name');
end;

function TDocMCPService.RepeatText(const Text: string; Times: Integer; Scale: Double;
  Loud: Boolean; Mood: TThingMood; Big: Int64): string;
begin
  Inc(Calls);
  Result := Format('%s|%d|%s|%s|%d|%d', [Text, Times, FloatToStr(Scale, TFormatSettings.Invariant),
    BoolToStr(Loud, True), Ord(Mood), Big]);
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

{ TMCPStatelessTests }

const
  CLIENT_FIELDS = '"io.modelcontextprotocol/clientCapabilities":{},' +
    '"io.modelcontextprotocol/clientInfo":{"name":"New","version":"1"}';
  NEW_META = '"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28",' + CLIENT_FIELDS + '}';

procedure TMCPStatelessTests.Setup;
begin
  FService := TDocMCPService.Create;
end;

procedure TMCPStatelessTests.TearDown;
begin
  FreeAndNil(FService);
end;

// AParams without the braces
function TMCPStatelessTests.Send(const AMethod: string; const AParams: string): string;
begin
  if AParams = '' then
    Result := FService.Process(Request(AMethod, '{' + NEW_META + '}'))
  else
    Result := FService.Process(Request(AMethod, '{' + AParams + ',' + NEW_META + '}'));
end;

procedure TMCPStatelessTests.Discover_Describes_The_Server;
var
  LResponse: string;
begin
  LResponse := Send('server/discover');
  Assert.AreEqual('1', Part(LResponse, 'id'));
  Assert.AreEqual('["2026-07-28","2025-11-25","2025-06-18","2025-03-26","2024-11-05"]',
    Part(LResponse, 'result.supportedVersions'));
  Assert.AreNotEqual('', Part(LResponse, 'result.capabilities.tools'));
  Assert.AreNotEqual('', Part(LResponse, 'result.capabilities.resources'));
  Assert.AreNotEqual('', Part(LResponse, 'result.capabilities.prompts'));
  Assert.AreEqual('"Service used by unit tests"', Part(LResponse, 'result.instructions'));
  Assert.Contains(Part(LResponse, 'result._meta'),
    '"io.modelcontextprotocol/serverInfo":{"name":"Doc","version":"1.0"}');
end;

procedure TMCPStatelessTests.Every_Result_Is_Marked_Complete;

  procedure Check(const AResponse: string);
  begin
    Assert.AreEqual('"complete"', Part(AResponse, 'result.resultType'), AResponse);
    Assert.Contains(Part(AResponse, 'result._meta'), 'serverInfo');
  end;

begin
  Check(Send('server/discover'));
  Check(Send('tools/list'));
  Check(Send('tools/call', '"name":"sayHello"'));
  // A tool that fails has completed as well
  Check(Send('tools/call', '"name":"repeat"'));
  Check(Send('resources/list'));
  Check(Send('resources/read', '"uri":"https://example.com/a"'));
  Check(Send('prompts/list'));
  Check(Send('prompts/get', '"name":"greet","arguments":{"who":"Ann"}'));
end;

procedure TMCPStatelessTests.Only_Lists_And_Resources_Can_Be_Kept;

  procedure Check(const AResponse, ATime, AScope: string);
  begin
    Assert.AreEqual(ATime, Part(AResponse, 'result.ttlMs'), AResponse);
    Assert.AreEqual(AScope, Part(AResponse, 'result.cacheScope'), AResponse);
  end;

begin
  Check(Send('server/discover'), '0', '"private"');
  Check(Send('tools/list'), '0', '"private"');
  Check(Send('resources/list'), '0', '"private"');
  Check(Send('resources/read', '"uri":"https://example.com/a"'), '0', '"private"');
  Check(Send('prompts/list'), '0', '"private"');
  Check(Send('tools/call', '"name":"sayHello"'), '', '');
  Check(Send('prompts/get', '"name":"greet","arguments":{"who":"Ann"}'), '', '');
end;

procedure TMCPStatelessTests.The_Service_Sets_The_Caching_Time;
var
  LResponse: string;
begin
  FService.CacheTime := 5000;
  LResponse := Send('tools/list');
  Assert.AreEqual('5000', Part(LResponse, 'result.ttlMs'));
  Assert.AreEqual('"public"', Part(LResponse, 'result.cacheScope'));
  Assert.AreEqual('"private"', Part(Send('resources/list'), 'result.cacheScope'));
  // The specification does not allow one below 0
  FService.CacheTime := -1;
  Assert.AreEqual('0', Part(Send('tools/list'), 'result.ttlMs'));
end;

procedure TMCPStatelessTests.Unsupported_Version_Is_Refused;
var
  LResponse: string;
begin
  LResponse := FService.Process(Request('tools/call', '{"name":"repeat","arguments":{"text":"a","times":1},' +
    '"_meta":{"io.modelcontextprotocol/protocolVersion":"2099-01-01"}}'));
  Assert.AreEqual('-32022', Part(LResponse, 'error.code'));
  Assert.AreEqual('"2099-01-01"', Part(LResponse, 'error.data.requested'));
  Assert.AreEqual('["2026-07-28","2025-11-25"]', Part(LResponse, 'error.data.supported'));
  Assert.AreEqual(0, FService.Calls);
  // An older revision is not asked for like this, so it must not be offered
  // again to a client that did
  LResponse := FService.Process(Request('tools/list',
    '{"_meta":{"io.modelcontextprotocol/protocolVersion":"2025-11-25",' + CLIENT_FIELDS + '}}'));
  Assert.AreEqual('-32022', Part(LResponse, 'error.code'));
  Assert.AreEqual('["2026-07-28"]', Part(LResponse, 'error.data.supported'));
end;

procedure TMCPStatelessTests.Incomplete_Meta_Is_Refused;
begin
  Assert.AreEqual('-32602', Part(FService.Process(Request('tools/list', '{"_meta":{' + CLIENT_FIELDS + '}}')), 'error.code'));
  Assert.AreEqual('-32602', Part(FService.Process(Request('tools/list',
    '{"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28"}}')), 'error.code'));
  Assert.AreEqual('-32602', Part(FService.Process(Request('server/discover')), 'error.code'));
end;

procedure TMCPStatelessTests.Unknown_Resource_Has_The_New_Code;
begin
  Assert.AreEqual('-32602', Part(Send('resources/read', '"uri":"x://nope"'), 'error.code'));
end;

procedure TMCPStatelessTests.Removed_Methods_Are_Unknown;
begin
  Assert.AreEqual('-32601', Part(Send('ping'), 'error.code'));
  Assert.AreEqual('-32601', Part(Send('getCapabilities'), 'error.code'));
  Assert.AreEqual('-32601', Part(Send('sayHello'), 'error.code'));
  Assert.AreEqual('-32601', Part(Send('subscriptions/listen'), 'error.code'));
end;

procedure TMCPStatelessTests.Each_Request_Has_Its_Own_Client;
const
  WHO = '"name":"whoAsks"';
begin
  FService.Process(Request('initialize', '{"protocolVersion":"2025-06-18","capabilities":{},' +
    '"clientInfo":{"name":"Old","version":"1"}}'));
  Assert.AreEqual('"2026-07-28 New"', Part(Send('tools/call', WHO), 'result.content[0].text'));
  // Without a name it must not get that of the other client
  Assert.AreEqual('"2026-07-28"', Part(FService.Process(Request('tools/call', '{' + WHO +
    ',"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28",' +
    '"io.modelcontextprotocol/clientCapabilities":{}}}')), 'result.content[0].text'));
  Assert.AreEqual('"2025-06-18 Old"', Part(FService.Process(Request('tools/call', '{' + WHO + '}')),
    'result.content[0].text'));
end;

procedure TMCPStatelessTests.Old_Clients_Get_The_Old_Answers;
var
  LResponse: string;
begin
  // They may send a _meta too, for example to ask for progress
  LResponse := FService.Process(Request('tools/list', '{"_meta":{"progressToken":1}}'));
  Assert.AreNotEqual('', Part(LResponse, 'result.tools'));
  Assert.AreEqual('', Part(LResponse, 'result.resultType'));
  Assert.AreEqual('', Part(LResponse, 'result.ttlMs'));
  Assert.AreEqual('', Part(LResponse, 'result._meta'));
  Assert.AreEqual('-32002', Part(FService.Process(Request('resources/read', '{"uri":"x://nope"}')), 'error.code'));
  Assert.AreEqual('{}', Part(FService.Process(Request('ping')), 'result'));
end;

procedure TMCPStatelessTests.Initialize_Never_Offers_The_New_Revision;

  function Offered(const AVersion: string): string;
  begin
    Result := Part(FService.Process(Request('initialize', '{"protocolVersion":"' + AVersion +
      '","capabilities":{},"clientInfo":{"name":"t","version":"1"}}')), 'result.protocolVersion');
  end;

begin
  Assert.AreEqual('"2025-11-25"', Offered('2025-11-25'));
  Assert.AreEqual('"2024-11-05"', Offered('2024-11-05'));
  Assert.AreEqual('"2025-11-25"', Offered('2026-07-28'));
end;

{ TMCPArgumentTests }

procedure TMCPArgumentTests.Setup;
begin
  FService := TDocMCPService.Create;
end;

procedure TMCPArgumentTests.TearDown;
begin
  FreeAndNil(FService);
end;

function TMCPArgumentTests.CallWith(const AArguments: string): string;
begin
  Result := FService.Process(Request('tools/call', '{"name":"repeat","arguments":' + AArguments + '}'));
end;

// The AI sees the text of a failed tool, and can then try again
procedure TMCPArgumentTests.CheckRefused(const AArguments, AMessage: string);
var
  LResponse: string;
begin
  LResponse := CallWith(AArguments);
  Assert.AreEqual('true', Part(LResponse, 'result.isError'), LResponse);
  Assert.Contains(Part(LResponse, 'result.content[0].text'), AMessage);
  Assert.AreEqual(0, FService.Calls, 'the tool must not run: ' + AArguments);
end;

procedure TMCPArgumentTests.Good_Arguments_Arrive;
begin
  Assert.AreEqual('"a|2|1.5|True|1|9000000000"', Part(CallWith(
    '{"text":"a","times":2,"scale":1.5,"loud":true,"mood":"tmSad","big":9000000000}'), 'result.content[0].text'));
  // An AI does put numbers in quotes at times, and 2.0 is a whole number
  Assert.AreEqual('"5|2|1.5|True|0|3"', Part(CallWith(
    '{"text":5,"times":"2","scale":"1.5","loud":"true","big":3.0}'), 'result.content[0].text'));
  // Must not depend on the decimal separator of Windows, or lose the sign
  Assert.AreEqual('"a|-2|-0.25|False|0|0"', Part(CallWith(
    '{"text":"a","times":-2,"scale":-0.25}'), 'result.content[0].text'));
end;

procedure TMCPArgumentTests.Optional_Arguments_Can_Be_Left_Out;
begin
  Assert.AreEqual('"a|1|0|False|0|0"', Part(CallWith('{"text":"a","times":1}'), 'result.content[0].text'));
  Assert.AreEqual('"a|1|0|False|0|0"', Part(CallWith('{"text":"a","times":1,"scale":null,"mood":null}'), 'result.content[0].text'));
end;

procedure TMCPArgumentTests.Missing_Arguments_Are_Refused;
begin
  CheckRefused('{}', 'Missing required argument: text');
  CheckRefused('null', 'Missing required argument: text');
  CheckRefused('{"text":"a"}', 'Missing required argument: times');
  CheckRefused('{"text":null,"times":1}', 'Missing required argument: text');
end;

procedure TMCPArgumentTests.Wrong_Arguments_Are_Refused;
begin
  CheckRefused('{"text":"a","times":"many"}', 'must be a whole number');
  CheckRefused('{"text":"a","times":1.5}', 'must be a whole number');
  CheckRefused('{"text":"a","times":true}', 'must be a whole number');
  CheckRefused('{"text":"a","times":3000000000}', 'must be from -2147483648 to 2147483647');
  CheckRefused('{"text":"a","times":1,"big":1e300}', 'must be a whole number');
  CheckRefused('{"text":"a","times":1,"scale":"big"}', 'must be a number');
  CheckRefused('{"text":"a","times":1,"loud":"maybe"}', 'must be true or false');
  CheckRefused('{"text":"a","times":1,"mood":"angry"}', 'must be one of tmHappy, tmSad');
  CheckRefused('{"text":{"b":1},"times":1}', 'must be text');
end;

procedure TMCPArgumentTests.Arguments_Must_Be_An_Object;
begin
  Assert.AreEqual('-32602', Part(CallWith('[1]'), 'error.code'));
  Assert.AreEqual('-32602', Part(CallWith('"a"'), 'error.code'));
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
  TDUnitX.RegisterTestFixture(TMCPStatelessTests);
  TDUnitX.RegisterTestFixture(TMCPArgumentTests);
  TDUnitX.RegisterTestFixture(TWeatherDocTests);

end.
