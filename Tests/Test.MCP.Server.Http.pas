unit Test.MCP.Server.Http;

// Our own MCP services at a web address, with our client and with requests
// written by hand. All on this computer, and without an API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Net.HttpClient,
  System.Net.URLClient,
  DUnitX.TestFramework,
  MCP.Attributes,
  MCP.BaseService,
  MCP.Server.Http,
  MCP.Client;

type
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished])}
  TWebService = class(TMCPBaseService)
  private
    FCalls: Integer;
  protected
    procedure ProcessRequest(const RequestStr: string; out ResponseStr: string); override;
  public
    class var Made, Freed: Integer;
    constructor Create;
    destructor Destroy; override;
    [MCPTool('echo', 'Repeats a text')]
    function Echo([MCPParameter('Text')] const Text: string): string;
    [MCPTool('slow', 'Takes half a second')]
    function Slow: string;
    [MCPTool('who', 'Who is asking')]
    function Who: string;
    [MCPTool('calls', 'How often this object was called')]
    function Calls: string;
  end;

  [TestFixture]
  TMCPHttpServerTests = class
  private
    FServer: TMCPHttpServer;
    FClient: TMCPClient;
    FHttp: THTTPClient;
    FLog: string;
    FReply: IHTTPResponse; // to the last Post
    procedure Connect(const AKey: string = '');
    // Returns the body. The status is in FReply.
    function Post(const ABody: string; const AHeaders: array of string; const AType: string = 'application/json'): string;
    // In the newest revision, with the headers that belong to it
    function Modern(const AMethod, AParams: string; const AName: string = ''): string;
    procedure CheckRefused(AStatus, ACode: Integer; const ABody: string);
    procedure CheckStartFails(const AMessage: string);
    // What comes back when the text is sent as it is
    function Raw(const AText: string): string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Our_Client_Can_Use_It;
    [Test] procedure Weather_Server_Runs_On_The_Web;
    [Test] procedure Older_Clients_Can_Use_It;
    [Test] procedure Several_Messages_At_Once;
    [Test] procedure Notifications_Get_No_Answer;
    [Test] procedure Key_Is_Asked_For;
    [Test] procedure Program_Can_Check_Keys_Itself;
    [Test] procedure Network_Needs_A_Good_Key;
    [Test] procedure Only_This_Computer_By_Default;
    [Test] procedure Foreign_Pages_Are_Refused;
    [Test] procedure Allowed_Pages_Can_Use_It;
    [Test] procedure Headers_Have_To_Agree;
    [Test] procedure Failures_Have_Their_Status;
    [Test] procedure Other_Requests_Are_Refused;
    [Test] procedure Large_Messages_Are_Refused;
    [Test] procedure Clients_Do_Not_See_Each_Other;
    [Test] procedure Calls_Go_Side_By_Side;
    [Test] procedure Stop_Waits_For_A_Tool;
    [Test] procedure Can_Be_Started_Again;
    [Test] procedure Address_In_Use_Is_An_Error;
    [Test] procedure Service_That_Cannot_Be_Made;
    [Test] procedure Errors_Of_The_Server_Stay_Inside;
  end;

implementation

uses
  System.Diagnostics,
  System.Threading,
  IdTCPClient,
  IdGlobal,
  Test.MCP.Content,
  MCP.Client.Http;

const
  KEY = 'a key of some length';
  META = '"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}';

{ TWebService }

constructor TWebService.Create;
begin
  inherited Create('Web', '1', 'How to use it');
  TInterlocked.Increment(Made);
end;

destructor TWebService.Destroy;
begin
  TInterlocked.Increment(Freed);
  inherited;
end;

procedure TWebService.ProcessRequest(const RequestStr: string; out ResponseStr: string);
begin
  if RequestStr.Contains('"break"') then
    raise Exception.Create('secret details');
  inherited;
end;

function TWebService.Echo(const Text: string): string;
begin
  Result := Text;
end;

function TWebService.Slow: string;
begin
  Sleep(500);
  Result := 'done';
end;

function TWebService.Who: string;
begin
  Result := '[' + ProtocolVersion + ']';
  if Assigned(ClientInfo) then
    Result := Result + ClientInfo.GetValue<string>('name', '');
end;

function TWebService.Calls: string;
begin
  Inc(FCalls);
  Result := FCalls.ToString;
end;

{ TMCPHttpServerTests }

procedure TMCPHttpServerTests.Setup;
begin
  TWebService.Made := 0;
  TWebService.Freed := 0;
  FLog := '';
  FHttp := THTTPClient.Create;
  FServer := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      Result := TWebService.Create;
    end);
  FServer.OnLog :=
    procedure(AText: string)
    begin
      TMonitor.Enter(FHttp);
      try
        FLog := FLog + AText + #10;
      finally
        TMonitor.Exit(FHttp);
      end;
    end;
end;

procedure TMCPHttpServerTests.TearDown;
begin
  FreeAndNil(FClient);
  FReply := nil;
  FreeAndNil(FServer);
  FreeAndNil(FHttp);
  Assert.AreEqual(TWebService.Made, TWebService.Freed, 'service objects were left');
end;

procedure TMCPHttpServerTests.Connect(const AKey: string);
var
  LSecrets: TArray<string>;
begin
  if AKey <> '' then
    LSecrets := ['Authorization=Bearer ' + AKey];
  FreeAndNil(FClient);
  FClient := TMCPClient.Create(TMCPHttpTransport.Create(FServer.URL, nil, LSecrets), 'Tester', '3');
  FClient.TimeLimit := 20;
  FClient.Open;
end;

function TMCPHttpServerTests.Post(const ABody: string; const AHeaders: array of string; const AType: string): string;
var
  LBody: TBytesStream;
  LHeaders: TNetHeaders;
  LHeader: string;
begin
  LHeaders := [];
  if AType <> '' then
    LHeaders := [TNetHeader.Create('Content-Type', AType)];
  for LHeader in AHeaders do
    LHeaders := LHeaders + [TNetHeader.Create(LHeader.Substring(0, LHeader.IndexOf('=')),
      LHeader.Substring(LHeader.IndexOf('=') + 1))];
  LBody := TBytesStream.Create(TEncoding.UTF8.GetBytes(ABody));
  try
    FReply := FHttp.Post(FServer.URL, LBody, nil, LHeaders);
  finally
    LBody.Free;
  end;
  Result := FReply.ContentAsString(TEncoding.UTF8);
end;

function TMCPHttpServerTests.Modern(const AMethod, AParams, AName: string): string;
var
  LHeaders: TArray<string>;
  LParams: string;
begin
  LHeaders := ['MCP-Protocol-Version=2026-07-28', 'Mcp-Method=' + AMethod];
  if AName <> '' then
    LHeaders := LHeaders + ['Mcp-Name=' + AName];
  LParams := META;
  if AParams <> '' then
    LParams := LParams + ',' + AParams;
  Result := Post('{"jsonrpc":"2.0","id":7,"method":"' + AMethod + '","params":{' + LParams + '}}', LHeaders);
end;

procedure TMCPHttpServerTests.CheckRefused(AStatus, ACode: Integer; const ABody: string);
var
  LValue: TJSONValue;
begin
  Assert.AreEqual(AStatus, FReply.StatusCode, ABody);
  LValue := TJSONObject.ParseJSONValue(ABody);
  try
    Assert.IsNotNull(LValue, ABody);
    Assert.AreEqual(ACode, LValue.GetValue<Integer>('error.code', 0), ABody);
  finally
    LValue.Free;
  end;
end;

procedure TMCPHttpServerTests.CheckStartFails(const AMessage: string);
begin
  try
    FServer.Start;
  except
    on E: Exception do
    begin
      Assert.Contains(E.Message, AMessage);
      Assert.IsFalse(FServer.Active);
      Exit;
    end;
  end;
  Assert.Fail('no error, but expected: ' + AMessage);
end;

function TMCPHttpServerTests.Raw(const AText: string): string;
var
  LClient: TIdTCPClient;
begin
  LClient := TIdTCPClient.Create(nil);
  try
    LClient.Host := '127.0.0.1';
    LClient.Port := FServer.URL.Split([':', '/'])[4].ToInteger;
    LClient.ConnectTimeout := 5000;
    LClient.ReadTimeout := 5000;
    LClient.Connect;
    try
      LClient.IOHandler.Write(AText);
      Result := LClient.IOHandler.AllData;
    except
      on E: Exception do
        Result := E.ClassName; // closed in the middle
    end;
  finally
    LClient.Free;
  end;
end;

procedure TMCPHttpServerTests.Our_Client_Can_Use_It;
var
  LText: string;
begin
  FServer.Start;
  Assert.StartsWith('http://127.0.0.1:', FServer.URL);
  Connect;
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual('Web', FClient.ServerName);
  Assert.AreEqual(4, Integer(Length(FClient.ListTools)));
  LText := 'Z' + #$00FC + 'rich ' + #$6771 + #$4EAC + ' "' + #10;
  Assert.AreEqual(LText, FClient.CallTool('echo', '{"text":"Z\u00fcrich \u6771\u4eac \"\n"}').Text);
  Assert.AreEqual('[2026-07-28]Tester', FClient.CallTool('who').Text);
  try
    FClient.CallTool(#$00FC);
    Assert.Fail('no error');
  except
    on E: EMCPError do
      Assert.Contains(E.Message, 'Unknown tool: ' + #$00FC); // the header was understood
  end;
end;

procedure TMCPHttpServerTests.Weather_Server_Runs_On_The_Web;
var
  LServer: TMCPHttpServer;
begin
  LServer := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      Result := TWeatherServer.Create('k');
    end);
  try
    LServer.Start;
    FClient := TMCPClient.Create(TMCPHttpTransport.Create(LServer.URL));
    FClient.Open;
    Assert.AreEqual(1, Integer(Length(FClient.ListTools)));
    Assert.AreEqual(3, Integer(Length(FClient.ListPrompts)));
    Assert.Contains(FClient.ReadResource(FClient.ListResources[0].Uri)[0].Text, 'sources of weather data');
    Assert.Contains(FClient.GetPrompt('Weather Forecast', ['location=Bendigo', 'temperature=21', 'condition=Sunny',
      'humidity=40', 'wind_speed=12']).Messages[0].Content.Text, 'Temperature: 21' + #$00B0 + 'C');
    FreeAndNil(FClient);
  finally
    LServer.Free;
  end;
end;

procedure TMCPHttpServerTests.Older_Clients_Can_Use_It;
const
  CALL = '{"jsonrpc":"2.0","id":"x","method":"tools/call","params":{"name":"who"}}';
var
  LVersion: string;
begin
  FServer.Start;
  for LVersion in ['2024-11-05', '2025-03-26', '2025-06-18', '2025-11-25'] do
  begin
    Assert.Contains(Post('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"' + LVersion +
      '","capabilities":{},"clientInfo":{"name":"Old","version":"1"}}}', []), '"protocolVersion":"' + LVersion + '"');
    Assert.AreEqual(200, FReply.StatusCode);
    Assert.AreNotEqual('', FReply.HeaderValue['Mcp-Session-Id']);
    Assert.AreEqual('', Post('{"jsonrpc":"2.0","method":"notifications/initialized"}', ['MCP-Protocol-Version=' + LVersion]));
    Assert.AreEqual(202, FReply.StatusCode);
    Assert.Contains(Post(CALL, ['MCP-Protocol-Version=' + LVersion, 'Accept=application/json, text/event-stream']),
      '[' + LVersion + ']');
  end;
  Assert.Contains(Post(CALL, []), '[2025-03-26]');
  CheckRefused(400, -32600, Post(CALL, ['MCP-Protocol-Version=1999-01-01']));
end;

procedure TMCPHttpServerTests.Several_Messages_At_Once;
const
  TWO = '[{"jsonrpc":"2.0","id":1,"method":"ping"},{"jsonrpc":"2.0","id":2,"method":"ping"}]';
begin
  FServer.Start;
  Assert.StartsWith('[', Post(TWO, []));
  CheckRefused(400, -32600, Post(TWO, ['MCP-Protocol-Version=2025-06-18']));
  CheckRefused(400, -32600, Post(TWO, ['MCP-Protocol-Version=2026-07-28']));
end;

procedure TMCPHttpServerTests.Notifications_Get_No_Answer;
begin
  FServer.Start;
  Assert.AreEqual('', Post('{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}',
    ['MCP-Protocol-Version=2026-07-28', 'Mcp-Method=notifications/cancelled']));
  Assert.AreEqual(202, FReply.StatusCode);
  // An answer, though there was no question
  Assert.AreEqual('', Post('{"jsonrpc":"2.0","id":1,"result":{}}', ['MCP-Protocol-Version=2025-06-18']));
  Assert.AreEqual(202, FReply.StatusCode);
end;

procedure TMCPHttpServerTests.Key_Is_Asked_For;
var
  LWrong: string;
begin
  FServer.Key := KEY;
  FServer.Start;
  Connect(KEY);
  Assert.AreEqual('a', FClient.CallTool('echo', '{"text":"a"}').Text);
  CheckRefused(401, -32600, Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', []));
  for LWrong in ['Bearer', 'Bearer ', 'Bearer ' + KEY + 'x', 'Basic ' + KEY, KEY] do
  begin
    CheckRefused(401, -32600, Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', ['Authorization=' + LWrong]));
    Assert.AreEqual('Bearer', FReply.HeaderValue['WWW-Authenticate']);
  end;
  Assert.Contains(Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', ['Authorization=bearer ' + KEY]), '"result"');
  Assert.WillRaiseWithMessageRegex(procedure begin Connect('wrong') end, EMCPError, '401');
  Assert.DoesNotContain(FLog, KEY);
end;

procedure TMCPHttpServerTests.Program_Can_Check_Keys_Itself;
begin
  FServer.OnCheckKey :=
    function(AKey: string): Boolean
    begin
      Result := (AKey = 'first') or (AKey = 'second');
    end;
  FServer.Start;
  Connect('first');
  Connect('second');
  Assert.WillRaiseWithMessageRegex(procedure begin Connect('third') end, EMCPError, '401');
  Assert.WillRaiseWithMessageRegex(procedure begin Connect end, EMCPError, '401');
end;

procedure TMCPHttpServerTests.Network_Needs_A_Good_Key;
begin
  FServer.Address := '0.0.0.0';
  CheckStartFails('needs a key');
  FServer.Key := 'short';
  CheckStartFails('16 characters');
  FServer.Address := '';
  CheckStartFails('16 characters');
  // Not started with a good one, as a firewall would ask the user about it
end;

procedure TMCPHttpServerTests.Only_This_Computer_By_Default;
begin
  Assert.AreEqual('127.0.0.1', FServer.Address);
  FServer.Start;
  Assert.StartsWith('http://127.0.0.1:', FServer.URL);
end;

procedure TMCPHttpServerTests.Foreign_Pages_Are_Refused;
var
  LOrigin: string;
begin
  FServer.AllowedOrigins.Text := 'https://good.example';
  FServer.Start;
  for LOrigin in ['https://evil.example', 'null', 'https://good.example.evil.example', 'http://good.example',
    'http://127.0.0.1'] do
  begin
    CheckRefused(403, -32600, Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', ['Origin=' + LOrigin]));
    Assert.AreEqual('', FReply.HeaderValue['Access-Control-Allow-Origin']);
  end;
end;

procedure TMCPHttpServerTests.Allowed_Pages_Can_Use_It;
var
  LReply: IHTTPResponse;
begin
  FServer.AllowedOrigins.Text := 'https://good.example/';
  FServer.Key := KEY;
  FServer.Start;
  // A browser asks first, without the key
  LReply := FHttp.Options(FServer.URL, nil, [TNetHeader.Create('Origin', 'https://good.example'),
    TNetHeader.Create('Access-Control-Request-Method', 'POST'),
    TNetHeader.Create('Access-Control-Request-Headers', 'authorization,mcp-method')]);
  Assert.AreEqual(204, LReply.StatusCode);
  Assert.AreEqual('https://good.example', LReply.HeaderValue['Access-Control-Allow-Origin']);
  Assert.AreEqual('authorization,mcp-method', LReply.HeaderValue['Access-Control-Allow-Headers']);
  Assert.AreEqual('POST', LReply.HeaderValue['Access-Control-Allow-Methods']);
  Assert.Contains(Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', ['Origin=https://good.example',
    'Authorization=Bearer ' + KEY]), '"result"');
  Assert.AreEqual('https://good.example', FReply.HeaderValue['Access-Control-Allow-Origin']);
  CheckRefused(401, -32600, Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', ['Origin=https://good.example']));
end;

procedure TMCPHttpServerTests.Headers_Have_To_Agree;
const
  V = 'MCP-Protocol-Version=2026-07-28';
  CALL = '{"jsonrpc":"2.0","id":7,"method":"tools/call","params":{' + META + ',"name":"calls"}}';
begin
  FServer.Start;
  Assert.Contains(Post(CALL, [V, 'Mcp-Method=tools/call', 'Mcp-Name=calls']), '"1"');
  Assert.Contains(Post(CALL, [V, 'Mcp-Method=tools/call', 'Mcp-Name==?base64?Y2FsbHM=?=']), '"2"');
  CheckRefused(400, -32020, Post(CALL, ['Mcp-Method=tools/call', 'Mcp-Name=calls']));
  CheckRefused(400, -32020, Post(CALL, ['MCP-Protocol-Version=2025-06-18', 'Mcp-Method=tools/call', 'Mcp-Name=calls']));
  CheckRefused(400, -32020, Post(CALL, [V, 'Mcp-Name=calls']));
  CheckRefused(400, -32020, Post(CALL, [V, 'Mcp-Method=tools/list', 'Mcp-Name=calls']));
  CheckRefused(400, -32020, Post(CALL, [V, 'Mcp-Method=tools/call']));
  CheckRefused(400, -32020, Post(CALL, [V, 'Mcp-Method=tools/call', 'Mcp-Name=Calls']));
  CheckRefused(400, -32020, Post('{"jsonrpc":"2.0","id":7,"method":"ping"}', [V, 'Mcp-Method=ping']));
  // None of these was carried out
  Assert.Contains(Post(CALL, [V, 'Mcp-Method=tools/call', 'Mcp-Name=calls']), '"3"');
  CheckRefused(400, -32020, Modern('resources/read', '"uri":"a"', 'b'));
  CheckRefused(400, -32020, Modern('prompts/get', '"name":"a"', 'b'));
end;

procedure TMCPHttpServerTests.Failures_Have_Their_Status;
const
  FUTURE = '{"jsonrpc":"2.0","id":7,"method":"tools/list","params":{"_meta":{"io.modelcontextprotocol/protocolVersion":"2030-01-01"}}}';
var
  LText: string;
begin
  FServer.Start;
  LText := Modern('nonsense', '');
  CheckRefused(404, -32601, LText);
  Assert.Contains(LText, '"id":7');
  CheckRefused(400, -32022, Post(FUTURE, ['MCP-Protocol-Version=2030-01-01', 'Mcp-Method=tools/list']));
  CheckRefused(200, -32602, Modern('tools/call', '"name":"nonsense"', 'nonsense'));
  CheckRefused(200, -32601, Post('{"jsonrpc":"2.0","id":7,"method":"nonsense"}', ['MCP-Protocol-Version=2025-06-18']));
  CheckRefused(400, -32700, Post('{"jsonrpc":', []));
  CheckRefused(400, -32700, Post('', []));
end;

procedure TMCPHttpServerTests.Other_Requests_Are_Refused;
begin
  FServer.Start;
  FReply := FHttp.Get(FServer.URL);
  CheckRefused(405, -32600, FReply.ContentAsString);
  Assert.AreEqual('POST', FReply.HeaderValue['Allow']);
  FReply := FHttp.Delete(FServer.URL);
  CheckRefused(405, -32600, FReply.ContentAsString);
  FReply := FHttp.Get(FServer.URL + '/more');
  CheckRefused(404, -32600, FReply.ContentAsString);
  // What a form on a web page can send without asking first
  CheckRefused(415, -32600, Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', [], 'text/plain'));
  Assert.StartsWith('HTTP/1.1 415', Raw('POST /mcp HTTP/1.1'#13#10'Host: a'#13#10'Connection: close'#13#10 +
    'Content-Length: 2'#13#10#13#10'{}'));
end;

procedure TMCPHttpServerTests.Large_Messages_Are_Refused;
var
  LText: string;
begin
  FServer.MaxMessageBytes := 200000;
  FServer.Key := KEY;
  FServer.Start;
  LText := '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"echo","arguments":{"text":"' +
    StringOfChar('x', 150000) + '"}}}';
  Assert.Contains(Post(LText, ['Authorization=Bearer ' + KEY]), 'xxxx');
  // Not even read: there is nothing after the headers
  Assert.StartsWith('HTTP/1.1 413', Raw('POST /mcp HTTP/1.1'#13#10'Host: a'#13#10'Content-Length: 200001'#13#10#13#10));
  Assert.StartsWith('HTTP/1.1 413', Raw('POST /mcp HTTP/1.1'#13#10'Host: a'#13#10'Content-Length: 99999999999'#13#10#13#10));
  // In a piece that says it is larger than allowed
  Assert.DoesNotContain(Raw('POST /mcp HTTP/1.1'#13#10'Host: a'#13#10'Authorization: Bearer ' + KEY + #13#10 +
    'Transfer-Encoding: chunked'#13#10#13#10'7FFFFFFF'#13#10), 'HTTP/1.1 200');
  // A stranger may send less
  Assert.DoesNotContain(Raw('POST /mcp HTTP/1.1'#13#10'Host: a'#13#10'Content-Length: 150000'#13#10#13#10), 'HTTP/1.1 200');
  // It is still there
  Assert.Contains(Post('{"jsonrpc":"2.0","id":1,"method":"ping"}', ['Authorization=Bearer ' + KEY]), '"result"');
end;

procedure TMCPHttpServerTests.Clients_Do_Not_See_Each_Other;
begin
  FServer.Start;
  Post('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},' +
    '"clientInfo":{"name":"First","version":"1"}}}', []);
  Assert.DoesNotContain(Post('{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"who"}}', []), 'First');
  Assert.AreEqual(1, TWebService.Made); // though it is the same object
end;

procedure TMCPHttpServerTests.Calls_Go_Side_By_Side;
var
  LWatch: TStopwatch;
  LTasks: TArray<ITask>;
  LDone, I: Integer;
  LPool: TThreadPool;
begin
  FServer.Start;
  Connect;
  LDone := 0;
  LPool := TThreadPool.Create;
  try
    LPool.SetMinWorkerThreads(8);
    LWatch := TStopwatch.StartNew;
    for I := 1 to 8 do
      LTasks := LTasks + [TTask.Run(
        procedure
        begin
          if FClient.CallTool('slow').Text = 'done' then
            TInterlocked.Increment(LDone);
        end, LPool)];
    TTask.WaitForAll(LTasks);
    Assert.AreEqual(8, LDone);
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000, LWatch.ElapsedMilliseconds.ToString);
    Assert.IsTrue((TWebService.Made > 1) and (TWebService.Made <= 8), TWebService.Made.ToString);
  finally
    LTasks := nil;
    LPool.Free;
  end;
end;

procedure TMCPHttpServerTests.Stop_Waits_For_A_Tool;
var
  LText: string;
  LTask: ITask;
begin
  FServer.Start;
  Connect;
  LTask := TTask.Run(
    procedure
    begin
      LText := FClient.CallTool('slow').Text;
    end);
  Sleep(200);
  FServer.Stop;
  Assert.IsFalse(FServer.Active);
  try
    LTask.Wait(5000);
  except
    on E: EAggregateException do; // the connection may close before the answer is out
  end;
  Assert.AreEqual(TWebService.Made, TWebService.Freed);
end;

procedure TMCPHttpServerTests.Can_Be_Started_Again;
begin
  FServer.Start;
  FServer.Start; // does nothing
  Connect;
  FServer.Stop;
  FServer.Stop;
  FServer.Start;
  Connect;
  Assert.AreEqual('a', FClient.CallTool('echo', '{"text":"a"}').Text);
end;

procedure TMCPHttpServerTests.Address_In_Use_Is_An_Error;
var
  LOther: TMCPHttpServer;
begin
  FServer.Start;
  LOther := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      Result := TWebService.Create;
    end);
  try
    LOther.Port := FServer.URL.Split([':', '/'])[4].ToInteger;
    Assert.WillRaise(procedure begin LOther.Start end);
    Assert.IsFalse(LOther.Active);
  finally
    LOther.Free;
  end;
end;

procedure TMCPHttpServerTests.Service_That_Cannot_Be_Made;
begin
  FreeAndNil(FServer);
  FServer := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      raise Exception.Create('no database');
    end);
  CheckStartFails('no database');
end;

procedure TMCPHttpServerTests.Errors_Of_The_Server_Stay_Inside;
var
  LText: string;
begin
  FServer.Start;
  LText := Post('{"jsonrpc":"2.0","id":1,"method":"break"}', []);
  CheckRefused(500, -32603, LText);
  Assert.DoesNotContain(LText, 'secret');
  Assert.Contains(FLog, 'secret details');
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPHttpServerTests);

end.
