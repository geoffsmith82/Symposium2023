unit Test.MCP.Cancel;

// What our MCP servers do when a client gives up on a request
// https://modelcontextprotocol.io/specification/2026-07-28/basic/utilities/cancellation

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Net.HttpClient,
  DUnitX.TestFramework,
  IdTCPClient,
  MCP.Attributes,
  MCP.BaseService,
  MCP.Server.Http;

type
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished])}
  TPatientService = class(TMCPBaseService)
  public
    class var Started, Stopped, Finished: Integer;
    constructor Create;
    [MCPTool('echo', 'Repeats a text')]
    function Echo([MCPParameter('Text')] const Text: string): string;
    [MCPTool('patient', 'Waits for its client, or for some milliseconds')]
    function Patient([MCPParameter('Milliseconds')] Milliseconds: Integer): string;
    [MCPTool('check', 'Looks now and then whether to go on')]
    function Check: string;
    [MCPTool('ask', 'Asks an AI')]
    function Ask([MCPParameter('URL')] const URL: string): string;
  end;

  // As a program that its client started
  [TestFixture]
  TMCPCancelLocalTests = class
  private
    FService: TPatientService;
    // What the server writes when it reads ALines
    function Serve(const ALines: array of string): string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Running_Tool_Is_Stopped;
    [Test] procedure Tool_That_Checks_Is_Stopped;
    [Test] procedure Waiting_Request_Never_Starts;
    [Test] procedure Id_Has_To_Be_The_Same;
    [Test] procedure Odd_Cancellations_Are_Ignored;
    [Test] procedure Initialize_Cannot_Be_Cancelled;
    [Test] procedure One_Of_Several_Is_Left_Out;
    [Test] procedure End_Of_Input_Lets_It_Finish;
    [Test] procedure Nobody_Is_Waited_For_Too_Long;
    [Test] procedure Lost_Output_Ends_It;
    [Test] procedure Request_Of_A_Tool_Is_Stopped;
  end;

  [TestFixture]
  TMCPCancelWebTests = class
  private
    FServer: TMCPHttpServer;
    FHttp: THTTPClient;
    FSocket: TIdTCPClient;
    FLog: string;
    procedure Connect;
    procedure Send(const ABody, AHeaders: string);
    procedure CallOld(const ASession, AId: string; AMilliseconds: Integer = 10000);
    procedure CallNew(AMilliseconds: Integer = 10000);
    function CancelOld(const ASession, AId: string): Integer;
    procedure WaitUntil(var ACounter: Integer; const AWhat: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Closed_Connection_Stops_The_Tool;
    [Test] procedure Service_Is_As_Good_As_New_Afterwards;
    [Test] procedure Older_Client_Sends_A_Message;
    [Test] procedure Older_Client_May_Lose_The_Connection;
    [Test] procedure Other_Clients_Cannot_Cancel_It;
    [Test] procedure Sessions_Are_Different;
    [Test] procedure More_From_The_Client_Is_Not_The_End;
    [Test] procedure Stop_After_The_Client_Left;
  end;

implementation

uses
  System.IOUtils,
  System.Diagnostics,
  IdGlobal,
  System.Net.URLClient,
  uAIRequest,
  uLLM.Ollama,
  Test.LocalServer;

{ TPatientService }

constructor TPatientService.Create;
begin
  inherited Create('Patient', '1', '');
end;

function TPatientService.Echo(const Text: string): string;
begin
  Result := Text;
end;

function TPatientService.Patient(Milliseconds: Integer): string;
begin
  TInterlocked.Increment(Started);
  if Pause(Milliseconds) then
    TInterlocked.Increment(Finished)
  else
    TInterlocked.Increment(Stopped);
  Result := 'patient';
end;

function TPatientService.Check: string;
var
  I: Integer;
begin
  TInterlocked.Increment(Started);
  for I := 1 to 1000 do
  begin
    if IsCancelled then
      TInterlocked.Increment(Stopped);
    CheckCancelled;
    Sleep(10);
  end;
  TInterlocked.Increment(Finished);
end;

function TPatientService.Ask(const URL: string): string;
var
  LLLM: TOllama;
  LOld: TFunc<Boolean>;
begin
  LLLM := TOllama.Create(URL);
  LOld := SetRequestCancelled(IsCancelled);
  try
    try
      Result := LLLM.Completion('hi', 'm');
    except
      on ELLMStopped do
      begin
        TInterlocked.Increment(Stopped);
        raise;
      end;
    end;
  finally
    SetRequestCancelled(LOld);
    LLLM.Free;
  end;
end;

procedure ResetCounters;
begin
  TPatientService.Started := 0;
  TPatientService.Stopped := 0;
  TPatientService.Finished := 0;
end;

function Call(const AId, ATool: string; const AArguments: string = '{}'): string;
begin
  Result := '{"jsonrpc":"2.0","id":' + AId + ',"method":"tools/call","params":{"name":"' + ATool + '","arguments":' + AArguments + '}}';
end;

function Cancel(const AId: string): string;
begin
  Result := '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":' + AId + ',"reason":"changed my mind"}}';
end;

const
  LONG = '{"milliseconds":10000}';

{ TMCPCancelLocalTests }

procedure TMCPCancelLocalTests.Setup;
begin
  ResetCounters;
  FService := TPatientService.Create;
end;

procedure TMCPCancelLocalTests.TearDown;
begin
  FreeAndNil(FService);
end;

function TMCPCancelLocalTests.Serve(const ALines: array of string): string;
var
  LName, LLine, LText: string;
  LIn, LOut: TextFile;
begin
  LName := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.txt');
  LText := '';
  for LLine in ALines do
    LText := LText + LLine + #10;
  TFile.WriteAllText(LName, LText);
  try
    AssignFile(LIn, LName);
    Reset(LIn);
    AssignFile(LOut, LName + '.out');
    Rewrite(LOut);
    try
      FService.Serve(LIn, LOut);
    finally
      CloseFile(LOut);
      CloseFile(LIn);
    end;
    Result := TFile.ReadAllText(LName + '.out');
  finally
    TFile.Delete(LName);
    TFile.Delete(LName + '.out');
  end;
end;

function Answer(const AId, AText: string): string;
begin
  Result := '{"jsonrpc":"2.0","result":{"content":[{"type":"text","text":"' + AText + '"}]},"id":' + AId + '}' + sLineBreak;
end;

procedure TMCPCancelLocalTests.Running_Tool_Is_Stopped;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  Assert.AreEqual(Answer('2', 'a'), Serve([Call('1', 'patient', LONG), Cancel('1'), Call('2', 'echo', '{"text":"a"}')]));
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000);
  Assert.AreEqual(0, TPatientService.Finished);
end;

procedure TMCPCancelLocalTests.Tool_That_Checks_Is_Stopped;
begin
  Assert.AreEqual(Answer('2', 'a'), Serve([Call('1', 'check'), Cancel('1'), Call('2', 'echo', '{"text":"a"}')]));
  Assert.AreEqual(0, TPatientService.Finished);
end;

procedure TMCPCancelLocalTests.Waiting_Request_Never_Starts;
begin
  // The second waits for the first
  Assert.AreEqual(Answer('1', 'patient'), Serve([Call('1', 'patient', '{"milliseconds":300}'), Call('"x"', 'patient', LONG), Cancel('"x"')]));
  Assert.AreEqual(1, TPatientService.Started);
  Assert.AreEqual(1, TPatientService.Finished);
end;

procedure TMCPCancelLocalTests.Id_Has_To_Be_The_Same;
begin
  Assert.AreEqual(Answer('1', 'patient'), Serve([Call('1', 'patient', '{"milliseconds":300}'), Cancel('"1"'), Cancel('2')]));
end;

procedure TMCPCancelLocalTests.Odd_Cancellations_Are_Ignored;
const
  START = '{"jsonrpc":"2.0","method":"notifications/cancelled"';
begin
  // Nor does one that comes too early or too late count for a later request
  Assert.AreEqual(Answer('1', 'a') + Answer('1', 'b'), Serve([Cancel('1'), START + '}', START + ',"params":{}}', START + ',"params":[1]}',
    START + ',"params":{"requestId":null}}', START + ',"params":{"requestId":{"a":1}}}',
    Call('1', 'echo', '{"text":"a"}'), Call('1', 'echo', '{"text":"b"}')]));
end;

procedure TMCPCancelLocalTests.Initialize_Cannot_Be_Cancelled;
begin
  Assert.Contains(Serve([Call('1', 'patient', '{"milliseconds":200}'),
    '{"jsonrpc":"2.0","id":5,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{}}}', Cancel('5')]),
    '"protocolVersion":"2025-11-25"');
end;

procedure TMCPCancelLocalTests.One_Of_Several_Is_Left_Out;
begin
  Assert.AreEqual('[' + Answer('1', 'patient').Trim + ',' + Answer('3', 'c').Trim + ']' + sLineBreak,
    Serve(['[' + Call('1', 'patient', '{"milliseconds":300}') + ',' + Call('2', 'patient', LONG) + ',' +
      Call('3', 'echo', '{"text":"c"}') + ']', Cancel('2')]));
  Assert.AreEqual(1, TPatientService.Started);
end;

procedure TMCPCancelLocalTests.End_Of_Input_Lets_It_Finish;
begin
  // Such as: type requests.txt | WeatherMCPService
  Assert.AreEqual(Answer('1', 'patient') + Answer('2', 'patient'),
    Serve([Call('1', 'patient', '{"milliseconds":300}'), Call('2', 'patient', '{"milliseconds":10}')]));
end;

procedure TMCPCancelLocalTests.Nobody_Is_Waited_For_Too_Long;
var
  LWatch: TStopwatch;
begin
  FService.EndWait := 200;
  LWatch := TStopwatch.StartNew;
  Assert.AreEqual('', Serve([Call('1', 'patient', LONG), Call('2', 'patient', LONG)]));
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000);
  Assert.AreEqual(1, TPatientService.Started);
  Assert.AreEqual(1, TPatientService.Stopped);
  // And it can be used again
  Assert.AreEqual(Answer('1', 'a'), Serve([Call('1', 'echo', '{"text":"a"}')]));
end;

procedure TMCPCancelLocalTests.Lost_Output_Ends_It;
var
  LName: string;
  LIn, LOut: TextFile;
begin
  LName := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.txt');
  TFile.WriteAllText(LName, Call('1', 'echo', '{"text":"a"}') + #10);
  try
    AssignFile(LIn, LName);
    Reset(LIn);
    AssignFile(LOut, LName);
    try
      Assert.WillRaise(procedure begin FService.Serve(LIn, LOut) end, EInOutError); // LOut is not open
      Sleep(100); // the thread that reads ends by itself
    finally
      CloseFile(LIn);
    end;
  finally
    TFile.Delete(LName);
  end;
end;

procedure TMCPCancelLocalTests.Request_Of_A_Tool_Is_Stopped;
var
  LSilent: TLocalServer;
  LRelease: TEvent;
  LWatch: TStopwatch;
begin
  LRelease := TEvent.Create(nil, True, False, '');
  LSilent := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      LRelease.WaitFor(10000);
    end);
  try
    LWatch := TStopwatch.StartNew;
    FService.EndWait := 500; // while it waits for the AI
    Assert.AreEqual('', Serve([Call('1', 'ask', '{"url":"' + LSilent.URL + '"}')]));
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 4000);
    Assert.AreEqual(1, TPatientService.Stopped);
    Assert.AreEqual(1, LSilent.CountOf('POST'));
  finally
    LRelease.SetEvent;
    LSilent.Free;
    LRelease.Free;
  end;
end;

{ TMCPCancelWebTests }

procedure TMCPCancelWebTests.Setup;
begin
  ResetCounters;
  FLog := '';
  FHttp := THTTPClient.Create;
  FServer := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      Result := TPatientService.Create;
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
  FServer.Start;
  Connect;
end;

procedure TMCPCancelWebTests.TearDown;
begin
  FreeAndNil(FSocket);
  FreeAndNil(FServer);
  FreeAndNil(FHttp);
end;

procedure TMCPCancelWebTests.Connect;
begin
  FreeAndNil(FSocket);
  FSocket := TIdTCPClient.Create(nil);
  FSocket.Host := '127.0.0.1';
  FSocket.Port := FServer.URL.Split([':', '/'])[4].ToInteger;
  FSocket.ConnectTimeout := 5000;
  FSocket.ReadTimeout := 5000;
  FSocket.Connect;
end;

// AHeaders each with a line end
procedure TMCPCancelWebTests.Send(const ABody, AHeaders: string);
begin
  FSocket.IOHandler.Write('POST /mcp HTTP/1.1'#13#10'Host: x'#13#10'Content-Type: application/json'#13#10 +
    AHeaders + 'Content-Length: ' + Length(ABody).ToString + #13#10#13#10 + ABody);
end;

procedure TMCPCancelWebTests.CallOld(const ASession, AId: string; AMilliseconds: Integer);
var
  LHeaders: string;
begin
  LHeaders := 'MCP-Protocol-Version: 2025-11-25'#13#10;
  if ASession <> '' then
    LHeaders := LHeaders + 'Mcp-Session-Id: ' + ASession + #13#10;
  Send(Call(AId, 'patient', '{"milliseconds":' + AMilliseconds.ToString + '}'), LHeaders);
  WaitUntil(TPatientService.Started, 'started');
end;

procedure TMCPCancelWebTests.CallNew(AMilliseconds: Integer);
begin
  Send('{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"patient","arguments":{"milliseconds":' + AMilliseconds.ToString +
    '},"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}}}',
    'MCP-Protocol-Version: 2026-07-28'#13#10'Mcp-Method: tools/call'#13#10'Mcp-Name: patient'#13#10);
  WaitUntil(TPatientService.Started, 'started');
end;

// Returns the status
function TMCPCancelWebTests.CancelOld(const ASession, AId: string): Integer;
var
  LBody: TStringStream;
  LHeaders: TNetHeaders;
begin
  LHeaders := [TNetHeader.Create('Content-Type', 'application/json'), TNetHeader.Create('MCP-Protocol-Version', '2025-11-25')];
  if ASession <> '' then
    LHeaders := LHeaders + [TNetHeader.Create('Mcp-Session-Id', ASession)];
  LBody := TStringStream.Create(Cancel(AId));
  try
    Result := FHttp.Post(FServer.URL, LBody, nil, LHeaders).StatusCode;
  finally
    LBody.Free;
  end;
end;

procedure TMCPCancelWebTests.WaitUntil(var ACounter: Integer; const AWhat: string);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while ACounter = 0 do
  begin
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000, 'the tool has not ' + AWhat);
    Sleep(5);
  end;
end;

procedure TMCPCancelWebTests.Closed_Connection_Stops_The_Tool;
begin
  CallNew;
  Sleep(200);
  Assert.AreEqual(0, TPatientService.Stopped);
  FSocket.Disconnect;
  WaitUntil(TPatientService.Stopped, 'stopped');
  FServer.Stop;
  Assert.Contains(FLog, 'A client left');
  Assert.DoesNotContain(FLog, 'failed');
end;

procedure TMCPCancelWebTests.Service_Is_As_Good_As_New_Afterwards;
var
  I: Integer;
begin
  for I := 1 to 3 do
  begin
    ResetCounters;
    CallNew;
    FSocket.Disconnect;
    WaitUntil(TPatientService.Stopped, 'stopped');
    Sleep(100);
    Connect;
    CallNew(100); // gets the same object
    Assert.Contains(FSocket.IOHandler.ReadLn, '200');
    Assert.AreEqual(1, TPatientService.Finished);
  end;
end;

procedure TMCPCancelWebTests.Older_Client_Sends_A_Message;
begin
  CallOld('mine', '7');
  Assert.AreEqual(202, CancelOld('mine', '7'));
  WaitUntil(TPatientService.Stopped, 'stopped');
  // There is no answer, only the end of the request
  Assert.Contains(FSocket.IOHandler.ReadLn, '202');
end;

procedure TMCPCancelWebTests.Older_Client_May_Lose_The_Connection;
begin
  // 2025-11-25: disconnection should not be interpreted as cancelling
  CallOld('mine', '7', 600);
  FSocket.Disconnect;
  WaitUntil(TPatientService.Finished, 'finished');
  Assert.AreEqual(0, TPatientService.Stopped);
end;

procedure TMCPCancelWebTests.Other_Clients_Cannot_Cancel_It;
begin
  CallOld('mine', '7', 600);
  Assert.AreEqual(202, CancelOld('yours', '7'));
  Assert.AreEqual(202, CancelOld('', '7'));
  Assert.AreEqual(202, CancelOld('mine', '"7"'));
  Assert.AreEqual(202, CancelOld('mine', '8'));
  Assert.Contains(FSocket.IOHandler.ReadLn, '200');
  Assert.AreEqual(1, TPatientService.Finished);
end;

procedure TMCPCancelWebTests.Sessions_Are_Different;

  function NewSession: string;
  var
    LBody: TStringStream;
  begin
    LBody := TStringStream.Create('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{}}}');
    try
      Result := FHttp.Post(FServer.URL, LBody, nil, [TNetHeader.Create('Content-Type', 'application/json')]).HeaderValue['Mcp-Session-Id'];
    finally
      LBody.Free;
    end;
  end;

var
  LOne: string;
begin
  LOne := NewSession;
  Assert.AreEqual(36, Length(LOne));
  Assert.AreNotEqual(LOne, NewSession);
end;

procedure TMCPCancelWebTests.More_From_The_Client_Is_Not_The_End;
begin
  // It may send the next request before it has the answer
  CallNew(500);
  Send('{"jsonrpc":"2.0","id":2,"method":"ping"}', 'MCP-Protocol-Version: 2025-11-25'#13#10);
  Assert.Contains(FSocket.IOHandler.ReadLn, '200');
  Assert.AreEqual(1, TPatientService.Finished);
  Assert.Contains(FSocket.IOHandler.WaitFor('"id":2', False, True, nil, 5000), '"id":2');
end;

procedure TMCPCancelWebTests.Stop_After_The_Client_Left;
var
  LWatch: TStopwatch;
begin
  CallNew;
  FSocket.Disconnect;
  LWatch := TStopwatch.StartNew;
  FServer.Stop; // waits for tools
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000);
  Assert.AreEqual(1, TPatientService.Stopped);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPCancelLocalTests);
  TDUnitX.RegisterTestFixture(TMCPCancelWebTests);

end.
