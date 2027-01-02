unit Test.MCP.Client;

// The MCP client, and a chat that uses the tools of an MCP server. The servers
// are played in this program, some by TMCPBaseService and some by a script, and
// one is this program itself, started again. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  DUnitX.TestFramework,
  Test.LocalServer,
  MCP.Attributes,
  MCP.BaseService,
  MCP.Client,
  Intelligence.MCP,
  Intelligence.Connection,
  Intelligence.Chat;

type
  // Answers a request: the method, the whole message, and the id. '' keeps
  // silent, and 'END' ends the connection. Anything else is sent as it is.
  TScript = reference to function(const AMethod: string; AMessage: TJSONObject; const AId: string): string;

  TScriptTransport = class(TMCPTransport)
  private
    FScript: TScript;
    FQueue: TThreadedQueue<string>;
    FThread: TThread;
    FGeneration: Integer;
  public
    Received: TStringList; // methods, in order
    Opened: Integer;
    constructor Create(const AScript: TScript);
    destructor Destroy; override;
    procedure Open; override;
    procedure Close; override;
    procedure Send(const AMessage: string); override;
    procedure Say(const AMessage: string);
    function Log: string;
  end;

  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished])}
  TToolService = class(TMCPBaseService)
  public
    constructor Create;
    function Process(const ARequest: string): string;
    [MCPTool('ping', 'Answers')]
    function Ping: string;
    [MCPTool('join', 'Joins two texts')]
    function Join([MCPParameter('One')] const One: string; [MCPParameter('Two')] const Two: string): string;
    [MCPTool('fail', 'Always fails')]
    function Fail: string;
    [MCPTool('env', 'A variable of the environment')]
    function Env([MCPParameter('Name')] const Name: string): string;
    [MCPTool('stop', 'Ends the server')]
    function Stop: string;
    [MCPTool('sleep', 'Takes ten seconds')]
    function Sleep: string;
    [MCPTool('patient', 'Waits for ten seconds, or until nobody wants it any more')]
    function Patient: string;
  end;

  [TestFixture]
  TMCPClientTests = class
  private
    FTransport: TScriptTransport;
    FClient: TMCPClient;
    FService: TToolService;
    procedure Use(const AScript: TScript);
    procedure UseService(AOld: Boolean = False);
    procedure CheckFails(const AWork: TProc; const AMessage: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure New_Server_Needs_No_Handshake;
    [Test] procedure Every_Request_To_A_New_Server_Describes_The_Client;
    [Test] procedure Old_Server_Gets_The_Handshake;
    [Test] procedure Silent_Server_Is_Taken_For_Old;
    [Test] procedure Server_That_Ends_At_The_Question_Is_Started_Again;
    [Test] procedure Server_With_Other_Versions_Is_Refused;
    [Test] procedure Newer_Server_That_Knows_The_Handshake;
    [Test] procedure Slow_New_Server_Is_Still_Recognised;
    [Test] procedure Tools_Are_Listed;
    [Test] procedure All_Pages_Are_Read;
    [Test] procedure Tool_Is_Called;
    [Test] procedure Failures_Are_Told_Apart;
    [Test] procedure Contents_Of_All_Kinds_Become_Text;
    [Test] procedure Request_For_Input_Is_An_Error;
    [Test] procedure Questions_Of_The_Server_Are_Answered;
    [Test] procedure Noise_Is_Skipped;
    [Test] procedure Server_That_Ends_Fails_The_Call;
    [Test] procedure Time_Limit_Cancels_At_The_Server;
    [Test] procedure Close_Ends_A_Waiting_Call;
    [Test] procedure Calls_Together_Get_Their_Own_Answers;
  end;

  // With a real program at the other end
  [TestFixture]
  TMCPProcessTests = class
  private
    FClient: TMCPClient;
    FFolder: string;
    function NewScript(const AFirst: string): string;
    procedure Start(const AEnvironment: TArray<string> = nil; const AMode: string = '');
  public
    [TearDown] procedure TearDown;
    [Test] procedure Tools_Of_A_Program_Can_Be_Used;
    [Test] procedure Environment_Is_Limited;
    [Test] procedure Crash_Is_Reported_And_It_Can_Be_Opened_Again;
    [Test] procedure Close_Does_Not_Wait_For_A_Stuck_Server;
    [Test] procedure Cancelled_Tool_Makes_Room_For_The_Next;
    [Test] procedure Large_Messages_Arrive;
    [Test] procedure Messages_That_Are_Not_UTF8_Arrive;
    [Test] procedure Last_Words_Are_In_The_Error;
    [Test] procedure Two_Servers_End_Independently;
    [Test] procedure Missing_Program_Is_Reported;
    [Test] procedure Arguments_Arrive_As_They_Are;
    [Test] procedure Script_Can_Be_Started;
    [Test] procedure Program_That_Does_Not_Run_Is_Reported;
    [Test] procedure What_The_Server_Started_Does_Not_Hold_Up_Close;
  end;

  // A chat with the tools of a server
  [TestFixture]
  TMCPChatTests = class
  private
    FHttp: TLocalServer;
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    FServer: TIntelligenceMCPServer;
    FService: TToolService;
    FTransport: TScriptTransport;
    FAsked: TStringList;
    FAllow: Boolean;
    FErrors: TStringList;
    FTool, FArguments: string; // that the model calls
    FDone: Boolean;
    procedure Use(const AProvider: string);
    procedure Approve(Sender: TObject; const ATool: TMCPTool; const AArguments: string; var AAllow: Boolean);
    procedure NoteError(Sender: TObject; E: Exception);
    procedure NoteOpened(Sender: TObject);
    procedure Pump(const AUntil: TFunc<Boolean>);
    function PlayModel(const ARequest, ABody: string; var AStatus: Integer): string;
    function Offered(const AName: string): Boolean;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Every_Kind_Of_Provider_Can_Use_A_Tool;
    [Test] procedure Approval_Is_Needed;
    [Test] procedure Refused_Call_Does_Not_Reach_The_Server;
    [Test] procedure Without_An_Approver_It_Is_An_Error;
    [Test] procedure Only_Writing_Tools_Need_Approval;
    [Test] procedure Failed_Tool_Is_Told_To_The_Model;
    [Test] procedure Only_Allowed_Tools_Are_Offered;
    [Test] procedure Names_Do_Not_Clash;
    [Test] procedure Names_Are_Made_Acceptable;
    [Test] procedure Foreign_Schemas_Are_Not_Called_Strict;
    [Test] procedure Closed_Server_Offers_Nothing;
    [Test] procedure Freed_Server_Is_Forgotten;
    [Test] procedure Ended_Server_Is_Started_Again;
    [Test] procedure Slow_Tool_Does_Not_End_The_Chat;
    [Test] procedure Changed_Tools_Are_Read_Again;
    [Test] procedure Opens_In_The_Background;
    [Test] procedure Failure_In_The_Background_Is_Reported;
    [Test] procedure Close_While_Opening;
    [Test] procedure Free_Chat_While_It_Waits_For_Approval;
    [Test] procedure Cancel_While_It_Waits_For_Approval;
    [Test] procedure Missing_Key_Is_Reported;
  end;

implementation

uses
  System.Diagnostics,
  System.IOUtils,
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  Winapi.ShellAPI,
  {$ELSE}
  Posix.Stdlib,
  Posix.SysStat,
  Posix.Unistd,
  {$ENDIF}
  uLLM,
  uAIRequest,
  uLLM.Anthropic,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses,
  Intelligence.Types,
  MCP.Client.Process;

const
  SERVER_SWITCH = '--play-mcp-server';

{$IFNDEF MSWINDOWS}
procedure SetEnvironmentVariable(const AName: string; AValue: PChar);
begin
  if AValue = nil then
    unsetenv(MarshaledAString(UTF8String(AName)))
  else
    setenv(MarshaledAString(UTF8String(AName)), MarshaledAString(UTF8String(string(AValue))), 1);
end;
{$ENDIF}

{ TToolService }

constructor TToolService.Create;
begin
  inherited Create('Tools', '2.5', 'How to use it');
end;

function TToolService.Process(const ARequest: string): string;
begin
  ProcessRequest(ARequest, Result);
end;

function TToolService.Ping: string;
begin
  Result := 'answer-P';
end;

function TToolService.Join(const One, Two: string): string;
begin
  Result := One + Two;
end;

function TToolService.Fail: string;
begin
  raise Exception.Create('answer-F');
end;

function TToolService.Env(const Name: string): string;
begin
  Result := '[' + GetEnvironmentVariable(Name) + ']';
end;

function TToolService.Stop: string;
begin
  {$IFDEF MSWINDOWS}
  TerminateProcess(GetCurrentProcess, 7);
  {$ELSE}
  _exit(7);
  {$ENDIF}
end;

function TToolService.Sleep: string;
begin
  TThread.Sleep(10000);
end;

function TToolService.Patient: string;
begin
  Pause(10000);
end;

{ TScriptTransport }

constructor TScriptTransport.Create(const AScript: TScript);
begin
  inherited Create;
  FScript := AScript;
  Received := TStringList.Create;
end;

destructor TScriptTransport.Destroy;
begin
  Close;
  Received.Free;
  inherited;
end;

procedure TScriptTransport.Open;
var
  LQueue: TThreadedQueue<string>;
begin
  Close;
  Inc(Opened);
  LQueue := TThreadedQueue<string>.Create(1000, INFINITE, INFINITE);
  FQueue := LQueue;
  FThread := TThread.CreateAnonymousThread(
    procedure
    var
      LText, LAnswer, LId, LMethod: string;
      LMessage: TJSONObject;
    begin
      while (LQueue.PopItem(LText) = wrSignaled) and (LText <> 'CLOSE') do
      begin
        if LText.StartsWith('SAY') then
        begin
          DoMessage(LText.Substring(3));
          Continue;
        end;
        LMessage := TJSONObject.ParseJSONValue(LText) as TJSONObject;
        try
          LId := '';
          if Assigned(LMessage.GetValue('id')) then
            LId := LMessage.GetValue('id').ToJSON;
          LMethod := LMessage.GetValue<string>('method', 'answer');
          TMonitor.Enter(Received);
          try
            Received.Add(LMethod);
          finally
            TMonitor.Exit(Received);
          end;
          LAnswer := FScript(LMethod, LMessage, LId);
        finally
          LMessage.Free;
        end;
        if LAnswer = 'END' then
        begin
          DoClosed('The MCP server has ended');
          Exit;
        end;
        if LAnswer <> '' then
          DoMessage(LAnswer);
      end;
    end);
  FThread.FreeOnTerminate := False;
  FThread.Start;
end;

procedure TScriptTransport.Close;
begin
  if not Assigned(FThread) then
    Exit;
  FQueue.PushItem('CLOSE');
  FThread.WaitFor;
  FreeAndNil(FThread);
  FreeAndNil(FQueue);
end;

procedure TScriptTransport.Send(const AMessage: string);
begin
  FQueue.PushItem(AMessage);
end;

procedure TScriptTransport.Say(const AMessage: string);
begin
  FQueue.PushItem('SAY' + AMessage);
end;

function TScriptTransport.Log: string;
begin
  TMonitor.Enter(Received);
  try
    Result := Received.CommaText;
  finally
    TMonitor.Exit(Received);
  end;
end;

function Quoted(const AText: string): string;
var
  LText: TJSONString;
begin
  LText := TJSONString.Create(AText);
  try
    Result := LText.ToJSON;
  finally
    LText.Free;
  end;
end;

function Answer(const AId, AResult: string): string;
begin
  Result := '{"jsonrpc":"2.0","id":' + AId + ',"result":' + AResult + '}';
end;

function Failure(const AId: string; ACode: Integer; const AMore: string = ''): string;
begin
  Result := '{"jsonrpc":"2.0","id":' + AId + ',"error":{"code":' + ACode.ToString + ',"message":"no"' + AMore + '}}';
end;

const
  OLD_HELLO = '{"protocolVersion":"2025-06-18","capabilities":{"tools":{}},"serverInfo":{"name":"Old","version":"1"}}';
  NEW_HELLO = '{"resultType":"complete","supportedVersions":["2026-07-28"],"capabilities":{"tools":{}}}';

// A server of the new revision that answers all else with AResult
function NewServer(const AResult: string): TScript;
begin
  Result :=
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      if AMethod = 'server/discover' then
        Result := Answer(AId, NEW_HELLO)
      else if AId <> '' then
        Result := Answer(AId, AResult)
      else
        Result := '';
    end;
end;

{ TMCPClientTests }

procedure TMCPClientTests.Setup;
begin
  FService := TToolService.Create;
end;

procedure TMCPClientTests.TearDown;
begin
  FreeAndNil(FClient); // and the transport
  FreeAndNil(FService);
end;

procedure TMCPClientTests.Use(const AScript: TScript);
begin
  FTransport := TScriptTransport.Create(AScript);
  FClient := TMCPClient.Create(FTransport, 'Tester', '3');
end;

// AOld: one that does not know the new revision
procedure TMCPClientTests.UseService(AOld: Boolean);
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      if AOld and (AMethod = 'server/discover') then
        Result := Failure(AId, -32601)
      else
        Result := FService.Process(AMessage.ToJSON);
    end);
end;

procedure TMCPClientTests.CheckFails(const AWork: TProc; const AMessage: string);
begin
  try
    AWork();
  except
    on E: EMCPError do
    begin
      Assert.Contains(E.Message, AMessage);
      Exit;
    end;
  end;
  Assert.Fail('no error, but expected: ' + AMessage);
end;

procedure TMCPClientTests.New_Server_Needs_No_Handshake;
begin
  UseService;
  FClient.Open;
  Assert.IsTrue(FClient.IsOpen);
  Assert.AreEqual('server/discover', FTransport.Log);
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual('Tools', FClient.ServerName);
  Assert.AreEqual('2.5', FClient.ServerVersion);
  Assert.AreEqual('How to use it', FClient.Instructions);
end;

procedure TMCPClientTests.Every_Request_To_A_New_Server_Describes_The_Client;
var
  LMeta: string;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      LMeta := AMessage.GetValue<TJSONObject>('params._meta').ToJSON.Replace('\/', '/');
      if AMethod = 'server/discover' then
        Result := Answer(AId, NEW_HELLO)
      else
        Result := Answer(AId, '{"resultType":"complete","content":[]}');
    end);
  FClient.Open;
  LMeta := '';
  FClient.CallTool('a');
  Assert.AreEqual('{"io.modelcontextprotocol/protocolVersion":"2026-07-28",' +
    '"io.modelcontextprotocol/clientCapabilities":{},' +
    '"io.modelcontextprotocol/clientInfo":{"name":"Tester","version":"3"}}', LMeta);
end;

procedure TMCPClientTests.Old_Server_Gets_The_Handshake;
begin
  UseService(True);
  FClient.Open;
  Assert.AreEqual('2025-11-25', FClient.ProtocolVersion);
  Assert.AreEqual('Tools', FClient.ServerName);
  Assert.AreEqual('How to use it', FClient.Instructions);
  Assert.AreEqual('ab', FClient.CallTool('join', '{"one":"a","two":"b"}').Text);
  Assert.AreEqual('server/discover,initialize,notifications/initialized,tools/call', FTransport.Log);
end;

procedure TMCPClientTests.Silent_Server_Is_Taken_For_Old;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      Result := '';
      if AMethod = 'initialize' then
        Result := Answer(AId, OLD_HELLO);
    end);
  FClient.ProbeMilliseconds := 100;
  FClient.Open;
  Assert.AreEqual('2025-06-18', FClient.ProtocolVersion);
end;

procedure TMCPClientTests.Server_That_Ends_At_The_Question_Is_Started_Again;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      Result := '';
      if AMethod = 'server/discover' then
        Result := 'END'
      else if AMethod = 'initialize' then
        Result := Answer(AId, OLD_HELLO);
    end);
  FClient.Open;
  Assert.IsTrue(FClient.IsOpen);
  Assert.AreEqual(2, FTransport.Opened);
  Assert.AreEqual('Old', FClient.ServerName);
end;

procedure TMCPClientTests.Server_With_Other_Versions_Is_Refused;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      Result := Failure(AId, -32022, ',"data":{"supported":["2030-01-01"],"requested":"2026-07-28"}');
    end);
  CheckFails(procedure begin FClient.Open end, 'does not support any revision');
  Assert.IsFalse(FClient.IsOpen);
  Assert.AreEqual('server/discover', FTransport.Log);
  FreeAndNil(FClient);

  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      if AMethod = 'initialize' then
        Result := Answer(AId, OLD_HELLO.Replace('2025-06-18', '1999-01-01'))
      else
        Result := Failure(AId, -32601);
    end);
  CheckFails(procedure begin FClient.Open end, '1999-01-01');
end;

procedure TMCPClientTests.Newer_Server_That_Knows_The_Handshake;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      Result := '';
      if AMethod = 'initialize' then
        Result := Answer(AId, OLD_HELLO)
      else if AId <> '' then
        Result := Failure(AId, -32022, ',"data":{"supported":["2030-01-01","2025-06-18"],"requested":"2026-07-28"}');
    end);
  FClient.Open;
  Assert.AreEqual('2025-06-18', FClient.ProtocolVersion);
end;

// It is asked twice, as the first answer takes so long
procedure TMCPClientTests.Slow_New_Server_Is_Still_Recognised;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      if AMethod = 'server/discover' then
      begin
        Sleep(400);
        Result := Answer(AId, NEW_HELLO);
      end
      else
        Result := Failure(AId, -32601);
    end);
  FClient.ProbeMilliseconds := 100;
  FClient.Open;
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
end;

procedure TMCPClientTests.Tools_Are_Listed;
var
  LTools: TArray<TMCPTool>;
begin
  Use(NewServer('{"resultType":"complete","tools":[' +
    '{"name":"a","title":"A","description":"Does a","inputSchema":{"type":"object","required":["x"]},"annotations":{"readOnlyHint":true}},' +
    '{"name":"b"},{"description":"no name"}]}'));
  FClient.Open;
  LTools := FClient.ListTools;
  Assert.AreEqual(2, Integer(Length(LTools)));
  Assert.AreEqual('a|A|Does a', LTools[0].Name + '|' + LTools[0].Title + '|' + LTools[0].Description);
  Assert.AreEqual('{"type":"object","required":["x"]}', LTools[0].InputSchema);
  Assert.IsTrue(LTools[0].ReadOnlyHint);
  Assert.IsFalse(LTools[0].DestructiveHint);
  // What the specification assumes when the server does not say
  Assert.IsFalse(LTools[1].ReadOnlyHint);
  Assert.IsTrue(LTools[1].DestructiveHint);
end;

procedure TMCPClientTests.All_Pages_Are_Read;
var
  LCursors: string;
  LTools: TArray<TMCPTool>;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    var
      LCursor: string;
    begin
      if AMethod = 'server/discover' then
        Exit(Answer(AId, NEW_HELLO));
      LCursor := AMessage.GetValue<string>('params.cursor', 'none');
      LCursors := LCursors + '[' + LCursor + ']';
      if LCursor = 'none' then
        Result := Answer(AId, '{"tools":[{"name":"a"}],"nextCursor":"2"}')
      else if LCursor = '2' then // an empty cursor is not the end
        Result := Answer(AId, '{"tools":[{"name":"b"}],"nextCursor":""}')
      else
        Result := Answer(AId, '{"tools":[{"name":"c"}]}');
    end);
  FClient.Open;
  LTools := FClient.ListTools;
  Assert.AreEqual(3, Integer(Length(LTools)));
  Assert.AreEqual('[none][2][]', LCursors);
end;

procedure TMCPClientTests.Tool_Is_Called;
var
  LResult: TMCPToolResult;
begin
  UseService;
  FClient.Open;
  LResult := FClient.CallTool('join', '{"one":"a\u00fc","two":"b"}');
  Assert.AreEqual('a' + #$00FC + 'b', LResult.Text);
  Assert.IsFalse(LResult.IsError);
  Assert.AreEqual('answer-P', FClient.CallTool('ping').Text);
end;

procedure TMCPClientTests.Failures_Are_Told_Apart;
var
  LResult: TMCPToolResult;
begin
  UseService;
  CheckFails(procedure begin FClient.CallTool('ping') end, 'not open');
  FClient.Open;
  // The tool ran and failed
  LResult := FClient.CallTool('fail');
  Assert.IsTrue(LResult.IsError);
  Assert.Contains(LResult.Text, 'answer-F');
  // There is none
  CheckFails(procedure begin FClient.CallTool('nope') end, 'Unknown tool: nope');
  CheckFails(procedure begin FClient.CallTool('ping', '[1]') end, 'must be a JSON object');
end;

procedure TMCPClientTests.Contents_Of_All_Kinds_Become_Text;
begin
  Use(NewServer('{"content":[{"type":"text","text":"one"},{"type":"image","mimeType":"image/png","data":"AAAA"},' +
    '{"type":"resource","resource":{"uri":"file:///a","text":"inside"}},' +
    '{"type":"resource_link","uri":"https://e.com","name":"E"}]}'));
  FClient.Open;
  Assert.AreEqual('one' + sLineBreak + '[image image/png, which cannot be shown here]' + sLineBreak +
    'inside' + sLineBreak + '[link https://e.com E]', FClient.CallTool('a').Text);
  FreeAndNil(FClient);
  Use(NewServer('{"content":[],"structuredContent":{"degrees":20}}'));
  FClient.Open;
  Assert.AreEqual('{"degrees":20}', FClient.CallTool('a').Text);
end;

procedure TMCPClientTests.Request_For_Input_Is_An_Error;
begin
  Use(NewServer('{"resultType":"input_required","inputRequests":{}}'));
  FClient.Open;
  CheckFails(procedure begin FClient.CallTool('a') end, 'asks for more input');
end;

procedure TMCPClientTests.Questions_Of_The_Server_Are_Answered;
var
  LAnswers: string;
  LDone: TEvent;
begin
  LDone := TEvent.Create(nil, True, False, '');
  try
    Use(
      function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
      begin
        Result := '';
        if AMethod = 'answer' then
        begin
          LAnswers := LAnswers + AMessage.ToJSON;
          if AId = '"q2"' then
            LDone.SetEvent;
        end
        else if AMethod = 'initialize' then
          Result := Answer(AId, OLD_HELLO)
        else if AId <> '' then
          Result := Failure(AId, -32601);
      end);
    FClient.Open;
    FTransport.Say('{"jsonrpc":"2.0","id":"q1","method":"ping"}');
    FTransport.Say('{"jsonrpc":"2.0","id":"q2","method":"roots\/list"}');
    Assert.IsTrue(LDone.WaitFor(3000) = wrSignaled);
    Assert.Contains(LAnswers, '{"jsonrpc":"2.0","id":"q1","result":{}}');
    Assert.Contains(LAnswers, '"id":"q2","error":{"code":-32601');
  finally
    FreeAndNil(FClient);
    LDone.Free;
  end;
end;

procedure TMCPClientTests.Noise_Is_Skipped;
var
  LScript: TScript;
begin
  LScript := NewServer('{"content":[{"type":"text","text":"ok"}]}');
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      FTransport.DoMessage('Starting up...');
      FTransport.DoMessage('{"jsonrpc":"2.0","id":999,"result":{}}');
      FTransport.DoMessage('42');
      Result := '[' + LScript(AMethod, AMessage, AId) + ']'; // a batch of one
    end);
  FClient.Open;
  Assert.AreEqual('ok', FClient.CallTool('a').Text);
end;

procedure TMCPClientTests.Server_That_Ends_Fails_The_Call;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      if AMethod = 'server/discover' then
        Result := Answer(AId, NEW_HELLO)
      else
        Result := 'END';
    end);
  FClient.Open;
  CheckFails(procedure begin FClient.CallTool('a') end, 'has ended');
  Assert.IsFalse(FClient.IsOpen);
  CheckFails(procedure begin FClient.CallTool('a') end, 'has ended');
  FClient.Open;
  Assert.IsTrue(FClient.IsOpen);
end;

procedure TMCPClientTests.Time_Limit_Cancels_At_The_Server;
var
  LCancelled, LCalled: string;
  LDone: TEvent;
begin
  LDone := TEvent.Create(nil, True, False, '');
  try
    Use(
      function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
      begin
        Result := '';
        if AMethod = 'server/discover' then
          Result := Answer(AId, NEW_HELLO)
        else if AMethod = 'tools/call' then
          LCalled := AId
        else if AMethod = 'notifications/cancelled' then
        begin
          LCancelled := AMessage.GetValue<TJSONValue>('params.requestId').ToJSON;
          LDone.SetEvent;
        end;
      end);
    FClient.Open;
    FClient.TimeLimit := 1;
    Assert.WillRaise(procedure begin FClient.CallTool('a') end, ELLMTimeLimit);
    Assert.IsTrue(LDone.WaitFor(3000) = wrSignaled);
    Assert.AreEqual(LCalled, LCancelled);
    Assert.IsTrue(FClient.IsOpen, 'the next call may go well');
  finally
    FreeAndNil(FClient);
    LDone.Free;
  end;
end;

procedure TMCPClientTests.Close_Ends_A_Waiting_Call;
var
  LThread: TThread;
  LWatch: TStopwatch;
begin
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      Result := '';
      if AMethod = 'server/discover' then
        Result := Answer(AId, NEW_HELLO);
    end);
  FClient.Open;
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      Sleep(200);
      FClient.Close;
    end);
  LThread.FreeOnTerminate := False;
  LThread.Start;
  try
    LWatch := TStopwatch.StartNew;
    CheckFails(procedure begin FClient.CallTool('a') end, 'was closed');
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 2000);
    LThread.WaitFor;
  finally
    LThread.Free;
  end;
end;

procedure TMCPClientTests.Calls_Together_Get_Their_Own_Answers;
var
  LThreads: array[0..7] of TThread;
  LWrong: Integer;
  LHeld: string;
  I: Integer;

  function Caller(ANumber: Integer): TThread;
  begin
    Result := TThread.CreateAnonymousThread(
      procedure
      var
        N: Integer;
      begin
        for N := 1 to 25 do
          if FClient.CallTool('t' + ANumber.ToString).Text <> 't' + ANumber.ToString then
            AtomicIncrement(LWrong);
      end);
    Result.FreeOnTerminate := False;
  end;

begin
  LWrong := 0;
  Use(
    function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
    begin
      if AMethod = 'server/discover' then
        Exit(Answer(AId, NEW_HELLO));
      // Not always in the order of the questions
      Result := Answer(AId, '{"content":[{"type":"text","text":"' + AMessage.GetValue<string>('params.name') + '"}]}');
      if (LHeld = '') and (Random(2) = 0) then
      begin
        LHeld := Result;
        FTransport.Say('{}'); // comes round again, to release it
        Result := '';
      end
      else if LHeld <> '' then
      begin
        Result := '[' + Result + ',' + LHeld + ']';
        LHeld := '';
      end;
    end);
  FClient.TimeLimit := 20;
  FClient.Open;
  for I := 0 to High(LThreads) do
    LThreads[I] := Caller(I);
  for I := 0 to High(LThreads) do
    LThreads[I].Start;
  // The last answer held has no later question to bring it out
  for I := 0 to High(LThreads) do
  begin
    while not LThreads[I].Finished do
    begin
      FTransport.Send('{"id":0,"method":"tools/call","params":{"name":"x"}}');
      TThread.Sleep(20);
    end;
    LThreads[I].Free;
  end;
  Assert.AreEqual(0, LWrong);
end;

{ TMCPProcessTests }

procedure TMCPProcessTests.Start(const AEnvironment: TArray<string>; const AMode: string);
begin
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(ParamStr(0), [SERVER_SWITCH, AMode], AEnvironment));
  FClient.Open;
end;

procedure TMCPProcessTests.TearDown;
begin
  FreeAndNil(FClient);
  if FFolder <> '' then
    TDirectory.Delete(FFolder, True);
  FFolder := '';
end;

procedure TMCPProcessTests.Tools_Of_A_Program_Can_Be_Used;
var
  LText: string;
begin
  Start;
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual(7, Integer(Length(FClient.ListTools)));
  LText := 'Z' + #$00FC + 'rich ' + #$6771 + #$4EAC + ' "' + #13#10 + '\';
  Assert.AreEqual(LText + 'x', FClient.CallTool('join',
    '{"one":' + Quoted(LText) + ',"two":"x"}').Text);
end;

procedure TMCPProcessTests.Environment_Is_Limited;
begin
  SetEnvironmentVariable('MCP_TEST_SECRET', 'mine');
  try
    Start(['MCP_TEST_GIVEN=a=b']);
    Assert.AreEqual('[a=b]', FClient.CallTool('env', '{"name":"MCP_TEST_GIVEN"}').Text);
    Assert.AreEqual('[]', FClient.CallTool('env', '{"name":"MCP_TEST_SECRET"}').Text);
    Assert.AreNotEqual('[]', FClient.CallTool('env', '{"name":"PATH"}').Text);
  finally
    SetEnvironmentVariable('MCP_TEST_SECRET', nil);
  end;
end;

procedure TMCPProcessTests.Crash_Is_Reported_And_It_Can_Be_Opened_Again;
begin
  Start;
  try
    FClient.CallTool('stop');
    Assert.Fail('no error');
  except
    on E: EMCPError do
      Assert.Contains(E.Message, 'has ended with code 7');
  end;
  Assert.IsFalse(FClient.IsOpen);
  FClient.Open;
  Assert.AreEqual('answer-P', FClient.CallTool('ping').Text);
end;

procedure TMCPProcessTests.Close_Does_Not_Wait_For_A_Stuck_Server;
var
  LWatch: TStopwatch;
begin
  Start;
  FClient.TimeLimit := 1;
  Assert.WillRaise(procedure begin FClient.CallTool('sleep') end, ELLMTimeLimit);
  LWatch := TStopwatch.StartNew;
  FClient.Close;
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 4000);
end;

// Larger than a pipe, in both directions
procedure TMCPProcessTests.Cancelled_Tool_Makes_Room_For_The_Next;
var
  LWatch: TStopwatch;
begin
  Start;
  FClient.TimeLimit := 1;
  Assert.WillRaise(procedure begin FClient.CallTool('patient') end, ELLMTimeLimit);
  FClient.TimeLimit := 20;
  LWatch := TStopwatch.StartNew;
  Assert.AreEqual('answer-P', FClient.CallTool('ping').Text);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000, 'the tool went on');
end;

procedure TMCPProcessTests.Large_Messages_Arrive;
var
  LText: string;
begin
  Start;
  LText := StringOfChar(#$00E9, 1000000);
  Assert.IsTrue(LText + 'x' = FClient.CallTool('join', '{"one":"' + LText + '","two":"x"}').Text);
end;

procedure TMCPProcessTests.Messages_That_Are_Not_UTF8_Arrive;
begin
  Start(nil, 'ansi');
  Assert.AreEqual('answer-' + {$IFDEF MSWINDOWS} TEncoding.ANSI.GetString([$B0]) {$ELSE} '?' {$ENDIF},
    FClient.CallTool('ping').Text);
end;

procedure TMCPProcessTests.Last_Words_Are_In_The_Error;
begin
  try
    Start(nil, 'refuse');
    Assert.Fail('no error');
  except
    on E: EMCPError do
      Assert.Contains(E.Message, 'I will not start');
  end;
end;

// The second would keep the first alive if it had inherited its pipes
procedure TMCPProcessTests.Two_Servers_End_Independently;
var
  LSecond: TMCPClient;
  LWatch: TStopwatch;
begin
  Start;
  LSecond := TMCPClient.Create(TMCPProcessTransport.Create(ParamStr(0), [SERVER_SWITCH, '']));
  try
    LSecond.Open;
    LWatch := TStopwatch.StartNew;
    FClient.Close;
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 1500, 'it had to be stopped by force');
    Assert.AreEqual('answer-P', LSecond.CallTool('ping').Text);
  finally
    LSecond.Free;
  end;
end;

procedure TMCPProcessTests.Missing_Program_Is_Reported;
begin
  FClient := TMCPClient.Create(TMCPProcessTransport.Create('no-such-program-at-all'));
  Assert.WillRaiseWithMessageRegex(procedure begin FClient.Open end, EMCPError, 'not found: no-such-program-at-all');
  {$IFDEF MSWINDOWS}
  Assert.IsTrue(FindProgram('cmd').EndsWith('cmd.exe', True));
  {$ELSE}
  Assert.IsTrue(FindProgram('sh').EndsWith('/sh'));
  {$ENDIF}
end;

// The server names them in its last words
procedure TMCPProcessTests.Arguments_Arrive_As_They_Are;
begin
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(ParamStr(0), [SERVER_SWITCH, 'arguments', 'one',
    'two three', '', 'say "hi"', '"quoted"', 'c:\x\', 'c:\my x\', '%PATH% $HOME `a` ''b''', '--a=b&c', #$00FC#$6771]));
  try
    FClient.Open;
    Assert.Fail('no error');
  except
    on E: EMCPError do
      Assert.Contains(E.Message, '<one><two three><><say "hi"><"quoted"><c:\x\><c:\my x\><%PATH% $HOME `a` ''b''>' +
        '<--a=b&c><' + #$00FC#$6771 + '>');
  end;
end;

// In a folder with a space in its name. Starts this program, like npx does with others.
function TMCPProcessTests.NewScript(const AFirst: string): string;
begin
  FFolder := TPath.Combine(TPath.GetTempPath, 'mcp test ' + TGUID.NewGuid.ToString.Substring(1, 8));
  TDirectory.CreateDirectory(FFolder);
  Result := TPath.Combine(FFolder, 'server');
  {$IFDEF MSWINDOWS}
  TFile.WriteAllText(Result + '.cmd', '@echo off'#13#10 + AFirst + #13#10'"%SERVER%" %*'#13#10, TEncoding.ASCII);
  {$ELSE}
  TFile.WriteAllText(Result, '#!/bin/sh'#10 + AFirst + #10'"$SERVER" "$@"'#10, TEncoding.ASCII);
  chmod(MarshaledAString(UTF8String(Result)), 493); // 755
  {$ENDIF}
end;

procedure TMCPProcessTests.Script_Can_Be_Started;
var
  LScript: string;
begin
  LScript := NewScript('');
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(LScript, [SERVER_SWITCH, '', 'a&b c'],
    ['SERVER=' + ParamStr(0)]));
  FClient.Open;
  Assert.AreEqual('answer-P', FClient.CallTool('ping').Text);
  FreeAndNil(FClient);

  {$IFDEF MSWINDOWS}
  // cmd.exe would act on these
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(LScript, ['%PATH%'], ['SERVER=' + ParamStr(0)]));
  Assert.WillRaiseWithMessageRegex(procedure begin FClient.Open end, EMCPError, 'could not be started');
  FreeAndNil(FClient);
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(LScript, ['"&calc'], ['SERVER=' + ParamStr(0)]));
  Assert.WillRaiseWithMessageRegex(procedure begin FClient.Open end, EMCPError, 'could not be started');
  {$ENDIF}
end;

procedure TMCPProcessTests.Program_That_Does_Not_Run_Is_Reported;
var
  LProgram: string;
begin
  NewScript('');
  LProgram := TPath.Combine(FFolder, 'broken.exe');
  TFile.WriteAllText(LProgram, 'this is not a program');
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(LProgram));
  Assert.WillRaiseWithMessageRegex(procedure begin FClient.Open end, EMCPError, 'could not be started: .+broken');
end;

// It has the pipes as well, and goes on
procedure TMCPProcessTests.What_The_Server_Started_Does_Not_Hold_Up_Close;
var
  LWatch: TStopwatch;
begin
  FClient := TMCPClient.Create(TMCPProcessTransport.Create(
    NewScript({$IFDEF MSWINDOWS} 'start /b ping -n 20 127.0.0.1' {$ELSE} 'sleep 20 &' {$ENDIF}),
    [SERVER_SWITCH, ''], ['SERVER=' + ParamStr(0)]));
  FClient.Open;
  Assert.AreEqual('answer-P', FClient.CallTool('ping').Text);
  LWatch := TStopwatch.StartNew;
  FClient.Close;
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 5000, LWatch.ElapsedMilliseconds.ToString);
end;

{ TMCPChatTests }

type
  TKeys = class
    class procedure Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
  end;

class procedure TKeys.Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := 'k';
end;

procedure TMCPChatTests.Setup;
begin
  FAsked := TStringList.Create;
  FErrors := TStringList.Create;
  FAllow := True;
  FDone := False;
  FTool := 'ping';
  FArguments := '{}';
  FService := TToolService.Create;
  FHttp := TLocalServer.Create(PlayModel);
  FConnection := TIntelligenceConnection.Create(nil);
  FChat := TIntelligenceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.Model := 'm';
  FChat.KeepHistory := False;
  FChat.OnError := NoteError;
  FServer := TIntelligenceMCPServer.Create(nil);
  FServer.Name := 'Server';
  FServer.OnApproveCall := Approve;
  FServer.OnError := NoteError;
  FServer.OnOpened := NoteOpened;
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      FTransport := TScriptTransport.Create(
        function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
        begin
          Result := FService.Process(AMessage.ToJSON);
        end);
      Result := FTransport;
    end;
  Use('Ollama');
end;

procedure TMCPChatTests.TearDown;
begin
  FreeAndNil(FChat);
  FreeAndNil(FServer);
  CheckSynchronize; // what was still on its way must do no harm
  FreeAndNil(FConnection);
  FreeAndNil(FHttp);
  FreeAndNil(FService);
  FreeAndNil(FErrors);
  FreeAndNil(FAsked);
end;

procedure TMCPChatTests.Use(const AProvider: string);
begin
  FConnection.Close;
  FConnection.Provider := AProvider;
  FConnection.OnResolveApiKey := TKeys.Resolve;
  if AProvider = 'Ollama' then
    FConnection.Params.Values['Endpoint'] := FHttp.URL;
  FConnection.Open;
  if FConnection.LLM is TAnthropic then
    TAnthropic(FConnection.LLM).BaseURL := FHttp.URL
  else if FConnection.LLM is TGemini then
    TGemini(FConnection.LLM).BaseURL := FHttp.URL
  else if FConnection.LLM is TOpenAIResponses then
    TOpenAIResponses(FConnection.LLM).BaseURL := FHttp.URL;
end;

procedure TMCPChatTests.Approve(Sender: TObject; const ATool: TMCPTool; const AArguments: string; var AAllow: Boolean);
begin
  Assert.AreEqual(MainThreadID, TThread.CurrentThread.ThreadID);
  Assert.IsFalse(AAllow);
  FAsked.Add(ATool.Name + AArguments);
  AAllow := FAllow;
end;

procedure TMCPChatTests.NoteError(Sender: TObject; E: Exception);
begin
  FErrors.Add(E.Message);
  FDone := True;
end;

procedure TMCPChatTests.NoteOpened(Sender: TObject);
begin
  FDone := True;
end;

procedure TMCPChatTests.Pump(const AUntil: TFunc<Boolean>);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while not AUntil() do
  begin
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 10000, 'took too long');
    CheckSynchronize(10);
  end;
end;

// Calls FTool, and then repeats what it got back
function TMCPChatTests.PlayModel(const ARequest, ABody: string; var AStatus: Integer): string;
var
  LBack: string;
  LFrom: Integer;

  // The text of the last message, wherever the provider puts it
  function Found(const AMark: string): Boolean;
  begin
    LFrom := ABody.LastIndexOf(AMark);
    Result := LFrom >= 0;
  end;

begin
  LBack := '';
  if Found('"role":"tool"') or Found('"tool_result"') or Found('"functionResponse"') or
    Found('"function_call_output"') then
    LBack := Quoted(ABody.Substring(LFrom));
  if ARequest.Contains('/v1/messages') then
  begin
    if LBack <> '' then
      Result := '{"content":[{"type":"text","text":' + LBack + '}],"stop_reason":"end_turn","model":"m","id":"a"}'
    else
      Result := '{"content":[{"type":"tool_use","id":"c1","name":"' + FTool + '","input":' + FArguments + '}],' +
        '"stop_reason":"tool_use","model":"m","id":"a"}';
  end
  else if ARequest.Contains('generateContent') then
  begin
    if LBack <> '' then
      Result := '{"candidates":[{"content":{"role":"model","parts":[{"text":' + LBack + '}]},"finishReason":"STOP"}]}'
    else
      Result := '{"candidates":[{"content":{"role":"model","parts":[{"functionCall":{"name":"' + FTool +
        '","args":' + FArguments + '}}]},"finishReason":"STOP"}]}';
  end
  else if ARequest.Contains('/responses') then
  begin
    if LBack <> '' then
      Result := '{"id":"r","status":"completed","model":"m","output":[{"type":"message","id":"i","role":"assistant",' +
        '"status":"completed","content":[{"type":"output_text","text":' + LBack + ',"annotations":[]}]}]}'
    else
      Result := '{"id":"r","status":"completed","model":"m","output":[{"type":"function_call","id":"f","call_id":"c1",' +
        '"name":"' + FTool + '","arguments":' + Quoted(FArguments) + ',"status":"completed"}]}';
  end
  else if LBack <> '' then
    Result := '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"stop","message":' +
      '{"role":"assistant","content":' + LBack + '}}]}'
  else
    Result := '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"tool_calls","message":' +
      '{"role":"assistant","content":null,"tool_calls":[{"id":"c1","type":"function","function":{"name":"' + FTool +
      '","arguments":' + Quoted(FArguments) + '}}]}}]}';
end;

// In the latest request
function TMCPChatTests.Offered(const AName: string): Boolean;
begin
  Result := FHttp.Body(FHttp.CountOf('') - 1).Contains('"name":"' + AName + '","description"');
end;

procedure TMCPChatTests.Every_Kind_Of_Provider_Can_Use_A_Tool;
var
  LProvider: string;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FTool := 'join';
  FArguments := '{"one":"answer-","two":"J"}';
  for LProvider in ['Ollama', 'Anthropic', 'Gemini', 'OpenAIResponses'] do
  begin
    Use(LProvider);
    FAsked.Clear;
    Assert.Contains(FChat.Ask('go'), 'answer-J', LProvider);
    Assert.AreEqual('join{"one":"answer-","two":"J"}', FAsked.Text.Trim, LProvider);
  end;
end;

procedure TMCPChatTests.Approval_Is_Needed;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  // In the background too, where the question has to go to the main thread
  FChat.Send('go');
  Pump(function: Boolean begin Result := not FChat.Busy end);
  Assert.AreEqual('', FErrors.Text);
  Assert.AreEqual('ping{}', FAsked.Text.Trim);
  Assert.Contains(FChat.LastResponse.Content, 'answer-P');
end;

procedure TMCPChatTests.Refused_Call_Does_Not_Reach_The_Server;
var
  LAnswer: string;
begin
  FAllow := False;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  LAnswer := FChat.Ask('go');
  Assert.Contains(LAnswer, 'did not allow');
  Assert.DoesNotContain(FTransport.Log, 'tools/call');
end;

procedure TMCPChatTests.Without_An_Approver_It_Is_An_Error;
begin
  FServer.OnApproveCall := nil;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FChat.OnError := nil;
  Assert.WillRaiseWithMessageRegex(procedure begin FChat.Ask('go') end, EIntelligenceError, 'Server needs OnApproveCall');
  FServer.Approval := maNever;
  Assert.Contains(FChat.Ask('go'), 'answer-P');
end;

procedure TMCPChatTests.Only_Writing_Tools_Need_Approval;
var
  LTools: string;
begin
  LTools := '{"tools":[{"name":"look","annotations":{"readOnlyHint":true}},{"name":"write"}],' +
    '"content":[{"type":"text","text":"answer-W"}]}';
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      Result := TScriptTransport.Create(NewServer(LTools));
    end;
  FServer.Approval := maAskUnlessReadOnly;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FTool := 'look';
  Assert.Contains(FChat.Ask('go'), 'answer-W');
  Assert.AreEqual(0, FAsked.Count);
  FTool := 'write';
  Assert.Contains(FChat.Ask('go'), 'answer-W');
  Assert.AreEqual('write{}', FAsked.Text.Trim);
end;

procedure TMCPChatTests.Failed_Tool_Is_Told_To_The_Model;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FTool := 'fail';
  Assert.Contains(FChat.Ask('go'), 'answer-F');
  // Forgotten arguments as well
  FTool := 'join';
  Assert.Contains(FChat.Ask('go'), 'Missing required argument');
end;

procedure TMCPChatTests.Only_Allowed_Tools_Are_Offered;
begin
  FServer.AllowedTools.Text := 'ping';
  FServer.Open;
  Assert.AreEqual(7, Integer(Length(FServer.Tools)));
  FChat.RegisterFunctions(FServer);
  FChat.Ask('go');
  Assert.IsTrue(Offered('ping'));
  Assert.IsFalse(Offered('join'));
end;

procedure TMCPChatTests.Names_Do_Not_Clash;
begin
  FServer.Open;
  // The server comes first, and still does not get the name
  FChat.RegisterFunctions(FServer);
  FChat.RegisterFunction('ping', 'Mine', '{"type":"object","properties":{}}',
    function(const AArguments: TJSONObject): string
    begin
      Result := 'answer-M';
    end);
  Assert.Contains(FChat.Ask('go'), 'answer-M');
  Assert.IsTrue(Offered('ping_2'));
  FTool := 'ping_2';
  Assert.Contains(FChat.Ask('go'), 'answer-P');
end;

procedure TMCPChatTests.Names_Are_Made_Acceptable;
var
  LLong: string;
begin
  LLong := StringOfChar('x', 100);
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      Result := TScriptTransport.Create(NewServer('{"tools":[{"name":"files.read"},{"name":"files/read"},{"name":"' +
        LLong + '1"},{"name":"' + LLong + '2"}]}'));
    end;
  FServer.ToolPrefix := '1_';
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FTool := '_1_files_read';
  FChat.Ask('go');
  Assert.IsTrue(Offered('_1_files_read'));
  Assert.IsTrue(Offered('_1_files_read_2'));
  Assert.IsTrue(Offered('_1_' + StringOfChar('x', 61)));
  Assert.IsTrue(Offered('_1_' + StringOfChar('x', 59) + '_2'));
  Assert.AreEqual('files.read{}', FAsked.Text.Trim, 'the server and the user know it by its own name');
end;

// Strict mode refuses parts of JSON Schema that a server may well use, and
// Gemini has a field of its own for a schema like that
procedure TMCPChatTests.Foreign_Schemas_Are_Not_Called_Strict;
begin
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      Result := TScriptTransport.Create(NewServer('{"tools":[{"name":"ping","inputSchema":{"$schema":"x","type":"object",' +
        '"properties":{"a":{"type":"string","format":"uri"}},"required":["a"],"additionalProperties":false}}]}'));
    end;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  Use('OpenAIResponses');
  FChat.Ask('go');
  Assert.Contains(FHttp.Body(0), '"strict":false');
  Assert.DoesNotContain(FHttp.Body(0), '$schema');
  Use('Gemini');
  FChat.Ask('go');
  Assert.Contains(FHttp.Body(2), '"parametersJsonSchema":{');
end;

procedure TMCPChatTests.Closed_Server_Offers_Nothing;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FServer.Close;
  Assert.IsFalse(FServer.Active);
  FTool := 'ping';
  // The chat has no functions now, so the model of the test fails; what was
  // offered is all that counts
  FChat.Ask('go');
  Assert.IsFalse(Offered('ping'));
  FServer.Open;
  Assert.Contains(FChat.Ask('go'), 'answer-P');
end;

procedure TMCPChatTests.Freed_Server_Is_Forgotten;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FreeAndNil(FServer);
  FChat.Ask('go');
  Assert.IsFalse(Offered('ping'));
end;

procedure TMCPChatTests.Ended_Server_Is_Started_Again;
var
  LEnd: Boolean;
begin
  LEnd := True;
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      FTransport := TScriptTransport.Create(
        function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
        begin
          if LEnd and (AMethod = 'tools/call') then
          begin
            LEnd := False;
            Exit('END');
          end;
          Result := FService.Process(AMessage.ToJSON);
        end);
      Result := FTransport;
    end;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  // Not by itself: the tool may have done its work already
  Assert.Contains(FChat.Ask('go'), 'has ended');
  Assert.Contains(FChat.Ask('go'), 'answer-P');
  Assert.AreEqual(2, FTransport.Opened);
end;

procedure TMCPChatTests.Slow_Tool_Does_Not_End_The_Chat;
begin
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      Result := TScriptTransport.Create(
        function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
        begin
          Result := '';
          if AMethod <> 'tools/call' then
            Result := FService.Process(AMessage.ToJSON);
        end);
    end;
  FServer.TimeLimit := 1;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  Assert.Contains(FChat.Ask('go'), 'took too long');
  // The limit of the whole request does
  FConnection.TimeLimit := 1;
  FServer.Close;
  FServer.TimeLimit := 0;
  FServer.Open;
  FChat.OnError := nil;
  Assert.WillRaiseWithMessageRegex(procedure begin FChat.Ask('go') end, EIntelligenceError, 'within the time limit');
end;

procedure TMCPChatTests.Changed_Tools_Are_Read_Again;
var
  LName: string;
begin
  LName := 'first';
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      FTransport := TScriptTransport.Create(
        function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
        begin
          Result := '';
          if AMethod = 'initialize' then
            Result := Answer(AId, OLD_HELLO)
          else if AMethod = 'tools/list' then
            Result := Answer(AId, '{"tools":[{"name":"' + LName + '"}]}')
          else if AId <> '' then
            Result := Failure(AId, -32601);
        end);
      Result := FTransport;
    end;
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  LName := 'second';
  FTransport.Say('{"jsonrpc":"2.0","method":"notifications/tools/list_changed"}');
  Sleep(200);
  CheckSynchronize;
  FTool := 'second';
  FChat.Ask('go');
  Assert.IsTrue(Offered('second'));
  Assert.IsFalse(Offered('first'));
end;

procedure TMCPChatTests.Opens_In_The_Background;
begin
  FServer.OpenInBackground;
  Assert.IsTrue(FServer.Opening);
  Assert.IsFalse(FServer.Active);
  Pump(function: Boolean begin Result := FDone end);
  Assert.AreEqual('', FErrors.Text);
  Assert.IsTrue(FServer.Active);
  Assert.IsFalse(FServer.Opening);
  Assert.AreEqual('Tools', FServer.ServerName);
  Assert.AreEqual(7, Integer(Length(FServer.Tools)));
end;

procedure TMCPChatTests.Failure_In_The_Background_Is_Reported;
begin
  FServer.OnCreateTransport := nil;
  FServer.Command := 'no-such-program-at-all';
  FServer.OpenInBackground;
  Pump(function: Boolean begin Result := FDone end);
  Assert.Contains(FErrors.Text, 'not found');
  Assert.IsFalse(FServer.Active);
  Assert.IsFalse(FServer.Opening);
end;

procedure TMCPChatTests.Close_While_Opening;
var
  LWatch: TStopwatch;
begin
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      Result := TScriptTransport.Create(
        function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
        begin
          Result := ''; // never
        end);
    end;
  FServer.OpenInBackground;
  Sleep(100);
  LWatch := TStopwatch.StartNew;
  FServer.Close;
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 2000);
  Sleep(100);
  CheckSynchronize;
  Assert.IsFalse(FDone, 'neither opened nor failed');
  // Nor when the component has gone
  FServer.OpenInBackground;
  FreeAndNil(FServer);
  Sleep(100);
  CheckSynchronize;
  Assert.IsFalse(FDone);
end;

procedure TMCPChatTests.Free_Chat_While_It_Waits_For_Approval;
var
  LWatch: TStopwatch;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FChat.Send('go');
  Sleep(700); // the question is waiting for the main thread, which is here
  LWatch := TStopwatch.StartNew;
  FreeAndNil(FChat);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 2000);
  CheckSynchronize;
  Assert.AreEqual(0, FAsked.Count, 'nobody waits for the answer any more');
  Assert.DoesNotContain(FTransport.Log, 'tools/call');
end;

procedure TMCPChatTests.Cancel_While_It_Waits_For_Approval;
begin
  FServer.Open;
  FChat.RegisterFunctions(FServer);
  FChat.Send('go');
  Sleep(700);
  FChat.Cancel;
  Pump(function: Boolean begin Result := not FChat.Busy end);
  Assert.DoesNotContain(FTransport.Log, 'tools/call');
end;

procedure TMCPChatTests.Missing_Key_Is_Reported;
begin
  FServer.OnCreateTransport := nil;
  FServer.Command := ParamStr(0);
  FServer.StoredKeys.Text := 'TOKEN=mcp_test_no_such_key';
  Assert.WillRaiseWithMessageRegex(procedure begin FServer.Open end, EIntelligenceError, 'no key "mcp_test_no_such_key"');
end;

// This program as the server of TMCPProcessTests
procedure ShowArguments;
var
  LText: string;
  LBytes: TBytes;
  I: Integer;
  {$IFDEF MSWINDOWS}
  LList: PPWideChar;
  {$ENDIF}
begin
  LText := '';
  {$IFDEF MSWINDOWS}
  LList := CommandLineToArgvW(GetCommandLine, I); // as most programs do it, unlike ParamStr
  Inc(LList, 3);
  for I := 3 to I - 1 do
  begin
    LText := LText + '<' + LList^ + '>';
    Inc(LList);
  end;
  {$ELSE}
  for I := 3 to ParamCount do
    LText := LText + '<' + ParamStr(I) + '>';
  {$ENDIF}
  LBytes := TEncoding.UTF8.GetBytes(LText);
  FileWrite({$IFDEF MSWINDOWS} GetStdHandle(STD_ERROR_HANDLE) {$ELSE} 2 {$ENDIF}, LBytes[0], Length(LBytes));
  Halt(4);
end;

// As our own weather server did before it changed to UTF-8
procedure PlayAnsiServer;
var
  LService: TToolService;
  LLine: string;
  LBytes: TBytes;
  LOut: THandleStream;
  I: Integer;
begin
  LService := TToolService.Create;
  // Not with Writeln, which writes UTF-8 on macOS and Linux
  LOut := THandleStream.Create({$IFDEF MSWINDOWS} GetStdHandle(STD_OUTPUT_HANDLE) {$ELSE} 1 {$ENDIF});
  try
    while not Eof do
    begin
      Readln(LLine);
      LLine := LService.Process(LLine);
      if LLine = '' then
        Continue;
      LBytes := TEncoding.ASCII.GetBytes(LLine.Replace('answer-P', 'answer-~') + #10);
      for I := 0 to High(LBytes) do
        if LBytes[I] = Ord('~') then
          LBytes[I] := $B0;
      LOut.WriteBuffer(LBytes, Length(LBytes));
    end;
  finally
    LOut.Free;
    LService.Free;
  end;
  Halt(0);
end;

procedure PlayServer;
var
  LService: TToolService;
begin
  if ParamStr(2) = 'refuse' then
  begin
    Writeln(ErrOutput, 'I will not start');
    Halt(3);
  end;
  if ParamStr(2) = 'arguments' then
    ShowArguments;
  if ParamStr(2) = 'ansi' then
    PlayAnsiServer;
  Writeln(ErrOutput, 'Started');
  LService := TToolService.Create;
  try
    LService.Run;
  finally
    LService.Free;
  end;
  Halt(0);
end;

initialization
  if ParamStr(1) = SERVER_SWITCH then
    PlayServer;
  TDUnitX.RegisterTestFixture(TMCPClientTests);
  TDUnitX.RegisterTestFixture(TMCPProcessTests);
  TDUnitX.RegisterTestFixture(TMCPChatTests);

end.
