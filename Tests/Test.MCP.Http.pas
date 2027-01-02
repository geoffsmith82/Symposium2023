unit Test.MCP.Http;

// The MCP client with servers at a web address. They are played in this
// program. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  DUnitX.TestFramework,
  IdContext,
  IdCustomHTTPServer,
  IdHTTPServer,
  MCP.Client,
  MCP.Client.Http,
  Intelligence.MCP,
  Test.MCP.Client;

type
  // A request that has arrived, and the means to answer it
  TCall = class
  private
    FContext: TIdContext;
    FReply: TIdHTTPResponseInfo;
    FStreaming: Boolean;
  public
    CutOff: Boolean; // the stream ends without saying so
    Verb, Path, Query, Text: string;
    Headers: TStringList; // Name=value
    Message: TJSONObject;
    Method, Id: string;
    constructor Create(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    destructor Destroy; override;
    function Header(const AName: string): string;
    procedure Answer(const AResult: string);
    procedure Reply(AStatus: Integer; const AType, AText: string);
    procedure AddHeader(const AName, AValue: string);
    // For an answer that comes in pieces
    procedure StartStream;
    procedure Stream(const AText: string);
    procedure StreamBytes(const ABytes: TBytes);
    // True when the client has closed the connection within that time
    function IsGone(AMilliseconds: Integer): Boolean;
  end;

  TPlay = reference to procedure(ACall: TCall);

  TMCPWebServer = class
  private
    FServer: TIdHTTPServer;
    FPlay: TPlay;
    FLog: TStringList;
    procedure AcceptAnyAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
    procedure Handle(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
  public
    constructor Create(const APlay: TPlay);
    destructor Destroy; override;
    function URL: string;
    procedure Note(const AText: string);
    // The methods, or the verb when there is none, in order of arrival
    function Log: string;
    function WaitForLog(const AText: string): Boolean;
  end;

  [TestFixture]
  TMCPHttpTests = class
  private
    FServer: TMCPWebServer;
    FClient: TMCPClient;
    FService: TToolService;
    FClientLog: string;
    FKey: string;
    procedure Use(const APlay: TPlay; const AHeaders: TArray<string> = nil; const ASecrets: TArray<string> = nil);
    // A server of the new revision, with APlay for what it does not do itself
    function Modern(const APlay: TPlay): TPlay;
    function Legacy(const ASession: string; const APlay: TPlay): TPlay;
    procedure CheckFails(const AWork: TProc; const AMessage: string);
    procedure ResolveKey(Sender: TObject; const AKeyName: string; var AApiKey: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure New_Server_Gets_Its_Headers;
    [Test] procedure Resources_And_Prompts_Have_Their_Names_In_The_Headers;
    [Test] procedure Old_Server_Gets_Its_Session;
    [Test] procedure Old_Server_Without_A_Session;
    [Test] procedure Requests_Wait_For_The_End_Of_The_Handshake;
    [Test] procedure Answers_In_A_Stream;
    [Test] procedure Stream_That_Does_Not_End;
    [Test] procedure Stream_Of_An_Old_Server_Is_Taken_Up_Again;
    [Test] procedure Stream_That_Breaks_Off_Is_An_Error;
    [Test] procedure Lost_Session_Is_Replaced;
    [Test] procedure Lost_Session_With_Many_Calls;
    [Test] procedure Stopped_Call_Closes_The_Connection;
    [Test] procedure Old_Server_Is_Told_Of_A_Stopped_Call;
    [Test] procedure Close_Does_Not_Wait_For_An_Answer;
    [Test] procedure Close_Does_Not_Wait_For_The_Session_To_End;
    [Test] procedure Header_Values_Are_Encoded;
    [Test] procedure Arguments_Are_Repeated_In_Headers;
    [Test] procedure Tools_With_Wrong_Headers_Are_Left_Out;
    [Test] procedure Changed_Headers_Are_Looked_Up;
    [Test] procedure Failures_Are_Explained;
    [Test] procedure Failed_Request_Leaves_The_Server_Open;
    [Test] procedure No_Server_At_All;
    [Test] procedure Refused_Key_Is_Asked_Once;
    [Test] procedure Another_Path_Is_Followed;
    [Test] procedure Another_Server_Does_Not_Get_The_Key;
    [Test] procedure Secrets_Are_Not_Sent_Unencrypted;
    [Test] procedure Wrong_Headers_Are_Refused;
    [Test] procedure Cookies_Are_Returned;
    [Test] procedure Calls_Together;
    [Test] procedure Component_Uses_A_Url;
    [Test] procedure Component_Needs_One_Way_To_The_Server;
  end;

implementation

uses
  System.Diagnostics,
  IdGlobal,
  IdException,
  IdIOHandler,
  uAIRequest,
  Intelligence.Types;

const
  OLD_HELLO = '{"protocolVersion":"2025-06-18","capabilities":{"tools":{}},"serverInfo":{"name":"Old","version":"1"}}';
  NEW_HELLO = '{"resultType":"complete","supportedVersions":["2026-07-28"],"capabilities":{"tools":{}}}';
  TEXT_X = '{"content":[{"type":"text","text":"x"}]}';

{ TCall }

constructor TCall.Create(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  I: Integer;
begin
  inherited Create;
  FContext := AContext;
  FReply := AReply;
  Verb := ARequest.Command;
  Path := ARequest.Document;
  Query := ARequest.QueryParams;
  Headers := TStringList.Create;
  for I := 0 to ARequest.RawHeaders.Count - 1 do
    Headers.Values[ARequest.RawHeaders.Names[I]] := ARequest.RawHeaders.Values[ARequest.RawHeaders.Names[I]];
  if Assigned(ARequest.PostStream) then
  begin
    ARequest.PostStream.Position := 0;
    Text := ReadStringFromStream(ARequest.PostStream, -1, IndyTextEncoding_UTF8);
  end
  else
    Text := ARequest.FormParams; // Indy has read it
  Message := TJSONObject.ParseJSONValue(Text) as TJSONObject;
  if Assigned(Message) then
  begin
    Method := Message.GetValue<string>('method', 'answer');
    Id := Message.GetValue<string>('id', '');
  end;
end;

destructor TCall.Destroy;
begin
  Message.Free;
  Headers.Free;
  inherited;
end;

function TCall.Header(const AName: string): string;
begin
  Result := Headers.Values[AName];
end;

procedure TCall.Reply(AStatus: Integer; const AType, AText: string);
begin
  FReply.ResponseNo := AStatus;
  FReply.ContentType := AType;
  FReply.CharSet := 'utf-8';
  FReply.ContentText := AText;
end;

procedure TCall.Answer(const AResult: string);
begin
  Reply(200, 'application/json', '{"jsonrpc":"2.0","id":' + Id + ',"result":' + AResult + '}');
end;

procedure TCall.AddHeader(const AName, AValue: string);
begin
  FReply.CustomHeaders.AddValue(AName, AValue);
end;

procedure TCall.StartStream;
begin
  FReply.ContentType := 'text/event-stream';
  FReply.CloseConnection := True;
  FReply.TransferEncoding := 'chunked';
  FReply.WriteHeader;
  FStreaming := True;
end;

procedure TCall.StreamBytes(const ABytes: TBytes);
begin
  FContext.Connection.IOHandler.Write(IntToHex(Length(ABytes), 1) + #13#10);
  FContext.Connection.IOHandler.Write(TIdBytes(ABytes));
  FContext.Connection.IOHandler.Write(#13#10);
end;

procedure TCall.Stream(const AText: string);
begin
  StreamBytes(TEncoding.UTF8.GetBytes(AText));
end;

function TCall.IsGone(AMilliseconds: Integer): Boolean;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  try
    repeat
      FContext.Connection.IOHandler.CheckForDataOnSource(20);
      Result := not FContext.Connection.Connected;
    until Result or (LWatch.ElapsedMilliseconds > AMilliseconds);
  except
    on EIdException do
      Result := True;
  end;
end;

{ TMCPWebServer }

constructor TMCPWebServer.Create(const APlay: TPlay);
begin
  inherited Create;
  FPlay := APlay;
  FLog := TStringList.Create;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Handle;
  FServer.OnCommandOther := Handle; // DELETE
  FServer.KeepAlive := True;
  FServer.AutoStartSession := False;
  with FServer.Bindings.Add do
  begin
    IP := '127.0.0.1';
    Port := 0;
  end;
  FServer.OnParseAuthentication := AcceptAnyAuthentication;
  FServer.Active := True;
end;

destructor TMCPWebServer.Destroy;
begin
  FServer.Active := False;
  FServer.Free;
  FLog.Free;
  inherited;
end;

function TMCPWebServer.URL: string;
begin
  Result := 'http://127.0.0.1:' + FServer.Bindings[0].Port.ToString + '/mcp';
end;

procedure TMCPWebServer.Note(const AText: string);
begin
  TMonitor.Enter(FLog);
  try
    FLog.Add(AText);
  finally
    TMonitor.Exit(FLog);
  end;
end;

function TMCPWebServer.Log: string;
begin
  TMonitor.Enter(FLog);
  try
    Result := FLog.CommaText;
  finally
    TMonitor.Exit(FLog);
  end;
end;

function TMCPWebServer.WaitForLog(const AText: string): Boolean;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while not Log.Contains(AText) and (LWatch.ElapsedMilliseconds < 5000) do
    Sleep(10);
  Result := Log.Contains(AText);
end;

procedure TMCPWebServer.AcceptAnyAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
  var VUsername, VPassword: string; var VHandled: Boolean);
begin
  VHandled := True;
end;

procedure TMCPWebServer.Handle(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LCall: TCall;
begin
  LCall := TCall.Create(AContext, ARequest, AReply);
  try
    if LCall.Method <> '' then
      Note(LCall.Method)
    else
      Note(LCall.Verb);
    FPlay(LCall);
    if LCall.FStreaming and not LCall.CutOff and AContext.Connection.Connected then
      AContext.Connection.IOHandler.Write('0'#13#10#13#10);
  finally
    LCall.Free;
  end;
end;

{ TMCPHttpTests }

procedure TMCPHttpTests.Setup;
begin
  FService := TToolService.Create;
  FClientLog := '';
  FKey := '';
end;

procedure TMCPHttpTests.TearDown;
begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
  FreeAndNil(FService);
end;

procedure TMCPHttpTests.Use(const APlay: TPlay; const AHeaders, ASecrets: TArray<string>);
begin
  FServer := TMCPWebServer.Create(APlay);
  FClient := TMCPClient.Create(TMCPHttpTransport.Create(FServer.URL, AHeaders, ASecrets), 'Tester', '3');
  FClient.TimeLimit := 20;
  FClient.OnLog :=
    procedure(AText: string)
    begin
      FClientLog := FClientLog + AText + #10;
    end;
end;

// Refuses requests whose headers do not say the same as the message, as the
// specification wants it
function TMCPHttpTests.Modern(const APlay: TPlay): TPlay;
begin
  Result :=
    procedure(ACall: TCall)
    var
      LMeta: TJSONObject;
      LName: string;
    begin
      LName := '';
      if ACall.Method = 'tools/call' then
        LName := EncodeHeaderValue(ACall.Message.GetValue<string>('params.name'))
      else if ACall.Method = 'prompts/get' then
        LName := EncodeHeaderValue(ACall.Message.GetValue<string>('params.name'))
      else if ACall.Method = 'resources/read' then
        LName := EncodeHeaderValue(ACall.Message.GetValue<string>('params.uri'));
      if not ACall.Message.TryGetValue<TJSONObject>('params._meta', LMeta) or
        (ACall.Header('MCP-Protocol-Version') <> '2026-07-28') or
        (LMeta.GetValue('io.modelcontextprotocol/protocolVersion').Value <> '2026-07-28') or
        (ACall.Header('Mcp-Method') <> ACall.Method) or (ACall.Header('Mcp-Name') <> LName) or
        (ACall.Header('Mcp-Session-Id') <> '') then
        ACall.Reply(400, 'application/json', '{"jsonrpc":"2.0","id":null,"error":{"code":-32020,"message":"Header mismatch"}}')
      else if ACall.Method = 'server/discover' then
        ACall.Answer(NEW_HELLO)
      else
        APlay(ACall);
    end;
end;

// ASession '': it does not use them
function TMCPHttpTests.Legacy(const ASession: string; const APlay: TPlay): TPlay;
begin
  Result :=
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'server/discover' then
        ACall.Reply(400, 'application/json', '{"jsonrpc":"2.0","id":null,"error":{"code":-32000,"message":"No session"}}')
      else if ACall.Method = 'initialize' then
      begin
        if ASession <> '' then
          ACall.AddHeader('Mcp-Session-Id', ASession);
        ACall.Answer(OLD_HELLO);
      end
      else if (ACall.Header('Mcp-Session-Id') <> ASession) or (ACall.Header('MCP-Protocol-Version') <> '2025-06-18') then
        ACall.Reply(400, 'text/plain', 'wrong headers for ' + ACall.Method)
      else if ACall.Method = 'notifications/initialized' then
        ACall.Reply(202, 'text/plain', '')
      else if ACall.Verb = 'DELETE' then
        ACall.Reply(200, 'text/plain', '')
      else
        APlay(ACall);
    end;
end;

procedure TMCPHttpTests.CheckFails(const AWork: TProc; const AMessage: string);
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

procedure TMCPHttpTests.New_Server_Gets_Its_Headers;
var
  LAccept, LType, LOwn: string;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      LAccept := ACall.Header('Accept');
      LType := ACall.Header('Content-Type');
      LOwn := ACall.Header('X-Own') + '|' + ACall.Header('X-API-Key');
      ACall.Reply(200, 'application/json', FService.Process(ACall.Text));
    end), ['X-Own=a b=c'], ['X-API-Key=secret']);
  FClient.Open;
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual(6, Integer(Length(FClient.ListTools)));
  Assert.AreEqual('Z' + #$00FC + 'x', FClient.CallTool('join', '{"one":"Z\u00fc","two":"x"}').Text);
  Assert.AreEqual('application/json, text/event-stream', LAccept);
  Assert.StartsWith('application/json', LType);
  Assert.AreEqual('a b=c|secret', LOwn);
  FClient.Close;
  // No handshake, no session to end
  Assert.AreEqual('server/discover,tools/list,tools/call', FServer.Log);
end;

procedure TMCPHttpTests.Resources_And_Prompts_Have_Their_Names_In_The_Headers;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'resources/read' then
        ACall.Answer('{"resultType":"complete","contents":[{"uri":"a","text":"' + ACall.Header('Mcp-Name') + '"}]}')
      else
        ACall.Answer('{"resultType":"complete","messages":[{"role":"user","content":{"type":"text","text":"' +
          ACall.Header('Mcp-Name') + '"}}]}');
    end));
  FClient.Open;
  Assert.AreEqual('file:///a.txt', FClient.ReadResource('file:///a.txt')[0].Text);
  Assert.StartsWith('=?base64?', FClient.ReadResource('file:///' + #$00FC)[0].Text);
  Assert.AreEqual('review', FClient.GetPrompt('review').Messages[0].Content.Text);
end;

procedure TMCPHttpTests.Old_Server_Gets_Its_Session;
begin
  Use(Legacy('s-1',
    procedure(ACall: TCall)
    begin
      ACall.Reply(200, 'application/json', FService.Process(ACall.Text));
    end));
  FClient.Open;
  Assert.AreEqual('2025-06-18', FClient.ProtocolVersion);
  Assert.AreEqual('answer-P', FClient.CallTool('ping').Text);
  Assert.AreEqual('ab', FClient.CallTool('join', '{"one":"a","two":"b"}').Text);
  FClient.Close;
  Assert.AreEqual('server/discover,initialize,notifications/initialized,tools/call,tools/call,DELETE', FServer.Log);
  Assert.AreEqual('', FClientLog);
end;

procedure TMCPHttpTests.Old_Server_Without_A_Session;
begin
  Use(Legacy('',
    procedure(ACall: TCall)
    begin
      ACall.Answer(TEXT_X);
    end));
  FClient.Open;
  Assert.AreEqual('x', FClient.CallTool('a').Text);
  FClient.Close;
  Assert.DoesNotContain(FServer.Log, 'DELETE');
end;

procedure TMCPHttpTests.Requests_Wait_For_The_End_Of_The_Handshake;
var
  LReady: Boolean;
  LPlay: TPlay;
begin
  LReady := False;
  LPlay := Legacy('s',
    procedure(ACall: TCall)
    begin
      if LReady then
        ACall.Answer(TEXT_X)
      else
        ACall.Reply(400, 'text/plain', 'too early');
    end);
  Use(
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'notifications/initialized' then
      begin
        Sleep(300);
        LReady := True;
      end;
      LPlay(ACall);
    end);
  FClient.Open;
  Assert.AreEqual('x', FClient.CallTool('a').Text);
end;

procedure TMCPHttpTests.Answers_In_A_Stream;
begin
  Use(Modern(
    procedure(ACall: TCall)
    var
      LBytes: TBytes;
      I: Integer;
    begin
      ACall.StartStream;
      ACall.Stream(': hello'#13#10#13#10'event: message'#13#10 +
        'data: {"jsonrpc":"2.0","method":"notifications/message","params":{"data":"working"}}'#13#10#13#10);
      // Two lines of data make one message, each byte comes by itself, and the
      // lines end in all ways that are allowed
      LBytes := TEncoding.UTF8.GetBytes('data:{"jsonrpc":"2.0","id":' + ACall.Id + ','#13 +
        'data: "result":{"content":[{"type":"text","text":"Z' + #$00FC + #$6771 + '"}]}}'#10#10);
      for I := 0 to High(LBytes) do
        ACall.StreamBytes([LBytes[I]]);
    end));
  FClient.Open;
  Assert.AreEqual('Z' + #$00FC + #$6771, FClient.CallTool('a').Text);
  Assert.Contains(FClientLog, 'working');
end;

procedure TMCPHttpTests.Stream_That_Does_Not_End;
var
  LWatch: TStopwatch;
  LGone: Boolean;
begin
  LGone := False;
  Use(Modern(
    procedure(ACall: TCall)
    begin
      ACall.StartStream;
      ACall.Stream('data: {"jsonrpc":"2.0","id":' + ACall.Id + ',"result":' + TEXT_X + '}'#10#10);
      LGone := ACall.IsGone(8000);
    end));
  FClient.Open;
  LWatch := TStopwatch.StartNew;
  Assert.AreEqual('x', FClient.CallTool('a').Text);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 1500, 'the answer was there');
  FClient.Close;
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000, 'Close had to wait');
  FreeAndNil(FServer);
  Assert.IsTrue(LGone);
end;

// The server ends the connection twice before it has the answer
procedure TMCPHttpTests.Stream_Of_An_Old_Server_Is_Taken_Up_Again;
var
  LCall, LFrom: string;
begin
  Use(Legacy('s',
    procedure(ACall: TCall)
    begin
      ACall.StartStream;
      if ACall.Verb = 'POST' then
      begin
        LCall := ACall.Id;
        ACall.Stream('id: e1'#10'retry: 50'#10'data:'#10#10);
      end
      else
      begin
        LFrom := LFrom + ACall.Header('Last-Event-ID') + ';';
        ACall.CutOff := ACall.Header('Last-Event-ID') = 'e1';
        if ACall.Header('Last-Event-ID') = 'e1' then
          ACall.Stream('id: e2'#10'data: {"jsonrpc":"2.0","method":"notifications/progress"}'#10#10'id: no'#10'data: cut')
        else
          ACall.Stream('id: e3'#10'data: {"jsonrpc":"2.0","id":' + LCall + ',"result":' + TEXT_X + '}'#10#10);
      end;
    end));
  FClient.Open;
  Assert.AreEqual('x', FClient.CallTool('a').Text);
  Assert.AreEqual('e1;e2;', LFrom);
end;

procedure TMCPHttpTests.Stream_That_Breaks_Off_Is_An_Error;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      ACall.StartStream;
      ACall.Stream('id: e1'#10'data: {"jsonrpc":"2.0","method":"notifications/progress"}'#10#10);
    end));
  FClient.Open;
  CheckFails(procedure begin FClient.CallTool('a') end, 'without an answer');
  // The new revision does not take streams up again
  Assert.DoesNotContain(FServer.Log, 'GET');
end;

procedure TMCPHttpTests.Lost_Session_Is_Replaced;
var
  LNumber, LCalls: Integer;
begin
  LNumber := 0;
  LCalls := 0;
  Use(
    procedure(ACall: TCall)
    var
      LSession: string;
    begin
      if ACall.Method = 'initialize' then
        Inc(LNumber);
      LSession := 's' + LNumber.ToString;
      // It forgets the first session after the first call
      if (ACall.Method = 'tools/call') and (ACall.Header('Mcp-Session-Id') = 's1') and (LCalls = 1) then
      begin
        ACall.Reply(404, 'application/json', '{"jsonrpc":"2.0","id":null,"error":{"code":-32001,"message":"Session not found"}}');
        Exit;
      end;
      Legacy(LSession,
        procedure(ACall: TCall)
        begin
          Inc(LCalls);
          ACall.Reply(200, 'application/json', FService.Process(ACall.Text));
        end)(ACall);
    end);
  FClient.Open;
  Assert.AreEqual('ab', FClient.CallTool('join', '{"one":"a","two":"b"}').Text);
  Assert.AreEqual('cd', FClient.CallTool('join', '{"one":"c","two":"d"}').Text);
  Assert.AreEqual(2, LNumber);
  Assert.IsTrue(FClient.IsOpen);
  // The lost one is not ended
  Assert.DoesNotContain(FServer.Log, 'DELETE');
end;

procedure TMCPHttpTests.Lost_Session_With_Many_Calls;
var
  LNumber, LGood, I: Integer;
  LThreads: array[0..5] of TThread;
begin
  LNumber := 0;
  LGood := 0;
  Use(
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'initialize' then
        AtomicIncrement(LNumber);
      if (ACall.Method = 'tools/call') and (ACall.Header('Mcp-Session-Id') = 's1') then
      begin
        Sleep(Random(100));
        ACall.Reply(404, 'text/plain', '');
      end
      else if (ACall.Method = 'tools/call') or (ACall.Verb = 'DELETE') then
        ACall.Answer(TEXT_X)
      else
        Legacy('s' + LNumber.ToString, nil)(ACall);
    end);
  FClient.Open;
  for I := 0 to High(LThreads) do
  begin
    LThreads[I] := TThread.CreateAnonymousThread(
      procedure
      begin
        try
          if FClient.CallTool('a').Text = 'x' then
            AtomicIncrement(LGood);
        except
          on E: Exception do
            FServer.Note(E.Message);
        end;
      end);
    LThreads[I].FreeOnTerminate := False;
    LThreads[I].Start;
  end;
  for I := 0 to High(LThreads) do
  begin
    LThreads[I].WaitFor;
    LThreads[I].Free;
  end;
  Assert.AreEqual(Integer(Length(LThreads)), LGood, FServer.Log);
  Assert.AreEqual(2, LNumber, 'one new session is enough');
end;

procedure TMCPHttpTests.Stopped_Call_Closes_The_Connection;
var
  LGone: Boolean;
begin
  LGone := False;
  Use(Modern(
    procedure(ACall: TCall)
    begin
      ACall.StartStream;
      ACall.Stream(': working'#10#10);
      LGone := ACall.IsGone(8000);
      FServer.Note('gone');
    end));
  FClient.Open;
  FClient.TimeLimit := 1;
  Assert.WillRaise(procedure begin FClient.CallTool('a') end, ELLMTimeLimit);
  Assert.IsTrue(FServer.WaitForLog('gone'));
  Assert.IsTrue(LGone);
  Assert.DoesNotContain(FServer.Log, 'notifications/cancelled');
  Assert.IsTrue(FClient.IsOpen);
end;

procedure TMCPHttpTests.Old_Server_Is_Told_Of_A_Stopped_Call;
var
  LCall, LStopped: string;
begin
  Use(Legacy('s',
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'notifications/cancelled' then
      begin
        LStopped := ACall.Message.GetValue<string>('params.requestId');
        ACall.Reply(202, 'text/plain', '');
        FServer.Note('told');
      end
      else
      begin
        LCall := ACall.Id;
        ACall.IsGone(8000);
      end;
    end));
  FClient.Open;
  FClient.TimeLimit := 1;
  Assert.WillRaise(procedure begin FClient.CallTool('a') end, ELLMTimeLimit);
  Assert.IsTrue(FServer.WaitForLog('told'));
  Assert.AreEqual(LCall, LStopped);
  Assert.AreNotEqual('', LCall);
end;

procedure TMCPHttpTests.Close_Does_Not_Wait_For_An_Answer;
var
  LThread: TThread;
  LWatch: TStopwatch;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      ACall.IsGone(8000);
    end));
  FClient.Open;
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      Sleep(300);
      FClient.Close;
    end);
  LThread.FreeOnTerminate := False;
  LThread.Start;
  try
    LWatch := TStopwatch.StartNew;
    CheckFails(procedure begin FClient.CallTool('a') end, 'was closed');
    LThread.WaitFor;
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 2500);
  finally
    LThread.Free;
  end;
end;

procedure TMCPHttpTests.Close_Does_Not_Wait_For_The_Session_To_End;
var
  LWatch: TStopwatch;
  LPlay: TPlay;
begin
  LPlay := Legacy('s', nil);
  Use(
    procedure(ACall: TCall)
    begin
      if ACall.Verb = 'DELETE' then
        ACall.IsGone(8000)
      else
        LPlay(ACall);
    end);
  FClient.Open;
  LWatch := TStopwatch.StartNew;
  FClient.Close;
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 4000);
end;

// The examples of the specification
procedure TMCPHttpTests.Header_Values_Are_Encoded;
begin
  Assert.AreEqual('us-west1', EncodeHeaderValue('us-west1'));
  Assert.AreEqual('=?base64?SGVsbG8sIOS4lueVjA==?=', EncodeHeaderValue('Hello, ' + #$4E16 + #$754C));
  Assert.AreEqual('=?base64?IHBhZGRlZCA=?=', EncodeHeaderValue(' padded '));
  Assert.AreEqual('=?base64?bGluZTEKbGluZTI=?=', EncodeHeaderValue('line1'#10'line2'));
  Assert.AreEqual('=?base64?PT9iYXNlNjQ/bGl0ZXJhbD89?=', EncodeHeaderValue('=?base64?literal?='));
  Assert.AreEqual('=?base64??=', EncodeHeaderValue(''));
  Assert.DoesNotContain(EncodeHeaderValue(StringOfChar('a', 500) + #10), #13);
end;

procedure TMCPHttpTests.Arguments_Are_Repeated_In_Headers;
var
  LSeen: string;
  LNames: string;
begin
  Use(Modern(
    procedure(ACall: TCall)
    var
      LName: string;
    begin
      if ACall.Method = 'tools/list' then
        ACall.Answer('{"tools":[{"name":"t ' + #$00FC + '","inputSchema":{"type":"object","properties":{' +
          '"region":{"type":"string","x-mcp-header":"Region"},"n":{"type":"integer","x-mcp-header":"Count"},' +
          '"on":{"type":"boolean","x-mcp-header":"On"},"no":{"type":["string","null"],"x-mcp-header":"No"},' +
          '"a.b":{"type":"object","properties":{"c":{"type":"string","x-mcp-header":"Deep"}}},' +
          '"missing":{"type":"string","x-mcp-header":"Missing"},"plain":{"type":"string"}}}}]}')
      else
      begin
        LSeen := '';
        for LName in ['Region', 'Count', 'On', 'No', 'Deep', 'Missing', 'plain'] do
          LSeen := LSeen + ACall.Header('Mcp-Param-' + LName) + '|';
        LNames := ACall.Header('Mcp-Name');
        ACall.Answer(TEXT_X);
      end;
    end));
  FClient.Open;
  Assert.AreEqual(1, Integer(Length(FClient.ListTools)));
  Assert.AreEqual('x', FClient.CallTool('t ' + #$00FC,
    '{"region":"us-west1","n":42.0,"on":true,"no":null,"a.b":{"c":"d\r\nX-Evil: 1"},"plain":"p"}').Text);
  Assert.AreEqual('us-west1|42|true||=?base64?ZA0KWC1FdmlsOiAx?=|||', LSeen);
  Assert.AreEqual('=?base64?dCDDvA==?=', LNames);
end;

function Tool(const AName, AProperties: string): string;
begin
  Result := ',{"name":"' + AName + '","inputSchema":{"type":"object","properties":{' + AProperties + '}}}';
end;

procedure TMCPHttpTests.Tools_With_Wrong_Headers_Are_Left_Out;
var
  LTool: TMCPTool;
  LNames: string;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      ACall.Answer('{"tools":[{"name":"good"}' +
        Tool('empty', '"a":{"type":"string","x-mcp-header":""}') +
        Tool('space', '"a":{"type":"string","x-mcp-header":"a b"}') +
        Tool('twice', '"a":{"type":"string","x-mcp-header":"A"},"b":{"type":"string","x-mcp-header":"a"}') +
        Tool('number', '"a":{"type":"number","x-mcp-header":"A"}') +
        Tool('items', '"a":{"type":"array","items":{"type":"string","x-mcp-header":"A"}}') +
        Tool('choice', '"a":{"anyOf":[{"type":"string","x-mcp-header":"A"}]}') +
        // The name of an argument, and data, are not annotations
        Tool('also-good', '"x-mcp-header":{"type":"object","default":{"x-mcp-header":5}}') + ']}');
    end));
  FClient.Open;
  for LTool in FClient.ListTools do
    LNames := LNames + LTool.Name + ' ';
  Assert.AreEqual('good also-good ', LNames);
  Assert.Contains(FClientLog, 'twice of the MCP server is left out');
end;

procedure TMCPHttpTests.Changed_Headers_Are_Looked_Up;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'tools/list' then
        ACall.Answer('{"tools":[{"name":"a","inputSchema":{"type":"object","properties":{"p":{"type":"string","x-mcp-header":"P"}}}}]}')
      else if ACall.Header('Mcp-Param-P') <> 'v' then
        ACall.Reply(400, 'application/json', '{"jsonrpc":"2.0","id":' + ACall.Id + ',"error":{"code":-32020,"message":"Header mismatch"}}')
      else
        ACall.Answer(TEXT_X);
    end));
  FClient.Open;
  // Without the list it cannot know
  Assert.AreEqual('x', FClient.CallTool('a', '{"p":"v"}').Text);
  Assert.AreEqual('server/discover,tools/call,tools/list,tools/call', FServer.Log);
  // It is tried again only once
  CheckFails(procedure begin FClient.CallTool('a', '{"p":"w"}') end, 'Header mismatch');
end;

procedure TMCPHttpTests.Failures_Are_Explained;
var
  LStatus: Integer;
  LText: string;

  procedure Check(AStatus: Integer; const AText, AMessage: string);
  begin
    LStatus := AStatus;
    LText := AText;
    CheckFails(procedure begin FClient.CallTool('a') end, AMessage);
  end;

begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      ACall.Reply(LStatus, 'application/json', LText);
    end));
  FClient.Open;
  Check(401, '{"error":"invalid_token","error_description":"It has expired"}', 'valid key (HTTP 401): It has expired');
  Check(403, 'Not for you', 'refused access (HTTP 403): Not for you');
  Check(429, '', 'too many requests');
  Check(500, '<html>long page</html>', 'The MCP server failed (HTTP 500)');
  Check(503, 'busy'#13#10'now', '(HTTP 503): busy  now');
  Check(404, '', 'no MCP server at this address');
  Check(404, '{"jsonrpc":"2.0","id":null,"error":{"code":-32601,"message":"No such method"}}', 'No such method');
  Check(200, '', 'without an answer');
  Check(202, '', 'without an answer');
  Check(200, '<html>Sign in to the network</html>', 'without an answer');
  Check(200, '{"jsonrpc":"2.0","id":77777,"result":{}}', 'without an answer');
end;

procedure TMCPHttpTests.Failed_Request_Leaves_The_Server_Open;
var
  LCount: Integer;
begin
  LCount := 0;
  Use(Modern(
    procedure(ACall: TCall)
    begin
      Inc(LCount);
      if LCount = 1 then
        ACall.Reply(503, 'text/plain', '')
      else
        ACall.Answer(TEXT_X);
    end));
  FClient.Open;
  CheckFails(procedure begin FClient.CallTool('a') end, '503');
  Assert.IsTrue(FClient.IsOpen);
  Assert.AreEqual('x', FClient.CallTool('a').Text);
end;

procedure TMCPHttpTests.No_Server_At_All;
var
  LURL: string;
begin
  Use(Modern(nil));
  LURL := FServer.URL;
  FreeAndNil(FClient);
  FreeAndNil(FServer);
  FClient := TMCPClient.Create(TMCPHttpTransport.Create(LURL));
  CheckFails(procedure begin FClient.Open end, 'could not be reached');
  Assert.IsFalse(FClient.IsOpen);
  FreeAndNil(FClient);
  FClient := TMCPClient.Create(TMCPHttpTransport.Create('ftp://127.0.0.1/mcp'));
  CheckFails(procedure begin FClient.Open end, 'has to start with https://');
end;

procedure TMCPHttpTests.Refused_Key_Is_Asked_Once;
begin
  Use(
    procedure(ACall: TCall)
    begin
      ACall.Reply(401, 'text/plain', '');
    end);
  CheckFails(procedure begin FClient.Open end, 'HTTP 401');
  Assert.AreEqual('server/discover', FServer.Log);
end;

procedure TMCPHttpTests.Another_Path_Is_Followed;
var
  LPlay: TPlay;
begin
  LPlay := Modern(
    procedure(ACall: TCall)
    begin
      ACall.Answer(TEXT_X);
    end);
  Use(
    procedure(ACall: TCall)
    begin
      if ACall.Path = '/mcp' then
      begin
        ACall.AddHeader('Location', '/mcp/');
        ACall.Reply(307, 'text/plain', '');
      end
      else
        LPlay(ACall);
    end);
  FClient.Open;
  Assert.AreEqual('x', FClient.CallTool('a').Text);
  // The new address is remembered
  Assert.AreEqual('server/discover,server/discover,tools/call', FServer.Log);
end;

procedure TMCPHttpTests.Another_Server_Does_Not_Get_The_Key;
var
  LOther: TMCPWebServer;
begin
  LOther := TMCPWebServer.Create(Modern(nil));
  try
    Use(
      procedure(ACall: TCall)
      begin
        ACall.AddHeader('Location', LOther.URL);
        ACall.Reply(307, 'text/plain', '');
      end, nil, ['Authorization=Bearer secret']);
    CheckFails(procedure begin FClient.Open end, 'has moved to ' + LOther.URL);
    Assert.AreEqual('', LOther.Log);
  finally
    LOther.Free;
  end;
end;

procedure TMCPHttpTests.Secrets_Are_Not_Sent_Unencrypted;
begin
  FClient := TMCPClient.Create(TMCPHttpTransport.Create('http://example.invalid/mcp', nil, ['Authorization=Bearer secret']));
  CheckFails(procedure begin FClient.Open end, 'unencrypted');
  FreeAndNil(FClient);
  // A name that only looks local
  FClient := TMCPClient.Create(TMCPHttpTransport.Create('http://localhost.example.invalid/mcp', nil, ['Authorization=Bearer secret']));
  CheckFails(procedure begin FClient.Open end, 'unencrypted');
  FreeAndNil(FClient);
  // Nothing to hide
  FClient := TMCPClient.Create(TMCPHttpTransport.Create('http://example.invalid/mcp'));
  CheckFails(procedure begin FClient.Open end, 'could not be reached');
end;

procedure TMCPHttpTests.Wrong_Headers_Are_Refused;

  procedure Check(const AHeader, AMessage: string);
  begin
    FreeAndNil(FClient);
    FClient := TMCPClient.Create(TMCPHttpTransport.Create('https://example.invalid/mcp', nil, [AHeader]));
    try
      FClient.Open;
      Assert.Fail('no error');
    except
      on E: EMCPError do
      begin
        Assert.Contains(E.Message, AMessage);
        Assert.DoesNotContain(E.Message, 'secret');
      end;
    end;
  end;

begin
  Check('secret', 'Name=value');
  Check('a b=secret', 'Name=value');
  Check('X-Key=secret'#13#10'X-Evil: 1', 'X-Key has characters');
end;

procedure TMCPHttpTests.Cookies_Are_Returned;
var
  LCookie: string;
  LPlay: TPlay;
begin
  LPlay := Modern(
    procedure(ACall: TCall)
    begin
      LCookie := ACall.Header('Cookie');
      ACall.Answer(TEXT_X);
    end);
  Use(
    procedure(ACall: TCall)
    begin
      if ACall.Method = 'server/discover' then
        ACall.AddHeader('Set-Cookie', 'node=7; Path=/');
      LPlay(ACall);
    end);
  FClient.Open;
  FClient.CallTool('a');
  Assert.Contains(LCookie, 'node=7');
end;

procedure TMCPHttpTests.Calls_Together;
var
  LThreads: array[0..7] of TThread;
  LWrong, I: Integer;

  function Caller(ANumber: Integer): TThread;
  begin
    Result := TThread.CreateAnonymousThread(
      procedure
      var
        N: Integer;
      begin
        for N := 1 to 15 do
          try
            if FClient.CallTool('t' + ANumber.ToString).Text <> 't' + ANumber.ToString then
              AtomicIncrement(LWrong);
          except
            AtomicIncrement(LWrong);
          end;
      end);
    Result.FreeOnTerminate := False;
  end;

begin
  LWrong := 0;
  Use(Modern(
    procedure(ACall: TCall)
    begin
      Sleep(Random(10));
      ACall.Answer(TEXT_X.Replace('"x"', '"' + ACall.Message.GetValue<string>('params.name') + '"'));
    end));
  FClient.Open;
  for I := 0 to High(LThreads) do
    LThreads[I] := Caller(I);
  for I := 0 to High(LThreads) do
    LThreads[I].Start;
  for I := 0 to High(LThreads) do
  begin
    LThreads[I].WaitFor;
    LThreads[I].Free;
  end;
  Assert.AreEqual(0, LWrong);
end;

procedure TMCPHttpTests.ResolveKey(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := '';
  if AKeyName.StartsWith('mcp_test_') then
    AApiKey := 'key-' + AKeyName;
end;

procedure TMCPHttpTests.Component_Uses_A_Url;
var
  LServer: TIntelligenceMCPServer;
begin
  Use(Modern(
    procedure(ACall: TCall)
    begin
      FKey := ACall.Header('Authorization') + '|' + ACall.Header('X-API-Key') + '|' + ACall.Header('X-Team');
      ACall.Reply(200, 'application/json', FService.Process(ACall.Text));
    end));
  LServer := TIntelligenceMCPServer.Create(nil);
  try
    LServer.URL := FServer.URL;
    LServer.TokenKey := 'mcp_test_token';
    LServer.StoredKeys.Text := 'X-API-Key=mcp_test_other';
    LServer.Headers.Text := 'X-Team=blue';
    LServer.OnResolveApiKey := ResolveKey;
    LServer.Open;
    Assert.AreEqual(6, Integer(Length(LServer.Tools)));
    Assert.AreEqual('answer-P', LServer.CallTool('ping').Text);
    Assert.AreEqual('Bearer key-mcp_test_token|key-mcp_test_other|blue', FKey);
    LServer.Close;
    LServer.TokenKey := 'unknown';
    Assert.WillRaiseWithMessageRegex(procedure begin LServer.Open end, EIntelligenceError, 'no key "unknown"');
  finally
    LServer.Free;
  end;
end;

procedure TMCPHttpTests.Component_Needs_One_Way_To_The_Server;
var
  LServer: TIntelligenceMCPServer;
begin
  LServer := TIntelligenceMCPServer.Create(nil);
  try
    LServer.Name := 'Server';
    Assert.WillRaiseWithMessageRegex(procedure begin LServer.Open end, EIntelligenceError, 'Server needs a URL or a Command');
    LServer.URL := 'https://example.invalid/mcp';
    LServer.Command := 'a.exe';
    Assert.WillRaiseWithMessageRegex(procedure begin LServer.Open end, EIntelligenceError, 'both');
  finally
    LServer.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPHttpTests);

end.
