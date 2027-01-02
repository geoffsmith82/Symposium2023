unit Test.MCP.OAuth;

// Signing in to an MCP server through the browser. The server, the place to
// sign in and the browser are all played in this program. No network, no API
// key, and no real browser.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  DUnitX.TestFramework,
  MCP.Client,
  MCP.Client.Http,
  MCP.Client.OAuth,
  Intelligence.MCP,
  Test.MCP.Http;

type
  // An MCP server that wants a token, together with the server that gives them.
  // It is strict: what the specification asks of a client it checks.
  TSignInServer = class
  private
    FServer: TMCPWebServer;
    FLock: TCriticalSection;
    FCode, FChallenge, FRedirect, FScope: string;
    FCount: Integer;
    FNotes: TStringList;
    procedure Play(ACall: TCall);
    procedure PlayMCP(ACall: TCall);
    procedure Authorize(ACall: TCall);
    procedure GiveToken(ACall: TCall);
    procedure RegisterClient(ACall: TCall);
    function Identified(ACall: TCall; AForm: TStrings): Boolean;
  public
    // How it behaves
    Issuer: string;            // what it calls itself; '' for its address
    Metadata: TJSONObject;     // put in its description, or taken out when null
    Resource: string;
    NoResource, RootOnly, OpenIdOnly, NoChallenge, Old: Boolean;
    Secret, SecretMethod: string;
    ClientId: string;          // of the client that it knows
    AnswerIssuer: string;      // '' for none
    Refusal: string;
    WrongFirst: Boolean;       // answers with a wrong state before the right one
    NeedsScope: string;        // for a call
    ExpiresIn: Integer;
    // What happened
    AccessToken, RefreshToken: string;
    LastQuery, LastRegistration: string;
    Registrations, Renewals, Exchanges, SignIns: Integer;
    Problem: string;           // what the client did wrong
    constructor Create;
    destructor Destroy; override;
    function Origin: string;
    function URL: string;
    procedure EndToken;        // it is no longer valid
  end;

  [TestFixture]
  TMCPSignInTests = class
  private
    FServer: TSignInServer;
    FClient: TMCPClient;
    FSaved: string;
    FOpened: Integer;
    FNobody: Boolean;
    FURL: string;
    FPage: string; // what the user gets to see in the end
    FVisitors: TObjectList<TThread>;
    FMCP: TIntelligenceMCPServer;
    FErrors, FOpenedEvents: Integer;
    procedure Visit(AURL: string);
    function NewSigner: TMCPSignIn;
    procedure Use(const ASetUp: TProc<TMCPSignIn> = nil);
    procedure CheckFails(const AMessage: string; const ASetUp: TProc<TMCPSignIn> = nil);
    procedure CheckWorks;
    procedure ShowPage(Sender: TObject; const AURL: string; var AHandled: Boolean);
    procedure NoteOpened(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Challenges_Are_Read;
    [Test] procedure Sign_In_And_Call;
    [Test] procedure Old_Server;
    [Test] procedure Next_Time_Needs_No_Browser;
    [Test] procedure Refused_Token_Is_Renewed_Once;
    [Test] procedure Token_Is_Renewed_Before_Its_End;
    [Test] procedure Lost_Permission_Asks_Again;
    [Test] procedure Same_Registration_Is_Used_Again;
    [Test] procedure Fixed_Port_Can_Be_Used_Again_At_Once;
    [Test] procedure Failure_To_Save_Is_Not_Fatal;
    [Test] procedure Clients_With_A_Secret;
    [Test] procedure Server_That_Registers_Nobody;
    [Test] procedure Client_Described_At_An_Address;
    [Test] procedure More_Permissions_Are_Asked_For;
    [Test] procedure Endless_Wishes_Are_An_Error;
    [Test] procedure Refusal_Is_Reported_And_Not_Repeated;
    [Test] procedure Answer_From_Another_Place_Is_Not_Used;
    [Test] procedure Visitors_Without_The_State_Are_Ignored;
    [Test] procedure Places_Of_The_Descriptions;
    [Test] procedure Untrustworthy_Descriptions_Are_Refused;
    [Test] procedure Nobody_Signs_In;
    [Test] procedure Close_Ends_The_Wait;
    [Test] procedure Unencrypted_Address_Is_Refused;
    [Test] procedure Wrong_Addresses_Do_Not_Reach_The_Browser;
    [Test] procedure Component_Signs_In_And_Out;
    [Test] procedure Component_Takes_One_Kind_Of_Key;
  end;

implementation

uses
  System.Hash,
  System.NetEncoding,
  System.Diagnostics,
  System.Net.HttpClient,
  System.Net.Socket,
  System.Net.URLClient,
  ApiKeyStore,
  Intelligence.Types;

const
  CLIENT_URL = 'https://program.example/client.json';

function Fields(const AText: string): TStringList;
var
  LPair: string;
begin
  Result := TStringList.Create;
  for LPair in AText.Split(['&']) do
    if LPair <> '' then
      Result.Add(LPair.Split(['='])[0] + '=' + TNetEncoding.URL.Decode(LPair.Substring(LPair.IndexOf('=') + 1)));
end;

{ TSignInServer }

constructor TSignInServer.Create;
begin
  inherited;
  FLock := TCriticalSection.Create;
  FNotes := TStringList.Create;
  Metadata := TJSONObject.Create;
  ExpiresIn := 3600;
  FServer := TMCPWebServer.Create(Play);
  AnswerIssuer := Origin;
end;

destructor TSignInServer.Destroy;
begin
  FServer.Free;
  Metadata.Free;
  FNotes.Free;
  FLock.Free;
  inherited;
end;

function TSignInServer.URL: string;
begin
  Result := FServer.URL;
end;

function TSignInServer.Origin: string;
begin
  Result := FServer.URL.Replace('/mcp', '');
end;

procedure TSignInServer.EndToken;
begin
  FLock.Enter;
  AccessToken := 'none';
  FLock.Leave;
end;

procedure TSignInServer.Play(ACall: TCall);
var
  LObject: TJSONObject;
  LPair: TJSONPair;
  LPlace: string;
begin
  FLock.Enter;
  try
    if ACall.Path = '/mcp' then
      PlayMCP(ACall)
    else if ACall.Path = '/authorize' then
      Authorize(ACall)
    else if ACall.Path = '/token' then
      GiveToken(ACall)
    else if ACall.Path = '/register' then
      RegisterClient(ACall)
    else
    begin
      FNotes.Add(ACall.Path);
      if not NoResource and ((ACall.Path = '/.well-known/oauth-protected-resource') or
         not RootOnly and (ACall.Path = '/.well-known/oauth-protected-resource/mcp')) then
      begin
        LObject := TJSONObject.Create;
        try
          if Resource <> '' then
            LObject.AddPair('resource', Resource)
          else
            LObject.AddPair('resource', URL);
          LObject.AddPair('authorization_servers', TJSONArray.Create.Add(Origin));
          LObject.AddPair('scopes_supported', TJSONArray.Create.Add('read').Add('list'));
          ACall.Reply(200, 'application/json', LObject.ToJSON);
        finally
          LObject.Free;
        end;
        Exit;
      end;
      LPlace := '/.well-known/oauth-authorization-server';
      if OpenIdOnly then
        LPlace := '/.well-known/openid-configuration';
      if ACall.Path <> LPlace then
      begin
        ACall.Reply(404, 'text/html', '<html>not here</html>');
        Exit;
      end;
      LObject := TJSONObject.Create;
      try
        if Issuer <> '' then
          LObject.AddPair('issuer', Issuer)
        else
          LObject.AddPair('issuer', Origin);
        LObject.AddPair('authorization_endpoint', Origin + '/authorize?x=1');
        LObject.AddPair('token_endpoint', Origin + '/token');
        LObject.AddPair('registration_endpoint', Origin + '/register');
        LObject.AddPair('code_challenge_methods_supported', TJSONArray.Create.Add('S256'));
        for LPair in Metadata do
        begin
          LObject.RemovePair(LPair.JsonString.Value).Free;
          if not (LPair.JsonValue is TJSONNull) then
            LObject.AddPair(LPair.JsonString.Value, LPair.JsonValue.Clone as TJSONValue);
        end;
        ACall.Reply(200, 'application/json', LObject.ToJSON);
      finally
        LObject.Free;
      end;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TSignInServer.PlayMCP(ACall: TCall);
var
  LWhere: string;
begin
  LWhere := '';
  if not NoChallenge then
    LWhere := ', resource_metadata="' + Origin + '/.well-known/oauth-protected-resource/mcp", scope="read"';
  if (AccessToken = '') or (ACall.Header('Authorization') <> 'Bearer ' + AccessToken) then
  begin
    ACall.AddHeader('WWW-Authenticate', 'Bearer realm="a, b"' + LWhere);
    ACall.Reply(401, 'application/json', '{"error":"invalid_token"}');
  end
  else if Old and (ACall.Method = 'server/discover') then
    ACall.Reply(400, 'application/json', '{"jsonrpc":"2.0","id":null,"error":{"code":-32000,"message":"what?"}}')
  else if ACall.Method = 'initialize' then
  begin
    ACall.AddHeader('Mcp-Session-Id', 's');
    ACall.Answer('{"protocolVersion":"2025-06-18","capabilities":{"tools":{}},"serverInfo":{"name":"O","version":"1"}}');
  end
  else if ACall.Verb = 'DELETE' then
    ACall.Reply(200, 'text/plain', '')
  else if ACall.Id = '' then
    ACall.Reply(202, 'text/plain', '')
  else if ACall.Method = 'server/discover' then
    ACall.Answer('{"resultType":"complete","supportedVersions":["2026-07-28"],"capabilities":{"tools":{}}}')
  else if ACall.Method = 'tools/list' then
    ACall.Answer('{"tools":[{"name":"t","inputSchema":{"type":"object"}}]}')
  else if (NeedsScope <> '') and not (' ' + FScope + ' ').Contains(' ' + NeedsScope + ' ') then
  begin
    ACall.AddHeader('WWW-Authenticate', 'Bearer error="insufficient_scope", scope="' + NeedsScope + '"' +
      LWhere.Replace(', scope="read"', ''));
    ACall.Reply(403, 'text/plain', 'not enough');
  end
  else
    ACall.Answer('{"content":[{"type":"text","text":"x"}]}');
end;

procedure TSignInServer.RegisterClient(ACall: TCall);
var
  LAnswer: string;
begin
  Inc(Registrations);
  LastRegistration := ACall.Text;
  ClientId := 'client ' + Registrations.ToString;
  FRedirect := ACall.Message.GetValue<string>('redirect_uris[0]', '');
  if ACall.Message.GetValue<string>('application_type', '') <> 'native' then
    Problem := 'application_type';
  LAnswer := '{"client_id":"' + ClientId + '"';
  if Secret <> '' then
  begin
    SecretMethod := ACall.Message.GetValue<string>('token_endpoint_auth_method', '');
    LAnswer := LAnswer + ',"client_secret":"' + Secret + '","token_endpoint_auth_method":"' + SecretMethod + '"';
  end;
  ACall.Reply(201, 'application/json', LAnswer + '}');
end;

procedure TSignInServer.Authorize(ACall: TCall);
var
  LQuery: TStringList;
  LAnswer: string;
  LHttp: THTTPClient;
begin
  Inc(SignIns);
  LastQuery := ACall.Query;
  LQuery := Fields(ACall.Query);
  try
    if (LQuery.Values['x'] <> '1') or (LQuery.Values['response_type'] <> 'code') or
      (LQuery.Values['client_id'] <> ClientId) or (LQuery.Values['code_challenge_method'] <> 'S256') or
      (LQuery.Values['code_challenge'].Length <> 43) or (LQuery.Values['state'].Length < 20) or
      not LQuery.Values['redirect_uri'].StartsWith('http://127.0.0.1:') or
      (FRedirect <> '') and (LQuery.Values['redirect_uri'] <> FRedirect) or
      (LQuery.Values['resource'] <> URL) and (LQuery.Values['resource'] <> Resource) then
      Problem := 'authorize: ' + ACall.Query;
    FCode := 'c+/ ' + SignIns.ToString;
    FChallenge := LQuery.Values['code_challenge'];
    FRedirect := LQuery.Values['redirect_uri'];
    FScope := LQuery.Values['scope'];
    if Refusal <> '' then
      LAnswer := 'error=' + Refusal + '&error_description=because'
    else
      LAnswer := 'code=' + TNetEncoding.URL.Encode(FCode);
    if AnswerIssuer <> '' then
      LAnswer := LAnswer + '&iss=' + TNetEncoding.URL.Encode(AnswerIssuer);
    if WrongFirst then
    begin
      LHttp := THTTPClient.Create;
      try
        if (LHttp.Get(FRedirect + '?code=evil&state=wrong').StatusCode <> 400) or
          (LHttp.Get(FRedirect + '?code=evil').StatusCode <> 400) or
          (LHttp.Get(FRedirect.Replace('/callback', '/favicon.ico')).StatusCode <> 404) then
          Problem := 'a wrong visitor was let in';
      except
        on E: Exception do
          Problem := 'a wrong visitor got no answer: ' + E.Message;
      end;
      LHttp.Free;
    end;
    ACall.AddHeader('Location', FRedirect + '?' + LAnswer + '&state=' + LQuery.Values['state']);
    ACall.Reply(302, 'text/plain', '');
  finally
    LQuery.Free;
  end;
end;

function TSignInServer.Identified(ACall: TCall; AForm: TStrings): Boolean;
begin
  if Secret = '' then
    Result := (AForm.Values['client_id'] = ClientId) and (AForm.Values['client_secret'] = '') and
      (ACall.Header('Authorization') = '')
  else if SecretMethod = 'client_secret_basic' then
    Result := (AForm.Values['client_secret'] = '') and (ACall.Header('Authorization') = 'Basic ' +
      TNetEncoding.Base64String.Encode(ClientId.Replace(' ', '%20') + ':' + Secret.Replace(':', '%3A')))
  else
    Result := (AForm.Values['client_id'] = ClientId) and (AForm.Values['client_secret'] = Secret);
end;

procedure TSignInServer.GiveToken(ACall: TCall);
var
  LForm: TStringList;
  LHash, LKind: string;

  procedure Refuse(const ACode: string);
  begin
    ACall.Reply(400, 'application/json', '{"error":"' + ACode + '","error_description":"no"}');
  end;

begin
  LForm := Fields(ACall.Text);
  try
    LKind := LForm.Values['grant_type'];
    if (LForm.Values['resource'] <> URL) and (LForm.Values['resource'] <> Resource) then
      Problem := 'resource in token request';
    if not Identified(ACall, LForm) then
    begin
      Refuse('invalid_client');
      Exit;
    end;
    if LKind = 'authorization_code' then
    begin
      Inc(Exchanges);
      LHash := TNetEncoding.Base64.EncodeBytesToString(THashSHA2.GetHashBytes(LForm.Values['code_verifier']))
        .Replace('+', '-').Replace('/', '_').Replace('=', '').Replace(#13#10, '');
      if (LForm.Values['code'] <> FCode) or (LHash <> FChallenge) or (LForm.Values['redirect_uri'] <> FRedirect) then
      begin
        Problem := 'code, verifier or redirect_uri';
        Refuse('invalid_grant');
        Exit;
      end;
      FCode := 'used';
    end
    else
    begin
      Inc(Renewals);
      if (RefreshToken = '') or (LForm.Values['refresh_token'] <> RefreshToken) then
      begin
        Refuse('invalid_grant');
        Exit;
      end;
    end;
    Inc(FCount);
    AccessToken := 'access' + FCount.ToString;
    RefreshToken := 'refresh/+ ' + FCount.ToString; // each is good for once
    ACall.Reply(200, 'application/json', Format('{"access_token":"%s","token_type":"bearer","expires_in":%d,' +
      '"refresh_token":"%s"}', [AccessToken, ExpiresIn, RefreshToken]));
  finally
    LForm.Free;
  end;
end;

{ TMCPSignInTests }

procedure TMCPSignInTests.Setup;
begin
  FServer := TSignInServer.Create;
  FVisitors := TObjectList<TThread>.Create;
  FSaved := '';
  FOpened := 0;
  FNobody := False;
  FURL := '';
  FErrors := 0;
  FOpenedEvents := 0;
end;

procedure TMCPSignInTests.TearDown;
begin
  FreeAndNil(FMCP);
  FreeAndNil(FClient);
  FreeAndNil(FVisitors); // waits for them
  FreeAndNil(FServer);
end;

// The browser of a user who agrees to everything
procedure TMCPSignInTests.Visit(AURL: string);
var
  LVisitor: TThread;
begin
  Inc(FOpened);
  FURL := AURL;
  if FNobody then
    Exit;
  LVisitor := TThread.CreateAnonymousThread(
    procedure
    var
      LHttp: THTTPClient;
      LSilent: TSocket;
      LPort: Integer;
      LFields: TStringList;
    begin
      LFields := Fields(AURL.Substring(AURL.IndexOf('?') + 1));
      LHttp := THTTPClient.Create;
      LSilent := TSocket.Create(TSocketType.TCP);
      try
        // Browsers open connections that they may not use
        LPort := TURI.Create(LFields.Values['redirect_uri']).Port;
        LSilent.Connect('', '127.0.0.1', '', LPort);
        FPage := LHttp.Get(AURL).ContentAsString;
      finally
        LSilent.Free;
        LHttp.Free;
        LFields.Free;
      end;
    end);
  LVisitor.FreeOnTerminate := False;
  FVisitors.Add(LVisitor);
  LVisitor.Start;
end;

function TMCPSignInTests.NewSigner: TMCPSignIn;
begin
  Result := TMCPSignIn.Create(FServer.URL);
  Result.Saved := FSaved;
  Result.OnSave :=
    procedure(AText: string)
    begin
      FSaved := AText;
    end;
  Result.OnOpenBrowser := Visit;
  Result.WaitSeconds := 10;
end;

procedure TMCPSignInTests.Use(const ASetUp: TProc<TMCPSignIn>);
var
  LSigner: TMCPSignIn;
begin
  FreeAndNil(FClient);
  LSigner := NewSigner;
  if Assigned(ASetUp) then
    ASetUp(LSigner);
  FClient := TMCPClient.Create(TMCPHttpTransport.Create(FServer.URL, nil, nil, LSigner), 'Tester', '3');
  FClient.TimeLimit := 20;
end;

procedure TMCPSignInTests.CheckWorks;
begin
  Assert.AreEqual('x', FClient.CallTool('t').Text);
  Assert.AreEqual('', FServer.Problem);
end;

procedure TMCPSignInTests.CheckFails(const AMessage: string; const ASetUp: TProc<TMCPSignIn>);
var
  LMessage: string;
begin
  Use(ASetUp);
  LMessage := '';
  try
    FClient.Open;
  except
    on E: EMCPError do
      LMessage := E.Message;
  end;
  Assert.Contains(LMessage, AMessage);
  Assert.IsFalse(FSaved.Contains('access_token'), 'a token was kept');
end;

procedure TMCPSignInTests.Challenges_Are_Read;
var
  LChallenge: TMCPChallenge;
begin
  LChallenge := TMCPChallenge.Parse('Basic realm="x", scope="no", Bearer realm="a \"b\", c" , scope="read write",' +
    'error=insufficient_scope,resource_metadata="https://h/p?a=b,c", scope="later"');
  Assert.AreEqual('read write', LChallenge.Scope);
  Assert.AreEqual('insufficient_scope', LChallenge.ErrorCode);
  Assert.AreEqual('https://h/p?a=b,c', LChallenge.ResourceMetadata);
  LChallenge := TMCPChallenge.Parse('bearer');
  Assert.AreEqual('', LChallenge.Scope + LChallenge.ErrorCode);
  LChallenge := TMCPChallenge.Parse('Bearer scope="not closed');
  Assert.AreEqual('not closed', LChallenge.Scope);
  LChallenge := TMCPChallenge.Parse('Bearer scope="\');
  LChallenge := TMCPChallenge.Parse('= , ="", Bearer scope=');
  Assert.AreEqual('', LChallenge.Scope);
end;

procedure TMCPSignInTests.Sign_In_And_Call;
var
  LQuery: TStringList;
begin
  Use;
  FClient.Open;
  FVisitors.Clear;
  Assert.Contains(FPage, 'You can go back to the program');
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual(1, Integer(Length(FClient.ListTools)));
  CheckWorks;
  Assert.AreEqual(1, FOpened);
  Assert.AreEqual(1, FServer.Registrations);
  Assert.Contains(FServer.LastRegistration, '"token_endpoint_auth_method":"none"');
  Assert.Contains(FSaved, 'access1');
  LQuery := Fields(FServer.LastQuery);
  try
    Assert.AreEqual('read', LQuery.Values['scope']); // what the server said, not all that there is
  finally
    LQuery.Free;
  end;
end;

procedure TMCPSignInTests.Old_Server;
begin
  FServer.Old := True;
  Use;
  FClient.Open;
  Assert.AreEqual('2025-06-18', FClient.ProtocolVersion);
  CheckWorks;
  FServer.EndToken;
  CheckWorks;
  Assert.AreEqual(1, FOpened);
end;

procedure TMCPSignInTests.Next_Time_Needs_No_Browser;
begin
  Use;
  FClient.Open;
  Use;
  FClient.Open;
  CheckWorks;
  Assert.AreEqual(1, FOpened);
  Assert.AreEqual(0, FServer.Renewals);
end;

procedure TMCPSignInTests.Refused_Token_Is_Renewed_Once;
var
  LThreads: array[0..5] of TThread;
  LGood, I: Integer;
  LProblem: string;
begin
  Use;
  FClient.Open;
  FServer.EndToken;
  LGood := 0;
  for I := 0 to High(LThreads) do
  begin
    LThreads[I] := TThread.CreateAnonymousThread(
      procedure
      begin
        try
          if FClient.CallTool('t').Text = 'x' then
            TInterlocked.Increment(LGood);
        except
          on E: Exception do
            LProblem := E.Message;
        end;
      end);
    LThreads[I].FreeOnTerminate := False;
    LThreads[I].Start;
  end;
  for I := 0 to High(LThreads) do
  begin
    LThreads[I].WaitFor; // one that is freed before it has begun does nothing
    LThreads[I].Free;
  end;
  Assert.AreEqual('', LProblem);
  Assert.AreEqual(6, LGood);
  // Each refresh token can be used once, so a second try would lose everything
  Assert.AreEqual(1, FServer.Renewals);
  Assert.AreEqual(1, FOpened);
  Assert.Contains(FSaved, 'access2');
end;

procedure TMCPSignInTests.Token_Is_Renewed_Before_Its_End;
begin
  FServer.ExpiresIn := 1;
  Use;
  FClient.Open;
  FServer.ExpiresIn := 3600;
  Sleep(1100);
  CheckWorks;
  Assert.AreEqual(1, FServer.Renewals);
  CheckWorks;
  Assert.AreEqual(1, FServer.Renewals);
  Assert.AreEqual(1, FOpened);
end;

procedure TMCPSignInTests.Lost_Permission_Asks_Again;
begin
  Use;
  FClient.Open;
  FServer.EndToken;
  FServer.RefreshToken := '';
  CheckWorks;
  Assert.AreEqual(2, FOpened);
end;

procedure TMCPSignInTests.Same_Registration_Is_Used_Again;
begin
  Use;
  FClient.Open;
  FServer.EndToken;
  FServer.RefreshToken := '';
  CheckWorks;
  Assert.AreEqual(1, FServer.Registrations);

  // The server has forgotten the program
  FServer.EndToken;
  FServer.ClientId := 'other';
  CheckWorks;
  Assert.AreEqual(2, FServer.Registrations);
end;

procedure TMCPSignInTests.Fixed_Port_Can_Be_Used_Again_At_Once;
var
  LPort: Integer;
  LSocket: TSocket;
  LSetUp: TProc<TMCPSignIn>;
  I: Integer;
begin
  LSocket := TSocket.Create(TSocketType.TCP);
  LSocket.Listen('127.0.0.1', '', 0);
  LPort := LSocket.LocalPort;
  LSetUp :=
    procedure(ASigner: TMCPSignIn)
    begin
      ASigner.RedirectPort := LPort;
    end;
  try
    CheckFails('another program has it', LSetUp);
  finally
    LSocket.Close(True);
    LSocket.Free;
  end;
  for I := 1 to 3 do
  begin
    FSaved := '';
    FServer.EndToken;
    Use(LSetUp);
    FClient.Open;
    Assert.Contains(FURL, '%3A' + LPort.ToString + '%2Fcallback');
  end;
end;

procedure TMCPSignInTests.Failure_To_Save_Is_Not_Fatal;
var
  LLog: string;
begin
  Use(
    procedure(ASigner: TMCPSignIn)
    begin
      ASigner.OnSave :=
        procedure(AText: string)
        begin
          raise Exception.Create('disk full');
        end;
      ASigner.OnLog :=
        procedure(AText: string)
        begin
          LLog := AText;
        end;
    end);
  FClient.Open;
  CheckWorks;
  Assert.Contains(LLog, 'disk full');
end;

procedure TMCPSignInTests.Clients_With_A_Secret;
var
  LMethod: string;
begin
  for LMethod in ['client_secret_basic', 'client_secret_post'] do
  begin
    FSaved := '';
    FServer.Secret := 'a:b';
    FServer.EndToken;
    FServer.Metadata.RemovePair('token_endpoint_auth_methods_supported').Free;
    FServer.Metadata.AddPair('token_endpoint_auth_methods_supported', TJSONArray.Create.Add(LMethod));
    Use;
    FClient.Open;
    CheckWorks;
    Assert.AreEqual(LMethod, FServer.SecretMethod);
    FServer.EndToken;
    CheckWorks; // renewed
  end;
  Assert.AreEqual(2, FOpened);
end;

procedure TMCPSignInTests.Server_That_Registers_Nobody;
begin
  FServer.Metadata.AddPair('registration_endpoint', TJSONNull.Create);
  CheckFails('set ClientId');
  Assert.AreEqual(0, FOpened);

  FServer.ClientId := 'mine';
  FServer.Secret := 'pw';
  Use(
    procedure(ASigner: TMCPSignIn)
    begin
      ASigner.ClientId := 'mine';
      ASigner.ClientSecret := 'pw';
    end);
  FClient.Open;
  CheckWorks;
  Assert.AreEqual(0, FServer.Registrations);
end;

procedure TMCPSignInTests.Client_Described_At_An_Address;
var
  LSetUp: TProc<TMCPSignIn>;
begin
  LSetUp :=
    procedure(ASigner: TMCPSignIn)
    begin
      ASigner.ClientId := CLIENT_URL;
    end;
  FServer.Metadata.AddPair('client_id_metadata_document_supported', TJSONBool.Create(True));
  FServer.ClientId := CLIENT_URL;
  Use(LSetUp);
  FClient.Open;
  CheckWorks;
  Assert.AreEqual(0, FServer.Registrations);

  // A server that does not know of such addresses
  FServer.Metadata.RemovePair('client_id_metadata_document_supported').Free;
  FServer.EndToken;
  FSaved := '';
  Use(LSetUp);
  FClient.Open;
  CheckWorks;
  Assert.AreEqual(1, FServer.Registrations);
end;

procedure TMCPSignInTests.More_Permissions_Are_Asked_For;
var
  LQuery: TStringList;
begin
  Use;
  FClient.Open;
  FServer.NeedsScope := 'write';
  CheckWorks;
  Assert.AreEqual(2, FOpened);
  LQuery := Fields(FServer.LastQuery);
  try
    Assert.AreEqual('read write', LQuery.Values['scope']);
  finally
    LQuery.Free;
  end;
end;

procedure TMCPSignInTests.Endless_Wishes_Are_An_Error;
begin
  Use;
  FClient.Open;
  FServer.NeedsScope := 'a b'; // never there as one word
  FServer.FScope := '';
  Assert.WillRaise(
    procedure
    begin
      FServer.NeedsScope := '?';
      FServer.Refusal := 'invalid_scope';
      FClient.CallTool('t');
    end, EMCPError);
  Assert.AreEqual(2, FOpened);
end;

procedure TMCPSignInTests.Refusal_Is_Reported_And_Not_Repeated;
begin
  FServer.Refusal := 'access_denied';
  CheckFails('was not allowed');
  Assert.AreEqual(1, FOpened);
  FVisitors.Clear;
  Assert.Contains(FPage, 'You are not signed in');

  // In a chat the model may try again and again
  FServer.Refusal := '';
  Use;
  FClient.Open;
  FServer.EndToken;
  FServer.RefreshToken := '';
  FServer.Refusal := 'access_denied';
  Assert.WillRaise(procedure begin FClient.CallTool('t') end, EMCPError);
  Assert.WillRaise(procedure begin FClient.CallTool('t') end, EMCPError);
  Assert.AreEqual(3, FOpened);
end;

procedure TMCPSignInTests.Answer_From_Another_Place_Is_Not_Used;
begin
  FServer.AnswerIssuer := 'https://evil.example';
  CheckFails('comes from another place');
  // It has to be the very same text
  FServer.AnswerIssuer := FServer.Origin + '/';
  CheckFails('comes from another place');
  FServer.Refusal := 'access_denied';
  CheckFails('comes from another place');
  FServer.Refusal := '';
  FServer.AnswerIssuer := '';
  FServer.Metadata.AddPair('authorization_response_iss_parameter_supported', TJSONBool.Create(True));
  CheckFails('does not say where it comes from');
  Assert.AreEqual(0, FServer.Exchanges, 'the code was passed on');

  // Without such a promise it need not say so
  FServer.Metadata.RemovePair('authorization_response_iss_parameter_supported').Free;
  Use;
  FClient.Open;
  CheckWorks;
end;

procedure TMCPSignInTests.Visitors_Without_The_State_Are_Ignored;
begin
  FServer.WrongFirst := True;
  Use;
  FClient.Open;
  CheckWorks;
end;

procedure TMCPSignInTests.Places_Of_The_Descriptions;

  procedure Check(const APlaces: string);
  begin
    FSaved := '';
    FServer.EndToken;
    FServer.FNotes.Clear;
    Use;
    FClient.Open;
    CheckWorks;
    Assert.AreEqual(APlaces, FServer.FNotes.CommaText.Replace('/.well-known/', ''));
  end;

begin
  Check('oauth-protected-resource/mcp,oauth-authorization-server');
  FServer.NoChallenge := True;
  Check('oauth-protected-resource/mcp,oauth-authorization-server');
  FServer.RootOnly := True;
  FServer.Resource := FServer.Origin; // for the whole site
  Check('oauth-protected-resource/mcp,oauth-protected-resource,oauth-authorization-server');
  FServer.OpenIdOnly := True;
  Check('oauth-protected-resource/mcp,oauth-protected-resource,oauth-authorization-server,openid-configuration');
  // Revision 2025-03-26, which Atlassian follows
  FServer.NoResource := True;
  FServer.OpenIdOnly := False;
  FServer.Resource := '';
  Check('oauth-protected-resource/mcp,oauth-protected-resource,oauth-authorization-server');
end;

procedure TMCPSignInTests.Untrustworthy_Descriptions_Are_Refused;

  procedure CheckEndpoint(const AName, AValue, AMessage: string);
  begin
    FServer.Metadata.AddPair(AName, AValue);
    CheckFails(AMessage);
    FServer.Metadata.RemovePair(AName).Free;
  end;

begin
  FServer.Issuer := 'https://honest.example';
  CheckFails('is about another one');
  FServer.Issuer := '';
  FServer.Resource := 'https://bank.example/mcp';
  CheckFails('sign in for another address');
  FServer.Resource := FServer.Origin + '/mc'; // part of the name only
  CheckFails('sign in for another address');
  FServer.Resource := '';
  FServer.Metadata.AddPair('code_challenge_methods_supported', TJSONNull.Create);
  CheckFails('PKCE');
  FServer.Metadata.RemovePair('code_challenge_methods_supported').Free;
  CheckEndpoint('authorization_endpoint', 'http://other.example/a', 'not encrypted');
  CheckEndpoint('authorization_endpoint', 'file:///c:/windows/system32/calc.exe', 'not ');
  CheckEndpoint('token_endpoint', 'http://other.example/a', 'not encrypted');
  CheckEndpoint('registration_endpoint', 'http://other.example/a', 'not encrypted');
  Assert.AreEqual(0, FOpened);
end;

procedure TMCPSignInTests.Nobody_Signs_In;
begin
  FNobody := True;
  CheckFails('Nobody signed in',
    procedure(ASigner: TMCPSignIn)
    begin
      ASigner.WaitSeconds := 1;
    end);
end;

procedure TMCPSignInTests.Close_Ends_The_Wait;
var
  LThread: TThread;
  LMessage: string;
  LWatch: TStopwatch;
begin
  FNobody := True;
  Use;
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      try
        FClient.Open;
      except
        on E: Exception do
          LMessage := E.Message;
      end;
    end);
  LThread.FreeOnTerminate := False;
  try
    LThread.Start;
    LWatch := TStopwatch.StartNew;
    while (FOpened = 0) and (LWatch.ElapsedMilliseconds < 5000) do
      Sleep(10);
    LWatch := TStopwatch.StartNew;
    FClient.Close;
    LThread.WaitFor;
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 2000, 'it took too long');
    Assert.AreEqual('The MCP server was closed', LMessage);
  finally
    LThread.Free;
  end;
end;

procedure TMCPSignInTests.Unencrypted_Address_Is_Refused;
begin
  FClient := TMCPClient.Create(TMCPHttpTransport.Create('http://server.example/mcp', nil, nil,
    TMCPSignIn.Create('http://server.example/mcp')));
  Assert.WillRaiseWithMessageRegex(procedure begin FClient.Open end, EMCPError, 'unencrypted');
end;

procedure TMCPSignInTests.Wrong_Addresses_Do_Not_Reach_The_Browser;
var
  LURL: string;
begin
  for LURL in ['calc.exe', 'file:///c:/x', 'https://x/"&calc', 'https://x/''; rm x', 'https://x/`a`', 'https://x/ a',
    'https://x/\a', 'https://x/'#10'a'] do
    Assert.WillRaise(procedure begin OpenSystemBrowser(LURL) end, EMCPError, LURL);
end;

procedure TMCPSignInTests.ShowPage(Sender: TObject; const AURL: string; var AHandled: Boolean);
begin
  Assert.AreEqual(MainThreadID, TThread.CurrentThread.ThreadID);
  AHandled := True;
  Visit(AURL);
end;

procedure TMCPSignInTests.NoteOpened(Sender: TObject);
begin
  Inc(FOpenedEvents);
end;

procedure TMCPSignInTests.NoteError(Sender: TObject; AException: Exception);
begin
  Inc(FErrors);
end;

procedure TMCPSignInTests.Component_Signs_In_And_Out;
var
  LWatch: TStopwatch;
begin
  FMCP := TIntelligenceMCPServer.Create(nil);
  FMCP.URL := FServer.URL;
  FMCP.OnOpenBrowser := ShowPage;
  FMCP.OnOpened := NoteOpened;
  FMCP.OnError := NoteError;
  // Off unless asked for
  Assert.WillRaiseWithMessageRegex(procedure begin FMCP.Open end, EMCPError, 'see SignIn');
  Assert.AreEqual(0, FOpened);
  FMCP.SignIn := True;
  try
    Assert.IsFalse(FMCP.IsSignedIn);
    FMCP.OpenInBackground;
    LWatch := TStopwatch.StartNew;
    while (FOpenedEvents + FErrors = 0) and (LWatch.ElapsedMilliseconds < 10000) do
      CheckSynchronize(10);
    Assert.AreEqual(1, FOpenedEvents);
    Assert.AreEqual(0, FErrors);
    Assert.AreEqual('x', FMCP.CallTool('t').Text);
    Assert.IsTrue(FMCP.IsSignedIn);
    FMCP.Close;
    FMCP.Open;
    Assert.AreEqual(1, FOpened);
    FMCP.SignOut;
    Assert.IsFalse(FMCP.Active);
    Assert.IsFalse(FMCP.IsSignedIn);
    FMCP.Open; // and in the main thread
    Assert.AreEqual(2, FOpened);
  finally
    FMCP.SignOut;
  end;
  Assert.AreEqual('', TApiKeyStore.GetInstance.LoadApiKey('MCP sign-in ' + FServer.URL));
  Assert.AreEqual('', FServer.Problem);
end;

procedure TMCPSignInTests.Component_Takes_One_Kind_Of_Key;
begin
  FMCP := TIntelligenceMCPServer.Create(nil);
  FMCP.URL := FServer.URL;
  FMCP.SignIn := True;
  FMCP.TokenKey := 'x';
  Assert.WillRaiseWithMessageRegex(procedure begin FMCP.Open end, EIntelligenceError, 'Use one of them');
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPSignInTests);

end.
