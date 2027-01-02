unit MCP.Server.Http;

// Runs an MCP service at a web address, for clients on this computer or on
// others. The service is any descendant of TMCPBaseService:
//
//   Server := TMCPHttpServer.Create(
//     function: TMCPBaseService
//     begin
//       Result := TWeatherMCPService.Create(WeatherKey);
//     end);
//   Server.Port := 8080;
//   Server.Start; // http://127.0.0.1:8080/mcp
//
// It follows https://modelcontextprotocol.io/specification/2026-07-28/basic/transports
// and answers clients of the older revisions at the same address, without
// sessions.
//
// Only programs on this computer can reach it, until Address says otherwise.
// Then clients need a key, or their users sign in: see SignIn. The connection
// itself is not encrypted: put a web server such as Caddy or nginx in front of it
// for https.
//
// Each request that is at work has a service object of its own, so a service
// does not have to care about threads, unless it uses something that all of its
// objects share. It must not rely on remembering the client either.
//
// A tool is told when its client gives up: see IsCancelled in MCP.BaseService.
// In the newest revision a client does so by closing the connection. The older
// ones send a message, and there a lost connection does not mean anything. Their
// clients get a session id, but only to tell whose request it is.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  IdContext,
  IdHeaderList,
  IdCustomHTTPServer,
  IdHTTPServer,
  MCP.Server.SignIn,
  MCP.BaseService;

type
  EMCPServerError = class(Exception);

  TNewMCPService = reference to function: TMCPBaseService;

  TMCPHttpServer = class
  private type
    TJob = record
      Session: string;
      Service: TMCPBaseService;
    end;
  private
    FNewService: TNewMCPService;
    FServer: TIdHTTPServer;
    FLock: TCriticalSection; // for FIdle, FBusy and FJobs
    FIdle: TObjectList<TMCPBaseService>; // not at work
    FBusy: Integer;
    FJobs: TList<TJob>; // requests that a message can cancel
    FStopping: Boolean;
    FAddress: string;
    FPort: Word;
    FPath: string;
    FKey: string;
    FAllowedOrigins: TStrings;
    FMaxMessageBytes: Integer;
    FMaxConnections: Integer;
    FOnCheckKey: TFunc<string, Boolean>;
    FOnLog: TProc<string>;
    FSignIn: TMCPServerSignIn;
    FPublicURL: string;
    FOrigin: string; // as clients see it, when there is a sign-in
    procedure AcceptAnyAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
    procedure Connected(AContext: TIdContext);
    procedure CheckHeaders(AContext: TIdContext; const AUri: string; AHeaders: TIdHeaderList;
      var VContinueProcessing: Boolean);
    procedure RefuseLarge(AContext: TIdContext; AHeaders: TIdHeaderList; var VResponseNo: Integer;
      var VResponseText, VContentText: string);
    procedure CreatePostStream(AContext: TIdContext; AHeaders: TIdHeaderList; var VPostStream: TStream);
    procedure Handle(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    procedure DoHandle(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    procedure HandleMessage(AContext: TIdContext; const AText, AUser: string; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    procedure Answer(AContext: TIdContext; const AMessage, AVersion, AMethod, ASession, AUser: string; AReply: TIdHTTPResponseInfo);
    function AnswerWhileConnected(AContext: TIdContext; AService: TMCPBaseService; const AMessage, AUser: string): string;
    function AnswerInSession(const ASession: string; AService: TMCPBaseService; const AMessage, AVersion, AUser: string): string;
    procedure CancelInSession(const ASession: string; AId: TJSONValue);
    procedure SetAllowedOrigins(AValue: TStrings);
    function IsAllowedOrigin(const AOrigin: string): Boolean;
    procedure SetSignIn(AValue: TMCPServerSignIn);
    procedure CheckPublicURL;
    function CheckKey(AHeaders: TIdHeaderList; out AHadOne: Boolean; out AUser: string): TMCPTokenResult;
    function TakeService: TMCPBaseService;
    procedure ReturnService(AService: TMCPBaseService);
    procedure Log(const AText: string);
    function GetActive: Boolean;
    function GetURL: string;
  public
    // ANewService makes a service object. It is called in several threads, and
    // the server frees what it makes.
    constructor Create(const ANewService: TNewMCPService);
    destructor Destroy; override;
    // Raises when the address is not free, or a key is needed
    procedure Start;
    // Waits for the tools that are at work
    procedure Stop;
    property Active: Boolean read GetActive;
    property URL: string read GetURL;
    // Changes to the next ones take effect at the next Start.
    // Where to listen: 127.0.0.1 is for programs on this computer only, 0.0.0.0
    // for the whole network.
    property Address: string read FAddress write FAddress;
    // 0 takes any that is free; see URL
    property Port: Word read FPort write FPort;
    property Path: string read FPath write FPath;
    // What clients have to send as their access token (Authorization: Bearer).
    // Keep it in the ApiKeyStore, not in the code. At least 16 characters when
    // others can reach the server.
    property Key: string read FKey write FKey;
    // Takes the place of Key, to give each client its own. May be called in
    // several threads at once.
    property OnCheckKey: TFunc<string, Boolean> read FOnCheckKey write FOnCheckKey;
    // Has users sign in through the browser, when it is set: with a name and
    // password of this server (TMCPPasswordSignIn), or at an existing service
    // (TMCPExternalSignIn in MCP.Server.Tokens). Who has Key gets in as before.
    // The server frees it. Set it while the server is not running.
    property SignIn: TMCPServerSignIn read FSignIn write SetSignIn;
    // For SignIn: how clients reach the server, without Path, such as
    // https://mcp.example.com. Needed when it is not only for this computer.
    // All that is asked for there has to arrive here, not only Path.
    property PublicURL: string read FPublicURL write FPublicURL;
    // The websites whose pages may use the server from a browser, such as
    // https://example.com, one on each line. None, if empty. A page that the
    // user happens to visit could otherwise use the tools. Programs do not need
    // to be in it.
    property AllowedOrigins: TStrings read FAllowedOrigins write SetAllowedOrigins;
    property MaxMessageBytes: Integer read FMaxMessageBytes write FMaxMessageBytes;
    property MaxConnections: Integer read FMaxConnections write FMaxConnections;
    // Fires in the threads of the server. Keys and messages are not in it.
    property OnLog: TProc<string> read FOnLog write FOnLog;
  end;

// For the main program of a server. Started with --http it runs at a web
// address, and otherwise as a local program that its client starts:
//
//   WeatherMCPService --http 8080
//   WeatherMCPService --http 8080 --address 0.0.0.0
//
// The key for clients comes from the environment variable MCP_SERVER_KEY, or
// else from AKey, which is only called with --http.
//
// To have users sign in through the browser instead, with a password of this
// server. The first line asks for the password of a new user:
//
//   WeatherMCPService --add-user anna --users users.json
//   WeatherMCPService --remove-user anna --users users.json
//   WeatherMCPService --http 8080 --users users.json --public https://mcp.example.com
//
// Or at an existing service, such as Keycloak:
//
//   WeatherMCPService --http 8080 --public https://mcp.example.com
//     --issuer https://login.example.com/realms/work --audience weather --scope weather
procedure RunMCPService(const ANewService: TNewMCPService; const AKey: TFunc<string> = nil);

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ELSE}
  Posix.Termios,
  Posix.Unistd,
  {$ENDIF}
  System.Hash,
  System.NetEncoding,
  System.Net.URLClient,
  {$IFDEF LINUX}
  IdTCPClient,
  {$ENDIF}
  MCP.OAuth.Common,
  MCP.Server.Tokens,
  IdGlobal;

const
  MIN_KEY = 16;
  // From somebody without a key
  MAX_STRANGER_BYTES = 64 * 1024;
  IDLE_MILLISECONDS = 120000;
  // How often to look whether a client is still there
  WATCH_MILLISECONDS = 50;
  SESSION_HEADER = 'Mcp-Session-Id';

  ERROR_PARSE = -32700;
  ERROR_INVALID_REQUEST = -32600;
  ERROR_METHOD_NOT_FOUND = -32601;
  ERROR_INTERNAL = -32603;
  ERROR_HEADER_MISMATCH = -32020;
  ERROR_MISSING_CAPABILITY = -32021;
  ERROR_UNSUPPORTED_VERSION = -32022;

type
  // A message may come in pieces, without saying how long it is
  TLimitedStream = class(TMemoryStream)
  private
    FMost: Int64;
    procedure Check(ASize: Int64);
  protected
    procedure SetSize(const ANewSize: Int64); override;
  public
    constructor Create(AMost: Int64);
    function Write(const ABuffer; ACount: Longint): Longint; override;
  end;

constructor TLimitedStream.Create(AMost: Int64);
begin
  inherited Create;
  FMost := AMost;
end;

procedure TLimitedStream.Check(ASize: Int64);
begin
  if ASize > FMost then
    raise EMCPServerError.Create('The message is too large'); // ends the connection
end;

procedure TLimitedStream.SetSize(const ANewSize: Int64);
begin
  Check(ANewSize);
  inherited;
end;

function TLimitedStream.Write(const ABuffer; ACount: Longint): Longint;
begin
  Check(Position + ACount);
  Result := inherited Write(ABuffer, ACount);
end;

function IsThisComputer(const AAddress: string): Boolean;
begin
  Result := AAddress.StartsWith('127.') or (AAddress = '::1') or SameText(AAddress, 'localhost');
end;

// Takes as long for a key that is almost right as for any other
function SameKey(const AOne, ATwo: string): Boolean;
var
  LOne, LTwo: TBytes;
  LDifference, I: Integer;
begin
  LOne := THashSHA2.GetHashBytes(AOne);
  LTwo := THashSHA2.GetHashBytes(ATwo);
  LDifference := 0;
  for I := 0 to High(LOne) do
    LDifference := LDifference or (LOne[I] xor LTwo[I]);
  Result := LDifference = 0;
end;

// A name that does not fit in a header is sent in another form
function DecodeHeaderValue(const AValue: string; out ADecoded: string): Boolean;
const
  START = '=?base64?';
  FINISH = '?=';
begin
  Result := True;
  ADecoded := AValue;
  if not AValue.StartsWith(START) or not AValue.EndsWith(FINISH) or (AValue.Length < START.Length + FINISH.Length) then
    Exit;
  try
    ADecoded := TNetEncoding.Base64String.Decode(
      AValue.Substring(START.Length, AValue.Length - START.Length - FINISH.Length));
  except
    on E: Exception do
      Result := False;
  end;
end;

procedure Reply(AReply: TIdHTTPResponseInfo; AStatus: Integer; const AText: string = '');
begin
  AReply.ResponseNo := AStatus;
  if AText = '' then
  begin
    AReply.ContentType := '';
    AReply.ContentLength := 0; // or Indy makes up a page
    Exit;
  end;
  AReply.ContentType := 'application/json';
  AReply.CharSet := 'utf-8';
  AReply.ContentText := AText;
end;

// AId may be nil
procedure ReplyError(AReply: TIdHTTPResponseInfo; AStatus, ACode: Integer; const AText: string; AId: TJSONValue = nil);
var
  LAnswer: TJSONObject;
begin
  LAnswer := TJSONObject.Create;
  try
    LAnswer.AddPair('jsonrpc', '2.0');
    if Assigned(AId) then
      LAnswer.AddPair('id', AId.Clone as TJSONValue)
    else
      LAnswer.AddPair('id', TJSONNull.Create);
    LAnswer.AddPair('error', TJSONObject.Create
      .AddPair('code', TJSONNumber.Create(ACode))
      .AddPair('message', AText));
    Reply(AReply, AStatus, LAnswer.ToJSON);
  finally
    LAnswer.Free;
  end;
end;

{$IFDEF LINUX}
// Indy lets several programs listen at the same address there, and each would
// get some of the requests
procedure CheckIsFree(const AAddress: string; APort: Word);
var
  LClient: TIdTCPClient;
begin
  LClient := TIdTCPClient.Create(nil);
  try
    LClient.Host := AAddress;
    if (AAddress = '') or (AAddress = '0.0.0.0') then
      LClient.Host := '127.0.0.1'
    else if AAddress = '::' then
      LClient.Host := '::1';
    if LClient.Host.Contains(':') then
      LClient.IPVersion := Id_IPv6;
    LClient.Port := APort;
    LClient.ConnectTimeout := 2000;
    try
      LClient.Connect;
    except
      Exit; // nobody answers
    end;
    raise EMCPServerError.CreateFmt('Another program listens at port %d', [APort]);
  finally
    LClient.Free;
  end;
end;
{$ENDIF}

{ TMCPHttpServer }

constructor TMCPHttpServer.Create(const ANewService: TNewMCPService);
begin
  inherited Create;
  FNewService := ANewService;
  FLock := TCriticalSection.Create;
  FIdle := TObjectList<TMCPBaseService>.Create;
  FJobs := TList<TJob>.Create;
  FAllowedOrigins := TStringList.Create;
  FAddress := '127.0.0.1';
  FPath := '/mcp';
  FMaxMessageBytes := 4 * 1024 * 1024;
  FMaxConnections := 200;
end;

destructor TMCPHttpServer.Destroy;
begin
  if Assigned(FLock) then
    Stop;
  FSignIn.Free;
  FAllowedOrigins.Free;
  FIdle.Free;
  FJobs.Free;
  FLock.Free;
  inherited;
end;

procedure TMCPHttpServer.SetAllowedOrigins(AValue: TStrings);
begin
  FAllowedOrigins.Assign(AValue);
end;

procedure TMCPHttpServer.SetSignIn(AValue: TMCPServerSignIn);
begin
  if Active then
    raise EMCPServerError.Create('The sign-in cannot change while the server is running');
  if AValue = FSignIn then
    Exit;
  FSignIn.Free;
  FSignIn := AValue;
end;

procedure TMCPHttpServer.Log(const AText: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AText);
end;

function TMCPHttpServer.GetActive: Boolean;
begin
  Result := Assigned(FServer);
end;

function TMCPHttpServer.GetURL: string;
var
  LHost: string;
  LPort: Word;
begin
  LHost := FAddress;
  if LHost.Contains(':') then
    LHost := '[' + LHost + ']';
  LPort := FPort;
  if Assigned(FServer) then
    LPort := FServer.Bindings[0].Port;
  Result := 'http://' + LHost + ':' + LPort.ToString + FPath;
end;

// Passwords and tokens must not go over a network unencrypted
procedure TMCPHttpServer.CheckPublicURL;
var
  LURI: TURI;
  LGood: Boolean;
begin
  FPublicURL := FPublicURL.Trim.TrimRight(['/']);
  if FPublicURL = '' then
  begin
    if not IsThisComputer(FAddress) then
      raise EMCPServerError.CreateFmt('A server at %s where users sign in needs PublicURL, the https address that ' +
        'clients use', [FAddress]);
    Exit;
  end;
  try
    LURI := TURI.Create(FPublicURL);
    LGood := (LURI.Host <> '') and SameText(OriginOf(LURI), FPublicURL);
  except
    LGood := False;
  end;
  if not LGood then
    raise EMCPServerError.CreateFmt('"%s" is not an address such as https://mcp.example.com', [FPublicURL]);
  if not SameText(LURI.Scheme, 'https') and not (SameText(LURI.Scheme, 'http') and IsLocalHost(LURI.Host)) then
    raise EMCPServerError.CreateFmt('Users cannot sign in at %s, which is not encrypted (https)', [FPublicURL]);
  FPublicURL := OriginOf(LURI);
end;

procedure TMCPHttpServer.Start;
var
  LServer: TIdHTTPServer;
  LOrigin: string;
begin
  if Active then
    Exit;
  if Assigned(FSignIn) then
    CheckPublicURL;
  if not IsThisComputer(FAddress) and not Assigned(FOnCheckKey) and not (Assigned(FSignIn) and (FKey = '')) then
  begin
    if FKey = '' then
      raise EMCPServerError.CreateFmt('A server at %s can be reached by others, so it needs a key', [FAddress]);
    if FKey.Length < MIN_KEY then
      raise EMCPServerError.CreateFmt('The key of a server that others can reach needs %d characters or more', [MIN_KEY]);
  end;
  if not FPath.StartsWith('/') then
    raise EMCPServerError.CreateFmt('The path "%s" has to start with a /', [FPath]);
  // A service that cannot be made is better known now than at the first request
  ReturnService(TakeService);

  {$IFDEF LINUX}
  if FPort <> 0 then
    CheckIsFree(FAddress, FPort);
  {$ENDIF}
  FStopping := False;
  FOrigin := '';
  LServer := TIdHTTPServer.Create(nil);
  try
    LServer.ServerSoftware := 'MCP';
    LServer.KeepAlive := True;
    LServer.AutoStartSession := False;
    LServer.SessionState := False;
    LServer.ParseParams := False;
    LServer.MaxConnections := FMaxConnections;
    LServer.OnConnect := Connected;
    LServer.OnHeadersAvailable := CheckHeaders;
    LServer.OnHeadersBlocked := RefuseLarge;
    LServer.OnCreatePostStream := CreatePostStream;
    LServer.OnParseAuthentication := AcceptAnyAuthentication;
    LServer.OnCommandGet := Handle;
    LServer.OnCommandOther := Handle;
    with LServer.Bindings.Add do
    begin
      if FAddress.Contains(':') then
        IPVersion := Id_IPv6;
      IP := FAddress;
      Port := FPort;
    end;
    LServer.Active := True;
  except
    LServer.Free;
    raise;
  end;
  FServer := LServer;
  if Assigned(FSignIn) then
  begin
    LOrigin := FPublicURL;
    if LOrigin = '' then
      LOrigin := OriginOf(TURI.Create(URL));
    FSignIn.OnLog :=
      procedure(AText: string)
      begin
        Log(AText);
      end;
    FSignIn.Prepare(LOrigin, LOrigin + FPath);
    FOrigin := LOrigin; // until now every request is refused
  end;
  Log('Listening at ' + URL);
end;

procedure TMCPHttpServer.Stop;
var
  LBusy: Integer;
  LEnd: UInt64;
  LEmpty: Boolean;
begin
  if not Assigned(FServer) then
    Exit;
  FStopping := True;
  repeat
    FLock.Enter;
    LBusy := FBusy;
    FLock.Leave;
    if LBusy > 0 then
      Sleep(10);
  until LBusy = 0;
  FServer.Active := False;
  // Indy does not wait until its threads have cleaned up, for which they need
  // the server
  LEnd := TThread.GetTickCount64 + 10000;
  repeat
    with FServer.Contexts.LockList do
    try
      LEmpty := Count = 0;
    finally
      FServer.Contexts.UnlockList;
    end;
    Sleep(5);
  until LEmpty or (TThread.GetTickCount64 > LEnd);
  FreeAndNil(FServer);
  FIdle.Clear;
  Log('Stopped');
end;

{ --- Services --- }

function TMCPHttpServer.TakeService: TMCPBaseService;
begin
  Result := nil;
  FLock.Enter;
  try
    Inc(FBusy);
    if FIdle.Count > 0 then
      Result := FIdle.ExtractAt(FIdle.Count - 1);
  finally
    FLock.Leave;
  end;
  if Assigned(Result) then
    Exit;
  try
    Result := FNewService();
    if not Assigned(Result) then
      raise EMCPServerError.Create('There is no service');
  except
    ReturnService(nil);
    raise;
  end;
end;

procedure TMCPHttpServer.ReturnService(AService: TMCPBaseService);
begin
  FLock.Enter;
  try
    Dec(FBusy);
    if Assigned(AService) then
      FIdle.Add(AService);
  finally
    FLock.Leave;
  end;
end;

{ --- Who may use it --- }

// Indy knows no keys, and would refuse them
procedure TMCPHttpServer.AcceptAnyAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
  var VUsername, VPassword: string; var VHandled: Boolean);
begin
  VHandled := True; // see CheckKey
end;

function TMCPHttpServer.IsAllowedOrigin(const AOrigin: string): Boolean;
var
  LAllowed: string;
begin
  Result := False;
  for LAllowed in FAllowedOrigins do
    Result := Result or ((LAllowed.Trim <> '') and SameText(LAllowed.Trim.TrimRight(['/']), AOrigin));
  // The page to sign in is ours
  Result := Result or (FOrigin <> '') and SameText(FOrigin, AOrigin);
end;

function TMCPHttpServer.CheckKey(AHeaders: TIdHeaderList; out AHadOne: Boolean; out AUser: string): TMCPTokenResult;
const
  BEARER = 'Bearer ';
var
  LGiven: string;
begin
  AUser := '';
  AHadOne := False;
  if (FKey = '') and not Assigned(FOnCheckKey) and not Assigned(FSignIn) then
    Exit(tokenGood);
  Result := tokenWrong;
  LGiven := AHeaders.Values['Authorization'];
  if not LGiven.StartsWith(BEARER, True) then
    Exit;
  LGiven := LGiven.Substring(BEARER.Length).Trim;
  AHadOne := LGiven <> '';
  if not AHadOne then
    Exit;
  if Assigned(FOnCheckKey) then
  begin
    if FOnCheckKey(LGiven) then
      Exit(tokenGood);
  end
  else if (FKey <> '') and SameKey(LGiven, FKey) then
    Exit(tokenGood);
  if Assigned(FSignIn) and (FOrigin <> '') then
    Result := FSignIn.CheckToken(LGiven, AUser);
end;

procedure TMCPHttpServer.Connected(AContext: TIdContext);
begin
  // One that says nothing must not keep its thread for ever
  AContext.Connection.IOHandler.ReadTimeout := IDLE_MILLISECONDS;
end;

procedure TMCPHttpServer.CheckHeaders(AContext: TIdContext; const AUri: string; AHeaders: TIdHeaderList;
  var VContinueProcessing: Boolean);
var
  LLength: Int64;
begin
  VContinueProcessing := not TryStrToInt64(AHeaders.Values['Content-Length'].Trim, LLength) or
    (LLength <= FMaxMessageBytes);
end;

procedure TMCPHttpServer.RefuseLarge(AContext: TIdContext; AHeaders: TIdHeaderList; var VResponseNo: Integer;
  var VResponseText, VContentText: string);
begin
  VResponseNo := 413;
  VResponseText := '';
  VContentText := Format('A message may have %d bytes', [FMaxMessageBytes]);
end;

procedure TMCPHttpServer.CreatePostStream(AContext: TIdContext; AHeaders: TIdHeaderList; var VPostStream: TStream);
var
  LMost: Integer;
  LHadOne: Boolean;
  LUser: string;
begin
  LMost := FMaxMessageBytes;
  if LMost > MAX_STRANGER_BYTES then
    try
      if CheckKey(AHeaders, LHadOne, LUser) <> tokenGood then
        LMost := MAX_STRANGER_BYTES;
    except
      LMost := MAX_STRANGER_BYTES; // DoHandle finds out and says so
    end;
  VPostStream := TLimitedStream.Create(LMost);
end;

{ --- Requests --- }

procedure TMCPHttpServer.Handle(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
begin
  try
    DoHandle(AContext, ARequest, AReply);
  except
    on E: Exception do
    begin
      // The details are for us, not for a stranger
      Log('A request failed: ' + E.Message);
      ReplyError(AReply, 500, ERROR_INTERNAL, 'Internal error');
    end;
  end;
end;

procedure TMCPHttpServer.DoHandle(AContext: TIdContext; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LOrigin, LText, LUser: string;
  LBytes: TBytes;
  LOfSignIn, LHadKey: Boolean;
  LResult: TMCPTokenResult;
begin
  if Assigned(FSignIn) and (FOrigin = '') then
  begin
    ReplyError(AReply, 503, ERROR_INTERNAL, 'The server is starting');
    Exit;
  end;
  // Browsers say which website a page is from. Before all else, so that a page
  // learns nothing.
  LOrigin := ARequest.RawHeaders.Values['Origin'];
  if LOrigin <> '' then
  begin
    if not IsAllowedOrigin(LOrigin) then
    begin
      Log('Refused a page of ' + LOrigin);
      ReplyError(AReply, 403, ERROR_INVALID_REQUEST, 'This origin is not allowed');
      Exit;
    end;
    AReply.CustomHeaders.Values['Access-Control-Allow-Origin'] := LOrigin;
    AReply.CustomHeaders.Values['Vary'] := 'Origin';
    AReply.CustomHeaders.Values['Access-Control-Expose-Headers'] := SESSION_HEADER + ', WWW-Authenticate';
  end;

  LOfSignIn := Assigned(FSignIn) and FSignIn.HasPage(ARequest.Document);
  if not LOfSignIn and (ARequest.Document <> FPath) then
  begin
    ReplyError(AReply, 404, ERROR_INVALID_REQUEST, 'There is nothing at this address');
    Exit;
  end;

  // The question of a browser before it sends the request itself
  if (ARequest.Command = 'OPTIONS') and (LOrigin <> '') then
  begin
    AReply.CustomHeaders.Values['Access-Control-Allow-Methods'] := 'POST';
    if LOfSignIn then
      AReply.CustomHeaders.Values['Access-Control-Allow-Methods'] := 'GET, POST';
    LText := ARequest.RawHeaders.Values['Access-Control-Request-Headers'];
    if LText <> '' then
      AReply.CustomHeaders.Values['Access-Control-Allow-Headers'] := LText;
    AReply.CustomHeaders.Values['Access-Control-Max-Age'] := '600';
    Reply(AReply, 204);
    Exit;
  end;

  if LOfSignIn then
  begin
    FSignIn.Handle(ARequest, AReply);
    Exit;
  end;

  LResult := CheckKey(ARequest.RawHeaders, LHadKey, LUser);
  if LResult <> tokenGood then
  begin
    Log('Refused a request of ' + ARequest.RemoteIP + ' without a valid key');
    AReply.CustomHeaders.Values['WWW-Authenticate'] := 'Bearer';
    if Assigned(FSignIn) then
      AReply.CustomHeaders.Values['WWW-Authenticate'] := FSignIn.Challenge(LResult, LHadKey);
    if LResult = tokenLacksScope then
    begin
      ReplyError(AReply, 403, ERROR_INVALID_REQUEST, 'The sign-in does not permit to use this server');
      Exit;
    end;
    ReplyError(AReply, 401, ERROR_INVALID_REQUEST, 'This server needs a valid key');
    Exit;
  end;

  // There are no streams to GET and no sessions to DELETE
  if ARequest.Command <> 'POST' then
  begin
    AReply.CustomHeaders.Values['Allow'] := 'POST';
    ReplyError(AReply, 405, ERROR_INVALID_REQUEST, 'Only POST can be used here');
    Exit;
  end;
  if not SameText((ARequest.ContentType + ';').Split([';'])[0].Trim, 'application/json') then
  begin
    ReplyError(AReply, 415, ERROR_INVALID_REQUEST, 'The Content-Type has to be application/json');
    Exit;
  end;

  LText := '';
  if Assigned(ARequest.PostStream) and (ARequest.PostStream.Size > 0) then
  begin
    SetLength(LBytes, ARequest.PostStream.Size);
    ARequest.PostStream.Position := 0;
    ARequest.PostStream.ReadBuffer(LBytes, Length(LBytes));
    try
      LText := TEncoding.UTF8.GetString(LBytes);
    except
      on EEncodingError do
        LText := ''; // is not valid JSON either
    end;
  end;
  HandleMessage(AContext, LText, LUser, ARequest, AReply);
end;

// The newest revision repeats parts of the message in headers, for programs in
// between that do not read it. They must not be misled.
function HeadersAgree(AMessage: TJSONObject; AHeaders: TIdHeaderList; out AProblem: string): Boolean;
var
  LMethod, LGiven, LExpected: string;
  LMeta: TJSONObject;
begin
  Result := False;
  AProblem := 'MCP-Protocol-Version';
  LExpected := '';
  if AMessage.TryGetValue<TJSONObject>('params._meta', LMeta) and
    (LMeta.GetValue(MCP_META_PROTOCOL_VERSION) is TJSONString) then
    LExpected := LMeta.GetValue(MCP_META_PROTOCOL_VERSION).Value;
  // A notification does not say
  if (LExpected = '') and not Assigned(AMessage.GetValue('id')) then
    LExpected := MCP_LATEST_PROTOCOL_VERSION;
  if (LExpected = '') or (AHeaders.Values['MCP-Protocol-Version'] <> LExpected) then
    Exit;

  AProblem := 'Mcp-Method';
  LMethod := AMessage.GetValue<string>('method', '');
  if AHeaders.Values['Mcp-Method'] <> LMethod then
    Exit;

  AProblem := 'Mcp-Name';
  if (LMethod = 'tools/call') or (LMethod = 'prompts/get') then
    LExpected := AMessage.GetValue<string>('params.name', '')
  else if LMethod = 'resources/read' then
    LExpected := AMessage.GetValue<string>('params.uri', '')
  else
    Exit(True);
  Result := DecodeHeaderValue(AHeaders.Values['Mcp-Name'], LGiven) and (LGiven = LExpected);
end;

procedure TMCPHttpServer.HandleMessage(AContext: TIdContext; const AText, AUser: string; ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
const
  // What a client speaks that does not say
  UNSAID_VERSION = '2025-03-26';
var
  LMessage: TJSONValue;
  LObject, LMeta: TJSONObject;
  LVersion, LKnown, LProblem, LMethod, LSession: string;
  LNew, LFound: Boolean;
begin
  LVersion := ARequest.RawHeaders.Values['MCP-Protocol-Version'];
  LMessage := TJSONObject.ParseJSONValue(AText);
  try
    if not Assigned(LMessage) then
    begin
      ReplyError(AReply, 400, ERROR_PARSE, 'Parse error: not valid JSON');
      Exit;
    end;
    LObject := nil;
    LMethod := '';
    LNew := LVersion = MCP_LATEST_PROTOCOL_VERSION;
    if LMessage is TJSONObject then
    begin
      LObject := TJSONObject(LMessage);
      LMethod := LObject.GetValue<string>('method', '');
      LNew := LNew or (LMethod = 'server/discover') or
        (LObject.TryGetValue<TJSONObject>('params._meta', LMeta) and
         Assigned(LMeta.GetValue(MCP_META_PROTOCOL_VERSION)));
      if LMethod = 'initialize' then // is how the older ones begin
        LNew := False;
    end;

    if LNew then
    begin
      if not Assigned(LObject) or (LMethod = '') then
        ReplyError(AReply, 400, ERROR_INVALID_REQUEST, 'Invalid Request: a single request or notification is expected')
      else if not HeadersAgree(LObject, ARequest.RawHeaders, LProblem) then
        ReplyError(AReply, 400, ERROR_HEADER_MISMATCH, 'The header ' + LProblem + ' is missing or does not agree with the message',
          LObject.GetValue('id'))
      else
        Answer(AContext, AText, MCP_LATEST_PROTOCOL_VERSION, LMethod, '', AUser, AReply);
      Exit;
    end;

    if LMethod = 'initialize' then
      LVersion := MCP_LATEST_HANDSHAKE_VERSION // the message says which
    else if LVersion = '' then
      LVersion := UNSAID_VERSION;
    LFound := False;
    for LKnown in MCP_HANDSHAKE_PROTOCOL_VERSIONS do
      LFound := LFound or (LKnown = LVersion);
    if not LFound then
      ReplyError(AReply, 400, ERROR_INVALID_REQUEST, 'Unsupported protocol version')
    else if Assigned(LObject) and (LMethod = '') and
      (Assigned(LObject.GetValue('result')) or Assigned(LObject.GetValue('error'))) then
      Reply(AReply, 202) // an answer, though we never ask anything
    else if not Assigned(LObject) and (LVersion <> UNSAID_VERSION) then // the only one that allows several at once
      ReplyError(AReply, 400, ERROR_INVALID_REQUEST, 'Invalid Request: a single message is expected')
    else
    begin
      LSession := ARequest.RawHeaders.Values[SESSION_HEADER];
      if LMethod = 'notifications/cancelled' then
      begin
        CancelInSession(LSession, LObject.FindValue('params.requestId'));
        Reply(AReply, 202);
        Exit;
      end;
      if LMethod = 'initialize' then
        AReply.CustomHeaders.Values[SESSION_HEADER] := TGUID.NewGuid.ToString.Trim(['{', '}']).ToLower;
      Answer(AContext, AText, LVersion, LMethod, LSession, AUser, AReply);
    end;
  finally
    LMessage.Free;
  end;
end;

function HasLeft(AContext: TIdContext): Boolean;
begin
  try
    // Only when there is nothing to read, or a client could fill our memory
    if AContext.Connection.IOHandler.InputBufferIsEmpty then
      AContext.Connection.IOHandler.CheckForDataOnSource(1);
    Result := not AContext.Connection.IOHandler.Connected;
  except
    on E: Exception do
      Result := True;
  end;
end;

// The service works in another thread, while this one watches the connection
function TMCPHttpServer.AnswerWhileConnected(AContext: TIdContext; AService: TMCPBaseService;
  const AMessage, AUser: string): string;
var
  LThread: TThread;
  LDone: TEvent;
  LAnswer, LProblem: string;
begin
  LDone := TEvent.Create(nil, True, False, '');
  try
    LThread := TThread.CreateAnonymousThread(
      procedure
      begin
        try
          try
            LAnswer := AService.AnswerMessage(AMessage, MCP_LATEST_PROTOCOL_VERSION, AUser);
          except
            on E: Exception do
              LProblem := E.ClassName + ': ' + E.Message;
          end;
        finally
          LDone.SetEvent;
        end;
      end);
    LThread.FreeOnTerminate := False;
    try
      LThread.Start;
      while LDone.WaitFor(WATCH_MILLISECONDS) <> wrSignaled do
        if HasLeft(AContext) then
        begin
          Log('A client left before it had its answer');
          AService.CancelAll;
          LDone.WaitFor(INFINITE);
        end;
      LThread.WaitFor;
    finally
      LThread.Free;
    end;
    AService.ForgetCancel; // it may have left just when the answer was ready
  finally
    LDone.Free;
  end;
  if LProblem <> '' then
    raise EMCPServerError.Create(LProblem);
  Result := LAnswer;
end;

function TMCPHttpServer.AnswerInSession(const ASession: string; AService: TMCPBaseService;
  const AMessage, AVersion, AUser: string): string;
var
  LJob: TJob;
  I: Integer;
begin
  if ASession = '' then
    Exit(AService.AnswerMessage(AMessage, AVersion, AUser));
  LJob.Session := ASession;
  LJob.Service := AService;
  FLock.Enter;
  try
    FJobs.Add(LJob);
  finally
    FLock.Leave;
  end;
  try
    Result := AService.AnswerMessage(AMessage, AVersion, AUser);
  finally
    FLock.Enter;
    try
      for I := FJobs.Count - 1 downto 0 do
        if FJobs[I].Service = AService then
          FJobs.Delete(I);
    finally
      FLock.Leave;
    end;
  end;
end;

// Without a session it is not known whose request it is: every client has one
// with the id 1. Then it is ignored, which is allowed.
procedure TMCPHttpServer.CancelInSession(const ASession: string; AId: TJSONValue);
var
  LJob: TJob;
begin
  if (ASession = '') or not Assigned(AId) then
    Exit;
  FLock.Enter;
  try
    for LJob in FJobs do
      if LJob.Session = ASession then
        LJob.Service.CancelRequest(AId.ToJSON);
  finally
    FLock.Leave;
  end;
end;

procedure TMCPHttpServer.Answer(AContext: TIdContext; const AMessage, AVersion, AMethod, ASession, AUser: string;
  AReply: TIdHTTPResponseInfo);
var
  LService: TMCPBaseService;
  LAnswer: string;
  LValue: TJSONValue;
  LStatus: Integer;
  LNew: Boolean;
begin
  LNew := AVersion = MCP_LATEST_PROTOCOL_VERSION;
  LService := TakeService;
  try
    if FStopping then
    begin
      ReplyError(AReply, 503, ERROR_INTERNAL, 'The server is stopping');
      Exit;
    end;
    if not LNew then
      LAnswer := AnswerInSession(ASession, LService, AMessage, AVersion, AUser)
    else if (AMethod = 'tools/call') or (AMethod = 'resources/read') or (AMethod = 'prompts/get') then
      LAnswer := AnswerWhileConnected(AContext, LService, AMessage, AUser)
    else
      LAnswer := LService.AnswerMessage(AMessage, AVersion, AUser); // takes no time
  finally
    ReturnService(LService);
  end;
  if LAnswer = '' then
  begin
    Reply(AReply, 202);
    Exit;
  end;
  LStatus := 200;
  if LNew then // the older revisions tell it in the message only
  begin
    LValue := TJSONObject.ParseJSONValue(LAnswer);
    try
      case LValue.GetValue<Integer>('error.code', 0) of
        ERROR_METHOD_NOT_FOUND:
          LStatus := 404;
        ERROR_INVALID_REQUEST, ERROR_HEADER_MISMATCH, ERROR_MISSING_CAPABILITY, ERROR_UNSUPPORTED_VERSION:
          LStatus := 400;
      end;
    finally
      LValue.Free;
    end;
  end;
  Reply(AReply, LStatus, LAnswer);
end;

{ --- As a program --- }

// The value after ASwitch on the command line. ADefault when there is none.
function SwitchValue(const ASwitch, ADefault: string; out AFound: Boolean): string;
var
  I: Integer;
begin
  Result := ADefault;
  AFound := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), ASwitch) then
    begin
      AFound := True;
      if (I < ParamCount) and not ParamStr(I + 1).StartsWith('--') then
        Result := ParamStr(I + 1);
      Exit;
    end;
end;

// The password does not show
function AskPassword(const AText: string): string;
{$IFDEF MSWINDOWS}
var
  LInput: THandle;
  LMode: DWORD;
  LConsole: Boolean;
begin
  Write(AText);
  LInput := GetStdHandle(STD_INPUT_HANDLE);
  LConsole := GetConsoleMode(LInput, LMode);
  if LConsole then
    SetConsoleMode(LInput, LMode and not ENABLE_ECHO_INPUT);
  try
    Readln(Result);
  finally
    if LConsole then
      SetConsoleMode(LInput, LMode);
  end;
  Writeln;
end;
{$ELSE}
var
  LOld, LNew: termios;
  LConsole: Boolean;
begin
  Write(AText);
  Flush(Output);
  LConsole := tcgetattr(STDIN_FILENO, LOld) = 0;
  if LConsole then
  begin
    LNew := LOld;
    LNew.c_lflag := LNew.c_lflag and not ECHO;
    tcsetattr(STDIN_FILENO, TCSANOW, LNew);
  end;
  try
    Readln(Result);
  finally
    if LConsole then
      tcsetattr(STDIN_FILENO, TCSANOW, LOld);
  end;
  Writeln;
end;
{$ENDIF}

// True when the program was started to change the users
function ChangeUsers(const AFileName: string): Boolean;
var
  LUsers: TMCPUsers;
  LName, LPassword: string;
  LAdd: Boolean;
begin
  LName := SwitchValue('--add-user', '', LAdd);
  Result := LAdd;
  if not LAdd then
    LName := SwitchValue('--remove-user', '', Result);
  if not Result then
    Exit;
  if (LName = '') or (AFileName = '') then
    raise EMCPServerError.Create('The name of the user is needed, and --users with the file they are in');
  LUsers := TMCPUsers.Create(AFileName);
  try
    if LAdd then
    begin
      LPassword := AskPassword('Password for ' + LName + ': ');
      if AskPassword('The same again: ') <> LPassword then
        raise EMCPServerError.Create('The passwords are not the same');
      LUsers.SetPassword(LName, LPassword);
      Writeln(LName + ' can sign in now');
    end
    else if LUsers.Remove(LName) then
      Writeln(LName + ' cannot sign in any more')
    else
      raise EMCPServerError.CreateFmt('There is no user "%s"', [LName]);
  finally
    LUsers.Free;
  end;
end;

// For somebody at the keyboard, so not in JSON
function UsersWereChanged(const AFileName: string): Boolean;
begin
  try
    Result := ChangeUsers(AFileName);
  except
    on E: Exception do
    begin
      Writeln(ErrOutput, E.Message);
      ExitCode := 1;
      Result := True;
    end;
  end;
end;

// nil when users do not sign in
function SignInOfCommandLine(const AUsersFile: string): TMCPServerSignIn;
var
  LIssuer: string;
  LFound: Boolean;
  LExternal: TMCPExternalSignIn;
  LUsers: TMCPUsers;
begin
  LIssuer := SwitchValue('--issuer', '', LFound);
  if LFound and (AUsersFile <> '') then
    raise EMCPServerError.Create('Users sign in here (--users) or at a service (--issuer), not both');
  if LFound then
  begin
    LExternal := TMCPExternalSignIn.Create(LIssuer, SwitchValue('--audience', '', LFound));
    LExternal.RequiredScope := SwitchValue('--scope', '', LFound);
    Exit(LExternal);
  end;
  if AUsersFile = '' then
    Exit(nil);
  LUsers := TMCPUsers.Create(AUsersFile);
  if LUsers.Names = nil then
  begin
    LUsers.Free;
    raise EMCPServerError.CreateFmt('There are no users in %s. Add one with --add-user.', [AUsersFile]);
  end;
  Result := TMCPPasswordSignIn.Create(LUsers, ChangeFileExt(AUsersFile, '.signins.json'));
end;

procedure RunMCPService(const ANewService: TNewMCPService; const AKey: TFunc<string>);
var
  LUsersFile: string;
  LServer: TMCPHttpServer;
  LService: TMCPBaseService;
  LPort: string;
  LNumber: Integer;
  LFound: Boolean;
begin
  LUsersFile := SwitchValue('--users', '', LFound);
  if LFound and (LUsersFile = '') then
    raise EMCPServerError.Create('--users needs the name of a file');
  if UsersWereChanged(LUsersFile) then
    Exit;
  LPort := SwitchValue('--http', '8080', LFound);
  if not LFound then
  begin
    LService := ANewService();
    try
      LService.Run;
    finally
      LService.Free;
    end;
    Exit;
  end;

  if not TryStrToInt(LPort, LNumber) or (LNumber < 0) or (LNumber > High(Word)) then
    raise EMCPServerError.CreateFmt('"%s" is not a port number', [LPort]);
  LServer := TMCPHttpServer.Create(ANewService);
  try
    LServer.Port := LNumber;
    LServer.Address := SwitchValue('--address', LServer.Address, LFound);
    LServer.PublicURL := SwitchValue('--public', '', LFound);
    LServer.SignIn := SignInOfCommandLine(LUsersFile);
    if Assigned(LServer.SignIn) then
      LServer.SignIn.Title := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
    LServer.Key := System.SysUtils.GetEnvironmentVariable('MCP_SERVER_KEY');
    if (LServer.Key = '') and not Assigned(LServer.SignIn) and Assigned(AKey) then
      LServer.Key := AKey();
    LServer.OnLog :=
      procedure(AText: string)
      begin
        TMonitor.Enter(LServer);
        try
          Writeln(ErrOutput, FormatDateTime('yyyy-mm-dd hh:nn:ss ', Now) + AText);
          Flush(ErrOutput);
        finally
          TMonitor.Exit(LServer);
        end;
      end;
    LServer.Start;
    if (LServer.Key = '') and not Assigned(LServer.SignIn) then
      LServer.Log('Every program on this computer can use it. Set MCP_SERVER_KEY to ask for a key.');
    while True do // until the program is ended
      Sleep(1000);
  finally
    LServer.Free;
  end;
end;

end.
