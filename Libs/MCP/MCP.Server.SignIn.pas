unit MCP.Server.SignIn;

// Who may use an MCP server of our own (MCP.Server.Http), when users sign in
// through the browser instead of having a key:
// https://modelcontextprotocol.io/specification/2026-07-28/basic/authorization
//
// Here the server itself has the page to sign in, and its own users:
//
//   Users := TMCPUsers.Create('users.json');
//   Users.SetPassword('anna', Password);
//   Server.SignIn := TMCPPasswordSignIn.Create(Users, 'signins.json');
//
// MCP.Server.Tokens leaves that to an existing service, such as Keycloak.
//
// A program that wants to use the server sends its user to our page. There they
// see which program it is, and give their name and password. The program gets
// a token, which it renews by itself. It never sees the password. Passwords and
// tokens are kept as hashes only, so the files do not let anybody in.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  IdCustomHTTPServer;

type
  EMCPSignInError = class(Exception);

  TMCPTokenResult = (tokenGood, tokenWrong, tokenLacksScope);

  // What the web server asks. Its methods are called in several threads at once.
  TMCPServerSignIn = class abstract
  private
    FOrigin, FResource, FTitle: string;
    FOnLog: TProc<string>;
  protected
    procedure Log(const AText: string);
    // Where tokens come from
    function Issuer: string; virtual; abstract;
    // What a program has to ask for, separated by spaces
    function Scope: string; virtual;
    // Answers a request for a page of its own. AReply says already 200.
    procedure DoHandle(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo); virtual;
    property Origin: string read FOrigin;
    property Resource: string read FResource;
  public
    constructor Create;
    { For the server }
    // AOrigin is https://host:port, as the clients see it, and AResource the
    // address of the MCP server there
    procedure Prepare(const AOrigin, AResource: string); virtual;
    function CheckToken(const AToken: string; out AUser: string): TMCPTokenResult; virtual; abstract;
    // For the header WWW-Authenticate
    function Challenge(AResult: TMCPTokenResult; AHadToken: Boolean): string;
    function HasPage(const APath: string): Boolean; virtual;
    procedure Handle(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    property OnLog: TProc<string> read FOnLog write FOnLog;

    // What users know the server as
    property Title: string read FTitle write FTitle;
  end;

  // Users with their passwords in a file. Another program may change the file
  // while the server runs. For users in a database, override Check and Stamp.
  TMCPUsers = class
  private type
    TUser = record
      Name: string;
      Salt, Hash: TBytes;
      Rounds: Integer;
    end;
  private
    FFileName: string;
    FLock: TCriticalSection;
    FUsers: TList<TUser>;
    FReadAt: TDateTime;
    FSize: Int64;
    FReliable, FWasThere: Boolean;
    procedure Read;
    procedure Save;
    function IndexOf(const AName: string): Integer;
  protected
    FRounds: Integer; // of PBKDF2, for new passwords
  public
    constructor Create(const AFileName: string);
    destructor Destroy; override;
    // Adds a user, or changes the password of one. Their programs have to sign in
    // again then.
    procedure SetPassword(const AName, APassword: string);
    // False when there is no such user
    function Remove(const AName: string): Boolean;
    function Names: TArray<string>;

    // Whether that is the password. AUser is how the name is written.
    function Check(const AName, APassword: string; out AUser: string): Boolean; virtual;
    // Something that changes with the password. '' when there is no such user.
    // Called at every request.
    function Stamp(const AUser: string): string; virtual;
  end;

  // A program that wants to use the server
  TMCPProgram = record
    Id, Name: string;
    RedirectURIs: TArray<string>;
    Site: string; // that vouches for it, when there is one
  end;

  TMCPPasswordSignIn = class(TMCPServerSignIn)
  private type
    // From the moment a user has signed in until the last token has ended
    TSession = class
      Id, Client, User, Stamp: string;
      CodeHash, AccessHash, RefreshHash: string; // '' when there is none
      CodeUsed: Boolean;
      Challenge, Redirect: string;               // belong to the code
      CodeEnd, AccessEnd, RefreshEnd: Int64;     // Unix time
    end;
    TFailures = record
      Count: Integer;
      WaitUntil: Int64;
    end;
    TKnownProgram = record
      Client: TMCPProgram;
      Found: Boolean;
      KnownUntil: Int64;
    end;
    // What a program asks for in the address of our page
    TWish = record
      Client: TMCPProgram;
      Redirect, State, Challenge: string;
    end;
  private
    FUsers: TMCPUsers;
    FStateFile: string;
    FLock: TCriticalSection;       // for FSessions and the file
    FSecret: TBytes;
    FSessions: TObjectDictionary<string, TSession>;
    FPasswordLock: TCriticalSection; // for FFailures; one password at a time
    FFailures: TDictionary<string, TFailures>; // by name, and by name and address
    FAsking: TDictionary<string, Integer>; // passwords to check, by address
    FWaiting: Integer;
    FProgramLock: TCriticalSection;
    FPrograms: TDictionary<string, TKnownProgram>;
    FFetching: Integer;
    FAccessMinutes, FRefreshDays: Integer;
    FProgramsFromWeb: Boolean;
    procedure Load;
    procedure Save;
    procedure RemoveOld;
    function FindSession(const AToken: string; out ASecretHash: string): TSession;
    function DoCheckPassword(const AName, APassword, AAddress: string; out AUser: string; var AProblem: string): Boolean;
    function CheckPassword(const AName, APassword, AAddress: string; out AUser, AProblem: string): Boolean;
    function SignatureOf(const AText: string): string;
    function FindProgram(const AId: string; out AProgram: TMCPProgram): Boolean;
    function ReadProgram(const AURL: string; out AProgram: TMCPProgram): Boolean;
    procedure ShowPage(AReply: TIdHTTPResponseInfo; AStatus: Integer; const AHeading, ABody: string);
    procedure ShowForm(AReply: TIdHTTPResponseInfo; const AWish: TWish; const AQuery, AName, AProblem: string);
    procedure SendBack(AReply: TIdHTTPResponseInfo; const AWish: TWish; const AFields: TArray<string>);
    procedure SendError(AReply: TIdHTTPResponseInfo; const AWish: TWish; const ACode, AText: string);
    function ReadWish(AReply: TIdHTTPResponseInfo; const AQuery: string; out AWish: TWish): Boolean;
    procedure Authorize(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    procedure RegisterProgram(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    procedure GiveToken(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
    function NewTokens(ASession: TSession): string;
    procedure Describe(AReply: TIdHTTPResponseInfo);
  protected
    function Issuer: string; override;
    function Scope: string; override;
    procedure DoHandle(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo); override;
    // The JSON that a program has at its own web address, or ''
    function FetchProgram(const AURL: string): string; virtual;
    function UnixNow: Int64; virtual;
  public
    // Frees AUsers. AStateFile keeps the programs signed in while the server is
    // not running. Without one they have to start over each time. One server
    // at a time can use the file.
    constructor Create(AUsers: TMCPUsers; const AStateFile: string = '');
    destructor Destroy; override;
    function CheckToken(const AToken: string; out AUser: string): TMCPTokenResult; override;
    function HasPage(const APath: string): Boolean; override;
    // Ends what a user has signed in to, on all computers
    procedure SignOut(const AUser: string);

    property Users: TMCPUsers read FUsers;
    // How long a token is valid, and how long a program can renew it without the
    // user when it is not used
    property AccessMinutes: Integer read FAccessMinutes write FAccessMinutes;
    property RefreshDays: Integer read FRefreshDays write FRefreshDays;
    // Lets a program describe itself at an https address of its own. The server
    // then reads what is at that address, which a stranger may have given.
    property ProgramsFromWeb: Boolean read FProgramsFromWeb write FProgramsFromWeb;
  end;

{ For descendants }

// JSON for a program. Nobody may keep it.
procedure ReplyJSON(AReply: TIdHTTPResponseInfo; AStatus: Integer; AObject: TJSONObject);
// What is at an https address (or one on this computer), without following it
// elsewhere. '' when there is nothing useful.
function FetchText(const AURL: string; AMost: Integer): string;

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  {$IFDEF POSIX}
  Posix.SysStat,
  Posix.Unistd,
  {$ENDIF}
  System.Hash,
  System.IOUtils,
  System.DateUtils,
  System.Math,
  System.NetEncoding,
  System.Net.URLClient,
  System.Net.HttpClient,
  MCP.OAuth.Common,
  MCP.Server.Crypto;

const
  RESOURCE_PAGE = '/.well-known/oauth-protected-resource';
  SERVER_PAGE = '/.well-known/oauth-authorization-server';
  AUTHORIZE_PAGE = '/oauth/authorize';
  TOKEN_PAGE = '/oauth/token';
  REGISTER_PAGE = '/oauth/register';

  THE_SCOPE = 'mcp';
  ROUNDS = 600000; // as OWASP advises
  MIN_PASSWORD = 10;
  MAX_PASSWORD = 1000;
  MAX_NAME = 100;
  CODE_SECONDS = 120;
  MAX_SESSIONS = 50; // of one user
  FREE_TRIES = 5;      // for a name, from one address
  FREE_TRIES_ALL = 50; // from all of them
  MAX_FIELDS = 40;
  FETCH_MILLISECONDS = 10000;
  MAX_WAITING = 8;
  MAX_PROGRAM_BYTES = 8 * 1024;
  MAX_REDIRECTS = 10;

{ --- Small helpers --- }

function HashOf(const AText: string): string;
begin
  Result := Base64URL(THashSHA2.GetHashBytes(AText));
end;

function SameText256(const AOne, ATwo: string): Boolean;
begin
  Result := SameBytes(TEncoding.UTF8.GetBytes(AOne), TEncoding.UTF8.GetBytes(ATwo));
end;

function Html(const AText: string): string;
begin
  Result := TNetEncoding.HTML.Encode(AText);
end;

// Nobody ever finds half a file. On macOS and Linux only its owner may read it;
// on Windows the folder decides that.
procedure WriteFile(const AName, AText: string);
var
  LTemporary: string;
  LStream: TFileStream;
  LBytes: TBytes;
  {$IFDEF MSWINDOWS}
  I: Integer;
  {$ENDIF}
  {$IFDEF POSIX}
  LOld: _stat;
  {$ENDIF}
begin
  LTemporary := AName + '.new';
  LBytes := TEncoding.UTF8.GetBytes(AText);
  {$IFDEF POSIX}
  LStream := TFileStream.Create(LTemporary, fmCreate, S_IRUSR or S_IWUSR);
  {$ELSE}
  LStream := TFileStream.Create(LTemporary, fmCreate);
  {$ENDIF}
  try
    LStream.WriteBuffer(LBytes, Length(LBytes));
  finally
    LStream.Free;
  end;
  {$IFDEF MSWINDOWS}
  for I := 1 to 20 do // another may be reading it just now
  begin
    if MoveFileEx(PChar(LTemporary), PChar(AName), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
      Exit;
    Sleep(25);
  end;
  RaiseLastOSError;
  {$ELSE}
  // With sudo it would become a file that the server may not read
  if (stat(MarshaledAString(UTF8String(AName)), LOld) = 0) and (LOld.st_uid <> geteuid) and
    (chown(MarshaledAString(UTF8String(LTemporary)), LOld.st_uid, LOld.st_gid) <> 0) then
  begin
    System.SysUtils.DeleteFile(LTemporary);
    raise EMCPSignInError.CreateFmt('The file %s belongs to another user of this computer', [AName]);
  end;
  if not RenameFile(LTemporary, AName) then
    RaiseLastOSError;
  {$ENDIF}
end;

function ReadFile(const AName: string): string;
var
  LStream: TFileStream;
  LBytes: TBytes;
begin
  LStream := TFileStream.Create(AName, fmOpenRead or fmShareDenyNone);
  try
    SetLength(LBytes, LStream.Size);
    LStream.ReadBuffer(LBytes, Length(LBytes));
  finally
    LStream.Free;
  end;
  Result := TEncoding.UTF8.GetString(LBytes);
end;

function ReadObject(const AName: string): TJSONObject;
var
  LValue: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(ReadFile(AName));
  if LValue is TJSONObject then
    Exit(TJSONObject(LValue));
  LValue.Free;
  raise EMCPSignInError.CreateFmt('The file %s is damaged', [AName]);
end;

function NumberOf(AObject: TJSONObject; const AName: string): Int64;
var
  LValue: TJSONValue;
begin
  LValue := AObject.GetValue(AName);
  if not (LValue is TJSONNumber) or not TryStrToInt64(LValue.Value, Result) then
    Result := 0;
end;

// The fields of a query string or form. False when one is there twice, or
// when there are more than anybody needs.
function ReadFields(const AText: string; AFields: TStringList): Boolean;
var
  LPart, LName: string;
  LAt: Integer;
begin
  AFields.CaseSensitive := True;
  AFields.UseLocale := False;
  for LPart in AText.Split(['&']) do
  begin
    if LPart = '' then
      Continue;
    LAt := LPart.IndexOf('=');
    if LAt < 0 then
      LAt := LPart.Length;
    LName := Decoded(LPart.Substring(0, LAt));
    if (AFields.Count >= MAX_FIELDS) or LName.Contains('=') or (AFields.IndexOfName(LName) >= 0) then
      Exit(False);
    AFields.Add(LName + '=' + Decoded(LPart.Substring(LAt + 1)));
  end;
  Result := True;
end;

// Where a browser may be sent with a code: a site with https, or a program on
// the computer of the user
function IsGoodRedirect(const AURL: string): Boolean;
var
  LURI: TURI;
  LChar: Char;
begin
  if (AURL = '') or (AURL.Length > 500) then
    Exit(False);
  // Programs do not agree on what to make of the rest
  for LChar in AURL do
    if (LChar <= ' ') or (LChar > '~') or CharInSet(LChar, ['"', '<', '>', '\', '^', '`', '{', '|', '}', '#', '@']) then
      Exit(False);
  try
    LURI := TURI.Create(AURL);
  except
    Exit(False);
  end;
  Result := (LURI.Host <> '') and (SameText(LURI.Scheme, 'https') or
    SameText(LURI.Scheme, 'http') and IsLocalHost(LURI.Host));
end;

// A program on the computer of the user may take any port that is free
function SameRedirect(const AAsked, AKnown: string): Boolean;
var
  LAsked, LKnown: TURI;
begin
  if AAsked = AKnown then
    Exit(True);
  if not IsGoodRedirect(AAsked) or not IsGoodRedirect(AKnown) then
    Exit(False);
  LAsked := TURI.Create(AAsked);
  LKnown := TURI.Create(AKnown);
  Result := SameText(LAsked.Scheme, 'http') and SameText(LKnown.Scheme, 'http') and SameText(LAsked.Host, LKnown.Host) and
    (LAsked.Path = LKnown.Path) and (LAsked.Query = LKnown.Query);
end;

procedure ReplyJSON(AReply: TIdHTTPResponseInfo; AStatus: Integer; AObject: TJSONObject);
begin
  AReply.ResponseNo := AStatus;
  AReply.CacheControl := 'no-store';
  AReply.ContentType := 'application/json';
  AReply.CharSet := 'utf-8';
  AReply.ContentText := AObject.ToJSON;
end;

procedure ReplyProblem(AReply: TIdHTTPResponseInfo; const ACode, AText: string; AStatus: Integer = 400);
var
  LObject: TJSONObject;
begin
  LObject := TJSONObject.Create;
  try
    LObject.AddPair('error', ACode);
    LObject.AddPair('error_description', AText);
    ReplyJSON(AReply, AStatus, LObject);
  finally
    LObject.Free;
  end;
end;

// Of a form Indy has read it already: FormParams
function BodyOf(ARequest: TIdHTTPRequestInfo): string;
var
  LBytes: TBytes;
begin
  Result := '';
  if not Assigned(ARequest.PostStream) or (ARequest.PostStream.Size = 0) then
    Exit;
  SetLength(LBytes, ARequest.PostStream.Size);
  ARequest.PostStream.Position := 0;
  ARequest.PostStream.ReadBuffer(LBytes, Length(LBytes));
  try
    Result := TEncoding.UTF8.GetString(LBytes);
  except
    on EEncodingError do
      Result := '';
  end;
end;

function IsOfType(ARequest: TIdHTTPRequestInfo; const AType: string): Boolean;
begin
  Result := SameText((ARequest.ContentType + ';').Split([';'])[0].Trim, AType);
end;

type
  TSmallStream = class(TMemoryStream)
  public
    Most: Int64;
    TimeEnd: UInt64;
    function Write(const ABuffer; ACount: Longint): Longint; override;
  end;

function TSmallStream.Write(const ABuffer; ACount: Longint): Longint;
begin
  if Position + ACount > Most then
    raise EMCPSignInError.Create('There is too much at this address');
  if TThread.GetTickCount64 > TimeEnd then // it could go on for hours
    raise EMCPSignInError.Create('This address is too slow');
  Result := inherited Write(ABuffer, ACount);
end;

function FetchText(const AURL: string; AMost: Integer): string;
var
  LClient: THTTPClient;
  LStream: TSmallStream;
  LURI: TURI;
  LBytes: TBytes;
begin
  LURI := TURI.Create(AURL);
  if not SameText(LURI.Scheme, 'https') and not (SameText(LURI.Scheme, 'http') and IsLocalHost(LURI.Host)) then
    raise EMCPSignInError.CreateFmt('The address %s is not encrypted', [Short(AURL)]);
  Result := '';
  LStream := nil;
  LClient := THTTPClient.Create;
  try
    LStream := TSmallStream.Create;
    LStream.Most := AMost;
    LStream.TimeEnd := TThread.GetTickCount64 + FETCH_MILLISECONDS;
    LClient.HandleRedirects := False;
    LClient.ConnectionTimeout := 5000;
    LClient.SendTimeout := 5000;
    LClient.ResponseTimeout := 5000;
    LClient.Accept := 'application/json';
    if LClient.Get(AURL, LStream).StatusCode <> 200 then
      Exit;
    SetLength(LBytes, LStream.Size);
    LStream.Position := 0;
    LStream.ReadBuffer(LBytes, Length(LBytes));
    Result := TEncoding.UTF8.GetString(LBytes);
  finally
    LClient.Free;
    LStream.Free;
  end;
end;

{ TMCPServerSignIn }

constructor TMCPServerSignIn.Create;
begin
  inherited Create;
  FTitle := 'MCP server';
end;

procedure TMCPServerSignIn.Log(const AText: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AText);
end;

function TMCPServerSignIn.Scope: string;
begin
  Result := '';
end;

procedure TMCPServerSignIn.Prepare(const AOrigin, AResource: string);
begin
  FOrigin := AOrigin;
  FResource := AResource;
end;

function TMCPServerSignIn.Challenge(AResult: TMCPTokenResult; AHadToken: Boolean): string;
begin
  Result := 'Bearer ';
  if AResult = tokenLacksScope then
    Result := Result + 'error="insufficient_scope", '
  else if AHadToken then
    Result := Result + 'error="invalid_token", ';
  Result := Result + 'resource_metadata="' + FOrigin + RESOURCE_PAGE + FResource.Substring(FOrigin.Length) + '"';
  if Scope <> '' then
    Result := Result + ', scope="' + Scope + '"';
end;

function TMCPServerSignIn.HasPage(const APath: string): Boolean;
begin
  Result := (APath = RESOURCE_PAGE) or (APath = RESOURCE_PAGE + FResource.Substring(FOrigin.Length));
end;

procedure TMCPServerSignIn.Handle(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
begin
  AReply.ResponseNo := 200;
  AReply.CustomHeaders.Values['X-Content-Type-Options'] := 'nosniff';
  DoHandle(ARequest, AReply);
end;

procedure TMCPServerSignIn.DoHandle(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LObject: TJSONObject;
  LScopes: TJSONArray;
  LScope: string;
begin
  LObject := TJSONObject.Create;
  try
    LObject.AddPair('resource', FResource);
    LObject.AddPair('resource_name', FTitle);
    LObject.AddPair('authorization_servers', TJSONArray.Create.Add(Issuer));
    LObject.AddPair('bearer_methods_supported', TJSONArray.Create.Add('header'));
    if Scope <> '' then
    begin
      LScopes := TJSONArray.Create;
      LObject.AddPair('scopes_supported', LScopes);
      for LScope in Scope.Split([' ']) do
        LScopes.Add(LScope);
    end;
    ReplyJSON(AReply, 200, LObject);
  finally
    LObject.Free;
  end;
end;

{ TMCPUsers }

constructor TMCPUsers.Create(const AFileName: string);
begin
  inherited Create;
  FFileName := AFileName;
  FLock := TCriticalSection.Create;
  FUsers := TList<TUser>.Create;
  FRounds := ROUNDS;
  Read; // a damaged file is better known now
end;

destructor TMCPUsers.Destroy;
begin
  FUsers.Free;
  FLock.Free;
  inherited;
end;

// When the file has changed. Under FLock, as all that follows.
procedure TMCPUsers.Read;
var
  LObject: TJSONObject;
  LItems, LItem: TJSONValue;
  LUser: TUser;
  LTime: TDateTime;
  LSize: Int64;
begin
  if not FileExists(FFileName) then
  begin
    // Somebody may be replacing it. All would have to sign in again.
    if FWasThere then
      raise EMCPSignInError.CreateFmt('The file %s is not there any more', [FFileName]);
    Exit;
  end;
  LTime := TFile.GetLastWriteTimeUtc(FFileName);
  LSize := TFile.GetSize(FFileName);
  if FReliable and (LTime = FReadAt) and (LSize = FSize) then
    Exit;
  FReliable := False;
  LObject := ReadObject(FFileName);
  try
    FUsers.Clear;
    LItems := LObject.GetValue('users');
    if LItems is TJSONArray then
      for LItem in TJSONArray(LItems) do
      begin
        LUser := Default(TUser);
        if LItem is TJSONObject then
        begin
          LUser.Name := TextOf(TJSONObject(LItem), 'name');
          LUser.Rounds := NumberOf(TJSONObject(LItem), 'rounds');
        end;
        if (LUser.Name = '') or (LUser.Rounds < 1) or not FromBase64URL(TextOf(TJSONObject(LItem), 'salt'), LUser.Salt) or
          not FromBase64URL(TextOf(TJSONObject(LItem), 'hash'), LUser.Hash) then
          raise EMCPSignInError.CreateFmt('The file %s is damaged', [FFileName]);
        FUsers.Add(LUser);
      end;
  finally
    LObject.Free;
  end;
  FReadAt := LTime;
  FSize := LSize;
  FWasThere := True;
  // Another change within the same tick of its clock would not show
  FReliable := Abs(SecondSpan(TDateTime.NowUTC, LTime)) > 3;
end;

procedure TMCPUsers.Save;
var
  LObject: TJSONObject;
  LItems: TJSONArray;
  LUser: TUser;
begin
  LObject := TJSONObject.Create;
  try
    LItems := TJSONArray.Create;
    LObject.AddPair('users', LItems);
    for LUser in FUsers do
      LItems.Add(TJSONObject.Create
        .AddPair('name', LUser.Name)
        .AddPair('salt', Base64URL(LUser.Salt))
        .AddPair('rounds', TJSONNumber.Create(LUser.Rounds))
        .AddPair('hash', Base64URL(LUser.Hash)));
    WriteFile(FFileName, LObject.Format(2));
  finally
    LObject.Free;
  end;
  FReliable := False;
end;

function TMCPUsers.IndexOf(const AName: string): Integer;
begin
  for Result := 0 to FUsers.Count - 1 do
    if FUsers[Result].Name.ToLower = AName.Trim.ToLower then
      Exit;
  Result := -1;
end;

procedure TMCPUsers.SetPassword(const AName, APassword: string);
var
  LUser: TUser;
  LChar: Char;
  LIndex: Integer;
begin
  LUser.Name := AName.Trim;
  if (LUser.Name = '') or (LUser.Name.Length > MAX_NAME) then
    raise EMCPSignInError.CreateFmt('The name of a user has 1 to %d characters', [MAX_NAME]);
  for LChar in LUser.Name do
    if LChar < ' ' then
      raise EMCPSignInError.Create('The name of a user has to be on one line');
  if (APassword.Length < MIN_PASSWORD) or (APassword.Length > MAX_PASSWORD) then
    raise EMCPSignInError.CreateFmt('A password needs %d characters or more', [MIN_PASSWORD]);
  LUser.Salt := RandomBytes(16);
  LUser.Rounds := FRounds;
  LUser.Hash := PasswordHash(APassword, LUser.Salt, LUser.Rounds);
  FLock.Enter;
  try
    Read;
    LIndex := IndexOf(LUser.Name);
    if LIndex >= 0 then
      FUsers[LIndex] := LUser
    else
      FUsers.Add(LUser);
    Save;
  finally
    FLock.Leave;
  end;
end;

function TMCPUsers.Remove(const AName: string): Boolean;
var
  LIndex: Integer;
begin
  FLock.Enter;
  try
    Read;
    LIndex := IndexOf(AName);
    Result := LIndex >= 0;
    if not Result then
      Exit;
    FUsers.Delete(LIndex);
    Save;
  finally
    FLock.Leave;
  end;
end;

function TMCPUsers.Names: TArray<string>;
var
  LUser: TUser;
begin
  Result := nil;
  FLock.Enter;
  try
    Read;
    for LUser in FUsers do
      Result := Result + [LUser.Name];
  finally
    FLock.Leave;
  end;
end;

function TMCPUsers.Check(const AName, APassword: string; out AUser: string): Boolean;
var
  LUser: TUser;
  LIndex: Integer;
begin
  AUser := '';
  if (APassword = '') or (APassword.Length > MAX_PASSWORD) then
    Exit(False);
  FLock.Enter;
  try
    Read;
    LIndex := IndexOf(AName);
    if LIndex >= 0 then
      LUser := FUsers[LIndex];
  finally
    FLock.Leave;
  end;
  if LIndex < 0 then
  begin
    // Takes as long, so that nobody can find out who the users are
    PasswordHash(APassword, TEncoding.UTF8.GetBytes('0123456789abcdef'), FRounds);
    Exit(False);
  end;
  Result := SameBytes(PasswordHash(APassword, LUser.Salt, LUser.Rounds), LUser.Hash);
  if Result then
    AUser := LUser.Name;
end;

function TMCPUsers.Stamp(const AUser: string): string;
var
  LIndex: Integer;
begin
  Result := '';
  FLock.Enter;
  try
    Read;
    LIndex := IndexOf(AUser);
    if LIndex >= 0 then
      Result := HashOf(Base64URL(FUsers[LIndex].Salt));
  finally
    FLock.Leave;
  end;
end;

{ TMCPPasswordSignIn }

constructor TMCPPasswordSignIn.Create(AUsers: TMCPUsers; const AStateFile: string);
begin
  inherited Create;
  FUsers := AUsers;
  FStateFile := AStateFile;
  FLock := TCriticalSection.Create;
  FPasswordLock := TCriticalSection.Create;
  FProgramLock := TCriticalSection.Create;
  FSessions := TObjectDictionary<string, TSession>.Create([doOwnsValues]);
  FFailures := TDictionary<string, TFailures>.Create;
  FAsking := TDictionary<string, Integer>.Create;
  FPrograms := TDictionary<string, TKnownProgram>.Create;
  FAccessMinutes := 60;
  FRefreshDays := 30;
  FProgramsFromWeb := True;
  Load;
end;

destructor TMCPPasswordSignIn.Destroy;
begin
  FPrograms.Free;
  FAsking.Free;
  FFailures.Free;
  FSessions.Free;
  FProgramLock.Free;
  FPasswordLock.Free;
  FLock.Free;
  FUsers.Free;
  inherited;
end;

function TMCPPasswordSignIn.UnixNow: Int64;
begin
  Result := DateTimeToUnix(TDateTime.NowUTC, True);
end;

function TMCPPasswordSignIn.Issuer: string;
begin
  Result := Origin;
end;

function TMCPPasswordSignIn.Scope: string;
begin
  Result := THE_SCOPE;
end;

{ --- What is kept --- }

procedure TMCPPasswordSignIn.Load;
var
  LObject, LItem: TJSONObject;
  LItems, LValue: TJSONValue;
  LSession: TSession;
begin
  FSecret := nil;
  if (FStateFile <> '') and FileExists(FStateFile) then
  begin
    LObject := ReadObject(FStateFile);
    try
      if not FromBase64URL(TextOf(LObject, 'secret'), FSecret) or (Length(FSecret) < 32) then
        raise EMCPSignInError.CreateFmt('The file %s is damaged', [FStateFile]);
      LItems := LObject.GetValue('sessions');
      if LItems is TJSONArray then
        for LValue in TJSONArray(LItems) do
          if LValue is TJSONObject then
          begin
            LItem := TJSONObject(LValue);
            LSession := TSession.Create;
            LSession.Id := TextOf(LItem, 'id');
            LSession.Client := TextOf(LItem, 'client');
            LSession.User := TextOf(LItem, 'user');
            LSession.Stamp := TextOf(LItem, 'stamp');
            LSession.AccessHash := TextOf(LItem, 'access');
            LSession.AccessEnd := NumberOf(LItem, 'accessEnd');
            LSession.RefreshHash := TextOf(LItem, 'refresh');
            LSession.RefreshEnd := NumberOf(LItem, 'refreshEnd');
            FSessions.AddOrSetValue(LSession.Id, LSession);
          end;
    finally
      LObject.Free;
    end;
    RemoveOld;
  end;
  if FSecret = nil then
  begin
    FSecret := RandomBytes(32);
    Save; // finds out as well whether that can be done
  end;
end;

// Under FLock
procedure TMCPPasswordSignIn.Save;
var
  LObject: TJSONObject;
  LItems: TJSONArray;
  LSession: TSession;
begin
  if FStateFile = '' then
    Exit;
  LObject := TJSONObject.Create;
  try
    LObject.AddPair('secret', Base64URL(FSecret));
    LItems := TJSONArray.Create;
    LObject.AddPair('sessions', LItems);
    for LSession in FSessions.Values do
      if LSession.RefreshHash <> '' then
        LItems.Add(TJSONObject.Create
          .AddPair('id', LSession.Id)
          .AddPair('client', LSession.Client)
          .AddPair('user', LSession.User)
          .AddPair('stamp', LSession.Stamp)
          .AddPair('access', LSession.AccessHash)
          .AddPair('accessEnd', TJSONNumber.Create(LSession.AccessEnd))
          .AddPair('refresh', LSession.RefreshHash)
          .AddPair('refreshEnd', TJSONNumber.Create(LSession.RefreshEnd)));
    WriteFile(FStateFile, LObject.ToJSON);
  finally
    LObject.Free;
  end;
end;

// Under FLock
procedure TMCPPasswordSignIn.RemoveOld;
var
  LSession: TSession;
  LNow: Int64;
begin
  LNow := UnixNow;
  for LSession in FSessions.Values.ToArray do
    if (LSession.CodeEnd < LNow) and (LSession.AccessEnd < LNow) and (LSession.RefreshEnd < LNow) then
      FSessions.Remove(LSession.Id);
end;

procedure TMCPPasswordSignIn.SignOut(const AUser: string);
var
  LSession: TSession;
begin
  FLock.Enter;
  try
    for LSession in FSessions.Values.ToArray do
      if SameText(LSession.User, AUser) then
        FSessions.Remove(LSession.Id);
    Save;
  finally
    FLock.Leave;
  end;
end;

// A token is the id of its session, a point, and a secret. Whoever knows the
// id has had a token of the session. Under FLock; nil when there is none.
function TMCPPasswordSignIn.FindSession(const AToken: string; out ASecretHash: string): TSession;
var
  LAt: Integer;
begin
  Result := nil;
  ASecretHash := '';
  LAt := AToken.IndexOf('.');
  if (LAt <= 0) or (AToken.Length > 200) or not FSessions.TryGetValue(AToken.Substring(0, LAt), Result) then
    Exit(nil);
  ASecretHash := HashOf(AToken.Substring(LAt + 1));
  // The user may have gone, or have another password
  if (Result.Stamp = '') or (FUsers.Stamp(Result.User) <> Result.Stamp) then
  begin
    FSessions.Remove(Result.Id);
    Save;
    Result := nil;
  end;
end;

function TMCPPasswordSignIn.CheckToken(const AToken: string; out AUser: string): TMCPTokenResult;
var
  LSession: TSession;
  LHash: string;
begin
  Result := tokenWrong;
  AUser := '';
  FLock.Enter;
  try
    LSession := FindSession(AToken, LHash);
    if Assigned(LSession) and (LSession.AccessHash <> '') and SameText256(LSession.AccessHash, LHash) and
      (LSession.AccessEnd > UnixNow) then
    begin
      AUser := LSession.User;
      Result := tokenGood;
    end;
  finally
    FLock.Leave;
  end;
end;

{ --- Passwords --- }

// Who asks. A web server in front of us says for whom; only the last entry is
// from it, and the rest may be made up.
function AddressOf(ARequest: TIdHTTPRequestInfo): string;
var
  LGiven: string;
begin
  Result := ARequest.RemoteIP;
  if not IsLocalHost(Result) then
    Exit;
  LGiven := ARequest.RawHeaders.Values['X-Forwarded-For'];
  LGiven := Short(LGiven.Substring(LGiven.LastIndexOf(',') + 1));
  if (LGiven <> '') and (LGiven.Length <= 45) then
    Result := LGiven;
end;

// Under FPasswordLock
function TMCPPasswordSignIn.DoCheckPassword(const AName, APassword, AAddress: string; out AUser: string; var AProblem: string): Boolean;
var
  LKeys: array[0..1] of string;
  LFailures: array[0..1] of TFailures;
  LOld: string;
  I, LFree: Integer;
begin
  LKeys[0] := AName.Trim.ToLower;
  LKeys[1] := LKeys[0] + #10 + AAddress;
  for I := 0 to 1 do
  begin
    if not FFailures.TryGetValue(LKeys[I], LFailures[I]) then
      LFailures[I] := Default(TFailures);
    if LFailures[I].WaitUntil > UnixNow then
    begin
      // Whether this password is right is not said
      AProblem := 'There were too many wrong passwords. Please wait a few minutes.';
      Exit(False);
    end;
  end;
  Result := FUsers.Check(AName, APassword, AUser);
  if Result then
  begin
    for I := 0 to 1 do
      FFailures.Remove(LKeys[I]);
    Exit;
  end;

  Log(Format('A wrong name or password for "%s" from %s', [Short(AName), AAddress]));
  if FFailures.Count > 10000 then
    for LOld in FFailures.Keys.ToArray do
      if FFailures[LOld].WaitUntil <= UnixNow then // those that wait go on waiting
        FFailures.Remove(LOld);
  for I := 0 to 1 do
  begin
    LFree := FREE_TRIES_ALL;
    if I = 1 then
      LFree := FREE_TRIES;
    Inc(LFailures[I].Count);
    if LFailures[I].Count >= LFree then // half a minute, then a minute... to 16
      LFailures[I].WaitUntil := UnixNow + 30 * (1 shl Min(LFailures[I].Count - LFree, 5));
    FFailures.AddOrSetValue(LKeys[I], LFailures[I]);
  end;
end;

function TMCPPasswordSignIn.CheckPassword(const AName, APassword, AAddress: string; out AUser, AProblem: string): Boolean;
var
  LCount: Integer;
begin
  AUser := '';
  AProblem := 'The name or the password is not right.';
  if (AName.Trim = '') or (AName.Length > MAX_NAME) or (APassword = '') or (APassword.Length > MAX_PASSWORD) then
    Exit(False);
  // Each takes the processor a while. Nobody may have all of it, nor all the
  // connections.
  TMonitor.Enter(FAsking);
  try
    if not FAsking.TryGetValue(AAddress, LCount) then
      LCount := 0;
    if (LCount >= 2) or (FWaiting >= MAX_WAITING) then
    begin
      AProblem := 'The server is busy. Please try again.';
      Exit(False);
    end;
    FAsking.AddOrSetValue(AAddress, LCount + 1);
    Inc(FWaiting);
  finally
    TMonitor.Exit(FAsking);
  end;
  try
    FPasswordLock.Enter;
    try
      Result := DoCheckPassword(AName, APassword, AAddress, AUser, AProblem);
    finally
      FPasswordLock.Leave;
    end;
  finally
    TMonitor.Enter(FAsking);
    try
      Dec(FWaiting);
      LCount := FAsking[AAddress] - 1;
      if LCount = 0 then
        FAsking.Remove(AAddress)
      else
        FAsking[AAddress] := LCount;
    finally
      TMonitor.Exit(FAsking);
    end;
  end;
end;

{ --- Programs --- }

function TMCPPasswordSignIn.SignatureOf(const AText: string): string;
begin
  Result := Base64URL(THashSHA2.GetHMACAsBytes(TEncoding.UTF8.GetBytes(AText), FSecret));
end;

// False when it is not valid. Of a registration, or what a program has at its
// own address.
function ReadDescription(AObject: TJSONObject; out AProgram: TMCPProgram): Boolean;
var
  LURL: string;
begin
  AProgram := Default(TMCPProgram);
  AProgram.Name := Short(TextOf(AObject, 'client_name'));
  if AProgram.Name.Length > MAX_NAME then
    AProgram.Name := AProgram.Name.Substring(0, MAX_NAME);
  AProgram.RedirectURIs := StringsOf(AObject, 'redirect_uris');
  Result := (Length(AProgram.RedirectURIs) > 0) and (Length(AProgram.RedirectURIs) <= MAX_REDIRECTS);
  for LURL in AProgram.RedirectURIs do
    Result := Result and IsGoodRedirect(LURL);
end;

// The id of a program that registers is its description, signed by us. So
// nothing has to be kept, however many register.
function TMCPPasswordSignIn.FindProgram(const AId: string; out AProgram: TMCPProgram): Boolean;
var
  LParts: TArray<string>;
  LBytes: TBytes;
  LValue: TJSONValue;
begin
  AProgram := Default(TMCPProgram);
  if AId.StartsWith('https://', True) then
  begin
    Result := FProgramsFromWeb and ReadProgram(AId, AProgram);
    AProgram.Id := AId;
    Exit;
  end;
  LParts := AId.Split(['.']);
  if (Length(LParts) <> 2) or not SameText256(SignatureOf(LParts[0]), LParts[1]) or not FromBase64URL(LParts[0], LBytes) then
    Exit(False);
  LValue := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString(LBytes));
  try
    Result := (LValue is TJSONObject) and ReadDescription(TJSONObject(LValue), AProgram);
    AProgram.Id := AId;
  finally
    LValue.Free;
  end;
end;

procedure TMCPPasswordSignIn.RegisterProgram(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LValue: TJSONValue;
  LProgram: TMCPProgram;
  LAnswer, LKept: TJSONObject;
  LURLs: TJSONArray;
  LURL, LText: string;
begin
  LValue := nil;
  if IsOfType(ARequest, 'application/json') then
    LValue := TJSONObject.ParseJSONValue(BodyOf(ARequest));
  try
    if not (LValue is TJSONObject) then
    begin
      ReplyProblem(AReply, 'invalid_client_metadata', 'A JSON object is expected');
      Exit;
    end;
    if not ReadDescription(TJSONObject(LValue), LProgram) then
    begin
      ReplyProblem(AReply, 'invalid_redirect_uri', 'redirect_uris needs 1 to 10 addresses, with https or on this computer');
      Exit;
    end;
  finally
    LValue.Free;
  end;

  LKept := TJSONObject.Create;
  LAnswer := TJSONObject.Create;
  try
    LURLs := TJSONArray.Create;
    LKept.AddPair('client_name', LProgram.Name);
    LKept.AddPair('redirect_uris', LURLs);
    for LURL in LProgram.RedirectURIs do
      LURLs.Add(LURL);
    LText := Base64URL(TEncoding.UTF8.GetBytes(LKept.ToJSON));
    if LText.Length > 4000 then // it has to fit in an address
    begin
      ReplyProblem(AReply, 'invalid_client_metadata', 'The description is too long');
      Exit;
    end;
    LAnswer.AddPair('client_id', LText + '.' + SignatureOf(LText));
    LAnswer.AddPair('client_id_issued_at', TJSONNumber.Create(UnixNow));
    LAnswer.AddPair('client_name', LProgram.Name);
    LAnswer.AddPair('redirect_uris', LURLs.Clone as TJSONArray);
    LAnswer.AddPair('grant_types', TJSONArray.Create.Add('authorization_code').Add('refresh_token'));
    LAnswer.AddPair('response_types', TJSONArray.Create.Add('code'));
    LAnswer.AddPair('token_endpoint_auth_method', 'none');
    LAnswer.AddPair('scope', THE_SCOPE);
    ReplyJSON(AReply, 201, LAnswer);
  finally
    LKept.Free;
    LAnswer.Free;
  end;
end;

function TMCPPasswordSignIn.FetchProgram(const AURL: string): string;
begin
  Result := FetchText(AURL, MAX_PROGRAM_BYTES);
end;

// A stranger has given the address. It has to be that of a public site with
// a certificate, and nobody but us sees what is there.
function IsPublicAddress(const AURL: string): Boolean;
var
  LURI: TURI;
  LChar: Char;
  LHasLetter: Boolean;
  LLast: string;
begin
  if (AURL.Length > 500) or AURL.Contains('?') or not IsGoodRedirect(AURL) then
    Exit(False);
  LURI := TURI.Create(AURL);
  LLast := LURI.Host.Substring(LURI.Host.LastIndexOf('.') + 1).ToLower;
  LHasLetter := False;
  for LChar in LLast do
    LHasLetter := LHasLetter or CharInSet(LChar, ['a'..'z']);
  Result := SameText(LURI.Scheme, 'https') and (LURI.Port = 443) and (LURI.Path.Length > 1) and
    LURI.Host.Contains('.') and not LURI.Host.Contains(':') and LHasLetter and
    (LLast <> 'localhost') and (LLast <> 'local') and (LLast <> 'internal') and (LLast <> 'lan');
end;

function TMCPPasswordSignIn.ReadProgram(const AURL: string; out AProgram: TMCPProgram): Boolean;
var
  LKnown: TKnownProgram;
  LText: string;
  LValue: TJSONValue;
begin
  AProgram := Default(TMCPProgram);
  if not IsPublicAddress(AURL) then
    Exit(False);
  FProgramLock.Enter;
  try
    if FPrograms.TryGetValue(AURL, LKnown) and (LKnown.KnownUntil > UnixNow) then
    begin
      AProgram := LKnown.Client;
      Exit(LKnown.Found);
    end;
  finally
    FProgramLock.Leave;
  end;

  LKnown := Default(TKnownProgram);
  if TInterlocked.Increment(FFetching) > MAX_WAITING then
  begin
    TInterlocked.Decrement(FFetching);
    Exit(False);
  end;
  try
    try
      LText := FetchProgram(AURL);
      LValue := TJSONObject.ParseJSONValue(LText);
      try
        LKnown.Found := (LValue is TJSONObject) and (TextOf(TJSONObject(LValue), 'client_id') = AURL) and
          (TextOf(TJSONObject(LValue), 'client_name') <> '') and ReadDescription(TJSONObject(LValue), LKnown.Client);
      finally
        LValue.Free;
      end;
    except
      on E: Exception do
        Log(Format('The description of a program at %s could not be read: %s', [Short(AURL), Short(E.Message)]));
    end;
  finally
    TInterlocked.Decrement(FFetching);
  end;
  LKnown.Client.Site := TURI.Create(AURL).Host;
  LKnown.KnownUntil := UnixNow + IfThen(LKnown.Found, 600, 30);
  FProgramLock.Enter;
  try
    if FPrograms.Count > 200 then
      FPrograms.Clear;
    FPrograms.AddOrSetValue(AURL, LKnown);
  finally
    FProgramLock.Leave;
  end;
  AProgram := LKnown.Client;
  Result := LKnown.Found;
end;

{ --- The page --- }

function TMCPPasswordSignIn.HasPage(const APath: string): Boolean;
begin
  Result := inherited HasPage(APath) or (APath = SERVER_PAGE) or (APath = AUTHORIZE_PAGE) or (APath = TOKEN_PAGE) or
    (APath = REGISTER_PAGE);
end;

procedure TMCPPasswordSignIn.ShowPage(AReply: TIdHTTPResponseInfo; AStatus: Integer; const AHeading, ABody: string);
const
  STYLE = ':root{color-scheme:light dark}body{font:16px/1.5 system-ui,sans-serif;max-width:24rem;margin:3rem auto;padding:0 1rem}' +
    'h1{font-size:1.4rem}label{display:block;margin:1rem 0}input{display:block;box-sizing:border-box;width:100%;font:inherit;' +
    'padding:.5rem;margin-top:.25rem}button{font:inherit;padding:.5rem 1.2rem;margin:.5rem .5rem 0 0}' +
    '.problem{border-left:4px solid #c00;padding-left:.75rem}.where{overflow-wrap:anywhere}';
begin
  AReply.ResponseNo := AStatus;
  AReply.ContentType := 'text/html';
  AReply.CharSet := 'utf-8';
  AReply.CacheControl := 'no-store';
  // No scripts, nothing from elsewhere, and not inside a page of somebody else
  AReply.CustomHeaders.Values['Content-Security-Policy'] :=
    'default-src ''none''; style-src ''unsafe-inline''; base-uri ''none''; frame-ancestors ''none''';
  AReply.CustomHeaders.Values['X-Frame-Options'] := 'DENY';
  AReply.CustomHeaders.Values['Referrer-Policy'] := 'same-origin';
  AReply.ContentText := '<!DOCTYPE html><html lang="en"><head><meta charset="utf-8">' +
    '<meta name="viewport" content="width=device-width,initial-scale=1"><title>' + Html(AHeading) + '</title><style>' +
    STYLE + '</style></head><body><main><h1>' + Html(AHeading) + '</h1>' + ABody + '</main></body></html>';
end;

procedure TMCPPasswordSignIn.ShowForm(AReply: TIdHTTPResponseInfo; const AWish: TWish; const AQuery, AName, AProblem: string);
var
  LName, LBody, LHost: string;
begin
  LName := AWish.Client.Name;
  if LName = '' then
    LName := 'without a name';
  LHost := TURI.Create(AWish.Redirect).Host;
  LBody := '';
  if AProblem <> '' then
    LBody := '<p class="problem" role="alert">' + Html(AProblem) + '</p>';
  LBody := LBody + '<p class="where">The program <strong>' + Html(LName) + '</strong> wants to use ' + Html(Resource) +
    ' as you.</p><p class="where">';
  if IsLocalHost(LHost) then
    LBody := LBody + 'It says that it runs on this computer (' + Html(LHost) +
      '). Any program can give itself this name, so only go on if you have just started it yourself.'
  else
    LBody := LBody + 'After this you go to <strong>' + Html(LHost) + '</strong>. Only go on if you know this site.';
  if AWish.Client.Site <> '' then
    LBody := LBody + ' The program is described by ' + Html(AWish.Client.Site) + '.';
  LBody := LBody + '</p><form method="post" action="' + AUTHORIZE_PAGE + '">' +
    '<input type="hidden" name="request" value="' + Html(AQuery) + '">' +
    '<label>Name<input name="name" autocomplete="username" autocapitalize="none" spellcheck="false" maxlength="100" value="' +
    Html(AName) + '" autofocus></label>' +
    '<label>Password<input name="password" type="password" autocomplete="current-password"></label>' +
    '<button name="action" value="allow">Sign in and allow</button><button name="action" value="cancel">Cancel</button></form>';
  ShowPage(AReply, 200, 'Sign in to ' + Title, LBody);
end;

// What is wrong goes to the program. But anybody can register a site, and use
// our address to lead somebody there: then the user has to choose to go.
procedure TMCPPasswordSignIn.SendError(AReply: TIdHTTPResponseInfo; const AWish: TWish; const ACode, AText: string);
var
  LURL: string;
begin
  SendBack(AReply, AWish, ['error', ACode, 'error_description', AText]);
  if IsLocalHost(TURI.Create(AWish.Redirect).Host) then
    Exit;
  LURL := AReply.Location;
  AReply.Location := '';
  ShowPage(AReply, 400, 'This request is not valid', '<p>' + Html(AText) + '.</p><p class="where"><a href="' + Html(LURL) +
    '">Back to ' + Html(TURI.Create(AWish.Redirect).Host) + '</a></p>');
end;

procedure TMCPPasswordSignIn.SendBack(AReply: TIdHTTPResponseInfo; const AWish: TWish; const AFields: TArray<string>);
var
  LURL: string;
begin
  LURL := AWish.Redirect;
  if LURL.Contains('?') then
    LURL := LURL + '&'
  else
    LURL := LURL + '?';
  LURL := LURL + FormOf(AFields + ['state', AWish.State, 'iss', Issuer]);
  ShowPage(AReply, 303, 'Signed in', '<p>You can close this page.</p>');
  AReply.Location := LURL;
end;

// Reads what a program asks for in the address. False when that has been
// answered already. As long as it is not sure where to send the browser, the
// user gets to see the problem, and nobody else.
function TMCPPasswordSignIn.ReadWish(AReply: TIdHTTPResponseInfo; const AQuery: string; out AWish: TWish): Boolean;
var
  LFields: TStringList;
  LURL, LAsked: string;
  LKnown, LGood: Boolean;
begin
  Result := False;
  AWish := Default(TWish);
  LFields := TStringList.Create;
  try
    LGood := (AQuery.Length < 16000) and ReadFields(AQuery, LFields);
    if not LGood or not FindProgram(LFields.Values['client_id'], AWish.Client) then
    begin
      ShowPage(AReply, 400, 'This program is not known here', '<p>It may have registered a long time ago. ' +
        'Remove the connection to this server in the program, add it again, and then sign in.</p>');
      Exit;
    end;
    AWish.Redirect := LFields.Values['redirect_uri'];
    LKnown := False;
    for LURL in AWish.Client.RedirectURIs do
      LKnown := LKnown or SameRedirect(AWish.Redirect, LURL);
    if not LKnown then
    begin
      ShowPage(AReply, 400, 'This request is not safe',
        '<p>It would send you to an address that the program has not registered. Do not go on.</p>');
      Exit;
    end;

    AWish.State := LFields.Values['state'];
    AWish.Challenge := LFields.Values['code_challenge'];
    LAsked := LFields.Values['resource'].TrimRight(['/']);
    if LFields.Values['response_type'] <> 'code' then
      SendError(AReply, AWish, 'unsupported_response_type', 'Only code is supported')
    else if (LFields.Values['code_challenge_method'] <> 'S256') or (AWish.Challenge.Length <> 43) then
      SendError(AReply, AWish, 'invalid_request', 'PKCE with S256 is required')
    // Older clients do not say for which server they want it
    else if (LAsked <> '') and not SameText(LAsked, Resource.TrimRight(['/'])) then
      SendError(AReply, AWish, 'invalid_target', 'This sign-in is for ' + Resource)
    else
      Result := True;
  finally
    LFields.Free;
  end;
end;

procedure TMCPPasswordSignIn.Authorize(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LWish: TWish;
  LFields: TStringList;
  LQuery, LUser, LProblem, LSecret, LStamp: string;
  LSession, LOther, LOldest: TSession;
  LCount: Integer;
begin
  if ARequest.Command <> 'POST' then
  begin
    if ReadWish(AReply, ARequest.QueryParams, LWish) then
      ShowForm(AReply, LWish, ARequest.QueryParams, '', '');
    Exit;
  end;

  LFields := TStringList.Create;
  try
    if not IsOfType(ARequest, 'application/x-www-form-urlencoded') or not ReadFields(ARequest.FormParams, LFields) then
    begin
      ShowPage(AReply, 400, 'This request is not valid', '');
      Exit;
    end;
    // Checked again, as the page may have been changed
    LQuery := LFields.Values['request'];
    if not ReadWish(AReply, LQuery, LWish) then
      Exit;
    if LFields.Values['action'] = 'cancel' then
    begin
      SendBack(AReply, LWish, ['error', 'access_denied']);
      Exit;
    end;
    // Before, as the password may change while it is checked
    LStamp := FUsers.Stamp(LFields.Values['name']);
    if not CheckPassword(LFields.Values['name'], LFields.Values['password'], AddressOf(ARequest), LUser, LProblem) then
    begin
      ShowForm(AReply, LWish, LQuery, LFields.Values['name'], LProblem);
      Exit;
    end;
  finally
    LFields.Free;
  end;

  LSecret := Base64URL(RandomBytes(32));
  LSession := TSession.Create;
  LSession.Id := Base64URL(RandomBytes(16));
  LSession.Client := HashOf(LWish.Client.Id);
  LSession.User := LUser;
  LSession.Stamp := LStamp;
  LSession.CodeHash := HashOf(LSecret);
  LSession.CodeEnd := UnixNow + CODE_SECONDS;
  LSession.Challenge := LWish.Challenge;
  LSession.Redirect := LWish.Redirect;
  LSecret := LSession.Id + '.' + LSecret;
  FLock.Enter;
  try
    RemoveOld;
    LCount := 0;
    LOldest := nil;
    for LOther in FSessions.Values do
      if LOther.User = LUser then
      begin
        Inc(LCount);
        if not Assigned(LOldest) or (Max(LOther.RefreshEnd, LOther.CodeEnd) < Max(LOldest.RefreshEnd, LOldest.CodeEnd)) then
          LOldest := LOther;
      end;
    if LCount >= MAX_SESSIONS then
      FSessions.Remove(LOldest.Id);
    FSessions.Add(LSession.Id, LSession);
  finally
    FLock.Leave;
  end;
  Log(Format('%s signed in from %s, for the program "%s"', [LUser, AddressOf(ARequest), LWish.Client.Name]));
  SendBack(AReply, LWish, ['code', LSecret]);
end;

{ --- Tokens --- }

// Takes the place of those it had, and saves that. Returns the answer. Under
// FLock.
function TMCPPasswordSignIn.NewTokens(ASession: TSession): string;
var
  LAccess, LRefresh, LOldAccess, LOldRefresh: string;
  LOldAccessEnd, LOldRefreshEnd: Int64;
  LObject: TJSONObject;
begin
  LOldAccess := ASession.AccessHash;
  LOldAccessEnd := ASession.AccessEnd;
  LOldRefresh := ASession.RefreshHash;
  LOldRefreshEnd := ASession.RefreshEnd;
  LAccess := Base64URL(RandomBytes(32));
  LRefresh := Base64URL(RandomBytes(32));
  ASession.AccessHash := HashOf(LAccess);
  ASession.AccessEnd := UnixNow + Int64(FAccessMinutes) * 60;
  ASession.RefreshHash := HashOf(LRefresh);
  ASession.RefreshEnd := UnixNow + Int64(FRefreshDays) * 24 * 3600;
  try
    Save;
  except
    // The program does not get the new ones, so it will try the old ones again
    ASession.AccessHash := LOldAccess;
    ASession.AccessEnd := LOldAccessEnd;
    ASession.RefreshHash := LOldRefresh;
    ASession.RefreshEnd := LOldRefreshEnd;
    raise;
  end;
  ASession.CodeUsed := True;
  LObject := TJSONObject.Create;
  try
    LObject.AddPair('access_token', ASession.Id + '.' + LAccess);
    LObject.AddPair('token_type', 'Bearer');
    LObject.AddPair('expires_in', TJSONNumber.Create(FAccessMinutes * 60));
    LObject.AddPair('refresh_token', ASession.Id + '.' + LRefresh);
    LObject.AddPair('scope', THE_SCOPE);
    Result := LObject.ToJSON;
  finally
    LObject.Free;
  end;
end;

procedure TMCPPasswordSignIn.GiveToken(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LFields: TStringList;
  LProgram: TMCPProgram;
  LSession: TSession;
  LType, LId, LClient, LHash, LAnswer, LAsked: string;
  LGood: Boolean;
begin
  LFields := TStringList.Create;
  try
    if not IsOfType(ARequest, 'application/x-www-form-urlencoded') or not ReadFields(ARequest.FormParams, LFields) then
    begin
      ReplyProblem(AReply, 'invalid_request', 'A form is expected, with each field once');
      Exit;
    end;
    LType := LFields.Values['grant_type'];
    if (LType <> 'authorization_code') and (LType <> 'refresh_token') then
    begin
      ReplyProblem(AReply, 'unsupported_grant_type', 'Only authorization_code and refresh_token are supported');
      Exit;
    end;
    // One that is described on the web need not be read again: that the session
    // is for it says enough
    LId := LFields.Values['client_id'];
    if not LId.StartsWith('https://', True) and not FindProgram(LId, LProgram) then
    begin
      ReplyProblem(AReply, 'invalid_client', 'This program is not known here', 401);
      Exit;
    end;
    LAsked := LFields.Values['resource'].TrimRight(['/']);
    if (LAsked <> '') and not SameText(LAsked, Resource.TrimRight(['/'])) then
    begin
      ReplyProblem(AReply, 'invalid_target', 'Tokens of this server are for ' + Resource);
      Exit;
    end;

    LClient := HashOf(LId);
    LAnswer := '';
    FLock.Enter;
    try
      if LType = 'authorization_code' then
      begin
        LSession := FindSession(LFields.Values['code'], LHash);
        if Assigned(LSession) and (LSession.CodeHash <> '') and SameText256(LSession.CodeHash, LHash) then
        begin
          LGood := not LSession.CodeUsed and (LSession.CodeEnd > UnixNow) and (LSession.Client = LClient) and
            ((LFields.Values['redirect_uri'] = '') or (LSession.Redirect = LFields.Values['redirect_uri'])) and
            SameText256(LSession.Challenge, HashOf(LFields.Values['code_verifier']));
          if LGood then
            LAnswer := NewTokens(LSession)
          else
          begin
            // Somebody else has it. That ends what it has given as well.
            Log(Format('A code of %s was used wrongly; the program has to sign in again', [LSession.User]));
            FSessions.Remove(LSession.Id);
            Save;
          end;
        end;
      end
      else
      begin
        LSession := FindSession(LFields.Values['refresh_token'], LHash);
        if Assigned(LSession) and (LSession.Client = LClient) and (LSession.RefreshHash <> '') then
        begin
          if not SameText256(LSession.RefreshHash, LHash) then
          begin
            // One that was replaced. Who of the two has stolen it is not known.
            Log(Format('An old token of %s was used again; the program has to sign in again', [LSession.User]));
            FSessions.Remove(LSession.Id);
            Save;
          end
          else if LSession.RefreshEnd > UnixNow then
            LAnswer := NewTokens(LSession);
        end;
      end;
    finally
      FLock.Leave;
    end;
  finally
    LFields.Free;
  end;

  if LAnswer = '' then
  begin
    ReplyProblem(AReply, 'invalid_grant', 'It is not valid any more. Please sign in again.');
    Exit;
  end;
  AReply.CacheControl := 'no-store';
  AReply.ContentType := 'application/json';
  AReply.CharSet := 'utf-8';
  AReply.ContentText := LAnswer;
end;

procedure TMCPPasswordSignIn.Describe(AReply: TIdHTTPResponseInfo);
var
  LObject: TJSONObject;
begin
  LObject := TJSONObject.Create;
  try
    LObject.AddPair('issuer', Issuer);
    LObject.AddPair('authorization_endpoint', Origin + AUTHORIZE_PAGE);
    LObject.AddPair('token_endpoint', Origin + TOKEN_PAGE);
    LObject.AddPair('registration_endpoint', Origin + REGISTER_PAGE);
    LObject.AddPair('scopes_supported', TJSONArray.Create.Add(THE_SCOPE));
    LObject.AddPair('response_types_supported', TJSONArray.Create.Add('code'));
    LObject.AddPair('response_modes_supported', TJSONArray.Create.Add('query'));
    LObject.AddPair('grant_types_supported', TJSONArray.Create.Add('authorization_code').Add('refresh_token'));
    LObject.AddPair('token_endpoint_auth_methods_supported', TJSONArray.Create.Add('none'));
    LObject.AddPair('code_challenge_methods_supported', TJSONArray.Create.Add('S256'));
    LObject.AddPair('authorization_response_iss_parameter_supported', TJSONBool.Create(True));
    LObject.AddPair('client_id_metadata_document_supported', TJSONBool.Create(FProgramsFromWeb));
    ReplyJSON(AReply, 200, LObject);
  finally
    LObject.Free;
  end;
end;

procedure TMCPPasswordSignIn.DoHandle(ARequest: TIdHTTPRequestInfo; AReply: TIdHTTPResponseInfo);
var
  LPosts: Boolean;
begin
  LPosts := ARequest.Command = 'POST';
  if (ARequest.Document = TOKEN_PAGE) or (ARequest.Document = REGISTER_PAGE) then
  begin
    if not LPosts then
    begin
      AReply.CustomHeaders.Values['Allow'] := 'POST';
      ReplyProblem(AReply, 'invalid_request', 'Only POST can be used here', 405);
    end
    else if ARequest.Document = TOKEN_PAGE then
      GiveToken(ARequest, AReply)
    else
      RegisterProgram(ARequest, AReply);
  end
  else if ARequest.Document = AUTHORIZE_PAGE then
    Authorize(ARequest, AReply)
  else if ARequest.Document = SERVER_PAGE then
    Describe(AReply)
  else
    inherited;
end;

end.
