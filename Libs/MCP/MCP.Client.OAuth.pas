unit MCP.Client.OAuth;

// Signing in to an MCP server through the browser (OAuth 2.1), as the revision
// 2026-07-28 describes it. TMCPHttpTransport uses this; see its SignIn.
//
// The server says where to sign in. The user does that in the browser, which
// then goes to an address on this computer, where the program waits for it. The
// program never gets to see a password: it gets a token that is for this server
// only, and renews it by itself for as long as the server allows.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Net.URLClient,
  System.Net.HttpClient,
  uAIRequest,
  MCP.Client;

type
  // Parts of a WWW-Authenticate header with the scheme Bearer
  TMCPChallenge = record
    ErrorCode: string;
    Scope: string;
    ResourceMetadata: string;
    class function Parse(const AHeader: string): TMCPChallenge; static;
  end;

  // For one server. May be used from several threads at once.
  TMCPSignIn = class
  private type
    // What is kept until the next time. All of it belongs to one
    // authorization server and may not be used with another.
    TState = record
      Issuer: string;
      TokenEndpoint: string;
      Resource: string;
      ClientId, ClientSecret, ClientMethod: string;
      RedirectURI: string; // that a client was registered with
      Scope: string; // asked for so far
      AccessToken, RefreshToken: string;
      ExpiresAt: TDateTime; // UTC; 0 when the server did not say
      function ToJSON: string;
      procedure FromJSON(const AText: string);
    end;

    TMetadata = record
      Issuer, AuthorizationEndpoint, TokenEndpoint, RegistrationEndpoint: string;
      Methods: TArray<string>; // of a client to identify itself
      SendsIssuer, TakesClientURL, OffersOffline: Boolean;
    end;
  private
    FServerURL: string;
    FLock: TCriticalSection;     // for the fields below, never for long
    FWorkLock: TCriticalSection; // one sign-in or renewal at a time
    FState: TState;
    FChallenge: TMCPChallenge;
    FRefusedToken: string; // that the challenge was about
    FGaveUp: Boolean;
    FRunner: TRequestRunner;
    FClientName, FClientId, FClientSecret, FScope: string;
    FRedirectPort: Word;
    FWaitSeconds: Integer;
    FOnSave: TProc<string>;
    FOnLog: TProc<string>;
    FOnOpenBrowser: TProc<string>;
    procedure EnterWork(const AStop: TFunc<Boolean>);
    procedure Stoppable(const AStop: TFunc<Boolean>; const AWork: TProc);
    procedure Keep(const AText: string);
    procedure SetState(const AState: TState);
    function GetState: TState;
    procedure SetSaved(const AValue: string);
    function Send(const AVerb, AURL, AType, ABody, AAuthorization: string; out AStatus: Integer): string;
    function GetObject(const AURL: string): TJSONObject;
    function Checked(const AURL, AWhat: string): string;
    procedure FindServer(const AChallenge: TMCPChallenge; out AResource, AScope: string; out AMetadata: TMetadata);
    function ReadMetadata(const AIssuer: string; out AMetadata: TMetadata): Boolean;
    procedure Register(const AMetadata: TMetadata; const ARedirectURI, AScope: string; var AState: TState);
    procedure GetToken(const AFields: TArray<string>; var AState: TState);
    procedure Refresh;
    procedure AskUser;
  public
    // ServerURL is the address of the MCP server
    constructor Create(const AServerURL: string);
    destructor Destroy; override;

    { For the transport. AStop is asked from time to time whether to give up. }
    // To send along, or '' when there is none. Renews it when its time is up.
    function Token(const AStop: TFunc<Boolean>): string;
    // The server has refused AToken. True when there is another one to try,
    // without the user.
    function Renew(const AToken: string; const AStop: TFunc<Boolean>): Boolean;
    // The server has refused AToken, and said this about it
    procedure Refused(const AToken, AHeader: string);
    // Has the user sign in, and waits for it. Raises EMCPError when nothing
    // comes of it. After that it does not ask again until AllowAsking.
    procedure Ask(const AStop: TFunc<Boolean>);
    procedure AllowAsking;

    // Forgets the tokens. The server is not told.
    procedure Forget;
    function HasToken: Boolean;

    // How the program is called where the user signs in
    property ClientName: string read FClientName write FClientName;
    // For a server that does not let programs register themselves: what it, or
    // you, have registered the program as. May also be the https address of a
    // client metadata document.
    property ClientId: string read FClientId write FClientId;
    property ClientSecret: string read FClientSecret write FClientSecret;
    // What to ask permission for, separated by spaces. Empty: what the server
    // says it needs.
    property Scope: string read FScope write FScope;
    // Of the address on this computer, http://127.0.0.1:port/callback. 0: any.
    property RedirectPort: Word read FRedirectPort write FRedirectPort;
    // How long the user has
    property WaitSeconds: Integer read FWaitSeconds write FWaitSeconds;
    // What to keep for the next time. It has secrets in it, so encrypt it. ''
    // when there is nothing. Setting Saved does not fire OnSave, which may
    // come from any thread.
    property Saved: string write SetSaved;
    property OnSave: TProc<string> read FOnSave write FOnSave;
    // May come from any thread
    property OnLog: TProc<string> read FOnLog write FOnLog;
    // Instead of the browser of the system. In the thread of Ask.
    property OnOpenBrowser: TProc<string> read FOnOpenBrowser write FOnOpenBrowser;
  end;

// True for an address on this computer
function IsLocalHost(const AHost: string): Boolean;

// The browser that the user has chosen. Windows, macOS and Linux.
procedure OpenSystemBrowser(const AURL: string);

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  Winapi.ShellAPI,
  {$ENDIF}
  {$IF defined(LINUX) or (defined(MACOS) and not defined(IOS))}
  Posix.Stdlib,
  {$ENDIF}
  {$IFDEF POSIX}
  Posix.SysSocket,
  {$ENDIF}
  System.DateUtils,
  System.Hash,
  System.Math,
  System.NetEncoding,
  System.Generics.Collections,
  System.Net.Socket;

const
  CALLBACK_PATH = '/callback';
  REQUEST_SECONDS = 30;
  // Renew a token this long before its end, in seconds
  EARLY = 60;
  MAX_HEADER = 32768;
  MAX_CONNECTIONS = 30;

  PAGE = '<!DOCTYPE html><html><head><meta charset="utf-8"><title>%0:s</title></head>' +
    '<body style="font-family:sans-serif;margin:4em auto;max-width:32em;text-align:center">' +
    '<h2>%0:s</h2><p>%1:s</p></body></html>';

type
  TListenSocket = class(TSocket)
  {$IFDEF POSIX}
  protected
    function CreateSocket: TSocketHandle; override;
  {$ENDIF}
  end;

  // Waits on this computer for the browser to come back
  TCallbackListener = class
  private type
    TVisitor = class
      Socket: TSocket;
      Text: string;
      destructor Destroy; override;
    end;
  private
    FSocket: TSocket;
    FVisitors: TObjectList<TVisitor>;
    FPort: Word;
    procedure Reply(ASocket: TSocket; const AStatus, ATitle, AText: string);
    function Take(AVisitor: TVisitor; const AState: string; const AIssuerProblem: TFunc<TStrings, string>;
      AFields: TStrings): Boolean;
  public
    // 0: any port that is free. Raises when it is taken.
    constructor Create(APort: Word);
    destructor Destroy; override;
    // Looks for visitors, for a moment. True when AFields has the answer.
    function Poll(const AState: string; const AIssuerProblem: TFunc<TStrings, string>; AFields: TStrings): Boolean;
    property Port: Word read FPort;
  end;

  // The authorization server said no. The code is one of OAuth, such as
  // invalid_grant.
  EOAuthRefused = class(EMCPError)
  public
    ErrorCode: string;
  end;

function IsLocalHost(const AHost: string): Boolean;
begin
  Result := SameText(AHost, 'localhost') or AHost.StartsWith('127.') or (AHost = '[::1]') or (AHost = '::1');
end;

{ --- Small helpers --- }

function Encoded(const AValue: string): string;
var
  LByte: Byte;
begin
  Result := '';
  for LByte in TEncoding.UTF8.GetBytes(AValue) do
    if AnsiChar(LByte) in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'] then
      Result := Result + Char(LByte)
    else
      Result := Result + '%' + IntToHex(LByte, 2);
end;

// Of a query string
function Decoded(const AValue: string): string;
var
  LBytes: TBytes;
  I, LCode: Integer;
  LText: string;
begin
  LBytes := nil;
  LText := AValue.Replace('+', ' ');
  I := 1;
  while I <= LText.Length do
  begin
    if (LText[I] = '%') and (I + 2 <= LText.Length) and TryStrToInt('$' + Copy(LText, I + 1, 2), LCode) then
    begin
      LBytes := LBytes + [Byte(LCode)];
      Inc(I, 3);
    end
    else
    begin
      LBytes := LBytes + TEncoding.UTF8.GetBytes(LText[I]);
      Inc(I);
    end;
  end;
  try
    Result := TEncoding.UTF8.GetString(LBytes);
  except
    Result := ''; // nothing that we have asked for
  end;
end;

// name, value, name, value...
function FormOf(const AFields: TArray<string>): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Length(AFields) div 2 - 1 do
    if AFields[2 * I + 1] <> '' then
    begin
      if Result <> '' then
        Result := Result + '&';
      Result := Result + AFields[2 * I] + '=' + Encoded(AFields[2 * I + 1]);
    end;
end;

function Base64URL(const ABytes: TBytes): string;
var
  LBase64: TBase64Encoding;
begin
  LBase64 := TBase64Encoding.Create(0);
  try
    Result := LBase64.EncodeBytesToString(ABytes).Replace('+', '-').Replace('/', '_').TrimRight(['=']);
  finally
    LBase64.Free;
  end;
end;

// 256 bits that nobody can guess. The system makes GUIDs at random, 122 bits
// in each.
function RandomText: string;
var
  I: Integer;
  LText: string;
begin
  LText := '';
  for I := 1 to 4 do
    LText := LText + TGUID.NewGuid.ToString;
  Result := Base64URL(THashSHA2.GetHashBytes(LText, THashSHA2.TSHA2Version.SHA256));
end;

function HasWord(const AText, AWord: string): Boolean;
begin
  Result := (' ' + AText + ' ').Contains(' ' + AWord + ' ');
end;

// The scopes of both, each once
function UnionOf(const A, B: string): string;
var
  LWord: string;
begin
  Result := '';
  for LWord in (A + ' ' + B).Split([' ']) do
    if (LWord <> '') and not HasWord(Result, LWord) then
      Result := (Result + ' ' + LWord).Trim;
end;

function StringsOf(AObject: TJSONObject; const AName: string): TArray<string>;
var
  LValue, LItem: TJSONValue;
begin
  Result := nil;
  LValue := AObject.GetValue(AName);
  if LValue is TJSONArray then
    for LItem in TJSONArray(LValue) do
      if LItem is TJSONString then
        Result := Result + [LItem.Value];
end;

function TextOf(AObject: TJSONObject; const AName: string): string;
var
  LValue: TJSONValue;
begin
  LValue := AObject.GetValue(AName);
  if LValue is TJSONString then
    Result := LValue.Value
  else
    Result := '';
end;

function IsTrue(AObject: TJSONObject; const AName: string): Boolean;
var
  LValue: TJSONValue;
begin
  LValue := AObject.GetValue(AName);
  Result := (LValue is TJSONBool) and TJSONBool(LValue).AsBoolean;
end;

function Contains(const AList: TArray<string>; const AValue: string): Boolean;
var
  LItem: string;
begin
  Result := False;
  for LItem in AList do
    Result := Result or (LItem = AValue);
end;

// For a message: on one line and not too long
function Short(const AText: string): string;
var
  I: Integer;
begin
  Result := AText.Trim;
  for I := 1 to Result.Length do
    if Result[I] < ' ' then
      Result[I] := ' ';
  if Result.Length > 300 then
    Result := Result.Substring(0, 300) + '...';
end;

// https://host:port, without a port that goes without saying
function OriginOf(const AURI: TURI): string;
begin
  Result := AURI.Scheme.ToLower + '://' + AURI.Host.ToLower;
  if not ((SameText(AURI.Scheme, 'https') and (AURI.Port = 443)) or
     (SameText(AURI.Scheme, 'http') and (AURI.Port = 80))) and (AURI.Port > 0) then
    Result := Result + ':' + AURI.Port.ToString;
end;

function PathOf(const AURI: TURI): string;
begin
  Result := AURI.Path.TrimRight(['/']);
end;

// Whether a token for AResource is one for the server at AServer: the address
// itself, or a part of the site that it is in
function Covers(const AResource, AServer: string): Boolean;
var
  LResource, LServer: TURI;
begin
  try
    LResource := TURI.Create(AResource);
    LServer := TURI.Create(AServer);
  except
    Exit(False);
  end;
  Result := (OriginOf(LResource) = OriginOf(LServer)) and
    (PathOf(LServer) + '/').StartsWith(PathOf(LResource) + '/') and
    ((LResource.Query = '') or (LResource.Query = LServer.Query));
end;

procedure OpenSystemBrowser(const AURL: string);
var
  LChar: Char;
  {$IF defined(LINUX) or (defined(MACOS) and not defined(IOS))}
  LCommand: string;
  {$ENDIF}
begin
  // It comes from the server, and goes to a shell
  if not AURL.StartsWith('https://', True) and not AURL.StartsWith('http://', True) then
    raise EMCPError.Create('The address for signing in is not a web address');
  for LChar in AURL do
    if not CharInSet(LChar, ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~', ':', '/', '?', '#', '[', ']',
      '@', '!', '$', '&', '(', ')', '*', '+', ',', ';', '=', '%']) then
      raise EMCPError.Create('The address for signing in has characters that are not allowed');
  {$IF defined(MSWINDOWS)}
  if ShellExecute(0, 'open', PChar(AURL), nil, nil, SW_SHOWNORMAL) <= 32 then
    raise EMCPError.Create('The browser could not be opened');
  {$ELSEIF defined(LINUX) or (defined(MACOS) and not defined(IOS))}
  LCommand := {$IFDEF LINUX} 'xdg-open' {$ELSE} '/usr/bin/open' {$ENDIF} + ' ''' + AURL + ''' >/dev/null 2>&1';
  {$IFDEF LINUX}
  // It may stay until the browser is closed
  LCommand := 'command -v xdg-open >/dev/null 2>&1 && (' + LCommand + ' &)';
  {$ENDIF}
  if _system(MarshaledAString(UTF8String(LCommand))) <> 0 then
    raise EMCPError.Create('The browser could not be opened');
  {$ELSE}
  raise EMCPError.Create('This platform needs OnOpenBrowser to open a browser');
  {$ENDIF}
end;

{ TMCPChallenge }

// Bearer name="value", name=value, and perhaps other schemes before or after it
class function TMCPChallenge.Parse(const AHeader: string): TMCPChallenge;
var
  I: Integer;
  LName, LValue: string;
  LIsBearer: Boolean;

  function Word: string;
  var
    LStart: Integer;
  begin
    LStart := I;
    while (I <= AHeader.Length) and not CharInSet(AHeader[I], [' ', #9, ',', '=', '"']) do
      Inc(I);
    Result := Copy(AHeader, LStart, I - LStart);
  end;

  procedure SkipSpaces;
  begin
    while (I <= AHeader.Length) and CharInSet(AHeader[I], [' ', #9]) do
      Inc(I);
  end;

  procedure Put(var AField: string);
  begin
    if LIsBearer and (AField = '') then
      AField := LValue;
  end;

begin
  Result := Default(TMCPChallenge);
  LIsBearer := False;
  I := 1;
  while I <= AHeader.Length do
  begin
    LName := Word;
    if LName = '' then
    begin
      Inc(I);
      Continue;
    end;
    SkipSpaces;
    if (I > AHeader.Length) or (AHeader[I] <> '=') then
    begin
      LIsBearer := SameText(LName, 'Bearer');
      Continue;
    end;
    Inc(I);
    SkipSpaces;
    LValue := '';
    if (I <= AHeader.Length) and (AHeader[I] = '"') then
    begin
      Inc(I);
      while (I <= AHeader.Length) and (AHeader[I] <> '"') do
      begin
        if (AHeader[I] = '\') and (I < AHeader.Length) then
          Inc(I);
        LValue := LValue + AHeader[I];
        Inc(I);
      end;
      Inc(I);
    end
    else
      LValue := Word;
    if SameText(LName, 'error') then
      Put(Result.ErrorCode)
    else if SameText(LName, 'scope') then
      Put(Result.Scope)
    else if SameText(LName, 'resource_metadata') then
      Put(Result.ResourceMetadata);
  end;
end;

{ TListenSocket }

{$IFDEF POSIX}
// Otherwise a port stays taken for a minute after a sign-in. Windows does not
// do that, and there the same option would let other programs in.
function TListenSocket.CreateSocket: TSocketHandle;
var
  LOn: Integer;
begin
  Result := inherited;
  LOn := 1;
  setsockopt(Result, SOL_SOCKET, SO_REUSEADDR, LOn, SizeOf(LOn));
end;
{$ENDIF}

{ TCallbackListener.TVisitor }

destructor TCallbackListener.TVisitor.Destroy;
begin
  try
    Socket.Close;
  except
    on ESocketError do
      Socket.Close(True); // the browser was first
  end;
  Socket.Free;
  inherited;
end;

{ TCallbackListener }

constructor TCallbackListener.Create(APort: Word);
begin
  inherited Create;
  FVisitors := TObjectList<TVisitor>.Create;
  FSocket := TListenSocket.Create(TSocketType.TCP);
  // Not for other computers to reach
  FSocket.Listen('127.0.0.1', '', APort);
  FPort := FSocket.LocalEndpoint.Port;
end;

destructor TCallbackListener.Destroy;
begin
  FVisitors.Free;
  // Only forced: the other way is for a socket that is connected
  if Assigned(FSocket) and (TSocketState.Connected in FSocket.State) then
    FSocket.Close(True);
  FSocket.Free;
  inherited;
end;

procedure TCallbackListener.Reply(ASocket: TSocket; const AStatus, ATitle, AText: string);
var
  LBody, LAll: TBytes;
begin
  LBody := TEncoding.UTF8.GetBytes(Format(PAGE, [ATitle, AText]));
  LAll := TEncoding.ASCII.GetBytes('HTTP/1.1 ' + AStatus + #13#10 +
    'Content-Type: text/html; charset=utf-8'#13#10 +
    'Content-Length: ' + Length(LBody).ToString + #13#10 +
    'Cache-Control: no-store'#13#10'Referrer-Policy: no-referrer'#13#10'Connection: close'#13#10#13#10) + LBody;
  try
    {$IFDEF LINUX}
    // Writing to a browser that has left would end the program otherwise
    Posix.SysSocket.send(ASocket.Handle, LAll[0], Length(LAll), MSG_NOSIGNAL);
    {$ELSE}
    ASocket.Send(LAll);
    {$ENDIF}
  except
    // The answer counts, not the page
  end;
end;

// True when it was the answer that is waited for. Anything else on this
// computer may visit as well, so one without the right state is ignored.
function TCallbackListener.Take(AVisitor: TVisitor; const AState: string;
  const AIssuerProblem: TFunc<TStrings, string>; AFields: TStrings): Boolean;
var
  LParts: TArray<string>;
  LTarget, LPair, LProblem: string;
  LQuery: Integer;
begin
  Result := False;
  LParts := AVisitor.Text.Split([#13])[0].Split([' ']);
  if (Length(LParts) < 2) or (LParts[0] <> 'GET') then
  begin
    Reply(AVisitor.Socket, '405 Method Not Allowed', 'Not available', '');
    Exit;
  end;
  LTarget := LParts[1];
  LQuery := LTarget.IndexOf('?');
  if (LQuery < 0) or (LTarget.Substring(0, LQuery) <> CALLBACK_PATH) then
  begin
    Reply(AVisitor.Socket, '404 Not Found', 'Not found', '');
    Exit;
  end;
  AFields.Clear;
  for LPair in LTarget.Substring(LQuery + 1).Split(['&']) do
    if LPair.IndexOf('=') > 0 then
      AFields.Add(Decoded(LPair.Substring(0, LPair.IndexOf('='))) + '=' +
        Decoded(LPair.Substring(LPair.IndexOf('=') + 1)));
  if AFields.Values['state'] <> AState then
  begin
    Reply(AVisitor.Socket, '400 Bad Request', 'This is not the sign-in that the program waits for',
      'Go back to the program and start again.');
    Exit;
  end;
  // Before anything else in it is believed
  LProblem := AIssuerProblem(AFields);
  if LProblem <> '' then
  begin
    AFields.Clear;
    AFields.Values['problem'] := LProblem;
    Reply(AVisitor.Socket, '400 Bad Request', 'You are not signed in', 'The answer came from the wrong place.');
  end
  else if AFields.Values['code'] <> '' then
    Reply(AVisitor.Socket, '200 OK', 'You can go back to the program', 'This window is no longer needed.')
  else
    Reply(AVisitor.Socket, '200 OK', 'You are not signed in', 'The program says more about it.');
  Result := True;
end;

function TCallbackListener.Poll(const AState: string; const AIssuerProblem: TFunc<TStrings, string>;
  AFields: TStrings): Boolean;
var
  LSocket: TSocket;
  LVisitor: TVisitor;
  LBytes: TBytes;
  I: Integer;
begin
  LSocket := FSocket.Accept(50);
  if Assigned(LSocket) then
  begin
    LVisitor := TVisitor.Create;
    LVisitor.Socket := LSocket;
    FVisitors.Add(LVisitor);
    if FVisitors.Count > MAX_CONNECTIONS then
      FVisitors.Delete(0);
  end;
  // Browsers open connections before they need them, and say nothing on them
  for I := FVisitors.Count - 1 downto 0 do
  begin
    LVisitor := FVisitors[I];
    try
      if LVisitor.Socket.ReceiveLength <= 0 then
        Continue;
      LBytes := LVisitor.Socket.Receive(LVisitor.Socket.ReceiveLength);
      LVisitor.Text := LVisitor.Text + TEncoding.ANSI.GetString(LBytes);
      if LVisitor.Text.Contains(#13#10#13#10) then
      begin
        Result := Take(LVisitor, AState, AIssuerProblem, AFields);
        FVisitors.Delete(I);
        if Result then
          Exit;
      end
      else if LVisitor.Text.Length > MAX_HEADER then
        FVisitors.Delete(I);
    except
      on ESocketError do
        FVisitors.Delete(I);
    end;
  end;
  Result := False;
end;

{ TMCPSignIn.TState }

function TMCPSignIn.TState.ToJSON: string;
var
  LObject: TJSONObject;

  procedure Put(const AName, AValue: string);
  begin
    if AValue <> '' then
      LObject.AddPair(AName, AValue);
  end;

begin
  LObject := TJSONObject.Create;
  try
    Put('issuer', Issuer);
    Put('token_endpoint', TokenEndpoint);
    Put('resource', Resource);
    Put('client_id', ClientId);
    Put('client_secret', ClientSecret);
    Put('client_method', ClientMethod);
    Put('redirect_uri', RedirectURI);
    Put('scope', Scope);
    Put('access_token', AccessToken);
    Put('refresh_token', RefreshToken);
    if ExpiresAt > 0 then
      LObject.AddPair('expires_at', TJSONNumber.Create(DateTimeToUnix(ExpiresAt)));
    Result := LObject.ToJSON;
  finally
    LObject.Free;
  end;
end;

procedure TMCPSignIn.TState.FromJSON(const AText: string);
var
  LValue: TJSONValue;
  LObject: TJSONObject;
  LExpires: Int64;
begin
  Self := Default(TState);
  LValue := TJSONObject.ParseJSONValue(AText);
  try
    if not (LValue is TJSONObject) then
      Exit;
    LObject := TJSONObject(LValue);
    Issuer := TextOf(LObject, 'issuer');
    TokenEndpoint := TextOf(LObject, 'token_endpoint');
    Resource := TextOf(LObject, 'resource');
    ClientId := TextOf(LObject, 'client_id');
    ClientSecret := TextOf(LObject, 'client_secret');
    ClientMethod := TextOf(LObject, 'client_method');
    RedirectURI := TextOf(LObject, 'redirect_uri');
    Scope := TextOf(LObject, 'scope');
    AccessToken := TextOf(LObject, 'access_token');
    RefreshToken := TextOf(LObject, 'refresh_token');
    LExpires := LObject.GetValue<Int64>('expires_at', 0);
    if LExpires > 0 then
      ExpiresAt := UnixToDateTime(LExpires);
  finally
    LValue.Free;
  end;
end;

{ TMCPSignIn }

constructor TMCPSignIn.Create(const AServerURL: string);
begin
  inherited Create;
  FServerURL := AServerURL.Trim.Split(['#'])[0];
  FLock := TCriticalSection.Create;
  FWorkLock := TCriticalSection.Create;
  FRunner := TRequestRunner.Create;
  FRunner.TimeLimit := REQUEST_SECONDS;
  FClientName := 'Delphi MCP client';
  FWaitSeconds := 300;
end;

destructor TMCPSignIn.Destroy;
begin
  FRunner.Free;
  FWorkLock.Free;
  FLock.Free;
  inherited;
end;

function TMCPSignIn.GetState: TState;
begin
  FLock.Enter;
  try
    Result := FState;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPSignIn.SetState(const AState: TState);
begin
  FLock.Enter;
  try
    FState := AState;
  finally
    FLock.Leave;
  end;
  // At once: a server may accept each refresh token only once
  Keep(AState.ToJSON);
end;

// When it cannot be kept, the user has still signed in, for this time
procedure TMCPSignIn.Keep(const AText: string);
begin
  if Assigned(FOnSave) then
  try
    FOnSave(AText);
  except
    on E: Exception do
      if Assigned(FOnLog) then
        FOnLog('The sign-in to the MCP server could not be saved for the next time: ' + E.Message);
  end;
end;

procedure TMCPSignIn.SetSaved(const AValue: string);
begin
  FLock.Enter;
  try
    FState.FromJSON(AValue);
  finally
    FLock.Leave;
  end;
end;

procedure TMCPSignIn.Forget;
begin
  FLock.Enter;
  try
    FState := Default(TState);
  finally
    FLock.Leave;
  end;
  Keep('');
end;

function TMCPSignIn.HasToken: Boolean;
var
  LState: TState;
begin
  LState := GetState;
  Result := (LState.RefreshToken <> '') or (LState.AccessToken <> '') and
    ((LState.ExpiresAt = 0) or (LState.ExpiresAt > TTimeZone.Local.ToUniversalTime(Now)));
end;

procedure TMCPSignIn.AllowAsking;
begin
  FLock.Enter;
  try
    FGaveUp := False;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPSignIn.Refused(const AToken, AHeader: string);
begin
  FLock.Enter;
  try
    FChallenge := TMCPChallenge.Parse(AHeader);
    FRefusedToken := AToken;
  finally
    FLock.Leave;
  end;
end;

// The requests of AWork end when AStop says so, and when the request of this
// thread is cancelled
procedure TMCPSignIn.Stoppable(const AStop: TFunc<Boolean>; const AWork: TProc);
var
  LOuter: TFunc<Boolean>;
begin
  LOuter := SetRequestCancelled(nil);
  SetRequestCancelled(
    function: Boolean
    begin
      Result := (Assigned(AStop) and AStop()) or (Assigned(LOuter) and LOuter());
    end);
  try
    AWork();
  finally
    SetRequestCancelled(LOuter);
  end;
end;

procedure TMCPSignIn.EnterWork(const AStop: TFunc<Boolean>);
begin
  while not FWorkLock.TryEnter do
  begin
    if Assigned(AStop) and AStop() then
      raise EMCPError.Create('The MCP server was closed');
    FRunner.CheckStopped;
    TThread.Sleep(20);
  end;
end;

{ --- Requests --- }

// Encrypted, unless the MCP server itself is on this computer, which is for
// testing. Otherwise a server could have us send requests to others in here.
function TMCPSignIn.Checked(const AURL, AWhat: string): string;
var
  LURI: TURI;
begin
  try
    LURI := TURI.Create(AURL);
  except
    raise EMCPError.CreateFmt('The MCP server gives an address %s that is not valid', [AWhat]);
  end;
  if not SameText(LURI.Scheme, 'https') and
     not (SameText(LURI.Scheme, 'http') and IsLocalHost(LURI.Host) and IsLocalHost(TURI.Create(FServerURL).Host)) then
    raise EMCPError.CreateFmt('The MCP server gives an address %s that is not encrypted', [AWhat]);
  Result := AURL;
end;

// Redirects are not followed: they could take a secret elsewhere
function TMCPSignIn.Send(const AVerb, AURL, AType, ABody, AAuthorization: string; out AStatus: Integer): string;
var
  LHttp: THTTPClient;
  LRequest: IHTTPRequest;
  LResponse: IHTTPResponse;
  LBody: TStringStream;
begin
  LBody := nil;
  LHttp := THTTPClient.Create;
  try
    LHttp.HandleRedirects := False;
    LHttp.UserAgent := 'Delphi-MCP-Client/1.0';
    LHttp.ConnectionTimeout := REQUEST_SECONDS * 1000;
    LHttp.ResponseTimeout := (REQUEST_SECONDS + 10) * 1000;
    LRequest := LHttp.GetRequest(AVerb, AURL);
    LRequest.SetHeaderValue('Accept', 'application/json');
    if AVerb = 'POST' then
    begin
      LBody := TStringStream.Create(ABody, TEncoding.UTF8);
      LRequest.SourceStream := LBody;
      LRequest.SetHeaderValue('Content-Type', AType);
      if AAuthorization <> '' then
        LRequest.SetHeaderValue('Authorization', AAuthorization);
    end;
    FRunner.RunStoppable(
      procedure
      begin
        BreakOff(LRequest);
      end,
      procedure
      begin
        LResponse := LHttp.Execute(LRequest);
      end);
    AStatus := LResponse.StatusCode;
    Result := LResponse.ContentAsString(TEncoding.UTF8);
  finally
    LRequest := nil;
    LResponse := nil;
    LBody.Free;
    LHttp.Free;
  end;
end;

// nil when there is no such document
function TMCPSignIn.GetObject(const AURL: string): TJSONObject;
var
  LStatus: Integer;
  LValue: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(Send('GET', AURL, '', '', '', LStatus));
  if (LStatus = 200) and (LValue is TJSONObject) then
    Exit(TJSONObject(LValue));
  LValue.Free;
  Result := nil;
end;

{ --- Where to sign in --- }

function TMCPSignIn.ReadMetadata(const AIssuer: string; out AMetadata: TMetadata): Boolean;
var
  LURI: TURI;
  LOrigin, LPath, LURL: string;
  LPlaces: TArray<string>;
  LObject: TJSONObject;
begin
  AMetadata := Default(TMetadata);
  Checked(AIssuer, 'for signing in');
  LURI := TURI.Create(AIssuer);
  LOrigin := OriginOf(LURI);
  LPath := PathOf(LURI);
  LPlaces := [LOrigin + '/.well-known/oauth-authorization-server' + LPath,
    LOrigin + '/.well-known/openid-configuration' + LPath];
  if LPath <> '' then
    LPlaces := LPlaces + [LOrigin + LPath + '/.well-known/openid-configuration'];

  for LURL in LPlaces do
  begin
    LObject := GetObject(LURL);
    if Assigned(LObject) then
    try
      // Otherwise it could pass itself off as another
      if TextOf(LObject, 'issuer') <> AIssuer then
        raise EMCPError.CreateFmt('The description of the sign-in at %s is about another one, "%s"',
          [AIssuer, Short(TextOf(LObject, 'issuer'))]);
      if not Contains(StringsOf(LObject, 'code_challenge_methods_supported'), 'S256') then
        raise EMCPError.CreateFmt('The sign-in at %s lacks a protection that this program needs (PKCE with S256)',
          [AIssuer]);
      AMetadata.Issuer := AIssuer;
      AMetadata.AuthorizationEndpoint := Checked(TextOf(LObject, 'authorization_endpoint'), 'for signing in');
      AMetadata.TokenEndpoint := Checked(TextOf(LObject, 'token_endpoint'), 'for tokens');
      AMetadata.RegistrationEndpoint := TextOf(LObject, 'registration_endpoint');
      AMetadata.Methods := StringsOf(LObject, 'token_endpoint_auth_methods_supported');
      AMetadata.SendsIssuer := IsTrue(LObject, 'authorization_response_iss_parameter_supported');
      AMetadata.TakesClientURL := IsTrue(LObject, 'client_id_metadata_document_supported');
      AMetadata.OffersOffline := Contains(StringsOf(LObject, 'scopes_supported'), 'offline_access');
      Exit(True);
    finally
      LObject.Free;
    end;
  end;
  Result := False;
end;

procedure TMCPSignIn.FindServer(const AChallenge: TMCPChallenge; out AResource, AScope: string;
  out AMetadata: TMetadata);
var
  LURI: TURI;
  LObject: TJSONObject;
  LServers: TArray<string>;
  LServer: string;
begin
  LURI := TURI.Create(FServerURL);
  AResource := '';
  AScope := '';
  if AChallenge.ResourceMetadata <> '' then
    LObject := GetObject(Checked(AChallenge.ResourceMetadata, 'for its description'))
  else
  begin
    LObject := nil;
    if PathOf(LURI) <> '' then
      LObject := GetObject(OriginOf(LURI) + '/.well-known/oauth-protected-resource' + PathOf(LURI));
    if not Assigned(LObject) then
      LObject := GetObject(OriginOf(LURI) + '/.well-known/oauth-protected-resource');
  end;
  LServers := nil;
  if Assigned(LObject) then
  try
    AResource := TextOf(LObject, 'resource');
    AScope := string.Join(' ', StringsOf(LObject, 'scopes_supported'));
    LServers := StringsOf(LObject, 'authorization_servers');
    // A token for another server would be at the mercy of this one
    if not Covers(AResource, FServerURL) then
      raise EMCPError.CreateFmt('The MCP server asks to sign in for another address, "%s"', [Short(AResource)]);
  finally
    LObject.Free;
  end;

  if Length(LServers) = 0 then
  begin
    // Revision 2025-03-26: the server itself has the sign-in
    if AResource = '' then
      AResource := OriginOf(LURI) + PathOf(LURI);
    if ReadMetadata(OriginOf(LURI), AMetadata) then
      Exit;
    raise EMCPError.Create('The MCP server wants a key or a sign-in, and does not say where to sign in');
  end;
  for LServer in LServers do
    if ReadMetadata(LServer, AMetadata) then
      Exit;
  raise EMCPError.CreateFmt('The sign-in at %s does not describe itself', [Short(LServers[0])]);
end;

{ --- Who we are --- }

procedure TMCPSignIn.Register(const AMetadata: TMetadata; const ARedirectURI, AScope: string; var AState: TState);
var
  LBody, LReply: TJSONObject;
  LValue: TJSONValue;
  LMethod, LText, LReason: string;
  LStatus: Integer;
begin
  if AMetadata.RegistrationEndpoint = '' then
    raise EMCPError.CreateFmt('%s does not let programs register themselves. Register this one there, with ' +
      'the redirect address %s, and set ClientId.', [AMetadata.Issuer, ARedirectURI]);

  if (Length(AMetadata.Methods) = 0) or Contains(AMetadata.Methods, 'none') then
    LMethod := 'none'
  else if Contains(AMetadata.Methods, 'client_secret_post') then
    LMethod := 'client_secret_post'
  else
    LMethod := 'client_secret_basic';
  LBody := TJSONObject.Create;
  try
    LBody.AddPair('client_name', FClientName);
    LBody.AddPair('redirect_uris', TJSONArray.Create.Add(ARedirectURI));
    LBody.AddPair('grant_types', TJSONArray.Create.Add('authorization_code').Add('refresh_token'));
    LBody.AddPair('response_types', TJSONArray.Create.Add('code'));
    LBody.AddPair('token_endpoint_auth_method', LMethod);
    LBody.AddPair('application_type', 'native');
    if AScope <> '' then
      LBody.AddPair('scope', AScope);
    LText := Send('POST', Checked(AMetadata.RegistrationEndpoint, 'for registering'), 'application/json',
      LBody.ToJSON, '', LStatus);
  finally
    LBody.Free;
  end;

  LValue := TJSONObject.ParseJSONValue(LText);
  try
    LReply := nil;
    if LValue is TJSONObject then
      LReply := TJSONObject(LValue);
    if (LStatus < 200) or (LStatus > 299) or not Assigned(LReply) or (TextOf(LReply, 'client_id') = '') then
    begin
      LReason := Format('HTTP %d', [LStatus]);
      if Assigned(LReply) and (TextOf(LReply, 'error') <> '') then
        LReason := Short(TextOf(LReply, 'error') + ' ' + TextOf(LReply, 'error_description'));
      raise EMCPError.CreateFmt('%s did not register this program: %s', [AMetadata.Issuer, LReason]);
    end;
    AState.ClientId := TextOf(LReply, 'client_id');
    AState.ClientSecret := TextOf(LReply, 'client_secret');
    AState.ClientMethod := TextOf(LReply, 'token_endpoint_auth_method');
    if AState.ClientMethod = '' then
      AState.ClientMethod := LMethod;
    AState.RedirectURI := ARedirectURI;
  finally
    LValue.Free;
  end;
end;

{ --- Tokens --- }

procedure TMCPSignIn.GetToken(const AFields: TArray<string>; var AState: TState);
var
  LFields: TArray<string>;
  LAuthorization, LText, LReason: string;
  LStatus, LSeconds: Integer;
  LValue, LExpires: TJSONValue;
  LReply: TJSONObject;
  LError: EOAuthRefused;
begin
  LFields := AFields + ['resource', AState.Resource];
  LAuthorization := '';
  if (AState.ClientSecret <> '') and (AState.ClientMethod = 'client_secret_basic') then
    LAuthorization := 'Basic ' + TNetEncoding.Base64String.Encode(
      Encoded(AState.ClientId) + ':' + Encoded(AState.ClientSecret))
  else
  begin
    LFields := LFields + ['client_id', AState.ClientId];
    if AState.ClientMethod <> 'none' then
      LFields := LFields + ['client_secret', AState.ClientSecret];
  end;
  LText := Send('POST', Checked(AState.TokenEndpoint, 'for tokens'), 'application/x-www-form-urlencoded',
    FormOf(LFields), LAuthorization, LStatus);

  LValue := TJSONObject.ParseJSONValue(LText);
  try
    LReply := nil;
    if LValue is TJSONObject then
      LReply := TJSONObject(LValue);
    // Some say 200 and mean an error
    if (LStatus <> 200) or not Assigned(LReply) or (TextOf(LReply, 'access_token') = '') or
       not (SameText(TextOf(LReply, 'token_type'), 'Bearer') or (TextOf(LReply, 'token_type') = '')) then
    begin
      // Never the text itself, which may have a token in it
      LReason := Format('HTTP %d', [LStatus]);
      if Assigned(LReply) and (TextOf(LReply, 'error') <> '') then
        LReason := Short(TextOf(LReply, 'error') + ' ' + TextOf(LReply, 'error_description'));
      LError := EOAuthRefused.CreateFmt('%s gave no access: %s', [AState.Issuer, LReason]);
      if Assigned(LReply) then
        LError.ErrorCode := TextOf(LReply, 'error');
      raise LError;
    end;
    AState.AccessToken := TextOf(LReply, 'access_token');
    if TextOf(LReply, 'refresh_token') <> '' then
      AState.RefreshToken := TextOf(LReply, 'refresh_token');
    AState.ExpiresAt := 0;
    LExpires := LReply.GetValue('expires_in');
    if Assigned(LExpires) and TryStrToInt(LExpires.Value, LSeconds) and (LSeconds > 0) then
      AState.ExpiresAt := IncSecond(TTimeZone.Local.ToUniversalTime(Now), LSeconds - Min(EARLY, LSeconds div 10));
  finally
    LValue.Free;
  end;
  // It goes into a header
  if AState.AccessToken.IndexOfAny([#13, #10, ' ']) >= 0 then
    raise EMCPError.CreateFmt('%s gave a token that is not valid', [AState.Issuer]);
end;

// Under FWorkLock
procedure TMCPSignIn.Refresh;
var
  LState: TState;
begin
  LState := GetState;
  try
    GetToken(['grant_type', 'refresh_token', 'refresh_token', LState.RefreshToken], LState);
  except
    on E: EOAuthRefused do
    begin
      // Only when it says so. If it is busy, the token is still good.
      if (E.ErrorCode <> 'invalid_grant') and (E.ErrorCode <> 'invalid_client') and
         (E.ErrorCode <> 'unauthorized_client') then
        raise;
      LState := GetState;
      LState.AccessToken := '';
      LState.RefreshToken := '';
      LState.ExpiresAt := 0;
      if E.ErrorCode <> 'invalid_grant' then
        LState.ClientId := ''; // it has forgotten us
    end;
  end;
  SetState(LState);
end;

function TMCPSignIn.Token(const AStop: TFunc<Boolean>): string;

  function IsOver(const AState: TState): Boolean;
  begin
    Result := (AState.RefreshToken <> '') and (AState.ExpiresAt > 0) and
      (TTimeZone.Local.ToUniversalTime(Now) >= AState.ExpiresAt);
  end;

begin
  if IsOver(GetState) then
  begin
    EnterWork(AStop);
    try
      if IsOver(GetState) then // no other thread was first
        Stoppable(AStop,
          procedure
          begin
            Refresh;
          end);
    finally
      FWorkLock.Leave;
    end;
  end;
  Result := GetState.AccessToken;
end;

function TMCPSignIn.Renew(const AToken: string; const AStop: TFunc<Boolean>): Boolean;
begin
  EnterWork(AStop);
  try
    if (GetState.AccessToken = AToken) and (GetState.RefreshToken <> '') then
      Stoppable(AStop,
        procedure
        begin
          Refresh;
        end);
    Result := (GetState.AccessToken <> '') and (GetState.AccessToken <> AToken);
  finally
    FWorkLock.Leave;
  end;
end;

{ --- The user --- }

// Under FWorkLock
procedure TMCPSignIn.AskUser;
var
  LChallenge: TMCPChallenge;
  LMetadata: TMetadata;
  LState, LOld: TState;
  LListener: TCallbackListener;
  LFields: TStringList;
  LRedirect, LScope, LVerifier, LSecret, LURL: string;
  LPort: Word;
  LEnd: UInt64;
  LUsesOwn: Boolean;
begin
  FLock.Enter;
  try
    LChallenge := FChallenge;
  finally
    FLock.Leave;
  end;
  LOld := GetState;
  LState := Default(TState);
  FindServer(LChallenge, LState.Resource, LScope, LMetadata);
  LState.Issuer := LMetadata.Issuer;
  LState.TokenEndpoint := LMetadata.TokenEndpoint;

  if FScope <> '' then
    LScope := FScope;
  if LChallenge.Scope <> '' then
    if FScope <> '' then
      LScope := UnionOf(FScope, LChallenge.Scope)
    else
      LScope := LChallenge.Scope;
  // What was allowed before is still needed
  if LOld.Issuer = LState.Issuer then
    LScope := UnionOf(LOld.Scope, LScope);
  LState.Scope := LScope;
  if LMetadata.OffersOffline then
    LScope := UnionOf(LScope, 'offline_access');

  LUsesOwn := (FClientId <> '') and (LMetadata.TakesClientURL or not FClientId.StartsWith('https://', True));
  if not LUsesOwn and (LOld.Issuer = LState.Issuer) and (LOld.RedirectURI <> '') then
  begin
    LState.ClientId := LOld.ClientId;
    LState.ClientSecret := LOld.ClientSecret;
    LState.ClientMethod := LOld.ClientMethod;
    LState.RedirectURI := LOld.RedirectURI;
  end;

  LFields := nil;
  LListener := nil;
  try
    LFields := TStringList.Create;
    LPort := FRedirectPort;
    if (LPort = 0) and (LState.ClientId <> '') then
      LPort := TURI.Create(LState.RedirectURI).Port; // not every server allows another
    try
      LListener := TCallbackListener.Create(LPort);
    except
      on E: ESocketError do
      begin
        if FRedirectPort <> 0 then
          raise EMCPError.CreateFmt('Port %d is needed for signing in, and another program has it', [FRedirectPort]);
        LListener := TCallbackListener.Create(0);
      end;
    end;
    LRedirect := Format('http://127.0.0.1:%d%s', [LListener.Port, CALLBACK_PATH]);

    if LUsesOwn then
    begin
      LState.ClientId := FClientId;
      LState.ClientSecret := FClientSecret;
      if FClientSecret = '' then
        LState.ClientMethod := 'none'
      else if (Length(LMetadata.Methods) = 0) or Contains(LMetadata.Methods, 'client_secret_post') then
        LState.ClientMethod := 'client_secret_post' // GitHub, which does not say
      else
        LState.ClientMethod := 'client_secret_basic';
    end
    else if (LState.ClientId = '') or (LState.RedirectURI <> LRedirect) then
      Register(LMetadata, LRedirect, LScope, LState);

    LSecret := RandomText;
    LVerifier := RandomText;
    LURL := LMetadata.AuthorizationEndpoint;
    if LURL.Contains('?') then
      LURL := LURL + '&'
    else
      LURL := LURL + '?';
    LURL := LURL + FormOf(['response_type', 'code', 'client_id', LState.ClientId, 'redirect_uri', LRedirect,
      'scope', LScope, 'state', LSecret, 'resource', LState.Resource,
      'code_challenge', Base64URL(THashSHA2.GetHashBytes(LVerifier, THashSHA2.TSHA2Version.SHA256)),
      'code_challenge_method', 'S256']);
    FRunner.CheckStopped;
    if Assigned(FOnOpenBrowser) then
      FOnOpenBrowser(LURL)
    else
      OpenSystemBrowser(LURL);

    LEnd := TThread.GetTickCount64 + UInt64(FWaitSeconds) * 1000;
    while not LListener.Poll(LSecret,
      function(AAnswer: TStrings): string
      begin
        Result := '';
        if (AAnswer.IndexOfName('iss') < 0) and LMetadata.SendsIssuer then
          Result := 'The answer to the sign-in does not say where it comes from'
        else if (AAnswer.IndexOfName('iss') >= 0) and (AAnswer.Values['iss'] <> LMetadata.Issuer) then
          Result := 'The answer to the sign-in comes from another place than ' + LMetadata.Issuer;
      end, LFields) do
    begin
      FRunner.CheckStopped;
      if TThread.GetTickCount64 > LEnd then
        raise EMCPError.CreateFmt('Nobody signed in to the MCP server within %d seconds', [FWaitSeconds]);
    end;

    if LFields.Values['problem'] <> '' then
      raise EMCPError.Create(LFields.Values['problem']);
    if LFields.Values['error'] = 'access_denied' then
      raise EMCPError.Create('Access to the MCP server was not allowed');
    if LFields.Values['code'] = '' then
      raise EMCPError.CreateFmt('Signing in to the MCP server failed: %s',
        [Short(LFields.Values['error'] + ' ' + LFields.Values['error_description'])]);

    try
      GetToken(['grant_type', 'authorization_code', 'code', LFields.Values['code'], 'redirect_uri', LRedirect,
        'code_verifier', LVerifier], LState);
    except
      on E: EOAuthRefused do
      begin
        // So that the next try registers again
        if (E.ErrorCode = 'invalid_client') or (E.ErrorCode = 'unauthorized_client') then
          Forget;
        raise;
      end;
    end;
    SetState(LState);
  finally
    LListener.Free;
    LFields.Free;
  end;
end;

procedure TMCPSignIn.Ask(const AStop: TFunc<Boolean>);
var
  LRefused: string;
  LGaveUp: Boolean;
begin
  FLock.Enter;
  LRefused := FRefusedToken;
  FLock.Leave;
  EnterWork(AStop);
  try
    FLock.Enter;
    LGaveUp := FGaveUp;
    FLock.Leave;
    if (GetState.AccessToken <> '') and (GetState.AccessToken <> LRefused) then
      Exit; // another thread has asked
    // A model that tries a tool again and again must not open a browser each time
    if LGaveUp then
      raise EMCPError.Create('The user is not signed in to the MCP server');
    try
      Stoppable(AStop,
        procedure
        begin
          AskUser;
        end);
    except
      FLock.Enter;
      FGaveUp := True;
      FLock.Leave;
      raise;
    end;
  finally
    FWorkLock.Leave;
  end;
end;

end.
