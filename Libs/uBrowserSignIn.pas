unit uBrowserSignIn;

// What a program needs to have its user sign in through the browser (OAuth): to
// open the browser, and to wait on this computer until it comes back.
// MCP.Client.OAuth and uGoogleSignIn use this.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Net.Socket;

type
  EBrowserSignInError = class(Exception);

  // Waits on this computer for the browser to come back. Other computers cannot
  // reach it.
  TBrowserListener = class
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
    FPath: string;
    procedure Reply(ASocket: TSocket; const AStatus, ATitle, AText: string);
    function Take(AVisitor: TVisitor; const AState: string; const ACheck: TFunc<TStrings, string>;
      AFields: TStrings): Boolean;
  public
    // APort 0: any that is free. Raises ESocketError when it is taken. APath
    // is the one that the browser comes back to, such as /callback.
    constructor Create(APort: Word; const APath: string);
    destructor Destroy; override;
    // Looks for visitors, for a moment. True when AFields has the answer to the
    // request with AState. ACheck sees it before the user gets to read a page:
    // it returns what is wrong with it, or ''. That is then AFields 'problem'.
    function Poll(const AState: string; const ACheck: TFunc<TStrings, string>; AFields: TStrings): Boolean;
    property Port: Word read FPort;
  end;

// The browser that the user has chosen. Windows, macOS and Linux.
procedure OpenSystemBrowser(const AURL: string);

// 256 bits that nobody can guess
function RandomText: string;
// What to send along at first for a verifier that comes later (PKCE, S256)
function CodeChallenge(const AVerifier: string): string;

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
  System.Types,
  System.Hash,
  System.NetEncoding;

type
  TListenSocket = class(TSocket)
  {$IFDEF POSIX}
  protected
    function CreateSocket: TSocketHandle; override;
  {$ENDIF}
  end;

const
  MAX_HEADER = 32768;
  MAX_CONNECTIONS = 30;

  PAGE = '<!DOCTYPE html><html><head><meta charset="utf-8"><title>%0:s</title></head>' +
    '<body style="font-family:sans-serif;margin:4em auto;max-width:32em;text-align:center">' +
    '<h2>%0:s</h2><p>%1:s</p></body></html>';

function Decoded(const AValue: string): string;
begin
  try
    Result := TNetEncoding.URL.Decode(AValue);
  except
    Result := ''; // not valid, so not ours
  end;
end;

function Base64URL(const ABytes: TBytes): string;
begin
  Result := TNetEncoding.Base64String.EncodeBytesToString(ABytes).Replace('+', '-').Replace('/', '_').TrimRight(['=']);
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

function CodeChallenge(const AVerifier: string): string;
begin
  Result := Base64URL(THashSHA2.GetHashBytes(AVerifier, THashSHA2.TSHA2Version.SHA256));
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
    raise EBrowserSignInError.Create('The address for signing in is not a web address');
  for LChar in AURL do
    if not CharInSet(LChar, ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~', ':', '/', '?', '#', '[', ']',
      '@', '!', '$', '&', '(', ')', '*', '+', ',', ';', '=', '%']) then
      raise EBrowserSignInError.Create('The address for signing in has characters that are not allowed');
  {$IF defined(MSWINDOWS)}
  if ShellExecute(0, 'open', PChar(AURL), nil, nil, SW_SHOWNORMAL) <= 32 then
    raise EBrowserSignInError.Create('The browser could not be opened');
  {$ELSEIF defined(LINUX) or (defined(MACOS) and not defined(IOS))}
  LCommand := {$IFDEF LINUX} 'xdg-open' {$ELSE} '/usr/bin/open' {$ENDIF} + ' ''' + AURL + ''' >/dev/null 2>&1';
  {$IFDEF LINUX}
  // It may stay until the browser is closed
  LCommand := 'command -v xdg-open >/dev/null 2>&1 && (' + LCommand + ' &)';
  {$ENDIF}
  if _system(MarshaledAString(UTF8String(LCommand))) <> 0 then
    raise EBrowserSignInError.Create('The browser could not be opened');
  {$ELSE}
  raise EBrowserSignInError.Create('This platform needs OnOpenBrowser to open a browser');
  {$ENDIF}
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

{ TBrowserListener.TVisitor }

destructor TBrowserListener.TVisitor.Destroy;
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

{ TBrowserListener }

constructor TBrowserListener.Create(APort: Word; const APath: string);
begin
  inherited Create;
  FPath := APath;
  FVisitors := TObjectList<TVisitor>.Create;
  FSocket := TListenSocket.Create(TSocketType.TCP);
  // Not for other computers to reach
  FSocket.Listen('127.0.0.1', '', APort);
  FPort := FSocket.LocalEndpoint.Port;
end;

destructor TBrowserListener.Destroy;
begin
  FVisitors.Free;
  // Only forced: the other way is for a socket that is connected
  if Assigned(FSocket) and (TSocketState.Connected in FSocket.State) then
    FSocket.Close(True);
  FSocket.Free;
  inherited;
end;

procedure TBrowserListener.Reply(ASocket: TSocket; const AStatus, ATitle, AText: string);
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
function TBrowserListener.Take(AVisitor: TVisitor; const AState: string;
  const ACheck: TFunc<TStrings, string>; AFields: TStrings): Boolean;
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
  if (LQuery < 0) or (LTarget.Substring(0, LQuery) <> FPath) then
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
  LProblem := ACheck(AFields);
  if LProblem <> '' then
  begin
    AFields.Clear;
    AFields.Values['problem'] := LProblem;
    Reply(AVisitor.Socket, '400 Bad Request', 'You are not signed in', TNetEncoding.HTML.Encode(LProblem));
  end
  else if AFields.Values['code'] <> '' then
    Reply(AVisitor.Socket, '200 OK', 'You can go back to the program', 'This window is no longer needed.')
  else
    Reply(AVisitor.Socket, '200 OK', 'You are not signed in', 'The program says more about it.');
  Result := True;
end;

function TBrowserListener.Poll(const AState: string; const ACheck: TFunc<TStrings, string>;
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
        Result := Take(LVisitor, AState, ACheck, AFields);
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

end.
