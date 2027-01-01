unit uWebSocketClient.Windows;

// The WebSocket client of Windows (8 and later)
//   https://learn.microsoft.com/windows/win32/winhttp/winhttp-websocket

interface

{$IFDEF MSWINDOWS}

uses
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  uWebSocketClient;

type
  TWindowsWebSocketClient = class(TWebSocketClient)
  private
    FReader: TThread;
    FHandleLock: TCriticalSection;
    FHandles: array of Pointer; // in the order they were opened
    FSocket: Pointer;
    FStopped: Boolean;
    function Keep(AHandle: Pointer): Pointer;
    procedure Shut;
    procedure Run(const AURL: string);
    procedure ReceiveAll;
  protected
    procedure DoOpen(const AURL: string); override;
    procedure DoSend(const AData: TBytes; AText: Boolean); override;
    procedure DoClose; override;
  public
    constructor Create; override;
    destructor Destroy; override;
  end;

{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  Winapi.WinHTTP;

const
  // Not in Winapi.WinHTTP
  ACCESS_TYPE_AUTOMATIC_PROXY = 4;
  OPTION_UPGRADE_TO_WEB_SOCKET = 114;
  OPTION_DISABLE_FEATURE = 63;
  DISABLE_REDIRECTS = 2; // the API key must not go to another address
  BUFFER_BINARY_MESSAGE = 0;
  BUFFER_UTF8_MESSAGE = 2;
  BUFFER_CLOSE = 4;

  ERROR_NO_ANSWER_IN_TIME = 12002;
  ERROR_NAME_NOT_RESOLVED = 12007;
  ERROR_NO_CONNECTION = 12029;
  ERROR_CONNECTION_DROPPED = 12030;
  ERROR_NOT_SECURE = 12175;

  CONNECT_MS = 15000;
  SEND_MS = 5000;
  MAX_BODY = 65536;

function WinHttpWebSocketCompleteUpgrade(hRequest: HINTERNET; pContext: DWORD_PTR): HINTERNET; stdcall;
  external 'winhttp.dll';
function WinHttpWebSocketSend(hWebSocket: HINTERNET; eBufferType: DWORD; pvBuffer: Pointer;
  dwBufferLength: DWORD): DWORD; stdcall; external 'winhttp.dll';
function WinHttpWebSocketReceive(hWebSocket: HINTERNET; pvBuffer: Pointer; dwBufferLength: DWORD;
  out pdwBytesRead: DWORD; out peBufferType: DWORD): DWORD; stdcall; external 'winhttp.dll';
function WinHttpWebSocketShutdown(hWebSocket: HINTERNET; usStatus: Word; pvReason: Pointer;
  dwReasonLength: DWORD): DWORD; stdcall; external 'winhttp.dll';
function WinHttpWebSocketQueryCloseStatus(hWebSocket: HINTERNET; out pusStatus: Word; pvReason: Pointer;
  dwReasonLength: DWORD; out pdwReasonLengthConsumed: DWORD): DWORD; stdcall; external 'winhttp.dll';

type
  ENoAnswer = class(Exception);

procedure RaiseNoAnswer(AError: DWORD);
begin
  case AError of
    ERROR_NO_ANSWER_IN_TIME:
      raise ENoAnswer.Create('there was no answer in time');
    ERROR_NAME_NOT_RESOLVED:
      raise ENoAnswer.Create('its address was not found. Is there an internet connection?');
    ERROR_NO_CONNECTION:
      raise ENoAnswer.Create('no connection could be made');
    ERROR_CONNECTION_DROPPED:
      raise ENoAnswer.Create('the connection was broken off');
    ERROR_NOT_SECURE:
      raise ENoAnswer.Create(NO_SECURE_CONNECTION);
  end;
  raise ENoAnswer.CreateFmt('WinHTTP error %d', [AError]);
end;

procedure Check(AResult: BOOL);
begin
  if not AResult then
    RaiseNoAnswer(GetLastError);
end;

{ TWindowsWebSocketClient }

constructor TWindowsWebSocketClient.Create;
begin
  inherited;
  FHandleLock := TCriticalSection.Create;
end;

destructor TWindowsWebSocketClient.Destroy;
begin
  if Assigned(FHandleLock) then
    Shut; // this also ends a call that is waiting
  FReader.Free;
  FHandleLock.Free;
  inherited;
end;

// Remembers the handle, so that Shut can close it from another thread
function TWindowsWebSocketClient.Keep(AHandle: Pointer): Pointer;
var
  LError: DWORD;
begin
  LError := GetLastError;
  if AHandle = nil then
    RaiseNoAnswer(LError);
  FHandleLock.Enter;
  try
    if FStopped then
    begin
      WinHttpCloseHandle(AHandle);
      Abort;
    end;
    FHandles := FHandles + [AHandle];
  finally
    FHandleLock.Leave;
  end;
  Result := AHandle;
end;

procedure TWindowsWebSocketClient.Shut;
var
  I: Integer;
begin
  FHandleLock.Enter;
  try
    FStopped := True;
    FSocket := nil;
    for I := High(FHandles) downto 0 do
      WinHttpCloseHandle(FHandles[I]);
    FHandles := nil;
  finally
    FHandleLock.Leave;
  end;
end;

procedure TWindowsWebSocketClient.DoOpen(const AURL: string);
begin
  if Assigned(FReader) then
    raise EWebSocketClient.Create('This connection has been used already');
  FReader := TThread.CreateAnonymousThread(
    procedure
    begin
      try
        Run(AURL);
      except
        on E: EAbort do
          ; // being freed
        on E: Exception do
          NoteRefused(0, E.Message, '');
      end;
    end);
  FReader.FreeOnTerminate := False;
  FReader.Start;
end;

function StatusOf(ARequest: Pointer): Integer;
var
  LSize, LStatus: DWORD;
begin
  LSize := SizeOf(LStatus);
  Check(WinHttpQueryHeaders(ARequest, WINHTTP_QUERY_STATUS_CODE or WINHTTP_QUERY_FLAG_NUMBER, nil,
    @LStatus, LSize, nil));
  Result := LStatus;
end;

function StatusTextOf(ARequest: Pointer): string;
var
  LText: array[0..255] of Char;
  LSize: DWORD;
begin
  LSize := SizeOf(LText) - SizeOf(Char);
  FillChar(LText, SizeOf(LText), 0);
  if WinHttpQueryHeaders(ARequest, WINHTTP_QUERY_STATUS_TEXT, nil, @LText, LSize, nil) then
    Result := LText
  else
    Result := '';
end;

function BodyOf(ARequest: Pointer): string;
var
  LBody: TBytes;
  LText: UTF8String;
  LUsed: Integer;
  LRead: DWORD;
begin
  SetLength(LBody, MAX_BODY);
  LUsed := 0;
  while (LUsed < MAX_BODY) and WinHttpReadData(ARequest, LBody[LUsed], MAX_BODY - LUsed, @LRead) and (LRead > 0) do
    Inc(LUsed, LRead);
  // Not by TEncoding.UTF8, which raises when the last character was cut off
  SetString(LText, PAnsiChar(@LBody[0]), LUsed);
  Result := string(LText);
end;

procedure TWindowsWebSocketClient.Run(const AURL: string);
var
  LParts: TURLComponents;
  LHost, LPath, LURL, LHeader: string;
  LSession, LConnection, LRequest: Pointer;
  LFlags, LValue: DWORD;
  LStatus: Integer;
begin
  // WinHttpCrackUrl knows only http and https
  LURL := AURL;
  if LURL.StartsWith('ws', True) then
    LURL := 'http' + LURL.Substring(2);
  FillChar(LParts, SizeOf(LParts), 0);
  LParts.dwStructSize := SizeOf(LParts);
  LParts.dwHostNameLength := DWORD(-1);
  LParts.dwUrlPathLength := DWORD(-1);
  LParts.dwExtraInfoLength := DWORD(-1);
  if not WinHttpCrackUrl(PChar(LURL), Length(LURL), 0, LParts) then
    raise ENoAnswer.Create('its address is not valid');
  SetString(LHost, LParts.lpszHostName, LParts.dwHostNameLength);
  SetString(LPath, LParts.lpszUrlPath, LParts.dwUrlPathLength + LParts.dwExtraInfoLength);

  LSession := Keep(WinHttpOpen('Delphi', ACCESS_TYPE_AUTOMATIC_PROXY, nil, nil, 0));
  // A conversation can be quiet for a long time
  Check(WinHttpSetTimeouts(LSession, CONNECT_MS, CONNECT_MS, SEND_MS, 0));
  LConnection := Keep(WinHttpConnect(LSession, PChar(LHost), LParts.nPort, 0));
  LFlags := 0;
  if LURL.StartsWith('https', True) then
    LFlags := WINHTTP_FLAG_SECURE;
  LRequest := Keep(WinHttpOpenRequest(LConnection, 'GET', PChar(LPath), nil, nil, nil, LFlags));
  LValue := DISABLE_REDIRECTS;
  Check(WinHttpSetOption(LRequest, OPTION_DISABLE_FEATURE, @LValue, SizeOf(LValue)));
  Check(WinHttpSetOption(LRequest, OPTION_UPGRADE_TO_WEB_SOCKET, nil, 0));
  for LHeader in Headers do
    Check(WinHttpAddRequestHeaders(LRequest, PChar(LHeader), DWORD(-1),
      WINHTTP_ADDREQ_FLAG_ADD or WINHTTP_ADDREQ_FLAG_REPLACE));

  Check(WinHttpSendRequest(LRequest, nil, 0, nil, 0, 0, 0));
  Check(WinHttpReceiveResponse(LRequest, nil));
  LStatus := StatusOf(LRequest);
  if LStatus <> HTTP_STATUS_SWITCH_PROTOCOLS then
  begin
    NoteRefused(LStatus, Trim(Format('%d %s', [LStatus, StatusTextOf(LRequest)])), BodyOf(LRequest));
    Exit;
  end;
  FSocket := Keep(WinHttpWebSocketCompleteUpgrade(LRequest, 0));
  NoteOpened;
  ReceiveAll;
end;

procedure TWindowsWebSocketClient.ReceiveAll;
var
  LSocket: Pointer;
  LPiece, LMessage: TBytes;
  LRead, LKind, LLength: DWORD;
  LStatus: Word;
  LReason: array[0..123] of Byte;
begin
  LSocket := FSocket;
  SetLength(LPiece, 65536);
  LMessage := nil;
  while not FStopped do
  begin
    if WinHttpWebSocketReceive(LSocket, @LPiece[0], Length(LPiece), LRead, LKind) <> NO_ERROR then
    begin
      NoteClosed(0, '');
      Exit;
    end;
    if LKind = BUFFER_CLOSE then
    begin
      LStatus := 0;
      LLength := 0;
      if WinHttpWebSocketQueryCloseStatus(LSocket, LStatus, @LReason[0], Length(LReason), LLength) <> NO_ERROR then
        LLength := 0;
      NoteClosed(LStatus, TEncoding.UTF8.GetString(BytesOf(@LReason[0], LLength)));
      Exit;
    end;
    LMessage := LMessage + Copy(LPiece, 0, LRead);
    // Anything else is a part of a message, with more to come
    if LKind in [BUFFER_BINARY_MESSAGE, BUFFER_UTF8_MESSAGE] then
    begin
      NoteMessage(LMessage, LKind = BUFFER_UTF8_MESSAGE);
      LMessage := nil;
    end;
  end;
end;

procedure TWindowsWebSocketClient.DoSend(const AData: TBytes; AText: Boolean);
const
  KINDS: array[Boolean] of DWORD = (BUFFER_BINARY_MESSAGE, BUFFER_UTF8_MESSAGE);
begin
  // When it cannot be sent, the connection is of no more use
  if Assigned(FSocket) and
    (WinHttpWebSocketSend(FSocket, KINDS[AText], Pointer(AData), Length(AData)) <> NO_ERROR) then
    Shut;
end;

procedure TWindowsWebSocketClient.DoClose;
begin
  if Assigned(FSocket) then
    WinHttpWebSocketShutdown(FSocket, 1000, nil, 0);
end;

{$ENDIF}

end.
