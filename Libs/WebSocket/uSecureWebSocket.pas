unit uSecureWebSocket;

// Use this in place of TSslWebSocketCli, which accepts any certificate unless
// told not to: API keys go out in the first request, to whoever answers.

interface

uses
  System.SysUtils,
  System.Classes,
  OverbyteIcsWebSocketCli;

type
  ESecureWebSocket = class(Exception);

  TSecureWebSocket = class(TSslWebSocketCli)
  public
    constructor Create(AOwner: TComponent); override;
    // Why there was no answer at all, or '' when the server did answer
    function NoAnswerText: string;
    // For after a connection that did not succeed
    procedure RaiseRefused(const AService: string);
  end;

implementation

uses
  OverbyteIcsTypes;

constructor TSecureWebSocket.Create(AOwner: TComponent);
begin
  inherited;
  CertVerMethod := CertVerWinStore;
end;

function TSecureWebSocket.NoAnswerText: string;
begin
  // ICS makes up a status (404) when there was no answer
  if RcvdHeader.Count > 0 then
    Exit('');
  Result := ReasonPhrase;
  // What follows is about the encryption, which was not the trouble
  if Result.StartsWith('SSL handshake failed') then
    Result := 'no secure connection could be made, or its certificate is not trusted';
  if Result = '' then
    Result := 'there was no answer';
end;

procedure TSecureWebSocket.RaiseRefused(const AService: string);
var
  LNoAnswer: string;
begin
  LNoAnswer := NoAnswerText;
  if LNoAnswer <> '' then
    raise ESecureWebSocket.CreateFmt('%s could not be reached: %s', [AService, LNoAnswer]);
  if StatusCode = 401 then
    raise ESecureWebSocket.CreateFmt('%s did not accept the API key (%s)', [AService, ReasonPhrase]);
  raise ESecureWebSocket.CreateFmt('%s refused the connection (%s)', [AService, ReasonPhrase]);
end;

end.
