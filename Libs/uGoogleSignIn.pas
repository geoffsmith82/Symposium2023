unit uGoogleSignIn;

// Signing in to Google through the browser, for its services that take no key:
// speech recognition, text to speech, translation and face recognition.
// Windows, macOS and Linux.
//
// Start opens the browser and returns. The user signs in there, and the browser
// then comes back to an address on this computer. That address has to be one of
// the "Authorized redirect URIs" of the client in the Google Cloud console.
// What Google gives us for the next time is kept in the settings.

interface

uses
  System.SysUtils,
  System.Classes,
  System.IniFiles,
  REST.Authenticator.EnhancedOAuth;

type
  TGoogleSignIn = class
  private
    FOAuth2: TEnhancedOAuth2Authenticator;
    FSettings: TIniFile;
    FLoaded: string; // the refresh token that the settings had
    FThread: TThread;
    FWaitSeconds: Integer;
    FOnOpenBrowser: TProc<string>;
    FOnFinished: TProc<string>;
    procedure Load;
    procedure Save;
    procedure Finished(const AProblem: string);
  public
    // APort is that of the address on this computer, http://localhost:port/.
    // ASettings is not owned, and may be nil to keep nothing.
    constructor Create(const AClientID, AClientSecret: string; ASettings: TIniFile; APort: Word = 7777);
    destructor Destroy; override;
    // Opens the browser. When the user has signed in there is a token, without
    // the program having to do anything.
    procedure Start;
    // Gives up on a Start that is still waiting
    procedure Stop;
    // Before each request: renews the token when its time is up. Raises when
    // the user has to sign in first.
    procedure Prepare;
    // To authenticate a TRESTClient with
    property OAuth2: TEnhancedOAuth2Authenticator read FOAuth2;
    // How long the user has
    property WaitSeconds: Integer read FWaitSeconds write FWaitSeconds;
    // Instead of the browser of the system. In the thread of Start.
    property OnOpenBrowser: TProc<string> read FOnOpenBrowser write FOnOpenBrowser;
    // With what went wrong, or '' when the user has signed in. Comes from
    // another thread, which may not call Start or Stop, or free this object.
    property OnFinished: TProc<string> read FOnFinished write FOnFinished;
  end;

implementation

uses
  {$IFDEF POSIX}
  Posix.SysStat,
  {$ENDIF}
  System.Net.URLClient,
  System.Net.Socket,
  uBrowserSignIn;

const
  SECTION = 'GoogleAuthentication';
  KEY = 'RefreshToken';

type
  TWaitThread = class(TThread)
  private
    FOwner: TGoogleSignIn;
    FListener: TBrowserListener;
    FState: string;
    function Check(AAnswer: TStrings): string;
  protected
    procedure Execute; override;
  public
    destructor Destroy; override;
  end;

{ TWaitThread }

destructor TWaitThread.Destroy;
begin
  inherited; // waits for Execute
  FListener.Free;
end;

// The user reads the outcome in the browser, so the token is fetched first
function TWaitThread.Check(AAnswer: TStrings): string;
begin
  Result := '';
  if AAnswer.Values['error'] = 'access_denied' then
    Exit('Access was not allowed.');
  if AAnswer.Values['code'] = '' then
    Exit('Google did not let you in: ' + AAnswer.Values['error']);
  try
    FOwner.FOAuth2.AuthCode := AAnswer.Values['code'];
    FOwner.FOAuth2.ChangeAuthCodeToAccesToken;
  except
    on E: Exception do
      Result := E.Message;
  end;
end;

procedure TWaitThread.Execute;
var
  LAnswer: TStringList;
  LEnd: UInt64;
  LProblem: string;
begin
  LAnswer := TStringList.Create;
  try
    try
      LEnd := TThread.GetTickCount64 + UInt64(FOwner.FWaitSeconds) * 1000;
      while True do
      begin
        if Terminated then
          Exit;
        if FListener.Poll(FState, Check, LAnswer) then
          Break;
        if TThread.GetTickCount64 > LEnd then
          raise EBrowserSignInError.CreateFmt('Nobody signed in to Google within %d seconds', [FOwner.FWaitSeconds]);
      end;
      FreeAndNil(FListener); // the port is free for the next one
      LProblem := LAnswer.Values['problem'];
      if LProblem = '' then
        try
          FOwner.Save;
        except
          on E: Exception do
            LProblem := 'You are signed in, but only until the program ends: ' + E.Message;
        end;
    except
      on E: Exception do
        LProblem := E.Message;
    end;
    FreeAndNil(FListener);
    if not Terminated then
      FOwner.Finished(LProblem);
  finally
    LAnswer.Free;
  end;
end;

{ TGoogleSignIn }

constructor TGoogleSignIn.Create(const AClientID, AClientSecret: string; ASettings: TIniFile; APort: Word);
begin
  inherited Create;
  FWaitSeconds := 300;
  FSettings := ASettings;
  FOAuth2 := TEnhancedOAuth2Authenticator.Create(nil);
  FOAuth2.Scope := 'https://www.googleapis.com/auth/cloud-platform';
  // Without the prompt, Google gives a token for the next time only once. Who
  // signs in on a second computer would have to do so again every hour.
  FOAuth2.AuthorizationEndpoint := 'https://accounts.google.com/o/oauth2/v2/auth?access_type=offline&prompt=consent';
  FOAuth2.AccessTokenEndpoint := 'https://oauth2.googleapis.com/token';
  FOAuth2.RedirectionEndpoint := Format('http://localhost:%d/', [APort]);
  FOAuth2.ClientID := AClientID;
  FOAuth2.ClientSecret := AClientSecret;
  Load;
end;

destructor TGoogleSignIn.Destroy;
begin
  Stop;
  FOAuth2.Free;
  inherited;
end;

// Another service of the program may have signed in since
procedure TGoogleSignIn.Load;
var
  LToken: string;
begin
  if not Assigned(FSettings) then
    Exit;
  LToken := FSettings.ReadString(SECTION, KEY, '');
  if (LToken <> '') and (LToken <> FLoaded) then
    FOAuth2.RefreshToken := LToken;
  FLoaded := LToken;
end;

procedure TGoogleSignIn.Save;
begin
  if not Assigned(FSettings) then
    Exit;
  FSettings.WriteString(SECTION, KEY, FOAuth2.RefreshToken);
  FSettings.UpdateFile; // only Windows writes it at once
  {$IFDEF POSIX}
  // Who has this token can use the account, so it is not for other users
  chmod(MarshaledAString(UTF8String(FSettings.FileName)), S_IRUSR or S_IWUSR);
  {$ENDIF}
  FLoaded := FOAuth2.RefreshToken;
end;

procedure TGoogleSignIn.Finished(const AProblem: string);
begin
  if Assigned(FOnFinished) then
    FOnFinished(AProblem);
end;

procedure TGoogleSignIn.Start;
var
  LThread: TWaitThread;
  LRedirect: TURI;
begin
  Stop;
  if FOAuth2.ClientID = '' then
    raise EBrowserSignInError.Create('Signing in to Google needs a client ID');
  LRedirect := TURI.Create(FOAuth2.RedirectionEndpoint);
  LThread := TWaitThread.Create(True);
  try
    LThread.FOwner := Self;
    LThread.FState := RandomText;
    try
      LThread.FListener := TBrowserListener.Create(LRedirect.Port, LRedirect.Path);
    except
      on E: ESocketError do
        raise EBrowserSignInError.CreateFmt('Port %d is needed for signing in, and another program has it', [LRedirect.Port]);
    end;
    FOAuth2.LocalState := LThread.FState;
    FOAuth2.CodeVerifier := RandomText;
  except
    LThread.Free;
    raise;
  end;
  FThread := LThread;
  FThread.Start;
  try
    if Assigned(FOnOpenBrowser) then
      FOnOpenBrowser(FOAuth2.AuthorizationRequestURI)
    else
      OpenSystemBrowser(FOAuth2.AuthorizationRequestURI);
  except
    Stop;
    raise;
  end;
end;

procedure TGoogleSignIn.Stop;
begin
  if not Assigned(FThread) then
    Exit;
  FThread.Terminate;
  FreeAndNil(FThread); // waits for it
end;

procedure TGoogleSignIn.Prepare;
begin
  if FOAuth2.NeedsToken then
    Load;
  FOAuth2.RefreshAccessTokenIfRequired;
end;

end.
