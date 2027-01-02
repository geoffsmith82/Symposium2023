unit Test.GoogleSignIn;

// Signing in to Google through the browser. The tests are the browser, and a
// server on this computer is Google.

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IniFiles,
  System.SyncObjs,
  System.Net.HttpClient,
  Test.LocalServer,
  uGoogleSignIn;

type
  [TestFixture]
  TGoogleSignInTests = class
  private
    FGoogle: TLocalServer;
    FReply: string;
    FReplyStatus: Integer;
    FFile: string;
    FSettings: TIniFile;
    FSignIn: TGoogleSignIn;
    FHttp: THTTPClient;
    FDone: TEvent;
    FURL, FProblem: string;
    procedure Prepare(ASignIn: TGoogleSignIn);
    function Asked(const AName: string): string;
    // Comes back from Google with these fields, and returns the page
    function Return(const AQuery: string): string;
    function ReturnCode: string;
    procedure WaitUntilDone;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure User_Signs_In;
    [Test] procedure Token_Is_Kept_For_The_Next_Time;
    [Test] procedure Answers_Of_Others_Are_Ignored;
    [Test] procedure User_May_Refuse;
    [Test] procedure Page_Says_What_Went_Wrong;
    [Test] procedure Nobody_Signs_In;
    [Test] procedure Waiting_Can_Be_Given_Up;
    [Test] procedure Second_Start_Takes_Over;
    [Test] procedure Port_May_Be_Taken;
    [Test] procedure Browser_May_Not_Open;
    [Test] procedure Client_Id_Is_Needed;
    [Test] procedure Old_Sign_In_Is_Renewed_Or_Refused;
    [Test] procedure Services_Share_A_Sign_In;
    [Test] procedure Every_Service_Signs_In;
  end;

implementation

uses
  {$IFDEF POSIX}
  Posix.SysStat,
  {$ENDIF}
  System.IOUtils,
  System.DateUtils,
  System.NetEncoding,
  System.Net.URLClient,
  REST.Authenticator.OAuth,
  uBrowserSignIn,
  uSTT.Google,
  uTTS.GoogleSpeech,
  uTranslate.Google,
  uGoogle.FaceRecognition;

function FreePort: Word;
var
  LListener: TBrowserListener;
begin
  LListener := TBrowserListener.Create(0, '/');
  try
    Result := LListener.Port;
  finally
    LListener.Free;
  end;
end;

// Of an address or a form, as it was before it was encoded
function FieldOf(const AURL, AName: string): string;
begin
  Result := TNetEncoding.URL.Decode(TURI.Create(AURL).ParameterByName[AName]);
end;

procedure TGoogleSignInTests.Setup;
begin
  FReplyStatus := 200;
  FReply := '{"access_token":"access-1","refresh_token":"1//refresh","expires_in":3599,"token_type":"Bearer"}';
  FGoogle := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := FReplyStatus;
      Result := FReply;
    end);
  FFile := TPath.Combine(TPath.GetTempPath, 'google' + TGUID.NewGuid.ToString + '.ini');
  FSettings := TIniFile.Create(FFile);
  FDone := TEvent.Create;
  FHttp := THTTPClient.Create;
  FHttp.HandleRedirects := False;
  FURL := '';
  FProblem := '-';
  FSignIn := TGoogleSignIn.Create('my id', 'my secret', FSettings, FreePort);
  Prepare(FSignIn);
end;

procedure TGoogleSignInTests.TearDown;
begin
  FreeAndNil(FSignIn);
  FreeAndNil(FHttp);
  FreeAndNil(FDone);
  FreeAndNil(FSettings);
  FreeAndNil(FGoogle);
  System.SysUtils.DeleteFile(FFile); // most tests have none
end;

procedure TGoogleSignInTests.Prepare(ASignIn: TGoogleSignIn);
begin
  ASignIn.OAuth2.AccessTokenEndpoint := FGoogle.URL + '/token';
  ASignIn.OnOpenBrowser :=
    procedure(AURL: string)
    begin
      FURL := AURL;
    end;
  ASignIn.OnFinished :=
    procedure(AProblem: string)
    begin
      FProblem := AProblem;
      FDone.SetEvent;
    end;
end;

function TGoogleSignInTests.Asked(const AName: string): string;
begin
  Result := FieldOf(FURL, AName);
end;

function TGoogleSignInTests.Return(const AQuery: string): string;
begin
  Result := FHttp.Get(Asked('redirect_uri').Replace('localhost', '127.0.0.1') + '?' + AQuery).ContentAsString;
end;

function TGoogleSignInTests.ReturnCode: string;
begin
  Result := Return('state=' + Asked('state') + '&code=4%2F0Ab%2Bc&scope=x');
end;

procedure TGoogleSignInTests.WaitUntilDone;
begin
  Assert.IsTrue(FDone.WaitFor(10000) = wrSignaled, 'it is not finished');
end;

procedure TGoogleSignInTests.User_Signs_In;
var
  LForm: string;
  LChar: Char;
begin
  FSignIn.Start;
  Assert.StartsWith('https://accounts.google.com/o/oauth2/v2/auth?', FURL);
  Assert.AreEqual('my id', Asked('client_id'));
  Assert.AreEqual('code', Asked('response_type'));
  Assert.AreEqual('offline', Asked('access_type'));
  Assert.AreEqual('consent', Asked('prompt'), 'or there is nothing for the next time');
  Assert.AreEqual('https://www.googleapis.com/auth/cloud-platform', Asked('scope'));
  Assert.AreEqual('S256', Asked('code_challenge_method'));
  Assert.AreEqual(43, Asked('state').Length);
  for LChar in FURL do // OpenSystemBrowser refuses others
    Assert.IsTrue(CharInSet(LChar, ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~', ':', '/', '?', '=', '&', '%', '+']), FURL);

  Assert.Contains(ReturnCode, 'You can go back to the program');
  WaitUntilDone;
  Assert.AreEqual('', FProblem);
  LForm := 'http://x/?' + FGoogle.Body(0);
  Assert.AreEqual('authorization_code', FieldOf(LForm, 'grant_type'));
  Assert.AreEqual('4/0Ab+c', FieldOf(LForm, 'code'));
  Assert.AreEqual('my secret', FieldOf(LForm, 'client_secret'));
  Assert.AreEqual(Asked('redirect_uri'), FieldOf(LForm, 'redirect_uri'));
  Assert.AreEqual(Asked('code_challenge'), CodeChallenge(FieldOf(LForm, 'code_verifier')));
  Assert.AreEqual('access-1', FSignIn.OAuth2.AccessToken);
  FSignIn.Prepare;
  Assert.AreEqual(1, FGoogle.CountOf('POST'), 'it is still good');
end;

procedure TGoogleSignInTests.Token_Is_Kept_For_The_Next_Time;
var
  LSettings: TIniFile;
  {$IFDEF POSIX}
  LStat: _stat;
  {$ENDIF}
begin
  FSignIn.Start;
  ReturnCode;
  WaitUntilDone;
  // In the file, and not only in memory
  LSettings := TIniFile.Create(FFile);
  try
    Assert.AreEqual('1//refresh', LSettings.ReadString('GoogleAuthentication', 'RefreshToken', ''));
  finally
    LSettings.Free;
  end;
  {$IFDEF POSIX}
  Assert.AreEqual(0, stat(MarshaledAString(UTF8String(FFile)), LStat));
  Assert.AreEqual(S_IRUSR or S_IWUSR, Integer(LStat.st_mode and $1FF), 'for nobody else');
  {$ENDIF}
end;

procedure TGoogleSignInTests.Answers_Of_Others_Are_Ignored;
begin
  FSignIn.Start;
  Assert.Contains(Return('code=stolen'), 'not the sign-in');
  Assert.Contains(Return('code=stolen&state=x'), 'not the sign-in');
  Assert.AreEqual(0, FGoogle.CountOf('POST'));
  Assert.AreEqual('-', FProblem);
  ReturnCode;
  WaitUntilDone;
  Assert.AreEqual('', FProblem);
end;

procedure TGoogleSignInTests.User_May_Refuse;
begin
  FSignIn.Start;
  Assert.Contains(Return('error=access_denied&state=' + Asked('state')), 'Access was not allowed');
  WaitUntilDone;
  Assert.AreEqual('Access was not allowed.', FProblem);
  Assert.AreEqual(0, FGoogle.CountOf('POST'));
end;

procedure TGoogleSignInTests.Page_Says_What_Went_Wrong;
var
  LPage: string;
begin
  FReplyStatus := 401;
  FReply := '{"error":"invalid_client","error_description":"Wrong <secret>"}';
  FSignIn.Start;
  LPage := ReturnCode;
  Assert.Contains(LPage, 'You are not signed in');
  Assert.Contains(LPage, 'Wrong &lt;secret&gt;');
  WaitUntilDone;
  Assert.Contains(FProblem, '(401). invalid_client Wrong <secret>');
  Assert.AreEqual('', FSettings.ReadString('GoogleAuthentication', 'RefreshToken', ''));
end;

procedure TGoogleSignInTests.Nobody_Signs_In;
begin
  FSignIn.WaitSeconds := 0;
  FSignIn.Start;
  WaitUntilDone;
  Assert.Contains(FProblem, 'Nobody signed in');
end;

procedure TGoogleSignInTests.Waiting_Can_Be_Given_Up;
begin
  FSignIn.Start;
  FSignIn.Stop;
  Assert.AreEqual('-', FProblem, 'who gives up knows that');
  Assert.WillRaise(procedure begin ReturnCode end, ENetHTTPClientException);
  FSignIn.Start; // and is freed while it waits
end;

procedure TGoogleSignInTests.Second_Start_Takes_Over;
var
  LFirst: string;
begin
  FSignIn.Start;
  LFirst := Asked('state');
  FSignIn.Start;
  Assert.Contains(Return('code=c&state=' + LFirst), 'not the sign-in');
  ReturnCode;
  WaitUntilDone;
  Assert.AreEqual('', FProblem);
end;

procedure TGoogleSignInTests.Port_May_Be_Taken;
var
  LListener: TBrowserListener;
begin
  LListener := TBrowserListener.Create(0, '/');
  try
    FSignIn.OAuth2.RedirectionEndpoint := Format('http://localhost:%d/', [LListener.Port]);
    Assert.WillRaiseWithMessageRegex(procedure begin FSignIn.Start end, EBrowserSignInError, 'another program has it');
    Assert.AreEqual('', FURL);
  finally
    LListener.Free;
  end;
end;

procedure TGoogleSignInTests.Browser_May_Not_Open;
begin
  FSignIn.OnOpenBrowser :=
    procedure(AURL: string)
    begin
      FURL := AURL;
      raise EBrowserSignInError.Create('no browser');
    end;
  Assert.WillRaiseWithMessage(procedure begin FSignIn.Start end, EBrowserSignInError, 'no browser');
  Assert.WillRaise(procedure begin ReturnCode end, ENetHTTPClientException, 'nobody listens any more');
end;

procedure TGoogleSignInTests.Client_Id_Is_Needed;
begin
  FSignIn.OAuth2.ClientID := '';
  Assert.WillRaiseWithMessageRegex(procedure begin FSignIn.Start end, EBrowserSignInError, 'client ID');
end;

procedure TGoogleSignInTests.Old_Sign_In_Is_Renewed_Or_Refused;
begin
  Assert.WillRaise(procedure begin FSignIn.Prepare end, EOAuth2Exception, 'not signed in');
  Assert.AreEqual(0, FGoogle.CountOf('POST'));
  FSignIn.OAuth2.RefreshToken := 'old';
  FReply := '{"access_token":"access-2","expires_in":3599,"token_type":"Bearer"}';
  FSignIn.Prepare;
  Assert.Contains(FGoogle.Body(0), 'grant_type=refresh_token&refresh_token=old&');
  Assert.AreEqual('access-2', FSignIn.OAuth2.AccessToken);
  Assert.AreEqual('old', FSignIn.OAuth2.RefreshToken, 'it stays');
  // Google has enough of it
  FSignIn.OAuth2.AccessTokenExpiry := IncSecond(Now, 10);
  FReplyStatus := 400;
  FReply := '{"error":"invalid_grant","error_description":"Token has been expired or revoked."}';
  Assert.WillRaiseWithMessageRegex(procedure begin FSignIn.Prepare end, EOAuth2Exception, 'sign in again');
end;

procedure TGoogleSignInTests.Services_Share_A_Sign_In;
var
  LOther: TGoogleSignIn;
begin
  LOther := TGoogleSignIn.Create('my id', 'my secret', FSettings);
  try
    Prepare(LOther);
    FSignIn.Start;
    ReturnCode;
    WaitUntilDone;
    LOther.Prepare; // it was made before there was a sign-in
    Assert.Contains(FGoogle.Body(1), 'refresh_token=1%2F%2Frefresh');
  finally
    LOther.Free;
  end;
end;

procedure TGoogleSignInTests.Every_Service_Signs_In;

  procedure Check(ASignIn: TGoogleSignIn; APort: Integer; const AStart: TProc);
  begin
    // The user has registered these addresses
    Assert.AreEqual(Format('http://localhost:%d/', [APort]), ASignIn.OAuth2.RedirectionEndpoint);
    Assert.AreEqual('my id', ASignIn.OAuth2.ClientID);
    Assert.AreEqual('my secret', ASignIn.OAuth2.ClientSecret);
    ASignIn.OAuth2.RedirectionEndpoint := Format('http://localhost:%d/', [FreePort]);
    Prepare(ASignIn);
    FDone.ResetEvent;
    FProblem := '-';
    AStart();
    ReturnCode;
    WaitUntilDone;
    Assert.AreEqual('', FProblem);
    Assert.AreEqual('access-1', ASignIn.OAuth2.AccessToken);
  end;

var
  LSpeech: TGoogleSpeechToText;
  LVoice: TGoogleSpeechService;
  LTranslate: TGoogleTranslate;
  LFaces: TGoogleFaceRecognition;
begin
  LVoice := nil;
  LTranslate := nil;
  LFaces := nil;
  LSpeech := TGoogleSpeechToText.Create('my id', 'my secret', '', '', FSettings);
  try
    LVoice := TGoogleSpeechService.Create('my id', 'my secret', '', '', FSettings);
    LTranslate := TGoogleTranslate.Create('my id', 'my secret', FSettings);
    LFaces := TGoogleFaceRecognition.Create('my id', 'my secret', '', FSettings);
    Check(LSpeech.SignIn, 7777, LSpeech.Authenticate);
    Check(LVoice.SignIn, 7779, LVoice.Authenticate);
    Check(LTranslate.SignIn, 7777, LTranslate.Authenticate);
    Check(LFaces.SignIn, 7777, LFaces.Authenticate);
  finally
    LSpeech.Free;
    LVoice.Free;
    LTranslate.Free;
    LFaces.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TGoogleSignInTests);

end.
