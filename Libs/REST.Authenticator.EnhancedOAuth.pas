unit REST.Authenticator.EnhancedOAuth;

interface

uses
    System.SysUtils
  , REST.Authenticator.OAuth
  ;

type
  TEnhancedOAuth2Authenticator = class (TOAuth2Authenticator)
  private
    procedure RequestAccessToken;
    procedure GetTokens(const AFields: TArray<string>);
  public
    IDToken : string;
    // When it is set, signing in uses PKCE
    CodeVerifier : string;
    procedure ChangeAuthCodeToAccesToken;
    // Whether there is no access token, or its time is up
    function NeedsToken: Boolean;
    procedure RefreshAccessTokenIfRequired;
    function AuthorizationRequestURI: string;
  end;

implementation

uses
    System.NetEncoding
  , System.Net.URLClient
  , System.DateUtils
  , REST.Client
  , REST.Consts
  , REST.Types
  , uBrowserSignIn
  ;


const
  SClientIDNeeded = 'An ClientID is needed before a token can be requested';
  SRefreshTokenNeeded = 'An Refresh Token is needed before an Access Token can be requested';
  SSignInAgain = 'The sign-in is not valid any more. Please sign in again.';
  SNoToken = 'There was no token in the reply (%d). %s %s';

function TEnhancedOAuth2Authenticator.AuthorizationRequestURI: string;
var
  uri : TURI;
begin
  uri := TURI.Create(AuthorizationEndpoint);
  uri.AddParameter('response_type', OAuth2ResponseTypeToString(ResponseType));
  if ClientID <> '' then
    uri.AddParameter('client_id', ClientID);
  if RedirectionEndpoint <> '' then
    uri.AddParameter('redirect_uri', RedirectionEndpoint);
  if Scope <> '' then
    uri.AddParameter('scope', Scope);
  if LocalState <> '' then
    uri.AddParameter('state', LocalState);
  if CodeVerifier <> '' then
  begin
    uri.AddParameter('code_challenge', CodeChallenge(CodeVerifier));
    uri.AddParameter('code_challenge_method', 'S256');
  end;

  Result := uri.ToString;
end;

function TEnhancedOAuth2Authenticator.NeedsToken: Boolean;
begin
  Result := AccessTokenExpiry < IncMinute(Now); // it has to last for the request
end;

procedure TEnhancedOAuth2Authenticator.RefreshAccessTokenIfRequired;
begin
  if NeedsToken then
    RequestAccessToken;
end;

// AFields is name, value, name, value... Those that are empty are left out.
procedure TEnhancedOAuth2Authenticator.GetTokens(const AFields: TArray<string>);
var
  LClient: TRestClient;
  LRequest: TRESTRequest;
  LBody: TRESTRequestParameter;
  LToken, LError: string;
  LSeconds: Integer;
  LForm: string;
  I: Integer;
begin
  LClient := TRestClient.Create(AccessTokenEndpoint);
  try
    LRequest := TRESTRequest.Create(LClient); // The LClient now "owns" the Request and will free it.
    LRequest.Method := TRESTRequestMethod.rmPOST;

    LForm := '';
    for I := 0 to Length(AFields) div 2 - 1 do
      if AFields[I * 2 + 1] <> '' then // TURI would leave a + as it is, which means a space
        LForm := LForm + '&' + AFields[I * 2] + '=' + TNetEncoding.URL.Encode(AFields[I * 2 + 1],
          [Ord('+'), Ord('&'), Ord('='), Ord('/'), Ord('#'), Ord('?')], [TURLEncoding.TEncodeOption.EncodePercent]);
    LBody := LRequest.Params.AddItem;
    LBody.Value := LForm.Substring(1);
    LBody.Kind := pkREQUESTBODY;
    LBody.Options := [poDoNotEncode];
    LBody.ContentType := TRESTContentType.ctAPPLICATION_X_WWW_FORM_URLENCODED;

    LRequest.Execute;

    if not LRequest.Response.GetSimpleValue('access_token', LToken) or (LToken = '') then
    begin
      if not LRequest.Response.GetSimpleValue('error', LError) then
        LError := '';
      if LError = 'invalid_grant' then
        raise EOAuth2Exception.Create(SSignInAgain);
      if not LRequest.Response.GetSimpleValue('error_description', LToken) then
        LToken := '';
      raise EOAuth2Exception.Create(Trim(Format(SNoToken, [LRequest.Response.StatusCode, LError, LToken])));
    end;
    AccessToken := LToken;
    if LRequest.Response.GetSimpleValue('refresh_token', LToken) then
      RefreshToken := LToken;
    // The ancestor does not have this one
    if LRequest.Response.GetSimpleValue('id_token', LToken) then
      IDToken := LToken;

    // detect token-type. this is important for how using it later
    if LRequest.Response.GetSimpleValue('token_type', LToken) then
      TokenType := OAuth2TokenTypeFromString(LToken);

    // if provided by the service, the field "expires_in" contains
    // the number of seconds an access-token will be valid
    if LRequest.Response.GetSimpleValue('expires_in', LToken) then
    begin
      LSeconds := StrToIntDef(LToken, -1);
      if LSeconds > -1 then
        AccessTokenExpiry := IncSecond(Now, LSeconds)
      else
        AccessTokenExpiry := 0.0;
    end;

    // An authentication-code may only be used once
    AuthCode := '';
  finally
    LClient.Free;
  end;
end;

procedure TEnhancedOAuth2Authenticator.RequestAccessToken;
begin
  if ClientID = '' then
    raise EOAuth2Exception.Create(SClientIDNeeded);
  if RefreshToken = '' then
    raise EOAuth2Exception.Create(SRefreshTokenNeeded);
  GetTokens(['grant_type', 'refresh_token', 'refresh_token', RefreshToken, 'client_id', ClientID,
    'client_secret', ClientSecret]);
end;

procedure TEnhancedOAuth2Authenticator.ChangeAuthCodeToAccesToken;
begin
  if AuthCode = '' then
    raise EOAuth2Exception.Create(SAuthorizationCodeNeeded);
  GetTokens(['grant_type', 'authorization_code', 'code', AuthCode, 'client_id', ClientID,
    'client_secret', ClientSecret, 'redirect_uri', RedirectionEndpoint, 'code_verifier', CodeVerifier]);
end;

end.
