unit uTranslate.Google;

interface

uses
  System.Generics.Collections,
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IniFiles,
  System.Net.URLClient,
  ShellApi,
  REST.Types,
  REST.Client,
  REST.Authenticator.EnhancedOAuth,
  IdHTTPServer,
  IdCustomHTTPServer,
  IdHTTPHeaderInfo,
  IdContext,
  uTranslate
  ;

type
  TGoogleTranslate = class(TBaseTranslate)
  strict private
    FOAuth2 : TEnhancedOAuth2Authenticator;
    FHTTPServer : TIdHttpServer;
    FSettings : TIniFile;
    procedure IdHTTPServer1CommandGet(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
  private
    FRESTClient: TRESTClient;
    FRESTRequest: TRESTRequest;
    FRESTResponse: TRESTResponse;
    FAPIKey: string;
    FAPISecret: string;
    function GetBaseURL: string;
    procedure SetBaseURL(const AValue: string);
  public
    constructor Create(const APIKey: string; const APISecret: string; Settings: TiniFile);
    destructor Destroy; override;
    function Translate(const SourceText: string; const toLang: string; const fromLang: string): string; override;
    function FromLanguages: TObjectList<TLanguageInfo>; override;
    function ToLanguages: TObjectList<TLanguageInfo>; override;
    procedure Authenticate;
    property BaseURL: string read GetBaseURL write SetBaseURL;
    property OAuth2: TEnhancedOAuth2Authenticator read FOAuth2;
  end;

implementation

uses
  uTranslate.LanguageCodes
  ;

function TGoogleTranslate.GetBaseURL: string;
begin
  Result := FRESTClient.BaseURL;
end;

procedure TGoogleTranslate.SetBaseURL(const AValue: string);
begin
  FRESTClient.BaseURL := AValue;
end;

procedure TGoogleTranslate.Authenticate;
begin
  FHTTPServer.Active := True;
  ShellExecute(0, 'OPEN', PChar(FOAuth2.AuthorizationRequestURI), nil, nil, 0);
end;

constructor TGoogleTranslate.Create(const APIKey: string; const APISecret: string; Settings: TiniFile);
begin
  inherited Create('');
  FAPIKey := APIKey;
  FAPISecret := APISecret;

  // Create a new REST client and set the base URL to the Google Translate API endpoint
  FRESTClient := TRESTClient.Create(nil);
  FRESTClient.BaseURL := 'https://translation.googleapis.com';

  // Create a new REST request and set its parameters
  FRESTRequest := TRESTRequest.Create(nil);
  FRESTRequest.Method := rmPOST;
  FRESTRequest.Client := FRESTClient;

  // Create a new REST response adapter
  FRESTResponse := TRESTResponse.Create(nil);
  FRESTResponse.ContentType := 'application/json';

  FOAuth2 := TEnhancedOAuth2Authenticator.Create(nil);
  FOAuth2.Scope := 'https://www.googleapis.com/auth/cloud-platform';
  FOAuth2.AuthorizationEndpoint := 'https://accounts.google.com/o/oauth2/v2/auth?access_type=offline';
  FOAuth2.AccessTokenEndpoint := 'https://oauth2.googleapis.com/token';
  FOAuth2.RedirectionEndpoint := 'http://localhost:7777/';
  FOAuth2.ClientID := FAPIKey;
  FOAuth2.ClientSecret := FAPISecret;
  FSettings := Settings;
  FOAuth2.RefreshToken := FSettings.ReadString('GoogleAuthentication', 'RefreshToken', '');
  FHTTPServer := TIdHttpServer.Create;
  FHTTPServer.DefaultPort := 7777;
  FHTTPServer.OnCommandGet := IdHTTPServer1CommandGet;
  FHTTPServer.Active := False;
end;

destructor TGoogleTranslate.Destroy;
begin
  FreeAndNil(FOAuth2);
  FreeAndNil(FHTTPServer);
  FreeAndNil(FRESTResponse);
  FreeAndNil(FRESTRequest);
  FreeAndNil(FRESTClient);
  inherited;
end;

function TGoogleTranslate.FromLanguages: TObjectList<TLanguageInfo>;
var
  LResponseJson: TJSONObject;
  LLanguagesArray: TJSONArray;
  LDataJson : TJSONObject;
  I: Integer;
  LLangInfo : TLanguageInfo;
begin
  FRESTRequest.ResetToDefaults;
  FRESTRequest.Resource := '/language/translate/v2/languages';

  FRESTClient.Authenticator := FOAuth2;
  FOAuth2.RefreshAccessTokenIfRequired;

  FRESTRequest.Client := FRESTClient;
  FRESTRequest.Response := FRESTResponse;
  FRESTRequest.Execute;

  LResponseJson := FRESTResponse.JSONValue  as TJSONObject;
  LDataJson := (LResponseJson.GetValue('data') as TJSONObject);
  LLanguagesArray := LDataJson.GetValue('languages') as TJSONArray;
  FFromLanguages.Clear;

  LLangInfo := TLanguageInfo.Create;
  LLangInfo.LanguageName := 'auto';
  LLangInfo.LanguageCode := 'auto';
  FFromLanguages.Add(LLangInfo);


  for I := 0 to LLanguagesArray.Count - 1 do
  begin
    LLangInfo := TLanguageInfo.Create;
    LLangInfo.LanguageCode := LLanguagesArray.Items[I].GetValue<string>('language');
    LLangInfo.LanguageName := GetLanguageNameFromCode(LLangInfo.LanguageCode);
    FFromLanguages.Add(LLangInfo);
  end;
  Result := FFromLanguages;
end;

procedure TGoogleTranslate.IdHTTPServer1CommandGet(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
var
  LCode: string;
  LURL : TURI;
begin
  if ARequestInfo.QueryParams = '' then
    Exit;
  LURL := TURI.Create('https://localhost/?' + ARequestInfo.QueryParams);
  try
    LCode := LURL.ParameterByName['code'];
  except
    Exit;
  end;
  FOAuth2.AuthCode := LCode;
  FOAuth2.ChangeAuthCodeToAccesToken;

  FSettings.WriteString('GoogleAuthentication', 'RefreshToken', FOAuth2.RefreshToken);
end;

function TGoogleTranslate.ToLanguages: TObjectList<TLanguageInfo>;
var
  LResponseJson: TJSONObject;
  LLanguagesArray: TJSONArray;
  LDataJson : TJSONObject;
  I: Integer;
  LLangInfo : TLanguageInfo;
begin
  FRESTRequest.ResetToDefaults;
  FRESTRequest.Resource := '/language/translate/v2/languages';

  FRESTClient.Authenticator := FOAuth2;
  FOAuth2.RefreshAccessTokenIfRequired;

  FRESTRequest.Client := FRESTClient;
  FRESTRequest.Response := FRESTResponse;
  FRESTRequest.Execute;

  LResponseJson := FRESTResponse.JSONValue  as TJSONObject;
  LDataJson := (LResponseJson.GetValue('data') as TJSONObject);
  LLanguagesArray := LDataJson.GetValue('languages') as TJSONArray;
  FToLanguages.Clear;


  for I := 0 to LLanguagesArray.Count - 1 do
  begin
    LLangInfo := TLanguageInfo.Create;
    LLangInfo.LanguageCode := LLanguagesArray.Items[I].GetValue<string>('language');
    LLangInfo.LanguageName := GetLanguageNameFromCode(LLangInfo.LanguageCode);
    FToLanguages.Add(LLangInfo);
  end;
  Result := FToLanguages;
end;

function TGoogleTranslate.Translate(const SourceText: string; const toLang: string; const fromLang: string): string;
var
  LJsonRequest : TJSONObject;
  LReply : TJSONValue;
begin
  FRESTClient.Authenticator := FOAuth2;
  FOAuth2.RefreshAccessTokenIfRequired;

  FRESTRequest.Params.Clear;
  FRESTRequest.ClearBody;
  FRESTRequest.Client := FRESTClient;
  FRESTRequest.Response := FRESTResponse;
  FRESTRequest.Method := rmPOST;
  FRESTRequest.Resource := '/language/translate/v2';

  LJsonRequest := TJSONObject.Create;
  try
    LJsonRequest.AddPair('q', SourceText);
    LJsonRequest.AddPair('target', toLang);
    // The language is detected when "source" is left out
    if (fromLang <> '') and not SameText(fromLang, 'auto') then
      LJsonRequest.AddPair('source', fromLang);
    LJsonRequest.AddPair('format', 'text'); // or it is treated as HTML
    FRESTRequest.AddBody(LJsonRequest.ToJSON, ctAPPLICATION_JSON);
  finally
    LJsonRequest.Free;
  end;
  FRESTRequest.Execute;
  if (FRESTResponse.StatusCode < 200) or (FRESTResponse.StatusCode > 299) then
    raise Exception.CreateFmt('Google Translate: %d %s', [FRESTResponse.StatusCode, FRESTResponse.Content]);

  LReply := TJSONObject.ParseJSONValue(FRESTResponse.Content);
  try
    if Assigned(LReply) then
      Result := LReply.GetValue<string>('data.translations[0].translatedText', '')
    else
      Result := '';
  finally
    LReply.Free;
  end;
end;

end.
