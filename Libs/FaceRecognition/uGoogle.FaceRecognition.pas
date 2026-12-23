unit uGoogle.FaceRecognition;

interface

uses
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.NetEncoding,
  System.Net.URLClient,
  System.IniFiles,
  REST.Client,
  REST.Types,
  uBaseFaceRecognition,
  REST.Authenticator.EnhancedOAuth,
  IdHTTPServer,
  IdCustomHTTPServer,
  IdHTTPHeaderInfo,
  Winapi.ShellAPI,
  IdContext
  ;

type
  TGoogleFaceRecognition = class(TBaseFaceRecognition)
  strict private
    function Base64EncodedStream(stream: TStream): string;
  strict private
    FOAuth2 : TEnhancedOAuth2Authenticator;
    FHTTPServer : TIdHttpServer;
    FSettings : TIniFile;
    FSecretKey : string;
    procedure IdHTTPServer1CommandGet(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
  private
    // Finds faces in the image that AImage describes, and frees AImage
    function Annotate(AImage: TJSONObject): string;
  public
    function DetectFacesFromURL(imageUrl: string): string; override;
    function DetectFacesFromStream(imageStream: TStream): string; override;
    function DetectFacesFromFile(imageFilename: string): string; override;
    procedure Authenticate;
    constructor Create(const AClientID, AClientSecret: string; const AHost: string; ASettings : TIniFile);
    destructor Destroy; override;
    property OAuth2: TEnhancedOAuth2Authenticator read FOAuth2;
  end;

implementation



{ TGoogleFaceRecognition }

constructor TGoogleFaceRecognition.Create(const AClientID, AClientSecret: string; const AHost: string; ASettings : TIniFile);
begin
  inherited Create(AClientID, AHost);
  if FHost = '' then
    FHost := 'https://vision.googleapis.com';
  FSecretKey := AClientSecret;
  FSettings := ASettings;
  FOAuth2 := TEnhancedOAuth2Authenticator.Create(nil);
  FOAuth2.Scope := 'https://www.googleapis.com/auth/cloud-platform';
  FOAuth2.AuthorizationEndpoint := 'https://accounts.google.com/o/oauth2/v2/auth?access_type=offline';
  FOAuth2.AccessTokenEndpoint := 'https://oauth2.googleapis.com/token';
  FOAuth2.RedirectionEndpoint := 'http://localhost:7777/';
  FOAuth2.ClientID := AClientID;
  FOAuth2.ClientSecret := AClientSecret;
  FOAuth2.RefreshToken := FSettings.ReadString('GoogleAuthentication', 'RefreshToken', '');
  FHTTPServer := TIdHttpServer.Create;
  FHTTPServer.DefaultPort := 7777;
  FHTTPServer.OnCommandGet := IdHTTPServer1CommandGet;
end;

destructor TGoogleFaceRecognition.Destroy;
begin
  FOAuth2.Free;
  FHTTPServer.Free;
  inherited;
end;

procedure TGoogleFaceRecognition.IdHTTPServer1CommandGet(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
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

procedure TGoogleFaceRecognition.Authenticate;
begin
  FHTTPServer.Active := True;
  ShellExecute(0, 'OPEN', PChar(FOAuth2.AuthorizationRequestURI), nil, nil, 0);
end;

function TGoogleFaceRecognition.Base64EncodedStream(stream: TStream):string;
var
  mem : TStringStream;
begin
  mem := nil;
  Result := '';
  try
    mem := TStringStream.Create;
    if TNetEncoding.Base64String.Encode(stream, mem) > 0 then
    begin
      Result := mem.DataString;
    end;
  finally
    FreeAndNil(mem);
  end;
end;

function TGoogleFaceRecognition.DetectFacesFromFile(imageFilename: string): string;
var
  fs : TFileStream;
begin
  fs := TFileStream.Create(imageFilename, fmOpenRead);
  try
    Result := DetectFacesFromStream(fs);
  finally
    FreeAndNil(fs);
  end;
end;

function TGoogleFaceRecognition.DetectFacesFromStream(imageStream: TStream): string;
begin
  Result := Annotate(TJSONObject.Create.AddPair('content', Base64EncodedStream(imageStream)));
end;

function TGoogleFaceRecognition.DetectFacesFromURL(imageUrl: string): string;
begin
  Result := Annotate(TJSONObject.Create.AddPair('source',
    TJSONObject.Create.AddPair('imageUri', imageUrl)));
end;

function TGoogleFaceRecognition.Annotate(AImage: TJSONObject): string;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LBody: TJSONObject;
  LReply: TJSONValue;
  LError: string;
begin
  LClient := nil;
  LReply := nil;
  LBody := TJSONObject.Create;
  try
    LBody.AddPair('requests', TJSONArray.Create(TJSONObject.Create
      .AddPair('image', AImage)
      .AddPair('features', TJSONArray.Create(TJSONObject.Create
        .AddPair('type', 'FACE_DETECTION')
        .AddPair('maxResults', TJSONNumber.Create(10))))));

    LClient := TRESTClient.Create(FHost);
    LRequest := TRESTRequest.Create(LClient);
    LResponse := TRESTResponse.Create(LClient);
    LRequest.Client := LClient;
    LRequest.Response := LResponse;
    LRequest.Method := rmPOST;
    LRequest.Resource := '/v1/images:annotate';
    FOAuth2.RefreshAccessTokenIfRequired;
    LClient.Authenticator := FOAuth2;
    LRequest.AddBody(LBody.ToJSON, TRESTContentType.ctAPPLICATION_JSON);
    LRequest.Execute;
    Result := LResponse.Content;
    if (LResponse.StatusCode < 200) or (LResponse.StatusCode > 299) then
      raise Exception.CreateFmt('Google Vision: %d %s', [LResponse.StatusCode, Result]);

    // A picture that could not be used is reported in the reply to its request
    LReply := TJSONObject.ParseJSONValue(Result);
    if Assigned(LReply) and LReply.TryGetValue<string>('responses[0].error.message', LError) then
      raise Exception.Create('Google Vision: ' + LError);
  finally
    LReply.Free;
    LClient.Free; // and what it owns
    LBody.Free;
  end;
end;

end.
