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
  uGoogleSignIn
  ;

type
  TGoogleFaceRecognition = class(TBaseFaceRecognition)
  strict private
    function Base64EncodedStream(stream: TStream): string;
  strict private
    FSignIn : TGoogleSignIn;
    FSecretKey : string;
    function GetOAuth2: TEnhancedOAuth2Authenticator;
  private
    // Finds faces in the image that AImage describes, and frees AImage
    function Annotate(AImage: TJSONObject): string;
  public
    function DetectFacesFromURL(imageUrl: string): string; override;
    function DetectFacesFromStream(imageStream: TStream): string; override;
    function DetectFacesFromFile(imageFilename: string): string; override;
    // Opens the browser for the user to sign in, and returns
    procedure Authenticate;
    constructor Create(const AClientID, AClientSecret: string; const AHost: string; ASettings : TIniFile);
    destructor Destroy; override;
    property OAuth2: TEnhancedOAuth2Authenticator read GetOAuth2;
    // For what happens when the user signs in, see uGoogleSignIn
    property SignIn: TGoogleSignIn read FSignIn;
  end;

implementation



{ TGoogleFaceRecognition }

constructor TGoogleFaceRecognition.Create(const AClientID, AClientSecret: string; const AHost: string; ASettings : TIniFile);
begin
  inherited Create(AClientID, AHost);
  if FHost = '' then
    FHost := 'https://vision.googleapis.com';
  FSecretKey := AClientSecret;
  FSignIn := TGoogleSignIn.Create(AClientID, AClientSecret, ASettings);
end;

destructor TGoogleFaceRecognition.Destroy;
begin
  FreeAndNil(FSignIn);
  inherited;
end;

procedure TGoogleFaceRecognition.Authenticate;
begin
  FSignIn.Start;
end;

function TGoogleFaceRecognition.GetOAuth2: TEnhancedOAuth2Authenticator;
begin
  Result := FSignIn.OAuth2;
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
    FSignIn.Prepare;
    LClient.Authenticator := FSignIn.OAuth2;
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
