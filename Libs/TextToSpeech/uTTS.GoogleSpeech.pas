unit uTTS.GoogleSpeech;

interface

uses
  REST.Client,
  REST.Types,
  REST.Authenticator.EnhancedOAuth,
  uGoogleSignIn,
  System.Generics.Collections,
  System.Classes,
  System.SysUtils,
  System.Net.URLClient,
  System.NetEncoding,
  System.JSON,
  uTTS,
  uTTS.GoogleSpeech.DTO,
  System.IniFiles
  ;

type
  TGoogleSpeechService = class(TBaseTextToSpeech)
  private
    FSignIn : TGoogleSignIn;
    FSecretKey : string;
    function GetOAuth2: TEnhancedOAuth2Authenticator;
  protected
    function GetVoices: TObjectList<TVoiceInfo>; override;
    function GetVoiceList: TGoogleVoicesListClass;
  public
    constructor Create(const AResourceKey: string; const ASecretKey: string; const AApplicationName: string; const AHost: string; Settings : TIniFile);
    destructor Destroy; override;
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
    // Opens the browser for the user to sign in, and returns
    procedure Authenticate;
    property OAuth2: TEnhancedOAuth2Authenticator read GetOAuth2;
    // For what happens when the user signs in, see uGoogleSignIn
    property SignIn: TGoogleSignIn read FSignIn;
  end;

implementation

{ TGoogleSpeechService }

procedure TGoogleSpeechService.Authenticate;
begin
  FSignIn.Start;
end;

function TGoogleSpeechService.GetOAuth2: TEnhancedOAuth2Authenticator;
begin
  Result := FSignIn.OAuth2;
end;

constructor TGoogleSpeechService.Create(const AResourceKey: string; const ASecretKey: string; const AApplicationName: string; const AHost: string; Settings : TIniFile);
begin
  inherited Create(AResourceKey, AHost);
  if FHost = '' then
    FHost := 'https://texttospeech.googleapis.com';
  FSecretKey := ASecretKey;
  FDefaultVoice := 'en-US-Wavenet-C';
  FSignIn := TGoogleSignIn.Create(FResourceKey, FSecretKey, Settings, 7779);
end;

destructor TGoogleSpeechService.Destroy;
begin
  FreeAndNil(FSignIn);
  inherited;
end;

function TGoogleSpeechService.GetVoices: TObjectList<TVoiceInfo>;
var
  LGoogleVoiceList : TGoogleVoicesListClass;
  LGoogleVoice : TGoogleVoiceClass;
  LVoice : TVoiceInfo;
begin
  if FVoicesInfo.count = 0 then
  begin
    LGoogleVoiceList := GetVoiceList;
    try
      for LGoogleVoice in LGoogleVoiceList.voices do
      begin
        LVoice := TVoiceInfo.Create;
        LVoice.VoiceName := LGoogleVoice.name;
        LVoice.VoiceId := LGoogleVoice.name;
        FVoicesInfo.Add(LVoice);
      end;
    finally
      FreeAndNil(LGoogleVoiceList);
    end;
  end;
  Result := FVoicesInfo;
end;

function TGoogleSpeechService.GetVoiceList: TGoogleVoicesListClass;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LGoogleResponseString : TStringStream;
begin
  LRESTClient := TRESTClient.Create(nil);
  LRESTRequest := TRESTRequest.Create(LRESTClient);
  LRESTResponse := TRESTResponse.Create(LRESTClient);
  try
    LRESTClient.BaseURL := FHost;
    LRESTRequest.Client := LRESTClient;
    LRESTRequest.Method := rmGET;
    LRESTRequest.Resource := '/v1/voices';
    LRESTRequest.Response := LRESTResponse;
    FSignIn.Prepare;
    LRESTClient.Authenticator := FSignIn.OAuth2;
    LRESTRequest.AddParameter('Content-Type', 'application/json',
      TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

    FRequests.Execute(LRESTRequest);
    CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);

    LGoogleResponseString := TStringStream.Create;
    try
      LGoogleResponseString.Write(LRESTResponse.RawBytes, Length(LRESTResponse.RawBytes));
      Result := TGoogleVoicesListClass.FromJsonString(LGoogleResponseString.DataString);
    finally
      FreeAndNil(LGoogleResponseString);
    end;
  finally
    FreeAndNil(LRESTRequest);
    FreeAndNil(LRESTResponse);
    FreeAndNil(LRESTClient);
  end;
end;

function TGoogleSpeechService.TextToSpeech(text, VoiceName: string): TMemoryStream;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJsonBody : TJSONObject;
  LJsonInput: TJSONObject;
  LJsonVoice: TJSONObject;
  LJsonAudioConfig: TJSONObject;
  LGoogleResponseString : TStringStream;
  LGoogleResponse : TGoogleTextToSpeechResponseClass;
  LAudioBytes : TBytes;
  LNameParts : TArray<string>;
begin
  LRESTClient := nil;
  LRESTRequest := nil;
  LRESTResponse := nil;
  LJsonBody := nil;
  LJsonInput := nil;
  LJsonVoice := nil;
  try
    LRESTClient := TRESTClient.Create(nil);
    LRESTRequest := TRESTRequest.Create(LRESTClient);
    LRESTResponse := TRESTResponse.Create(LRESTClient);
    LRESTClient.BaseURL := FHost + '/v1beta1/text:synthesize';
    LRESTRequest.Client := LRESTClient;
    LRESTRequest.Method := rmPOST;
    LRESTRequest.Resource := '';
    LRESTRequest.Response := LRESTResponse;
    LRESTClient.Authenticator := FSignIn.OAuth2;
    FSignIn.Prepare;
    LRESTRequest.AddParameter('Content-Type', 'application/json',
      TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

    try
      LJsonInput := TJSONObject.Create;
      LJsonVoice := TJSONObject.Create;
      LJsonAudioConfig := TJSONObject.Create;
      LJsonBody := TJSONObject.Create;
      LJsonBody.AddPair('input', LJsonInput);
      LJsonBody.AddPair('voice', LJsonVoice);
      LJsonBody.AddPair('audioConfig', LJsonAudioConfig);
      LJsonInput.AddPair('text', Text);
      if VoiceName.IsEmpty then
        VoiceName := FDefaultVoice;
      // Voice names start with their language, e.g. en-GB-Neural2-A
      LNameParts := VoiceName.Split(['-']);
      if Length(LNameParts) > 2 then
        LJsonVoice.AddPair('languageCode', LNameParts[0] + '-' + LNameParts[1])
      else
        LJsonVoice.AddPair('languageCode', 'en-US');
      LJsonVoice.AddPair('name', VoiceName);
      LJsonAudioConfig.AddPair('audioEncoding', 'MP3');
      LRESTRequest.AddBody(LJsonBody.ToJSON, ctAPPLICATION_JSON);
    finally
      FreeAndNil(LJsonBody);
    end;
    LRESTRequest.ReadTimeout := 120000; // the default of 30 seconds can be too short
    FRequests.Execute(LRESTRequest);
    CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);
    // Extract the audio data from the response and return it as a TMemoryStream
    Result := TMemoryStream.Create;
    LGoogleResponseString := TStringStream.Create;
    try
      LGoogleResponseString.Write(LRESTResponse.RawBytes, Length(LRESTResponse.RawBytes));
      LGoogleResponse := TGoogleTextToSpeechResponseClass.FromJsonString(LGoogleResponseString.DataString);
      LAudioBytes := TBase64Encoding.Base64.Decode(TEncoding.UTF8.GetBytes(LGoogleResponse.audioContent));
    finally
      FreeAndNil(LGoogleResponseString);
      FreeAndNil(LGoogleResponse);
    end;
    Result.Write(LAudioBytes, length(LAudioBytes));
  finally
    FreeAndNil(LRESTRequest);
    FreeAndNil(LRESTResponse);
    FreeAndNil(LRESTClient);
  end;
end;

end.
