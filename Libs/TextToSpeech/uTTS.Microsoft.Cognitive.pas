unit uTTS.Microsoft.Cognitive;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  REST.Client,
  REST.Types,
  uTTS,
  uTTS.Microsoft.Cognitive.Voices.DTO;

type
  TMicrosoftCognitiveService = class(TBaseTextToSpeech)
  private
    FAccessToken: string;
    FExpiryTime: TDateTime;
    FOutputFormat: string;
    function GetVoiceList: TMicrosoftCognitiveVoicesClass;
    // The host as a URL; a bare name means https
    function ServiceURL: string;
    // Regional speech hosts have their tokens issued by another host
    function TokenURL: string;
  strict protected
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    procedure GetAccessToken;
    constructor Create(const AResourceKey: string; const AHost: string);
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
  end;

implementation

uses
  System.DateUtils;

constructor TMicrosoftCognitiveService.Create(const AResourceKey: string; const AHost: string);
begin
  inherited Create(AResourceKey, AHost);
  FOutputFormat := 'audio-24khz-48kbitrate-mono-mp3';
  FExpiryTime := 0;
  FDefaultVoice := 'en-US-ChristopherNeural';
  FApplicationName := 'DelphiSpeech'; // the User-Agent, which is required
end;

function TMicrosoftCognitiveService.ServiceURL: string;
begin
  Result := FHost;
  if not Result.Contains('://') then
    Result := 'https://' + Result;
end;

function TMicrosoftCognitiveService.TokenURL: string;
begin
  Result := ServiceURL.Replace('.tts.speech.microsoft.com', '.api.cognitive.microsoft.com');
end;

// SSML is XML
function EscapeXML(const AText: string): string;
begin
  Result := AText.Replace('&', '&amp;').Replace('<', '&lt;').Replace('>', '&gt;')
    .Replace('"', '&quot;').Replace('''', '&apos;');
end;

// 'en-AU' for 'en-AU-NatashaNeural'
function VoiceLanguage(const AVoice: string): string;
var
  LParts: TArray<string>;
begin
  LParts := AVoice.Split(['-']);
  if Length(LParts) > 2 then
    Result := LParts[0] + '-' + LParts[1]
  else
    Result := 'en-US';
end;

procedure TMicrosoftCognitiveService.GetAccessToken;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
begin
  LRESTClient := TRESTClient.Create(TokenURL);
  LRESTRequest := TRESTRequest.Create(LRESTClient);
  LRESTResponse := TRESTResponse.Create(LRESTClient);
  try
    LRESTRequest.Method := TRESTRequestMethod.rmPOST;
    LRESTRequest.Resource := '/sts/v1.0/issueToken';
    LRESTRequest.Response := LRESTResponse;
    LRESTRequest.AddParameter('Ocp-Apim-Subscription-Key', FResourceKey, TRESTRequestParameterKind.pkHTTPHEADER);
    LRESTRequest.AddParameter('Content-Type', 'application/x-www-form-urlencoded', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
    FRequests.Execute(LRESTRequest);
    CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);
    FAccessToken := LRESTResponse.Content;
    FExpiryTime := IncMinute(Now, 8); // it is valid for 10
  finally
    LRESTResponse.Free;
    LRESTRequest.Free;
    LRESTClient.Free;
  end;
end;

function TMicrosoftCognitiveService.GetVoiceList: TMicrosoftCognitiveVoicesClass;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LResultString: string;
begin
  LRESTClient := TRESTClient.Create(ServiceURL);
  LRESTRequest := TRESTRequest.Create(LRESTClient);
  LRESTResponse := TRESTResponse.Create(LRESTClient);
  try
    LRESTRequest.Method := TRESTRequestMethod.rmGET;
    LRESTRequest.Resource := '/cognitiveservices/voices/list';
    LRESTRequest.Response := LRESTResponse;
    LRESTRequest.AddParameter('Ocp-Apim-Subscription-Key', FResourceKey, TRESTRequestParameterKind.pkHTTPHEADER);
    FRequests.Execute(LRESTRequest);
    CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);
    LResultString := '{ "items": ' + LRESTResponse.Content + '}';
    Result := TMicrosoftCognitiveVoicesClass.FromJsonString(LResultString);
  finally
    LRESTResponse.Free;
    LRESTRequest.Free;
    LRESTClient.Free;
  end;
end;

function TMicrosoftCognitiveService.GetVoices: TObjectList<TVoiceInfo>;
var
  LMicrosoftVoice : TItemClass;
  LVoice : TVoiceInfo;
  LVoices : TMicrosoftCognitiveVoicesClass;
begin
  if FVoicesInfo.Count = 0 then
  begin
    LVoices := nil;
    try
      LVoices := GetVoiceList;
      for LMicrosoftVoice in LVoices.Items do
      begin
        LVoice := TVoiceInfo.Create;
        LVoice.VoiceName := LMicrosoftVoice.DisplayName;
        LVoice.VoiceGender := LMicrosoftVoice.Gender;
        LVoice.VoiceId := LMicrosoftVoice.ShortName;
        FVoicesInfo.Add(LVoice);
      end;
    finally
      FreeAndNil(LVoices);
    end;
  end;
  Result := FVoicesInfo;
end;

function TMicrosoftCognitiveService.TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LssmlText : string;
  LParam : TRESTRequestParameter;
begin
  if (Now > FExpiryTime) then
    GetAccessToken;

  if VoiceName.IsEmpty then
    VoiceName := FDefaultVoice;

  LRESTClient := TRESTClient.Create(ServiceURL);
  LRESTRequest := TRESTRequest.Create(LRESTClient);
  LRESTResponse := TRESTResponse.Create(LRESTClient);
  try
    LRESTRequest.Method := TRESTRequestMethod.rmPOST;
    LRESTRequest.Resource := '/cognitiveservices/v1';
    LRESTRequest.Response := LRESTResponse;
    LRESTRequest.AddParameter('X-Microsoft-OutputFormat', FOutputFormat, TRESTRequestParameterKind.pkHTTPHEADER);
    LRESTRequest.AddParameter('Content-Type', 'application/ssml+xml', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
    LRESTRequest.AddParameter('Authorization', 'Bearer ' + FAccessToken, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
    LRESTRequest.AddParameter('User-Agent', FApplicationName, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

    LssmlText := '<speak version="1.0" xmlns="http://www.w3.org/2001/10/synthesis" xml:lang="' +
      VoiceLanguage(VoiceName) + '"><voice name="' + EscapeXML(VoiceName) + '">' +
      EscapeXML(text) + '</voice></speak>';
//    RESTRequest.AddBody(ssmlText);
    LParam := LRESTRequest.Params.AddItem;
    LParam.Kind := pkREQUESTBODY;
    LParam.Options := [poDoNotEncode];
    LParam.Value := LssmlText;
    LRESTRequest.ReadTimeout := 120000; // the default of 30 seconds can be too short
    FRequests.Execute(LRESTRequest);

    CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);
    Result := TMemoryStream.Create;
    Result.Write(LRESTResponse.RawBytes, Length(LRESTResponse.RawBytes));
  finally
    LRESTResponse.Free;
    LRESTRequest.Free;
    LRESTClient.Free;
  end;
end;

end.
