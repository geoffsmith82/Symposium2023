unit Test.ApiDocs.Services;

// Checks the translation, face detection and search clients against the public
// documentation:
//   Microsoft Translator https://learn.microsoft.com/azure/ai-services/translator/text-translation/reference/v3/translate
//   Google Translate     https://docs.cloud.google.com/translate/docs/reference/rest/v2/translate
//   Amazon Translate     https://docs.aws.amazon.com/translate/latest/APIReference/API_TranslateText.html
//   Google Vision        https://docs.cloud.google.com/vision/docs/detecting-faces
//   CodeProject.AI       https://codeproject.github.io/codeproject.ai/api/api_reference.html
//   Google Custom Search https://developers.google.com/custom-search/v1/reference/rest/v1/Search
//   Google OAuth         https://developers.google.com/identity/protocols/oauth2/native-app
// A server on 127.0.0.1 plays each service: no key is used, nothing is charged.

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TTranslateDocTests = class
  public
    [Test] procedure Microsoft_Request_Matches;
    [Test] procedure Microsoft_Auto_Leaves_From_Out;
    [Test] procedure Microsoft_Error_Is_Raised;
    [Test] procedure Microsoft_Region_Is_Sent_When_Set;
    [Test] procedure Microsoft_Auto_Is_A_Source_Only;
    [Test] procedure Google_Returns_The_Translated_Text;
    [Test] procedure Google_Error_Is_Raised;
    [Test] procedure Google_OAuth_Endpoints_Are_Current;
    [Test] procedure Amazon_Empty_Source_Means_Auto;
    [Test] procedure Amazon_Lists_Do_Not_Grow;
  end;

  [TestFixture]
  TVisionDocTests = class
  public
    [Test] procedure Google_Image_Is_Sent_As_One_Request;
    [Test] procedure Google_Url_Is_Sent_As_One_Request;
    [Test] procedure Google_Error_Is_Raised;
    [Test] procedure CodeProject_Uploads_A_File_To_The_Host;
    [Test] procedure Microsoft_Error_Is_Raised;
    [Test] procedure Faces_Are_Found_In_Every_Reply;
  end;

  [TestFixture]
  TProxyAndLibraryDocTests = class
  public
    [Test] procedure Proxy_Relays_Request_And_Reply;
    [Test] procedure Proxy_Relays_The_Error;
    [Test] procedure Proxy_Relays_A_Stream;
    [Test] procedure Picovoice_Declarations_Match_The_Headers;
  end;

  [TestFixture]
  TSearchDocTests = class
  public
    [Test] procedure Results_Are_Read;
    [Test] procedure No_Results_Is_Not_An_Error;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.IniFiles,
  System.Types,
  Picovoice,
  Pv_Porcupine,
  Pv_Recorder,
  uOpenAIRelay,
  uTranslate,
  uTranslate.Microsoft,
  uTranslate.Google,
  uTranslate.Amazon,
  uBaseFaceRecognition,
  uGoogle.FaceRecognition,
  uCodeProject.FaceRecognition,
  uMicrosoft.FaceRecognition,
  uGoogleCustomSearch,
  Test.LocalServer;

function Value(const AJSON, APath: string): string;
var
  LValue, LFound: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AJSON);
  try
    Assert.IsNotNull(LValue, 'not JSON: ' + AJSON);
    LFound := LValue.FindValue(APath);
    if Assigned(LFound) then
      Result := LFound.Value
    else
      Result := '';
  finally
    LValue.Free;
  end;
end;

function Reply(AStatusCode: Integer; const AReply: string): TLocalServer;
begin
  Result := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := AStatusCode;
      Result := AReply;
    end);
end;

// Settings that no program shares; nothing is written
function NoSettings: TIniFile;
begin
  Result := TIniFile.Create(TPath.Combine(TPath.GetTempPath, 'no-such-file.ini'));
end;

{ TTranslateDocTests }

function MicrosoftTranslate(AServer: TLocalServer; const AFrom: string): string;
var
  LService: TMicrosoftTranslate;
begin
  LService := TMicrosoftTranslate.Create('k', AServer.URL);
  try
    Result := LService.Translate('Hello', 'fr', AFrom);
  finally
    LService.Free;
  end;
end;

const
  MS_TRANSLATED = '[{"translations":[{"text":"Bonjour","to":"fr"}]}]';

procedure TTranslateDocTests.Microsoft_Request_Matches;
var
  LServer: TLocalServer;
  LLast: Integer;
begin
  LServer := Reply(200, MS_TRANSLATED);
  try
    Assert.AreEqual('Bonjour', MicrosoftTranslate(LServer, 'en'));
    LLast := LServer.CountOf('') - 1;
    Assert.AreEqual('POST /translate', LServer.Request(LLast));
    Assert.AreEqual('k', LServer.Header(LLast, 'Ocp-Apim-Subscription-Key'));
    Assert.Contains(LServer.Query(LLast), 'api-version=3.0');
    Assert.Contains(LServer.Query(LLast), 'to=fr');
    Assert.Contains(LServer.Query(LLast), 'from=en');
    Assert.AreEqual('Hello', Value(LServer.Body(LLast), '[0].text'));
  finally
    LServer.Free;
  end;
end;

procedure TTranslateDocTests.Microsoft_Auto_Leaves_From_Out;
var
  LServer: TLocalServer;
begin
  LServer := Reply(200, MS_TRANSLATED);
  try
    Assert.AreEqual('Bonjour', MicrosoftTranslate(LServer, 'auto'));
    Assert.DoesNotContain(LServer.Query(LServer.CountOf('') - 1), 'from=');
  finally
    LServer.Free;
  end;
end;

procedure TTranslateDocTests.Microsoft_Error_Is_Raised;
var
  LServer: TLocalServer;
begin
  LServer := Reply(401, '{"error":{"code":401000,"message":"The request is not authorized"}}');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        MicrosoftTranslate(LServer, 'en');
      end, Exception, 'not authorized');
  finally
    LServer.Free;
  end;
end;

// Needed with the key of a regional or multi-service resource
procedure TTranslateDocTests.Microsoft_Region_Is_Sent_When_Set;
var
  LServer: TLocalServer;
  LService: TMicrosoftTranslate;
begin
  LServer := Reply(200, MS_TRANSLATED);
  LService := TMicrosoftTranslate.Create('k', LServer.URL);
  try
    LService.Translate('Hello', 'fr', 'en');
    Assert.AreEqual('', LServer.Header(0, 'Ocp-Apim-Subscription-Region'));
    LService.Region := 'australiaeast';
    LService.Translate('Hello', 'fr', 'en');
    Assert.AreEqual('australiaeast', LServer.Header(1, 'Ocp-Apim-Subscription-Region'));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTranslateDocTests.Microsoft_Auto_Is_A_Source_Only;
var
  LServer: TLocalServer;
  LService: TMicrosoftTranslate;
begin
  LServer := Reply(200, '{"translation":{"fr":{"name":"French"}}}');
  LService := TMicrosoftTranslate.Create('k', LServer.URL);
  try
    Assert.AreEqual(1, Integer(LService.ToLanguages.Count));
    Assert.AreEqual(2, Integer(LService.FromLanguages.Count));
    Assert.AreEqual('auto', LService.FromLanguages[0].LanguageCode);
    Assert.AreEqual(1, Integer(LService.ToLanguages.Count));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

function GoogleTranslate(AServer: TLocalServer; const AFrom: string): string;
var
  LService: TGoogleTranslate;
  LSettings: TIniFile;
begin
  LSettings := NoSettings;
  LService := TGoogleTranslate.Create('id', 'secret', LSettings);
  try
    LService.BaseURL := AServer.URL;
    LService.OAuth2.AccessToken := 'tok';
    LService.OAuth2.AccessTokenExpiry := Now + 1;
    LService.Translate('first', 'fr', 'auto');
    Result := LService.Translate('It''s here', 'fr', AFrom);
  finally
    LService.Free;
    LSettings.Free;
  end;
end;

procedure TTranslateDocTests.Google_Returns_The_Translated_Text;
var
  LServer: TLocalServer;
begin
  LServer := Reply(200, '{"data":{"translations":[{"translatedText":"C''est ici"}]}}');
  try
    Assert.AreEqual('C''est ici', GoogleTranslate(LServer, 'en'));
    // auto is not a language code
    Assert.AreEqual('', Value(LServer.Body(0), 'source'));
    Assert.AreEqual('en', Value(LServer.Body(1), 'source'));
    Assert.AreEqual('It''s here', Value(LServer.Body(1), 'q'));
    Assert.AreEqual('fr', Value(LServer.Body(1), 'target'));
    // The default is HTML, which turns ' into &#39;
    Assert.AreEqual('text', Value(LServer.Body(1), 'format'));
  finally
    LServer.Free;
  end;
end;

procedure TTranslateDocTests.Google_Error_Is_Raised;
var
  LServer: TLocalServer;
begin
  LServer := Reply(403, '{"error":{"code":403,"message":"API not enabled"}}');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        GoogleTranslate(LServer, 'en');
      end, Exception, 'API not enabled');
  finally
    LServer.Free;
  end;
end;

procedure TTranslateDocTests.Google_OAuth_Endpoints_Are_Current;
var
  LTranslate: TGoogleTranslate;
  LFaces: TGoogleFaceRecognition;
  LSettings: TIniFile;
begin
  LSettings := NoSettings;
  LTranslate := TGoogleTranslate.Create('id', 'secret', LSettings);
  LFaces := TGoogleFaceRecognition.Create('id', 'secret', '', LSettings);
  try
    Assert.AreEqual('https://oauth2.googleapis.com/token', LTranslate.OAuth2.AccessTokenEndpoint);
    Assert.StartsWith('https://accounts.google.com/o/oauth2/v2/auth?', LTranslate.OAuth2.AuthorizationEndpoint);
    Assert.AreEqual('https://oauth2.googleapis.com/token', LFaces.OAuth2.AccessTokenEndpoint);
    Assert.StartsWith('https://accounts.google.com/o/oauth2/v2/auth?', LFaces.OAuth2.AuthorizationEndpoint);
  finally
    LFaces.Free;
    LTranslate.Free;
    LSettings.Free;
  end;
end;

procedure TTranslateDocTests.Amazon_Empty_Source_Means_Auto;
var
  LServer: TLocalServer;
  LService: TAmazonTranslate;
begin
  LServer := Reply(200, '{"TranslatedText":"Bonjour","SourceLanguageCode":"en","TargetLanguageCode":"fr"}');
  LService := TAmazonTranslate.Create('id', 'secret', 'ap-southeast-2');
  try
    LService.ServiceURL := LServer.URL;
    Assert.AreEqual('Bonjour', LService.Translate('Hello', 'fr', ''));
    Assert.AreEqual('auto', Value(LServer.Body(0), 'SourceLanguageCode'));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTranslateDocTests.Amazon_Lists_Do_Not_Grow;
var
  LService: TAmazonTranslate;
  LCount: Integer;
begin
  LService := TAmazonTranslate.Create('id', 'secret', 'ap-southeast-2');
  try
    LCount := LService.ToLanguages.Count;
    Assert.AreEqual(LCount + 1, Integer(LService.FromLanguages.Count), 'auto is a source only');
    Assert.AreEqual(LCount, Integer(LService.ToLanguages.Count));
  finally
    LService.Free;
  end;
end;

{ TVisionDocTests }

// Issues a token, and answers any other request with AReply
function ReplyWithToken(AStatusCode: Integer; const AReply: string): TLocalServer;
begin
  Result := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.EndsWith('/token') then
        Exit('{"access_token":"tok","expires_in":3599,"token_type":"Bearer"}');
      AStatus := AStatusCode;
      Result := AReply;
    end);
end;

function GoogleFaces(AServer: TLocalServer; const AUrl: string): string;
var
  LService: TGoogleFaceRecognition;
  LSettings: TIniFile;
  LImage: TStringStream;
begin
  LSettings := NoSettings;
  LImage := TStringStream.Create('image');
  LService := TGoogleFaceRecognition.Create('id', 'secret', AServer.URL, LSettings);
  try
    // No access token yet, so the refresh token is exchanged for one first
    LService.OAuth2.AccessTokenEndpoint := AServer.URL + '/token';
    LService.OAuth2.RefreshToken := 'r';
    if AUrl <> '' then
      Result := LService.DetectFacesFromURL(AUrl)
    else
      Result := LService.DetectFacesFromStream(LImage);
  finally
    LService.Free;
    LImage.Free;
    LSettings.Free;
  end;
end;

procedure TVisionDocTests.Google_Image_Is_Sent_As_One_Request;
var
  LServer: TLocalServer;
begin
  LServer := ReplyWithToken(200, '{"responses":[{"faceAnnotations":[]}]}');
  try
    Assert.Contains(GoogleFaces(LServer, ''), 'faceAnnotations');
    Assert.AreEqual('POST /v1/images:annotate', LServer.Request(1));
    Assert.AreEqual('Bearer tok', LServer.Header(1, 'Authorization'));
    Assert.StartsWith('application/json', LServer.Header(1, 'Content-Type'));
    Assert.AreEqual('aW1hZ2U=', Value(LServer.Body(1), 'requests[0].image.content'));
    Assert.AreEqual('FACE_DETECTION', Value(LServer.Body(1), 'requests[0].features[0].type'));
  finally
    LServer.Free;
  end;
end;

procedure TVisionDocTests.Google_Url_Is_Sent_As_One_Request;
var
  LServer: TLocalServer;
begin
  LServer := ReplyWithToken(200, '{"responses":[{"faceAnnotations":[]}]}');
  try
    Assert.Contains(GoogleFaces(LServer, 'https://example.com/a.jpg'), 'faceAnnotations');
    Assert.AreEqual('https://example.com/a.jpg', Value(LServer.Body(1), 'requests[0].image.source.imageUri'));
    Assert.AreEqual('FACE_DETECTION', Value(LServer.Body(1), 'requests[0].features[0].type'));
  finally
    LServer.Free;
  end;
end;

procedure TVisionDocTests.Google_Error_Is_Raised;
var
  LServer: TLocalServer;
begin
  LServer := ReplyWithToken(403, '{"error":{"code":403,"message":"API not enabled"}}');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        GoogleFaces(LServer, 'https://example.com/a.jpg');
      end, Exception, 'API not enabled');
  finally
    LServer.Free;
  end;
  // An image that could not be read is reported inside a 200
  LServer := ReplyWithToken(200, '{"responses":[{"error":{"code":3,"message":"Bad image data."}}]}');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        GoogleFaces(LServer, '');
      end, Exception, 'Bad image data');
  finally
    LServer.Free;
  end;
end;

procedure TVisionDocTests.CodeProject_Uploads_A_File_To_The_Host;
var
  LServer: TLocalServer;
  LService: TCodeProjectFaceRecognition;
  LImage: TStringStream;
begin
  LServer := Reply(200, '{"success":true,"predictions":[{"confidence":0.9,"x_min":1,"y_min":2,"x_max":3,"y_max":4}]}');
  LService := TCodeProjectFaceRecognition.Create(LServer.URL);
  LImage := TStringStream.Create('image');
  try
    Assert.Contains(LService.DetectFacesFromStream(LImage), 'predictions');
    Assert.AreEqual('POST /v1/vision/face', LServer.Request(0));
    Assert.Contains(LServer.Body(0), 'name="image"');
    Assert.Contains(LServer.Body(0), 'filename=');
    Assert.Contains(LServer.Body(0), 'min_confidence');
  finally
    LImage.Free;
    LService.Free;
    LServer.Free;
  end;
end;

procedure TVisionDocTests.Microsoft_Error_Is_Raised;
var
  LServer: TLocalServer;
  LService: TMicrosoftFaceRecognition;
begin
  LServer := Reply(403, '{"error":{"code":"403","message":"Feature needs approval"}}');
  LService := TMicrosoftFaceRecognition.Create('k', LServer.URL + '/face/v1.0/detect');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        LService.DetectFacesFromURL('https://example.com/a.jpg');
      end, Exception, 'Feature needs approval');
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TVisionDocTests.Faces_Are_Found_In_Every_Reply;

  procedure Check(const AReply: string);
  var
    LFaces: TArray<TRect>;
  begin
    LFaces := FaceRectangles(AReply);
    Assert.AreEqual(1, Integer(Length(LFaces)), AReply);
    Assert.IsTrue(LFaces[0] = TRect.Create(0, 20, 110, 220), AReply);
  end;

begin
  Check('[{"faceRectangle":{"top":20,"left":0,"width":110,"height":200}}]');
  Check('{"success":true,"predictions":[{"confidence":0.9,"x_min":0,"y_min":20,"x_max":110,"y_max":220}]}');
  // Google leaves out a coordinate of 0
  Check('{"responses":[{"faceAnnotations":[{"boundingPoly":{"vertices":[{"y":20},{"x":110,"y":20},' +
    '{"x":110,"y":220},{"y":220}]}}]}]}');
  Assert.AreEqual(0, Integer(Length(FaceRectangles('{"responses":[{}]}'))));
end;

{ TProxyAndLibraryDocTests }

procedure TProxyAndLibraryDocTests.Proxy_Relays_Request_And_Reply;
var
  LServer: TLocalServer;
  LReply: TRelayReply;
begin
  LServer := Reply(200, '{"id":"c1"}');
  try
    LReply := RelayRequest('POST', LServer.URL + '/v1/chat/completions', 'k', '{"model":"m"}');
    Assert.AreEqual(200, LReply.StatusCode);
    Assert.AreEqual('{"id":"c1"}', LReply.Body);
    Assert.AreEqual('{"model":"m"}', LServer.Body(0));
    Assert.AreEqual('Bearer k', LServer.Header(0, 'Authorization'));
    RelayRequest('GET', LServer.URL + '/v1/models', 'k', '');
    Assert.AreEqual('GET /v1/models', LServer.Request(1));
  finally
    LServer.Free;
  end;
end;

procedure TProxyAndLibraryDocTests.Proxy_Relays_The_Error;
var
  LServer: TLocalServer;
  LReply: TRelayReply;
begin
  LServer := Reply(429, '{"error":{"message":"Quota exceeded"}}');
  try
    LReply := RelayRequest('POST', LServer.URL, 'k', '{}');
    Assert.AreEqual(429, LReply.StatusCode);
    Assert.Contains(LReply.Body, 'Quota exceeded');
  finally
    LServer.Free;
  end;
end;

procedure TProxyAndLibraryDocTests.Proxy_Relays_A_Stream;
var
  LServer: TLocalServer;
  LReply: TRelayReply;
begin
  LServer := Reply(200, 'event: x'#10'data: {"a":1}'#10#10'data: [DONE]'#10#10);
  try
    LReply := RelayRequest('POST', LServer.URL, 'k', '{"stream":true}');
    Assert.StartsWith('text/event-stream', LReply.ContentType);
    Assert.Contains(LReply.Body, 'data: [DONE]');
  finally
    LServer.Free;
  end;
end;

// The types are copied from pv_porcupine.h and pv_recorder.h. A declaration
// that differs does not compile. The libraries are not needed to run this.
procedure TProxyAndLibraryDocTests.Picovoice_Declarations_Match_The_Headers;
type
  TPorcupineInit = function(access_key, model_path, device: PAnsiChar; num_keywords: Int32;
    keyword_paths: PPAnsiChar; sensitivities: PSingle; out obj: pv_porcupine_t): pv_status_t; cdecl;
  TPorcupineProcess = function(obj: pv_porcupine_t; pcm: Pv_Porcupine.PInt16; out keyword_index: Int32): pv_status_t; cdecl;
  TRecorderInit = function(frame_length, device_index, buffered_frames_count: Int32;
    out obj: Ppv_recorder_t): pv_recorder_status_t; cdecl;
  TRecorderRead = function(obj: Ppv_recorder_t; frame: Pv_Recorder.PInt16): pv_recorder_status_t; cdecl;
  TRecorderDevices = function(out device_list_length: Int32; out device_list: PPAnsiChar): pv_recorder_status_t; cdecl;
var
  LPorcupineInit: TPorcupineInit;
  LPorcupineProcess: TPorcupineProcess;
  LRecorderInit: TRecorderInit;
  LRecorderRead: TRecorderRead;
  LRecorderDevices: TRecorderDevices;
begin
  LPorcupineInit := pv_porcupine_init;
  LPorcupineProcess := pv_porcupine_process;
  LRecorderInit := pv_recorder_init;
  LRecorderRead := pv_recorder_read;
  LRecorderDevices := pv_recorder_get_available_devices;
  Assert.IsTrue(Assigned(LPorcupineInit) and Assigned(LPorcupineProcess) and Assigned(LRecorderInit) and
    Assigned(LRecorderRead) and Assigned(LRecorderDevices));
  // The library writes a pointer here
  Assert.AreEqual(SizeOf(Pointer), SizeOf(pv_porcupine_t));
  // An enum is an int in C
  Assert.AreEqual(4, SizeOf(pv_status_t));
  Assert.AreEqual(4, SizeOf(pv_recorder_status_t));
end;

{ TSearchDocTests }

function Search(AServer: TLocalServer): TGoogleSearchResult;
var
  LService: TGoogleCustomSearch;
begin
  LService := TGoogleCustomSearch.Create('k', 'cx');
  try
    LService.BaseURL := AServer.URL;
    Result := LService.Search('delphi');
  finally
    LService.Free;
  end;
end;

procedure TSearchDocTests.Results_Are_Read;
var
  LServer: TLocalServer;
  LResult: TGoogleSearchResult;
begin
  // totalResults is a string that holds an int64. A result can lack a snippet.
  LServer := Reply(200, '{"searchInformation":{"searchTime":0.5,"totalResults":"5000000000"},' +
    '"items":[{"title":"T","link":"https://example.com","snippet":"S"},{"title":"U","link":"https://example.com/u"}]}');
  try
    LResult := Search(LServer);
    Assert.AreEqual(2, Integer(Length(LResult.Items)));
    Assert.AreEqual('S', LResult.Items[0].Snippet);
    Assert.IsTrue(LResult.SearchInformation.totalResults = 5000000000, 'totalResults');
    Assert.AreEqual(0.5, LResult.SearchInformation.searchTime, 0.001);
  finally
    LServer.Free;
  end;
end;

procedure TSearchDocTests.No_Results_Is_Not_An_Error;
var
  LServer: TLocalServer;
begin
  LServer := Reply(200, '{"searchInformation":{"searchTime":0.1,"totalResults":"0"}}');
  try
    Assert.AreEqual(0, Integer(Length(Search(LServer).Items)));
  finally
    LServer.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTranslateDocTests);
  TDUnitX.RegisterTestFixture(TVisionDocTests);
  TDUnitX.RegisterTestFixture(TSearchDocTests);
  TDUnitX.RegisterTestFixture(TProxyAndLibraryDocTests);

end.
