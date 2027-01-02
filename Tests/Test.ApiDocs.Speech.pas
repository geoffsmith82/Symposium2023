unit Test.ApiDocs.Speech;

// Checks the speech clients against the public documentation:
//   ElevenLabs   https://elevenlabs.io/docs/api-reference
//   Microsoft    https://learn.microsoft.com/azure/ai-services/speech-service/
//                rest-text-to-speech and rest-speech-to-text
//   Google       https://docs.cloud.google.com/text-to-speech/docs/reference/rest
//                https://docs.cloud.google.com/speech-to-text/docs/reference/rest/v1p1beta1
//   Amazon Polly https://docs.aws.amazon.com/polly/latest/dg/API_SynthesizeSpeech.html
//   Deepgram     https://developers.deepgram.com/docs/understand-endpointing-interim-results
//   AssemblyAI   https://www.assemblyai.com/docs/api-reference/streaming-api
//   Rev AI       https://docs.rev.ai/api/streaming/requests
// A server on 127.0.0.1 plays each service: no key is used, nothing is charged.

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TTextToSpeechDocTests = class
  public
    [Test] procedure ElevenLabs_Error_Is_Raised;
    [Test] procedure ElevenLabs_Voices_Are_Paged;
    [Test] procedure ElevenLabs_Default_Voice_Belongs_To_The_Account;
    [Test] procedure ElevenLabs_Missing_Voice_Is_Replaced_When_Allowed;
    [Test] procedure ElevenLabs_Other_Errors_Are_Not_Retried;
    [Test] procedure Microsoft_Token_Is_Reused;
    [Test] procedure Microsoft_Request_Is_Valid_SSML;
    [Test] procedure Microsoft_Error_Is_Raised;
    [Test] procedure Google_Uses_The_Chosen_Voice;
    [Test] procedure Google_Error_Is_Raised;
    [Test] procedure Coqui_Returns_Wav;
    [Test] procedure Polly_Uses_An_Engine_The_Voice_Has;
    [Test] procedure Polly_Without_A_Voice_Uses_The_Default;
  end;

  [TestFixture]
  TSpeechToTextDocTests = class
  private
    FFileName: string;
    procedure WriteAudio(const AExtension: string; const ABytes: TArray<Byte>);
  public
    [TearDown] procedure TearDown;
    [Test] procedure Microsoft_Request_Matches;
    [Test] procedure Microsoft_No_Match_Is_Empty;
    [Test] procedure Microsoft_Error_Is_Raised;
    [Test] procedure Google_Wav_Is_Not_Called_Flac;
    [Test] procedure Google_Mp3_And_Ogg_Give_Encoding_And_Rate;
    [Test] procedure Google_All_Results_Are_Returned;
    [Test] procedure Google_Error_Is_Raised;
  end;

  [TestFixture]
  TStreamingSpeechDocTests = class
  private
    FHeard: string;
    procedure Hear(const AText: string);
  public
    [Test] procedure No_Audio_Is_Lost;
    [Test] procedure End_Of_Recording_Is_Announced_After_The_Audio;
    [Test] procedure Each_Service_Has_Its_End_Message;
    [Test] procedure Nothing_Is_Reported_While_Being_Freed;
    [Test] procedure Deepgram_Joins_The_Final_Parts;
    [Test] procedure Deepgram_Does_Not_Wait_For_Speech_Final;
    [Test] procedure Refused_Connection_Is_Reported_Once;
    [Test] procedure Close_With_An_Error_Is_Noted;
    [Test] procedure AssemblyAI_Reports_The_End_Of_A_Turn;
    [Test] procedure RevAI_Joins_The_Elements;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.IniFiles,
  System.SyncObjs,
  System.NetEncoding,
  uTTS,
  uTTS.ElevenLabs,
  uTTS.Microsoft.Cognitive,
  uTTS.GoogleSpeech,
  uTTS.Coqui,
  uTTS.Amazon.Polly,
  uSTT,
  uSTT.Microsoft,
  uSTT.Google,
  uBaseSpeechRecognition,
  uDeepGram.SpeechToText,
  uAssemblyAI.SpeechToText,
  uRevAI.SpeechToText,
  Test.LocalServer;

function Text(AStream: TStream): string;
var
  LBytes: TBytes;
begin
  if not Assigned(AStream) then
    Exit('');
  SetLength(LBytes, AStream.Size);
  AStream.Position := 0;
  AStream.ReadBuffer(LBytes, Length(LBytes));
  Result := TEncoding.UTF8.GetString(LBytes);
end;

// Speaks AText and returns the reply as text.
function Say(AService: TBaseTextToSpeech; const AText: string; const AVoice: string = ''): string;
var
  LStream: TMemoryStream;
begin
  LStream := AService.TextToSpeech(AText, AVoice);
  try
    Result := Text(LStream);
  finally
    LStream.Free;
  end;
end;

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

// Settings that no program shares; nothing is written
function NoSettings: TIniFile;
begin
  Result := TIniFile.Create(TPath.Combine(TPath.GetTempPath, 'no-such-file.ini'));
end;

{ TTextToSpeechDocTests }

procedure TTextToSpeechDocTests.ElevenLabs_Error_Is_Raised;
var
  LServer: TLocalServer;
  LService: TElevenLabsService;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 401;
      Result := '{"detail":{"status":"invalid_api_key","message":"Invalid API key"}}';
    end);
  LService := TElevenLabsService.Create('k');
  try
    LService.BaseURL := LServer.URL;
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        Say(LService, 'hi', 'v1');
      end, Exception, 'Invalid API key');
    Assert.WillRaise(
      procedure
      var
        LStream: TMemoryStream;
      begin
        LStream := nil;
        try
          LService.SendTextToSpeechRequest('k', 'v1', 'hi', LStream);
        finally
          LStream.Free;
        end;
      end, Exception);
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.ElevenLabs_Voices_Are_Paged;
var
  LServer: TLocalServer;
  LService: TElevenLabsService;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if LServer.CountOf('GET ') = 1 then
        Result := '{"voices":[{"voice_id":"a","name":"A","labels":{"gender":"female"}}],"has_more":true,"next_page_token":"p2"}'
      else
        Result := '{"voices":[{"voice_id":"b","name":"B","labels":null}],"has_more":false,"next_page_token":null}';
    end);
  LService := TElevenLabsService.Create('k');
  try
    LService.BaseURL := LServer.URL;
    Assert.AreEqual(2, Integer(LService.Voices.Count));
    Assert.AreEqual('b', LService.Voices[1].VoiceId);
    Assert.AreEqual('GET /v2/voices', LServer.Request(0));
    Assert.Contains(LServer.Query(0), 'page_size=100');
    Assert.Contains(LServer.Query(1), 'next_page_token=p2');
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.ElevenLabs_Default_Voice_Belongs_To_The_Account;
var
  LServer: TLocalServer;
  LService: TElevenLabsService;
begin
  // The built-in voices, one of which was hard-coded, end on 31 December 2026
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.StartsWith('GET') then
        Result := '{"voices":[{"voice_id":"mine","name":"Mine"}],"has_more":false}'
      else
        Result := 'audio';
    end);
  LService := TElevenLabsService.Create('k');
  try
    LService.BaseURL := LServer.URL;
    Assert.AreEqual('audio', Say(LService, 'hi'));
    Assert.AreEqual(1, LServer.CountOf('POST /v1/text-to-speech/mine'));
    // A model is always named, so that the service cannot change it
    Assert.Contains(LServer.Body(1), '"model_id":"eleven_multilingual_v2"');
    LService.Model := 'eleven_v4';
    Say(LService, 'hi', 'mine');
    Assert.Contains(LServer.Body(2), '"model_id":"eleven_v4"');
  finally
    LService.Free;
    LServer.Free;
  end;
end;

// Speaks with voice "gone", which the service refuses with ACode
function SayWithGoneVoice(const ACode: string; AAllowed: Boolean; out APosts: string): string;
var
  LServer: TLocalServer;
  LService: TElevenLabsService;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.StartsWith('GET') then
        Result := '{"voices":[{"voice_id":"gone","name":"Gone"},{"voice_id":"mine","name":"Mine"}],"has_more":false}'
      else if ARequest.EndsWith('/gone') then
      begin
        AStatus := 404;
        Result := '{"detail":{"type":"not_found","code":"' + ACode + '","message":"No such voice","status":"' + ACode + '"}}';
      end
      else
        Result := 'audio';
    end);
  LService := TElevenLabsService.Create('k');
  try
    LService.BaseURL := LServer.URL;
    LService.ReplaceMissingVoice := AAllowed;
    try
      Result := Say(LService, 'hi', 'gone');
    except
      on E: Exception do
        Result := E.Message;
    end;
    APosts := LServer.CountOf('POST ').ToString;
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.ElevenLabs_Missing_Voice_Is_Replaced_When_Allowed;
var
  LPosts: string;
begin
  Assert.AreEqual('audio', SayWithGoneVoice('voice_not_found', True, LPosts));
  Assert.AreEqual('2', LPosts);
  Assert.AreEqual('audio', SayWithGoneVoice('voice_access_denied', True, LPosts));
  Assert.AreEqual('audio', SayWithGoneVoice('subscription_required', True, LPosts));
  // Speaking with another voice must be asked for
  Assert.Contains(SayWithGoneVoice('voice_not_found', False, LPosts), 'No such voice');
  Assert.AreEqual('1', LPosts);
end;

procedure TTextToSpeechDocTests.ElevenLabs_Other_Errors_Are_Not_Retried;
var
  LPosts: string;
begin
  Assert.Contains(SayWithGoneVoice('rate_limit_exceeded', True, LPosts), 'No such voice');
  Assert.AreEqual('1', LPosts);
end;

function MicrosoftServer: TLocalServer;

begin
  Result := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.EndsWith('/issueToken') then
        Result := 'tok'
      else
        Result := 'audio';
    end);
end;

procedure TTextToSpeechDocTests.Microsoft_Token_Is_Reused;
var
  LServer: TLocalServer;
  LService: TMicrosoftCognitiveService;
begin
  LServer := MicrosoftServer;
  LService := TMicrosoftCognitiveService.Create('k', LServer.URL);
  try
    Say(LService, 'one');
    Say(LService, 'two');
    Assert.AreEqual(1, LServer.CountOf('POST /sts/v1.0/issueToken'), 'a token is valid for 10 minutes');
    Assert.AreEqual('Bearer tok', LServer.Header(1, 'Authorization'));
    Assert.AreEqual('k', LServer.Header(0, 'Ocp-Apim-Subscription-Key'));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.Microsoft_Request_Is_Valid_SSML;
var
  LServer: TLocalServer;
  LService: TMicrosoftCognitiveService;
  LBody: string;
begin
  LServer := MicrosoftServer;
  LService := TMicrosoftCognitiveService.Create('k', LServer.URL);
  try
    Assert.AreEqual('audio', Say(LService, 'Q & A: 1 < 2', 'en-AU-NatashaNeural'));
    LBody := LServer.Body(1).Replace('''', '"');
    Assert.Contains(LBody, 'Q &amp; A: 1 &lt; 2');
    Assert.Contains(LBody, 'xmlns="http://www.w3.org/2001/10/synthesis"');
    Assert.Contains(LBody, 'xml:lang="en-AU"');
    Assert.Contains(LBody, 'name="en-AU-NatashaNeural"');
    Assert.AreEqual('application/ssml+xml', LServer.Header(1, 'Content-Type').Split([';'])[0]);
    Assert.AreNotEqual('', LServer.Header(1, 'User-Agent'));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.Microsoft_Error_Is_Raised;
var
  LServer: TLocalServer;
  LService: TMicrosoftCognitiveService;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.EndsWith('/issueToken') then
        Exit('tok');
      AStatus := 400;
      Result := 'bad voice';
    end);
  LService := TMicrosoftCognitiveService.Create('k', LServer.URL);
  try
    Assert.WillRaise(
      procedure
      begin
        Say(LService, 'hi');
      end, Exception);
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.Google_Uses_The_Chosen_Voice;
var
  LServer: TLocalServer;
  LService: TGoogleSpeechService;
  LSettings: TIniFile;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := '{"audioContent":"YXVkaW8="}';
    end);
  LSettings := NoSettings;
  LService := TGoogleSpeechService.Create('id', 'secret', '', LServer.URL, LSettings);
  try
    Assert.AreEqual('https://oauth2.googleapis.com/token', LService.OAuth2.AccessTokenEndpoint);
    LService.OAuth2.AccessToken := 'tok';
    LService.OAuth2.AccessTokenExpiry := Now + 1;
    Assert.AreEqual('audio', Say(LService, 'hi', 'en-GB-Neural2-A'));
    Assert.AreEqual('en-GB-Neural2-A', Value(LServer.Body(0), 'voice.name'));
    Assert.AreEqual('en-GB', Value(LServer.Body(0), 'voice.languageCode'));
    Say(LService, 'hi');
    Assert.AreEqual('en-US', Value(LServer.Body(1), 'voice.languageCode'));
  finally
    LService.Free;
    LSettings.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.Google_Error_Is_Raised;
var
  LServer: TLocalServer;
  LService: TGoogleSpeechService;
  LSettings: TIniFile;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 403;
      Result := '{"error":{"code":403,"message":"API not enabled","status":"PERMISSION_DENIED"}}';
    end);
  LSettings := NoSettings;
  LService := TGoogleSpeechService.Create('id', 'secret', '', LServer.URL, LSettings);
  try
    LService.OAuth2.AccessToken := 'tok';
    LService.OAuth2.AccessTokenExpiry := Now + 1;
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        Say(LService, 'hi');
      end, Exception, 'API not enabled');
  finally
    LService.Free;
    LSettings.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.Coqui_Returns_Wav;
var
  LService: TCoquiTTSService;
begin
  // The extension decides how the audio is played
  LService := TCoquiTTSService.Create('', 'http://127.0.0.1');
  try
    Assert.AreEqual('.wav', LService.FormatExt);
  finally
    LService.Free;
  end;
end;

function PollyServer: TLocalServer;
begin
  Result := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.StartsWith('GET') then
        Result := '{"Voices":[{"Id":"Olivia","Name":"Olivia","Gender":"Female","SupportedEngines":["neural"]},' +
          '{"Id":"Nicole","Name":"Nicole","Gender":"Female","SupportedEngines":["standard"]}]}'
      else
        Result := 'audio';
    end);
end;

procedure TTextToSpeechDocTests.Polly_Uses_An_Engine_The_Voice_Has;
var
  LServer: TLocalServer;
  LService: TAmazonPollyService;
begin
  LServer := PollyServer;
  LService := TAmazonPollyService.Create('id', 'secret', 'ap-southeast-2');
  try
    LService.ServiceURL := LServer.URL;
    Assert.AreEqual('audio', Say(LService, 'hi', 'Nicole'));
    Assert.AreEqual('audio', Say(LService, 'hi', 'Olivia'));
    Assert.AreEqual(3, LServer.CountOf(''), 'voices are listed once');
    Assert.AreEqual('standard', Value(LServer.Body(1), 'Engine'));
    Assert.AreEqual('neural', Value(LServer.Body(2), 'Engine'));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

procedure TTextToSpeechDocTests.Polly_Without_A_Voice_Uses_The_Default;
var
  LServer: TLocalServer;
  LService: TAmazonPollyService;
begin
  LServer := PollyServer;
  LService := TAmazonPollyService.Create('id', 'secret', 'ap-southeast-2');
  try
    LService.ServiceURL := LServer.URL;
    Say(LService, 'hi');
    Assert.AreEqual('Olivia', Value(LServer.Body(LServer.CountOf('') - 1), 'VoiceId'));
  finally
    LService.Free;
    LServer.Free;
  end;
end;

{ TSpeechToTextDocTests }

procedure TSpeechToTextDocTests.WriteAudio(const AExtension: string; const ABytes: TArray<Byte>);
begin
  TearDown;
  FFileName := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + AExtension);
  TFile.WriteAllBytes(FFileName, ABytes);
end;

procedure TSpeechToTextDocTests.TearDown;
begin
  if FFileName <> '' then
    TFile.Delete(FFileName);
  FFileName := '';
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

function MicrosoftText(AServer: TLocalServer; const AFileName: string): string;
var
  LService: TMicrosoftSpeechToText;
begin
  LService := TMicrosoftSpeechToText.Create('k', '', AServer.URL);
  try
    Result := LService.TranscribeAudio(AFileName, '');
  finally
    LService.Free;
  end;
end;

procedure TSpeechToTextDocTests.Microsoft_Request_Matches;
var
  LServer: TLocalServer;
begin
  WriteAudio('.wav', TEncoding.ASCII.GetBytes('RIFFdata'));
  LServer := Reply(200, '{"RecognitionStatus":"Success","DisplayText":"Hello.","Offset":1,"Duration":2}');
  try
    Assert.AreEqual('Hello.', MicrosoftText(LServer, FFileName));
    Assert.AreEqual('POST /speech/recognition/conversation/cognitiveservices/v1', LServer.Request(0));
    Assert.Contains(LServer.Query(0), 'language=en-US');
    Assert.AreEqual('k', LServer.Header(0, 'Ocp-Apim-Subscription-Key'));
    Assert.StartsWith('audio/wav; codecs=audio/pcm; samplerate=16000', LServer.Header(0, 'Content-Type'));
    Assert.AreEqual('RIFFdata', LServer.Body(0));
  finally
    LServer.Free;
  end;
end;

procedure TSpeechToTextDocTests.Microsoft_No_Match_Is_Empty;
var
  LServer: TLocalServer;
begin
  WriteAudio('.wav', [1]);
  LServer := Reply(200, '{"RecognitionStatus":"NoMatch","Offset":1,"Duration":2}');
  try
    Assert.AreEqual('', MicrosoftText(LServer, FFileName));
  finally
    LServer.Free;
  end;
end;

procedure TSpeechToTextDocTests.Microsoft_Error_Is_Raised;
var
  LServer: TLocalServer;
begin
  WriteAudio('.wav', [1]);
  LServer := Reply(401, '{"error":{"code":"401","message":"Access denied"}}');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        MicrosoftText(LServer, FFileName);
      end, Exception, 'Access denied');
  finally
    LServer.Free;
  end;
end;

function GoogleText(AServer: TLocalServer; const AFileName: string): string;
var
  LService: TGoogleSpeechToText;
  LSettings: TIniFile;
begin
  LSettings := NoSettings;
  LService := TGoogleSpeechToText.Create('id', 'secret', '', AServer.URL, LSettings);
  try
    LService.OAuth2.AccessToken := 'tok';
    LService.OAuth2.AccessTokenExpiry := Now + 1;
    Result := LService.TranscribeAudio(AFileName, '');
  finally
    LService.Free;
    LSettings.Free;
  end;
end;

procedure TSpeechToTextDocTests.Google_Wav_Is_Not_Called_Flac;
var
  LServer: TLocalServer;
begin
  // A WAV or FLAC header says what the audio is, so nothing need be sent
  WriteAudio('.wav', TEncoding.ASCII.GetBytes('RIFFdata'));
  LServer := Reply(200, '{"results":[{"alternatives":[{"transcript":"hi"}]}]}');
  try
    Assert.AreEqual('hi', GoogleText(LServer, FFileName));
    Assert.AreEqual('', Value(LServer.Body(0), 'config.encoding'));
    Assert.AreEqual('en-US', Value(LServer.Body(0), 'config.languageCode'));
    Assert.AreEqual('UklGRmRhdGE=', Value(LServer.Body(0), 'audio.content'));
  finally
    LServer.Free;
  end;
end;

procedure TSpeechToTextDocTests.Google_Mp3_And_Ogg_Give_Encoding_And_Rate;
var
  LServer: TLocalServer;
begin
  LServer := Reply(200, '{"results":[{"alternatives":[{"transcript":"hi"}]}]}');
  try
    // An MPEG 1 layer 3 frame at 44100 Hz after an ID3 tag of 3 bytes
    WriteAudio('.mp3', TEncoding.ASCII.GetBytes('ID3') + [4, 0, 0, 0, 0, 0, 3, 1, 2, 3, $FF, $FB, $90, $00]);
    GoogleText(LServer, FFileName);
    // MP3 exists only in this version
    Assert.AreEqual('POST /v1p1beta1/speech:recognize', LServer.Request(0));
    Assert.AreEqual('MP3', Value(LServer.Body(0), 'config.encoding'));
    Assert.AreEqual('44100', Value(LServer.Body(0), 'config.sampleRateHertz'));

    // OpusHead, version 1, one channel, pre-skip 0, 16000 Hz
    WriteAudio('.ogg', TEncoding.ASCII.GetBytes('OggS----OpusHead') + [1, 1, 0, 0, $80, $3E, 0, 0]);
    GoogleText(LServer, FFileName);
    Assert.AreEqual('OGG_OPUS', Value(LServer.Body(1), 'config.encoding'));
    Assert.AreEqual('16000', Value(LServer.Body(1), 'config.sampleRateHertz'));
  finally
    LServer.Free;
  end;
end;

procedure TSpeechToTextDocTests.Google_All_Results_Are_Returned;
var
  LServer: TLocalServer;
begin
  WriteAudio('.wav', [1]);
  LServer := Reply(200, '{"results":[{"alternatives":[{"transcript":"one"}]},{"alternatives":[{"transcript":" two"}]}]}');
  try
    Assert.AreEqual('one two', GoogleText(LServer, FFileName));
  finally
    LServer.Free;
  end;
  // Silence
  LServer := Reply(200, '{"totalBilledTime":"15s"}');
  try
    Assert.AreEqual('', GoogleText(LServer, FFileName));
  finally
    LServer.Free;
  end;
end;

procedure TSpeechToTextDocTests.Google_Error_Is_Raised;
var
  LServer: TLocalServer;
begin
  WriteAudio('.wav', [1]);
  LServer := Reply(400, '{"error":{"code":400,"message":"Bad encoding","status":"INVALID_ARGUMENT"}}');
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        GoogleText(LServer, FFileName);
      end, Exception, 'Bad encoding');
  finally
    LServer.Free;
  end;
end;

{ TStreamingSpeechDocTests }

type
  // Stands in for the socket and notes what is sent, as lengths and texts
  TFakeSendThread = class(TBaseSendThread)
  private
    FConnected: Boolean;
    FLog: TStrings;
    FAudio: TStream;
  protected
    function Connected: Boolean; override;
    procedure Connect; override;
    procedure Disconnect; override;
    procedure ProcessMessages; override;
    function EndMessage: string; override;
    function MinChunk: Integer; override;
    function MaxChunk: Integer; override;
  public
    procedure HandlePacket(const APacket: string); override;
    procedure WriteData(data: string); override;
    procedure WriteDataStream(m: TStream); override;
  end;

function TFakeSendThread.Connected: Boolean;
begin
  Result := FConnected;
end;

procedure TFakeSendThread.Connect;
begin
  FConnected := True;
  FLog.Add('connect');
end;

procedure TFakeSendThread.Disconnect;
begin
  FConnected := False;
end;

procedure TFakeSendThread.ProcessMessages;
begin
  // The service closes the connection once it has been told of the end
  if FLog.IndexOf('END') >= 0 then
    FConnected := False;
end;

function TFakeSendThread.EndMessage: string;
begin
  Result := 'END';
end;

function TFakeSendThread.MinChunk: Integer;
begin
  Result := 10;
end;

function TFakeSendThread.MaxChunk: Integer;
begin
  Result := 16;
end;

procedure TFakeSendThread.HandlePacket(const APacket: string);
begin
end;

procedure TFakeSendThread.WriteData(data: string);
begin
  FLog.Add(data);
end;

procedure TFakeSendThread.WriteDataStream(m: TStream);
begin
  FLog.Add(m.Size.ToString);
  FAudio.CopyFrom(m, 0);
end;

type
  // Has just received something when it is freed, and takes a moment to end, as
  // a secure connection does
  TSlowSendThread = class(TFakeSendThread)
  private
    FSaid: Boolean;
  protected
    procedure Disconnect; override;
    procedure ProcessMessages; override;
  public
    procedure HandlePacket(const APacket: string); override;
  end;

procedure TSlowSendThread.Disconnect;
begin
  Sleep(100);
  inherited;
end;

procedure TSlowSendThread.ProcessMessages;
begin
  inherited;
  if FSaid then
    Exit;
  FSaid := True;
  Queue(procedure
    begin
      HandlePacket('too late');
    end);
end;

procedure TSlowSendThread.HandlePacket(const APacket: string);
begin
  ReportText(APacket);
end;

// Waiting for a thread to end hands over what it has queued. VoiceRecognition
// then used what its form had freed already.
procedure TStreamingSpeechDocTests.Nothing_Is_Reported_While_Being_Freed;
var
  LThread: TSlowSendThread;
  LLog: TStringList;
begin
  FHeard := '';
  LLog := TStringList.Create;
  LThread := TSlowSendThread.Create(True);
  try
    LThread.FLog := LLog;
    LThread.OnHandleSpeechRecognitionCompletion := Hear;
    LThread.Start;
    LThread.Open;
    Sleep(150);
    Assert.IsTrue(LThread.FSaid, 'nothing had arrived');
    FreeAndNil(LThread);
    Assert.AreEqual('', FHeard);
  finally
    LThread.Free;
    LLog.Free;
  end;
end;

// Sends pieces of the given sizes, then the end. Returns the log.
function Stream(const ASizes: array of Integer; AFinish: Boolean; AAudio: TStream): string;
var
  LThread: TFakeSendThread;
  LLog: TStringList;
  LPiece: TMemoryStream;
  LSize, I: Integer;
  LByte: Byte;
begin
  LLog := TStringList.Create;
  LThread := TFakeSendThread.Create(True);
  try
    LThread.FLog := LLog;
    LThread.FAudio := AAudio;
    LThread.Start;
    LByte := 0;
    for LSize in ASizes do
    begin
      LPiece := TMemoryStream.Create;
      for I := 1 to LSize do
      begin
        Inc(LByte);
        LPiece.WriteBuffer(LByte, 1);
      end;
      LThread.Add(LPiece);
    end;
    if AFinish then
      LThread.Finish;
    Sleep(150);
    FreeAndNil(LThread); // waits for it to end
    LLog.Delimiter := ' ';
    LLog.StrictDelimiter := True;
    Result := LLog.DelimitedText;
  finally
    LThread.Free;
    LLog.Free;
  end;
end;

procedure TStreamingSpeechDocTests.No_Audio_Is_Lost;
var
  LAudio: TMemoryStream;
  I: Integer;
begin
  LAudio := TMemoryStream.Create;
  try
    Stream([6, 6, 6, 6, 40, 3], True, LAudio);
    Assert.AreEqual(67, Integer(LAudio.Size));
    for I := 0 to LAudio.Size - 1 do
      Assert.AreEqual(I + 1, Integer(PByte(LAudio.Memory)[I]), 'out of order');
  finally
    LAudio.Free;
  end;
end;

procedure TStreamingSpeechDocTests.End_Of_Recording_Is_Announced_After_The_Audio;
var
  LAudio: TMemoryStream;
begin
  LAudio := TMemoryStream.Create;
  try
    // 12 is enough to send; 20 is over the limit for one message; 3 is left over
    Assert.AreEqual('connect 12 16 7 END', Stream([6, 6, 20, 3], True, LAudio));
    // Nothing was said, so there is nothing to connect for
    Assert.AreEqual('', Stream([], True, LAudio));
  finally
    LAudio.Free;
  end;
end;

type
  // EndMessage is protected
  TPeek = class(TBaseSendThread);

procedure TStreamingSpeechDocTests.Each_Service_Has_Its_End_Message;
var
  LThread: TBaseSendThread;
begin
  LThread := TDeepGramSendThread.Create(True, 'k');
  try
    Assert.AreEqual('CloseStream', Value(TPeek(LThread).EndMessage, 'type'));
  finally
    LThread.Free;
  end;
  LThread := TAssemblyAiSendThread.Create(True, 'k');
  try
    Assert.AreEqual('Terminate', Value(TPeek(LThread).EndMessage, 'type'));
    Assert.IsTrue(TPeek(LThread).MaxChunk <= 32000, 'at most 1000 ms in a message');
    Assert.IsTrue(TPeek(LThread).SmallestChunk >= 640, 'at least 20 ms in a message');
  finally
    LThread.Free;
  end;
  LThread := TRevAiSendThread.Create(True, 'k');
  try
    Assert.AreEqual('EOS', TPeek(LThread).EndMessage);
    Assert.IsTrue(TPeek(LThread).MinChunk >= 8000, 'at least 250 ms in a message');
  finally
    LThread.Free;
  end;
end;

procedure TStreamingSpeechDocTests.Hear(const AText: string);
begin
  FHeard := FHeard + '[' + AText + ']';
end;

// With noise, a pause may go unnoticed, and speech_final is then never sent
procedure TStreamingSpeechDocTests.Deepgram_Does_Not_Wait_For_Speech_Final;
const
  PART = '{"type":"Results","is_final":true,"speech_final":false,"channel":{"alternatives":[{"transcript":"%s"}]}}';
var
  LThread: TDeepGramSendThread;
begin
  FHeard := '';
  LThread := TDeepGramSendThread.Create(True, 'k');
  try
    Assert.Contains(LThread.URL, 'utterance_end_ms=');
    Assert.Contains(LThread.URL, 'interim_results=true'); // which that needs
    LThread.OnHandleSpeechRecognitionCompletion := Hear;
    LThread.HandlePacket(Format(PART, ['turn the lights off']));
    LThread.HandlePacket('{"type":"UtteranceEnd","channel":[0,1],"last_word_end":2.0}');
    Assert.AreEqual('[turn the lights off]', FHeard);
    // Nothing was said in the part after it
    LThread.HandlePacket(Format(PART, ['and on']));
    LThread.HandlePacket(Format(PART, ['']));
    Assert.AreEqual('[turn the lights off][and on]', FHeard);
    LThread.HandlePacket('{"type":"UtteranceEnd","channel":[0,1],"last_word_end":2.0}');
    Assert.AreEqual('[turn the lights off][and on]', FHeard);
  finally
    LThread.Free;
  end;
end;

procedure TStreamingSpeechDocTests.Refused_Connection_Is_Reported_Once;
var
  LServer: TLocalServer;
  LThread: TDeepGramSendThread;
  LRecording, I: Integer;
  LAudio: TMemoryStream;

  procedure Wait(AMilliseconds: Integer);
  var
    LStart: UInt64;
  begin
    LStart := TThread.GetTickCount64;
    while TThread.GetTickCount64 - LStart < UInt64(AMilliseconds) do
      CheckSynchronize(10);
  end;

begin
  FHeard := '';
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 401;
      Result := '{"err_code":"INVALID_AUTH","err_msg":"Invalid credentials."}';
    end);
  LThread := TDeepGramSendThread.Create(True, 'wrong');
  try
    LThread.URL := LServer.URL + '/v1/listen';
    LThread.OnError := Hear;
    LThread.Start;
    // It must be possible to try again after the recording has ended
    for LRecording := 1 to 2 do
    begin
      FHeard := '';
      for I := 1 to 5 do
      begin
        LAudio := TMemoryStream.Create;
        LAudio.Size := 3200;
        LThread.Add(LAudio);
      end;
      Wait(700);
      Assert.Contains(FHeard, '401');
      Assert.AreEqual(1, FHeard.CountChar('['), FHeard);
      Assert.AreEqual(LRecording, LServer.CountOf('GET '));
      LThread.Finish;
    end;
  finally
    LThread.Free;
    LServer.Free;
  end;
end;

type
  // NoteClose and FProblem are protected
  TPeekClose = class(TDeepGramSendThread);

procedure TStreamingSpeechDocTests.Close_With_An_Error_Is_Noted;
var
  LThread: TDeepGramSendThread;
  LCode: Integer;
begin
  LThread := TDeepGramSendThread.Create(True, 'k');
  try
    // 1005 and 0: the connection ended without a code
    for LCode in TArray<Integer>.Create(0, 1000, 1001, 1005) do
      TPeekClose(LThread).NoteClose(LCode, '');
    Assert.AreEqual('', TPeekClose(LThread).FProblem);
    TPeekClose(LThread).NoteClose(1008, 'no');
    Assert.Contains(TPeekClose(LThread).FProblem, '1008 no');
  finally
    LThread.Free;
  end;
end;

procedure TStreamingSpeechDocTests.Deepgram_Joins_The_Final_Parts;
const
  PART = '{"type":"Results","is_final":%s,"speech_final":%s,"channel":{"alternatives":[{"transcript":"%s"}]}}';
var
  LThread: TDeepGramSendThread;
begin
  FHeard := '';
  LThread := TDeepGramSendThread.Create(True, 'k');
  try
    LThread.OnHandleSpeechRecognitionCompletion := Hear;
    LThread.HandlePacket(Format(PART, ['false', 'false', 'turn the']));
    LThread.HandlePacket(Format(PART, ['true', 'false', 'turn the lights']));
    LThread.HandlePacket(Format(PART, ['true', 'true', 'off please']));
    Assert.AreEqual('[turn the lights off please]', FHeard);
    LThread.HandlePacket(Format(PART, ['true', 'true', '']));
    Assert.AreEqual('[turn the lights off please]', FHeard);
    // The stream was closed before the speaker paused
    LThread.HandlePacket(Format(PART, ['true', 'false', 'and then']));
    LThread.HandlePacket('{"type":"Metadata","request_id":"r","duration":1.0}');
    Assert.AreEqual('[turn the lights off please][and then]', FHeard);
  finally
    LThread.Free;
  end;
end;

procedure TStreamingSpeechDocTests.AssemblyAI_Reports_The_End_Of_A_Turn;
var
  LThread: TAssemblyAiSendThread;
begin
  FHeard := '';
  LThread := TAssemblyAiSendThread.Create(True, 'k');
  try
    LThread.OnHandleSpeechRecognitionCompletion := Hear;
    LThread.HandlePacket('{"type":"Begin","id":"x","expires_at":1}');
    LThread.HandlePacket('{"type":"Turn","end_of_turn":false,"transcript":"hel"}');
    LThread.HandlePacket('{"type":"Turn","end_of_turn":true,"transcript":"hello"}');
    LThread.HandlePacket('{"type":"Termination","audio_duration_seconds":1}');
    Assert.AreEqual('[hello]', FHeard);
  finally
    LThread.Free;
  end;
end;

procedure TStreamingSpeechDocTests.RevAI_Joins_The_Elements;
var
  LThread: TRevAiSendThread;
begin
  FHeard := '';
  LThread := TRevAiSendThread.Create(True, 'k');
  try
    LThread.OnHandleSpeechRecognitionCompletion := Hear;
    LThread.HandlePacket('{"type":"connected","id":"s1"}');
    LThread.HandlePacket('{"type":"partial","elements":[{"type":"text","value":"hi"}]}');
    LThread.HandlePacket('{"type":"final","elements":[{"type":"text","value":"Hi"},' +
      '{"type":"punct","value":" "},{"type":"text","value":"there"},{"type":"punct","value":"."}]}');
    Assert.AreEqual('[Hi there.]', FHeard);
  finally
    LThread.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTextToSpeechDocTests);
  TDUnitX.RegisterTestFixture(TSpeechToTextDocTests);
  TDUnitX.RegisterTestFixture(TStreamingSpeechDocTests);

end.
