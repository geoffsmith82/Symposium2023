unit Test.SpeechRequests;

// Text to speech and speech to text are tried again when the provider is busy,
// can be cancelled, and have a time limit, with every provider. Servers on this
// machine play the provider, and nothing is heard. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.IniFiles,
  DUnitX.TestFramework,
  uAudioPlayer,
  uTTS,
  uSTT,
  Test.LocalServer,
  Intelligence.Connection,
  Intelligence.Speech;

type
  [TestFixture]
  TSpeechRequestTests = class
  private
    FServer: TLocalServer;
    FArrived, FRelease: TEvent;
    FConnection: TIntelligenceConnection;
    FSpeaker: TIntelligenceTextToSpeech;
    FListener: TIntelligenceSpeechToText;
    FPlayer: IAudioPlayer;
    FSettings: TIniFile;
    FAudioFile: string;
    FCancelled, FErrors, FResults, FPlayed: Integer;
    FErrorClass, FTranscript: string;
    procedure NoteCancelled(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure NoteSpeech(Sender: TObject; const AText: string; ASpeech: TMemoryStream; const AFileName: string);
    procedure NotePlayed(Sender: TObject);
    procedure NoteTranscript(Sender: TObject; const AFileName, ATranscript: string);
    procedure CancelOnLog(Sender: TObject; const AMessage: string);
    procedure Serve(const AResponder: TLocalResponder);
    procedure ServeSilence;
    procedure ServeBusy(const AWait: string);
    function CreateSpeaker(const AProvider: string): TBaseTextToSpeech;
    function CreateListener(const AProvider: string): TBaseSpeechToText;
    // What came of it: 'ok', or the class name and message of the exception
    function Say(AService: TBaseTextToSpeech): string;
    function Hear(AService: TBaseSpeechToText): string;
    // Connects the components to the server, as AProvider
    procedure Use(const AProvider: string);
    // Runs the events until the requests are over. Returns how long it took.
    function Finish: Int64;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Every_Voice_Recovers;
    [Test] procedure Every_Listener_Recovers_And_Sends_All_Again;
    [Test] procedure Every_Provider_Gives_Up;
    [Test] procedure Every_Provider_Has_The_Time_Limit;
    [Test] procedure Every_Voice_Can_Be_Cancelled;
    [Test] procedure Every_Listener_Can_Be_Cancelled;
    [Test] procedure The_Limit_Is_For_All_Requests_Together;
    [Test] procedure The_Components_Have_The_Settings;
    [Test] procedure The_Blocking_Calls_Have_The_Time_Limit;
    [Test] procedure Cancel_Stops_The_Audio;
    [Test] procedure Playing_Does_Not_Count_For_The_Limit;
    [Test] procedure A_Player_That_Cannot_Stop_Still_Works;
    [Test] procedure Freeing_The_Component_Stops_The_Audio;
    [Test] procedure Synchronous_Calls_Raise;
    [Test] procedure A_Result_That_Just_Arrived_Is_Dropped;
    [Test] procedure They_Go_On_Afterwards;
  end;

implementation

uses
  System.IOUtils,
  System.Diagnostics,
  System.Generics.Collections,
  uAIRequest,
  uTTS.OpenAI,
  uTTS.ElevenLabs,
  uTTS.Microsoft.Cognitive,
  uTTS.GoogleSpeech,
  uTTS.Coqui,
  uSTT.OpenAI.Whisper.Online,
  uSTT.Microsoft,
  uSTT.Google,
  Intelligence.Types,
  Intelligence.Providers;

const
  SOON = 3000; // ms. Nothing here ends by itself before 20 seconds
  VOICES: array[0..4] of string = ('OpenAI', 'ElevenLabs', 'Microsoft', 'Google', 'Coqui');
  LISTENERS: array[0..2] of string = ('OpenAI', 'Microsoft', 'Google');
  TEST_PROVIDER = 'SpeechRequestTest';
  BUSY = '{"error":{"message":"busy"}}';

type
  // Plays for ever, until it is stopped
  TEndlessPlayer = class(TInterfacedObject, IAudioPlayer, IStoppableAudioPlayer)
  public
    class var Playing, Stopped: Integer;
    procedure PlayFile(const AFileName: string);
    procedure PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

  // Like one that a program registered before players could be stopped
  TShortPlayer = class(TInterfacedObject, IAudioPlayer)
  public
    class var Milliseconds: Integer;
    procedure PlayFile(const AFileName: string);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

procedure TEndlessPlayer.PlayFile(const AFileName: string);
begin
  raise EAudioPlayerError.Create('nothing could stop this');
end;

procedure TEndlessPlayer.PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
var
  LWatch: TStopwatch;
begin
  TInterlocked.Increment(Playing);
  LWatch := TStopwatch.StartNew;
  while not AStop() and (LWatch.ElapsedMilliseconds < 20000) do
    Sleep(20);
  if LWatch.ElapsedMilliseconds < 20000 then
    TInterlocked.Increment(Stopped);
end;

function TEndlessPlayer.SupportsFormat(const AExtension: string): Boolean;
begin
  Result := True;
end;

function TEndlessPlayer.Description: string;
begin
  Result := 'Endless';
end;

procedure TShortPlayer.PlayFile(const AFileName: string);
begin
  Sleep(Milliseconds);
end;

function TShortPlayer.SupportsFormat(const AExtension: string): Boolean;
begin
  Result := True;
end;

function TShortPlayer.Description: string;
begin
  Result := 'Short';
end;

// What the provider answers when all is well. The requests differ enough to
// tell them apart.
function GoodReply(const AProvider, ARequest: string): string;
begin
  if ARequest.Contains('/audio/transcriptions') then
    Result := '{"text":"hello"}'
  else if ARequest.Contains('/speech/recognition/') then
    Result := '{"RecognitionStatus":"Success","DisplayText":"hello"}'
  else if ARequest.Contains('speech:recognize') then
    Result := '{"results":[{"alternatives":[{"transcript":"hello"}]}]}'
  else if ARequest.Contains('/chat/completions') then
    Result := '{"choices":[{"finish_reason":"stop","message":{"audio":{"data":"YXVkaW8=","transcript":"x"}}}]}'
  else if ARequest.Contains('text:synthesize') then
    Result := '{"audioContent":"YXVkaW8="}'
  else
    Result := 'audio'; // and Microsoft's token
end;

{ TSpeechRequestTests }

procedure TSpeechRequestTests.Setup;
begin
  FPlayer := TAudioPlayer.CurrentPlayer;
  TShortPlayer.Milliseconds := 0;
  TAudioPlayer.RegisterPlayer(TShortPlayer.Create);
  TEndlessPlayer.Playing := 0;
  TEndlessPlayer.Stopped := 0;
  FServer := nil;
  FArrived := TEvent.Create(nil, True, False, '');
  FRelease := TEvent.Create(nil, True, False, '');
  FSettings := TIniFile.Create(TPath.Combine(TPath.GetTempPath, 'no-such-file.ini'));
  FAudioFile := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.wav');
  TFile.WriteAllText(FAudioFile, 'sound of someone speaking', TEncoding.ASCII);
  FConnection := TIntelligenceConnection.Create(nil);
  FSpeaker := TIntelligenceTextToSpeech.Create(nil);
  FSpeaker.Connection := FConnection;
  FSpeaker.Voice := 'v';
  FSpeaker.OnCancelled := NoteCancelled;
  FSpeaker.OnError := NoteError;
  FSpeaker.OnSpeech := NoteSpeech;
  FSpeaker.OnFinishedPlaying := NotePlayed;
  FListener := TIntelligenceSpeechToText.Create(nil);
  FListener.Connection := FConnection;
  FListener.Model := 'm';
  FListener.OnCancelled := NoteCancelled;
  FListener.OnError := NoteError;
  FListener.OnTranscription := NoteTranscript;
  FCancelled := 0;
  FErrors := 0;
  FResults := 0;
  FPlayed := 0;
  FErrorClass := '';
  FTranscript := '';
end;

procedure TSpeechRequestTests.TearDown;
begin
  FRelease.SetEvent;
  FreeAndNil(FSpeaker);
  FreeAndNil(FListener);
  FreeAndNil(FConnection);
  FreeAndNil(FServer);
  FreeAndNil(FRelease);
  FreeAndNil(FArrived);
  FreeAndNil(FSettings);
  TFile.Delete(FAudioFile);
  TIntelligenceProviders.UnregisterProvider(TEST_PROVIDER);
  TAudioPlayer.RegisterPlayer(FPlayer);
  FPlayer := nil;
end;

procedure TSpeechRequestTests.NoteCancelled(Sender: TObject);
begin
  Inc(FCancelled);
end;

procedure TSpeechRequestTests.NoteError(Sender: TObject; AException: Exception);
begin
  Inc(FErrors);
  FErrorClass := AException.ClassName;
end;

procedure TSpeechRequestTests.NoteSpeech(Sender: TObject; const AText: string;
  ASpeech: TMemoryStream; const AFileName: string);
begin
  Inc(FResults);
end;

procedure TSpeechRequestTests.NotePlayed(Sender: TObject);
begin
  Inc(FPlayed);
end;

procedure TSpeechRequestTests.NoteTranscript(Sender: TObject; const AFileName, ATranscript: string);
begin
  Inc(FResults);
  FTranscript := ATranscript;
end;

procedure TSpeechRequestTests.CancelOnLog(Sender: TObject; const AMessage: string);
begin
  FSpeaker.Cancel;
  FListener.Cancel;
end;

procedure TSpeechRequestTests.Serve(const AResponder: TLocalResponder);
begin
  FRelease.SetEvent;
  FreeAndNil(FServer);
  FArrived.ResetEvent;
  FRelease.ResetEvent;
  FServer := TLocalServer.Create(AResponder);
end;

procedure TSpeechRequestTests.ServeSilence;
var
  LArrived, LRelease: TEvent;
begin
  LArrived := FArrived;
  LRelease := FRelease;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      LArrived.SetEvent;
      LRelease.WaitFor(20000);
      Result := '{}';
    end);
end;

procedure TSpeechRequestTests.ServeBusy(const AWait: string);
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      FServer.ReplyHeaders.Values['retry-after-ms'] := AWait;
      AStatus := 503;
      Result := BUSY;
    end);
end;

function TSpeechRequestTests.CreateSpeaker(const AProvider: string): TBaseTextToSpeech;
begin
  if AProvider = 'OpenAI' then
  begin
    Result := TOpenAITextToSpeech.Create('k');
    TOpenAITextToSpeech(Result).BaseURL := FServer.URL;
  end
  else if AProvider = 'ElevenLabs' then
  begin
    Result := TElevenLabsService.Create('k');
    TElevenLabsService(Result).BaseURL := FServer.URL;
  end
  else if AProvider = 'Microsoft' then
    Result := TMicrosoftCognitiveService.Create('k', FServer.URL)
  else if AProvider = 'Google' then
  begin
    Result := TGoogleSpeechService.Create('id', 'secret', '', FServer.URL, FSettings);
    TGoogleSpeechService(Result).OAuth2.AccessToken := 'tok';
    TGoogleSpeechService(Result).OAuth2.AccessTokenExpiry := Now + 1;
  end
  else
    Result := TCoquiTTSService.Create('', FServer.URL);
end;

function TSpeechRequestTests.CreateListener(const AProvider: string): TBaseSpeechToText;
begin
  if AProvider = 'OpenAI' then
  begin
    Result := TOpenAiWhisperOnline.Create('k', '', '');
    TOpenAiWhisperOnline(Result).BaseURL := FServer.URL;
  end
  else if AProvider = 'Microsoft' then
    Result := TMicrosoftSpeechToText.Create('k', '', FServer.URL)
  else
  begin
    Result := TGoogleSpeechToText.Create('id', 'secret', '', FServer.URL, FSettings);
    TGoogleSpeechToText(Result).OAuth2.AccessToken := 'tok';
    TGoogleSpeechToText(Result).OAuth2.AccessTokenExpiry := Now + 1;
  end;
end;

function TSpeechRequestTests.Say(AService: TBaseTextToSpeech): string;
var
  LAudio: TMemoryStream;
begin
  try
    LAudio := AService.TextToSpeech('hi', 'v');
    try
      Result := 'no audio';
      if Assigned(LAudio) and (LAudio.Size = 5) then
        Result := 'ok';
    finally
      LAudio.Free;
    end;
  except
    on E: Exception do
      Result := E.ClassName + ' ' + E.Message;
  end;
end;

function TSpeechRequestTests.Hear(AService: TBaseSpeechToText): string;
begin
  try
    Result := AService.TranscribeAudio(FAudioFile, 'm');
    if Result = 'hello' then
      Result := 'ok';
  except
    on E: Exception do
      Result := E.ClassName + ' ' + E.Message;
  end;
end;

procedure TSpeechRequestTests.Use(const AProvider: string);
var
  LInfo: TIntelligenceProviderInfo;
  LProvider: string;
begin
  LProvider := AProvider;
  TIntelligenceProviders.UnregisterProvider(TEST_PROVIDER);
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := TEST_PROVIDER;
  LInfo.Capabilities := [icTextToSpeech, icSpeechToText];
  LInfo.TTSFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
    begin
      Result := CreateSpeaker(LProvider);
    end;
  LInfo.STTFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseSpeechToText
    begin
      Result := CreateListener(LProvider);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);
  FConnection.Provider := TEST_PROVIDER;
end;

function TSpeechRequestTests.Finish: Int64;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while (FSpeaker.Busy or FListener.Busy) and (LWatch.ElapsedMilliseconds < 15000) do
    CheckSynchronize(5);
  Result := LWatch.ElapsedMilliseconds;
  CheckSynchronize;
  Assert.IsFalse(FSpeaker.Busy or FListener.Busy, 'never ended');
end;

procedure TSpeechRequestTests.Every_Voice_Recovers;
var
  LProvider: string;
  LFailed: TStringList;
  LService: TBaseTextToSpeech;
begin
  LFailed := TStringList.Create;
  try
    for LProvider in VOICES do
    begin
      LFailed.Clear;
      Serve(
        function(const ARequest, ABody: string; var AStatus: Integer): string
        begin
          // Each kind of request fails the first time
          if LFailed.IndexOf(ARequest) < 0 then
          begin
            LFailed.Add(ARequest);
            FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
            AStatus := 503;
            Exit(BUSY);
          end;
          Result := GoodReply(LProvider, ARequest);
        end);
      LService := CreateSpeaker(LProvider);
      try
        Assert.AreEqual('ok', Say(LService), LProvider);
        Assert.AreEqual(2 * LFailed.Count, FServer.CountOf(''), LProvider);
      finally
        LService.Free;
      end;
    end;
  finally
    LFailed.Free;
  end;
end;

procedure TSpeechRequestTests.Every_Listener_Recovers_And_Sends_All_Again;
var
  LProvider: string;
  LFailed: Boolean;
  LService: TBaseSpeechToText;
begin
  for LProvider in LISTENERS do
  begin
    LFailed := False;
    Serve(
      function(const ARequest, ABody: string; var AStatus: Integer): string
      begin
        if not LFailed then
        begin
          LFailed := True;
          FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
          AStatus := 503;
          Exit(BUSY);
        end;
        Result := GoodReply(LProvider, ARequest);
      end);
    LService := CreateListener(LProvider);
    try
      Assert.AreEqual('ok', Hear(LService), LProvider);
      Assert.AreEqual(2, FServer.CountOf('POST'), LProvider);
      // The file was read to its end for the first try
      Assert.IsTrue(FServer.Body(0) <> '', LProvider);
      Assert.AreEqual(FServer.Body(0), FServer.Body(1), LProvider);
      Assert.AreEqual(FServer.Header(0, 'Content-Type'), FServer.Header(1, 'Content-Type'), LProvider);
    finally
      LService.Free;
    end;
  end;
end;

procedure TSpeechRequestTests.Every_Provider_Gives_Up;
var
  LProvider: string;
  LSpeaker: TBaseTextToSpeech;
  LListener: TBaseSpeechToText;
begin
  for LProvider in VOICES do
  begin
    ServeBusy('1');
    LSpeaker := CreateSpeaker(LProvider);
    try
      LSpeaker.MaxRetries := 2;
      Assert.AreNotEqual('ok', Say(LSpeaker), LProvider);
      Assert.AreEqual(3, FServer.CountOf(''), LProvider);
    finally
      LSpeaker.Free;
    end;
  end;
  for LProvider in LISTENERS do
  begin
    ServeBusy('1');
    LListener := CreateListener(LProvider);
    try
      LListener.MaxRetries := 0;
      Assert.Contains(Hear(LListener), '503', LProvider);
      Assert.AreEqual(1, FServer.CountOf(''), LProvider);
    finally
      LListener.Free;
    end;
  end;
end;

procedure TSpeechRequestTests.Every_Provider_Has_The_Time_Limit;
var
  LProvider: string;
  LSpeaker: TBaseTextToSpeech;
  LListener: TBaseSpeechToText;
  LWatch: TStopwatch;

  procedure CheckTime;
  begin
    Assert.IsTrue((LWatch.ElapsedMilliseconds > 800) and (LWatch.ElapsedMilliseconds < 1000 + SOON),
      Format('%s took %d ms', [LProvider, LWatch.ElapsedMilliseconds]));
  end;

begin
  for LProvider in VOICES do
  begin
    ServeSilence;
    LSpeaker := CreateSpeaker(LProvider);
    try
      LSpeaker.TimeLimit := 1;
      LWatch := TStopwatch.StartNew;
      Assert.StartsWith('ELLMTimeLimit', Say(LSpeaker), LProvider);
      CheckTime;
    finally
      LSpeaker.Free;
    end;
  end;
  for LProvider in LISTENERS do
  begin
    ServeSilence;
    LListener := CreateListener(LProvider);
    try
      LListener.TimeLimit := 1;
      LWatch := TStopwatch.StartNew;
      Assert.StartsWith('ELLMTimeLimit', Hear(LListener), LProvider);
      CheckTime;
    finally
      LListener.Free;
    end;
  end;
end;

procedure TSpeechRequestTests.Every_Voice_Can_Be_Cancelled;
var
  LProvider: string;
  LTime: Int64;
begin
  for LProvider in VOICES do
  begin
    FCancelled := 0;
    ServeSilence;
    Use(LProvider);
    FSpeaker.Speak('hi');
    Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000), LProvider);
    FSpeaker.Cancel;
    LTime := Finish;
    Assert.IsTrue(LTime < SOON, Format('%s took %d ms', [LProvider, LTime]));
    Assert.AreEqual(1, FCancelled, LProvider);
    Assert.AreEqual(0, FErrors + FResults + FPlayed, LProvider);
  end;
end;

procedure TSpeechRequestTests.Every_Listener_Can_Be_Cancelled;
var
  LProvider: string;
  LTime: Int64;
begin
  for LProvider in LISTENERS do
  begin
    FCancelled := 0;
    ServeSilence;
    Use(LProvider);
    FListener.Transcribe(FAudioFile);
    Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000), LProvider);
    FListener.Cancel;
    LTime := Finish;
    Assert.IsTrue(LTime < SOON, Format('%s took %d ms', [LProvider, LTime]));
    Assert.AreEqual(1, FCancelled, LProvider);
    Assert.AreEqual(0, FErrors + FResults, LProvider);
  end;
end;

procedure TSpeechRequestTests.The_Limit_Is_For_All_Requests_Together;
begin
  // A token first, and then the speech. Each is within the limit.
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Sleep(700);
      Result := 'audio';
    end);
  Use('Microsoft');
  FConnection.TimeLimit := 1;
  FSpeaker.Speak('hi');
  Finish;
  Assert.AreEqual('ELLMTimeLimit', FErrorClass);
  Assert.AreEqual(0, FResults);
end;

procedure TSpeechRequestTests.The_Components_Have_The_Settings;
begin
  ServeBusy('1');
  Use('OpenAI');
  FConnection.MaxRetries := 1;
  FSpeaker.Speak('hi');
  Finish;
  Assert.AreEqual(2, FServer.CountOf('POST'));
  FListener.Transcribe(FAudioFile);
  Finish;
  Assert.AreEqual(4, FServer.CountOf('POST'));
  Assert.AreEqual(2, FErrors);

  ServeSilence;
  FConnection.TimeLimit := 1;
  FListener.Transcribe(FAudioFile);
  Assert.IsTrue(Finish < 1000 + SOON);
  Assert.AreEqual('ELLMTimeLimit', FErrorClass);
  Assert.AreEqual(0, FCancelled + FResults);
end;

procedure TSpeechRequestTests.The_Blocking_Calls_Have_The_Time_Limit;
begin
  ServeSilence;
  Use('OpenAI');
  FConnection.TimeLimit := 1;
  Assert.WillRaise(
    procedure
    begin
      FSpeaker.SpeakSync('hi').Free;
    end, ELLMTimeLimit);
  Assert.WillRaise(
    procedure
    begin
      FListener.TranscribeSync(FAudioFile);
    end, ELLMTimeLimit);
end;

procedure TSpeechRequestTests.Cancel_Stops_The_Audio;
var
  LWatch: TStopwatch;
begin
  TAudioPlayer.RegisterPlayer(TEndlessPlayer.Create);
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply('', ARequest);
    end);
  Use('OpenAI');
  FSpeaker.Speak('hi');
  LWatch := TStopwatch.StartNew;
  while (TEndlessPlayer.Playing = 0) and (LWatch.ElapsedMilliseconds < 5000) do
    CheckSynchronize(5);
  Assert.AreEqual(1, TEndlessPlayer.Playing);
  Assert.IsTrue(FSpeaker.Busy);
  FSpeaker.Cancel;
  Assert.IsTrue(Finish < SOON);
  Assert.AreEqual(1, TEndlessPlayer.Stopped);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(0, FErrors + FResults + FPlayed);
end;

procedure TSpeechRequestTests.Playing_Does_Not_Count_For_The_Limit;
begin
  TShortPlayer.Milliseconds := 1500;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply('', ARequest);
    end);
  Use('OpenAI');
  FConnection.TimeLimit := 1;
  FSpeaker.Speak('hi');
  Assert.IsTrue(Finish > 1200);
  Assert.AreEqual(1, FResults);
  Assert.AreEqual(1, FPlayed);
  Assert.AreEqual(0, FErrors);
end;

procedure TSpeechRequestTests.A_Player_That_Cannot_Stop_Still_Works;
var
  LWatch: TStopwatch;
begin
  TShortPlayer.Milliseconds := 1000;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply('', ARequest);
    end);
  Use('OpenAI');
  FSpeaker.Speak('hi');
  LWatch := TStopwatch.StartNew;
  while LWatch.ElapsedMilliseconds < 400 do
    CheckSynchronize(5);
  FSpeaker.Cancel;
  Finish;
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(0, FErrors + FResults + FPlayed);
end;

procedure TSpeechRequestTests.Freeing_The_Component_Stops_The_Audio;
var
  LWatch: TStopwatch;
begin
  TAudioPlayer.RegisterPlayer(TEndlessPlayer.Create);
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply('', ARequest);
    end);
  Use('OpenAI');
  FSpeaker.Speak('hi');
  LWatch := TStopwatch.StartNew;
  while (TEndlessPlayer.Playing = 0) and (LWatch.ElapsedMilliseconds < 5000) do
    CheckSynchronize(5);
  LWatch := TStopwatch.StartNew;
  FreeAndNil(FSpeaker);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < SOON);
  Assert.AreEqual(1, TEndlessPlayer.Stopped);
  CheckSynchronize;
  Assert.AreEqual(0, FCancelled + FErrors + FResults + FPlayed);
end;

procedure TSpeechRequestTests.Synchronous_Calls_Raise;
begin
  ServeBusy('20000');
  Use('OpenAI');
  FConnection.OnLog := CancelOnLog;
  FSpeaker.Asynchronous := False;
  FListener.Asynchronous := False;
  Assert.WillRaise(
    procedure
    begin
      FSpeaker.Speak('hi');
    end, EIntelligenceCancelled);
  Assert.WillRaise(
    procedure
    begin
      FListener.Transcribe(FAudioFile);
    end, EIntelligenceCancelled);
  Assert.AreEqual(2, FCancelled);
  Assert.AreEqual(0, FErrors + FResults);
end;

procedure TSpeechRequestTests.A_Result_That_Just_Arrived_Is_Dropped;
begin
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply('', ARequest);
    end);
  Use('OpenAI');
  FSpeaker.Speak('hi');
  FListener.Transcribe(FAudioFile);
  Sleep(700); // ready, but the events have not been delivered
  FSpeaker.Cancel;
  FListener.Cancel;
  Finish;
  Assert.AreEqual(2, FCancelled);
  Assert.AreEqual(0, FErrors + FResults + FPlayed);
  Assert.AreEqual('', FListener.LastTranscript);
end;

procedure TSpeechRequestTests.They_Go_On_Afterwards;
begin
  FSpeaker.Cancel; // nothing to cancel
  FListener.Cancel;
  ServeSilence;
  Use('OpenAI');
  FListener.Transcribe(FAudioFile);
  Assert.AreEqual(wrSignaled, FArrived.WaitFor(5000));
  FListener.Cancel;
  Finish;
  Serve(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := GoodReply('', ARequest);
    end);
  FListener.Transcribe(FAudioFile);
  FSpeaker.Speak('hi');
  Finish;
  Assert.AreEqual('hello', FTranscript);
  Assert.AreEqual(1, FCancelled);
  Assert.AreEqual(2, FResults);
  Assert.AreEqual(1, FPlayed);
  Assert.AreEqual(0, FErrors);
end;

initialization
  TDUnitX.RegisterTestFixture(TSpeechRequestTests);

end.
