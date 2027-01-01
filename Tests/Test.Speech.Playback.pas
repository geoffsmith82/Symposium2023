unit Test.Speech.Playback;

// What TBaseTextToSpeech.PlayText reports to the program. A silent player
// stands in for the real one, so nothing is heard and no service is called.

interface

uses
  DUnitX.TestFramework,
  uAudioPlayer;

type
  [TestFixture]
  TSpeechPlaybackTests = class
  private
    FPlayer: IAudioPlayer;
    FFinished: Integer;
    FError: string;
    procedure Finished(Sender: TObject);
    procedure Failed(Sender: TObject; const AMessage: string);
    procedure Play(const AText: string; APlayerWorks: Boolean = True);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Speech_That_Plays_Reports_Finished;
    [Test] procedure Failed_Request_Is_Reported;
    [Test] procedure Missing_Audio_Is_Reported;
    [Test] procedure Failed_Playback_Is_Reported;
    [Test] procedure Freeing_Stops_The_Speech_Without_A_Report;
    [Test] procedure Nothing_Is_Reported_After_Freeing;
  end;

implementation

uses
  System.Classes,
  System.SysUtils,
  System.Generics.Collections,
  uTTS;

type
  TSilentPlayer = class(TInterfacedObject, IAudioPlayer)
  private
    FWorks: Boolean;
  public
    constructor Create(AWorks: Boolean);
    procedure PlayFile(const AFileName: string);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

  // Plays for 5 seconds unless it is stopped
  TLongPlayer = class(TSilentPlayer, IAudioPlayer, IStoppableAudioPlayer)
  public
    Started: Boolean;
    Ended: Boolean;
    procedure PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
  end;

  // Speaks its text, unless that is "refuse" or "nothing"
  TFakeSpeech = class(TBaseTextToSpeech)
  strict protected
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
  end;

{ TSilentPlayer }

constructor TSilentPlayer.Create(AWorks: Boolean);
begin
  inherited Create;
  FWorks := AWorks;
end;

procedure TSilentPlayer.PlayFile(const AFileName: string);
begin
  if not FWorks then
    raise EAudioPlayerError.Create('No sound device');
end;

function TSilentPlayer.SupportsFormat(const AExtension: string): Boolean;
begin
  Result := True;
end;

function TSilentPlayer.Description: string;
begin
  Result := 'Silent';
end;

{ TLongPlayer }

procedure TLongPlayer.PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
var
  LStart: UInt64;
begin
  Started := True;
  LStart := TThread.GetTickCount64;
  while not AStop() and (TThread.GetTickCount64 - LStart < 5000) do
    Sleep(10);
  Ended := True;
end;

{ TFakeSpeech }

function TFakeSpeech.GetVoices: TObjectList<TVoiceInfo>;
begin
  Result := FVoicesInfo;
end;

function TFakeSpeech.TextToSpeech(text: string; VoiceName: string): TMemoryStream;
begin
  if text = 'refuse' then
    raise Exception.Create('Quota used up');
  if text = 'nothing' then
    Exit(nil);
  Result := TMemoryStream.Create;
  Result.WriteData(1);
end;

{ TSpeechPlaybackTests }

procedure TSpeechPlaybackTests.Setup;
begin
  FPlayer := TAudioPlayer.CurrentPlayer;
  FFinished := 0;
  FError := '';
end;

procedure TSpeechPlaybackTests.TearDown;
begin
  TAudioPlayer.RegisterPlayer(FPlayer);
end;

procedure TSpeechPlaybackTests.Finished(Sender: TObject);
begin
  Inc(FFinished);
end;

procedure TSpeechPlaybackTests.Failed(Sender: TObject; const AMessage: string);
begin
  FError := AMessage;
end;

procedure TSpeechPlaybackTests.Play(const AText: string; APlayerWorks: Boolean);
var
  LSpeech: TFakeSpeech;
  LStart: UInt64;
begin
  TAudioPlayer.RegisterPlayer(TSilentPlayer.Create(APlayerWorks));
  LSpeech := TFakeSpeech.Create('', '');
  try
    LSpeech.OnFinishedPlaying := Finished;
    LSpeech.OnPlayError := Failed;
    LSpeech.PlayText(AText);
    LStart := TThread.GetTickCount64;
    while (FFinished = 0) and (FError = '') and (TThread.GetTickCount64 - LStart < 3000) do
      CheckSynchronize(10);
  finally
    LSpeech.Free;
  end;
end;

procedure TSpeechPlaybackTests.Speech_That_Plays_Reports_Finished;
begin
  Play('hello');
  Assert.AreEqual(1, FFinished);
  Assert.AreEqual('', FError);
end;

procedure TSpeechPlaybackTests.Failed_Request_Is_Reported;
begin
  Play('refuse');
  Assert.AreEqual('Quota used up', FError);
  Assert.AreEqual(0, FFinished);
end;

procedure TSpeechPlaybackTests.Missing_Audio_Is_Reported;
begin
  Play('nothing');
  Assert.AreNotEqual('', FError);
  Assert.AreEqual(0, FFinished);
end;

procedure TSpeechPlaybackTests.Failed_Playback_Is_Reported;
begin
  Play('hello', False);
  Assert.AreEqual('No sound device', FError);
  Assert.AreEqual(0, FFinished);
end;

procedure TSpeechPlaybackTests.Freeing_Stops_The_Speech_Without_A_Report;
var
  LSpeech: TFakeSpeech;
  LPlayer: TLongPlayer;
  LKeep: IAudioPlayer;
  LStart: UInt64;
begin
  LPlayer := TLongPlayer.Create(True);
  LKeep := LPlayer;
  TAudioPlayer.RegisterPlayer(LKeep);
  LSpeech := TFakeSpeech.Create('', '');
  try
    LSpeech.OnFinishedPlaying := Finished;
    LSpeech.OnPlayError := Failed;
    LSpeech.PlayText('hello');
    LStart := TThread.GetTickCount64;
    while not LPlayer.Started and (TThread.GetTickCount64 - LStart < 3000) do
      CheckSynchronize(10);
    Assert.IsTrue(LPlayer.Started, 'did not start');
    LStart := TThread.GetTickCount64;
  finally
    LSpeech.Free;
  end;
  Assert.IsTrue(LPlayer.Ended, 'still playing');
  Assert.IsTrue(TThread.GetTickCount64 - LStart < 2000, 'was not stopped');
  CheckSynchronize(50);
  Assert.AreEqual(0, FFinished);
  Assert.AreEqual('', FError);
end;

// The report is waiting for the main thread when the object is freed
procedure TSpeechPlaybackTests.Nothing_Is_Reported_After_Freeing;
var
  LSpeech: TFakeSpeech;
  LText: string;
begin
  for LText in TArray<string>.Create('hello', 'refuse') do
  begin
    TAudioPlayer.RegisterPlayer(TSilentPlayer.Create(True));
    LSpeech := TFakeSpeech.Create('', '');
    try
      LSpeech.OnFinishedPlaying := Finished;
      LSpeech.OnPlayError := Failed;
      LSpeech.PlayText(LText);
      Sleep(200);
    finally
      LSpeech.Free;
    end;
    CheckSynchronize(50);
  end;
  Assert.AreEqual(0, FFinished);
  Assert.AreEqual('', FError);
end;

initialization
  TDUnitX.RegisterTestFixture(TSpeechPlaybackTests);

end.
