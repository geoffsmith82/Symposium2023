unit Intelligence.Speech;

// TIntelligenceTextToSpeech and TIntelligenceSpeechToText - provider-agnostic
// speech components sharing the TIntelligenceConnection namespace.
//
// Both are async by default: the network call and (for TTS) the playback run
// on a worker thread while every event arrives on the main thread, so a form
// stays responsive while audio is synthesised and played.
//
// Playback goes through uAudioPlayer, which uses Windows MCI by default; add
// uAudioPlayer.FMX to an FMX project for macOS/iOS/Android playback. This
// unit itself stays framework-neutral.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  Intelligence.Types,
  Intelligence.Connection,
  uTTS,
  uSTT;

type
  TIntelligenceTextToSpeech = class(TIntelligenceComponent)
  private
    FVoice: string;
    FAutoPlay: Boolean;
    FSaveToFile: string;
    FOnSpeech: TIntelligenceSpeechEvent;
    FOnFinishedPlaying: TNotifyEvent;
    function Synthesize(const AText: string; out AFileName: string): TMemoryStream;
  public
    constructor Create(AOwner: TComponent); override;
    // Async (honors Asynchronous): synthesises, optionally saves and plays,
    // then fires OnSpeech and OnFinishedPlaying on the main thread.
    procedure Speak(const AText: string); overload;
    procedure Speak(const AText: string; const AContext: TValue); overload;
    // Stops what Speak is doing: the request, its retries, and the audio when
    // it is playing already. No OnSpeech or OnFinishedPlaying follows.
    // OnCancelled fires once for each Speak when it has stopped, usually within
    // a fraction of a second. The provider may still charge for the speech.
    // Call it from the main thread, or from an event of this component.
    procedure Cancel;
    // Blocking; the caller owns the returned stream. Cancel does not stop it,
    // but the connection's TimeLimit does.
    function SpeakSync(const AText: string): TMemoryStream;
    // Lists the voices the current provider offers. The record overload
    // keeps each voice's Id, which is what Voice expects.
    procedure GetVoices(AList: TStrings); overload;
    function GetVoices: TArray<TIntelligenceVoice>; overload;
    property Busy;
  published
    property Connection;
    property Asynchronous;
    // Empty uses the provider's default voice.
    property Voice: string read FVoice write FVoice;
    // Play the audio once it arrives (on the worker thread, so the UI keeps
    // responding); OnFinishedPlaying fires on the main thread afterwards.
    property AutoPlay: Boolean read FAutoPlay write FAutoPlay default True;
    // Optional path to write the audio to; the extension the provider
    // produces is appended when the path has none.
    property SaveToFile: string read FSaveToFile write FSaveToFile;
    property OnSpeech: TIntelligenceSpeechEvent read FOnSpeech write FOnSpeech;
    property OnFinishedPlaying: TNotifyEvent read FOnFinishedPlaying write FOnFinishedPlaying;
    property OnCancelled;
    property OnError;
    property OnBusyChanged;
  end;

  TIntelligenceSpeechToText = class(TIntelligenceComponent)
  private
    FModel: string;
    FLastTranscript: string;
    FOnTranscription: TIntelligenceTranscriptionEvent;
    function RunTranscribe(const AFileName: string): string;
  public
    // Async (honors Asynchronous): the transcript arrives in OnTranscription.
    procedure Transcribe(const AFileName: string); overload;
    procedure Transcribe(const AFileName: string; const AContext: TValue); overload;
    // Stops the requests that Transcribe has in flight, retries included. No
    // OnTranscription follows. OnCancelled fires once for each when it has
    // stopped, usually within a fraction of a second. The provider may still
    // charge for the transcript.
    // Call it from the main thread, or from an event of this component.
    procedure Cancel;
    // Blocking; returns the transcript. Cancel does not stop it, but the
    // connection's TimeLimit does.
    function TranscribeSync(const AFileName: string): string;
    // True when the provider accepts this file's extension.
    function IsFileSupported(const AFileName: string): Boolean;
    procedure GetSupportedFormats(AList: TStrings);
    property LastTranscript: string read FLastTranscript;
    property Busy;
  published
    property Connection;
    property Asynchronous;
    // Empty uses the provider's default transcription model.
    property Model: string read FModel write FModel;
    property OnTranscription: TIntelligenceTranscriptionEvent read FOnTranscription write FOnTranscription;
    property OnCancelled;
    property OnError;
    property OnBusyChanged;
  end;

implementation

uses
  System.IOUtils,
  uAIRequest,
  uAudioPlayer;

{ TIntelligenceTextToSpeech }

constructor TIntelligenceTextToSpeech.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAutoPlay := True;
end;

function TIntelligenceTextToSpeech.Synthesize(const AText: string;
  out AFileName: string): TMemoryStream;
var
  LService: TBaseTextToSpeech;
  LText, LVoice, LExt: string;
  LAudio: TMemoryStream;
begin
  AFileName := '';
  LText := AText;
  LAudio := nil;
  LService := RequireConnection.CreateTextToSpeech;
  try
    LVoice := FVoice;
    if LVoice.IsEmpty then
      LVoice := RequireConnection.DefaultVoice;
    // It may take several requests. The time to play it does not count.
    LService.RunLimited(
      procedure
      begin
        LAudio := LService.TextToSpeech(LText, LVoice);
      end);
    Result := LAudio;
    if not Assigned(Result) then
      raise EIntelligenceError.CreateFmt('%s: the provider returned no audio', [Name]);
    LExt := LService.FormatExt;
  finally
    LService.Free;
  end;

  try
    if not FSaveToFile.IsEmpty then
    begin
      AFileName := FSaveToFile;
      if TPath.GetExtension(AFileName).IsEmpty then
        AFileName := AFileName + LExt;
      TAudioPlayer.SaveStreamToFile(Result, AFileName);
    end;

    if FAutoPlay then
    begin
      // Still on the worker thread - playback blocks until the audio ends
      if AFileName <> '' then
        TAudioPlayer.PlayFile(AFileName, IsRequestCancelled)
      else
        TAudioPlayer.PlayStream(Result, LExt, IsRequestCancelled);
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TIntelligenceTextToSpeech.Speak(const AText: string);
begin
  Speak(AText, TValue.Empty);
end;

procedure TIntelligenceTextToSpeech.Speak(const AText: string; const AContext: TValue);
var
  LText: string;
  LStream: IResultHolder;
  LFileName: string;
  LAsync: Boolean;
begin
  LText := AText; // copy the const string before capture
  LStream := TResultHolder.Create;
  LAsync := Asynchronous;
  RunRequest(
    procedure
    begin
      LStream.Put(Synthesize(LText, LFileName));
    end,
    procedure(AError: Exception)
    begin
      if AError is EIntelligenceCancelled then
      begin
        HandleCancelled(AError, LAsync);
        Exit;
      end;
      if Assigned(AError) then
      begin
        HandleError(AError);
        Exit;
      end;
      try
        if Assigned(FOnSpeech) then
          FOnSpeech(Self, LText, TMemoryStream(LStream.Get), LFileName);
      finally
        // documented contract: freed after the event returns
        LStream.Put(nil);
      end;
      if FAutoPlay and Assigned(FOnFinishedPlaying) then
        FOnFinishedPlaying(Self);
    end,
    AContext);
end;

procedure TIntelligenceTextToSpeech.Cancel;
begin
  CancelRequests;
end;

function TIntelligenceTextToSpeech.SpeakSync(const AText: string): TMemoryStream;
var
  LFileName: string;
begin
  Result := Synthesize(AText, LFileName);
end;

procedure TIntelligenceTextToSpeech.GetVoices(AList: TStrings);
var
  LVoice: TIntelligenceVoice;
begin
  AList.Clear;
  for LVoice in GetVoices do
    AList.Add(LVoice.Name);
end;

function TIntelligenceTextToSpeech.GetVoices: TArray<TIntelligenceVoice>;
var
  LService: TBaseTextToSpeech;
  i: Integer;
begin
  Result := nil;
  LService := RequireConnection.CreateTextToSpeech;
  try
    SetLength(Result, LService.Voices.Count);
    for i := 0 to LService.Voices.Count - 1 do
    begin
      Result[i].Name := LService.Voices[i].VoiceName;
      Result[i].Id := LService.Voices[i].VoiceId;
      Result[i].Gender := LService.Voices[i].VoiceGender;
    end;
  finally
    LService.Free;
  end;
end;

{ TIntelligenceSpeechToText }

function TIntelligenceSpeechToText.RunTranscribe(const AFileName: string): string;
var
  LService: TBaseSpeechToText;
  LFileName, LModel, LText: string;
begin
  if not TFile.Exists(AFileName) then
    raise EIntelligenceError.CreateFmt('%s: audio file not found: %s', [Name, AFileName]);
  LService := RequireConnection.CreateSpeechToText;
  try
    LModel := FModel;
    if LModel.IsEmpty then
      LModel := RequireConnection.DefaultTranscribeModel;
    LFileName := AFileName;
    LService.RunLimited(
      procedure
      begin
        LText := LService.TranscribeAudio(LFileName, LModel);
      end);
    Result := LText;
  finally
    LService.Free;
  end;
end;

procedure TIntelligenceSpeechToText.Transcribe(const AFileName: string);
begin
  Transcribe(AFileName, TValue.Empty);
end;

procedure TIntelligenceSpeechToText.Transcribe(const AFileName: string; const AContext: TValue);
var
  LFileName, LResult: string;
  LAsync: Boolean;
begin
  LFileName := AFileName; // copy the const string before capture
  LAsync := Asynchronous;
  RunRequest(
    procedure
    begin
      LResult := RunTranscribe(LFileName);
    end,
    procedure(AError: Exception)
    begin
      if AError is EIntelligenceCancelled then
      begin
        HandleCancelled(AError, LAsync);
        Exit;
      end;
      if Assigned(AError) then
      begin
        HandleError(AError);
        Exit;
      end;
      FLastTranscript := LResult;
      if Assigned(FOnTranscription) then
        FOnTranscription(Self, LFileName, LResult);
    end,
    AContext);
end;

procedure TIntelligenceSpeechToText.Cancel;
begin
  CancelRequests;
end;

function TIntelligenceSpeechToText.TranscribeSync(const AFileName: string): string;
begin
  Result := RunTranscribe(AFileName);
  FLastTranscript := Result;
end;

function TIntelligenceSpeechToText.IsFileSupported(const AFileName: string): Boolean;
var
  LService: TBaseSpeechToText;
begin
  LService := RequireConnection.CreateSpeechToText;
  try
    Result := LService.IsFileSupported(AFileName);
  finally
    LService.Free;
  end;
end;

procedure TIntelligenceSpeechToText.GetSupportedFormats(AList: TStrings);
var
  LService: TBaseSpeechToText;
  LFormat: string;
begin
  AList.Clear;
  LService := RequireConnection.CreateSpeechToText;
  try
    for LFormat in LService.SupportedFormats do
      AList.Add(LFormat);
  finally
    LService.Free;
  end;
end;

end.
