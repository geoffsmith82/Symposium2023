unit Intelligence.LiveSpeechToText;

// TIntelligenceLiveSpeechToText - writes down what is said, while it is being
// said, with the provider that is chosen in TIntelligenceConnection. It looks
// after the microphone itself: call Start, and talk. For files there is
// TIntelligenceSpeechToText.
//
// For VCL, FMX and console programs on Windows, and FMX programs on macOS and
// iOS. All events run in the main thread.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  Intelligence.Types,
  Intelligence.Connection,
  uSoundSystem,
  uAutoVolume,
  uBaseSpeechRecognition;

const
  // In Connection.Params: another address than the provider's own
  LIVE_SPEECH_URL_PARAM = 'LiveSpeechURL';

type
  // Which class talks to a provider. The names are those of
  // TIntelligenceProviders, which holds the names of the API keys.
  TIntelligenceLiveSpeechProviders = class
  private
    class var FClasses: TDictionary<string, TSpeechRecognitionClass>;
    class constructor Create;
    class destructor Destroy;
  public
    class procedure RegisterProvider(const AName: string; AClass: TSpeechRecognitionClass);
    class function TryGetClass(const AName: string; out AClass: TSpeechRecognitionClass): Boolean;
    class function ProviderNames: TArray<string>; // sorted
  end;

  // Stopping: no longer listening, but the last text is still to come
  TLiveSpeechState = (lssStopped, lssStarting, lssListening, lssStopping);

  TLiveSpeechTextEvent = procedure(Sender: TObject; const AText: string) of object;

  TIntelligenceLiveSpeechToText = class(TIntelligenceComponent)
  private
    FState: TLiveSpeechState;
    FSession: TBaseSpeechRecognition;
    FEarlierSession: TBaseSpeechRecognition; // see Start
    FRecorder: TSoundRecorder;
    FVolume: TAutoVolume; // used by the recorder's thread
    FPartial: string;
    FModel: string;
    FLanguage: string;
    FMicrophone: string;
    FUseMicrophone: Boolean;
    FMuted: Boolean; // read by the recorder's thread
    FOnStarted: TNotifyEvent;
    FOnStopped: TNotifyEvent;
    FOnPartialText: TLiveSpeechTextEvent;
    FOnText: TLiveSpeechTextEvent;
    function GetMicrophoneLevel: Integer;
    function GetSampleRate: Integer;
    function RequireClass: TSpeechRecognitionClass;
    function CreateSession: TBaseSpeechRecognition;
    procedure Detach(ASession: TBaseSpeechRecognition);
    procedure StartMicrophone;
    procedure StopMicrophone;
    procedure Ended;
    procedure MicrophoneAudio(Sender: TObject; Data: TMemoryStream);
    procedure MicrophoneProblem(Sender: TObject; const AMessage: string);
    procedure SessionConnected(Sender: TObject);
    procedure SessionFinished(Sender: TObject);
    procedure SessionError(const AMessage: string);
    procedure SessionPartial(const AText: string);
    procedure SessionText(const AText: string);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // Returns at once, and listens from that moment; OnStarted or OnError
    // follows. Raises when the settings are not complete, when the microphone
    // cannot be used, and while the last text of an earlier Start is still to
    // come: wait for OnStopped.
    procedure Start;
    // Stops listening. The text of what was said before it still comes, and
    // then OnStopped.
    procedure Stop;
    // For sound from elsewhere, with UseMicrophone off: 16-bit mono PCM at
    // SampleRate. May be called from any thread between Start and Stop.
    procedure SendAudio(const AData: TBytes);

    // For filling lists. None of these use the network or an API key.
    // Whether the provider of the connection can do this
    function SupportsLiveSpeech: Boolean;
    class procedure GetProviderNames(AList: TStrings);
    class procedure GetMicrophones(AList: TStrings);
    procedure GetModels(AList: TStrings);

    property State: TLiveSpeechState read FState;
    property SampleRate: Integer read GetSampleRate;
    // From 0 to 100, to show that the microphone picks something up
    property MicrophoneLevel: Integer read GetMicrophoneLevel;
    // True from Start to OnStopped
    property Busy;
  published
    property Connection;
    // Changes to these take effect at the next Start. An empty model is the
    // provider's default, and an empty microphone that of the system.
    property Model: string read FModel write FModel;
    // A code such as en, es, fr or zh. When empty, Deepgram and Rev AI expect
    // English, and AssemblyAI and OpenAI work it out.
    property Language: string read FLanguage write FLanguage;
    property Microphone: string read FMicrophone write FMicrophone;
    property UseMicrophone: Boolean read FUseMicrophone write FUseMicrophone default True;
    // May be changed at any time. The provider then hears silence.
    property Muted: Boolean read FMuted write FMuted default False;

    // The provider is ready
    property OnStarted: TNotifyEvent read FOnStarted write FOnStarted;
    // However it ended, also when it never got as far as OnStarted
    property OnStopped: TNotifyEvent read FOnStopped write FOnStopped;
    // What has been understood so far of what is being said, to show on the
    // screen. Each call replaces the one before, until OnText has the whole.
    // It can also turn out to be nothing, and is then ''.
    property OnPartialText: TLiveSpeechTextEvent read FOnPartialText write FOnPartialText;
    // A sentence or so that is complete, and does not change any more
    property OnText: TLiveSpeechTextEvent read FOnText write FOnText;
    // An error always ends it: OnStopped follows
    property OnError;
    property OnBusyChanged;
  end;

implementation

uses
  System.Generics.Defaults,
  uAssemblyAI.SpeechToText,
  uDeepGram.SpeechToText,
  uOpenAI.SpeechToText,
  uRevAI.SpeechToText;

{ TIntelligenceLiveSpeechProviders }

class constructor TIntelligenceLiveSpeechProviders.Create;
begin
  FClasses := TDictionary<string, TSpeechRecognitionClass>.Create(TIStringComparer.Ordinal);
end;

class destructor TIntelligenceLiveSpeechProviders.Destroy;
begin
  FClasses.Free;
end;

class procedure TIntelligenceLiveSpeechProviders.RegisterProvider(const AName: string;
  AClass: TSpeechRecognitionClass);
begin
  FClasses.AddOrSetValue(AName, AClass);
end;

class function TIntelligenceLiveSpeechProviders.TryGetClass(const AName: string;
  out AClass: TSpeechRecognitionClass): Boolean;
begin
  Result := FClasses.TryGetValue(AName, AClass);
end;

class function TIntelligenceLiveSpeechProviders.ProviderNames: TArray<string>;
begin
  Result := FClasses.Keys.ToArray;
  TArray.Sort<string>(Result, TIStringComparer.Ordinal);
end;

{ TIntelligenceLiveSpeechToText }

constructor TIntelligenceLiveSpeechToText.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FUseMicrophone := True;
end;

destructor TIntelligenceLiveSpeechToText.Destroy;
begin
  FRecorder.Free; // first: it hands its sound to the session
  FVolume.Free;
  FSession.Free; // no events while being freed
  FEarlierSession.Free;
  inherited;
end;

function TIntelligenceLiveSpeechToText.RequireClass: TSpeechRecognitionClass;
begin
  if not TIntelligenceLiveSpeechProviders.TryGetClass(RequireConnection.Provider, Result) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support live speech to text. Providers that do: %s',
      [Connection.Provider, string.Join(', ', TIntelligenceLiveSpeechProviders.ProviderNames)]);
end;

function TIntelligenceLiveSpeechToText.CreateSession: TBaseSpeechRecognition;
var
  LClass: TSpeechRecognitionClass;
  LKey: string;
  LParams: TStringList;
begin
  LClass := RequireClass;
  LParams := TStringList.Create;
  try
    ResolveSettings(LKey, LParams);
    if LKey = '' then
      raise EIntelligenceError.CreateFmt('An API key is needed for %s', [Connection.Provider]);
    Result := LClass.Create(LKey);
    if LParams.Values[LIVE_SPEECH_URL_PARAM] <> '' then
      Result.URL := LParams.Values[LIVE_SPEECH_URL_PARAM];
    Result.Model := FModel;
    Result.Language := FLanguage;
    Result.OnConnect := SessionConnected;
    Result.OnFinished := SessionFinished;
    Result.OnError := SessionError;
    Result.OnPartialResult := SessionPartial;
    Result.OnHandleSpeechRecognitionCompletion := SessionText;
  finally
    LParams.Free;
  end;
end;

procedure TIntelligenceLiveSpeechToText.Detach(ASession: TBaseSpeechRecognition);
begin
  ASession.OnConnect := nil;
  ASession.OnFinished := nil;
  ASession.OnError := nil;
  ASession.OnPartialResult := nil;
  ASession.OnHandleSpeechRecognitionCompletion := nil;
end;

procedure TIntelligenceLiveSpeechToText.Start;
var
  LSession: TBaseSpeechRecognition;
begin
  if csDesigning in ComponentState then
    raise EIntelligenceError.Create('Listening cannot be started at design time');
  if FState = lssStopping then
    raise EIntelligenceError.CreateFmt('%s: the last text is still to come. Start again after OnStopped.', [Name]);
  if FState <> lssStopped then
    Exit;
  LSession := CreateSession;
  // OnStopped may have called this, and that is still an event of the session
  // that ended: it cannot be freed yet
  FEarlierSession.Free;
  FEarlierSession := FSession;
  FSession := LSession;
  FPartial := '';
  if FUseMicrophone then
    try
      StartMicrophone;
    except
      FSession := FEarlierSession;
      FEarlierSession := nil;
      LSession.Free;
      raise;
    end;
  FState := lssStarting;
  FSession.Open;
  FSession.Resume; // its events come later, not from in here
  BeginPending;
end;

procedure TIntelligenceLiveSpeechToText.Stop;
begin
  if not (FState in [lssStarting, lssListening]) then
    Exit;
  FState := lssStopping;
  StopMicrophone;
  FSession.Finish;
end;

procedure TIntelligenceLiveSpeechToText.SendAudio(const AData: TBytes);
var
  LAudio: TMemoryStream;
begin
  if (Length(AData) = 0) or not (FState in [lssStarting, lssListening]) then
    Exit;
  LAudio := TMemoryStream.Create;
  LAudio.WriteBuffer(AData, Length(AData));
  if FMuted then
    FillChar(LAudio.Memory^, LAudio.Size, 0);
  FSession.Add(LAudio);
end;

{ --- Microphone --- }

procedure TIntelligenceLiveSpeechToText.StartMicrophone;
begin
  StopMicrophone;
  try
    if not Assigned(FRecorder) then
    begin
      FRecorder := TSoundSystem.CreateRecorder;
      FRecorder.OnAudioData := MicrophoneAudio;
      FRecorder.OnProblem := MicrophoneProblem;
    end;
    FRecorder.SelectDeviceByName(FMicrophone);
    FRecorder.SampleRate := SPEECH_SAMPLE_RATE;
    FVolume := TAutoVolume.Create;
    FRecorder.Start;
  except
    on E: Exception do
    begin
      StopMicrophone;
      raise EIntelligenceError.Create('The microphone could not be used: ' + E.Message);
    end;
  end;
end;

procedure TIntelligenceLiveSpeechToText.StopMicrophone;
begin
  if Assigned(FRecorder) then
    FRecorder.Stop;
  FreeAndNil(FVolume);
end;

procedure TIntelligenceLiveSpeechToText.MicrophoneProblem(Sender: TObject; const AMessage: string);
var
  LSession: TBaseSpeechRecognition;
begin
  LSession := FSession;
  SessionError('The microphone could not be used: ' + AMessage);
  LSession.Finish; // it would stay connected, waiting for sound
end;

// Called in the recorder's own thread
procedure TIntelligenceLiveSpeechToText.MicrophoneAudio(Sender: TObject; Data: TMemoryStream);
begin
  FVolume.Process(Data.Memory, Data.Size);
  // Not nothing: a provider ends the connection when it gets no sound for long
  if FMuted then
    FillChar(Data.Memory^, Data.Size, 0);
  FSession.Add(Data); // which frees it
end;

function TIntelligenceLiveSpeechToText.GetMicrophoneLevel: Integer;
begin
  if Assigned(FVolume) then
    Result := FVolume.Level
  else
    Result := 0;
end;

function TIntelligenceLiveSpeechToText.GetSampleRate: Integer;
begin
  Result := SPEECH_SAMPLE_RATE;
end;

{ --- What the session reports --- }

procedure TIntelligenceLiveSpeechToText.SessionConnected(Sender: TObject);
begin
  // A provider may also end a long session, and the next sound connects again
  if FState <> lssStarting then
    Exit;
  FState := lssListening;
  if Assigned(FOnStarted) then
    FOnStarted(Self);
end;

procedure TIntelligenceLiveSpeechToText.SessionPartial(const AText: string);
begin
  if AText = FPartial then
    Exit; // some repeat it
  FPartial := AText;
  if Assigned(FOnPartialText) then
    FOnPartialText(Self, AText);
end;

procedure TIntelligenceLiveSpeechToText.SessionText(const AText: string);
begin
  if Trim(AText) = '' then
  begin
    SessionPartial('');
    Exit;
  end;
  FPartial := '';
  if Assigned(FOnText) then
    FOnText(Self, AText);
end;

procedure TIntelligenceLiveSpeechToText.SessionFinished(Sender: TObject);
begin
  Ended;
end;

procedure TIntelligenceLiveSpeechToText.SessionError(const AMessage: string);
begin
  StopMicrophone;
  try
    ReportProblem(AMessage);
  finally
    Ended;
  end;
end;

procedure TIntelligenceLiveSpeechToText.Ended;
var
  LSession: TBaseSpeechRecognition;
begin
  LSession := FSession;
  try
    // What was understood is not lost when the provider never completed it
    if FPartial <> '' then
      SessionText(FPartial);
  finally
    Detach(LSession);
    FState := lssStopped;
    EndPending;
    if Assigned(FOnStopped) then
      FOnStopped(Self);
  end;
end;

{ --- Lists --- }

function TIntelligenceLiveSpeechToText.SupportsLiveSpeech: Boolean;
var
  LClass: TSpeechRecognitionClass;
begin
  Result := Assigned(Connection) and TIntelligenceLiveSpeechProviders.TryGetClass(Connection.Provider, LClass);
end;

class procedure TIntelligenceLiveSpeechToText.GetProviderNames(AList: TStrings);
begin
  AList.Clear;
  AList.AddStrings(TIntelligenceLiveSpeechProviders.ProviderNames);
end;

class procedure TIntelligenceLiveSpeechToText.GetMicrophones(AList: TStrings);
begin
  TSoundSystem.GetMicrophones(AList);
end;

procedure TIntelligenceLiveSpeechToText.GetModels(AList: TStrings);
begin
  AList.Clear;
  AList.AddStrings(RequireClass.Models);
end;

initialization
  TIntelligenceLiveSpeechProviders.RegisterProvider('AssemblyAI', TAssemblyAiRecognition);
  TIntelligenceLiveSpeechProviders.RegisterProvider('Deepgram', TDeepGramRecognition);
  TIntelligenceLiveSpeechProviders.RegisterProvider('OpenAI', TOpenAIRecognition);
  TIntelligenceLiveSpeechProviders.RegisterProvider('RevAI', TRevAiRecognition);

end.
