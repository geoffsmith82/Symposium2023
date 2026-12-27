unit Intelligence.VoiceChat;

// TIntelligenceVoiceChat - a spoken conversation with the provider that is
// chosen in TIntelligenceConnection. It looks after the microphone and the
// speakers itself: call Start, and talk.
//
// This unit is apart from the other components, and has its own package,
// because it needs the ICS library for its connection, and Windows for the
// sound. All events and registered functions run in the main thread.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  Intelligence.Types,
  Intelligence.Connection,
  uAudioStream,
  uAutoVolume,
  uEchoFreeRecorder,
  uLLM.Functions,
  uVoiceChat;

const
  // In Connection.Params: another address than the provider's own
  VOICE_URL_PARAM = 'VoiceURL';

type
  // Which class talks to a provider. The names are those of
  // TIntelligenceProviders, which holds the names of the API keys.
  TIntelligenceVoiceProviders = class
  private
    class var FClasses: TDictionary<string, TVoiceChatClass>;
    class constructor Create;
    class destructor Destroy;
  public
    class procedure RegisterProvider(const AName: string; AClass: TVoiceChatClass);
    class function TryGetClass(const AName: string; out AClass: TVoiceChatClass): Boolean;
    class function ProviderNames: TArray<string>; // sorted
  end;

  TIntelligenceVoiceChat = class(TIntelligenceComponent)
  private type
    TRecordedFunction = record
      Instance: TObject; // RegisterFunctions target (not owned)
      Name: string;
      Description: string;
      SchemaJSON: string;
      Handler: TFunctionHandler;
    end;
  private
    FSession: TBaseVoiceChat;
    FEarlierSession: TBaseVoiceChat; // see Start
    FRecorder: TEchoFreeRecorder;
    FVolume: TAutoVolume; // used by the recorder's thread
    FFunctions: TList<TRecordedFunction>;
    FModel: string;
    FVoice: string;
    FInstructions: TStrings;
    FMicrophone: string;
    FUseMicrophone: Boolean;
    FUseSpeakers: Boolean;
    FMuted: Boolean; // read by the recorder's thread
    FOutput: IAudioStreamOutput;
    FOnStarted: TNotifyEvent;
    FOnStopped: TNotifyEvent;
    FOnTranscript: TVoiceTranscriptEvent;
    FOnUserSpeaking: TVoiceSpeakingEvent;
    FOnAudio: TVoiceAudioEvent;
    FOnFunctionCall: TVoiceFunctionEvent;
    procedure SetInstructions(AValue: TStrings);
    function GetState: TVoiceChatState;
    function GetSampleRate: Integer;
    function GetMicrophoneLevel: Integer;
    function GetEchoRemoved: Boolean;
    function RequireClass: TVoiceChatClass;
    function CreateSession: TBaseVoiceChat;
    procedure AddFunctions(ARegistry: TFunctionRegistry);
    procedure SelectMicrophone;
    procedure StartMicrophone;
    procedure StopMicrophone;
    procedure ReportProblem(const AMessage: string);
    procedure MicrophoneAudio(Sender: TObject; Data: TMemoryStream);
    procedure SessionConnected(Sender: TObject);
    procedure SessionDisconnected(Sender: TObject);
    procedure SessionError(Sender: TObject; const AMessage: string);
    procedure SessionTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure SessionUserSpeaking(Sender: TObject; ASpeaking: Boolean);
    procedure SessionAudio(Sender: TObject; const AData: TBytes);
    procedure SessionFunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // Returns at once; OnStarted or OnError follows. Raises when the settings
    // are not complete.
    procedure Start;
    procedure Stop;
    // For typing instead of talking. Needs a conversation that has started.
    procedure SendText(const AText: string);
    // Makes the assistant stop talking. Speaking to it does the same.
    procedure Interrupt;
    // For sound from elsewhere, with UseMicrophone off: 16-bit mono PCM at
    // SampleRate. May be called from any thread between OnStarted and
    // OnStopped.
    procedure SendAudio(const AData: TBytes);

    // Functions that the assistant may call; used from the next Start
    procedure RegisterFunctions(const AInstance: TObject);
    procedure RegisterFunction(const AName, ADescription, ASchemaJSON: string; const AHandler: TFunctionHandler);

    // For filling lists. None of these use the network or an API key.
    // Whether the provider of the connection can be talked to
    function SupportsVoiceChat: Boolean;
    class procedure GetProviderNames(AList: TStrings);
    class procedure GetMicrophones(AList: TStrings);
    procedure GetModels(AList: TStrings);
    procedure GetVoices(AList: TStrings);

    property State: TVoiceChatState read GetState;
    property SampleRate: Integer read GetSampleRate;
    // From 0 to 100, to show that the microphone picks something up
    property MicrophoneLevel: Integer read GetMicrophoneLevel;
    // False when Windows could not take the sound of the speakers out of what
    // the microphone hears: the user then needs headphones. Known once
    // OnStarted fires.
    property EchoRemoved: Boolean read GetEchoRemoved;
    // Plays the answers in place of the speakers, whatever UseSpeakers says
    property Output: IAudioStreamOutput read FOutput write FOutput;
    // True from Start to OnStopped
    property Busy;
  published
    property Connection;
    // Changes to these take effect at the next Start. An empty model or voice
    // is the provider's default, and an empty microphone that of Windows.
    property Model: string read FModel write FModel;
    property Voice: string read FVoice write FVoice;
    property Instructions: TStrings read FInstructions write SetInstructions;
    property Microphone: string read FMicrophone write FMicrophone;
    property UseMicrophone: Boolean read FUseMicrophone write FUseMicrophone default True;
    property UseSpeakers: Boolean read FUseSpeakers write FUseSpeakers default True;
    // May be changed at any time
    property Muted: Boolean read FMuted write FMuted default False;

    property OnStarted: TNotifyEvent read FOnStarted write FOnStarted;
    // However it ended, also when it never got as far as OnStarted
    property OnStopped: TNotifyEvent read FOnStopped write FOnStopped;
    property OnTranscript: TVoiceTranscriptEvent read FOnTranscript write FOnTranscript;
    property OnUserSpeaking: TVoiceSpeakingEvent read FOnUserSpeaking write FOnUserSpeaking;
    // The sound of the answers, as it arrives
    property OnAudio: TVoiceAudioEvent read FOnAudio write FOnAudio;
    property OnFunctionCall: TVoiceFunctionEvent read FOnFunctionCall write FOnFunctionCall;
    // Not every error ends the conversation: OnStopped tells when one does
    property OnError;
    property OnBusyChanged;
  end;

implementation

uses
  Winapi.MMSystem,
  System.JSON,
  System.Generics.Defaults,
  uAudioRecorder,
  uAudioStream.Windows,
  uVoiceChat.Azure,
  uVoiceChat.Gemini,
  uVoiceChat.OpenAI,
  uVoiceChat.XAI;

{ TIntelligenceVoiceProviders }

class constructor TIntelligenceVoiceProviders.Create;
begin
  FClasses := TDictionary<string, TVoiceChatClass>.Create(TIStringComparer.Ordinal);
end;

class destructor TIntelligenceVoiceProviders.Destroy;
begin
  FClasses.Free;
end;

class procedure TIntelligenceVoiceProviders.RegisterProvider(const AName: string; AClass: TVoiceChatClass);
begin
  FClasses.AddOrSetValue(AName, AClass);
end;

class function TIntelligenceVoiceProviders.TryGetClass(const AName: string; out AClass: TVoiceChatClass): Boolean;
begin
  Result := FClasses.TryGetValue(AName, AClass);
end;

class function TIntelligenceVoiceProviders.ProviderNames: TArray<string>;
begin
  Result := FClasses.Keys.ToArray;
  TArray.Sort<string>(Result, TIStringComparer.Ordinal);
end;

{ TIntelligenceVoiceChat }

constructor TIntelligenceVoiceChat.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FInstructions := TStringList.Create;
  FFunctions := TList<TRecordedFunction>.Create;
  FUseMicrophone := True;
  FUseSpeakers := True;
end;

destructor TIntelligenceVoiceChat.Destroy;
begin
  FRecorder.Free; // first: it hands its sound to the session
  FVolume.Free;
  FSession.Free; // no events while being freed
  FEarlierSession.Free;
  FFunctions.Free;
  FInstructions.Free;
  inherited;
end;

procedure TIntelligenceVoiceChat.SetInstructions(AValue: TStrings);
begin
  FInstructions.Assign(AValue);
end;

function TIntelligenceVoiceChat.RequireClass: TVoiceChatClass;
begin
  if not TIntelligenceVoiceProviders.TryGetClass(RequireConnection.Provider, Result) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support voice chat. Providers with voice chat: %s',
      [Connection.Provider, string.Join(', ', TIntelligenceVoiceProviders.ProviderNames)]);
end;

function TIntelligenceVoiceChat.CreateSession: TBaseVoiceChat;
var
  LClass: TVoiceChatClass;
  LKey: string;
  LParams: TStringList;
begin
  LClass := RequireClass;
  LParams := TStringList.Create;
  try
    ResolveSettings(LKey, LParams);
    Result := LClass.Create(LKey);
    try
      Result.ApplySettings(LParams);
      if LParams.Values[VOICE_URL_PARAM] <> '' then
        Result.BaseURL := LParams.Values[VOICE_URL_PARAM];
      if FModel <> '' then
        Result.Model := FModel;
      if FVoice <> '' then
        Result.Voice := FVoice;
      Result.Instructions := Trim(FInstructions.Text);
      if Assigned(FOutput) then
        Result.Output := FOutput
      else if FUseSpeakers then
        Result.Output := TWaveOutStream.Create;
      AddFunctions(Result.Functions);
      Result.OnConnected := SessionConnected;
      Result.OnDisconnected := SessionDisconnected;
      Result.OnError := SessionError;
      Result.OnTranscript := SessionTranscript;
      Result.OnUserSpeaking := SessionUserSpeaking;
      Result.OnAudio := SessionAudio;
      Result.OnFunctionCall := SessionFunctionCall;
    except
      Result.Free;
      raise;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TIntelligenceVoiceChat.Start;
var
  LSession: TBaseVoiceChat;
begin
  if csDesigning in ComponentState then
    raise EIntelligenceError.Create('A conversation cannot be started at design time');
  if State <> vcsDisconnected then
    Exit;
  LSession := CreateSession;
  try
    LSession.Connect; // its events come later, not from in here
  except
    LSession.Free;
    raise;
  end;
  // OnStopped may have called this, and that is still an event of the session
  // that ended: it cannot be freed yet
  FEarlierSession.Free;
  FEarlierSession := FSession;
  FSession := LSession;
  BeginPending;
end;

procedure TIntelligenceVoiceChat.Stop;
begin
  if Assigned(FSession) then
    FSession.Disconnect;
end;

procedure TIntelligenceVoiceChat.SendText(const AText: string);
begin
  if State <> vcsConnected then
    raise EIntelligenceError.CreateFmt('%s: start the conversation before sending a message', [Name]);
  FSession.SendText(AText);
end;

procedure TIntelligenceVoiceChat.Interrupt;
begin
  if Assigned(FSession) then
    FSession.Interrupt;
end;

procedure TIntelligenceVoiceChat.SendAudio(const AData: TBytes);
begin
  if Assigned(FSession) and not FMuted then
    FSession.SendAudio(AData);
end;

{ --- Functions --- }

procedure TIntelligenceVoiceChat.RegisterFunctions(const AInstance: TObject);
var
  LFunction: TRecordedFunction;
begin
  LFunction := Default(TRecordedFunction);
  LFunction.Instance := AInstance;
  FFunctions.Add(LFunction);
end;

procedure TIntelligenceVoiceChat.RegisterFunction(const AName, ADescription, ASchemaJSON: string;
  const AHandler: TFunctionHandler);
var
  LFunction: TRecordedFunction;
begin
  LFunction := Default(TRecordedFunction);
  LFunction.Name := AName;
  LFunction.Description := ADescription;
  LFunction.SchemaJSON := ASchemaJSON;
  LFunction.Handler := AHandler;
  FFunctions.Add(LFunction);
end;

procedure TIntelligenceVoiceChat.AddFunctions(ARegistry: TFunctionRegistry);
var
  LFunction: TRecordedFunction;
  LSchema: TJSONValue;
begin
  for LFunction in FFunctions do
  begin
    if not Assigned(LFunction.Handler) then
    begin
      ARegistry.RegisterFunctions(LFunction.Instance);
      Continue;
    end;
    LSchema := TJSONObject.ParseJSONValue(LFunction.SchemaJSON);
    if not (LSchema is TJSONObject) then
    begin
      LSchema.Free;
      raise EIntelligenceError.CreateFmt('Invalid schema JSON for function "%s"', [LFunction.Name]);
    end;
    ARegistry.RegisterFunction(LFunction.Name, LFunction.Description, TJSONObject(LSchema), LFunction.Handler);
  end;
end;

{ --- Microphone --- }

procedure TIntelligenceVoiceChat.SelectMicrophone;
var
  LDevice: TAudioDevice;
begin
  if FMicrophone = '' then
  begin
    FRecorder.SelectDevice(WAVE_MAPPER);
    Exit;
  end;
  for LDevice in FRecorder.GetAvailableDevices do
    if SameText(LDevice.DeviceName, FMicrophone) then
    begin
      FRecorder.SelectDevice(LDevice.DeviceID);
      Exit;
    end;
  raise EIntelligenceError.CreateFmt('there is no "%s"', [FMicrophone]);
end;

procedure TIntelligenceVoiceChat.StartMicrophone;
begin
  StopMicrophone;
  try
    if not Assigned(FRecorder) then
    begin
      FRecorder := TEchoFreeRecorder.Create;
      FRecorder.OnAudioData := MicrophoneAudio;
    end;
    SelectMicrophone;
    FRecorder.SampleRate := FSession.SampleRate;
    FVolume := TAutoVolume.Create;
    FRecorder.Start;
  except
    on E: Exception do
    begin
      StopMicrophone;
      // Typing still works
      ReportProblem('The microphone could not be used: ' + E.Message);
    end;
  end;
end;

procedure TIntelligenceVoiceChat.StopMicrophone;
begin
  if Assigned(FRecorder) then
    FRecorder.Stop;
  FreeAndNil(FVolume);
end;

// Called in the recorder's own thread
procedure TIntelligenceVoiceChat.MicrophoneAudio(Sender: TObject; Data: TMemoryStream);
begin
  try
    FVolume.Process(Data.Memory, Data.Size);
    if not FMuted then
      FSession.SendAudio(Data);
  finally
    Data.Free;
  end;
end;

function TIntelligenceVoiceChat.GetMicrophoneLevel: Integer;
begin
  if Assigned(FVolume) then
    Result := FVolume.Level
  else
    Result := 0;
end;

function TIntelligenceVoiceChat.GetEchoRemoved: Boolean;
begin
  Result := Assigned(FRecorder) and FRecorder.EchoRemoved;
end;

{ --- What the session reports --- }

// The session is not finished with what it was doing, so without a handler the
// exception has to wait until it is
procedure TIntelligenceVoiceChat.ReportProblem(const AMessage: string);
var
  LError: EIntelligenceError;
  LMessage: string;
begin
  if Assigned(OnError) then
  begin
    LError := EIntelligenceError.Create(AMessage);
    try
      OnError(Self, LError);
    finally
      LError.Free;
    end;
    Exit;
  end;
  LMessage := AMessage;
  TThread.ForceQueue(nil,
    procedure
    begin
      raise EIntelligenceError.Create(LMessage);
    end);
end;

procedure TIntelligenceVoiceChat.SessionConnected(Sender: TObject);
begin
  if FUseMicrophone then
    StartMicrophone;
  // The answer to a microphone that failed can be to stop
  if (State = vcsConnected) and Assigned(FOnStarted) then
    FOnStarted(Self);
end;

procedure TIntelligenceVoiceChat.SessionDisconnected(Sender: TObject);
begin
  StopMicrophone;
  EndPending;
  if Assigned(FOnStopped) then
    FOnStopped(Self);
end;

procedure TIntelligenceVoiceChat.SessionError(Sender: TObject; const AMessage: string);
begin
  ReportProblem(AMessage);
end;

procedure TIntelligenceVoiceChat.SessionTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker;
  const AId, AText: string; AFinal: Boolean);
begin
  if Assigned(FOnTranscript) then
    FOnTranscript(Self, ASpeaker, AId, AText, AFinal);
end;

procedure TIntelligenceVoiceChat.SessionUserSpeaking(Sender: TObject; ASpeaking: Boolean);
begin
  if Assigned(FOnUserSpeaking) then
    FOnUserSpeaking(Self, ASpeaking);
end;

procedure TIntelligenceVoiceChat.SessionAudio(Sender: TObject; const AData: TBytes);
begin
  if Assigned(FOnAudio) then
    FOnAudio(Self, AData);
end;

procedure TIntelligenceVoiceChat.SessionFunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
begin
  if Assigned(FOnFunctionCall) then
    FOnFunctionCall(Self, AName, AArguments, AResult);
end;

{ --- State and lists --- }

function TIntelligenceVoiceChat.GetState: TVoiceChatState;
begin
  if Assigned(FSession) then
    Result := FSession.State
  else
    Result := vcsDisconnected;
end;

function TIntelligenceVoiceChat.GetSampleRate: Integer;
begin
  if State <> vcsDisconnected then
    Result := FSession.SampleRate
  else
    Result := RequireClass.SampleRates[0];
end;

function TIntelligenceVoiceChat.SupportsVoiceChat: Boolean;
var
  LClass: TVoiceChatClass;
begin
  Result := Assigned(Connection) and TIntelligenceVoiceProviders.TryGetClass(Connection.Provider, LClass);
end;

class procedure TIntelligenceVoiceChat.GetProviderNames(AList: TStrings);
begin
  AList.Clear;
  AList.AddStrings(TIntelligenceVoiceProviders.ProviderNames);
end;

class procedure TIntelligenceVoiceChat.GetMicrophones(AList: TStrings);
var
  LRecorder: TAudioRecorder;
  LDevice: TAudioDevice;
begin
  AList.Clear;
  LRecorder := TAudioRecorder.Create;
  try
    for LDevice in LRecorder.GetAvailableDevices do
      AList.Add(LDevice.DeviceName);
  finally
    LRecorder.Free;
  end;
end;

procedure TIntelligenceVoiceChat.GetModels(AList: TStrings);
begin
  AList.Clear;
  AList.AddStrings(RequireClass.Models);
end;

procedure TIntelligenceVoiceChat.GetVoices(AList: TStrings);
begin
  AList.Clear;
  AList.AddStrings(RequireClass.Voices);
end;

initialization
  TIntelligenceVoiceProviders.RegisterProvider('OpenAI', TOpenAIVoiceChat);
  TIntelligenceVoiceProviders.RegisterProvider('Azure', TAzureVoiceChat);
  TIntelligenceVoiceProviders.RegisterProvider('XAI', TXAIVoiceChat);
  TIntelligenceVoiceProviders.RegisterProvider('Gemini', TGeminiVoiceChat);

end.
