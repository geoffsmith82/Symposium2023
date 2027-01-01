unit uSoundSystem.Apple;

// The microphone and the speakers of macOS and iOS, with Apple's AudioToolbox.
// A recorder that removes the echo uses its voice processing unit, which has to
// play the answers as well to know what to take out of what it records.
//
// The frameworks are loaded when they are needed, not linked: the SDK that
// Delphi imports does not have AudioToolbox unless it is asked for.

interface

{$IFDEF MACOS}

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  uAudioStream,
  uSoundSystem;

type
  TAppleOutput = class(TInterfacedObject, IAudioStreamOutput)
  private
    FLock: TCriticalSection;
    FWaiting: TBytes;
    FFrom: Integer; // where in FWaiting
    FPlayed: Int64;
    FRate: Integer; // 0 while closed
    FUnit: Pointer; // nil while the voice processing unit plays it
    procedure StartUnit;
    procedure StopUnit;
  public
    constructor Create;
    destructor Destroy; override;
    // Called by the system: silence when there is nothing to play
    procedure Fill(ATarget: Pointer; ASize: Integer);
    procedure Open(ASampleRate: Integer);
    procedure Close;
    procedure Play(const AData: TBytes);
    procedure Clear;
    function PlayedBytes: Int64;
  end;

  TAppleRecorder = class(TSoundRecorder)
  private
    FEchoFree: Boolean;
    FEchoRemoved: Boolean;
    FRate: Integer;
    FDevice: string; // '' for the default
    FQueue: Pointer;
    FVoiceUnit: Pointer;
    FScratch: TBytes; // used by the voice processing unit
    FDeliverer: TThread;
    FAlive: IInterface; // for an answer that comes when this has gone
    FWanted: Boolean;
    procedure AskUser;
    procedure StartNow;
    function StartVoiceUnit: Boolean;
    procedure StartQueue;
  protected
    function GetSampleRate: Integer; override;
    procedure SetSampleRate(const Value: Integer); override;
  public
    constructor Create(AEchoFree: Boolean);
    destructor Destroy; override;
    procedure GetDeviceNames(AList: TStrings); override;
    procedure SelectDeviceByName(const AName: string); override;
    // When the user has yet to allow the microphone, recording begins once
    // that is done
    procedure Start; override;
    procedure Stop; override;
    function EchoRemoved: Boolean; override;
  end;

{$ENDIF}

implementation

{$IFDEF MACOS}

uses
  System.Math,
  Macapi.ObjectiveC,
  Macapi.Helpers,
{$IFDEF IOS}
  iOSapi.CocoaTypes,
  iOSapi.Foundation;
{$ELSE}
  Macapi.CocoaTypes,
  Macapi.Foundation,
  Macapi.CoreFoundation,
  Macapi.CoreAudio;
{$ENDIF}

const
  LIB_TOOLBOX = '/System/Library/Frameworks/AudioToolbox.framework/AudioToolbox';
  LIB_AVFOUNDATION = '/System/Library/Frameworks/AVFoundation.framework/AVFoundation';

  TYPE_OUTPUT = $61756F75;    // 'auou'
  SUBTYPE_VOICE = $7670696F;  // 'vpio'
{$IFDEF IOS}
  SUBTYPE_SPEAKERS = $72696F63; // 'rioc'
{$ELSE}
  SUBTYPE_SPEAKERS = $64656620; // 'def '
{$ENDIF}
  MAKER_APPLE = $6170706C;    // 'appl'
  FORMAT_PCM = $6C70636D;     // 'lpcm'
  FLAGS_INT16 = 4 or 8;       // signed integer, packed

  PROPERTY_STREAM_FORMAT = 8;
  PROPERTY_RENDER_CALLBACK = 23;
  PROPERTY_CURRENT_DEVICE = 2000;
  PROPERTY_ENABLE_IO = 2003;
  PROPERTY_INPUT_CALLBACK = 2005;
  QUEUE_CURRENT_DEVICE = $61716364; // 'aqcd'
  SCOPE_GLOBAL = 0;
  SCOPE_INPUT = 1;
  SCOPE_OUTPUT = 2;
  ELEMENT_SPEAKERS = 0;
  ELEMENT_MICROPHONE = 1;

  MEDIA_AUDIO = 'soun';
  ACCESS_NOT_ASKED = 0;
  ACCESS_RESTRICTED = 1;
  ACCESS_DENIED = 2;

  BYTES_PER_SAMPLE = 2;
  QUEUE_BUFFERS = 3;

  NOT_ALLOWED = 'this program is not allowed to use the microphone. Allow it in the system settings, ' +
    'under Privacy & Security, Microphone, and start the program again';

type
  TStreamFormat = record
    SampleRate: Double;
    FormatID, Flags, BytesPerPacket, FramesPerPacket, BytesPerFrame, Channels, Bits, Reserved: UInt32;
  end;

  TSoundBuffer = record
    Channels: UInt32;
    Size: UInt32;
    Data: Pointer;
  end;
  TSoundBuffers = record
    Count: UInt32;
    First: TSoundBuffer;
  end;
  PSoundBuffers = ^TSoundBuffers;

  TUnitDescription = record
    Kind, SubKind, Maker, Flags, Mask: UInt32;
  end;

  TUnitCallback = function(AContext: Pointer; var AFlags: UInt32; ATime: Pointer; ABus, AFrames: UInt32;
    ABuffers: PSoundBuffers): Int32; cdecl;
  TCallbackRecord = record
    Proc: TUnitCallback;
    Context: Pointer;
  end;

  TQueueBuffer = record
    Capacity: UInt32;
    Data: Pointer;
    Size: UInt32;
    // more follows
  end;
  PQueueBuffer = ^TQueueBuffer;
  TQueueCallback = procedure(AContext, AQueue: Pointer; ABuffer: PQueueBuffer; ATime: Pointer;
    APackets: UInt32; ADescriptions: Pointer); cdecl;

  // The functions of AudioToolbox
  TToolbox = record
    FindComponent: function(AAfter: Pointer; const ADescription: TUnitDescription): Pointer; cdecl;
    NewUnit: function(AComponent: Pointer; out AUnit: Pointer): Int32; cdecl;
    DisposeUnit: function(AUnit: Pointer): Int32; cdecl;
    SetProperty: function(AUnit: Pointer; AProperty, AScope, AElement: UInt32; AData: Pointer; ASize: UInt32): Int32; cdecl;
    Initialize: function(AUnit: Pointer): Int32; cdecl;
    Uninitialize: function(AUnit: Pointer): Int32; cdecl;
    StartUnit: function(AUnit: Pointer): Int32; cdecl;
    StopUnit: function(AUnit: Pointer): Int32; cdecl;
    Render: function(AUnit: Pointer; var AFlags: UInt32; ATime: Pointer; ABus, AFrames: UInt32; ABuffers: PSoundBuffers): Int32; cdecl;
    NewInputQueue: function(const AFormat: TStreamFormat; ACallback: TQueueCallback; AContext, ARunLoop, AMode: Pointer;
      AFlags: UInt32; out AQueue: Pointer): Int32; cdecl;
    AllocateBuffer: function(AQueue: Pointer; ASize: UInt32; out ABuffer: PQueueBuffer): Int32; cdecl;
    EnqueueBuffer: function(AQueue: Pointer; ABuffer: PQueueBuffer; ADescriptions: UInt32; ADescription: Pointer): Int32; cdecl;
    StartQueue: function(AQueue, ATime: Pointer): Int32; cdecl;
    StopQueue: function(AQueue: Pointer; AAtOnce: Byte): Int32; cdecl;
    DisposeQueue: function(AQueue: Pointer; AAtOnce: Byte): Int32; cdecl;
    SetQueueProperty: function(AQueue: Pointer; AProperty: UInt32; AData: Pointer; ASize: UInt32): Int32; cdecl;
  end;

  // Whether the user allows the microphone
  TAccessHandler = procedure(granted: Boolean) of object;
  AVCaptureDeviceClass = interface(NSObjectClass)
    ['{5A0F6E0A-6B1B-4E35-9B1A-0E0B8B1E2C01}']
    {class} function authorizationStatusForMediaType(mediaType: NSString): NSInteger; cdecl;
    {class} procedure requestAccessForMediaType(mediaType: NSString; completionHandler: TAccessHandler); cdecl;
  end;
  AVCaptureDevice = interface(NSObject)
    ['{5A0F6E0A-6B1B-4E35-9B1A-0E0B8B1E2C02}']
  end;
  TMicrophoneAccess = class(TOCGenericImport<AVCaptureDeviceClass, AVCaptureDevice>) end;

{$IFDEF IOS}
  AVAudioSessionClass = interface(NSObjectClass)
    ['{5A0F6E0A-6B1B-4E35-9B1A-0E0B8B1E2C03}']
    {class} function sharedInstance: Pointer; cdecl;
  end;
  AVAudioSession = interface(NSObject)
    ['{5A0F6E0A-6B1B-4E35-9B1A-0E0B8B1E2C04}']
    [MethodName('setCategory:withOptions:error:')]
    function setCategory(category: NSString; options: NSUInteger; error: Pointer): Boolean; cdecl;
    [MethodName('setActive:error:')]
    function setActive(active: Boolean; error: Pointer): Boolean; cdecl;
  end;
  TAudioSession = class(TOCGenericImport<AVAudioSessionClass, AVAudioSession>) end;
{$ENDIF}

var
  Toolbox: TToolbox;
  ToolboxLoaded: Boolean;
  // Guards the two below, which the voice processing unit uses
  VoiceLock: TCriticalSection;
  CurrentOutput: TAppleOutput;
  VoiceRate: Integer; // 0 when no such unit is at work

procedure LoadToolbox;
var
  LLibrary: HMODULE;

  function Find(const AName: string): Pointer;
  begin
    Result := GetProcAddress(LLibrary, PChar(AName));
    if Result = nil then
      raise ESoundSystem.CreateFmt('AudioToolbox has no %s', [AName]);
  end;

begin
  if ToolboxLoaded then
    Exit;
  LLibrary := LoadLibrary(LIB_TOOLBOX);
  if LLibrary = 0 then
    raise ESoundSystem.Create('AudioToolbox could not be loaded');
  @Toolbox.FindComponent := Find('AudioComponentFindNext');
  @Toolbox.NewUnit := Find('AudioComponentInstanceNew');
  @Toolbox.DisposeUnit := Find('AudioComponentInstanceDispose');
  @Toolbox.SetProperty := Find('AudioUnitSetProperty');
  @Toolbox.Initialize := Find('AudioUnitInitialize');
  @Toolbox.Uninitialize := Find('AudioUnitUninitialize');
  @Toolbox.StartUnit := Find('AudioOutputUnitStart');
  @Toolbox.StopUnit := Find('AudioOutputUnitStop');
  @Toolbox.Render := Find('AudioUnitRender');
  @Toolbox.NewInputQueue := Find('AudioQueueNewInput');
  @Toolbox.AllocateBuffer := Find('AudioQueueAllocateBuffer');
  @Toolbox.EnqueueBuffer := Find('AudioQueueEnqueueBuffer');
  @Toolbox.StartQueue := Find('AudioQueueStart');
  @Toolbox.StopQueue := Find('AudioQueueStop');
  @Toolbox.DisposeQueue := Find('AudioQueueDispose');
  @Toolbox.SetQueueProperty := Find('AudioQueueSetProperty');
  LoadLibrary(LIB_AVFOUNDATION);
  // The system calls back in threads that Delphi knows nothing of
  IsMultiThread := True;
  ToolboxLoaded := True;
end;

procedure Check(AStatus: Int32; const AWhat: string);
begin
  if AStatus <> 0 then
    raise ESoundSystem.CreateFmt('could not %s (error %d)', [AWhat, AStatus]);
end;

function FormatFor(ARate: Integer): TStreamFormat;
begin
  Result := Default(TStreamFormat);
  Result.SampleRate := ARate;
  Result.FormatID := FORMAT_PCM;
  Result.Flags := FLAGS_INT16;
  Result.BytesPerPacket := BYTES_PER_SAMPLE;
  Result.FramesPerPacket := 1;
  Result.BytesPerFrame := BYTES_PER_SAMPLE;
  Result.Channels := 1;
  Result.Bits := 16;
end;

function NewUnitOf(ASubKind: UInt32): Pointer;
var
  LDescription: TUnitDescription;
  LComponent: Pointer;
begin
  LDescription := Default(TUnitDescription);
  LDescription.Kind := TYPE_OUTPUT;
  LDescription.SubKind := ASubKind;
  LDescription.Maker := MAKER_APPLE;
  LComponent := Toolbox.FindComponent(nil, LDescription);
  if LComponent = nil then
    raise ESoundSystem.Create('the system has no sound unit of this kind');
  Check(Toolbox.NewUnit(LComponent, Result), 'open the sound unit');
end;

procedure FreeUnit(var AUnit: Pointer);
begin
  if AUnit = nil then
    Exit;
  Toolbox.StopUnit(AUnit);
  Toolbox.Uninitialize(AUnit);
  Toolbox.DisposeUnit(AUnit);
  AUnit := nil;
end;

// An iPhone has to be told what the sound is for
procedure UseSession(ARecord: Boolean);
{$IFDEF IOS}
const
  DEFAULT_TO_SPEAKER = 8;
  ALLOW_BLUETOOTH = 4;
var
  LSession: AVAudioSession;
begin
  LSession := TAudioSession.Wrap(TAudioSession.OCClass.sharedInstance);
  // Playing while something is recorded must not end the recording
  if ARecord or (VoiceRate <> 0) then
    LSession.setCategory(StrToNSStr('AVAudioSessionCategoryPlayAndRecord'), DEFAULT_TO_SPEAKER or ALLOW_BLUETOOTH, nil)
  else
    LSession.setCategory(StrToNSStr('AVAudioSessionCategoryPlayback'), 0, nil);
  if not LSession.setActive(True, nil) then
    raise ESoundSystem.Create('another program is using the sound');
end;
{$ELSE}
begin
end;
{$ENDIF}

{ TAppleOutput }

function FillOutput(AContext: Pointer; var AFlags: UInt32; ATime: Pointer; ABus, AFrames: UInt32;
  ABuffers: PSoundBuffers): Int32; cdecl;
begin
  TAppleOutput(AContext).Fill(ABuffers.First.Data, ABuffers.First.Size);
  Result := 0;
end;

constructor TAppleOutput.Create;
begin
  inherited;
  FLock := TCriticalSection.Create;
end;

destructor TAppleOutput.Destroy;
begin
  Close;
  FLock.Free;
  inherited;
end;

procedure TAppleOutput.Open(ASampleRate: Integer);
var
  LVoice: Boolean;
begin
  Close;
  LoadToolbox;
  UseSession(False);
  FPlayed := 0;
  FRate := ASampleRate;
  VoiceLock.Enter;
  try
    CurrentOutput := Self;
    LVoice := VoiceRate = ASampleRate;
  finally
    VoiceLock.Leave;
  end;
  if not LVoice then
    try
      StartUnit;
    except
      Close;
      raise;
    end;
end;

procedure TAppleOutput.StartUnit;
var
  LFormat: TStreamFormat;
  LCallback: TCallbackRecord;
begin
  if FUnit <> nil then
    Exit;
  try
    FUnit := NewUnitOf(SUBTYPE_SPEAKERS);
    LFormat := FormatFor(FRate);
    Check(Toolbox.SetProperty(FUnit, PROPERTY_STREAM_FORMAT, SCOPE_INPUT, ELEMENT_SPEAKERS, @LFormat, SizeOf(LFormat)),
      'set the kind of sound');
    LCallback.Proc := FillOutput;
    LCallback.Context := Self;
    Check(Toolbox.SetProperty(FUnit, PROPERTY_RENDER_CALLBACK, SCOPE_INPUT, ELEMENT_SPEAKERS, @LCallback, SizeOf(LCallback)),
      'supply the sound');
    Check(Toolbox.Initialize(FUnit), 'prepare the speakers');
    Check(Toolbox.StartUnit(FUnit), 'start the speakers');
  except
    StopUnit;
    raise;
  end;
end;

// Not while holding a lock that Fill needs: this waits for it
procedure TAppleOutput.StopUnit;
begin
  FreeUnit(FUnit);
end;

procedure TAppleOutput.Close;
begin
  VoiceLock.Enter;
  try
    if CurrentOutput = Self then
      CurrentOutput := nil;
  finally
    VoiceLock.Leave;
  end;
  StopUnit;
  Clear;
  FRate := 0;
end;

procedure TAppleOutput.Play(const AData: TBytes);
begin
  if FRate = 0 then
    Exit;
  FLock.Enter;
  try
    FWaiting := Copy(FWaiting, FFrom, MaxInt) + AData;
    FFrom := 0;
  finally
    FLock.Leave;
  end;
end;

procedure TAppleOutput.Clear;
begin
  FLock.Enter;
  try
    FWaiting := nil;
    FFrom := 0;
  finally
    FLock.Leave;
  end;
end;

function TAppleOutput.PlayedBytes: Int64;
begin
  FLock.Enter;
  try
    Result := FPlayed;
  finally
    FLock.Leave;
  end;
end;

procedure TAppleOutput.Fill(ATarget: Pointer; ASize: Integer);
var
  LSize: Integer;
begin
  FLock.Enter;
  try
    LSize := Min(ASize, Length(FWaiting) - FFrom);
    if LSize > 0 then
    begin
      Move(FWaiting[FFrom], ATarget^, LSize);
      Inc(FFrom, LSize);
      Inc(FPlayed, LSize);
    end;
  finally
    FLock.Leave;
  end;
  if LSize < ASize then
    FillChar((PByte(ATarget) + LSize)^, ASize - LSize, 0);
end;

{ TDeliverer }

type
  // Hands over what was recorded, in pieces of 100 ms: the threads of the
  // system must not be kept waiting
  TDeliverer = class(TThread)
  private
    FRecorder: TAppleRecorder;
    FPiece: Integer;
    FLock: TCriticalSection;
    FWake: TEvent;
    FData: TBytes;
    function NextPiece: TMemoryStream;
  protected
    procedure Execute; override;
    procedure TerminatedSet; override;
  public
    constructor Create(ARecorder: TAppleRecorder);
    destructor Destroy; override;
    procedure Add(AData: Pointer; ASize: Integer);
  end;

constructor TDeliverer.Create(ARecorder: TAppleRecorder);
begin
  FRecorder := ARecorder;
  FPiece := ARecorder.FRate div 10 * BYTES_PER_SAMPLE;
  FLock := TCriticalSection.Create;
  FWake := TEvent.Create(nil, False, False, '');
  inherited Create(False);
end;

destructor TDeliverer.Destroy;
begin
  inherited; // waits for Execute
  FWake.Free;
  FLock.Free;
end;

procedure TDeliverer.TerminatedSet;
begin
  FWake.SetEvent;
end;

procedure TDeliverer.Add(AData: Pointer; ASize: Integer);
var
  LOld: Integer;
begin
  if ASize <= 0 then
    Exit;
  FLock.Enter;
  try
    LOld := Length(FData);
    SetLength(FData, LOld + ASize);
    Move(AData^, FData[LOld], ASize);
  finally
    FLock.Leave;
  end;
  FWake.SetEvent;
end;

function TDeliverer.NextPiece: TMemoryStream;
begin
  Result := nil;
  FLock.Enter;
  try
    if Length(FData) < FPiece then
      Exit;
    Result := TMemoryStream.Create;
    Result.WriteBuffer(FData[0], FPiece);
    FData := Copy(FData, FPiece, MaxInt);
  finally
    FLock.Leave;
  end;
end;

procedure TDeliverer.Execute;
var
  LData: TMemoryStream;
begin
  while not Terminated do
  begin
    FWake.WaitFor(INFINITE);
    LData := NextPiece;
    while Assigned(LData) do
    begin
      LData.Position := 0;
      if Assigned(FRecorder.OnAudioData) then
        FRecorder.OnAudioData(FRecorder, LData)
      else
        LData.Free;
      LData := NextPiece;
    end;
  end;
end;

{ --- What the system calls while recording --- }

procedure QueueRecorded(AContext, AQueue: Pointer; ABuffer: PQueueBuffer; ATime: Pointer;
  APackets: UInt32; ADescriptions: Pointer); cdecl;
begin
  TDeliverer(AContext).Add(ABuffer.Data, ABuffer.Size);
  // Fails while it is being stopped, and is then not needed
  Toolbox.EnqueueBuffer(AQueue, ABuffer, 0, nil);
end;

function VoiceRecorded(AContext: Pointer; var AFlags: UInt32; ATime: Pointer; ABus, AFrames: UInt32;
  ABuffers: PSoundBuffers): Int32; cdecl;
var
  LRecorder: TAppleRecorder;
  LBuffers: TSoundBuffers;
  LSize: Integer;
begin
  LRecorder := TAppleRecorder(AContext);
  LSize := AFrames * BYTES_PER_SAMPLE;
  if Length(LRecorder.FScratch) < LSize then
    SetLength(LRecorder.FScratch, LSize);
  LBuffers.Count := 1;
  LBuffers.First.Channels := 1;
  LBuffers.First.Size := LSize;
  LBuffers.First.Data := @LRecorder.FScratch[0];
  Result := Toolbox.Render(LRecorder.FVoiceUnit, AFlags, ATime, ELEMENT_MICROPHONE, AFrames, @LBuffers);
  if Result = 0 then
    TDeliverer(LRecorder.FDeliverer).Add(LBuffers.First.Data, LBuffers.First.Size);
end;

function FillVoice(AContext: Pointer; var AFlags: UInt32; ATime: Pointer; ABus, AFrames: UInt32;
  ABuffers: PSoundBuffers): Int32; cdecl;
begin
  VoiceLock.Enter;
  try
    if Assigned(CurrentOutput) and (CurrentOutput.FRate = VoiceRate) then
      CurrentOutput.Fill(ABuffers.First.Data, ABuffers.First.Size)
    else
      FillChar(ABuffers.First.Data^, ABuffers.First.Size, 0);
  finally
    VoiceLock.Leave;
  end;
  Result := 0;
end;

{$IFNDEF IOS}

{ --- The microphones of a Mac --- }

type
  TMacDevice = record
    ID: AudioObjectID;
    Name: string;
    UID: string;
  end;

function AddressOf(ASelector, AScope: UInt32): AudioObjectPropertyAddress;
begin
  Result.mSelector := ASelector;
  Result.mScope := AScope;
  Result.mElement := 0;
end;

function TextOf(ADevice: AudioObjectID; ASelector: UInt32): string;
var
  LAddress: AudioObjectPropertyAddress;
  LText: Pointer;
  LSize: UInt32;
begin
  Result := '';
  LAddress := AddressOf(ASelector, kAudioObjectPropertyScopeGlobal);
  LText := nil;
  LSize := SizeOf(LText);
  if (AudioObjectGetPropertyData(ADevice, @LAddress, 0, nil, @LSize, @LText) <> 0) or (LText = nil) then
    Exit;
  Result := NSStrToStr(TNSString.Wrap(LText));
  CFRelease(LText);
end;

function HasInput(ADevice: AudioObjectID): Boolean;
var
  LAddress: AudioObjectPropertyAddress;
  LBuffers: TBytes;
  LSize, I: UInt32;
  LBuffer: ^TSoundBuffer;
begin
  Result := False;
  LAddress := AddressOf($736C6179, $696E7074); // 'slay', the channels; 'inpt'
  if (AudioObjectGetPropertyDataSize(ADevice, @LAddress, 0, nil, @LSize) <> 0) or (LSize < SizeOf(TSoundBuffers)) then
    Exit;
  SetLength(LBuffers, LSize);
  if AudioObjectGetPropertyData(ADevice, @LAddress, 0, nil, @LSize, @LBuffers[0]) <> 0 then
    Exit;
  LBuffer := @PSoundBuffers(@LBuffers[0]).First;
  for I := 1 to PSoundBuffers(@LBuffers[0]).Count do
  begin
    if LBuffer.Channels > 0 then
      Exit(True);
    Inc(LBuffer);
  end;
end;

function MacMicrophones: TArray<TMacDevice>;
var
  LAddress: AudioObjectPropertyAddress;
  LIDs: TArray<AudioObjectID>;
  LID: AudioObjectID;
  LSize: UInt32;
  LDevice: TMacDevice;
begin
  Result := nil;
  LAddress := AddressOf($64657623, kAudioObjectPropertyScopeGlobal); // 'dev#'
  if AudioObjectGetPropertyDataSize(kAudioObjectSystemObject, @LAddress, 0, nil, @LSize) <> 0 then
    Exit;
  SetLength(LIDs, LSize div SizeOf(AudioObjectID));
  if (LIDs = nil) or (AudioObjectGetPropertyData(kAudioObjectSystemObject, @LAddress, 0, nil, @LSize, @LIDs[0]) <> 0) then
    Exit;
  for LID in LIDs do
    if HasInput(LID) then
    begin
      LDevice.ID := LID;
      LDevice.Name := TextOf(LID, $6C6E616D); // 'lnam'
      LDevice.UID := TextOf(LID, $75696420);  // 'uid '
      Result := Result + [LDevice];
    end;
end;

function FindMicrophone(const AName: string; out ADevice: TMacDevice): Boolean;
var
  LDevice: TMacDevice;
begin
  Result := False;
  for LDevice in MacMicrophones do
    if SameText(LDevice.Name, AName) then
    begin
      ADevice := LDevice;
      Exit(True);
    end;
end;

{$ENDIF}

{ TAppleRecorder }

constructor TAppleRecorder.Create(AEchoFree: Boolean);
begin
  inherited Create;
  FEchoFree := AEchoFree;
  FRate := 16000;
end;

destructor TAppleRecorder.Destroy;
begin
  Stop;
  inherited;
end;

function TAppleRecorder.GetSampleRate: Integer;
begin
  Result := FRate;
end;

procedure TAppleRecorder.SetSampleRate(const Value: Integer);
begin
  FRate := Value;
end;

function TAppleRecorder.EchoRemoved: Boolean;
begin
  Result := FEchoRemoved;
end;

{$IFDEF IOS}
// iOS chooses for itself: the headset when there is one
procedure TAppleRecorder.GetDeviceNames(AList: TStrings);
begin
  AList.Clear;
end;

procedure TAppleRecorder.SelectDeviceByName(const AName: string);
begin
  if AName <> '' then
    raise ESoundSystem.CreateFmt('there is no "%s"', [AName]);
end;
{$ELSE}
procedure TAppleRecorder.GetDeviceNames(AList: TStrings);
var
  LDevice: TMacDevice;
begin
  AList.Clear;
  for LDevice in MacMicrophones do
    AList.Add(LDevice.Name);
end;

procedure TAppleRecorder.SelectDeviceByName(const AName: string);
var
  LDevice: TMacDevice;
begin
  if (AName <> '') and not FindMicrophone(AName, LDevice) then
    raise ESoundSystem.CreateFmt('there is no "%s"', [AName]);
  FDevice := AName;
end;
{$ENDIF}

type
  // Takes the answer of the user, which can come when the recorder has gone
  TAccessQuestion = class(TInterfacedObject)
  private
    FRecorder: TAppleRecorder;
    FSelf: IInterface; // until the answer is here
    procedure Answered(granted: Boolean);
    procedure Act(AGranted: Boolean);
  end;

procedure TAccessQuestion.Answered(granted: Boolean);
var
  LKeep: IInterface;
  LQuestion: TAccessQuestion;
  LGranted: Boolean;
begin
  LKeep := Self;
  LQuestion := Self;
  LGranted := granted;
  FSelf := nil;
  TThread.Queue(nil,
    procedure
    begin
      LQuestion.Act(LGranted);
      LKeep := nil;
    end);
end;

procedure TAccessQuestion.Act(AGranted: Boolean);
begin
  if (FRecorder = nil) or not FRecorder.FWanted then
    Exit;
  try
    if not AGranted then
      raise ESoundSystem.Create(NOT_ALLOWED);
    FRecorder.StartNow;
  except
    on E: Exception do
      if Assigned(FRecorder.OnProblem) then
        FRecorder.OnProblem(FRecorder, E.Message);
  end;
end;

procedure TAppleRecorder.AskUser;
var
  LQuestion: TAccessQuestion;
begin
  LQuestion := TAccessQuestion.Create;
  LQuestion.FRecorder := Self;
  LQuestion.FSelf := LQuestion;
  FAlive := LQuestion;
  TMicrophoneAccess.OCClass.requestAccessForMediaType(StrToNSStr(MEDIA_AUDIO), LQuestion.Answered);
end;

procedure TAppleRecorder.Start;
var
  LAccess: NSInteger;
begin
  Stop;
  LoadToolbox;
{$IFNDEF IOS}
  if MacMicrophones = nil then
    raise ESoundSystem.Create('this Mac has no microphone');
{$ENDIF}
  // The system ends a program that uses the microphone without this
  if (TNSBundle.Wrap(TNSBundle.OCClass.mainBundle).bundleIdentifier <> nil) and
    (TNSBundle.Wrap(TNSBundle.OCClass.mainBundle).objectForInfoDictionaryKey(StrToNSStr('NSMicrophoneUsageDescription')) = nil) then
    raise ESoundSystem.Create('the version information of this project has to have NSMicrophoneUsageDescription, ' +
      'which tells the user what the microphone is for');
  FWanted := True;
  LAccess := TMicrophoneAccess.OCClass.authorizationStatusForMediaType(StrToNSStr(MEDIA_AUDIO));
  if (LAccess = ACCESS_DENIED) or (LAccess = ACCESS_RESTRICTED) then
    raise ESoundSystem.Create(NOT_ALLOWED);
  if LAccess = ACCESS_NOT_ASKED then
    AskUser
  else
    StartNow;
end;

procedure TAppleRecorder.StartNow;
begin
  UseSession(True);
  FDeliverer := TDeliverer.Create(Self);
  try
    FEchoRemoved := FEchoFree and StartVoiceUnit;
    if not FEchoRemoved then
      StartQueue;
  except
    Stop;
    raise;
  end;
end;

function TAppleRecorder.StartVoiceUnit: Boolean;
var
  LFormat: TStreamFormat;
  LCallback: TCallbackRecord;
  LOn: UInt32;
  LOutput: TAppleOutput;
{$IFNDEF IOS}
  LDevice: TMacDevice;
{$ENDIF}
begin
  LOutput := nil;
  try
    FVoiceUnit := NewUnitOf(SUBTYPE_VOICE);
    LOn := 1;
    Check(Toolbox.SetProperty(FVoiceUnit, PROPERTY_ENABLE_IO, SCOPE_INPUT, ELEMENT_MICROPHONE, @LOn, SizeOf(LOn)),
      'use the microphone');
{$IFNDEF IOS}
    if (FDevice <> '') and FindMicrophone(FDevice, LDevice) then
      Check(Toolbox.SetProperty(FVoiceUnit, PROPERTY_CURRENT_DEVICE, SCOPE_GLOBAL, ELEMENT_MICROPHONE,
        @LDevice.ID, SizeOf(LDevice.ID)), 'choose the microphone');
{$ENDIF}
    LFormat := FormatFor(FRate);
    Check(Toolbox.SetProperty(FVoiceUnit, PROPERTY_STREAM_FORMAT, SCOPE_OUTPUT, ELEMENT_MICROPHONE, @LFormat, SizeOf(LFormat)),
      'set the kind of sound');
    Check(Toolbox.SetProperty(FVoiceUnit, PROPERTY_STREAM_FORMAT, SCOPE_INPUT, ELEMENT_SPEAKERS, @LFormat, SizeOf(LFormat)),
      'set the kind of sound');
    LCallback.Proc := VoiceRecorded;
    LCallback.Context := Self;
    Check(Toolbox.SetProperty(FVoiceUnit, PROPERTY_INPUT_CALLBACK, SCOPE_GLOBAL, 0, @LCallback, SizeOf(LCallback)),
      'receive the sound');
    LCallback.Proc := FillVoice;
    LCallback.Context := nil;
    Check(Toolbox.SetProperty(FVoiceUnit, PROPERTY_RENDER_CALLBACK, SCOPE_INPUT, ELEMENT_SPEAKERS, @LCallback, SizeOf(LCallback)),
      'supply the sound');
    Check(Toolbox.Initialize(FVoiceUnit), 'prepare the microphone');
    VoiceLock.Enter;
    try
      VoiceRate := FRate;
      if Assigned(CurrentOutput) and (CurrentOutput.FRate = FRate) then
        LOutput := CurrentOutput;
    finally
      VoiceLock.Leave;
    end;
    if Assigned(LOutput) then
      LOutput.StopUnit; // from now on this unit plays it
    Check(Toolbox.StartUnit(FVoiceUnit), 'start the microphone');
    Result := True;
  except
    on ESoundSystem do
    begin
      FreeUnit(FVoiceUnit);
      VoiceRate := 0;
      if Assigned(LOutput) then
        LOutput.StartUnit;
      Result := False;
    end;
  end;
end;

procedure TAppleRecorder.StartQueue;
var
  LBuffer: PQueueBuffer;
  I: Integer;
{$IFNDEF IOS}
  LDevice: TMacDevice;
  LUID: Pointer;
{$ENDIF}
begin
  Check(Toolbox.NewInputQueue(FormatFor(FRate), QueueRecorded, FDeliverer, nil, nil, 0, FQueue), 'open the microphone');
{$IFNDEF IOS}
  if (FDevice <> '') and FindMicrophone(FDevice, LDevice) then
  begin
    LUID := NSObjectToID(StrToNSStr(LDevice.UID)); // the same as a CFString
    Check(Toolbox.SetQueueProperty(FQueue, QUEUE_CURRENT_DEVICE, @LUID, SizeOf(LUID)), 'choose the microphone');
  end;
{$ENDIF}
  for I := 1 to QUEUE_BUFFERS do
  begin
    Check(Toolbox.AllocateBuffer(FQueue, FRate div 20 * BYTES_PER_SAMPLE, LBuffer), 'get memory for the sound');
    Check(Toolbox.EnqueueBuffer(FQueue, LBuffer, 0, nil), 'get memory for the sound');
  end;
  Check(Toolbox.StartQueue(FQueue, nil), 'start the microphone');
end;

procedure TAppleRecorder.Stop;
var
  LOutput: TAppleOutput;
begin
  FWanted := False;
  if Assigned(FAlive) then
  begin
    (FAlive as TAccessQuestion).FRecorder := nil;
    FAlive := nil;
  end;
  if FQueue <> nil then
  begin
    Toolbox.StopQueue(FQueue, 1);
    Toolbox.DisposeQueue(FQueue, 1);
    FQueue := nil;
  end;
  if FVoiceUnit <> nil then
  begin
    FreeUnit(FVoiceUnit);
    VoiceLock.Enter;
    try
      VoiceRate := 0;
      LOutput := CurrentOutput;
    finally
      VoiceLock.Leave;
    end;
    // What is still to be said is then played in the ordinary way
    if Assigned(LOutput) then
      LOutput.StartUnit;
  end;
  FreeAndNil(FDeliverer);
  FEchoRemoved := False;
end;

initialization
  VoiceLock := TCriticalSection.Create;

finalization
  FreeAndNil(VoiceLock);

{$ENDIF}

end.
