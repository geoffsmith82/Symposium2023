unit uEchoFreeRecorder;

// A microphone that does not hear this PC's own speakers, for programs that
// talk and listen at once. Windows does the work: its Voice Capture DSP takes
// what is being played out of what is recorded.
//   https://learn.microsoft.com/windows/win32/medfound/voicecapturedmo

interface

uses
  System.Classes,
  uAudioRecorder;

type
  TEchoFreeRecorder = class(TAudioRecorder)
  private
    FCapture: TThread;
    procedure Deliver(AData: Pointer; ASize: Integer);
  public
    // Records in the ordinary way when the echo cannot be removed
    procedure Start; override;
    procedure Stop; override;
    // False after Start when it had to do that
    function EchoRemoved: Boolean; override;
  end;

implementation

uses
  Winapi.Windows,
  Winapi.ActiveX,
  Winapi.MMSystem,
  Winapi.PropSys,
  System.SysUtils,
  System.SyncObjs,
  System.Win.ComObj;

const
  DSP_RATE = 16000; // the DSP offers no more than 22050
  START_TIMEOUT_MS = 5000;

  CLSID_VoiceCapture: TGUID = '{745057C7-F353-4F2D-A7EE-58434477730E}';
  CLSID_DeviceEnumerator: TGUID = '{BCDE0395-E52F-467C-8E3D-C4579291692E}';
  MEDIATYPE_Audio: TGUID = '{73647561-0000-0010-8000-00AA00389B71}';
  MEDIASUBTYPE_PCM: TGUID = '{00000001-0000-0010-8000-00AA00389B71}';
  FORMAT_WaveFormatEx: TGUID = '{05589F81-C356-11CE-BF01-00AA0055595A}';

  VOICE_CAPTURE_KEYS: TGUID = '{6F52C567-0360-4BD2-9617-CCBF1421C939}';
  KEY_SYSTEM_MODE = 2;
  KEY_SOURCE_MODE = 3;
  KEY_DEVICE_INDEXES = 4;
  SINGLE_CHANNEL_AEC = 0;

  STATUS_INCOMPLETE = $01000000; // there is more to fetch

  E_RENDER = 0;
  E_CAPTURE = 1;
  DEVICE_ACTIVE = 1;
  // Asks a waveIn device which endpoint it is
  DRV_QUERYFUNCTIONINSTANCEID = $0800 + 17;
  DRV_QUERYFUNCTIONINSTANCEIDSIZE = $0800 + 18;

type
  TDmoMediaType = record
    MajorType: TGUID;
    SubType: TGUID;
    FixedSizeSamples: BOOL;
    TemporalCompression: BOOL;
    SampleSize: ULONG;
    FormatType: TGUID;
    Unk: Pointer;
    FormatSize: ULONG;
    Format: Pointer;
  end;

  IMediaBuffer = interface(IUnknown)
    ['{59EFF8B9-938C-4A26-82F2-95CB84CDC837}']
    function SetLength(ALength: DWORD): HRESULT; stdcall;
    function GetMaxLength(out ALength: DWORD): HRESULT; stdcall;
    function GetBufferAndLength(ABuffer: PPointer; ALength: PDWORD): HRESULT; stdcall;
  end;

  TDmoOutputBuffer = record
    Buffer: IMediaBuffer;
    Status: DWORD;
    TimeStamp: Int64;
    TimeLength: Int64;
  end;

  // Only the last methods used here are typed in full; the order matters
  IMediaObject = interface(IUnknown)
    ['{D8AD0F58-5494-4102-97C5-EC798E59BCF4}']
    function GetStreamCount(out AInputs, AOutputs: DWORD): HRESULT; stdcall;
    function GetInputStreamInfo(AIndex: DWORD; out AFlags: DWORD): HRESULT; stdcall;
    function GetOutputStreamInfo(AIndex: DWORD; out AFlags: DWORD): HRESULT; stdcall;
    function GetInputType(AIndex, ATypeIndex: DWORD; AType: Pointer): HRESULT; stdcall;
    function GetOutputType(AIndex, ATypeIndex: DWORD; AType: Pointer): HRESULT; stdcall;
    function SetInputType(AIndex: DWORD; AType: Pointer; AFlags: DWORD): HRESULT; stdcall;
    function SetOutputType(AIndex: DWORD; const AType: TDmoMediaType; AFlags: DWORD): HRESULT; stdcall;
    function GetInputCurrentType(AIndex: DWORD; AType: Pointer): HRESULT; stdcall;
    function GetOutputCurrentType(AIndex: DWORD; AType: Pointer): HRESULT; stdcall;
    function GetInputSizeInfo(AIndex: DWORD; out ASize, ALookAhead, AAlignment: DWORD): HRESULT; stdcall;
    function GetOutputSizeInfo(AIndex: DWORD; out ASize, AAlignment: DWORD): HRESULT; stdcall;
    function GetInputMaxLatency(AIndex: DWORD; out ALatency: Int64): HRESULT; stdcall;
    function SetInputMaxLatency(AIndex: DWORD; ALatency: Int64): HRESULT; stdcall;
    function Flush: HRESULT; stdcall;
    function Discontinuity(AIndex: DWORD): HRESULT; stdcall;
    function AllocateStreamingResources: HRESULT; stdcall;
    function FreeStreamingResources: HRESULT; stdcall;
    function GetInputStatus(AIndex: DWORD; out AFlags: DWORD): HRESULT; stdcall;
    function ProcessInput(AIndex: DWORD; const ABuffer: IMediaBuffer; AFlags: DWORD; ATime, ALength: Int64): HRESULT; stdcall;
    function ProcessOutput(AFlags, ACount: DWORD; var ABuffers: TDmoOutputBuffer; out AStatus: DWORD): HRESULT; stdcall;
    function Lock(ALock: Longint): HRESULT; stdcall;
  end;

  IMMDevice = interface(IUnknown)
    ['{D666063F-1587-4E43-81F1-B948E807363F}']
    function Activate(const AIID: TGUID; AContext: DWORD; AParams: Pointer; out AInterface): HRESULT; stdcall;
    function OpenPropertyStore(AAccess: DWORD; out AStore: IPropertyStore): HRESULT; stdcall;
    function GetId(out AId: PWideChar): HRESULT; stdcall;
    function GetState(out AState: DWORD): HRESULT; stdcall;
  end;

  IMMDeviceCollection = interface(IUnknown)
    ['{0BD7A1BE-7A1A-44DB-8397-CC5392387B5E}']
    function GetCount(out ACount: UINT): HRESULT; stdcall;
    function Item(AIndex: UINT; out ADevice: IMMDevice): HRESULT; stdcall;
  end;

  IMMDeviceEnumerator = interface(IUnknown)
    ['{A95664D2-9614-4F35-A746-DE8DB63617E6}']
    function EnumAudioEndpoints(AFlow, AStates: DWORD; out ADevices: IMMDeviceCollection): HRESULT; stdcall;
    function GetDefaultAudioEndpoint(AFlow, ARole: DWORD; out ADevice: IMMDevice): HRESULT; stdcall;
  end;

  TMediaBuffer = class(TInterfacedObject, IMediaBuffer)
  private
    FData: TBytes;
    FLength: DWORD;
  public
    constructor Create(ASize: Integer);
    function SetLength(ALength: DWORD): HRESULT; stdcall;
    function GetMaxLength(out ALength: DWORD): HRESULT; stdcall;
    function GetBufferAndLength(ABuffer: PPointer; ALength: PDWORD): HRESULT; stdcall;
  end;

  TCaptureThread = class(TThread)
  private
    FRecorder: TEchoFreeRecorder;
    FDevice: UINT;
    FRate: Integer;
    FStarted: TEvent;
    FWorking: Boolean;
    FPending: TMemoryStream; // at FRate
    FLast: SmallInt; // of the piece before
    FPosition: Double; // of the next sample to make, counted from FLast
    function Open: IMediaObject;
    procedure Convert(AData: PSmallInt; ACount: Integer);
  protected
    procedure Execute; override;
  public
    constructor Create(ARecorder: TEchoFreeRecorder; ADevice: UINT; ARate: Integer);
    destructor Destroy; override;
  end;

{ TMediaBuffer }

constructor TMediaBuffer.Create(ASize: Integer);
begin
  inherited Create;
  System.SetLength(FData, ASize);
end;

function TMediaBuffer.SetLength(ALength: DWORD): HRESULT;
begin
  if ALength > DWORD(Length(FData)) then
    Exit(E_INVALIDARG);
  FLength := ALength;
  Result := S_OK;
end;

function TMediaBuffer.GetMaxLength(out ALength: DWORD): HRESULT;
begin
  ALength := Length(FData);
  Result := S_OK;
end;

function TMediaBuffer.GetBufferAndLength(ABuffer: PPointer; ALength: PDWORD): HRESULT;
begin
  if Assigned(ABuffer) then
    ABuffer^ := Pointer(FData);
  if Assigned(ALength) then
    ALength^ := FLength;
  Result := S_OK;
end;

function EndpointId(const ADevice: IMMDevice): string;
var
  LId: PWideChar;
begin
  OleCheck(ADevice.GetId(LId));
  Result := LId;
  CoTaskMemFree(LId);
end;

// The DSP wants the place of a device in the list of its kind. An empty id
// stands for the one that Windows uses by default.
function EndpointIndex(AFlow: DWORD; AId: string): Integer;
var
  LEnumerator: IMMDeviceEnumerator;
  LDevices: IMMDeviceCollection;
  LDevice: IMMDevice;
  LCount: UINT;
  I: Integer;
begin
  OleCheck(CoCreateInstance(CLSID_DeviceEnumerator, nil, CLSCTX_INPROC_SERVER, IMMDeviceEnumerator, LEnumerator));
  if AId = '' then
  begin
    OleCheck(LEnumerator.GetDefaultAudioEndpoint(AFlow, 0, LDevice));
    AId := EndpointId(LDevice);
  end;
  OleCheck(LEnumerator.EnumAudioEndpoints(AFlow, DEVICE_ACTIVE, LDevices));
  OleCheck(LDevices.GetCount(LCount));
  for I := 0 to Integer(LCount) - 1 do
  begin
    OleCheck(LDevices.Item(I, LDevice));
    if SameText(EndpointId(LDevice), AId) then
      Exit(I);
  end;
  raise Exception.Create('The sound device was not found');
end;

function WaveInEndpoint(ADevice: UINT): string;
var
  LSize: ULONG;
  LId: TArray<Char>;
begin
  if ADevice = WAVE_MAPPER then
    Exit('');
  LSize := 0;
  if (waveInMessage(HWAVEIN(ADevice), DRV_QUERYFUNCTIONINSTANCEIDSIZE, DWORD_PTR(@LSize), 0) <> MMSYSERR_NOERROR)
    or (LSize = 0) then
    raise Exception.Create('The microphone could not be identified');
  SetLength(LId, LSize div SizeOf(Char) + 1);
  if waveInMessage(HWAVEIN(ADevice), DRV_QUERYFUNCTIONINSTANCEID, DWORD_PTR(@LId[0]), LSize) <> MMSYSERR_NOERROR then
    raise Exception.Create('The microphone could not be identified');
  Result := PChar(@LId[0]);
end;

{ TCaptureThread }

constructor TCaptureThread.Create(ARecorder: TEchoFreeRecorder; ADevice: UINT; ARate: Integer);
begin
  inherited Create(True);
  FRecorder := ARecorder;
  FDevice := ADevice;
  FRate := ARate;
  FStarted := TEvent.Create(nil, True, False, '');
  FPending := TMemoryStream.Create;
end;

destructor TCaptureThread.Destroy;
begin
  inherited; // waits for Execute
  FPending.Free;
  FStarted.Free;
end;

function TCaptureThread.Open: IMediaObject;
var
  LStore: IPropertyStore;

  procedure SetKey(AKey: DWORD; AType: TVarType; AValue: Integer);
  var
    LKey: TPropertyKey;
    LValue: TPropVariant;
  begin
    LKey.fmtid := VOICE_CAPTURE_KEYS;
    LKey.pid := AKey;
    FillChar(LValue, SizeOf(LValue), 0);
    LValue.vt := AType;
    LValue.lVal := AValue;
    OleCheck(LStore.SetValue(LKey, LValue));
  end;

var
  LType: TDmoMediaType;
  LFormat: TWaveFormatEx;
begin
  OleCheck(CoCreateInstance(CLSID_VoiceCapture, nil, CLSCTX_INPROC_SERVER, IMediaObject, Result));
  LStore := Result as IPropertyStore;
  SetKey(KEY_SYSTEM_MODE, VT_I4, SINGLE_CHANNEL_AEC);
  SetKey(KEY_SOURCE_MODE, VT_BOOL, $FFFF); // it reads the devices itself
  SetKey(KEY_DEVICE_INDEXES, VT_I4,
    EndpointIndex(E_RENDER, '') shl 16 or EndpointIndex(E_CAPTURE, WaveInEndpoint(FDevice)));

  FillChar(LFormat, SizeOf(LFormat), 0);
  LFormat.wFormatTag := WAVE_FORMAT_PCM;
  LFormat.nChannels := 1;
  LFormat.nSamplesPerSec := DSP_RATE;
  LFormat.wBitsPerSample := 16;
  LFormat.nBlockAlign := SizeOf(SmallInt);
  LFormat.nAvgBytesPerSec := DSP_RATE * SizeOf(SmallInt);
  FillChar(LType, SizeOf(LType), 0);
  LType.MajorType := MEDIATYPE_Audio;
  LType.SubType := MEDIASUBTYPE_PCM;
  LType.FixedSizeSamples := True;
  LType.SampleSize := SizeOf(SmallInt);
  LType.FormatType := FORMAT_WaveFormatEx;
  LType.FormatSize := SizeOf(LFormat);
  LType.Format := @LFormat;
  OleCheck(Result.SetOutputType(0, LType, 0));
  OleCheck(Result.AllocateStreamingResources);
end;

// To the rate that was asked for, with straight lines between the samples
procedure TCaptureThread.Convert(AData: PSmallInt; ACount: Integer);
var
  LStep, LPart: Double;
  LIndex: Integer;
  LFrom, LTo, LValue: SmallInt;
  LSamples: PSmallInt;
begin
  LSamples := AData;
  LStep := DSP_RATE / FRate;
  // Sample 0 is the last of the piece before, 1 the first of this one
  while FPosition < ACount do
  begin
    LIndex := Trunc(FPosition);
    LPart := FPosition - LIndex;
    if LIndex = 0 then
      LFrom := FLast
    else
      LFrom := PSmallInt(PByte(LSamples) + (LIndex - 1) * SizeOf(SmallInt))^;
    LTo := PSmallInt(PByte(LSamples) + LIndex * SizeOf(SmallInt))^;
    LValue := Round(LFrom + (LTo - LFrom) * LPart);
    FPending.WriteBuffer(LValue, SizeOf(LValue));
    FPosition := FPosition + LStep;
  end;
  FPosition := FPosition - ACount;
  FLast := PSmallInt(PByte(LSamples) + (ACount - 1) * SizeOf(SmallInt))^;
end;

procedure TCaptureThread.Execute;
var
  LSource: IMediaObject;
  LBuffer: IMediaBuffer;
  LOutput: TDmoOutputBuffer;
  LStatus, LLength: DWORD;
  LData: Pointer;
  LResult: HRESULT;
begin
  if Failed(CoInitializeEx(nil, COINIT_MULTITHREADED)) then
  begin
    FStarted.SetEvent;
    Exit;
  end;
  try
    try
      LSource := Open;
      LBuffer := TMediaBuffer.Create(DSP_RATE * SizeOf(SmallInt)); // a second
      while not Terminated do
      begin
        repeat
          LBuffer.SetLength(0);
          LOutput.Buffer := LBuffer;
          LOutput.Status := 0;
          LResult := LSource.ProcessOutput(0, 1, LOutput, LStatus);
          OleCheck(LResult);
          // The devices are opened by the first of these
          if not FWorking then
          begin
            FWorking := True;
            FStarted.SetEvent;
          end;
          LBuffer.GetBufferAndLength(@LData, @LLength);
          if (LResult = S_OK) and (LLength > 0) then
            Convert(LData, LLength div SizeOf(SmallInt));
        until Terminated or (LOutput.Status and STATUS_INCOMPLETE = 0);

        if FPending.Size >= FRate div 10 * SizeOf(SmallInt) then // 100 ms
        begin
          FRecorder.Deliver(FPending.Memory, FPending.Size);
          FPending.Clear;
        end;
        Sleep(10);
      end;
    finally
      LOutput.Buffer := nil;
      LBuffer := nil;
      LSource := nil;
      CoUninitialize;
    end;
  except
    // Before it has started, Start records in the ordinary way instead. Later
    // on, the microphone was taken away; TAudioRecorder goes quiet as well.
  end;
  FStarted.SetEvent;
end;

{ TEchoFreeRecorder }

procedure TEchoFreeRecorder.Deliver(AData: Pointer; ASize: Integer);
var
  LStream: TMemoryStream;
begin
  if not Assigned(OnAudioData) then
    Exit;
  LStream := TMemoryStream.Create;
  LStream.WriteBuffer(AData^, ASize);
  OnAudioData(Self, LStream); // which frees it
end;

procedure TEchoFreeRecorder.Start;
var
  LCapture: TCaptureThread;
begin
  Stop;
  LCapture := TCaptureThread.Create(Self, SelectedDeviceID, SampleRate);
  FCapture := LCapture;
  LCapture.Start;
  LCapture.FStarted.WaitFor(START_TIMEOUT_MS);
  if LCapture.FWorking then
    Exit;
  FreeAndNil(FCapture);
  inherited;
end;

procedure TEchoFreeRecorder.Stop;
begin
  FreeAndNil(FCapture);
  inherited;
end;

function TEchoFreeRecorder.EchoRemoved: Boolean;
begin
  Result := Assigned(FCapture);
end;

end.
