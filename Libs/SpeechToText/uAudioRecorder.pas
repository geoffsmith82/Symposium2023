unit uAudioRecorder;

interface
uses
  Classes,
  Windows,
  MMSystem,
  SysUtils
  ;
type
  TAudioDataEvent = procedure(Sender: TObject; Data: TMemoryStream) of object;
  TAudioDevice = record
    DeviceID: UINT;
    DeviceName: string;
    DeviceDescription: string;
  end;

  TAudioDevices = array of TAudioDevice;

  TAudioRecorder = class
  private
    FSelectedDeviceID: UINT;
    FWaveFormat: TWaveFormatEx;
    FHandle: HWAVEIN;
    FStopping: Boolean; // read by the callback thread
    FBuffer: array[0..1] of TWaveHdr;
    FStream: TMemoryStream;
    FOnAudioData: TAudioDataEvent;
    procedure AllocateBuffer(var Buf: TWaveHdr);
    procedure FreeBuffer(var Buf: TWaveHdr);
    procedure ProcessBuffer(const Buffer: TWaveHdr);
    function GetSampleRate: Integer;
    procedure SetSampleRate(const Value: Integer);
  protected
    property SelectedDeviceID: UINT read FSelectedDeviceID;
  public
    constructor Create;
    destructor Destroy; override;
    function GetAvailableDevices: TAudioDevices;
    procedure SelectDevice(DeviceID: UINT);
    // '' is the one that Windows uses by default. Raises when there is none
    // with that name.
    procedure SelectDeviceByName(const AName: string);
    procedure GetDeviceNames(AList: TStrings);
    procedure Start; virtual;
    procedure Stop; virtual;
    // Takes effect at the next Start
    property SampleRate: Integer read GetSampleRate write SetSampleRate;
    property OnAudioData: TAudioDataEvent read FOnAudioData write FOnAudioData;
  end;

implementation


procedure WaveInCallback(hwi: HWAVEIN; uMsg: UINT; dwInstance, dwParam1, dwParam2: DWORD_PTR); stdcall;
var
  Recorder: TAudioRecorder;
begin
  if uMsg = WIM_DATA then
  begin
    Recorder := TAudioRecorder(dwInstance);
    // Here you process the data from the buffer. For example:
    Recorder.ProcessBuffer(TWaveHdr(Pointer(dwParam1)^));

    // Re-add the buffer to continue recording. While stopping, waveInReset is
    // handing the buffers back so they can be released.
    if not Recorder.FStopping then
      waveInAddBuffer(hwi, PWaveHdr(dwParam1), sizeof(TWaveHdr));
  end;
end;

procedure TAudioRecorder.ProcessBuffer(const Buffer: TWaveHdr);
var
  stream : TMemoryStream;
begin
  if Assigned(FOnAudioData) and (Buffer.dwBytesRecorded > 0) then
  begin
    stream := TMemoryStream.Create;
    stream.WriteBuffer(Buffer.lpData^, Buffer.dwBytesRecorded);
    FOnAudioData(Self, Stream);
  end;
  // Here, you could also trigger an event to notify the main application
  // that there's new data, if needed.
end;

constructor TAudioRecorder.Create;
begin
  FStream := TMemoryStream.Create;
  FHandle := 0;
  with FWaveFormat do
  begin
    wFormatTag := WAVE_FORMAT_PCM;
    nChannels := 1;
    nSamplesPerSec := 16000;
    wBitsPerSample := 16;
    nBlockAlign := nChannels * wBitsPerSample div 8;
    nAvgBytesPerSec := nSamplesPerSec * nBlockAlign;
    cbSize := 0;
  end;
  FSelectedDeviceID := WAVE_MAPPER; // Default to system default audio device
end;

destructor TAudioRecorder.Destroy;
begin
  Stop;
  FStream.Free;
  inherited;
end;
function TAudioRecorder.GetSampleRate: Integer;
begin
  Result := FWaveFormat.nSamplesPerSec;
end;

procedure TAudioRecorder.SetSampleRate(const Value: Integer);
begin
  FWaveFormat.nSamplesPerSec := Value;
  FWaveFormat.nAvgBytesPerSec := FWaveFormat.nSamplesPerSec * FWaveFormat.nBlockAlign;
end;

procedure TAudioRecorder.SelectDevice(DeviceID: UINT);
begin
  FSelectedDeviceID := DeviceID;
end;

procedure TAudioRecorder.SelectDeviceByName(const AName: string);
var
  LDevice: TAudioDevice;
begin
  if AName = '' then
  begin
    SelectDevice(WAVE_MAPPER);
    Exit;
  end;
  for LDevice in GetAvailableDevices do
    if SameText(LDevice.DeviceName, AName) then
    begin
      SelectDevice(LDevice.DeviceID);
      Exit;
    end;
  raise Exception.CreateFmt('there is no "%s"', [AName]);
end;

procedure TAudioRecorder.GetDeviceNames(AList: TStrings);
var
  LDevice: TAudioDevice;
begin
  AList.Clear;
  for LDevice in GetAvailableDevices do
    AList.Add(LDevice.DeviceName);
end;

function TAudioRecorder.GetAvailableDevices: TAudioDevices;
var
  NumDevices, i: UINT;
  Caps: TWaveInCaps;
begin
  NumDevices := waveInGetNumDevs;  // Get the number of audio input devices.
  SetLength(Result, NumDevices);
  if NumDevices = 0 then
    Exit; // NumDevices is unsigned, so NumDevices - 1 would wrap around

  for i := 0 to NumDevices - 1 do
  begin
    if waveInGetDevCaps(i, @Caps, SizeOf(Caps)) = MMSYSERR_NOERROR then
    begin
      Result[i].DeviceID := i;
      Result[i].DeviceName := Caps.szPname;
      Result[i].DeviceDescription := Format('Channels: %d', [Caps.wChannels]);
    end;
  end;
end;
procedure TAudioRecorder.AllocateBuffer(var Buf: TWaveHdr);
var
  mmResult: UINT;
  BufferSize: Integer;
begin
  BufferSize := FWaveFormat.nSamplesPerSec div 10 * FWaveFormat.nBlockAlign; // 100 ms
  GetMem(Buf.lpData, BufferSize);
  Buf.dwBufferLength := BufferSize;
  Buf.dwFlags := 0;

  mmResult := waveInPrepareHeader(FHandle, @Buf, SizeOf(TWaveHdr));
  if mmResult <> MMSYSERR_NOERROR then
    raise Exception.CreateFmt('Error preparing buffer header: %d', [mmResult]);

end;

// Needs the device to be open still. This is clean-up, so it does not raise: a
// buffer the driver refuses to release is leaked rather than freed under it.
procedure TAudioRecorder.FreeBuffer(var Buf: TWaveHdr);
begin
  if Buf.lpData <> nil then
  begin
    if waveInUnprepareHeader(FHandle, @Buf, SizeOf(TWaveHdr)) = MMSYSERR_NOERROR then
      FreeMem(Buf.lpData);
    Buf.lpData := nil;
  end;
end;

procedure TAudioRecorder.Start;
var
  mmResult: UINT;
begin
  Stop; // starting twice would otherwise orphan the open device
  FStopping := False;
  mmResult := waveInOpen(@FHandle, FSelectedDeviceID, @FWaveFormat, DWORD_PTR(@WaveInCallback), DWORD_PTR(Self), CALLBACK_FUNCTION);
  if mmResult <> MMSYSERR_NOERROR then
  begin
    FHandle := 0;
    raise Exception.CreateFmt('Error initializing audio device: %d', [mmResult]);
  end;
  AllocateBuffer(FBuffer[0]);
  AllocateBuffer(FBuffer[1]);


  mmResult := waveInAddBuffer(FHandle, @FBuffer[0], sizeof(TWaveHdr));
  if mmResult <> MMSYSERR_NOERROR then
  begin
    Stop;
    raise Exception.CreateFmt('Error adding buffer to device: %d', [mmResult]);
  end;
  mmResult := waveInAddBuffer(FHandle, @FBuffer[1], sizeof(TWaveHdr));
  if mmResult <> MMSYSERR_NOERROR then
  begin
    Stop;
    raise Exception.CreateFmt('Error adding buffer to device: %d', [mmResult]);
  end;
  mmResult := waveInStart(FHandle);
  if mmResult <> MMSYSERR_NOERROR then
  begin
    Stop;
    raise Exception.CreateFmt('Error starting recording: %d', [mmResult]);
  end;
end;


procedure TAudioRecorder.Stop;
begin
  if FHandle <> 0 then
  begin
    FStopping := True;
    waveInStop(FHandle);
    // Order matters: reset returns the queued buffers, they can then be
    // released, and only after that will the device close.
    waveInReset(FHandle);
    FreeBuffer(FBuffer[0]);
    FreeBuffer(FBuffer[1]);
    waveInClose(FHandle);
    FHandle := 0;
  end;
end;
end.

