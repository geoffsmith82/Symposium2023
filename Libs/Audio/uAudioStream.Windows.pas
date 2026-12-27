unit uAudioStream.Windows;

// Plays arriving sound with the Windows waveOut functions.

interface

uses
  Winapi.Windows,
  Winapi.MMSystem,
  System.SysUtils,
  System.Generics.Collections,
  uAudioStream;

type
  EAudioStreamError = class(Exception);

  TWaveOutStream = class(TInterfacedObject, IAudioStreamOutput)
  private type
    TBlock = class
      Header: TWaveHdr;
      Data: TBytes;
    end;
  private
    FHandle: HWAVEOUT;
    FBlocks: TObjectList<TBlock>; // handed to Windows, oldest first
    FPlayedBefore: Int64; // heard before the last Clear
    procedure Check(AResult: MMRESULT; const AAction: string);
    procedure ReleaseFinished;
    function DeviceBytes: Int64;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Open(ASampleRate: Integer);
    procedure Close;
    procedure Play(const AData: TBytes);
    procedure Clear;
    function PlayedBytes: Int64;
  end;

implementation

const
  BYTES_PER_SAMPLE = 2;

constructor TWaveOutStream.Create;
begin
  inherited Create;
  FBlocks := TObjectList<TBlock>.Create(True);
end;

destructor TWaveOutStream.Destroy;
begin
  if Assigned(FBlocks) then
    Close;
  FBlocks.Free;
  inherited;
end;

procedure TWaveOutStream.Check(AResult: MMRESULT; const AAction: string);
begin
  if AResult <> MMSYSERR_NOERROR then
    raise EAudioStreamError.CreateFmt('Could not %s the speaker (error %d)', [AAction, AResult]);
end;

procedure TWaveOutStream.Open(ASampleRate: Integer);
var
  LFormat: TWaveFormatEx;
  LHandle: HWAVEOUT;
begin
  Close;
  LFormat := Default(TWaveFormatEx);
  LFormat.wFormatTag := WAVE_FORMAT_PCM;
  LFormat.nChannels := 1;
  LFormat.nSamplesPerSec := ASampleRate;
  LFormat.wBitsPerSample := 8 * BYTES_PER_SAMPLE;
  LFormat.nBlockAlign := BYTES_PER_SAMPLE;
  LFormat.nAvgBytesPerSec := ASampleRate * BYTES_PER_SAMPLE;
  LHandle := 0;
  Check(waveOutOpen(@LHandle, WAVE_MAPPER, @LFormat, 0, 0, CALLBACK_NULL), 'open');
  FHandle := LHandle;
  FPlayedBefore := 0;
end;

procedure TWaveOutStream.Close;
begin
  if FHandle = 0 then
    Exit;
  Clear;
  waveOutClose(FHandle);
  FHandle := 0;
end;

// Windows is done with a block once it is marked, and they finish in order
procedure TWaveOutStream.ReleaseFinished;
begin
  while (FBlocks.Count > 0) and ((FBlocks[0].Header.dwFlags and WHDR_DONE) <> 0) do
  begin
    if waveOutUnprepareHeader(FHandle, @FBlocks[0].Header, SizeOf(TWaveHdr)) <> MMSYSERR_NOERROR then
      Exit; // still in use: try again next time
    FBlocks.Delete(0);
  end;
end;

procedure TWaveOutStream.Play(const AData: TBytes);
var
  LBlock: TBlock;
begin
  if (FHandle = 0) or (Length(AData) < BYTES_PER_SAMPLE) then
    Exit;
  ReleaseFinished;
  LBlock := TBlock.Create;
  try
    LBlock.Data := Copy(AData); // the caller may reuse its own
    LBlock.Header.lpData := PAnsiChar(@LBlock.Data[0]);
    LBlock.Header.dwBufferLength := Length(AData) and not (BYTES_PER_SAMPLE - 1);
    Check(waveOutPrepareHeader(FHandle, @LBlock.Header, SizeOf(TWaveHdr)), 'prepare');
    try
      Check(waveOutWrite(FHandle, @LBlock.Header, SizeOf(TWaveHdr)), 'play through');
    except
      waveOutUnprepareHeader(FHandle, @LBlock.Header, SizeOf(TWaveHdr));
      raise;
    end;
  except
    LBlock.Free;
    raise;
  end;
  FBlocks.Add(LBlock);
end;

procedure TWaveOutStream.Clear;
begin
  if FHandle = 0 then
    Exit;
  Inc(FPlayedBefore, DeviceBytes);
  waveOutReset(FHandle); // stops, marks every block done, and counts from 0 again
  ReleaseFinished;
end;

function TWaveOutStream.DeviceBytes: Int64;
var
  LTime: TMMTime;
begin
  LTime := Default(TMMTime);
  LTime.wType := TIME_SAMPLES;
  if (FHandle = 0) or (waveOutGetPosition(FHandle, @LTime, SizeOf(LTime)) <> MMSYSERR_NOERROR) then
    Exit(0);
  // A driver may answer in bytes instead
  if LTime.wType = TIME_BYTES then
    Result := LTime.cb
  else
    Result := Int64(LTime.sample) * BYTES_PER_SAMPLE;
end;

function TWaveOutStream.PlayedBytes: Int64;
begin
  Result := FPlayedBefore + DeviceBytes;
end;

end.
