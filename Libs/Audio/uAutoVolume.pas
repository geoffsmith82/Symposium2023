unit uAutoVolume;

// Brings a quiet microphone up to a normal level. Voice services ignore speech
// that is too quiet: Grok hears nothing with peaks of 1500, from 32767.

interface

uses
  System.SysUtils;

type
  TAutoVolume = class
  private
    FLoudest: Double; // recently, before it was made louder
    FGain: Double;
    FLevel: Integer;
  public
    constructor Create;
    // Changes 16-bit PCM in place. Never makes it quieter than it was.
    procedure Process(AData: Pointer; ASize: Integer);
    property Gain: Double read FGain;
    // The peak of the last piece after the change, from 0 to 100
    property Level: Integer read FLevel;
  end;

implementation

uses
  System.Math;

const
  TARGET_PEAK = 12000;
  MAX_GAIN = 12;
  // What is left of the loudest after each piece of 100 ms: a pause between
  // sentences changes little, half a minute of quiet speech is made up for
  DECAY = 0.985;

constructor TAutoVolume.Create;
begin
  inherited;
  // Starts as if speech had been very quiet, so that the first word is heard
  FLoudest := TARGET_PEAK / MAX_GAIN;
  FGain := MAX_GAIN;
end;

procedure TAutoVolume.Process(AData: Pointer; ASize: Integer);
var
  LSample: PSmallInt;
  LCount, LPeak, LNewPeak, LValue, I: Integer;
  LFrom, LGain: Double;
begin
  LCount := ASize div SizeOf(SmallInt);
  if LCount = 0 then
    Exit;
  LPeak := 0;
  LSample := AData;
  for I := 1 to LCount do
  begin
    LPeak := Max(LPeak, Abs(Integer(LSample^)));
    Inc(LSample);
  end;

  FLoudest := Max(LPeak, FLoudest * DECAY);
  LGain := EnsureRange(TARGET_PEAK / Max(FLoudest, 1), 1, MAX_GAIN);
  // Down at once, or a sudden loud word would be distorted; up gradually, or
  // there would be a click
  LFrom := Min(FGain, LGain);
  LNewPeak := 0;
  LSample := AData;
  for I := 1 to LCount do
  begin
    LValue := EnsureRange(Round(LSample^ * (LFrom + (LGain - LFrom) * I / LCount)), -32768, 32767);
    LSample^ := LValue;
    LNewPeak := Max(LNewPeak, Abs(LValue));
    Inc(LSample);
  end;
  FGain := LGain;
  FLevel := LNewPeak * 100 div 32768;
end;

end.
