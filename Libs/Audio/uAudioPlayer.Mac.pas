unit uAudioPlayer.Mac;

// Registers an NSSound-backed audio player for macOS. Add this unit to a
// macOS project instead of uAudioPlayer.FMX.
//
// Why not FMX.Media on macOS? FMX.Media links the AVRouting framework, which
// is absent from a default Delphi macOS SDK import (only ~30 frameworks are
// copied), so the link fails with
//   ld: file not found: /System/Library/Frameworks/AVRouting.framework/...
// NSSound needs only AppKit, which every macOS SDK import includes, and it
// plays the same formats the TTS providers return.

interface

implementation

{$IFDEF MACOS}
uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.DateUtils,
  System.Math,
  Macapi.ObjectiveC,
  Macapi.Foundation,
  Macapi.AppKit,
  Macapi.Helpers,
  uAudioPlayer;

type
  TMacAudioPlayer = class(TInterfacedObject, IAudioPlayer, IStoppableAudioPlayer)
  public
    procedure PlayFile(const AFileName: string);
    procedure PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

procedure TMacAudioPlayer.PlayFile(const AFileName: string);
begin
  PlayFileUntil(AFileName, nil);
end;

procedure TMacAudioPlayer.PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
var
  LSound: NSSound;
  LDeadline: TDateTime;
begin
  if not TFile.Exists(AFileName) then
    raise EAudioPlayerError.CreateFmt('Audio file not found: %s', [AFileName]);
  LSound := TNSSound.Wrap(TNSSound.Alloc.initWithContentsOfFile(
    StrToNSStr(AFileName), True));
  if LSound = nil then
    raise EAudioPlayerError.CreateFmt('Cannot play "%s": unsupported audio',
      [AFileName]);
  try
    if not LSound.play then
      raise EAudioPlayerError.CreateFmt('Playback failed for "%s"', [AFileName]);
    // The contract is blocking playback (callers run this on a worker
    // thread). Duration is in seconds; allow a margin for start-up latency.
    LDeadline := IncSecond(Now, Ceil(LSound.duration) + 5);
    while LSound.isPlaying and (Now < LDeadline) and
      not (Assigned(AStop) and AStop()) do
      Sleep(50);
    LSound.stop;
  finally
    LSound.release;
  end;
end;

function TMacAudioPlayer.SupportsFormat(const AExtension: string): Boolean;
var
  LExt: string;
begin
  LExt := AExtension.ToLower;
  if LExt.StartsWith('.') then
    LExt := LExt.Substring(1);
  // The formats NSSound handles via Core Audio
  Result := (LExt = 'mp3') or (LExt = 'wav') or (LExt = 'm4a') or
            (LExt = 'aac') or (LExt = 'aiff') or (LExt = 'caf');
end;

function TMacAudioPlayer.Description: string;
begin
  Result := 'macOS NSSound';
end;

initialization
  TAudioPlayer.RegisterPlayer(TMacAudioPlayer.Create);
{$ENDIF}

end.
