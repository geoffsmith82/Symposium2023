unit uAudioPlayer.FMX;

// Registers an FMX.Media-backed audio player, which works on Windows, macOS,
// iOS and Android. Add this unit to an FMX project to get playback on every
// platform; simply including it replaces the default player.
//
// Kept out of uAudioPlayer (and out of the Intelligence runtime package) so
// the core stays framework-neutral - a VCL or console app never links FMX.

interface

implementation

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.SyncObjs,
  FMX.Media,
  uAudioPlayer;

type
  TFMXAudioPlayer = class(TInterfacedObject, IAudioPlayer, IStoppableAudioPlayer)
  public
    procedure PlayFile(const AFileName: string);
    procedure PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

procedure TFMXAudioPlayer.PlayFile(const AFileName: string);
begin
  PlayFileUntil(AFileName, nil);
end;

procedure TFMXAudioPlayer.PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
var
  LMedia: TMediaPlayer;
  LDeadline: TDateTime;
begin
  if not TFile.Exists(AFileName) then
    raise EAudioPlayerError.CreateFmt('Audio file not found: %s', [AFileName]);
  LMedia := TMediaPlayer.Create(nil);
  try
    LMedia.FileName := AFileName;
    if LMedia.Media = nil then
      raise EAudioPlayerError.CreateFmt('No media support for "%s" on this platform',
        [AFileName]);
    LMedia.Play;
    // Contract is blocking playback (callers run this on a worker thread).
    // Duration is in 100-nanosecond units; add a margin for start-up latency.
    LDeadline := Now + ((LMedia.Duration / 10000000 + 5) / SecsPerDay);
    while (LMedia.State = TMediaState.Playing) and (Now < LDeadline) and
      not (Assigned(AStop) and AStop()) do
      Sleep(50);
    LMedia.Stop;
  finally
    LMedia.Free;
  end;
end;

function TFMXAudioPlayer.SupportsFormat(const AExtension: string): Boolean;
var
  LExt: string;
begin
  LExt := AExtension.ToLower;
  if LExt.StartsWith('.') then
    LExt := LExt.Substring(1);
  Result := (LExt = 'mp3') or (LExt = 'wav') or (LExt = 'm4a') or
            (LExt = 'aac') or (LExt = 'mp4') or (LExt = 'caf');
end;

function TFMXAudioPlayer.Description: string;
begin
  Result := 'FMX.Media';
end;

initialization
  TAudioPlayer.RegisterPlayer(TFMXAudioPlayer.Create);

end.
