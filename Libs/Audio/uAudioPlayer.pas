unit uAudioPlayer;

// Cross-platform audio playback behind a pluggable interface.
//
// The default player registered here is Windows-only (MCI via winmm, which
// handles mp3/wav/wma without DirectShow, VCL or FMX). To play audio on
// macOS, iOS or Android - or to use FMX's player on Windows - add
// uAudioPlayer.FMX to the project; its initialization replaces the default.
// Applications can register their own player the same way.
//
// PlayFile BLOCKS until playback finishes, so callers should run it on a
// worker thread. The Intelligence speech components do exactly that and
// deliver the completion event on the main thread.

interface

uses
  System.SysUtils,
  System.Classes;

type
  EAudioPlayerError = class(Exception);

  IAudioPlayer = interface
    ['{4B1D6E90-1C8A-4F2E-9E44-2C5B0A7D8E31}']
    // Plays the file and returns once playback has finished.
    procedure PlayFile(const AFileName: string);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

  TAudioPlayer = class
  private
    class var FPlayer: IAudioPlayer;
  public
    // Last registration wins, so a platform unit can override the default.
    class procedure RegisterPlayer(const APlayer: IAudioPlayer); static;
    class function CurrentPlayer: IAudioPlayer; static;
    class function IsAvailable: Boolean; static;
    // Blocking playback of a file.
    class procedure PlayFile(const AFileName: string); static;
    // Writes the stream to a temporary file (AExtension like 'mp3') and
    // plays it, removing the file afterwards.
    class procedure PlayStream(AStream: TStream; const AExtension: string); static;
    class procedure SaveStreamToFile(AStream: TStream; const AFileName: string); static;
  end;

implementation

uses
  System.IOUtils
{$IFDEF MSWINDOWS}
  , Winapi.Windows
  , Winapi.MMSystem
{$ENDIF}
  ;

{$IFDEF MSWINDOWS}
type
  // Uses the Media Control Interface: no DirectShow, no COM, no UI framework.
  TMCIAudioPlayer = class(TInterfacedObject, IAudioPlayer)
  private
    function SendCommand(const ACommand: string; out AError: string): Boolean;
  public
    procedure PlayFile(const AFileName: string);
    function SupportsFormat(const AExtension: string): Boolean;
    function Description: string;
  end;

function TMCIAudioPlayer.SendCommand(const ACommand: string; out AError: string): Boolean;
var
  LResult: MCIERROR;
  LBuffer: array[0..255] of Char;
begin
  AError := '';
  LResult := mciSendString(PChar(ACommand), nil, 0, 0);
  Result := LResult = 0;
  if not Result then
  begin
    if mciGetErrorString(LResult, @LBuffer[0], Length(LBuffer)) then
      AError := LBuffer
    else
      AError := 'MCI error ' + IntToStr(LResult);
  end;
end;

procedure TMCIAudioPlayer.PlayFile(const AFileName: string);
var
  LAlias: string;
  LError: string;
  LExt: string;
  LDevice: string;
begin
  if not TFile.Exists(AFileName) then
    raise EAudioPlayerError.CreateFmt('Audio file not found: %s', [AFileName]);
  // A unique alias keeps concurrent playbacks from colliding.
  LAlias := 'aud' + IntToStr(GetCurrentThreadId) + IntToStr(Random(100000));
  // Naming the right device up front avoids a failed open (which costs
  // roughly a second): wave files go to waveaudio, compressed ones to the
  // MPEG device.
  LExt := TPath.GetExtension(AFileName).ToLower;
  if LExt = '.wav' then
    LDevice := ' type waveaudio'
  else if (LExt = '.mp3') or (LExt = '.mp4') or (LExt = '.m4a') or (LExt = '.mpeg') then
    LDevice := ' type mpegvideo'
  else
    LDevice := ''; // let MCI work it out
  if not SendCommand(Format('open "%s"%s alias %s', [AFileName, LDevice, LAlias]), LError) then
    // Retry letting MCI infer the device before giving up
    if not SendCommand(Format('open "%s" alias %s', [AFileName, LAlias]), LError) then
      raise EAudioPlayerError.CreateFmt('Cannot play "%s": %s', [AFileName, LError]);
  try
    // 'wait' blocks until playback completes
    if not SendCommand(Format('play %s wait', [LAlias]), LError) then
      raise EAudioPlayerError.CreateFmt('Playback failed for "%s": %s', [AFileName, LError]);
  finally
    SendCommand('close ' + LAlias, LError);
  end;
end;

function TMCIAudioPlayer.SupportsFormat(const AExtension: string): Boolean;
var
  LExt: string;
begin
  LExt := AExtension.ToLower;
  if LExt.StartsWith('.') then
    LExt := LExt.Substring(1);
  Result := (LExt = 'mp3') or (LExt = 'wav') or (LExt = 'wma') or
            (LExt = 'mpeg') or (LExt = 'mp4') or (LExt = 'm4a');
end;

function TMCIAudioPlayer.Description: string;
begin
  Result := 'Windows MCI';
end;
{$ENDIF}

{ TAudioPlayer }

class procedure TAudioPlayer.RegisterPlayer(const APlayer: IAudioPlayer);
begin
  FPlayer := APlayer;
end;

class function TAudioPlayer.CurrentPlayer: IAudioPlayer;
begin
  Result := FPlayer;
end;

class function TAudioPlayer.IsAvailable: Boolean;
begin
  Result := Assigned(FPlayer);
end;

class procedure TAudioPlayer.PlayFile(const AFileName: string);
begin
  if not Assigned(FPlayer) then
    raise EAudioPlayerError.Create(
      'No audio player is registered for this platform. Add uAudioPlayer.FMX ' +
      'to the project (or register your own IAudioPlayer).');
  FPlayer.PlayFile(AFileName);
end;

class procedure TAudioPlayer.SaveStreamToFile(AStream: TStream; const AFileName: string);
var
  LFile: TFileStream;
  LPos: Int64;
begin
  LFile := TFileStream.Create(AFileName, fmCreate);
  try
    LPos := AStream.Position;
    try
      AStream.Position := 0;
      LFile.CopyFrom(AStream, AStream.Size);
    finally
      AStream.Position := LPos;
    end;
  finally
    LFile.Free;
  end;
end;

class procedure TAudioPlayer.PlayStream(AStream: TStream; const AExtension: string);
var
  LFileName, LExt: string;
begin
  LExt := AExtension;
  if LExt = '' then
    LExt := 'mp3';
  if not LExt.StartsWith('.') then
    LExt := '.' + LExt;
  LFileName := TPath.Combine(TPath.GetTempPath,
    'intelligence_' + TPath.GetGUIDFileName(False) + LExt);
  SaveStreamToFile(AStream, LFileName);
  try
    PlayFile(LFileName);
  finally
    try
      TFile.Delete(LFileName);
    except
      // a locked temp file is not worth failing the call over
    end;
  end;
end;

initialization
{$IFDEF MSWINDOWS}
  TAudioPlayer.RegisterPlayer(TMCIAudioPlayer.Create);
{$ENDIF}

end.
