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

  // A player that can also be stopped. Implement it when your player can.
  IStoppableAudioPlayer = interface(IAudioPlayer)
    ['{0C0D2E0B-6B4F-4B0E-8F0B-5E3A4C7D9A12}']
    // The same as PlayFile, but ends early when AStop returns True. It is asked
    // several times a second, in the thread that called this.
    procedure PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
  end;

  TAudioPlayer = class
  private
    class var FPlayer: IAudioPlayer;
  public
    // Last registration wins, so a platform unit can override the default.
    class procedure RegisterPlayer(const APlayer: IAudioPlayer); static;
    class function CurrentPlayer: IAudioPlayer; static;
    class function IsAvailable: Boolean; static;
    // Blocking playback of a file. Ends early when AStop returns True, unless
    // the registered player cannot be stopped.
    class procedure PlayFile(const AFileName: string; const AStop: TFunc<Boolean> = nil); static;
    // Writes the stream to a temporary file (AExtension like 'mp3') and
    // plays it, removing the file afterwards.
    class procedure PlayStream(AStream: TStream; const AExtension: string;
      const AStop: TFunc<Boolean> = nil); static;
    class procedure SaveStreamToFile(AStream: TStream; const AFileName: string); static;
  end;

implementation

uses
  System.IOUtils
{$IFDEF MSWINDOWS}
  , Winapi.Windows
  , Winapi.Messages
  , Winapi.MMSystem
{$ENDIF}
  ;

{$IFDEF MSWINDOWS}
type
  // Uses the Media Control Interface: no DirectShow, no COM, no UI framework.
  TMCIAudioPlayer = class(TInterfacedObject, IAudioPlayer, IStoppableAudioPlayer)
  private
    procedure PlayUntil(const AAlias: string; const AStop: TFunc<Boolean>);
    function SendCommand(const ACommand: string; out AError: string): Boolean;
  public
    procedure PlayFile(const AFileName: string);
    procedure PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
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
begin
  PlayFileUntil(AFileName, nil);
end;

// Starts the playback, and returns when it has ended or AStop says so
procedure TMCIAudioPlayer.PlayUntil(const AAlias: string; const AStop: TFunc<Boolean>);
const
  STEP = 50;
var
  LError: string;
  LMsg: TMsg;
  LStatus: TMCI_Status_Parms;
begin
  if not SendCommand('play ' + AAlias, LError) then
    raise EAudioPlayerError.Create(LError);
  repeat
    if AStop() then
    begin
      SendCommand('stop ' + AAlias, LError);
      Exit;
    end;
    // The MPEG device has a window in this thread, which needs its messages
    MsgWaitForMultipleObjects(0, nil^, False, STEP, QS_ALLINPUT);
    while PeekMessage(LMsg, 0, 0, 0, PM_REMOVE) do
      DispatchMessage(LMsg);
    LStatus := Default(TMCI_Status_Parms);
    LStatus.dwItem := MCI_STATUS_MODE;
  until (mciSendCommand(mciGetDeviceID(PChar(AAlias)), MCI_STATUS, MCI_STATUS_ITEM,
    DWORD_PTR(@LStatus)) <> 0) or (LStatus.dwReturn <> MCI_MODE_PLAY);
end;

procedure TMCIAudioPlayer.PlayFileUntil(const AFileName: string; const AStop: TFunc<Boolean>);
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
    try
      // Not in the main thread, where PlayUntil would handle the messages of
      // the whole program
      if Assigned(AStop) and (GetCurrentThreadId <> MainThreadID) then
        PlayUntil(LAlias, AStop)
      // 'wait' blocks until playback completes
      else if not SendCommand(Format('play %s wait', [LAlias]), LError) then
        raise EAudioPlayerError.Create(LError);
    except
      on E: EAudioPlayerError do
        raise EAudioPlayerError.CreateFmt('Playback failed for "%s": %s', [AFileName, E.Message]);
    end;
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

class procedure TAudioPlayer.PlayFile(const AFileName: string; const AStop: TFunc<Boolean>);
var
  LStoppable: IStoppableAudioPlayer;
begin
  if not Assigned(FPlayer) then
    raise EAudioPlayerError.Create(
      'No audio player is registered for this platform. Add uAudioPlayer.FMX ' +
      'to the project (or register your own IAudioPlayer).');
  if Assigned(AStop) and Supports(FPlayer, IStoppableAudioPlayer, LStoppable) then
    LStoppable.PlayFileUntil(AFileName, AStop)
  else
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

class procedure TAudioPlayer.PlayStream(AStream: TStream; const AExtension: string;
  const AStop: TFunc<Boolean>);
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
    PlayFile(LFileName, AStop);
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
