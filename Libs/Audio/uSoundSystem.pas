unit uSoundSystem;

// The microphone and the speakers of the system that a program runs on, for
// VCL, FMX and console programs alike. Ask TSoundSystem for them; the units it
// uses for that differ for each system.

interface

uses
  System.SysUtils,
  System.Classes,
  uAudioStream;

type
  ESoundSystem = class(Exception);

  // Data is for the handler to free
  TAudioDataEvent = procedure(Sender: TObject; Data: TMemoryStream) of object;
  TSoundProblemEvent = procedure(Sender: TObject; const AMessage: string) of object;

  // Records 16-bit mono PCM
  TSoundRecorder = class abstract
  private
    FOnAudioData: TAudioDataEvent;
    FOnProblem: TSoundProblemEvent;
  protected
    function GetSampleRate: Integer; virtual; abstract;
    procedure SetSampleRate(const Value: Integer); virtual; abstract;
  public
    procedure GetDeviceNames(AList: TStrings); virtual; abstract;
    // '' is the one that the system uses by default. Raises when there is none
    // with that name.
    procedure SelectDeviceByName(const AName: string); virtual; abstract;
    procedure Start; virtual; abstract;
    procedure Stop; virtual; abstract;
    // Whether the sound of the speakers is taken out, known after Start
    function EchoRemoved: Boolean; virtual;
    // Takes effect at the next Start
    property SampleRate: Integer read GetSampleRate write SetSampleRate;
    // Called in a thread of its own, about ten times a second
    property OnAudioData: TAudioDataEvent read FOnAudioData write FOnAudioData;
    // For what goes wrong after Start has returned, such as a user who does
    // not allow the microphone. Called in the main thread.
    property OnProblem: TSoundProblemEvent read FOnProblem write FOnProblem;
  end;

  TSoundSystem = class
  public
    // AEchoFree: for a program that talks and listens at once. It records in
    // the ordinary way when the system cannot do that; see EchoRemoved.
    class function CreateRecorder(AEchoFree: Boolean = False): TSoundRecorder;
    class function CreateOutput: IAudioStreamOutput;
    class procedure GetMicrophones(AList: TStrings);
  end;

implementation

{$IF Defined(MSWINDOWS)}
uses
  uAudioRecorder,
  uEchoFreeRecorder,
  uAudioStream.Windows;
{$ELSEIF Defined(MACOS)}
uses
  uSoundSystem.Apple; // iOS too
{$ENDIF}

const
  NOT_SUPPORTED = 'The microphone and streamed sound are not supported on this system yet';

function TSoundRecorder.EchoRemoved: Boolean;
begin
  Result := False;
end;

class function TSoundSystem.CreateRecorder(AEchoFree: Boolean): TSoundRecorder;
begin
{$IF Defined(MSWINDOWS)}
  if AEchoFree then
    Result := TEchoFreeRecorder.Create
  else
    Result := TAudioRecorder.Create;
{$ELSEIF Defined(MACOS)}
  Result := TAppleRecorder.Create(AEchoFree);
{$ELSE}
  raise ESoundSystem.Create(NOT_SUPPORTED);
{$ENDIF}
end;

class function TSoundSystem.CreateOutput: IAudioStreamOutput;
begin
{$IF Defined(MSWINDOWS)}
  Result := TWaveOutStream.Create;
{$ELSEIF Defined(MACOS)}
  Result := TAppleOutput.Create;
{$ELSE}
  raise ESoundSystem.Create(NOT_SUPPORTED);
{$ENDIF}
end;

class procedure TSoundSystem.GetMicrophones(AList: TStrings);
var
  LRecorder: TSoundRecorder;
begin
  LRecorder := CreateRecorder;
  try
    LRecorder.GetDeviceNames(AList);
  finally
    LRecorder.Free;
  end;
end;

end.
