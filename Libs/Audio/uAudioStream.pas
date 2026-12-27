unit uAudioStream;

// Sound that is played while it is still arriving. uAudioPlayer plays complete
// files; this is for speech that comes in small pieces and may be cut short.

interface

uses
  System.SysUtils;

type
  // All sound is 16-bit mono PCM. Call from one thread only.
  IAudioStreamOutput = interface
    ['{5B0B7A0E-6C0F-4F0B-9A57-2C1E6B1B7D21}']
    procedure Open(ASampleRate: Integer);
    procedure Close;
    // Adds sound behind what is still waiting to be played
    procedure Play(const AData: TBytes);
    // Goes quiet at once and forgets what has not been played
    procedure Clear;
    // How much has been heard since Open. What Clear threw away is not counted.
    function PlayedBytes: Int64;
  end;

implementation

end.
