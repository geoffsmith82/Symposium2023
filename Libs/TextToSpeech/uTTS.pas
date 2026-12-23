unit uTTS;

interface

uses
  System.Classes,
  System.SysUtils,
  System.IOUtils,
  System.Threading,
  System.Generics.Collections
  ;

type
  TVoiceInfo = class
    VoiceName : string;
    VoiceGender : string;
    VoiceId: string;
  end;

  TSpeechStatus = (ssPlayStarting, ssPlayStopping);

  TBaseTextToSpeech = class abstract
  strict protected
    FVoicesInfo : TObjectList<TVoiceInfo>;
    function GetVoices: TObjectList<TVoiceInfo>; virtual; abstract;
  protected
    FDefaultVoice: String;
    FFormatExt : string;
    FResourceKey: string;
    FApplicationName: string;
    FHost: string;
    // Raises for a reply other than 2xx, whose body is a message, not audio
    procedure CheckStatus(AStatusCode: Integer; const AStatusText, ABody: string);
  public
    OnFinishedPlaying:  TNotifyEvent;
    constructor Create(const AResourceKey: string; const AHost: string);
    destructor Destroy; override;
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; virtual; abstract;
    procedure PlayText(const text:string; const VoiceName: string = '');
  public
    property Voices: TObjectList<TVoiceInfo> read GetVoices;
    property DefaultVoice: String read FDefaultVoice;
    // File extension of the audio this service produces, e.g. '.mp3'
    property FormatExt: string read FFormatExt;
  end;

implementation

uses
  uAudioPlayer;

{ TBaseSpeech }

procedure TBaseTextToSpeech.CheckStatus(AStatusCode: Integer; const AStatusText, ABody: string);
begin
  if (AStatusCode < 200) or (AStatusCode > 299) then
    raise Exception.CreateFmt('%s: %d %s %s', [ClassName, AStatusCode, AStatusText, ABody]);
end;

destructor TBaseTextToSpeech.Destroy;
begin
  inherited;
  FreeAndNil(FVoicesInfo);
end;

procedure TBaseTextToSpeech.PlayText(const text:string; const VoiceName: string = '');
var
  LTask : ITask;
begin
  // Playback goes through the pluggable player (Windows MCI by default, or
  // FMX.Media on any platform when uAudioPlayer.FMX is in the project), so
  // this class no longer depends on DirectShow.
  LTask := TTask.Create(procedure ()
             var
               Stream: TMemoryStream;
             begin
               Stream := TextToSpeech(text, VoiceName);
               if not Assigned(Stream) then
                 Exit;
               try
                 TAudioPlayer.PlayStream(Stream, FFormatExt);
               finally
                 FreeAndNil(Stream);
               end;
               TThread.Queue(nil, procedure ()
                 begin
                   if Assigned(OnFinishedPlaying) then
                     OnFinishedPlaying(nil);
                 end);
             end).Start;
end;

constructor TBaseTextToSpeech.Create(const AResourceKey: string; const AHost: string);
begin
  FResourceKey := AResourceKey;
  FHost := AHost;
  FFormatExt := '.mp3';
  FVoicesInfo := TObjectList<TVoiceInfo>.Create(True);
end;

end.
