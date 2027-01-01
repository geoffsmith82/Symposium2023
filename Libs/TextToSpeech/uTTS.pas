unit uTTS;

interface

uses
  System.Classes,
  System.SysUtils,
  System.IOUtils,
  System.Threading,
  System.Generics.Collections,
  uAIRequest
  ;

type
  TVoiceInfo = class
    VoiceName : string;
    VoiceGender : string;
    VoiceId: string;
  end;

  TSpeechStatus = (ssPlayStarting, ssPlayStopping);

  TSpeechErrorEvent = procedure(Sender: TObject; const AMessage: string) of object;

  // Shared with the background work of PlayText, which can outlive the speech
  // object for a moment
  ISpeechStop = interface
    ['{6E0B3D0F-5B0C-4C1E-9C0B-0C8F3F1F7A52}']
    procedure Stop;
    function Stopped: Boolean;
  end;

  TBaseTextToSpeech = class abstract(TAIService)
  private
    FStop: ISpeechStop;
    FPlaying: TList<ITask>;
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
    // Called on the main thread when PlayText could not make or play the
    // speech. OnFinishedPlaying is not called then.
    OnPlayError: TSpeechErrorEvent;
    constructor Create(const AResourceKey: string; const AHost: string);
    destructor Destroy; override;
    // Stops what PlayText is still doing, and waits for that. Nothing is
    // reported afterwards.
    procedure BeforeDestruction; override;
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

type
  TSpeechStop = class(TInterfacedObject, ISpeechStop)
  private
    FStopped: Boolean;
  public
    procedure Stop;
    function Stopped: Boolean;
  end;

procedure TSpeechStop.Stop;
begin
  FStopped := True;
end;

function TSpeechStop.Stopped: Boolean;
begin
  Result := FStopped;
end;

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
  FreeAndNil(FPlaying);
end;

// Not in Destroy: that of the descendants runs first, and frees what the
// background work is using
procedure TBaseTextToSpeech.BeforeDestruction;
var
  LTask: ITask;
begin
  if Assigned(FStop) then
    FStop.Stop;
  if Assigned(FPlaying) then
    for LTask in FPlaying do
      LTask.Wait;
  inherited;
end;

procedure TBaseTextToSpeech.PlayText(const text:string; const VoiceName: string = '');
var
  LTask : ITask;
  LOnError: TSpeechErrorEvent;
  LStop: ISpeechStop;
  I: Integer;
begin
  LOnError := OnPlayError;
  LStop := FStop;
  for I := FPlaying.Count - 1 downto 0 do
    if FPlaying[I].Status in [TTaskStatus.Completed, TTaskStatus.Canceled, TTaskStatus.Exception] then
      FPlaying.Delete(I);
  // Playback goes through the pluggable player (Windows MCI by default, or
  // FMX.Media on any platform when uAudioPlayer.FMX is in the project), so
  // this class no longer depends on DirectShow.
  LTask := TTask.Create(procedure ()
             var
               Stream: TMemoryStream;
               ErrorText: string;
               Before, Check: TFunc<Boolean>;
             begin
               Check := function: Boolean
                 begin
                   Result := LStop.Stopped;
                 end;
               try
                 Before := SetRequestCancelled(Check);
                 try
                   Stream := TextToSpeech(text, VoiceName);
                 finally
                   SetRequestCancelled(Before);
                 end;
                 if not Assigned(Stream) then
                   raise Exception.Create('The service returned no audio');
                 try
                   TAudioPlayer.PlayStream(Stream, FFormatExt, Check);
                 finally
                   FreeAndNil(Stream);
                 end;
               except
                 // Nobody waits for the task, so an error would go unseen
                 on E: Exception do
                 begin
                   ErrorText := E.Message;
                   if Assigned(LOnError) then
                     TThread.Queue(nil, procedure ()
                       begin
                         if not LStop.Stopped then
                           LOnError(nil, ErrorText);
                       end);
                   Exit;
                 end;
               end;
               TThread.Queue(nil, procedure ()
                 begin
                   if not LStop.Stopped and Assigned(OnFinishedPlaying) then
                     OnFinishedPlaying(nil);
                 end);
             end);
  FPlaying.Add(LTask);
  LTask.Start;
end;

constructor TBaseTextToSpeech.Create(const AResourceKey: string; const AHost: string);
begin
  inherited Create;
  FResourceKey := AResourceKey;
  FHost := AHost;
  FFormatExt := '.mp3';
  FVoicesInfo := TObjectList<TVoiceInfo>.Create(True);
  FStop := TSpeechStop.Create;
  FPlaying := TList<ITask>.Create;
end;

end.
