unit ufrmTalk;

// Voice browser built on the Intelligence components: lists every voice from
// every text-to-speech provider that is configured, and speaks the memo text
// with the selected one.
//
// There is no per-engine code in the voice loading or speaking paths - both
// walk the provider registry. The three engines that are not built into the
// registry (the local Windows engine, Amazon Polly and Google) are registered
// here by the application itself, which is all it takes to make an engine a
// first-class provider.

interface

uses
  System.SysUtils,
  System.Types,
  System.Threading,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.IniFiles,
  System.ImageList,
  System.Generics.Collections,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.ListView.Types,
  FMX.ListView.Appearances,
  FMX.ListView.Adapters.Base,
  FMX.Memo.Types,
  FMX.Controls.Presentation,
  FMX.ScrollBox,
  FMX.Memo,
  FMX.Menus,
  FMX.ListView,
  FMX.StdCtrls,
  FMX.ImgList,
  uTTS,
  uTTS.GoogleSpeech,
  uGoogleSignIn,
  FMX.frmApiKeyStore,
  ApiKeyStore,
  Intelligence.Types,
  Intelligence.Providers,
  Intelligence.Connection,
  Intelligence.Speech
  ;

type
  // One row in the voice list: which provider it came from and which voice.
  TVoiceEntry = record
    Provider: string;
    VoiceId: string;
  end;

  TfrmTalk = class(TForm)
    lvVoices: TListView;
    Memo1: TMemo;
    btnTalk: TButton;
    ImageList: TImageList;
    MainMenu: TMainMenu;
    MenuItem1: TMenuItem;
    miExit: TMenuItem;
    miSettings: TMenuItem;
    miGoogleAuthenticate: TMenuItem;
    miAPIKeys: TMenuItem;
    StatusBar: TStatusBar;
    procedure FormCreate(Sender: TObject);
    procedure btnTalkClick(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure miGoogleAuthenticateClick(Sender: TObject);
  private
    { Private declarations }
    FKeyStore: TApiKeyStore;
    FlblStatus: TLabel;
    FSettings: TIniFile;
    FConnection: TIntelligenceConnection;
    FTTS: TIntelligenceTextToSpeech;
    FEntries: TList<TVoiceEntry>;
    FGoogleSignIn: TGoogleSignIn;
    procedure RegisterLocalProviders;
    procedure LoadVoices(const AProviders: TArray<string>);
    procedure HandleGoogleSignIn(const AProblem: string);
    function ImageIndexForProvider(const AProvider: string): Integer;
    procedure HandleFinishedPlaying(Sender: TObject);
    procedure HandleError(Sender: TObject; AException: Exception);
    procedure HandleBusyChanged(Sender: TObject);
  public
    { Public declarations }
  end;

var
  frmTalk: TfrmTalk;

implementation

{$R *.fmx}

uses
  {$IFDEF MSWINDOWS}
  uTTS.Windows.Engine, // local SAPI engine; Windows only
  {$ENDIF}
  uTTS.Amazon.Polly;

procedure TfrmTalk.FormCreate(Sender: TObject);
begin
  FKeyStore := TApiKeyStore.GetInstance;
  FSettings := TIniFile.Create(ChangeFileExt(ParamStr(0), '.ini'));
  FEntries := TList<TVoiceEntry>.Create;
  FlblStatus := TLabel.Create(StatusBar);
  FlblStatus.Align := TAlignLayout.Left;
  FlblStatus.Margins.Left := 10;
  StatusBar.AddObject(FlblStatus);

  RegisterLocalProviders;

  FConnection := TIntelligenceConnection.Create(Self);
  FTTS := TIntelligenceTextToSpeech.Create(Self);
  FTTS.Connection := FConnection;
  FTTS.AutoPlay := True; // synthesise and play, off the UI thread
  FTTS.OnFinishedPlaying := HandleFinishedPlaying;
  FTTS.OnError := HandleError;
  FTTS.OnBusyChanged := HandleBusyChanged;

  // Every provider that can speak - built-in or registered by this app.
  TTask.Run(
    procedure
    begin
      LoadVoices(TIntelligenceProviders.TextToSpeechProviderNames);
    end);
end;

procedure TfrmTalk.RegisterLocalProviders;
var
  LInfo: TIntelligenceProviderInfo;
  LSettings: TIniFile;
begin
  {$IFDEF MSWINDOWS}
  // The local SAPI engine: no key, no network. Windows only, so on other
  // platforms the provider simply is not offered.
  if not TIntelligenceProviders.IsRegistered('WindowsSpeech') then
  begin
    LInfo := Default(TIntelligenceProviderInfo);
    LInfo.Name := 'WindowsSpeech';
    LInfo.Capabilities := [icTextToSpeech];
    LInfo.TTSFactory :=
      function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
      begin
        Result := TWindowsSpeechService.Create;
      end;
    TIntelligenceProviders.RegisterProvider(LInfo);
  end;
  {$ENDIF}

  // Polly needs two credentials, so the factory reads the second one from
  // the store itself - keys still never leave the encrypted store.
  if not TIntelligenceProviders.IsRegistered('AmazonPolly') then
  begin
    LInfo := Default(TIntelligenceProviderInfo);
    LInfo.Name := 'AmazonPolly';
    LInfo.ApiKeyName := 'AWSAccessKey';
    LInfo.Capabilities := [icTextToSpeech];
    LInfo.ParamDefs := [TIntelligenceParamDef.Create('Region', 'AWSRegion', '', False)];
    LInfo.TTSFactory :=
      function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
      begin
        Result := TAmazonPollyService.Create(AApiKey,
          TApiKeyStore.GetInstance.LoadApiKey('AWSSecretKey'),
          AResolvedParams.Values['Region']);
      end;
    TIntelligenceProviders.RegisterProvider(LInfo);
  end;

  // Google uses OAuth: the refresh token lives in the ini file the service
  // is handed, and the client id doubles as the "key".
  if not TIntelligenceProviders.IsRegistered('GoogleSpeech') then
  begin
    LSettings := FSettings;
    LInfo := Default(TIntelligenceProviderInfo);
    LInfo.Name := 'GoogleSpeech';
    LInfo.ApiKeyName := 'google_clientid';
    LInfo.Capabilities := [icTextToSpeech];
    LInfo.TTSFactory :=
      function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
      begin
        Result := TGoogleSpeechService.Create(AApiKey,
          TApiKeyStore.GetInstance.LoadApiKey('google_clientsecret'),
          'ADUG Demo', '', LSettings);
      end;
    TIntelligenceProviders.RegisterProvider(LInfo);
  end;
end;

function TfrmTalk.ImageIndexForProvider(const AProvider: string): Integer;
begin
  // Keeps the original per-engine icons.
  if SameText(AProvider, 'WindowsSpeech') then
    Result := 0
  else if SameText(AProvider, 'OpenAI') then
    Result := 1
  else if SameText(AProvider, 'ElevenLabs') then
    Result := 2
  else if SameText(AProvider, 'MicrosoftSpeech') then
    Result := 3
  else if SameText(AProvider, 'AmazonPolly') then
    Result := 4
  else if SameText(AProvider, 'GoogleSpeech') then
    Result := 5
  else
    Result := -1;
end;

procedure TfrmTalk.LoadVoices(const AProviders: TArray<string>);
var
  LProvider: string;
  LConnection: TIntelligenceConnection;
  LTTS: TIntelligenceTextToSpeech;
  LVoices: TArray<TIntelligenceVoice>;
  LVoice: TIntelligenceVoice;
  LImageIndex: Integer;

  procedure QueueVoice(const AEntry: TVoiceEntry; const AName, ADetail: string;
    AImageIndex: Integer);
  begin
    TThread.Queue(nil,
      procedure
      var
        item: TListViewItem;
      begin
        item := lvVoices.Items.Add;
        item.ImageIndex := AImageIndex;
        // The row remembers which provider and voice it represents
        item.Tag := FEntries.Add(AEntry);
        item.Text := AName;
        item.Detail := ADetail;
        FlblStatus.Text := lvVoices.ItemCount.ToString + ' Voices listed';
      end);
  end;

begin
  for LProvider in AProviders do
  begin
    LConnection := TIntelligenceConnection.Create(nil);
    LTTS := TIntelligenceTextToSpeech.Create(nil);
    try
      LConnection.Provider := LProvider;
      LTTS.Connection := LConnection;
      try
        LVoices := LTTS.GetVoices;
      except
        Continue; // not configured, or the service is unreachable
      end;
      LImageIndex := ImageIndexForProvider(LProvider);
      for LVoice in LVoices do
      begin
        var LEntry: TVoiceEntry;
        LEntry.Provider := LProvider;
        LEntry.VoiceId := LVoice.Id;
        QueueVoice(LEntry, LVoice.Name,
          Trim(LVoice.Id + ' ' + LVoice.Gender), LImageIndex);
      end;
    finally
      LTTS.Free;
      LConnection.Free;
    end;
  end;
end;

procedure TfrmTalk.btnTalkClick(Sender: TObject);
var
  LEntry: TVoiceEntry;
begin
  if lvVoices.Selected = nil then
  begin
    FlblStatus.Text := 'Select a voice first.';
    Exit;
  end;
  LEntry := FEntries[(lvVoices.Selected as TListViewItem).Tag];
  // Point the connection at that voice's provider and speak - the component
  // synthesises and plays on a worker thread.
  FConnection.Provider := LEntry.Provider;
  FTTS.Voice := LEntry.VoiceId;
  FTTS.Speak(Memo1.Text);
end;

procedure TfrmTalk.HandleBusyChanged(Sender: TObject);
begin
  btnTalk.Enabled := not FTTS.Busy;
  if FTTS.Busy then
    FlblStatus.Text := 'Speaking with ' + FConnection.Provider + '...';
end;

procedure TfrmTalk.HandleFinishedPlaying(Sender: TObject);
begin
  FlblStatus.Text := 'Finished speaking.';
end;

procedure TfrmTalk.HandleError(Sender: TObject; AException: Exception);
begin
  FlblStatus.Text := 'Error: ' + AException.Message;
end;

procedure TfrmTalk.FormDestroy(Sender: TObject);
begin
  // FConnection/FTTS are owned by the form
  FreeAndNil(FGoogleSignIn);
  FreeAndNil(FEntries);
  FreeAndNil(FSettings);
end;

procedure TfrmTalk.FormResize(Sender: TObject);
begin
  lvVoices.Width := Width / 3;
  Memo1.Position.X := lvVoices.Width + lvVoices.Position.X + 10;
  Memo1.Width := Width - Memo1.Position.X - 20;
end;

procedure TfrmTalk.miAPIKeysClick(Sender: TObject);
var
  frmApiKeyStores : TfrmApiKeyStores;
begin
  frmApiKeyStores := TfrmApiKeyStores.Create(nil);
  try
    frmApiKeyStores.ShowModal;
  finally
    FreeAndNil(frmApiKeyStores)
  end;
end;

procedure TfrmTalk.miExitClick(Sender: TObject);
begin
  Application.Terminate;
end;

procedure TfrmTalk.miGoogleAuthenticateClick(Sender: TObject);
begin
  // It has to stay until the user comes back from the browser
  FreeAndNil(FGoogleSignIn);
  FGoogleSignIn := TGoogleSignIn.Create(FKeyStore.LoadApiKey('google_clientid'),
    FKeyStore.LoadApiKey('google_clientsecret'), FSettings, 7779);
  FGoogleSignIn.OnFinished :=
    procedure(AProblem: string)
    begin
      TThread.Queue(nil,
        procedure
        begin
          HandleGoogleSignIn(AProblem);
        end);
    end;
  FGoogleSignIn.Start;
  FlblStatus.Text := 'Sign in to Google in the browser.';
end;

procedure TfrmTalk.HandleGoogleSignIn(const AProblem: string);
var
  LEntry: TVoiceEntry;
begin
  if AProblem <> '' then
  begin
    FlblStatus.Text := AProblem;
    Exit;
  end;
  FlblStatus.Text := 'You are signed in to Google.';
  for LEntry in FEntries do
    if SameText(LEntry.Provider, 'GoogleSpeech') then
      Exit; // its voices are there already
  TTask.Run(
    procedure
    begin
      LoadVoices(['GoogleSpeech']);
    end);
end;

end.
