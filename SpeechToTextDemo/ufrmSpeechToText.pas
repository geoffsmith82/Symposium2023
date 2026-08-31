unit ufrmSpeechToText;

// Simple FMX speech-to-text demo built on the Intelligence components.
//
// Pick an audio file, optionally play it (cross-platform, via the pluggable
// audio player), then transcribe it. There is no provider-specific code: the
// provider list comes from the registry and the key is resolved from the
// encrypted key store.

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.IOUtils,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.ListBox,
  FMX.Memo.Types,
  FMX.ScrollBox,
  FMX.Memo,
  FMX.Layouts,
  FMX.Controls.Presentation,
  Intelligence.Types,
  Intelligence.Providers,
  Intelligence.Connection,
  Intelligence.Speech;

type
  TfrmSpeechToText = class(TForm)
    lytTop: TLayout;
    lblProvider: TLabel;
    cboProvider: TComboBox;
    btnBrowse: TButton;
    edtFile: TEdit;
    lytButtons: TLayout;
    btnPlay: TButton;
    btnTranscribe: TButton;
    mmoTranscript: TMemo;
    lblStatus: TLabel;
    OpenDialog: TOpenDialog;
    procedure FormCreate(Sender: TObject);
    procedure cboProviderChange(Sender: TObject);
    procedure btnBrowseClick(Sender: TObject);
    procedure btnPlayClick(Sender: TObject);
    procedure btnTranscribeClick(Sender: TObject);
  private
    FConnection: TIntelligenceConnection;
    FSTT: TIntelligenceSpeechToText;
    procedure HandleTranscription(Sender: TObject; const AFileName, ATranscript: string);
    procedure HandleError(Sender: TObject; AException: Exception);
    procedure HandleBusyChanged(Sender: TObject);
    procedure ShowSupportedFormats;
  end;

var
  frmSpeechToText: TfrmSpeechToText;

implementation

{$R *.fmx}

uses
  System.Threading,
  uAudioPlayer;

procedure TfrmSpeechToText.FormCreate(Sender: TObject);
var
  LName: string;
begin
  FConnection := TIntelligenceConnection.Create(Self);
  FSTT := TIntelligenceSpeechToText.Create(Self);
  FSTT.Connection := FConnection;
  FSTT.OnTranscription := HandleTranscription;
  FSTT.OnError := HandleError;
  FSTT.OnBusyChanged := HandleBusyChanged;

  // Only providers that can actually transcribe
  cboProvider.Items.Clear;
  for LName in TIntelligenceProviders.SpeechToTextProviderNames do
    cboProvider.Items.Add(LName);
  if cboProvider.Items.Count > 0 then
  begin
    cboProvider.ItemIndex := 0;
    cboProviderChange(nil);
  end;

  lblStatus.Text := 'Audio player: ' + TAudioPlayer.CurrentPlayer.Description;
end;

procedure TfrmSpeechToText.cboProviderChange(Sender: TObject);
begin
  if cboProvider.ItemIndex < 0 then
    Exit;
  FConnection.Provider := cboProvider.Items[cboProvider.ItemIndex];
  ShowSupportedFormats;
end;

procedure TfrmSpeechToText.ShowSupportedFormats;
var
  LFormats: TStringList;
begin
  LFormats := TStringList.Create;
  try
    try
      FSTT.GetSupportedFormats(LFormats);
      LFormats.Delimiter := ' ';
      lblStatus.Text := FConnection.Provider + ' accepts: ' + LFormats.DelimitedText;
    except
      on E: Exception do
        // Typically a missing API key - say so rather than looking broken
        lblStatus.Text := E.Message;
    end;
  finally
    LFormats.Free;
  end;
end;

procedure TfrmSpeechToText.btnBrowseClick(Sender: TObject);
begin
  OpenDialog.Filter := 'Audio files|*.mp3;*.wav;*.m4a;*.mp4;*.mpeg;*.mpga;*.webm|All files|*.*';
  if OpenDialog.Execute then
    edtFile.Text := OpenDialog.FileName;
end;

procedure TfrmSpeechToText.btnPlayClick(Sender: TObject);
var
  LFile: string;
begin
  LFile := edtFile.Text;
  if not TFile.Exists(LFile) then
  begin
    lblStatus.Text := 'Choose an audio file first.';
    Exit;
  end;
  lblStatus.Text := 'Playing...';
  btnPlay.Enabled := False;
  // Playback blocks until the audio ends, so keep it off the UI thread.
  TTask.Run(
    procedure
    var
      LError: string;
    begin
      LError := '';
      try
        TAudioPlayer.PlayFile(LFile);
      except
        on E: Exception do
          LError := E.Message;
      end;
      TThread.Queue(nil,
        procedure
        begin
          btnPlay.Enabled := True;
          if LError <> '' then
            lblStatus.Text := 'Playback failed: ' + LError
          else
            lblStatus.Text := 'Finished playing.';
        end);
    end);
end;

procedure TfrmSpeechToText.btnTranscribeClick(Sender: TObject);
begin
  if not TFile.Exists(edtFile.Text) then
  begin
    lblStatus.Text := 'Choose an audio file first.';
    Exit;
  end;
  mmoTranscript.Text := '';
  // Asynchronous: returns immediately, events arrive on the main thread
  FSTT.Transcribe(edtFile.Text);
end;

procedure TfrmSpeechToText.HandleBusyChanged(Sender: TObject);
begin
  btnTranscribe.Enabled := not FSTT.Busy;
  cboProvider.Enabled := not FSTT.Busy;
  if FSTT.Busy then
    lblStatus.Text := 'Transcribing with ' + FConnection.Provider + '...';
end;

procedure TfrmSpeechToText.HandleTranscription(Sender: TObject;
  const AFileName, ATranscript: string);
begin
  mmoTranscript.Text := ATranscript;
  lblStatus.Text := Format('Transcribed %s (%d characters)',
    [TPath.GetFileName(AFileName), ATranscript.Length]);
end;

procedure TfrmSpeechToText.HandleError(Sender: TObject; AException: Exception);
begin
  lblStatus.Text := 'Error: ' + AException.Message;
end;

end.
