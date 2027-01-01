unit ufrmLiveSpeech;

// Writes down what is said, with TIntelligenceLiveSpeechToText. Nothing in
// here is about any provider in particular.

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Classes,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Intelligence.Connection,
  Intelligence.LiveSpeechToText;

type
  TfrmLiveSpeech = class(TForm)
    pnlSettings: TPanel;
    lblProvider: TLabel;
    cbProvider: TComboBox;
    lblModel: TLabel;
    cbModel: TComboBox;
    lblLanguage: TLabel;
    cbLanguage: TComboBox;
    lblMicrophone: TLabel;
    cbMicrophone: TComboBox;
    pbLevel: TProgressBar;
    tmrLevel: TTimer;
    btnListen: TButton;
    chkMute: TCheckBox;
    lblStatus: TLabel;
    mmoText: TMemo;
    lblPartial: TLabel;
    IntelligenceConnection1: TIntelligenceConnection;
    IntelligenceLiveSpeechToText1: TIntelligenceLiveSpeechToText;
    procedure FormCreate(Sender: TObject);
    procedure cbProviderChange(Sender: TObject);
    procedure btnListenClick(Sender: TObject);
    procedure chkMuteClick(Sender: TObject);
    procedure tmrLevelTimer(Sender: TObject);
    procedure IntelligenceLiveSpeechToText1Started(Sender: TObject);
    procedure IntelligenceLiveSpeechToText1Stopped(Sender: TObject);
    procedure IntelligenceLiveSpeechToText1PartialText(Sender: TObject; const AText: string);
    procedure IntelligenceLiveSpeechToText1Text(Sender: TObject; const AText: string);
    procedure IntelligenceLiveSpeechToText1Error(Sender: TObject; AException: Exception);
  private
    FFailed: Boolean;
    procedure UpdateControls;
  end;

var
  frmLiveSpeech: TfrmLiveSpeech;

implementation

{$R *.dfm}

const
  WINDOWS_DEFAULT = 'Windows default';

procedure TfrmLiveSpeech.FormCreate(Sender: TObject);
begin
  TIntelligenceLiveSpeechToText.GetProviderNames(cbProvider.Items);
  cbProvider.ItemIndex := cbProvider.Items.IndexOf(IntelligenceConnection1.Provider);
  cbProviderChange(nil);

  TIntelligenceLiveSpeechToText.GetMicrophones(cbMicrophone.Items);
  cbMicrophone.Items.Insert(0, WINDOWS_DEFAULT);
  cbMicrophone.ItemIndex := 0;
  UpdateControls;
end;

procedure TfrmLiveSpeech.cbProviderChange(Sender: TObject);
begin
  IntelligenceConnection1.Provider := cbProvider.Text;
  IntelligenceLiveSpeechToText1.GetModels(cbModel.Items);
  cbModel.ItemIndex := 0;
end;

procedure TfrmLiveSpeech.btnListenClick(Sender: TObject);
begin
  if IntelligenceLiveSpeechToText1.State <> lssStopped then
  begin
    IntelligenceLiveSpeechToText1.Stop;
    lblStatus.Caption := 'Waiting for the last text...';
    UpdateControls;
    Exit;
  end;
  IntelligenceLiveSpeechToText1.Model := cbModel.Text;
  IntelligenceLiveSpeechToText1.Language := Trim(cbLanguage.Text);
  if cbMicrophone.ItemIndex > 0 then
    IntelligenceLiveSpeechToText1.Microphone := cbMicrophone.Text
  else
    IntelligenceLiveSpeechToText1.Microphone := '';
  IntelligenceLiveSpeechToText1.Start;
  FFailed := False;
  lblStatus.Caption := 'Connecting. You can start talking already.';
  UpdateControls;
end;

procedure TfrmLiveSpeech.IntelligenceLiveSpeechToText1Started(Sender: TObject);
begin
  lblStatus.Caption := 'Listening.';
end;

procedure TfrmLiveSpeech.IntelligenceLiveSpeechToText1Stopped(Sender: TObject);
begin
  if not FFailed then // leaves an error in place
    lblStatus.Caption := 'Stopped.';
  UpdateControls;
end;

procedure TfrmLiveSpeech.IntelligenceLiveSpeechToText1PartialText(Sender: TObject; const AText: string);
begin
  lblPartial.Caption := AText;
end;

procedure TfrmLiveSpeech.IntelligenceLiveSpeechToText1Text(Sender: TObject; const AText: string);
begin
  lblPartial.Caption := '';
  mmoText.Lines.Add(AText);
  SendMessage(mmoText.Handle, EM_SCROLLCARET, 0, 0);
end;

procedure TfrmLiveSpeech.IntelligenceLiveSpeechToText1Error(Sender: TObject; AException: Exception);
begin
  FFailed := True;
  lblStatus.Caption := AException.Message;
end;

// Shows whether the microphone picks anything up
procedure TfrmLiveSpeech.tmrLevelTimer(Sender: TObject);
begin
  pbLevel.Position := IntelligenceLiveSpeechToText1.MicrophoneLevel;
end;

procedure TfrmLiveSpeech.chkMuteClick(Sender: TObject);
begin
  IntelligenceLiveSpeechToText1.Muted := chkMute.Checked;
end;

procedure TfrmLiveSpeech.UpdateControls;
var
  LIdle: Boolean;
begin
  LIdle := IntelligenceLiveSpeechToText1.State = lssStopped;
  cbProvider.Enabled := LIdle;
  cbModel.Enabled := LIdle;
  cbLanguage.Enabled := LIdle;
  cbMicrophone.Enabled := LIdle;
  btnListen.Enabled := IntelligenceLiveSpeechToText1.State <> lssStopping;
  if LIdle then
    btnListen.Caption := 'Start listening'
  else
    btnListen.Caption := 'Stop';
end;

end.
