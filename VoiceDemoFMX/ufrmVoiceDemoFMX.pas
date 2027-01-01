unit ufrmVoiceDemoFMX;

// Talks to a model with TIntelligenceVoiceChat, and writes down what is said
// with TIntelligenceLiveSpeechToText, on Windows, macOS and iOS. Nothing in
// here is about any provider or any system in particular.

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Layouts,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.ListBox,
  FMX.ScrollBox,
  FMX.Memo,
  FMX.Memo.Types,
  FMX.TabControl,
  Intelligence.Connection,
  Intelligence.VoiceChat,
  Intelligence.LiveSpeechToText,
  uVoiceChat;

type
  TTurn = record
    Id: string;
    Speaker: TVoiceSpeaker;
    Text: string;
  end;

  TfrmVoiceDemoFMX = class(TForm)
    tbTop: TToolBar;
    lblTitle: TLabel;
    btnKeys: TButton;
    tcPages: TTabControl;
    tiTalk: TTabItem;
    cbTalkProvider: TComboBox;
    cbTalkModel: TComboBox;
    cbTalkVoice: TComboBox;
    cbTalkMicrophone: TComboBox;
    pbTalkLevel: TProgressBar;
    btnTalk: TButton;
    chkTalkMute: TCheckBox;
    lblTalkStatus: TLabel;
    mmoConversation: TMemo;
    edtMessage: TEdit;
    btnSend: TButton;
    tiWrite: TTabItem;
    cbWriteProvider: TComboBox;
    cbWriteModel: TComboBox;
    edtLanguage: TEdit;
    cbWriteMicrophone: TComboBox;
    pbWriteLevel: TProgressBar;
    btnWrite: TButton;
    chkWriteMute: TCheckBox;
    lblWriteStatus: TLabel;
    lblPartial: TLabel;
    mmoText: TMemo;
    tmrLevel: TTimer;
    TalkConnection: TIntelligenceConnection;
    VoiceChat: TIntelligenceVoiceChat;
    WriteConnection: TIntelligenceConnection;
    LiveSpeech: TIntelligenceLiveSpeechToText;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnKeysClick(Sender: TObject);
    procedure tmrLevelTimer(Sender: TObject);
    procedure cbTalkProviderChange(Sender: TObject);
    procedure btnTalkClick(Sender: TObject);
    procedure chkTalkMuteChange(Sender: TObject);
    procedure btnSendClick(Sender: TObject);
    procedure edtMessageChangeTracking(Sender: TObject);
    procedure VoiceChatStarted(Sender: TObject);
    procedure VoiceChatStopped(Sender: TObject);
    procedure VoiceChatError(Sender: TObject; AException: Exception);
    procedure VoiceChatTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure VoiceChatUserSpeaking(Sender: TObject; ASpeaking: Boolean);
    procedure VoiceChatFunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
    procedure cbWriteProviderChange(Sender: TObject);
    procedure btnWriteClick(Sender: TObject);
    procedure chkWriteMuteChange(Sender: TObject);
    procedure LiveSpeechStarted(Sender: TObject);
    procedure LiveSpeechStopped(Sender: TObject);
    procedure LiveSpeechPartialText(Sender: TObject; const AText: string);
    procedure LiveSpeechText(Sender: TObject; const AText: string);
    procedure LiveSpeechError(Sender: TObject; AException: Exception);
  private
    FTurns: TList<TTurn>;
    FTalkFailed: Boolean;
    FWriteFailed: Boolean;
    procedure UpdateControls;
    procedure ShowConversation;
    procedure ShowTurn(ASpeaker: TVoiceSpeaker; const AId, AText: string);
  end;

var
  frmVoiceDemoFMX: TfrmVoiceDemoFMX;

implementation

{$R *.fmx}

uses
  FMX.frmApiKeyStore;

const
  SYSTEM_DEFAULT = 'System default';

// The name of the chosen item, or '' for the first one in a microphone list
function Chosen(ABox: TComboBox): string;
begin
  Result := '';
  if ABox.Selected <> nil then
    Result := ABox.Selected.Text;
end;

function ChosenMicrophone(ABox: TComboBox): string;
begin
  Result := '';
  if ABox.ItemIndex > 0 then
    Result := Chosen(ABox);
end;

procedure TfrmVoiceDemoFMX.FormCreate(Sender: TObject);
begin
  FTurns := TList<TTurn>.Create;
  VoiceChat.RegisterFunction('current_time', 'Gives the current local date and time',
    '{"type":"object","properties":{}}',
    function(const AArguments: TJSONObject): string
    begin
      Result := FormatDateTime('dddd d mmmm yyyy, h:nn am/pm', Now);
    end);

  TIntelligenceVoiceChat.GetProviderNames(cbTalkProvider.Items);
  cbTalkProvider.ItemIndex := cbTalkProvider.Items.IndexOf(TalkConnection.Provider);
  TIntelligenceLiveSpeechToText.GetProviderNames(cbWriteProvider.Items);
  cbWriteProvider.ItemIndex := cbWriteProvider.Items.IndexOf(WriteConnection.Provider);

  TIntelligenceVoiceChat.GetMicrophones(cbTalkMicrophone.Items);
  cbTalkMicrophone.Items.Insert(0, SYSTEM_DEFAULT);
  cbTalkMicrophone.ItemIndex := 0;
  TIntelligenceLiveSpeechToText.GetMicrophones(cbWriteMicrophone.Items);
  cbWriteMicrophone.Items.Insert(0, SYSTEM_DEFAULT);
  cbWriteMicrophone.ItemIndex := 0;
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.FormDestroy(Sender: TObject);
begin
  FTurns.Free;
end;

procedure TfrmVoiceDemoFMX.btnKeysClick(Sender: TObject);
var
  LDialog: TfrmApiKeyStores;
begin
  LDialog := TfrmApiKeyStores.Create(nil);
  try
    LDialog.ShowModal;
  finally
    LDialog.Free;
  end;
end;

// Shows whether the microphone picks anything up
procedure TfrmVoiceDemoFMX.tmrLevelTimer(Sender: TObject);
begin
  pbTalkLevel.Value := VoiceChat.MicrophoneLevel;
  pbWriteLevel.Value := LiveSpeech.MicrophoneLevel;
end;

procedure TfrmVoiceDemoFMX.UpdateControls;
const
  TALK: array[Boolean] of string = ('Stop', 'Start talking');
  WRITE_: array[Boolean] of string = ('Stop', 'Start listening');
var
  LTalkIdle, LWriteIdle: Boolean;
begin
  LTalkIdle := VoiceChat.State = vcsDisconnected;
  LWriteIdle := LiveSpeech.State = lssStopped;

  cbTalkProvider.Enabled := LTalkIdle;
  cbTalkModel.Enabled := LTalkIdle;
  cbTalkVoice.Enabled := LTalkIdle;
  cbTalkMicrophone.Enabled := LTalkIdle;
  btnTalk.Text := TALK[LTalkIdle];
  btnTalk.Enabled := LWriteIdle; // one at a time has the microphone
  edtMessage.Enabled := VoiceChat.State = vcsConnected;
  btnSend.Enabled := edtMessage.Enabled and (Trim(edtMessage.Text) <> '');

  cbWriteProvider.Enabled := LWriteIdle;
  cbWriteModel.Enabled := LWriteIdle;
  edtLanguage.Enabled := LWriteIdle;
  cbWriteMicrophone.Enabled := LWriteIdle;
  btnWrite.Text := WRITE_[LWriteIdle];
  btnWrite.Enabled := LTalkIdle and (LiveSpeech.State <> lssStopping);
end;

{ Talking }

procedure TfrmVoiceDemoFMX.cbTalkProviderChange(Sender: TObject);
begin
  TalkConnection.Provider := Chosen(cbTalkProvider);
  VoiceChat.GetModels(cbTalkModel.Items);
  cbTalkModel.ItemIndex := 0;
  VoiceChat.GetVoices(cbTalkVoice.Items);
  cbTalkVoice.ItemIndex := 0;
end;

procedure TfrmVoiceDemoFMX.btnTalkClick(Sender: TObject);
begin
  if VoiceChat.State <> vcsDisconnected then
  begin
    VoiceChat.Stop;
    Exit;
  end;
  VoiceChat.Model := Chosen(cbTalkModel);
  VoiceChat.Voice := Chosen(cbTalkVoice);
  VoiceChat.Microphone := ChosenMicrophone(cbTalkMicrophone);
  VoiceChat.Start;
  FTurns.Clear;
  ShowConversation;
  FTalkFailed := False;
  lblTalkStatus.Text := 'Connecting...';
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.VoiceChatStarted(Sender: TObject);
begin
  // Without a microphone the status says so already
  if not FTalkFailed then
    if VoiceChat.EchoRemoved then
      lblTalkStatus.Text := 'Listening. Start talking, or type a message.'
    else
      lblTalkStatus.Text := 'Listening. Use headphones, or it will hear itself.';
  FTalkFailed := False;
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.VoiceChatStopped(Sender: TObject);
begin
  if not FTalkFailed then // leaves an error in place
    lblTalkStatus.Text := 'The conversation has ended.';
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.VoiceChatError(Sender: TObject; AException: Exception);
begin
  FTalkFailed := True;
  lblTalkStatus.Text := AException.Message;
end;

procedure TfrmVoiceDemoFMX.VoiceChatUserSpeaking(Sender: TObject; ASpeaking: Boolean);
begin
  FTalkFailed := False;
  if ASpeaking then
    lblTalkStatus.Text := 'Hearing you...'
  else
    lblTalkStatus.Text := 'Listening.';
end;

procedure TfrmVoiceDemoFMX.VoiceChatTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
begin
  ShowTurn(ASpeaker, AId, AText);
end;

procedure TfrmVoiceDemoFMX.VoiceChatFunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
begin
  lblTalkStatus.Text := Format('Used %s: %s', [AName, AResult]);
end;

procedure TfrmVoiceDemoFMX.ShowTurn(ASpeaker: TVoiceSpeaker; const AId, AText: string);
var
  LTurn: TTurn;
  I: Integer;
begin
  LTurn.Id := AId;
  LTurn.Speaker := ASpeaker;
  LTurn.Text := AText;
  for I := FTurns.Count - 1 downto 0 do
    if (FTurns[I].Id = AId) and (FTurns[I].Speaker = ASpeaker) then
    begin
      FTurns[I] := LTurn;
      ShowConversation;
      Exit;
    end;
  FTurns.Add(LTurn);
  ShowConversation;
end;

procedure TfrmVoiceDemoFMX.ShowConversation;
const
  NAMES: array[TVoiceSpeaker] of string = ('You', 'Assistant');
var
  LTurn: TTurn;
  LText: string;
begin
  LText := '';
  for LTurn in FTurns do
    if LTurn.Text <> '' then
      LText := LText + NAMES[LTurn.Speaker] + ': ' + LTurn.Text.Trim + sLineBreak + sLineBreak;
  mmoConversation.Text := LText;
  mmoConversation.GoToTextEnd;
end;

procedure TfrmVoiceDemoFMX.chkTalkMuteChange(Sender: TObject);
begin
  VoiceChat.Muted := chkTalkMute.IsChecked;
end;

procedure TfrmVoiceDemoFMX.edtMessageChangeTracking(Sender: TObject);
begin
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.btnSendClick(Sender: TObject);
var
  LText: string;
begin
  LText := Trim(edtMessage.Text);
  VoiceChat.SendText(LText);
  // Typed messages do not come back as a transcript
  ShowTurn(vsUser, 'typed' + IntToStr(FTurns.Count), LText);
  edtMessage.Text := '';
end;

{ Writing down }

procedure TfrmVoiceDemoFMX.cbWriteProviderChange(Sender: TObject);
begin
  WriteConnection.Provider := Chosen(cbWriteProvider);
  LiveSpeech.GetModels(cbWriteModel.Items);
  cbWriteModel.ItemIndex := 0;
end;

procedure TfrmVoiceDemoFMX.btnWriteClick(Sender: TObject);
begin
  if LiveSpeech.State <> lssStopped then
  begin
    LiveSpeech.Stop;
    lblWriteStatus.Text := 'Waiting for the last text...';
    UpdateControls;
    Exit;
  end;
  LiveSpeech.Model := Chosen(cbWriteModel);
  LiveSpeech.Language := Trim(edtLanguage.Text);
  LiveSpeech.Microphone := ChosenMicrophone(cbWriteMicrophone);
  LiveSpeech.Start;
  FWriteFailed := False;
  lblWriteStatus.Text := 'Connecting. You can start talking already.';
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.LiveSpeechStarted(Sender: TObject);
begin
  lblWriteStatus.Text := 'Listening.';
end;

procedure TfrmVoiceDemoFMX.LiveSpeechStopped(Sender: TObject);
begin
  if not FWriteFailed then // leaves an error in place
    lblWriteStatus.Text := 'Stopped.';
  UpdateControls;
end;

procedure TfrmVoiceDemoFMX.LiveSpeechPartialText(Sender: TObject; const AText: string);
begin
  lblPartial.Text := AText;
end;

procedure TfrmVoiceDemoFMX.LiveSpeechText(Sender: TObject; const AText: string);
begin
  lblPartial.Text := '';
  mmoText.Lines.Add(AText);
  mmoText.GoToTextEnd;
end;

procedure TfrmVoiceDemoFMX.LiveSpeechError(Sender: TObject; AException: Exception);
begin
  FWriteFailed := True;
  lblWriteStatus.Text := AException.Message;
end;

procedure TfrmVoiceDemoFMX.chkWriteMuteChange(Sender: TObject);
begin
  LiveSpeech.Muted := chkWriteMute.IsChecked;
end;

end.
