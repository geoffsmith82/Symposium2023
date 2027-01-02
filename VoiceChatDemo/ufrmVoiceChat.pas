unit ufrmVoiceChat;

// Talks to a model over one open connection, with TIntelligenceVoiceChat.
// Nothing in here is about any provider in particular.

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Vcl.Dialogs,
  Vcl.Menus,
  MCP.Client,
  Intelligence.Connection,
  Intelligence.MCP,
  Intelligence.VoiceChat,
  uVoiceChat;

type
  TTurn = record
    Id: string;
    Speaker: TVoiceSpeaker;
    Text: string;
  end;

  TfrmVoiceChat = class(TForm)
    pnlSettings: TPanel;
    lblProvider: TLabel;
    cbProvider: TComboBox;
    lblModel: TLabel;
    cbModel: TComboBox;
    lblVoice: TLabel;
    cbVoice: TComboBox;
    lblMicrophone: TLabel;
    cbMicrophone: TComboBox;
    pbLevel: TProgressBar;
    tmrLevel: TTimer;
    IntelligenceConnection1: TIntelligenceConnection;
    IntelligenceVoiceChat1: TIntelligenceVoiceChat;
    btnTalk: TButton;
    chkMute: TCheckBox;
    lblHint: TLabel;
    mmoConversation: TMemo;
    pnlMessage: TPanel;
    edtMessage: TEdit;
    btnSend: TButton;
    lblStatus: TLabel;
    btnMCP: TButton;
    IntelligenceMCPServer1: TIntelligenceMCPServer;
    pmMCPServer: TPopupMenu;
    miMCPProgram: TMenuItem;
    miMCPWeb: TMenuItem;
    dlgMCPServer: TOpenDialog;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure cbProviderChange(Sender: TObject);
    procedure btnTalkClick(Sender: TObject);
    procedure chkMuteClick(Sender: TObject);
    procedure btnSendClick(Sender: TObject);
    procedure edtMessageChange(Sender: TObject);
    procedure tmrLevelTimer(Sender: TObject);
    procedure IntelligenceVoiceChat1Started(Sender: TObject);
    procedure IntelligenceVoiceChat1Stopped(Sender: TObject);
    procedure IntelligenceVoiceChat1Error(Sender: TObject; AException: Exception);
    procedure IntelligenceVoiceChat1Transcript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure IntelligenceVoiceChat1UserSpeaking(Sender: TObject; ASpeaking: Boolean);
    procedure IntelligenceVoiceChat1FunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
    procedure btnMCPClick(Sender: TObject);
    procedure miMCPProgramClick(Sender: TObject);
    procedure miMCPWebClick(Sender: TObject);
    procedure IntelligenceMCPServer1Opened(Sender: TObject);
    procedure IntelligenceMCPServer1Error(Sender: TObject; AException: Exception);
    procedure IntelligenceMCPServer1OpenBrowser(Sender: TObject; const AURL: string; var AHandled: Boolean);
    procedure IntelligenceMCPServer1ApproveCall(Sender: TObject; const ATool: TMCPTool; const AArguments: string; var AAllow: Boolean);
  private
    FTurns: TList<TTurn>;
    procedure OpenMCPServer;
    procedure UpdateControls;
    procedure ShowConversation;
    procedure ShowTurn(ASpeaker: TVoiceSpeaker; const AId, AText: string);
  end;

var

  frmVoiceChat: TfrmVoiceChat;

implementation

{$R *.dfm}

const
  WINDOWS_DEFAULT = 'Windows default';

procedure TfrmVoiceChat.FormCreate(Sender: TObject);
begin
  FTurns := TList<TTurn>.Create;
  IntelligenceVoiceChat1.RegisterFunction('current_time', 'Gives the current local date and time',
    '{"type":"object","properties":{}}',
    function(const AArguments: TJSONObject): string
    begin
      Result := FormatDateTime('dddd d mmmm yyyy, h:nn am/pm', Now);
    end);
  // The assistant has its tools when the server is open as a conversation starts
  IntelligenceVoiceChat1.RegisterFunctions(IntelligenceMCPServer1);

  TIntelligenceVoiceChat.GetProviderNames(cbProvider.Items);
  cbProvider.ItemIndex := cbProvider.Items.IndexOf(IntelligenceConnection1.Provider);
  cbProviderChange(nil);

  TIntelligenceVoiceChat.GetMicrophones(cbMicrophone.Items);
  cbMicrophone.Items.Insert(0, WINDOWS_DEFAULT);
  cbMicrophone.ItemIndex := 0;
  UpdateControls;
end;

procedure TfrmVoiceChat.FormDestroy(Sender: TObject);
begin
  FTurns.Free;
end;

procedure TfrmVoiceChat.cbProviderChange(Sender: TObject);
begin
  IntelligenceConnection1.Provider := cbProvider.Text;
  IntelligenceVoiceChat1.GetModels(cbModel.Items);
  cbModel.ItemIndex := 0;
  IntelligenceVoiceChat1.GetVoices(cbVoice.Items);
  cbVoice.ItemIndex := 0;
end;

procedure TfrmVoiceChat.btnTalkClick(Sender: TObject);
begin
  if IntelligenceVoiceChat1.State <> vcsDisconnected then
  begin
    IntelligenceVoiceChat1.Stop;
    Exit;
  end;
  IntelligenceVoiceChat1.Model := cbModel.Text;
  IntelligenceVoiceChat1.Voice := cbVoice.Text;
  if cbMicrophone.ItemIndex > 0 then
    IntelligenceVoiceChat1.Microphone := cbMicrophone.Text
  else
    IntelligenceVoiceChat1.Microphone := '';
  IntelligenceVoiceChat1.Start;
  FTurns.Clear;
  ShowConversation;
  lblStatus.Tag := 0;
  lblStatus.Caption := 'Connecting...';
  UpdateControls;
end;

procedure TfrmVoiceChat.IntelligenceVoiceChat1Started(Sender: TObject);
begin
  // Without a microphone there is nothing to hear the speakers with, and the
  // status says so already
  if lblStatus.Tag = 0 then
  begin
    lblHint.Visible := not IntelligenceVoiceChat1.EchoRemoved;
    lblStatus.Caption := 'Listening. Start talking, or type a message.';
  end;
  lblStatus.Tag := 0;
  UpdateControls;
end;

procedure TfrmVoiceChat.IntelligenceVoiceChat1Stopped(Sender: TObject);
begin
  // Leaves an error in place
  if lblStatus.Tag = 0 then
    lblStatus.Caption := 'The conversation has ended.';
  lblStatus.Tag := 0;
  UpdateControls;
end;

procedure TfrmVoiceChat.IntelligenceVoiceChat1Error(Sender: TObject; AException: Exception);
begin
  lblStatus.Caption := AException.Message;
  lblStatus.Tag := 1;
end;

// Shows whether the microphone picks anything up
procedure TfrmVoiceChat.tmrLevelTimer(Sender: TObject);
begin
  pbLevel.Position := IntelligenceVoiceChat1.MicrophoneLevel;
end;

procedure TfrmVoiceChat.IntelligenceVoiceChat1UserSpeaking(Sender: TObject; ASpeaking: Boolean);
begin
  lblStatus.Tag := 0;
  if ASpeaking then
    lblStatus.Caption := 'Hearing you...'
  else
    lblStatus.Caption := 'Listening.';
end;

procedure TfrmVoiceChat.IntelligenceVoiceChat1Transcript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
begin
  ShowTurn(ASpeaker, AId, AText);
end;

procedure TfrmVoiceChat.ShowTurn(ASpeaker: TVoiceSpeaker; const AId, AText: string);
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

procedure TfrmVoiceChat.ShowConversation;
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
  mmoConversation.Lines.BeginUpdate;
  try
    mmoConversation.Text := LText;
    mmoConversation.SelStart := Length(LText);
  finally
    mmoConversation.Lines.EndUpdate;
  end;
  SendMessage(mmoConversation.Handle, EM_SCROLLCARET, 0, 0);
end;

procedure TfrmVoiceChat.IntelligenceVoiceChat1FunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
begin
  lblStatus.Caption := Format('Used %s: %s', [AName, AResult]);
end;

{ --- MCP server --- }

procedure TfrmVoiceChat.btnMCPClick(Sender: TObject);
var
  LPoint: TPoint;
begin
  if IntelligenceMCPServer1.Active or IntelligenceMCPServer1.Opening then
  begin
    IntelligenceMCPServer1.Close;
    lblStatus.Caption := 'The MCP server is closed.';
    UpdateControls;
    Exit;
  end;
  LPoint := btnMCP.ClientToScreen(Point(0, btnMCP.Height));
  pmMCPServer.Popup(LPoint.X, LPoint.Y);
end;

// Such as WeatherMCPService in the MCP folder
procedure TfrmVoiceChat.miMCPProgramClick(Sender: TObject);
begin
  if not dlgMCPServer.Execute then
    Exit;
  IntelligenceMCPServer1.URL := '';
  IntelligenceMCPServer1.Command := dlgMCPServer.FileName;
  OpenMCPServer;
end;

// The one of Microsoft Learn searches their documentation, and needs no key
procedure TfrmVoiceChat.miMCPWebClick(Sender: TObject);
var
  LURL: string;
begin
  LURL := 'https://learn.microsoft.com/api/mcp';
  if not InputQuery('MCP server on the web', 'Address:', LURL) then
    Exit;
  IntelligenceMCPServer1.Command := '';
  IntelligenceMCPServer1.URL := LURL;
  IntelligenceMCPServer1.SignIn := True;
  OpenMCPServer;
end;

procedure TfrmVoiceChat.OpenMCPServer;
begin
  lblStatus.Caption := 'Opening the MCP server...';
  IntelligenceMCPServer1.OpenInBackground;
  UpdateControls;
end;

// The component opens the browser itself
procedure TfrmVoiceChat.IntelligenceMCPServer1OpenBrowser(Sender: TObject; const AURL: string; var AHandled: Boolean);
begin
  lblStatus.Caption := 'Sign in to the MCP server in your browser...';
end;

procedure TfrmVoiceChat.IntelligenceMCPServer1Opened(Sender: TObject);
begin
  if IntelligenceVoiceChat1.State = vcsDisconnected then
    lblStatus.Caption := Format('The assistant can use the tools of %s.', [IntelligenceMCPServer1.ServerName])
  else
    lblStatus.Caption := Format('The assistant can use the tools of %s from the next conversation.',
      [IntelligenceMCPServer1.ServerName]);
  UpdateControls;
end;

procedure TfrmVoiceChat.IntelligenceMCPServer1Error(Sender: TObject; AException: Exception);
begin
  lblStatus.Caption := 'The MCP server was not opened: ' + AException.Message;
  UpdateControls;
end;

// The conversation goes on while this is on the screen
procedure TfrmVoiceChat.IntelligenceMCPServer1ApproveCall(Sender: TObject; const ATool: TMCPTool;
  const AArguments: string; var AAllow: Boolean);
begin
  AAllow := MessageDlg(Format('The assistant wants to use a tool of %s:' + sLineBreak + sLineBreak +
    '%s' + sLineBreak + '%s' + sLineBreak + sLineBreak + 'Allow it?',
    [IntelligenceMCPServer1.ServerName, ATool.Name, AArguments]), mtConfirmation, [mbYes, mbNo], 0, mbNo) = mrYes;
  if AAllow then
    lblStatus.Caption := Format('Using %s...', [ATool.Name]);
end;

procedure TfrmVoiceChat.chkMuteClick(Sender: TObject);
begin
  IntelligenceVoiceChat1.Muted := chkMute.Checked;
end;

procedure TfrmVoiceChat.btnSendClick(Sender: TObject);
var
  LText: string;
begin
  LText := Trim(edtMessage.Text);
  IntelligenceVoiceChat1.SendText(LText);
  // Typed messages do not come back as a transcript
  ShowTurn(vsUser, 'typed' + IntToStr(FTurns.Count), LText);
  edtMessage.Clear;
end;

procedure TfrmVoiceChat.edtMessageChange(Sender: TObject);
begin
  UpdateControls;
end;

procedure TfrmVoiceChat.UpdateControls;
var
  LIdle, LConnected: Boolean;
begin
  LIdle := IntelligenceVoiceChat1.State = vcsDisconnected;
  LConnected := IntelligenceVoiceChat1.State = vcsConnected;
  cbProvider.Enabled := LIdle;
  cbModel.Enabled := LIdle;
  cbVoice.Enabled := LIdle;
  cbMicrophone.Enabled := LIdle;
  if LIdle then
    btnTalk.Caption := 'Start talking'
  else
    btnTalk.Caption := 'Stop';
  if IntelligenceMCPServer1.Active then
    btnMCP.Caption := 'Close MCP server'
  else if IntelligenceMCPServer1.Opening then
    btnMCP.Caption := 'Cancel'
  else
    btnMCP.Caption := 'MCP server...';
  edtMessage.Enabled := LConnected;
  btnSend.Enabled := LConnected and (Trim(edtMessage.Text) <> '');
end;

end.
