unit ufrmVoiceChat;

// Talks to a model over one open connection. Everything after CreateChat is the
// same for every provider: to add one, add its class to PROVIDERS.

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
  uAutoVolume,
  uEchoFreeRecorder,
  uAudioRecorder,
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
    btnTalk: TButton;
    chkMute: TCheckBox;
    lblHint: TLabel;
    mmoConversation: TMemo;
    pnlMessage: TPanel;
    edtMessage: TEdit;
    btnSend: TButton;
    lblStatus: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure cbProviderChange(Sender: TObject);
    procedure btnTalkClick(Sender: TObject);
    procedure chkMuteClick(Sender: TObject);
    procedure btnSendClick(Sender: TObject);
    procedure edtMessageChange(Sender: TObject);
    procedure tmrLevelTimer(Sender: TObject);
  private
    FChat: TBaseVoiceChat;
    FRecorder: TEchoFreeRecorder;
    FTurns: TList<TTurn>;
    FVolume: TAutoVolume; // used by the recorder's thread
    FMuted: Boolean; // read by the recorder's thread
    procedure CreateChat;
    procedure UpdateControls;
    procedure ShowConversation;
    procedure RecorderAudio(Sender: TObject; Data: TMemoryStream);
    procedure ChatConnected(Sender: TObject);
    procedure ChatDisconnected(Sender: TObject);
    procedure ChatError(Sender: TObject; const AMessage: string);
    procedure ChatTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure ChatUserSpeaking(Sender: TObject; ASpeaking: Boolean);
    procedure ChatFunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
  end;

var
  frmVoiceChat: TfrmVoiceChat;

implementation

{$R *.dfm}

uses
  ApiKeyStore,
  uAudioStream.Windows,
  uVoiceChat.Gemini,
  uVoiceChat.OpenAI,
  uVoiceChat.XAI;

type
  TProvider = record
    ChatClass: TVoiceChatClass;
    KeyName: string; // in the API key store
  end;

const
  PROVIDERS: array[0..2] of TProvider = (
    (ChatClass: TOpenAIVoiceChat; KeyName: 'chatgpt_apikey'),
    (ChatClass: TXAIVoiceChat; KeyName: 'X_AI'),
    (ChatClass: TGeminiVoiceChat; KeyName: 'google_AI_APIKey'));

  ASSISTANT_INSTRUCTIONS = 'You are a friendly assistant in a spoken conversation. ' +
    'Keep answers short and natural. Use the current_time function when the date or time matters.';

procedure TfrmVoiceChat.FormCreate(Sender: TObject);
var
  LProvider: TProvider;
  LDevice: TAudioDevice;
begin
  FTurns := TList<TTurn>.Create;
  FRecorder := TEchoFreeRecorder.Create;
  FRecorder.OnAudioData := RecorderAudio;

  for LProvider in PROVIDERS do
    cbProvider.Items.Add(LProvider.ChatClass.ProviderName);
  cbProvider.ItemIndex := 0;
  cbProviderChange(nil);

  cbMicrophone.Items.Add('Windows default');
  for LDevice in FRecorder.GetAvailableDevices do
    cbMicrophone.Items.AddObject(LDevice.DeviceName, TObject(NativeUInt(LDevice.DeviceID)));
  cbMicrophone.ItemIndex := 0;
  UpdateControls;
end;

procedure TfrmVoiceChat.FormDestroy(Sender: TObject);
begin
  FRecorder.Free; // first: it hands its sound to the chat
  FVolume.Free;
  FChat.Free;
  FTurns.Free;
end;

procedure TfrmVoiceChat.cbProviderChange(Sender: TObject);
var
  LClass: TVoiceChatClass;
begin
  LClass := PROVIDERS[cbProvider.ItemIndex].ChatClass;
  cbModel.Items.Clear;
  cbModel.Items.AddStrings(LClass.Models);
  cbModel.ItemIndex := 0;
  cbVoice.Items.Clear;
  cbVoice.Items.AddStrings(LClass.Voices);
  cbVoice.ItemIndex := 0;
end;

procedure TfrmVoiceChat.CreateChat;
var
  LProvider: TProvider;
  LKey: string;
begin
  LProvider := PROVIDERS[cbProvider.ItemIndex];
  LKey := TApiKeyStore.GetInstance.LoadApiKey(LProvider.KeyName);
  if LKey = '' then
    raise Exception.CreateFmt('There is no API key for %s yet. Add one named %s with the API key store.',
      [LProvider.ChatClass.ProviderName, LProvider.KeyName]);

  FreeAndNil(FChat);
  FChat := LProvider.ChatClass.Create(LKey);
  FChat.Model := cbModel.Text;
  FChat.Voice := cbVoice.Text;
  FChat.Instructions := ASSISTANT_INSTRUCTIONS;
  FChat.Output := TWaveOutStream.Create;
  FChat.Functions.RegisterFunction('current_time', 'Gives the current local date and time',
    TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
    function(const AArguments: TJSONObject): string
    begin
      Result := FormatDateTime('dddd d mmmm yyyy, h:nn am/pm', Now);
    end);
  FChat.OnConnected := ChatConnected;
  FChat.OnDisconnected := ChatDisconnected;
  FChat.OnError := ChatError;
  FChat.OnTranscript := ChatTranscript;
  FChat.OnUserSpeaking := ChatUserSpeaking;
  FChat.OnFunctionCall := ChatFunctionCall;
end;

procedure TfrmVoiceChat.btnTalkClick(Sender: TObject);
begin
  if Assigned(FChat) and (FChat.State <> vcsDisconnected) then
  begin
    FChat.Disconnect;
    Exit;
  end;
  CreateChat;
  FTurns.Clear;
  ShowConversation;
  lblStatus.Caption := 'Connecting...';
  FChat.Connect;
  UpdateControls;
end;

procedure TfrmVoiceChat.ChatConnected(Sender: TObject);
begin
  if cbMicrophone.ItemIndex > 0 then
    FRecorder.SelectDevice(NativeUInt(cbMicrophone.Items.Objects[cbMicrophone.ItemIndex]))
  else
    FRecorder.SelectDevice(UINT(-1)); // WAVE_MAPPER
  FRecorder.SampleRate := FChat.SampleRate;
  FreeAndNil(FVolume); // the recorder is stopped
  FVolume := TAutoVolume.Create;
  try
    FRecorder.Start;
    lblHint.Visible := not FRecorder.EchoRemoved;
    lblStatus.Caption := 'Listening. Start talking, or type a message.';
  except
    on E: Exception do
      lblStatus.Caption := 'The microphone could not be used, but you can type. ' + E.Message;
  end;
  UpdateControls;
end;

procedure TfrmVoiceChat.ChatDisconnected(Sender: TObject);
begin
  FRecorder.Stop;
  // Leaves an error in place
  if (lblStatus.Tag = 0) then
    lblStatus.Caption := 'The conversation has ended.';
  lblStatus.Tag := 0;
  UpdateControls;
end;

procedure TfrmVoiceChat.ChatError(Sender: TObject; const AMessage: string);
begin
  lblStatus.Caption := AMessage;
  lblStatus.Tag := 1;
end;

// Called in the recorder's own thread
procedure TfrmVoiceChat.RecorderAudio(Sender: TObject; Data: TMemoryStream);
begin
  try
    FVolume.Process(Data.Memory, Data.Size);
    if not FMuted then
      FChat.SendAudio(Data);
  finally
    Data.Free;
  end;
end;

// Shows whether the microphone picks anything up
procedure TfrmVoiceChat.tmrLevelTimer(Sender: TObject);
begin
  if Assigned(FChat) and (FChat.State = vcsConnected) and Assigned(FVolume) then
    pbLevel.Position := FVolume.Level
  else
    pbLevel.Position := 0;
end;

procedure TfrmVoiceChat.ChatUserSpeaking(Sender: TObject; ASpeaking: Boolean);
begin
  lblStatus.Tag := 0;
  if ASpeaking then
    lblStatus.Caption := 'Hearing you...'
  else
    lblStatus.Caption := 'Listening.';
end;

procedure TfrmVoiceChat.ChatTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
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

procedure TfrmVoiceChat.ChatFunctionCall(Sender: TObject; const AName, AArguments, AResult: string);
begin
  lblStatus.Caption := Format('Used %s: %s', [AName, AResult]);
end;

procedure TfrmVoiceChat.chkMuteClick(Sender: TObject);
begin
  FMuted := chkMute.Checked;
end;

procedure TfrmVoiceChat.btnSendClick(Sender: TObject);
var
  LText: string;
begin
  LText := Trim(edtMessage.Text);
  FChat.SendText(LText);
  // Typed messages do not come back as a transcript
  ChatTranscript(FChat, vsUser, 'typed' + IntToStr(FTurns.Count), LText, True);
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
  LIdle := not Assigned(FChat) or (FChat.State = vcsDisconnected);
  LConnected := not LIdle and (FChat.State = vcsConnected);
  cbProvider.Enabled := LIdle;
  cbModel.Enabled := LIdle;
  cbVoice.Enabled := LIdle;
  cbMicrophone.Enabled := LIdle;
  if LIdle then
    btnTalk.Caption := 'Start talking'
  else
    btnTalk.Caption := 'Stop';
  edtMessage.Enabled := LConnected;
  btnSend.Enabled := LConnected and (Trim(edtMessage.Text) <> '');
end;

end.
