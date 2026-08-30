unit ufrmIntelligenceDemoFMX;

// FMX demo for the Intelligence components - the same provider-agnostic chat
// as the VCL demo, proving the component layer is framework-neutral. All
// events arrive on the main thread, so UI updates need no synchronisation.

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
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
  uLLM,
  Intelligence.Connection,
  Intelligence.Chat;

type
  TfrmIntelligenceDemoFMX = class(TForm)
    lytTop: TLayout;
    lblProvider: TLabel;
    cboProvider: TComboBox;
    chkStreaming: TCheckBox;
    btnKeys: TButton;
    mmoChat: TMemo;
    lytBottom: TLayout;
    edtPrompt: TEdit;
    btnSend: TButton;
    lblStatus: TLabel;
    IntelligenceConnection1: TIntelligenceConnection;
    IntelligenceChat1: TIntelligenceChat;
    procedure FormCreate(Sender: TObject);
    procedure cboProviderChange(Sender: TObject);
    procedure chkStreamingChange(Sender: TObject);
    procedure btnKeysClick(Sender: TObject);
    procedure btnSendClick(Sender: TObject);
    procedure IntelligenceChat1Chunk(Sender: TObject; const AChunk: string; ADone: Boolean);
    procedure IntelligenceChat1Response(Sender: TObject; const AResponse: TChatResponse);
    procedure IntelligenceChat1Error(Sender: TObject; AException: Exception);
    procedure IntelligenceChat1BusyChanged(Sender: TObject);
  private
    procedure AppendText(const AText: string);
  end;

var
  frmIntelligenceDemoFMX: TfrmIntelligenceDemoFMX;

implementation

{$R *.fmx}

uses
  FMX.frmApiKeyStore;

procedure TfrmIntelligenceDemoFMX.FormCreate(Sender: TObject);
begin
  TIntelligenceConnection.GetProviderNames(cboProvider.Items);
  cboProvider.ItemIndex := cboProvider.Items.IndexOf(IntelligenceConnection1.Provider);
  chkStreaming.IsChecked := IntelligenceChat1.Streaming;
end;

procedure TfrmIntelligenceDemoFMX.cboProviderChange(Sender: TObject);
begin
  if cboProvider.ItemIndex >= 0 then
  begin
    IntelligenceConnection1.Provider := cboProvider.Items[cboProvider.ItemIndex];
    lblStatus.Text := 'Provider: ' + IntelligenceConnection1.Provider;
  end;
end;

procedure TfrmIntelligenceDemoFMX.chkStreamingChange(Sender: TObject);
begin
  IntelligenceChat1.Streaming := chkStreaming.IsChecked;
end;

procedure TfrmIntelligenceDemoFMX.btnKeysClick(Sender: TObject);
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

procedure TfrmIntelligenceDemoFMX.btnSendClick(Sender: TObject);
begin
  if Trim(edtPrompt.Text) = '' then
    Exit;
  AppendText('You: ' + edtPrompt.Text + sLineBreak + 'Assistant: ');
  IntelligenceChat1.Send(edtPrompt.Text);
  edtPrompt.Text := '';
end;

procedure TfrmIntelligenceDemoFMX.AppendText(const AText: string);
begin
  mmoChat.Text := mmoChat.Text + AText;
  mmoChat.GoToTextEnd;
end;

procedure TfrmIntelligenceDemoFMX.IntelligenceChat1Chunk(Sender: TObject; const AChunk: string; ADone: Boolean);
begin
  AppendText(AChunk);
  if ADone then
    AppendText(sLineBreak + sLineBreak);
end;

procedure TfrmIntelligenceDemoFMX.IntelligenceChat1Response(Sender: TObject; const AResponse: TChatResponse);
begin
  if not IntelligenceChat1.Streaming then
    AppendText(AResponse.Content + sLineBreak + sLineBreak);
  lblStatus.Text := Format('%s | %s | tokens: %d prompt + %d completion = %d',
    [IntelligenceConnection1.Provider, AResponse.Model,
     AResponse.Prompt_Tokens, AResponse.Completion_Tokens, AResponse.Total_Tokens]);
end;

procedure TfrmIntelligenceDemoFMX.IntelligenceChat1Error(Sender: TObject; AException: Exception);
begin
  AppendText('[error] ' + AException.Message + sLineBreak + sLineBreak);
  lblStatus.Text := AException.Message;
end;

procedure TfrmIntelligenceDemoFMX.IntelligenceChat1BusyChanged(Sender: TObject);
begin
  btnSend.Enabled := not IntelligenceChat1.Busy;
  cboProvider.Enabled := not IntelligenceChat1.Busy;
  if IntelligenceChat1.Busy then
    lblStatus.Text := 'Waiting for ' + IntelligenceConnection1.Provider + '...';
end;

end.
