unit ufrmIntelligenceDemo;

// VCL demo for the Intelligence components. Everything here is
// provider-agnostic: the provider list comes from the registry, the chat is
// driven entirely through TIntelligenceChat, and switching provider at runtime
// needs no code changes.

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Classes,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  uLLM,
  Intelligence.Connection,
  Intelligence.Chat;

type
  TfrmIntelligenceDemo = class(TForm)
    pnlTop: TPanel;
    lblProvider: TLabel;
    cboProvider: TComboBox;
    chkStreaming: TCheckBox;
    btnKeys: TButton;
    btnClear: TButton;
    mmoChat: TMemo;
    pnlBottom: TPanel;
    edtPrompt: TEdit;
    btnSend: TButton;
    statBar: TStatusBar;
    IntelligenceConnection1: TIntelligenceConnection;
    IntelligenceChat1: TIntelligenceChat;
    procedure FormCreate(Sender: TObject);
    procedure cboProviderChange(Sender: TObject);
    procedure chkStreamingClick(Sender: TObject);
    procedure btnKeysClick(Sender: TObject);
    procedure btnClearClick(Sender: TObject);
    procedure btnSendClick(Sender: TObject);
    procedure IntelligenceChat1Chunk(Sender: TObject; const AChunk: string; ADone: Boolean);
    procedure IntelligenceChat1Response(Sender: TObject; const AResponse: TChatResponse);
    procedure IntelligenceChat1Error(Sender: TObject; AException: Exception);
    procedure IntelligenceChat1BusyChanged(Sender: TObject);
  private
    procedure AppendText(const AText: string);
  end;

var
  frmIntelligenceDemo: TfrmIntelligenceDemo;

implementation

{$R *.dfm}

uses
  frmApiKeyStore;

procedure TfrmIntelligenceDemo.FormCreate(Sender: TObject);
begin
  TIntelligenceConnection.GetProviderNames(cboProvider.Items);
  cboProvider.ItemIndex := cboProvider.Items.IndexOf(IntelligenceConnection1.Provider);
  chkStreaming.Checked := IntelligenceChat1.Streaming;
end;

procedure TfrmIntelligenceDemo.cboProviderChange(Sender: TObject);
begin
  // History is provider-neutral, so the conversation continues on the new
  // provider (the setter closes the old connection).
  IntelligenceConnection1.Provider := cboProvider.Text;
  statBar.SimpleText := 'Provider: ' + IntelligenceConnection1.Provider;
end;

procedure TfrmIntelligenceDemo.chkStreamingClick(Sender: TObject);
begin
  IntelligenceChat1.Streaming := chkStreaming.Checked;
end;

procedure TfrmIntelligenceDemo.btnKeysClick(Sender: TObject);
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

procedure TfrmIntelligenceDemo.btnClearClick(Sender: TObject);
begin
  IntelligenceChat1.ClearHistory;
  mmoChat.Clear;
end;

procedure TfrmIntelligenceDemo.btnSendClick(Sender: TObject);
begin
  if Trim(edtPrompt.Text) = '' then
    Exit;
  AppendText('You: ' + edtPrompt.Text + sLineBreak + 'Assistant: ');
  IntelligenceChat1.Send(edtPrompt.Text);
  edtPrompt.Clear;
end;

procedure TfrmIntelligenceDemo.AppendText(const AText: string);
begin
  mmoChat.SelStart := mmoChat.GetTextLen;
  mmoChat.SelText := AText;
end;

procedure TfrmIntelligenceDemo.IntelligenceChat1Chunk(Sender: TObject; const AChunk: string; ADone: Boolean);
begin
  AppendText(AChunk);
  if ADone then
    AppendText(sLineBreak + sLineBreak);
end;

procedure TfrmIntelligenceDemo.IntelligenceChat1Response(Sender: TObject; const AResponse: TChatResponse);
begin
  // When streaming, the content has already arrived via OnChunk.
  if not IntelligenceChat1.Streaming then
    AppendText(AResponse.Content + sLineBreak + sLineBreak);
  statBar.SimpleText := Format('%s | %s | tokens: %d prompt + %d completion = %d',
    [IntelligenceConnection1.Provider, AResponse.Model,
     AResponse.Prompt_Tokens, AResponse.Completion_Tokens, AResponse.Total_Tokens]);
end;

procedure TfrmIntelligenceDemo.IntelligenceChat1Error(Sender: TObject; AException: Exception);
begin
  AppendText('[error] ' + AException.Message + sLineBreak + sLineBreak);
  statBar.SimpleText := AException.Message;
  // A missing key names the ApiKeyStore entry - the Keys... button opens the
  // dialog where it can be entered.
end;

procedure TfrmIntelligenceDemo.IntelligenceChat1BusyChanged(Sender: TObject);
begin
  btnSend.Enabled := not IntelligenceChat1.Busy;
  cboProvider.Enabled := not IntelligenceChat1.Busy;
  if IntelligenceChat1.Busy then
    statBar.SimpleText := 'Waiting for ' + IntelligenceConnection1.Provider + '...';
end;

end.
