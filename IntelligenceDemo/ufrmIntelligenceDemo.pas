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
  Vcl.Dialogs,
  Vcl.Menus,
  uLLM,
  MCP.Client,
  Intelligence.Connection,
  Intelligence.Chat,
  Intelligence.MCP;

type
  TfrmIntelligenceDemo = class(TForm)
    pnlTop: TPanel;
    lblProvider: TLabel;
    cboProvider: TComboBox;
    chkStreaming: TCheckBox;
    btnKeys: TButton;
    btnMCP: TButton;
    btnClear: TButton;
    mmoChat: TMemo;
    pnlBottom: TPanel;
    edtPrompt: TEdit;
    btnSend: TButton;
    statBar: TStatusBar;
    IntelligenceConnection1: TIntelligenceConnection;
    IntelligenceChat1: TIntelligenceChat;
    IntelligenceMCPServer1: TIntelligenceMCPServer;
    dlgMCPServer: TOpenDialog;
    pmMCPServer: TPopupMenu;
    miMCPProgram: TMenuItem;
    miMCPWeb: TMenuItem;
    miMCPSignOut: TMenuItem;
    pmMCPOpen: TPopupMenu;
    miMCPResources: TMenuItem;
    miMCPPrompts: TMenuItem;
    miMCPClose: TMenuItem;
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
    procedure btnMCPClick(Sender: TObject);
    procedure miMCPProgramClick(Sender: TObject);
    procedure miMCPWebClick(Sender: TObject);
    procedure miMCPSignOutClick(Sender: TObject);
    procedure miMCPCloseClick(Sender: TObject);
    procedure IntelligenceMCPServer1OpenBrowser(Sender: TObject; const AURL: string; var AHandled: Boolean);
    procedure IntelligenceMCPServer1Opened(Sender: TObject);
    procedure IntelligenceMCPServer1Error(Sender: TObject; AException: Exception);
    procedure IntelligenceMCPServer1ApproveCall(Sender: TObject; const ATool: TMCPTool;
      const AArguments: string; var AAllow: Boolean);
  private
    FResources: TArray<TMCPResourceInfo>;
    FPrompts: TArray<TMCPPromptInfo>;
    procedure ListContent;
    procedure ShowContent(const AResources: TArray<TMCPResourceInfo>; const APrompts: TArray<TMCPPromptInfo>);
    procedure ResourceClick(Sender: TObject);
    procedure PromptClick(Sender: TObject);
    procedure AppendText(const AText: string);
    procedure OpenMCPServer;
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
  // The chat has its tools whenever the server is open
  IntelligenceChat1.RegisterFunctions(IntelligenceMCPServer1);
end;

procedure TfrmIntelligenceDemo.btnMCPClick(Sender: TObject);
var
  LPoint: TPoint;
begin
  LPoint := btnMCP.ClientToScreen(Point(0, btnMCP.Height));
  if IntelligenceMCPServer1.Active then
  begin
    pmMCPOpen.Popup(LPoint.X, LPoint.Y);
    Exit;
  end;
  if IntelligenceMCPServer1.Opening then // the user may not want to sign in after all
  begin
    IntelligenceMCPServer1.Close;
    btnMCP.Caption := 'MCP server...';
    statBar.SimpleText := 'The MCP server was not opened';
    Exit;
  end;
  miMCPSignOut.Visible := (IntelligenceMCPServer1.URL <> '') and IntelligenceMCPServer1.IsSignedIn;
  pmMCPServer.Popup(LPoint.X, LPoint.Y);
end;

procedure TfrmIntelligenceDemo.miMCPCloseClick(Sender: TObject);
begin
  IntelligenceMCPServer1.Close;
  btnMCP.Caption := 'MCP server...';
  statBar.SimpleText := 'The MCP server is closed';
end;

// What the server has besides tools. In the background, as it may be slow.
procedure TfrmIntelligenceDemo.ListContent;
var
  LServer: TIntelligenceMCPServer;
begin
  ShowContent(nil, nil);
  LServer := IntelligenceMCPServer1;
  TThread.CreateAnonymousThread(
    procedure
    var
      LResources: TArray<TMCPResourceInfo>;
      LPrompts: TArray<TMCPPromptInfo>;
      LProblem: string;
    begin
      try
        LResources := LServer.ListResources;
        LPrompts := LServer.ListPrompts;
      except
        on E: Exception do
          LProblem := E.Message;
      end;
      TThread.Queue(nil,
        procedure
        begin
          if Application.Terminated or not LServer.Active then
            Exit;
          ShowContent(LResources, LPrompts);
          if LProblem <> '' then
            AppendText('[its resources and prompts could not be read: ' + LProblem + ']' + sLineBreak + sLineBreak)
          else if (LResources <> nil) or (LPrompts <> nil) then
            AppendText(Format('[It also has %d resources and %d prompts: see the MCP server button]' + sLineBreak +
              sLineBreak, [Length(LResources), Length(LPrompts)]));
        end);
    end).Start;
end;

// They go in the menu, for the user to pick
procedure TfrmIntelligenceDemo.ShowContent(const AResources: TArray<TMCPResourceInfo>;
  const APrompts: TArray<TMCPPromptInfo>);
const
  MOST = 30; // there may be thousands

  procedure Add(AMenu: TMenuItem; const ACaption: string; AIndex: Integer; const AClick: TNotifyEvent);
  var
    LItem: TMenuItem;
  begin
    LItem := TMenuItem.Create(AMenu);
    LItem.AutoHotkeys := maManual;
    LItem.Caption := ACaption.Replace('&', '&&');
    LItem.Tag := AIndex;
    LItem.OnClick := AClick;
    AMenu.Add(LItem);
  end;

var
  I: Integer;
begin
  miMCPResources.Clear;
  miMCPPrompts.Clear;
  FResources := AResources;
  FPrompts := APrompts;
  for I := 0 to High(FResources) do
    if I < MOST then
      Add(miMCPResources, FResources[I].Caption, I, ResourceClick);
  for I := 0 to High(FPrompts) do
    if I < MOST then
      Add(miMCPPrompts, FPrompts[I].Caption, I, PromptClick);
  miMCPResources.Enabled := FResources <> nil;
  miMCPPrompts.Enabled := FPrompts <> nil;
end;

procedure TfrmIntelligenceDemo.ResourceClick(Sender: TObject);
var
  LResource: TMCPResourceInfo;
begin
  LResource := FResources[(Sender as TMenuItem).Tag];
  Screen.Cursor := crHourGlass;
  try
    IntelligenceMCPServer1.AddResourceTo(IntelligenceChat1, LResource.Uri);
  finally
    Screen.Cursor := crDefault;
  end;
  AppendText(Format('[%s goes with your next question]' + sLineBreak, [LResource.Caption]));
  edtPrompt.SetFocus;
end;

procedure TfrmIntelligenceDemo.PromptClick(Sender: TObject);
var
  LPrompt: TMCPPromptInfo;
  LLabels, LValues, LArguments: TArray<string>;
  LQuestion: string;
  I: Integer;
begin
  if IntelligenceChat1.Busy then
    Exit;
  LPrompt := FPrompts[(Sender as TMenuItem).Tag];
  for I := 0 to High(LPrompt.Arguments) do
  begin
    LLabels := LLabels + [LPrompt.Arguments[I].Name + ':'];
    if not LPrompt.Arguments[I].Required then
      LLabels[I] := LPrompt.Arguments[I].Name + ' (not needed):';
  end;
  SetLength(LValues, Length(LLabels));
  if (LLabels <> nil) and not InputQuery(LPrompt.Caption, LLabels, LValues) then
    Exit;
  for I := 0 to High(LValues) do
    if (LValues[I] <> '') or LPrompt.Arguments[I].Required then
      LArguments := LArguments + [LPrompt.Arguments[I].Name + '=' + LValues[I]];

  Screen.Cursor := crHourGlass;
  try
    LQuestion := IntelligenceMCPServer1.PreparePrompt(IntelligenceChat1, LPrompt.Name, LArguments);
  finally
    Screen.Cursor := crDefault;
  end;
  if LQuestion = '' then // it is the user's turn
    Exit;
  AppendText('You: ' + AdjustLineBreaks(LQuestion) + sLineBreak + 'Assistant: ');
  IntelligenceChat1.Send(LQuestion);
end;

// Such as WeatherMCPService in the MCP folder
procedure TfrmIntelligenceDemo.miMCPProgramClick(Sender: TObject);
begin
  if not dlgMCPServer.Execute then
    Exit;
  IntelligenceMCPServer1.URL := '';
  IntelligenceMCPServer1.Command := dlgMCPServer.FileName;
  OpenMCPServer;
end;

// The one of Microsoft Learn searches their documentation, and needs no key
procedure TfrmIntelligenceDemo.miMCPWebClick(Sender: TObject);
var
  LValues: TArray<string>;
begin
  LValues := ['https://learn.microsoft.com/api/mcp', ''];
  if not InputQuery('MCP server on the web', ['Address:', 'Name of its key under Keys (empty: none, or sign in with the browser):'], LValues) then
    Exit;
  IntelligenceMCPServer1.Command := '';
  IntelligenceMCPServer1.URL := LValues[0];
  IntelligenceMCPServer1.TokenKey := LValues[1];
  IntelligenceMCPServer1.SignIn := LValues[1] = '';
  IntelligenceMCPServer1.OnOpenBrowser := IntelligenceMCPServer1OpenBrowser;
  OpenMCPServer;
end;

// The component opens the browser itself
procedure TfrmIntelligenceDemo.IntelligenceMCPServer1OpenBrowser(Sender: TObject; const AURL: string;
  var AHandled: Boolean);
begin
  statBar.SimpleText := 'Sign in to the MCP server in your browser...';
end;

procedure TfrmIntelligenceDemo.miMCPSignOutClick(Sender: TObject);
begin
  IntelligenceMCPServer1.SignOut;
  statBar.SimpleText := 'You are signed out of ' + IntelligenceMCPServer1.URL;
end;

procedure TfrmIntelligenceDemo.OpenMCPServer;
begin
  statBar.SimpleText := 'Starting the MCP server...';
  IntelligenceMCPServer1.OpenInBackground;
  btnMCP.Caption := 'Cancel';
end;

procedure TfrmIntelligenceDemo.IntelligenceMCPServer1Opened(Sender: TObject);
var
  LTool: TMCPTool;
begin
  btnMCP.Caption := 'MCP server...';
  AppendText(Format('[%s is open, revision %s. Its tools:]' + sLineBreak,
    [IntelligenceMCPServer1.ServerName, IntelligenceMCPServer1.ProtocolVersion]));
  for LTool in IntelligenceMCPServer1.Tools do
    AppendText('  ' + LTool.Name + ' - ' + LTool.Description + sLineBreak);
  AppendText(sLineBreak);
  statBar.SimpleText := 'The assistant can use the tools of ' + IntelligenceMCPServer1.ServerName;
  ListContent;
end;

procedure TfrmIntelligenceDemo.IntelligenceMCPServer1Error(Sender: TObject; AException: Exception);
begin
  btnMCP.Caption := 'MCP server...';
  AppendText('[error] ' + AException.Message + sLineBreak + sLineBreak);
  statBar.SimpleText := 'The MCP server was not opened';
end;

procedure TfrmIntelligenceDemo.IntelligenceMCPServer1ApproveCall(Sender: TObject;
  const ATool: TMCPTool; const AArguments: string; var AAllow: Boolean);
begin
  AAllow := MessageDlg(Format('The assistant wants to use a tool of %s:' + sLineBreak + sLineBreak +
    '%s' + sLineBreak + '%s' + sLineBreak + sLineBreak + 'Allow it?',
    [IntelligenceMCPServer1.ServerName, ATool.Name, AArguments]), mtConfirmation, [mbYes, mbNo], 0, mbNo) = mrYes;
  if AAllow then
    AppendText('[used ' + ATool.Name + '] ');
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
