unit frmStructuredOutput;

// Structured-output demo built on the Intelligence components. There is no
// provider-specific code here: the provider list comes from the registry, the
// connection resolves its own key from the encrypted store, and the chat
// component returns a POPULATED Delphi object - the library picks native
// structured output or the schema-in-prompt fallback per provider.
//
// The request runs on a worker thread and the events arrive on the main
// thread, so the UI no longer freezes while the model answers.

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Rtti,
  System.Generics.Collections,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  Vcl.ComCtrls,
  Vcl.Menus,
  Vcl.ExtCtrls,
  ApiKeyStore,
  frmApiKeyStore,
  uLLM,
  Intelligence.Types,
  Intelligence.Providers,
  Intelligence.Connection,
  Intelligence.Chat,
  uSchemaModels;

type
  TfrmStructuredOutputDemo = class(TForm)
    pnlLeft: TPanel;
    pnlRight: TPanel;
    splMain: TSplitter;
    grpProvider: TGroupBox;
    cboProvider: TComboBox;
    lblProvider: TLabel;
    grpSchema: TGroupBox;
    cboSchema: TComboBox;
    lblSchema: TLabel;
    grpPrompt: TGroupBox;
    mmoPrompt: TMemo;
    btnExecute: TButton;
    grpResponse: TGroupBox;
    mmoResponse: TMemo;
    grpLog: TGroupBox;
    mmoLog: TMemo;
    MainMenu: TMainMenu;
    miFile: TMenuItem;
    miExit: TMenuItem;
    miSettings: TMenuItem;
    miAPIKeys: TMenuItem;
    lblStatus: TLabel;
    lblTokens: TLabel;
    btnViewSchema: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnExecuteClick(Sender: TObject);
    procedure btnViewSchemaClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure cboSchemaChange(Sender: TObject);
  private
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    function GetSchemaClass: TClass;
    function GetSchemaName: string;
    function GetDefaultPrompt: string;
    procedure FormatJSONResponse(const JSONStr: string);
    procedure DescribeParsedObject(AParsed: TObject);
    // Intelligence component events - all delivered on the main thread
    procedure ChatResponse(Sender: TObject; const AResponse: TChatResponse);
    procedure ChatStructured(Sender: TObject; const AResponse: TChatResponse; AParsed: TObject);
    procedure ChatError(Sender: TObject; AException: Exception);
    procedure ChatLog(Sender: TObject; const AMessage: string);
    procedure ChatBusyChanged(Sender: TObject);
  end;

var
  frmStructuredOutputDemo: TfrmStructuredOutputDemo;

implementation

{$R *.dfm}

uses
  PasDantic.SchemaGenerator;

procedure TfrmStructuredOutputDemo.FormCreate(Sender: TObject);
var
  LName: string;
begin
  FConnection := TIntelligenceConnection.Create(Self);
  FChat := TIntelligenceChat.Create(Self);
  FChat.Connection := FConnection;
  FChat.SystemPrompt.Text :=
    'You are a helpful assistant that provides structured data responses.';
  FChat.Settings.MaxTokens := 2000;
  FChat.OnResponse := ChatResponse;
  FChat.OnStructuredResponse := ChatStructured;
  FChat.OnError := ChatError;
  FChat.OnLog := ChatLog;
  FChat.OnBusyChanged := ChatBusyChanged;

  // Every chat-capable provider in the registry, no local table
  cboProvider.Items.Clear;
  for LName in TIntelligenceProviders.ChatProviderNames do
    cboProvider.Items.Add(LName);
  if cboProvider.Items.Count > 0 then
    cboProvider.ItemIndex := 0;

  cboSchema.Items.Clear;
  cboSchema.Items.Add('Recipe');
  cboSchema.Items.Add('Movie Review');
  cboSchema.Items.Add('Contact Info');
  cboSchema.ItemIndex := 0;

  cboSchemaChange(nil);
end;

procedure TfrmStructuredOutputDemo.FormDestroy(Sender: TObject);
begin
  // FConnection/FChat are owned by the form
end;

function TfrmStructuredOutputDemo.GetSchemaClass: TClass;
begin
  case cboSchema.ItemIndex of
    0: Result := TRecipe;
    1: Result := TMovieReview;
    2: Result := TContactInfo;
  else
    Result := TRecipe;
  end;
end;

function TfrmStructuredOutputDemo.GetSchemaName: string;
begin
  case cboSchema.ItemIndex of
    0: Result := 'recipe';
    1: Result := 'movie_review';
    2: Result := 'contact_info';
  else
    Result := 'response';
  end;
end;

function TfrmStructuredOutputDemo.GetDefaultPrompt: string;
begin
  case cboSchema.ItemIndex of
    0: Result := 'Give me a recipe for a classic Italian carbonara pasta.';
    1: Result := 'Write a review of the movie "The Shawshank Redemption" (1994).';
    2: Result := 'Extract the contact information from this text:' + sLineBreak + sLineBreak +
       'Hi, my name is Sarah Johnson. I work as a Senior Developer at TechCorp Industries. ' +
       'You can reach me at sarah.johnson@techcorp.com or call me at +61 412 345 678.';
  else
    Result := '';
  end;
end;

procedure TfrmStructuredOutputDemo.cboSchemaChange(Sender: TObject);
begin
  mmoPrompt.Text := GetDefaultPrompt;
end;

procedure TfrmStructuredOutputDemo.btnExecuteClick(Sender: TObject);
begin
  if cboProvider.ItemIndex < 0 then
    Exit;
  mmoResponse.Clear;
  mmoLog.Clear;
  lblTokens.Caption := '';

  // Switching provider mid-session is just a property assignment
  FConnection.Provider := cboProvider.Text;
  FChat.Model := ''; // empty = the provider's default model
  FChat.ClearHistory;

  if icStructuredOutput in FConnection.Capabilities then
    mmoLog.Lines.Add('Provider supports native structured output.')
  else
    mmoLog.Lines.Add('Provider has no native structured output - the library ' +
      'falls back to a schema prompt.');
  mmoLog.Lines.Add('Schema: ' + GetSchemaName);
  mmoLog.Lines.Add('');

  // Asynchronous: returns immediately, events arrive on the main thread
  FChat.SendStructured(mmoPrompt.Text, GetSchemaClass, GetSchemaName);
end;

procedure TfrmStructuredOutputDemo.ChatBusyChanged(Sender: TObject);
begin
  btnExecute.Enabled := not FChat.Busy;
  cboProvider.Enabled := not FChat.Busy;
  if FChat.Busy then
    lblStatus.Caption := 'Waiting for ' + FConnection.Provider + '...';
end;

procedure TfrmStructuredOutputDemo.ChatResponse(Sender: TObject; const AResponse: TChatResponse);
begin
  // The raw JSON the model produced
  FormatJSONResponse(AResponse.Content);
  lblStatus.Caption := 'Complete (' + AResponse.Model + ')';
  lblTokens.Caption := Format('Tokens - Prompt: %d  Completion: %d  Total: %d',
    [AResponse.Prompt_Tokens, AResponse.Completion_Tokens, AResponse.Total_Tokens]);
end;

procedure TfrmStructuredOutputDemo.ChatStructured(Sender: TObject;
  const AResponse: TChatResponse; AParsed: TObject);
begin
  // AParsed is a populated instance of the schema class. It is freed by the
  // component after this event returns, so read what you need here.
  DescribeParsedObject(AParsed);
end;

procedure TfrmStructuredOutputDemo.DescribeParsedObject(AParsed: TObject);
var
  LCtx: TRttiContext;
  LType: TRttiType;
  LField: TRttiField;
  LValue: TValue;
  LText: string;
begin
  if AParsed = nil then
    Exit;
  mmoLog.Lines.Add('Parsed into a live ' + AParsed.ClassName + ':');
  LCtx := TRttiContext.Create;
  try
    LType := LCtx.GetType(AParsed.ClassType);
    for LField in LType.GetFields do
    begin
      LValue := LField.GetValue(AParsed);
      if LValue.IsObject and (LValue.AsObject <> nil) then
        LText := '<' + LValue.AsObject.ClassName + '>'
      else if LValue.IsEmpty then
        LText := ''
      else
        LText := LValue.ToString;
      if Length(LText) > 80 then
        LText := Copy(LText, 1, 80) + '...';
      mmoLog.Lines.Add('  ' + LField.Name + ' = ' + LText);
    end;
  finally
    LCtx.Free;
  end;
end;

procedure TfrmStructuredOutputDemo.ChatError(Sender: TObject; AException: Exception);
begin
  lblStatus.Caption := 'Error';
  mmoLog.Lines.Add('[error] ' + AException.Message);
end;

procedure TfrmStructuredOutputDemo.ChatLog(Sender: TObject; const AMessage: string);
begin
  mmoLog.Lines.Add(AMessage);
end;

procedure TfrmStructuredOutputDemo.FormatJSONResponse(const JSONStr: string);
var
  JSONValue: TJSONValue;
begin
  JSONValue := TJSONObject.ParseJSONValue(JSONStr);
  if Assigned(JSONValue) then
  try
    mmoResponse.Lines.Text := JSONValue.Format;
  finally
    JSONValue.Free;
  end
  else
    mmoResponse.Lines.Text := JSONStr;
end;

procedure TfrmStructuredOutputDemo.btnViewSchemaClick(Sender: TObject);
var
  Schema: TJSONObject;
begin
  Schema := GenerateJSONSchema(GetSchemaClass);
  try
    mmoResponse.Clear;
    mmoResponse.Lines.Add('JSON Schema for: ' + GetSchemaName);
    mmoResponse.Lines.Add('');
    mmoResponse.Lines.Add(Schema.Format);
  finally
    Schema.Free;
  end;
end;

procedure TfrmStructuredOutputDemo.miExitClick(Sender: TObject);
begin
  Close;
end;

procedure TfrmStructuredOutputDemo.miAPIKeysClick(Sender: TObject);
var
  frm: TfrmApiKeyStores;
begin
  frm := TfrmApiKeyStores.Create(nil);
  try
    frm.ShowModal;
  finally
    FreeAndNil(frm);
  end;
end;

end.
