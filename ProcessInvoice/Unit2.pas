unit Unit2;

interface

uses
  Winapi.Messages,
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.UITypes,
  System.Generics.Collections,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  Vcl.Menus,
  ApiKeyStore,
  frmApiKeyStore,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types
  ;

type
  TForm2 = class(TForm)
    Memo1: TMemo;
    Button7: TButton;
    MainMenu: TMainMenu;
    miFile: TMenuItem;
    miExit: TMenuItem;
    miSettings: TMenuItem;
    miAPIKeys: TMenuItem;
    procedure FormDestroy(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure Button7Click(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
  private
    { Private declarations }
    FResponses : TOpenAIResponses;
    FApiKeyStore : TApiKeyStore;
    function ExtractInvoiceInfo(const PDFFileName: string): string;
    function DataFilename(filename: string): string;
  public
    { Public declarations }
  end;

var
  Form2: TForm2;

implementation

{$R *.dfm}

procedure TForm2.Button7Click(Sender: TObject);
var
  sl : TStringList;
begin
  sl := TStringList.Create;
  try
    sl.Text := ExtractInvoiceInfo(DataFilename('example1.pdf'));
    Memo1.Lines.AddStrings(sl);
  finally
    FreeAndNil(sl);
  end;
end;

function TForm2.DataFilename(filename: string): string;
begin
  Result := TPath.Combine(TPath.GetDirectoryName(ParamStr(0)), '..\..\..\Data');
  Result := TPath.Combine(Result, filename);

  Result := TPath.GetFullPath(Result);
end;

procedure TForm2.miAPIKeysClick(Sender: TObject);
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

procedure TForm2.miExitClick(Sender: TObject);
begin
  Application.Terminate;
end;

function TForm2.ExtractInvoiceInfo(const PDFFileName: string): string;
var
  FileID: string;
  LParams: TResponseCreateParams;
  LItem: TResponseInputItem;
  LResponse: TResponseObject;
begin
  // Upload the PDF once, then attach it to the request as an input_file.
  FileID := FResponses.UploadFile(PDFFileName);

  LParams := TResponseCreateParams.Create;
  LResponse := nil;
  try
    LParams.Model := 'gpt-4o-mini';
    LParams.Instructions :=
      'You are an expert at extracting information from invoices. Extract key ' +
      'details such as invoice number, date, total amount, and line items and ' +
      'return them in json format.';
    LItem := LParams.AddInputMessage('user', TFile.ReadAllText(DataFilename('invoiceRead.txt')));
    LItem.AddFile(FileID);
    LParams.TextFormat.Kind := rtfJSONObject; // guarantees a JSON object reply

    LResponse := FResponses.CreateResponse(LParams);
    Result := LResponse.OutputText;
  finally
    FreeAndNil(LResponse);
    FreeAndNil(LParams);
  end;
end;

procedure TForm2.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FResponses);
end;

procedure TForm2.FormCreate(Sender: TObject);
begin
  FApiKeyStore := TApiKeyStore.GetInstance;
  FResponses := TOpenAIResponses.Create(FApiKeyStore.LoadApiKey('chatgpt_apikey'));
  Memo1.Clear;
end;

end.
