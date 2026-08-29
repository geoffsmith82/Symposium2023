unit Unit3;

interface

uses
  System.SysUtils,
  System.Generics.Collections,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.JSON,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FireDAC.Stan.Intf,
  FireDAC.Stan.Option,
  FireDAC.Stan.Param,
  FireDAC.Stan.Error,
  FireDAC.DatS,
  FireDAC.Phys.Intf,
  FireDAC.DApt.Intf,
  System.Net.HttpClient,
  System.Net.HttpClientComponent,
  Data.DB,
  FireDAC.Comp.DataSet,
  FireDAC.Comp.Client,
  FMX.Memo.Types,
  FMX.StdCtrls,
  FMX.Controls.Presentation,
  FMX.ScrollBox,
  FMX.Memo,
  ApiKeyStore;

type
  TForm3 = class(TForm)
    FDMemTable1: TFDMemTable;
    Memo1: TMemo;
    Button1: TButton;
    FDMemTable1Name: TStringField;
    FDMemTable1Data: TMemoField;
    procedure FormCreate(Sender: TObject);
    procedure Button1Click(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  Form3: TForm3;

implementation

{$R *.fmx}


procedure QueryReplicateAPIToTable(const Token: string; MemTable: TFDMemTable);
var
  Client: TNetHTTPClient;
  Response: IHTTPResponse;
  JSONResponse: TJSONObject;
  ResultsArray: TJSONArray;
  ResultItem: TJSONObject;
  CursorURL: string;
  i: Integer;
begin
  // Initialize the FDMemTable structure
  MemTable.Close;
  MemTable.FieldDefs.Clear;
  MemTable.FieldDefs.Add('name', ftString, 255);
  MemTable.FieldDefs.Add('Data', ftMemo);  // Store JSON data in a Memo field
  MemTable.CreateDataSet;

  Client := TNetHTTPClient.Create(nil);
  try
    CursorURL := 'https://api.replicate.com/v1/models';

    repeat
      // Set up headers and execute the GET request
      Client.CustomHeaders['Authorization'] := 'Bearer ' + Token;
      Client.ContentType := 'application/json';
      Form3.Memo1.BeginUpdate;
      Form3.Memo1.Lines.Add(CursorURL);
      Form3.Memo1.EndUpdate;
      Application.ProcessMessages;


            Response := Client.Get(CursorURL);

      // Parse JSON response
      JSONResponse := TJSONObject.ParseJSONValue(Response.ContentAsString(TEncoding.UTF8)) as TJSONObject;
      try
        // Extract the "results" array
        ResultsArray := JSONResponse.GetValue<TJSONArray>('results');
        for i := 0 to ResultsArray.Count - 1 do
        begin
          ResultItem := ResultsArray.Items[i] as TJSONObject;
          MemTable.Append;
          MemTable.FieldByName('name').AsString := ResultItem.GetValue<string>('name');

          // Convert the ResultItem back to JSON to store in the "Data" field
          MemTable.FieldByName('Data').AsString := ResultItem.ToJson;


          MemTable.Post;
        end;

        // Determine if there's a next page by checking the "next" field
        CursorURL := JSONResponse.GetValue<string>('next', '');
      finally
        JSONResponse.Free;
      end;
    until CursorURL = '';  // Stop if there is no next URL
  finally
    Client.Free;
  end;
end;


procedure TForm3.Button1Click(Sender: TObject);
var
  Token: string;
begin
  Token := TApiKeyStore.GetInstance.LoadApiKey('Replicate_APIKey');
  if Token.IsEmpty then
  begin
    ShowMessage('No Replicate API key found. Add "Replicate_APIKey" via the API Keys settings dialog.');
    Exit;
  end;
  QueryReplicateAPIToTable(Token, FDMemTable1);
end;

procedure TForm3.FormCreate(Sender: TObject);
begin

end;

end.
