unit frmDescribe;

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.IniFiles,
  System.Generics.Collections,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Controls.Presentation,
  FMX.StdCtrls,
  FMX.Menus,
  FMX.Objects,
  FMX.Memo.Types,
  FMX.ScrollBox,
  FMX.Memo,
  FMX.Layouts,
  FMX.frmApiKeyStore,
  ApiKeyStore,
  uLLM,
  uLLM.OpenAI
  ;

type
  TfrmDescribePicture = class(TForm)
    MainMenu: TMainMenu;
    miFile: TMenuItem;
    miExit: TMenuItem;
    miSettings: TMenuItem;
    miGoogleAuthenticate: TMenuItem;
    miAPIKeys: TMenuItem;
    btnOpen: TButton;
    OpenDialog: TOpenDialog;
    Image1: TImage;
    btnDescribe: TButton;
    Memo: TMemo;
    Layout1: TLayout;
    Layout2: TLayout;
    miModelMenu: TMenuItem;
    procedure miExitClick(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure btnOpenClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure btnDescribeClick(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    { Private declarations }
    FApiKeyStore : TApiKeyStore;
    FSettings : TInifile;
    FOpenAI : TOpenAI;
    FCurrentModel : string;
    procedure ModelMenuItemClick(Sender: TObject);
  public
    { Public declarations }
  end;

var
  frmDescribePicture: TfrmDescribePicture;

implementation

{$R *.fmx}

procedure TfrmDescribePicture.btnDescribeClick(Sender: TObject);
var
  sysmsg : TChatMessage;
  visionMsg : TChatVisionMessage;
  msgs : TObjectList<TChatMessage>;
  config : TChatSettings;
  strm : TMemoryStream;
  response : TChatResponse;
begin
  visionMsg := nil;
  msgs := nil;
  sysmsg := nil;
  try
    msgs := TObjectList<TChatMessage>.Create;
    sysmsg := FOpenAI.CreateChatMessage;
    sysmsg.Role := 'system';
    sysmsg.Content := 'You are a helpful assistant';
    visionMsg := FOpenAI.CreateChatVisionMessage;
    visionMsg.Role := 'user';
    visionMsg.Content := 'Describe the image';
    strm := TMemoryStream.Create;
    Image1.Bitmap.SaveToStream(strm);
    strm.Position := 0;
    visionMsg.AddImageStream(strm, 'image/png');
    msgs.Add(sysmsg);
    msgs.Add(visionMsg);

    config.model := FCurrentModel;
    config.max_tokens := 4096;
    config.json_mode := False;
    config.store := True;
    config.n := 1;

    response := FOpenAI.ChatCompletion(config, msgs);
    Memo.Text := response.Content;
  finally
    FreeAndNil(strm);
    FreeAndNil(msgs);
  end;
end;

procedure TfrmDescribePicture.btnOpenClick(Sender: TObject);
begin
  if OpenDialog.Execute then
  begin
    Image1.Bitmap.LoadFromFile(OpenDialog.FileName);
  end;
end;

procedure TfrmDescribePicture.FormCreate(Sender: TObject);
var
  i: Integer;
  modelList : TObjectList<TBaseModelInfo>;
  LError: string;
begin
  FApiKeyStore := TApiKeyStore.GetInstance;
  FSettings := TIniFile.Create(ChangeFileExt(ParamStr(0),'.ini'));
  try
    FOpenAI := TOpenAI.Create(FApiKeyStore.LoadApiKey('chatgpt_apikey'));
  except
    on E: Exception do
    begin
      // The keys cannot be read. Say so once the window is there: an exception
      // here would leave the program without one
      LError := E.Message;
      TThread.ForceQueue(nil, procedure begin ShowMessage(LError); end);
      FOpenAI := TOpenAI.Create('');
    end;
  end;

  try
    modelList := FOpenAI.ModelInfo;
    for i := 0 to modelList.Count - 1 do
    begin
      var MenuModelItem := TMenuItem.Create(miModelMenu);
      MenuModelItem.Text := modelList[i].modelName;
      MenuModelItem.OnClick := ModelMenuItemClick;
      miModelMenu.AddObject(MenuModelItem);
    end;
  except
    // No key yet, or no connection: the menu stays empty, and describing a
    // picture tells what is wrong
  end;

  FCurrentModel := FSettings.ReadString('ChatGPT', 'Model', DEFAULT_MODEL_OPENAI).Replace('&', '');
  for i := 0 to miModelMenu.ItemsCount - 1 do
    miModelMenu.Items[i].IsChecked := miModelMenu.Items[i].Text = FCurrentModel;
end;

procedure TfrmDescribePicture.ModelMenuItemClick(Sender: TObject);
var
  i: Integer;
begin
  FCurrentModel := (Sender as TMenuItem).Text.Replace('&', '');
  FSettings.WriteString('ChatGPT', 'Model', FCurrentModel);
  for i := 0 to miModelMenu.ItemsCount - 1 do
    miModelMenu.Items[i].IsChecked := miModelMenu.Items[i] = Sender;
end;

procedure TfrmDescribePicture.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FSettings);
  FreeAndNil(FOpenAI);
end;

procedure TfrmDescribePicture.miAPIKeysClick(Sender: TObject);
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

procedure TfrmDescribePicture.miExitClick(Sender: TObject);
begin
  Application.Terminate;
end;

end.
