unit frmLLMList;

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.IniFiles,
  System.Threading,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.StdCtrls,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.ListView.Types,
  FMX.ListView.Appearances,
  FMX.ListView.Adapters.Base,
  System.ImageList,
  FMX.ImgList,
  FMX.ListView,
  FMX.Menus,
  FMX.frmApiKeyStore,
  ApiKeyStore,
  uLLM,
  Intelligence.Providers,
  Intelligence.Connection
  ;

type
  TfrmLLMLister = class(TForm)
    lvLLMs: TListView;
    ImageList: TImageList;
    MainMenu: TMainMenu;
    MenuItem1: TMenuItem;
    miExit: TMenuItem;
    miSettings: TMenuItem;
    miGoogleAuthenticate: TMenuItem;
    miAPIKeys: TMenuItem;
    Splitter: TSplitter;
    StatusBar: TStatusBar;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure miGoogleAuthenticateClick(Sender: TObject);
  private
    { Private declarations }
    FKeyStore: TApiKeyStore;
    FSettings : TIniFile;
    FlblStatus : TLabel;
    procedure LoadModels;
    procedure AddModelsToList(const AProvider: string; AModels: TStrings; ImageIndex: Integer);
    function ImageIndexForProvider(const AProvider: string): Integer;
  public
    { Public declarations }
  end;

var
  frmLLMLister: TfrmLLMLister;

implementation

{$R *.fmx}

procedure TfrmLLMLister.FormCreate(Sender: TObject);
begin
  FSettings := TIniFile.Create(ChangeFileExt(ParamStr(0), '.ini'));
  FKeyStore := TApiKeyStore.GetInstance;
  FlblStatus := TLabel.Create(StatusBar);
  FlblStatus.Align := TAlignLayout.Left;
  FlblStatus.Margins.Left := 10;
  StatusBar.AddObject(FlblStatus);
  TTask.Run(LoadModels);
end;

procedure TfrmLLMLister.LoadModels;
var
  LProvider: string;
  LConnection: TIntelligenceConnection;
  LModels: TStringList;
begin
  // Every chat-capable provider in the registry, in one loop. Providers whose
  // key (or required setting) is missing raise on Open and are skipped, so
  // adding a provider to the registry lists it here with no change up here.
  for LProvider in TIntelligenceProviders.ChatProviderNames do
  begin
    // Same OpenAI catalogue, just a different API surface - listing it twice
    // would only duplicate every row.
    if SameText(LProvider, 'OpenAIResponses') then
      Continue;
    LConnection := TIntelligenceConnection.Create(nil);
    try
      LConnection.Provider := LProvider;
      LModels := TStringList.Create;
      try
        try
          LConnection.GetModels(LModels);
        except
          Continue; // not configured, or the endpoint is unreachable
        end;
        AddModelsToList(LProvider, LModels, ImageIndexForProvider(LProvider));
      finally
        LModels.Free;
      end;
    finally
      LConnection.Free;
    end;
  end;
end;

function TfrmLLMLister.ImageIndexForProvider(const AProvider: string): Integer;
begin
  // Keeps the original per-provider icons from the image list.
  if SameText(AProvider, 'OpenAI') or SameText(AProvider, 'OpenAIResponses') then
    Result := 1
  else if SameText(AProvider, 'Azure') then
    Result := 3
  else if SameText(AProvider, 'Anthropic') then
    Result := 6
  else if SameText(AProvider, 'XAI') then
    Result := 7
  else if SameText(AProvider, 'Groq') then
    Result := 8
  else if SameText(AProvider, 'Gemini') then
    Result := 9
  else if SameText(AProvider, 'Mistral') then
    Result := 10
  else if SameText(AProvider, 'OpenRouter') then
    Result := 11
  else if SameText(AProvider, 'DeepSeek') then
    Result := 12
  else
    Result := -1;
end;

procedure TfrmLLMLister.FormDestroy(Sender: TObject);
begin
  // Connections are created and freed per provider inside LoadModels
  FreeAndNil(FSettings);
end;

procedure TfrmLLMLister.AddModelsToList(const AProvider: string; AModels: TStrings;
  ImageIndex: Integer);
var
  i: Integer;

  procedure QueueItem(const AModelName, ADetail: string; const AImageIndex: Integer);
  begin
    TThread.Queue(nil,
      procedure
      var
        item: TListViewItem;
      begin
        item := lvLLMs.Items.Add;
        item.ImageIndex := AImageIndex;
        item.Text := AModelName;
        item.Detail := ADetail;
        FlblStatus.Text := lvLLMs.ItemCount.ToString + ' Models';
      end);
  end;

begin
  for i := 0 to AModels.Count - 1 do
    QueueItem(AModels[i], AProvider + ' - ' + AModels[i], ImageIndex);
end;





procedure TfrmLLMLister.miAPIKeysClick(Sender: TObject);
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

procedure TfrmLLMLister.miExitClick(Sender: TObject);
begin
  Application.Terminate;
end;

procedure TfrmLLMLister.miGoogleAuthenticateClick(Sender: TObject);
begin
  if FKeyStore.LoadApiKey('google_refreshtoken').IsEmpty then
  begin
    FSettings := TIniFile.Create(ChangeFileExt(ParamStr(0),'.ini'));
   // Assert(Assigned(FGoogleSpeech));

//    FGoogleSpeech := TGoogleSpeechService.Create(FKeyStore.LoadApiKey('google_clientid'),  FKeyStore.LoadApiKey('google_clientsecret'), 'ADUG Demo', '', FSettings);
//    FGoogleSpeech.Authenticate;
  end;
end;

end.
