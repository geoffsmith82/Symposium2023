unit frmWeatherMain;

interface

uses
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.Threading,
  System.Generics.Collections,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.Menus,
  uLLM,
  uLLM.OpenAI,
  Intelligence.Types,
  Intelligence.Connection,
  Intelligence.Chat,
  uTTS.ElevenLabs,
  uTTS.Amazon.Polly,
  ApiKeyStore,
  udmWeather
  ;

type
  TfrmWeatherWindow = class(TForm)
    mmoWeatherQuestion: TMemo;
    GridPanel1: TGridPanel;
    mmWeatherAnswer: TMemo;
    Panel1: TPanel;
    btnLatestForcast: TButton;
    MainMenu: TMainMenu;
    miFile: TMenuItem;
    miExit: TMenuItem;
    miSettings: TMenuItem;
    miAPIKeys: TMenuItem;
    procedure FormDestroy(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure btnLatestForcastClick(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
  private
    { Private declarations }
    FElevenLabsVoiceService : TElevenLabsService;
    FAmazon : TAmazonPollyService;
    FConnection : TIntelligenceConnection;
    FChat : TIntelligenceChat;
    FdmWeather : TdmWeather;
    FApiKeyStore : TApiKeyStore;
    procedure ChatResponse(Sender: TObject; const AResponse: TChatResponse);
    procedure ChatError(Sender: TObject; AException: Exception);
    procedure SpeechError(Sender: TObject; const AMessage: string);
  public
    { Public declarations }
  end;

var
  frmWeatherWindow: TfrmWeatherWindow;

implementation

{$R *.dfm}

uses
  uXMLBOMPrecis,
  frmApiKeyStore,
  System.IOUtils
  ;

procedure TfrmWeatherWindow.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FElevenLabsVoiceService);
  // FConnection/FChat are owned by the form
  FreeAndNil(FdmWeather);
  FreeAndNil(FAmazon);
end;

procedure TfrmWeatherWindow.miAPIKeysClick(Sender: TObject);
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

procedure TfrmWeatherWindow.miExitClick(Sender: TObject);
begin
  Application.Terminate;
end;

procedure TfrmWeatherWindow.FormCreate(Sender: TObject);
begin
  FApiKeyStore := TApiKeyStore.GetInstance;
  FElevenLabsVoiceService := TElevenLabsService.Create(FApiKeyStore.LoadApiKey('ElevenLabsAPIKey'));
  // The voice chosen in ChatResponse may not exist in every account, or any more
  FElevenLabsVoiceService.ReplaceMissingVoice := True;
  FElevenLabsVoiceService.OnPlayError := SpeechError;
  if not FApiKeyStore.LoadSetting('AWSRegion').IsEmpty then
    FAmazon := TAmazonPollyService.Create(FApiKeyStore.LoadApiKey('AWSAccessKey'), FApiKeyStore.LoadApiKey('AWSSecretKey'), FApiKeyStore.LoadSetting('AWSRegion'));
  FConnection := TIntelligenceConnection.Create(Self);
  FConnection.Provider := 'OpenAI';
  FChat := TIntelligenceChat.Create(Self);
  FChat.Connection := FConnection;
  FChat.KeepHistory := False; // each forecast question stands alone
  FChat.OnResponse := ChatResponse;
  FChat.OnError := ChatError;
  FdmWeather := TdmWeather.Create(nil);
end;

procedure TfrmWeatherWindow.ChatResponse(Sender: TObject; const AResponse: TChatResponse);
begin
  // Already on the main thread - no marshalling needed
  mmWeatherAnswer.Text := AResponse.Content;
  // The second parameter needs to be the voice id for the voice you want to use.
  FElevenLabsVoiceService.PlayText(AResponse.Content, '7ikeV0TLG4sgVpT58eeU');
  // FAmazon.PlayText(AResponse.Content, 'Olivia');
end;

procedure TfrmWeatherWindow.SpeechError(Sender: TObject; const AMessage: string);
begin
  if Application.Terminated then
    Exit;
  mmWeatherAnswer.Lines.Add('');
  mmWeatherAnswer.Lines.Add('Could not speak: ' + AMessage);
end;

procedure TfrmWeatherWindow.ChatError(Sender: TObject; AException: Exception);
begin
  mmWeatherAnswer.Text := 'Error: ' + AException.Message;
end;

procedure TfrmWeatherWindow.btnLatestForcastClick(Sender: TObject);
var
  product : IXMLAreaType;
  question : string;
  forcastInfo : string;
  model : string;
  chatConfig : TChatSettings;
  location : string;
  state : string;
begin
  question := 'Using the xml I provide below, generate some text that includes the forcast of weather.  ' +
    ' Start with variations on "now time for the weather". ' +
    ' Do not mention or specify temperature in Fahrenheit. When saying temperature, just say the number. ' +
    ' Change the word precipitation to rain.  Don''t give a percentage probability of rain.' +
    ' If something doesn''t occur of the forcast, it should say "over the forecast period".' +
    ' Include the names of the days based on the date of the start time local. Do it in the style of Jane Bunn' + System.sLineBreak + System.sLineBreak;


  model := DEFAULT_MODEL_OPENAI;

  location := 'Bendigo';
  state := 'Victoria';

  // Fetch the forecast and update the UI on the main thread; only the LLM
  // call runs in the background task.
  product := FdmWeather.GetBomForecast(location, state);
  forcastInfo := product.XML;
  mmoWeatherQuestion.Lines.Add(question);
  mmoWeatherQuestion.Lines.Add('');
  mmoWeatherQuestion.Lines.Add(forcastInfo);
  // The component runs the call on a worker thread and delivers OnResponse /
  // OnError on the main thread, so there is no TTask or TThread.Queue here.
  FChat.Model := model;
  FChat.SystemPrompt.Text := question;
  FChat.Send(forcastInfo);
end;

end.
