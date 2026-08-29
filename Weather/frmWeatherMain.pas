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
    FOpenAI : TOpenAI;
    FdmWeather : TdmWeather;
    FApiKeyStore : TApiKeyStore;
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
  FreeAndNil(FOpenAI);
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
  if not FApiKeyStore.LoadSetting('AWSRegion').IsEmpty then
    FAmazon := TAmazonPollyService.Create(FApiKeyStore.LoadApiKey('AWSAccessKey'), FApiKeyStore.LoadApiKey('AWSSecretKey'), FApiKeyStore.LoadSetting('AWSRegion'));
  FOpenAI := TOpenAI.Create(FApiKeyStore.LoadApiKey('chatgpt_apikey'));
  FdmWeather := TdmWeather.Create(nil);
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


  model := 'gpt-4o';

  location := 'Bendigo';
  state := 'Victoria';

  // Fetch the forecast and update the UI on the main thread; only the LLM
  // call runs in the background task.
  product := FdmWeather.GetBomForecast(location, state);
  forcastInfo := product.XML;
  mmoWeatherQuestion.Lines.Add(question);
  mmoWeatherQuestion.Lines.Add('');
  mmoWeatherQuestion.Lines.Add(forcastInfo);
  chatConfig.model := model;

  TTask.Run(procedure ()
      var
        answer : TChatResponse;
        chatMessage : TChatMessage;
        chatMessages : TObjectList<TChatMessage>;
        answerText : string;
      begin
          chatMessages := TObjectList<TChatMessage>.Create;
          try
            try
              chatMessage := TChatMessage.Create;
              chatMessage.Role := 'System';
              chatMessage.Content := question;
              chatMessages.Add(chatMessage);

              chatMessage := TChatMessage.Create;
              chatMessage.Role := 'User';
              chatMessage.Content := forcastInfo;
              chatMessages.Add(chatMessage);

              answer := FOpenAI.ChatCompletion(chatConfig, chatMessages);
              answerText := answer.Content;
            except
              on E: Exception do
              begin
                answerText := 'Error: ' + E.Message;
                TThread.Queue(nil,
                  procedure
                  begin
                    mmWeatherAnswer.Text := answerText;
                  end);
                Exit;
              end;
            end;
          finally
            FreeAndNil(chatMessages);
          end;
          TThread.Queue(nil,
            procedure
            begin
              mmWeatherAnswer.Text := answerText;
              // The second parameter needs to be the voice id for the voice you want to use.
              FElevenLabsVoiceService.PlayText(answerText, '7ikeV0TLG4sgVpT58eeU');
             // FAmazon.PlayText(answerText, 'Olivia');
            end);
      end);
end;

end.
