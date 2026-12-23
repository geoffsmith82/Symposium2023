unit Unit1;

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.Generics.Collections,
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.JSON,
  System.Threading,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  Vcl.Menus,
  ApiKeyStore,
  uLLM.OpenAI,
  uLLM
  ;

type
  TForm1 = class(TForm)
    mmoQuestion: TMemo;
    Button1: TButton;
    mmoResponse: TMemo;
    MainMenu: TMainMenu;
    File1: TMenuItem;
    Exit1: TMenuItem;
    Settings1: TMenuItem;
    APIKeys1: TMenuItem;
    procedure FormCreate(Sender: TObject);
    procedure APIKeys1Click(Sender: TObject);
    procedure Button1Click(Sender: TObject);
    procedure Exit1Click(Sender: TObject);
  private
    { Private declarations }
    FApiKeyStore : TApiKeyStore;
  public
    { Public declarations }
  end;

var
  Form1: TForm1;

implementation

{$R *.dfm}

uses frmApiKeyStore;

procedure TForm1.FormCreate(Sender: TObject);
begin
  FApiKeyStore := TApiKeyStore.GetInstance;
end;

procedure TForm1.APIKeys1Click(Sender: TObject);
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

procedure TForm1.Button1Click(Sender: TObject);
var
  LQuestion: string;
begin
  mmoResponse.Clear;
  LQuestion := mmoQuestion.Text;
  Button1.Enabled := False;

  // The stream runs in a task; each chunk is marshalled to the UI thread.
  TTask.Run(procedure
    var
      LLLM: TOpenAI;
      LMessages: TObjectList<TChatMessage>;
      LMessage: TChatMessage;
      LSettings: TChatSettings;
    begin
      LLLM := TOpenAI.Create(FApiKeyStore.LoadApiKey('chatgpt_apikey'));
      LMessages := TObjectList<TChatMessage>.Create(True);
      try
        try
          LMessage := TChatMessage.Create;
          LMessage.Role := 'user';
          LMessage.Content := LQuestion;
          LMessages.Add(LMessage);

          LSettings := Default(TChatSettings);
          LSettings.model := DEFAULT_MODEL_OPENAI;

          LLLM.ChatCompletionStream(LSettings, LMessages,
            procedure(const AChunk: string; ADone: Boolean)
            var
              LText: string;
            begin
              LText := AChunk;
              TThread.Queue(nil,
                procedure
                begin
                  if LText <> '' then
                  begin
                    mmoResponse.SelStart := mmoResponse.GetTextLen;
                    mmoResponse.SelText := LText;
                    mmoResponse.Perform(EM_SCROLLCARET, 0, 0);
                  end;
                  if ADone then
                    Button1.Enabled := True;
                end);
            end);
        except
          on E: Exception do
          begin
            var LErr := E.Message;
            TThread.Queue(nil,
              procedure
              begin
                mmoResponse.Lines.Add('Error: ' + LErr);
                Button1.Enabled := True;
              end);
          end;
        end;
      finally
        FreeAndNil(LMessages);
        FreeAndNil(LLLM);
      end;
    end);
end;

procedure TForm1.Exit1Click(Sender: TObject);
begin
  Application.Terminate;
end;


end.
