unit frmVoiceDetection;

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Variants,
  System.Classes,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Menus,
  Vcl.Dialogs,
  Vcl.StdCtrls,
  System.IOUtils,
  Picovoice,
  Pv_Porcupine,
  Pv_Recorder,
  frmApiKeyStore,
  ApiKeyStore
  ;

type
  TVoiceDetectionForm = class(TForm)
    Memo1: TMemo;
    Button1: TButton;
    MainMenu: TMainMenu;
    File1: TMenuItem;
    New1: TMenuItem;
    Open1: TMenuItem;
    Save1: TMenuItem;
    SaveAs1: TMenuItem;
    Print1: TMenuItem;
    PrintSetup1: TMenuItem;
    Exit1: TMenuItem;
    N1: TMenuItem;
    N2: TMenuItem;
    Settings: TMenuItem;
    APIKeys: TMenuItem;
    procedure Button1Click(Sender: TObject);
    procedure APIKeysClick(Sender: TObject);
  private
    { Private declarations }
    FKeyStore : TApiKeyStore;
  public
    { Public declarations }
  end;

var
  VoiceDetectionForm: TVoiceDetectionForm;

implementation

{$R *.dfm}



procedure TVoiceDetectionForm.APIKeysClick(Sender: TObject);
var
  frmApiKeyStores : TfrmApiKeyStores;
begin
  frmApiKeyStores := TfrmApiKeyStores.Create(nil);
  try
    frmApiKeyStores.ShowModal;
  finally
    FreeAndNil(frmApiKeyStores);
  end;
end;

procedure TVoiceDetectionForm.Button1Click(Sender: TObject);
var
  // The library takes UTF-8. Casting a Delphi string straight to PAnsiChar
  // hands it UTF-16, which it reads as a single character.
  access_key : UTF8String;
  model_path : UTF8String;
  keyword_path : UTF8String;
  keyword_ptr : PAnsiChar;
  sensitivity: Single;
  porcupine: pv_porcupine_t;
  porcupine_status : pv_status_t;
  appFolder : string;
  modelFile : string;
  keywordFiles : TArray<string>;
begin
  FKeyStore := TApiKeyStore.GetInstance;
  Memo1.Lines.Add(pv_porcupine_version);
  Memo1.Lines.Add(Pv_Recorder_Version);
  Memo1.Lines.Add('pv_porcupine_frame_length = ' + pv_porcupine_frame_length.ToString);
  Memo1.Lines.Add('pv_sample_rate = ' + pv_sample_rate.ToString);

  access_key := UTF8String(FKeyStore.LoadApiKey('picovoice'));
  if access_key = '' then
    raise Exception.Create('Set the "picovoice" key under Settings, API Keys first');

  // Both files come from Picovoice and are not part of this repository.
  appFolder := ExtractFilePath(ParamStr(0));
  modelFile := TPath.Combine(appFolder, 'porcupine_params.pv');
  keywordFiles := TDirectory.GetFiles(appFolder, '*.ppn');
  if not TFile.Exists(modelFile) or (Length(keywordFiles) = 0) then
    raise Exception.CreateFmt('Copy porcupine_params.pv and a keyword file (*.ppn) to %s',
      [appFolder]);

  model_path := UTF8String(modelFile);
  keyword_path := UTF8String(keywordFiles[0]);
  keyword_ptr := PAnsiChar(keyword_path);
  sensitivity := 0.5;

  porcupine_status := pv_porcupine_init(PAnsiChar(access_key),
        PAnsiChar(model_path),
        'best',
        1,
        @keyword_ptr,
        @sensitivity,
        porcupine);
  if (porcupine_status <> PV_STATUS_SUCCESS) then
  begin
    raise Exception.Create('pv_porcupine_init failed with ' + pv_status_to_string(porcupine_status));
  end;

  try

  finally
    pv_porcupine_delete(porcupine);
  end;
end;

end.
