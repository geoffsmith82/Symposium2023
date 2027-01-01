unit frmImageGenWindow;

interface

uses
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.Threading,
  System.Generics.Collections,
  System.Math,
  System.Types,
  System.Net.HttpClient,
  System.Net.HttpClientComponent,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Menus,
  FMX.ScrollBox,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.Controls.Presentation,
  FMX.Objects,
  FMX.Memo.Types,
  FMX.Layouts,
  FMX.ListBox,
  FMX.EditBox,
  FMX.SpinBox,
  FMX.Memo,
  ApiKeyStore,
  uImageGeneration.OpenAI,
  uImageGeneration.Replicate,
  uImageGeneration.XAI,
  uImageGeneration.Recraft,
  uImageGeneration.Gemini,
  uImageGeneration,
  uDALLe2.DTO
  ;

type
  TModelMenuItem = class(TMenuItem)
  public
    Version : string;
    Model: string;
    Engine: TBaseImageGeneration;
  end;

  TfrmImageGenerator = class(TForm)
    mmMainMenu: TMainMenu;
    miFile: TMenuItem;
    miExit: TMenuItem;
    miGenerator: TMenuItem;
    miSetup: TMenuItem;
    miAPIKeys: TMenuItem;
    ScrollBox: TScrollBox;
    pmPopupMenu: TPopupMenu;
    miSaveImage: TMenuItem;
    SaveDialog: TSaveDialog;
    Layout1: TLayout;
    btnExecute: TButton;
    mmoImagePrompt: TMemo;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    cboSize: TComboBox;
    seImageCount: TSpinBox;
    Button1: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btnExecuteClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure ImageContextPopup(Sender: TObject; const Point: TPointF; var Handled: Boolean);
    procedure miSaveImageClick(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    ImageWidth, ImageHeight: Integer;
    FImageList: TObjectList<TImage>;
    FCurrentImage: TImage;
    FApiKeyStore: TApiKeyStore;
    FOpenAI: TImageGenerationOpenAI;
    FReplicate : TImageGenerationReplicate;
    FXAI : TImageGenerationXAI;
    FRecraft : TImageGenerationRecraft;
    FGemini : TImageGenerationGemini;
    FModels: TObjectList<TImageModelInfo>;
    FImageGenerator : TBaseImageGeneration;
    FBusy : Boolean; // a request is running on a worker thread

    procedure AddImageToScrollBox(AWidth, AHeight, AMargin: Integer);
    procedure UpdateImages(images: TGeneratedImagesClass);
    procedure AddModels(AEngine: TBaseImageGeneration; const AProviderName: string);
    procedure ShowImage(AData: TMemoryStream);
    procedure RequestFinished(const AError: string);
  public
    function CloseQuery: Boolean; override;
  end;

var
  frmImageGenerator: TfrmImageGenerator;

implementation

{$R *.fmx}

uses
  fmx.frmApiKeyStore
  ;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.FormCreate(Sender: TObject);
var
  LError: string;
begin
  // --- same init as VCL, just FMX controls under the hood ---
  ImageWidth := 1024;
  ImageHeight := 1024;
  FImageList := TObjectList<TImage>.Create;
  FApiKeyStore := TApiKeyStore.GetInstance;

  // OpenAI
  try
    FOpenAI := TImageGenerationOpenAI.Create(FApiKeyStore.LoadApiKey('chatgpt_apikey'));
  except
    on E: Exception do
    begin
      // The keys cannot be read. Say so once the window is there: an exception
      // here would leave the program without one
      LError := E.Message;
      TThread.ForceQueue(nil, procedure begin ShowMessage(LError); end);
      FOpenAI := TImageGenerationOpenAI.Create('');
      AddModels(FOpenAI, 'OpenAI');
      Exit;
    end;
  end;
  AddModels(FOpenAI, 'OpenAI');

  if not FApiKeyStore.LoadApiKey('Replicate_APIKey').IsEmpty then
  begin
    FReplicate := TImageGenerationReplicate.Create(FApiKeyStore.LoadApiKey('Replicate_APIKey'){ {'http://192.168.1.18:8080'});
    AddModels(FReplicate, 'Replicate');

{      TTask.Run(procedure ()
      var
        balance : Double;
      begin
        balance := FReplicate.GetBalance;
          TThread.Synchronize(nil, procedure ()
          begin
            Label2.Caption := 'Balance: ' + FormatFloat('$0.00', balance);
          end
          );
      end);}
  end;
  if not FApiKeyStore.LoadApiKey('X_AI').IsEmpty then
  begin
    FXAI := TImageGenerationXAI.Create(FApiKeyStore.LoadApiKey('X_AI'){ {'http://192.168.1.18:8080'});
    AddModels(FXAI, 'xAI');

  end;
  if not FApiKeyStore.LoadApiKey('Recraft_APIKey').IsEmpty then
  begin
    FRecraft := TImageGenerationRecraft.Create(FApiKeyStore.LoadApiKey('Recraft_APIKey'));
    AddModels(FRecraft, 'Recraft');
  end;

  if not FApiKeyStore.LoadApiKey('google_AI_APIKey').IsEmpty then
  begin
    FGemini := TImageGenerationGemini.Create(FApiKeyStore.LoadApiKey('google_AI_APIKey'));
    AddModels(FGemini, 'Gemini');
  end;
  FCurrentImage := nil;
end;

procedure TfrmImageGenerator.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FImageList);
  FreeAndNil(FOpenAI);
  FreeAndNil(FReplicate);
  FreeAndNil(FXAI);
  FreeAndNil(FRecraft);
  FreeAndNil(FGemini);
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.AddImageToScrollBox(AWidth, AHeight, AMargin: Integer);
var
  I: Integer;
  XPos, YPos, MaxW: Single;
  Img: TImage;
begin
  MaxW := ScrollBox.Width;
  XPos := AMargin;
  YPos := AMargin;
  for I := 0 to ScrollBox.Content.ChildrenCount - 1 do
  begin
    if ScrollBox.Content.Children[I] is TImage then
    begin
      Img := TImage(ScrollBox.Content.Children[I]);
      if XPos + AWidth > MaxW then
      begin
        XPos := AMargin;
        YPos := YPos + AHeight + AMargin;
      end;
      Img.Position.X := XPos;
      Img.Position.Y := YPos;
      Img.Width      := AWidth;
      Img.Height     := AHeight;
      XPos := XPos + AWidth + AMargin;
    end;
  end;
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.AddModels(AEngine: TBaseImageGeneration; const AProviderName: string);
var
  LInfo: TImageModelInfo;
  mi: TModelMenuItem;
  LNote: TMenuItem;
begin
  try
    // Some providers fetch this list over the network, so it can fail - a
    // rejected key, for instance. That must not stop the others being offered.
    for LInfo in AEngine.ModelInfo do
    begin
      mi := TModelMenuItem.Create(nil);
      mi.Text := LInfo.modelName;
      mi.Model := LInfo.modelName;
      mi.Version := LInfo.version;
      mi.RadioItem := True;
      mi.AutoCheck := True;
      mi.GroupIndex := 100;
      mi.Engine := AEngine;
      miGenerator.AddObject(mi);
    end;
  except
    on E: Exception do
    begin
      LNote := TMenuItem.Create(nil);
      LNote.Text := Format('%s unavailable: %s', [AProviderName, E.Message]);
      LNote.Enabled := False;
      miGenerator.AddObject(LNote);
    end;
  end;
end;

// The worker thread uses the engines this form owns, so the form has to
// outlive the request.
function TfrmImageGenerator.CloseQuery: Boolean;
begin
  Result := inherited CloseQuery;
  if Result and FBusy then
  begin
    ShowMessage('An image is still being generated. Please wait for it to finish.');
    Result := False;
  end;
end;

// Main thread only. Every request ends here, whether it worked or not.
procedure TfrmImageGenerator.RequestFinished(const AError: string);
begin
  FBusy := False;
  btnExecute.Enabled := True;
  if AError <> '' then
    ShowMessage(AError);
end;

// Main thread only.
procedure TfrmImageGenerator.ShowImage(AData: TMemoryStream);
var
  LImage : TImage;
begin
  if IsSvgData(AData) then
    raise Exception.Create('This model returns SVG, which this demo cannot display. Choose a raster model.');
  LImage := TImage.Create(nil);
  FImageList.Add(LImage);
  try
    LImage.Bitmap.LoadFromStream(AData);
  except
    FImageList.Remove(LImage); // frees it
    raise;
  end;
  LImage.PopupMenu := pmPopupMenu;
  LImage.Parent := ScrollBox;
  AddImageToScrollBox(ImageWidth, ImageHeight, 10);
end;

// Runs on a worker thread and frees images.
procedure TfrmImageGenerator.UpdateImages(images : TGeneratedImagesClass);
var
  LItem : TDataClass;
  LData : TMemoryStream;
  LShown : Integer;
  LErrors : string;
begin
  LShown := 0;
  LErrors := '';
  try
    for LItem in images.data do
    begin
      try
        LData := LoadImageData(LItem);
        try
          TThread.Synchronize(nil, procedure ()
          begin
            ShowImage(LData);
          end);
          Inc(LShown);
        finally
          LData.Free;
        end;
      except
        on E: Exception do
          LErrors := LErrors + E.Message + sLineBreak;
      end;
    end;
    if (LShown = 0) and (LErrors = '') then
      LErrors := 'The provider returned no images.';
  finally
    images.Free;
  end;
  TThread.Synchronize(nil, procedure ()
  begin
    RequestFinished(LErrors.Trim);
  end);
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.btnExecuteClick(Sender: TObject);
var
  size : TDALLESize;
  i : Integer;
  model : string;
  promptText : string;
  imageCount : Integer;
  sizeText : string;
begin
  // Read through Items rather than TComboBox.Text: FMX only exposes Text on the
  // combo from Delphi 12 onward, and this unit has to build on 11 as well.
  if (cboSize.ItemIndex >= 0) and (cboSize.ItemIndex < cboSize.Items.Count) then
    sizeText := cboSize.Items[cboSize.ItemIndex]
  else
    sizeText := '';

  if sizeText = '256x256' then
  begin
    size := DALLE256;
    ImageWidth := 256;
    ImageHeight := 256;
  end
  else if sizeText = '512x512' then
  begin
    size := DALLE512;
    ImageWidth := 512;
    ImageHeight := 512;
  end
  else if sizeText = '1024x1024' then
  begin
    size := DALLE1024;
    ImageWidth := 1024;
    ImageHeight := 1024;
  end
  else
  begin
    size := DALLE1024;
    ImageWidth := 1024;
    ImageHeight := 1024;
  end;


  for i := 0 to miGenerator.ItemsCount - 1 do
  begin
    var mi := miGenerator.Items[i];
    if (mi is TModelMenuItem) and mi.IsChecked then
    begin
      model := (mi as TModelMenuItem).Model;
      FImageGenerator := (mi as TModelMenuItem).Engine;
      break;
    end
  end;

  if not Assigned(FImageGenerator) then
  begin
    ShowMessage('Choose a model from the Generator menu first.');
    Exit;
  end;

  FBusy := True;
  btnExecute.Enabled := False;
  promptText := mmoImagePrompt.Lines.Text;
  imageCount := Trunc(seImageCount.Value);
  // Generation can take minutes, so it must not run on the main thread.
  TTask.Run(procedure ()
  var
    images : TGeneratedImagesClass;
    errorText : string;
  begin
    try
      images := FImageGenerator.Generate(promptText, imageCount, size, model);
    except
      on e: Exception do
      begin
        errorText := e.Message;
        TThread.Synchronize(nil, procedure ()
        begin
          RequestFinished(errorText);
        end);
        Exit;
      end;
    end;
    UpdateImages(images);
  end);
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.FormResize(Sender: TObject);
begin
  // if you need to reflow on resize, call AddImageToScrollBox here
  AddImageToScrollBox(ImageWidth, ImageHeight, 10);
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.ImageContextPopup(Sender: TObject; const Point: TPointF; var Handled: Boolean);
begin
  FCurrentImage := Sender as TImage;
  Handled := True;
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.miSaveImageClick(Sender: TObject);
begin
  if SaveDialog.Execute then
    FCurrentImage.Bitmap.SaveToFile(SaveDialog.FileName);
end;

{------------------------------------------------------------------------------}
procedure TfrmImageGenerator.miAPIKeysClick(Sender: TObject);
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

procedure TfrmImageGenerator.miExitClick(Sender: TObject);
begin
  Close;
end;

end.
