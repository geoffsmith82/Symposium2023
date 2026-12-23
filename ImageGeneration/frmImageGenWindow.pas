unit frmImageGenWindow;

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.Threading,
  System.Generics.Collections,
  System.Math,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  Vcl.Menus,
  Vcl.StdCtrls,
  Vcl.Samples.Spin,
  Vcl.ExtCtrls,
  Vcl.Imaging.pngimage,
  Vcl.Imaging.jpeg, // registers JPEG, which xAI returns
  System.Net.URLClient,
  System.Net.HttpClient,
  System.Net.HttpClientComponent,
  ApiKeyStore,
  uImageGeneration.OpenAI,
  uImageGeneration.Replicate,
  uImageGeneration.XAI,
  uImageGeneration.Recraft,
  uImageGeneration.Imagen,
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
    mmoImagePrompt: TMemo;
    btnExecute: TButton;
    Label1: TLabel;
    seImageCount: TSpinEdit;
    cboSize: TComboBox;
    ScrollBox: TScrollBox;
    pmPopupMenu: TPopupMenu;
    miSaveImage: TMenuItem;
    SaveDialog: TSaveDialog;
    miSetup: TMenuItem;
    miAPIKeys: TMenuItem;
    Label2: TLabel;
    Button1: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btnExecuteClick(Sender: TObject);
    procedure miExitClick(Sender: TObject);
    procedure Image1ContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
    procedure miSaveImageClick(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure miAPIKeysClick(Sender: TObject);
    procedure FormResize(Sender: TObject);
  private
    { Private declarations }
    ImageWidth, ImageHeight : Integer;
    FImageList : TObjectList<TImage>;
    FCurrentImage : TImage;
    FApiKeyStore : TApiKeyStore;
    FOpenAI : TBaseImageGeneration;
    FReplicate : TImageGenerationReplicate;
    FXAI : TImageGenerationXAI;
    FRecraft : TImageGenerationRecraft;
    FImagen : TImageGenerationImagen;
    FImageGenerator : TBaseImageGeneration;
    FBusy : Boolean; // a request is running on a worker thread
    FModels : TObjectList<TImageModelInfo>;
    procedure AddImageToScrollBox(ImageWidth, ImageHeight, Margin: Integer);
    procedure UpdateImages(images: TGeneratedImagesClass);
    procedure AddModels(AEngine: TBaseImageGeneration; const AProviderName: string);
    procedure ShowImage(AData: TMemoryStream);
    procedure RequestFinished(const AError: string);
  public
    { Public declarations }
    function CloseQuery: Boolean; override;
  end;

var
  frmImageGenerator: TfrmImageGenerator;

implementation

{$R *.dfm}

uses
  frmApiKeyStore
  ;

procedure TfrmImageGenerator.FormCreate(Sender: TObject);
begin
  ImageHeight := 1024;
  ImageWidth := 1024;
  FImageList := TObjectList<TImage>.Create;
  FApiKeyStore := TApiKeyStore.GetInstance;
  FOpenAI := TImageGenerationOpenAI.Create(FApiKeyStore.LoadApiKey('chatgpt_apikey'));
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

//  if not FApiKeyStore.LoadApiKey('X_AI').IsEmpty then
{  begin
    FImagen := TImageGenerationImagen.Create(FApiKeyStore.LoadApiKey('X_AI'){ {'http://192.168.1.18:8080'}//);
{    FModels := FImagen.ModelInfo;
    for I := 0 to FModels.Count - 1 do
    begin
      mi := TModelMenuItem.Create(nil);
      mi.Caption := FModels[i].modelName;
      mi.Model := FModels[i].modelName;
      mi.Version := FModels[i].version;
      mi.RadioItem := True;
      mi.AutoCheck := True;
      mi.GroupIndex := 100;
      mi.Engine := FImagen;
      miGenerator.Add(mi)
    end;
  end; }
  FCurrentImage := nil;
end;

procedure TfrmImageGenerator.AddImageToScrollBox(ImageWidth, ImageHeight, Margin: Integer);
var
  i, XPos, YPos, MaxWidth: Integer;
  Control: TControl;
begin
  MaxWidth := ScrollBox.ClientWidth;
  XPos := Margin;
  YPos := Margin;  // Fixed top margin for the first row

  for i := 0 to ScrollBox.ControlCount - 1 do
  begin
    Control := ScrollBox.Controls[i];

    // Check if the control is a TImage
    if Control is TImage then
    begin
      // Move to the next row if adding the image would exceed the width
      if XPos + ImageWidth > MaxWidth then
      begin
        XPos := Margin;
        YPos := YPos + ImageHeight + Margin;  // Move to the next row
      end;

      // Set the position of the current image
      Control.SetBounds(XPos, YPos - ScrollBox.VertScrollBar.Position, ImageWidth, ImageHeight);

      // Update XPos for the next image
      XPos := XPos + ImageWidth + Margin;
    end;
  end;

  // Adjust scrollable area if needed, based on the final YPos position
  ScrollBox.VertScrollBar.Range := Max(YPos + ImageHeight + Margin, ScrollBox.ClientHeight);
end;


procedure TfrmImageGenerator.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FImageList);
  FreeAndNil(FOpenAI);
  FreeAndNil(FReplicate);
  FreeAndNil(FXAI);
  FreeAndNil(FRecraft);
end;

procedure TfrmImageGenerator.FormResize(Sender: TObject);
begin
  AddImageToScrollBox(ImageWidth,ImageHeight, 10);
end;

procedure TfrmImageGenerator.btnExecuteClick(Sender: TObject);
var
  size : TDALLESize;
  i : Integer;
  model : string;
  promptText : string;
  imageCount : Integer;
begin
  if cboSize.Text = '256x256' then
  begin
    size := DALLE256;
    ImageWidth := 256;
    ImageHeight := 256;
  end
  else if cboSize.Text = '512x512' then
  begin
    size := DALLE512;
    ImageWidth := 512;
    ImageHeight := 512;
  end
  else if cboSize.Text = '1024x1024' then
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


  for i := 0 to miGenerator.Count - 1 do
  begin
    var mi := miGenerator.Items[i];
    if (mi is TModelMenuItem) and mi.Checked then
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
  imageCount := seImageCount.Value;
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
      mi.Caption := LInfo.modelName;
      mi.Model := LInfo.modelName;
      mi.Version := LInfo.version;
      mi.RadioItem := True;
      mi.AutoCheck := True;
      mi.GroupIndex := 100;
      mi.Engine := AEngine;
      miGenerator.Add(mi);
    end;
  except
    on E: Exception do
    begin
      LNote := TMenuItem.Create(nil);
      LNote.Caption := Format('%s unavailable: %s', [AProviderName, E.Message]);
      LNote.Enabled := False;
      miGenerator.Add(LNote);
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
    LImage.Picture.LoadFromStream(AData);
  except
    FImageList.Remove(LImage); // frees it
    raise;
  end;
  LImage.Proportional := True;
  LImage.Stretch := True;
  LImage.PopupMenu := pmPopupMenu;
  LImage.OnContextPopup := Image1ContextPopup;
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
  Close; // not Application.Terminate, which skips CloseQuery
end;

procedure TfrmImageGenerator.Image1ContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
begin
  FCurrentImage := Sender as TImage;
end;

procedure TfrmImageGenerator.miSaveImageClick(Sender: TObject);
begin
  if SaveDialog.Execute then
  begin
    OutputDebugString(PChar(Sender.ClassName));
    FCurrentImage.Picture.SaveToFile(SaveDialog.FileName);
  end;
end;

end.
