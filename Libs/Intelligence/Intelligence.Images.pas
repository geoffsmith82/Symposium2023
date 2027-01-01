unit Intelligence.Images;

// TIntelligenceImageGen - provider-agnostic image generation component
// sharing the TIntelligenceConnection provider namespace. Async by default
// with OnImages on the main thread (the result object is freed after the
// event returns); GenerateSync hands ownership to the caller.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  Intelligence.Types,
  Intelligence.Connection,
  uImageGeneration,
  uDALLe2.DTO;

type
  TIntelligenceImageGen = class(TIntelligenceComponent)
  private
    FModel: string;
    FN: Integer;
    FSize: TDALLESize;
    FOnImages: TIntelligenceImagesEvent;
    function RunGenerate(const APrompt: string): TGeneratedImagesClass;
  public
    constructor Create(AOwner: TComponent); override;
    // Async (honors Asynchronous): result arrives in OnImages and is freed
    // by the component after the event returns. Requests may overlap;
    // AContext is readable as Context inside the events to correlate them.
    procedure Generate(const APrompt: string); overload;
    procedure Generate(const APrompt: string; const AContext: TValue); overload;
    // Stops the requests that Generate has in flight, retries included. No
    // OnImages follows. OnCancelled fires once for each when it has stopped,
    // usually within a fraction of a second, with its Context. The provider may
    // still charge for an image it had started on.
    // Call it from the main thread, or from an event of this component.
    procedure Cancel;
    // Blocking; the caller owns the returned object. Cancel does not stop it,
    // but the connection's TimeLimit does.
    function GenerateSync(const APrompt: string): TGeneratedImagesClass;
    property Busy;
  published
    property Connection;
    property Asynchronous;
    // Image model; empty uses the provider's default image model.
    property Model: string read FModel write FModel;
    // Number of images per request.
    property N: Integer read FN write FN default 1;
    property Size: TDALLESize read FSize write FSize default DALLE1024;
    property OnImages: TIntelligenceImagesEvent read FOnImages write FOnImages;
    property OnCancelled;
    property OnError;
    property OnBusyChanged;
  end;

implementation

type
  // Holds the images until the event has had them. They are freed with it when
  // that never happens, because the request was cancelled or the component has
  // gone.
  IImagesHolder = interface
    procedure Put(AImages: TGeneratedImagesClass);
    function Images: TGeneratedImagesClass;
  end;

  TImagesHolder = class(TInterfacedObject, IImagesHolder)
  private
    FImages: TGeneratedImagesClass;
  public
    destructor Destroy; override;
    procedure Put(AImages: TGeneratedImagesClass);
    function Images: TGeneratedImagesClass;
  end;

{ TImagesHolder }

destructor TImagesHolder.Destroy;
begin
  FImages.Free;
  inherited;
end;

procedure TImagesHolder.Put(AImages: TGeneratedImagesClass);
begin
  FreeAndNil(FImages);
  FImages := AImages;
end;

function TImagesHolder.Images: TGeneratedImagesClass;
begin
  Result := FImages;
end;

{ TIntelligenceImageGen }

constructor TIntelligenceImageGen.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FN := 1;
  FSize := DALLE1024;
end;

function TIntelligenceImageGen.RunGenerate(const APrompt: string): TGeneratedImagesClass;
var
  LGenerator: TBaseImageGeneration;
  LModel: string;
begin
  LModel := FModel;
  if LModel.IsEmpty then
    LModel := RequireConnection.DefaultImageModel;
  if LModel.IsEmpty then
    raise EIntelligenceError.CreateFmt(
      '%s: no image model - set Model (provider "%s" has no default)',
      [Name, RequireConnection.Provider]);
  LGenerator := RequireConnection.CreateImageGenerator;
  try
    Result := LGenerator.Generate(APrompt, FN, FSize, LModel);
  finally
    LGenerator.Free;
  end;
end;

procedure TIntelligenceImageGen.Generate(const APrompt: string);
begin
  Generate(APrompt, TValue.Empty);
end;

procedure TIntelligenceImageGen.Generate(const APrompt: string; const AContext: TValue);
var
  LPrompt: string;
  LResult: IImagesHolder;
  LAsync: Boolean;
begin
  LPrompt := APrompt; // copy the const string before capture
  LResult := TImagesHolder.Create;
  LAsync := Asynchronous;
  RunRequest(
    procedure
    begin
      LResult.Put(RunGenerate(LPrompt));
    end,
    procedure(AError: Exception)
    begin
      if AError is EIntelligenceCancelled then
      begin
        HandleCancelled(AError, LAsync);
        Exit;
      end;
      if Assigned(AError) then
      begin
        HandleError(AError);
        Exit;
      end;
      try
        if Assigned(FOnImages) then
          FOnImages(Self, LPrompt, LResult.Images);
      finally
        LResult.Put(nil);
      end;
    end,
    AContext);
end;

procedure TIntelligenceImageGen.Cancel;
begin
  CancelRequests;
end;

function TIntelligenceImageGen.GenerateSync(const APrompt: string): TGeneratedImagesClass;
begin
  Result := RunGenerate(APrompt);
end;

end.
