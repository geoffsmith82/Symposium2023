unit uImageGeneration;

interface

uses
  System.Classes,
  System.Generics.Collections,
  uAIRequest,
  uDALLe2.DTO
  ;


type
  // Legacy size selector. Kept because existing callers pass it, but note that
  // most providers never honoured it: xAI never put it on the wire, Recraft
  // derives size from the model, and Replicate ignores it. The 256 and 512
  // values are historical - no current model offers anything below 1024.
  // New code should set Aspect instead.
  TDALLESize = (DALLE256, DALLE512, DALLE1024);

  // The provider-neutral way to ask for image shape. Every current API can
  // express a ratio, either directly (Recraft vector models, xAI) or by
  // choosing among fixed sizes that are ratios (OpenAI). iaDefault leaves the
  // choice to the model.
  TImageAspect = (iaDefault, iaSquare, iaLandscape3x2, iaPortrait2x3,
    iaLandscape4x3, iaPortrait3x4, iaLandscape16x9, iaPortrait9x16);

  // What a given model will actually act on. Declared per model rather than per
  // provider because siblings differ: one Recraft model emits SVG and the next
  // does not, and a provider's models can have different image limits.
  TImageCapability = (
    icMultiple,        // more than one image per request
    icAspect,          // image shape can be chosen
    icSeed,            // reproducible output
    icStyle,           // named style
    icNegativePrompt,  // elements to avoid
    icVectorOutput     // answers with SVG rather than a raster image
  );
  TImageCapabilities = set of TImageCapability;

  TImageModelInfo = class
  public
    modelName: string;
    version: string;
    // What this model honours. Empty means nothing beyond the prompt.
    Capabilities: TImageCapabilities;
    // Most images per request. 0 means unknown, treat as 1.
    MaxImages: Integer;
    constructor Create; overload;
    constructor Create(const AName, AVersion: string;
      ACapabilities: TImageCapabilities; AMaxImages: Integer); overload;
  end;

  TBaseImageSettings = class
    model: string;
    n: Integer;
    seed: Integer;
  end;

  TBaseImageGeneration = class abstract
  protected
    FAPIKey : string;
    // Send requests with this, so that they can be cancelled and are tried
    // again when the provider is busy
    FRequests: TRequestRunner;
    FModelInfo : TObjectList<TImageModelInfo>;
    FAspect: TImageAspect;
    FSeed: Integer;
    FStyle: string;
    FNegativePrompt: string;
    function GetMaxRetries: Integer;
    procedure SetMaxRetries(AValue: Integer);
    function GetTimeLimit: Integer;
    procedure SetTimeLimit(AValue: Integer);
    function GetOnLog: TOnLog;
    procedure SetOnLog(const AValue: TOnLog);
    function GetModelInfo: TObjectList<TImageModelInfo>; virtual; abstract;
    // Adds one model to FModelInfo and returns it, so providers building a
    // static list do not each repeat the boilerplate.
    function AddModelInfo(const AName, AVersion: string;
      ACapabilities: TImageCapabilities = []; AMaxImages: Integer = 1): TImageModelInfo;
  public
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass; virtual; abstract;
    property ModelInfo: TObjectList<TImageModelInfo> read GetModelInfo;

    // Looks up a model by name, or nil. Providers use it to decide what the
    // requested model supports; callers use it to configure a UI.
    function FindModel(const AModelName: string): TImageModelInfo;
    // How many images this model will produce at once, clamped from ACount.
    function ClampCount(const AModelName: string; ACount: Integer): Integer;

    // Neutral request options. They are properties rather than Generate
    // arguments so that adding them breaks no existing caller. A provider
    // ignores whatever its model does not support, which FindModel reports.
    property Aspect: TImageAspect read FAspect write FAspect;
    // Seed for reproducible output. -1 (the default) leaves it unset.
    property Seed: Integer read FSeed write FSeed;
    // Named style. Empty lets the model use its own default.
    property Style: string read FStyle write FStyle;
    // Elements to avoid. Empty omits it.
    property NegativePrompt: string read FNegativePrompt write FNegativePrompt;

    // How often to try again when the provider is busy. 0 turns it off.
    property MaxRetries: Integer read GetMaxRetries write SetMaxRetries;
    // The longest Generate may take, in seconds, before it raises
    // ELLMTimeLimit. 0: no limit but that of each provider's class.
    property TimeLimit: Integer read GetTimeLimit write SetTimeLimit;
    // Tells of each retry. Fires in the thread that Generate runs in.
    property OnLog: TOnLog read GetOnLog write SetOnLog;
  end;

// '1:1', '3:2', ... for the APIs that take a ratio string. iaDefault gives ''.
function AspectRatioText(AAspect: TImageAspect): string;
// The width and height of AAspect scaled so the longer edge is ALongEdge,
// as 'WxH' for the APIs that take explicit pixels. iaDefault gives a square.
function AspectSizeText(AAspect: TImageAspect; ALongEdge: Integer): string;
// The two ratio terms, for providers that need the numbers rather than text.
procedure AspectRatio(AAspect: TImageAspect; out AWide, ATall: Integer);

// The image itself, whether the provider returned it inline or as a link; a
// link is downloaded. The caller owns the stream, which is positioned at 0.
// Raises when the entry is empty or the download fails. Blocks, so call it
// from a worker thread.
function LoadImageData(AItem: TDataClass): TMemoryStream;
// True when the data is SVG text rather than a raster image.
function IsSvgData(AStream: TMemoryStream): Boolean;

implementation

uses
  System.SysUtils,
  System.Math,
  System.Net.HttpClient
  ;

function LoadImageData(AItem: TDataClass): TMemoryStream;
var
  LBytes: TBytes;
  LHttp: THTTPClient;
  LResponse: IHTTPResponse;
begin
  if not Assigned(AItem) or not AItem.HasContent then
    raise Exception.Create('The provider returned an empty image entry');
  Result := TMemoryStream.Create;
  try
    if AItem.HasInlineData then
    begin
      LBytes := AItem.InlineBytes;
      Result.WriteBuffer(LBytes, Length(LBytes));
    end
    else
    begin
      LHttp := THTTPClient.Create;
      try
        LResponse := LHttp.Get(AItem.url, Result);
        if LResponse.StatusCode <> 200 then
          raise Exception.CreateFmt('Image download failed, error %d: %s',
            [LResponse.StatusCode, LResponse.StatusText]);
      finally
        LHttp.Free;
      end;
    end;
    Result.Position := 0;
  except
    Result.Free;
    raise;
  end;
end;

function IsSvgData(AStream: TMemoryStream): Boolean;
var
  LHead: TBytes;
  LText: string;
begin
  SetLength(LHead, Min(AStream.Size, 1024));
  if Length(LHead) > 0 then
    Move(AStream.Memory^, LHead[0], Length(LHead));
  // ANSI decoding never fails, and only the ASCII markup matters here.
  LText := TEncoding.ANSI.GetString(LHead).ToLower;
  Result := LText.Contains('<svg');
end;

procedure AspectRatio(AAspect: TImageAspect; out AWide, ATall: Integer);
begin
  case AAspect of
    iaLandscape3x2:  begin AWide := 3;  ATall := 2;  end;
    iaPortrait2x3:   begin AWide := 2;  ATall := 3;  end;
    iaLandscape4x3:  begin AWide := 4;  ATall := 3;  end;
    iaPortrait3x4:   begin AWide := 3;  ATall := 4;  end;
    iaLandscape16x9: begin AWide := 16; ATall := 9;  end;
    iaPortrait9x16:  begin AWide := 9;  ATall := 16; end;
  else
    // iaDefault and iaSquare
    begin AWide := 1; ATall := 1; end;
  end;
end;

function AspectRatioText(AAspect: TImageAspect): string;
var
  LWide, LTall: Integer;
begin
  if AAspect = iaDefault then
    Exit('');
  AspectRatio(AAspect, LWide, LTall);
  Result := Format('%d:%d', [LWide, LTall]);
end;

function AspectSizeText(AAspect: TImageAspect; ALongEdge: Integer): string;
var
  LWide, LTall: Integer;
  LW, LH: Integer;
begin
  AspectRatio(AAspect, LWide, LTall);
  if LWide >= LTall then
  begin
    LW := ALongEdge;
    LH := Round(ALongEdge * LTall / LWide);
  end
  else
  begin
    LH := ALongEdge;
    LW := Round(ALongEdge * LWide / LTall);
  end;
  // Several APIs require both edges to be a multiple of 16, and none of them
  // object to a rounded size, so round for all of them.
  LW := Max(16, (LW div 16) * 16);
  LH := Max(16, (LH div 16) * 16);
  Result := Format('%dx%d', [LW, LH]);
end;

{ TImageModelInfo }

constructor TImageModelInfo.Create;
begin
  inherited Create;
  MaxImages := 1;
end;

constructor TImageModelInfo.Create(const AName, AVersion: string;
  ACapabilities: TImageCapabilities; AMaxImages: Integer);
begin
  inherited Create;
  modelName := AName;
  version := AVersion;
  Capabilities := ACapabilities;
  MaxImages := AMaxImages;
end;

{ TBaseImageGeneration }

constructor TBaseImageGeneration.Create(const APIKey: string);
begin
  FAPIKey := APIKey;
  FRequests := TRequestRunner.Create;
  FModelInfo := TObjectList<TImageModelInfo>.Create;
  FAspect := iaDefault;
  FSeed := -1;
end;

destructor TBaseImageGeneration.Destroy;
begin
  FreeAndNil(FModelInfo);
  FreeAndNil(FRequests);
  inherited;
end;

function TBaseImageGeneration.GetMaxRetries: Integer;
begin
  Result := FRequests.MaxRetries;
end;

procedure TBaseImageGeneration.SetMaxRetries(AValue: Integer);
begin
  FRequests.MaxRetries := AValue;
end;

function TBaseImageGeneration.GetTimeLimit: Integer;
begin
  Result := FRequests.TimeLimit;
end;

procedure TBaseImageGeneration.SetTimeLimit(AValue: Integer);
begin
  FRequests.TimeLimit := AValue;
end;

function TBaseImageGeneration.GetOnLog: TOnLog;
begin
  Result := FRequests.OnLog;
end;

procedure TBaseImageGeneration.SetOnLog(const AValue: TOnLog);
begin
  FRequests.OnLog := AValue;
end;

function TBaseImageGeneration.AddModelInfo(const AName, AVersion: string;
  ACapabilities: TImageCapabilities; AMaxImages: Integer): TImageModelInfo;
begin
  Result := TImageModelInfo.Create(AName, AVersion, ACapabilities, AMaxImages);
  FModelInfo.Add(Result);
end;

function TBaseImageGeneration.FindModel(const AModelName: string): TImageModelInfo;
var
  LInfo: TImageModelInfo;
begin
  for LInfo in ModelInfo do
    if SameText(LInfo.modelName, AModelName) or SameText(LInfo.version, AModelName) then
      Exit(LInfo);
  Result := nil;
end;

function TBaseImageGeneration.ClampCount(const AModelName: string;
  ACount: Integer): Integer;
var
  LInfo: TImageModelInfo;
  LMax: Integer;
begin
  LMax := 1;
  LInfo := FindModel(AModelName);
  if Assigned(LInfo) and (LInfo.MaxImages > 0) then
    LMax := LInfo.MaxImages;
  Result := EnsureRange(ACount, 1, LMax);
end;

end.
