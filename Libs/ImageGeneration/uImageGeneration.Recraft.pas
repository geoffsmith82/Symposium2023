unit uImageGeneration.Recraft;

// Recraft image generation (https://www.recraft.ai/docs/api-reference/endpoints)
//
// POST {endpoint}/images/generations with a JSON body. The response is
// {"data":[{"url":...}], "created":<unix>, "credits":<n>}. Raster models
// return PNG at the URL; *_vector models return SVG.
//
// TDALLESize is DALL-E specific (256/512/1024) and Recraft has no 256 or 512
// sizes, so the size argument to Generate is ignored. The size sent is
// derived from the model instead - see ResolveSize.

interface

uses
  System.Generics.Collections,
  REST.Client,
  REST.Types,
  System.JSON,
  System.SysUtils,
  uImageGeneration,
  uDALLe2.DTO;

type
  TRecraftResponse = class(TGeneratedImagesClass)
  private
    FCredits: Integer;
    procedure ParseJsonToObj(const AJsonStr: string);
  public
    // Credits charged for the request, as reported by Recraft.
    property Credits: Integer read FCredits;
  end;

  TImageGenerationRecraft = class(TBaseImageGeneration)
  private const
    RasterModels: array[0..7] of string = (
      'recraftv4_1', 'recraftv4_1_pro', 'recraftv4_1_utility', 'recraftv4_1_utility_pro',
      'recraftv4', 'recraftv4_pro', 'recraftv3', 'recraftv2');
    VectorModels: array[0..7] of string = (
      'recraftv4_1_vector', 'recraftv4_1_pro_vector', 'recraftv4_1_utility_vector',
      'recraftv4_1_utility_pro_vector', 'recraftv4_vector', 'recraftv4_pro_vector',
      'recraftv3_vector', 'recraftv2_vector');
    // These refuse a request without a style_id and answer
    // "style references are required for model recraftv4_styles", so they are
    // listed only when the caller has a StyleId to send.
    StyleReferenceModels: array[0..3] of string = (
      'recraftv4_styles', 'recraftv4_styles_pro',
      'recraftv4_styles_vector', 'recraftv4_styles_pro_vector');
  private
    FEndpoint: string;
    FIncludeVectorModels: Boolean;
    FStyleId: string;
    function ResolveSize(const modelVersion: string): string;
    function DeserializeResponse(const AJsonStr: string): TRecraftResponse;
    procedure AddModel(const AName: string);
    function GetRandomSeed: Integer;
    procedure SetRandomSeed(AValue: Integer);
    procedure SetIncludeVectorModels(AValue: Boolean);
    procedure SetStyleId(const AValue: string);
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  public
    constructor Create(const APIKey: string; const endpoint: string = 'https://external.api.recraft.ai/v1');
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass; override;
    // Style, NegativePrompt and Aspect are inherited from TBaseImageGeneration
    // now that every provider can express them. Recraft style names are values
    // like 'realistic_image', 'digital_illustration', 'vector_illustration' or
    // 'icon'; empty lets Recraft pick the model default.

    // Retained spelling of the inherited Seed property, so existing callers
    // keep working.
    property RandomSeed: Integer read GetRandomSeed write SetRandomSeed;
    // Whether ModelInfo lists the *_vector (SVG output) models. Default True.
    property IncludeVectorModels: Boolean read FIncludeVectorModels write SetIncludeVectorModels;
    // A style reference created in the Recraft UI. Setting it also adds the
    // recraftv4_styles family to ModelInfo, since those models exist only to
    // apply such a reference. Empty (the default) leaves them out.
    property StyleId: string read FStyleId write SetStyleId;
  end;

implementation

uses
  System.DateUtils,
  System.Math;

{ TRecraftResponse }

procedure TRecraftResponse.ParseJsonToObj(const AJsonStr: string);
var
  LJsonObj: TJSONObject;
  LJsonArray: TJSONArray;
  LCreated: Int64;
  I: Integer;
begin
  LJsonObj := TJSONObject.ParseJSONValue(AJsonStr) as TJSONObject;
  if not Assigned(LJsonObj) then
    raise Exception.Create('Recraft: response is not a JSON object: ' + AJsonStr);
  try
    LCreated := LJsonObj.GetValue<Int64>('created', 0);
    if LCreated > 0 then
      created := UnixToDateTime(LCreated, False)
    else
      created := Now;
    FCredits := LJsonObj.GetValue<Integer>('credits', 0);

    LJsonArray := LJsonObj.GetValue<TJSONArray>('data');
    if Assigned(LJsonArray) then
    begin
      SetLength(FData, LJsonArray.Count);
      for I := 0 to LJsonArray.Count - 1 do
      begin
        data[I] := TDataClass.Create;
        data[I].url := LJsonArray.Items[I].GetValue<string>('url', '');
      end;
    end;
  finally
    LJsonObj.Free;
  end;
end;

{ TImageGenerationRecraft }

constructor TImageGenerationRecraft.Create(const APIKey: string; const endpoint: string);
begin
  inherited Create(APIKey);
  FEndpoint := endpoint;
  FIncludeVectorModels := True;
end;

function TImageGenerationRecraft.GetRandomSeed: Integer;
begin
  Result := Seed;
end;

procedure TImageGenerationRecraft.SetRandomSeed(AValue: Integer);
begin
  Seed := AValue;
end;

function IsV2OrV3(const AModel: string): Boolean;
begin
  Result := AModel.StartsWith('recraftv2') or AModel.StartsWith('recraftv3');
end;

procedure TImageGenerationRecraft.AddModel(const AName: string);
var
  LCaps: TImageCapabilities;
begin
  // Every model takes several images, a seed and an aspect ratio. The curated
  // styles and the negative prompt belong to V2 and V3.
  LCaps := [icMultiple, icAspect, icSeed];
  if IsV2OrV3(AName) then
    LCaps := LCaps + [icStyle, icNegativePrompt];
  if AName.EndsWith('_vector') then
    Include(LCaps, icVectorOutput);
  AddModelInfo(AName, AName, LCaps, 6);
end;

procedure TImageGenerationRecraft.SetIncludeVectorModels(AValue: Boolean);
begin
  if FIncludeVectorModels = AValue then
    Exit;
  FIncludeVectorModels := AValue;
  // Discard the cache so the next read rebuilds it. Doing this only when the
  // setting actually changes is what makes a plain read non-destructive.
  FModelInfo.Clear;
end;

procedure TImageGenerationRecraft.SetStyleId(const AValue: string);
begin
  if FStyleId = AValue then
    Exit;
  // Going between "have a style reference" and "have none" changes which
  // models can work, so the list has to be rebuilt.
  if (FStyleId = '') <> (AValue = '') then
    FModelInfo.Clear;
  FStyleId := AValue;
end;

function TImageGenerationRecraft.GetModelInfo: TObjectList<TImageModelInfo>;
var
  LName: string;
begin
  // Built once and then cached. FModelInfo owns its items, so clearing on every
  // read would free every TImageModelInfo already handed to a caller - and
  // callers keep them to drive a UI. Generate itself reads this property, via
  // ClampCount, so a destructive read left the caller holding dangling
  // pointers the moment it generated anything.
  if FModelInfo.Count = 0 then
  begin
    for LName in RasterModels do
      AddModel(LName);
    if FIncludeVectorModels then
      for LName in VectorModels do
        AddModel(LName);
    if FStyleId <> '' then
      for LName in StyleReferenceModels do
        if FIncludeVectorModels or not LName.EndsWith('_vector') then
          AddModel(LName);
  end;
  Result := FModelInfo;
end;

function TImageGenerationRecraft.ResolveSize(const modelVersion: string): string;
var
  LAspect: TImageAspect;
begin
  // The legacy TDALLESize argument never applied here: Recraft has no 256 or
  // 512, and the sizes available depend on the model. The neutral Aspect
  // property decides the shape and the model decides the scale.
  LAspect := FAspect;
  if LAspect = iaDefault then
    LAspect := iaSquare;

  // A ratio works with every model. An exact size has to be one from the
  // model's own list, which follows no formula.
  Result := AspectRatioText(LAspect);
end;

function TImageGenerationRecraft.DeserializeResponse(const AJsonStr: string): TRecraftResponse;
begin
  Result := TRecraftResponse.Create;
  try
    Result.ParseJsonToObj(AJsonStr);
  except
    FreeAndNil(Result);
    raise;
  end;
end;

function TImageGenerationRecraft.Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJSONBody: TJSONObject;
begin
  LRestClient := TRESTClient.Create(FEndpoint);
  try
    LRestClient.ReadTimeout := 120000;
    LRestRequest := TRESTRequest.Create(nil);
    LRestResponse := TRESTResponse.Create(nil);
    try
      LRestRequest.Client := LRestClient;
      LRestRequest.Response := LRestResponse;
      LRestRequest.Resource := '/images/generations';
      LRestRequest.Method := rmPOST;

      LRestRequest.AddParameter('accept', 'application/json', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
      LRestRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
      LRestRequest.AddParameter('Content-Type', 'application/json', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

      LJSONBody := TJSONObject.Create;
      try
        LJSONBody.AddPair('prompt', prompt);
        LJSONBody.AddPair('model', modelVersion);
        LJSONBody.AddPair('n', TJSONNumber.Create(ClampCount(modelVersion, n)));
        LJSONBody.AddPair('size', ResolveSize(modelVersion));
        LJSONBody.AddPair('response_format', 'url');
        // WebP is the default, and needs a codec to display. Vector output is
        // always SVG.
        if not modelVersion.EndsWith('_vector') then
          LJSONBody.AddPair('image_format', 'png');
        if not FStyle.IsEmpty and IsV2OrV3(modelVersion) then
          LJSONBody.AddPair('style', FStyle);
        if not FNegativePrompt.IsEmpty and IsV2OrV3(modelVersion) then
          LJSONBody.AddPair('negative_prompt', FNegativePrompt);
        if not FStyleId.IsEmpty then
          LJSONBody.AddPair('style_id', FStyleId);
        if FSeed >= 0 then
          LJSONBody.AddPair('random_seed', TJSONNumber.Create(FSeed));
        LRestRequest.AddBody(LJSONBody.ToString, ctAPPLICATION_JSON);
      finally
        LJSONBody.Free;
      end;

      FRequests.Execute(LRestRequest);

      if LRestResponse.StatusCode = 200 then
        Result := DeserializeResponse(LRestResponse.Content)
      else
        raise Exception.CreateFmt('Error %d: %s - %s',
          [LRestResponse.StatusCode, LRestResponse.StatusText, LRestResponse.Content]);
    finally
      LRestRequest.Free;
      LRestResponse.Free;
    end;
  finally
    LRestClient.Free;
  end;
end;

end.
