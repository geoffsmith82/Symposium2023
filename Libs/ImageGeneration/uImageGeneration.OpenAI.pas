unit uImageGeneration.OpenAI;

// OpenAI image generation.
//
// Two things changed under this unit and are reflected here:
//
//   * DALL-E 2 and DALL-E 3 stopped answering API calls on 12 May 2026, so
//     they are no longer listed. The gpt-image-1 family followed in October
//     and December 2026; gpt-image-2 goes on 10 February 2027.
//   * Every current gpt-image model returns base64 and never a URL, and
//     rejects the response_format parameter outright. Results therefore come
//     back in TDataClass.b64 rather than .url.
//
// Sizes are 1024 and up; nothing below that exists any more. The requested
// Aspect picks between the square, landscape and portrait sizes the model
// offers, and the legacy TDALLESize argument is ignored.

interface

uses
  System.Generics.Collections,
  REST.Client,
  REST.Types,
  System.JSON,
  System.SysUtils,
  uImageGeneration,
  uDALLe2.DTO
  ;

type
  TImageGenerationOpenAI = class(TBaseImageGeneration)
  private
    FEndpoint: string;
    function ResolveSize(const modelVersion: string): string;
    function ParseResponse(const AJson: string): TGeneratedImagesClass;
    function ErrorTextOf(AResponse: TRESTResponse): string;
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  public
    constructor Create(const APIKey: string; const endpoint: string = 'https://api.openai.com');
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string = 'gpt-image-2.6-flare'): TGeneratedImagesClass; override;
  end;

implementation

uses
  System.Math
  ;

const
  // Every current model accepts these three and nothing smaller.
  SizeSquare    = '1024x1024';
  SizeLandscape = '1536x1024';
  SizePortrait  = '1024x1536';

{ TImageGenerationOpenAI }

constructor TImageGenerationOpenAI.Create(const APIKey, endpoint: string);
begin
  inherited Create(APIKey);
  FEndpoint := endpoint;
end;

function TImageGenerationOpenAI.GetModelInfo: TObjectList<TImageModelInfo>;
const
  // No style, seed or negative prompt on any of them; the prompt carries all of
  // it. Up to 10 images per request.
  Caps = [icMultiple, icAspect];
begin
  // Built once. FModelInfo owns its items, so clearing here would free every
  // TImageModelInfo a caller had already been handed - and callers do keep
  // them, to drive a UI. Reading this property must never invalidate them.
  if FModelInfo.Count = 0 then
  begin
    AddModelInfo('gpt-image-2.6-flare', 'gpt-image-2.6-flare', Caps, 10);
    AddModelInfo('gpt-image-2.6-sunburst', 'gpt-image-2.6-sunburst', Caps, 10);
    AddModelInfo('gpt-image-2', 'gpt-image-2', Caps, 10);
  end;
  Result := FModelInfo;
end;

function TImageGenerationOpenAI.ResolveSize(const modelVersion: string): string;
var
  LWide, LTall: Integer;
begin
  if FAspect = iaDefault then
    Exit(SizeSquare);
  AspectRatio(FAspect, LWide, LTall);
  if LWide > LTall then
    Result := SizeLandscape
  else if LTall > LWide then
    Result := SizePortrait
  else
    Result := SizeSquare;
end;

function TImageGenerationOpenAI.ParseResponse(const AJson: string): TGeneratedImagesClass;
var
  LRoot: TJSONObject;
  LArray: TJSONArray;
  LItem: TJSONObject;
  LData: TArray<TDataClass>;
  I: Integer;
begin
  LRoot := TJSONObject.ParseJSONValue(AJson) as TJSONObject;
  if not Assigned(LRoot) then
    raise Exception.Create('OpenAI: response is not a JSON object');
  try
    LArray := LRoot.GetValue<TJSONArray>('data');
    if not Assigned(LArray) then
      raise Exception.Create('OpenAI: response contains no data array');

    Result := TGeneratedImagesClass.Create;
    try
      SetLength(LData, LArray.Count);
      for I := 0 to LArray.Count - 1 do
      begin
        LData[I] := TDataClass.Create;
        LItem := LArray.Items[I] as TJSONObject;
        // url for anything that still returns one, b64_json for the gpt-image
        // models, which is all of them today.
        LData[I].url := LItem.GetValue<string>('url', '');
        LData[I].b64 := LItem.GetValue<string>('b64_json', '');
        if LData[I].b64 <> '' then
          // The models emit PNG unless output_format asks otherwise, and this
          // request does not ask.
          LData[I].mimeType := 'image/png';
      end;
      Result.data := LData;
      Result.created := Now;
    except
      Result.Free;
      raise;
    end;
  finally
    LRoot.Free;
  end;
end;

function TImageGenerationOpenAI.ErrorTextOf(AResponse: TRESTResponse): string;
var
  LError: TJSONObject;
begin
  Result := '';
  // The body is not always JSON - a gateway can answer with HTML - so this must
  // not assume it is.
  if AResponse.JSONValue is TJSONObject then
  begin
    LError := TJSONObject(AResponse.JSONValue).GetValue<TJSONObject>('error');
    if Assigned(LError) then
      Result := LError.GetValue<string>('message', '');
  end;
  if Result = '' then
    Result := AResponse.Content;
end;

function TImageGenerationOpenAI.Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LJson: TJSONObject;
begin
  LClient := TRESTClient.Create(FEndpoint);
  try
    // gpt-image-2 reasons before it draws, so allow generously for it.
    LClient.ReadTimeout := 180000;
    LRequest := TRESTRequest.Create(nil);
    LResponse := TRESTResponse.Create(nil);
    try
      LRequest.Client := LClient;
      LRequest.Response := LResponse;
      LRequest.Method := rmPOST;
      LRequest.Resource := '/v1/images/generations';
      LRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey,
        TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
      LRequest.AddParameter('Content-Type', 'application/json',
        TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

      LJson := TJSONObject.Create;
      try
        LJson.AddPair('prompt', TJSONString.Create(prompt));
        LJson.AddPair('model', modelVersion);
        LJson.AddPair('n', TJSONNumber.Create(ClampCount(modelVersion, n)));
        LJson.AddPair('size', ResolveSize(modelVersion));
        // response_format is deliberately absent: the gpt-image models reject
        // it and always answer with base64.
        LRequest.AddBody(LJson.ToString, ctAPPLICATION_JSON);
      finally
        FreeAndNil(LJson);
      end;

      FRequests.Execute(LRequest);

      if LResponse.StatusCode = 200 then
        Result := ParseResponse(LResponse.Content)
      else
        raise Exception.CreateFmt('OpenAI error %d: %s',
          [LResponse.StatusCode, ErrorTextOf(LResponse)]);
    finally
      FreeAndNil(LRequest);
      FreeAndNil(LResponse);
    end;
  finally
    FreeAndNil(LClient);
  end;
end;

end.
