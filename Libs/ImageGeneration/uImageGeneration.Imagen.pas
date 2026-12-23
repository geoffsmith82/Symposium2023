unit uImageGeneration.Imagen;

// Google has shut down every Imagen model, so this only gets errors now. Its
// documentation names the Gemini image models as the replacement.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.JSON,
  REST.Client,
  REST.Types,
  uImageGeneration,
  uDALLe2.DTO;

type
  TGeneratedImagesImagen = class(TGeneratedImagesClass)
  public
    // Optionally, here we could override or extend functionality
    // like converting base64 to image file or memory stream
    function SaveImagesToFiles(const Directory: string; const FilePrefix: string = 'img'): TArray<string>;
  end;

  TImageGenerationImagen = class(TBaseImageGeneration)
  private
    FEndpoint: string;
    FProjectID: string;
    FLocation: string;
    function GetAccessToken: string;
    function MakeImagenRequest(const Prompt: string; N: Integer; const ModelVersion: string): string;
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  public
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass; override;
    constructor Create(const APIKey, ProjectID, Location: string; const endpoint: string = 'https://us-central1-aiplatform.googleapis.com');
  end;

implementation

uses
  System.NetEncoding,
  System.IOUtils,
  System.DateUtils;

constructor TImageGenerationImagen.Create(const APIKey, ProjectID, Location: string; const endpoint: string);
begin
  inherited Create(APIKey);
  FProjectID := ProjectID;
  FLocation := Location;
  FEndpoint := endpoint;
end;

function TImageGenerationImagen.GetAccessToken: string;
begin
  // For real implementation, replace with OAuth2 token retrieval
  Result := FAPIKey;
end;

function TImageGenerationImagen.GetModelInfo: TObjectList<TImageModelInfo>;
begin
  if FModelInfo.Count = 0 then
    AddModelInfo('imagen', 'latest', [icMultiple, icAspect, icNegativePrompt], 4);
  Result := FModelInfo;
end;

function TImageGenerationImagen.MakeImagenRequest(const Prompt: string; N: Integer; const ModelVersion: string): string;
var
  Client: TRESTClient;
  Request: TRESTRequest;
  Response: TRESTResponse;
  JsonBody, Instance, Parameters: TJSONObject;
  AspectText: string;
  ResourcePath: string;
begin
  // Imagen takes an aspect ratio, not a pixel size, so the neutral Aspect
  // property is what it is given. The legacy TDALLESize used to be turned into
  // a pixel string here that Imagen does not accept.
  AspectText := AspectRatioText(FAspect);

  ResourcePath := Format('/v1/projects/%s/locations/%s/publishers/google/models/%s:predict', [
    FProjectID, FLocation, ModelVersion
  ]);

  Client := TRESTClient.Create(FEndpoint);
  try
    Request := TRESTRequest.Create(nil);
    Response := TRESTResponse.Create(nil);
    try
      Request.Client := Client;
      Request.Response := Response;
      Request.Resource := ResourcePath;
      Request.Method := rmPOST;

      Request.AddParameter('Authorization', 'Bearer ' + GetAccessToken, pkHTTPHEADER, [poDoNotEncode]);
      Request.AddParameter('Content-Type', 'application/json', pkHTTPHEADER, [poDoNotEncode]);

      Instance := TJSONObject.Create;
      Instance.AddPair('prompt', Prompt);

      Parameters := TJSONObject.Create;
      // sampleCount used to be hardcoded to 1, so asking for several images
      // silently produced one.
      Parameters.AddPair('sampleCount', TJSONNumber.Create(N));
      if AspectText <> '' then
        Parameters.AddPair('aspectRatio', AspectText);

      JsonBody := TJSONObject.Create;
      JsonBody.AddPair('instances', TJSONArray.Create(Instance));
      JsonBody.AddPair('parameters', Parameters);

      Request.AddBody(JsonBody.ToString, ctAPPLICATION_JSON);
      Request.Execute;

      if not (Response.StatusCode in [200, 201]) then
        raise Exception.CreateFmt('Error: %s', [Response.Content]);

      Result := Response.Content;
    finally
      Request.Free;
      Response.Free;
    end;
  finally
    Client.Free;
  end;
end;

function TImageGenerationImagen.Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass;
var
  Json: TJSONObject;
  Images: TJSONArray;
  ImgResult: TGeneratedImagesImagen;
  i: Integer;
begin
  Result := nil;
  Json := TJSONObject.ParseJSONValue(MakeImagenRequest(prompt, ClampCount(modelVersion, n), modelVersion)) as TJSONObject;
  if not Assigned(Json) then
    raise Exception.Create('Imagen: response is not a JSON object');
  try
    Images := Json.GetValue<TJSONArray>('predictions');
    if not Assigned(Images) then
      raise Exception.Create('Imagen: response contains no predictions');

    ImgResult := TGeneratedImagesImagen.Create;
    SetLength(ImgResult.Fdata, Images.Count);
    for i := 0 to Images.Count - 1 do
    begin
      ImgResult.data[i] := TDataClass.Create;
      // Imagen returns the image itself, not a link. This used to be assigned
      // to url, where every consumer treated it as an address and failed.
      ImgResult.data[i].b64 := Images.Items[i].GetValue<string>('bytesBase64Encoded', '');
      ImgResult.data[i].mimeType := Images.Items[i].GetValue<string>('mimeType', 'image/png');
    end;
    ImgResult.created := Now;
    Result := ImgResult;
  finally
    Json.Free;
  end;
end;

function TGeneratedImagesImagen.SaveImagesToFiles(const Directory, FilePrefix: string): TArray<string>;
var
  i: Integer;
  ImageBytes: TBytes;
  FilePath: string;
  Decoder: TBase64Encoding;
begin
  SetLength(Result, Length(Self.data));
  Decoder := TBase64Encoding.Create;
  try
    for i := 0 to High(Self.data) do
    begin
      // The payload moved from url to b64, where it belongs.
      ImageBytes := Decoder.DecodeStringToBytes(Self.data[i].b64);
      FilePath := TPath.Combine(Directory, Format('%s_%d.png', [FilePrefix, i + 1]));
      TFile.WriteAllBytes(FilePath, ImageBytes);
      Result[i] := FilePath;
    end;
  finally
    Decoder.Free;
  end;
end;

end.

