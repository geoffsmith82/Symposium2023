unit uImageGeneration.Gemini;

// Google image generation with the Gemini image models, called Nano Banana.
// They replace Imagen, which Google shut down on 17 August 2026.
//
//   https://ai.google.dev/gemini-api/docs/image-generation
//   https://ai.google.dev/api/interactions-api
//
// The key is an ordinary Gemini API key; Imagen needed a Google Cloud project
// and an OAuth token. A request makes one image: the API has no image count.
// The size is the default of about one megapixel, and the TDALLESize argument
// is ignored.

interface

uses
  System.SysUtils,
  System.Generics.Collections,
  System.JSON,
  uImageGeneration,
  uDALLe2.DTO;

const
  DEFAULT_IMAGE_MODEL_GEMINI = 'gemini-nano-banana-3';

type
  TImageGenerationGemini = class(TBaseImageGeneration)
  private
    FEndpoint: string;
    function BuildRequest(const APrompt, AModel: string): string;
    function ParseResponse(const AJson: string): TGeneratedImagesClass;
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  public
    constructor Create(const APIKey: string; const AEndpoint: string = 'https://generativelanguage.googleapis.com');
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string = DEFAULT_IMAGE_MODEL_GEMINI): TGeneratedImagesClass; override;
  end;

implementation

uses
  REST.Client,
  REST.Types;

const
  // The version of the interactions API that this unit was written for
  API_REVISION = '2026-05-20';

constructor TImageGenerationGemini.Create(const APIKey, AEndpoint: string);
begin
  inherited Create(APIKey);
  FEndpoint := AEndpoint;
end;

function TImageGenerationGemini.GetModelInfo: TObjectList<TImageModelInfo>;
const
  // gemini-2.5-flash-image is left out: it shuts down on 15 March 2027
  MODELS: array[0..4] of string = (DEFAULT_IMAGE_MODEL_GEMINI, 'gemini-nano-banana-2.1',
    'gemini-3.1-flash-lite-image', 'gemini-3.1-flash-image', 'gemini-3-pro-image');
var
  LName: string;
begin
  if FModelInfo.Count = 0 then
    for LName in MODELS do
      AddModelInfo(LName, LName, [icAspect], 1);
  Result := FModelInfo;
end;

function TImageGenerationGemini.BuildRequest(const APrompt, AModel: string): string;
var
  LBody, LFormat: TJSONObject;
begin
  LBody := TJSONObject.Create;
  try
    LBody.AddPair('model', AModel);
    LBody.AddPair('input', APrompt);
    // Google keeps every request for later follow-ups unless told not to
    LBody.AddPair('store', TJSONBool.Create(False));
    LFormat := TJSONObject.Create;
    LBody.AddPair('response_format', LFormat);
    LFormat.AddPair('type', 'image');
    LFormat.AddPair('mime_type', 'image/png');
    if FAspect <> iaDefault then
      LFormat.AddPair('aspect_ratio', AspectRatioText(FAspect));
    Result := LBody.ToJSON;
  finally
    LBody.Free;
  end;
end;

function TImageGenerationGemini.ParseResponse(const AJson: string): TGeneratedImagesClass;
var
  LReply, LStep, LPart: TJSONValue;
  LSteps, LContent: TJSONArray;
  LItem: TDataClass;
  LType, LText: string;
begin
  LText := '';
  Result := TGeneratedImagesClass.Create;
  try
    Result.created := Now;
    LReply := TJSONObject.ParseJSONValue(AJson);
    try
      if not (LReply is TJSONObject) then
        raise Exception.Create('Gemini image generation: the reply is not a JSON object');
      if LReply.TryGetValue<TJSONArray>('steps', LSteps) then
        for LStep in LSteps do
        begin
          // A thought step can hold drafts of the image, which are not results
          if (LStep.GetValue<string>('type', '') <> 'model_output') or
             not LStep.TryGetValue<TJSONArray>('content', LContent) then
            Continue;
          for LPart in LContent do
          begin
            LType := LPart.GetValue<string>('type', '');
            if LType = 'text' then
              LText := LText + LPart.GetValue<string>('text', '')
            else if LType = 'image' then
            begin
              LItem := TDataClass.Create;
              Result.data := Result.data + [LItem];
              LItem.b64 := LPart.GetValue<string>('data', '');
              LItem.url := LPart.GetValue<string>('uri', '');
              LItem.mimeType := LPart.GetValue<string>('mime_type', '');
            end;
          end;
        end;
      if Length(Result.data) = 0 then
      begin
        // The model may say why, for instance that it declines the request
        if LText = '' then
          LText := LReply.GetValue<string>('errors[0].message', '');
        raise Exception.CreateFmt('Gemini returned no image (%s). %s',
          [LReply.GetValue<string>('status', 'no status'), LText]);
      end;
    finally
      LReply.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TImageGenerationGemini.Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
begin
  LClient := TRESTClient.Create(FEndpoint);
  try
    LClient.ReadTimeout := 300000; // the documentation asks for 300 seconds
    LRequest := TRESTRequest.Create(LClient);
    LResponse := TRESTResponse.Create(LClient);
    LRequest.Client := LClient;
    LRequest.Response := LResponse;
    LRequest.Timeout := 300000; // or its own default overrules the client's
    LRequest.Method := rmPOST;
    LRequest.Resource := '/v1beta/interactions';
    LRequest.AddParameter('x-goog-api-key', FAPIKey, pkHTTPHEADER, [poDoNotEncode]);
    LRequest.AddParameter('Api-Revision', API_REVISION, pkHTTPHEADER, [poDoNotEncode]);
    LRequest.AddBody(BuildRequest(prompt, modelVersion), ctAPPLICATION_JSON);
    FRequests.Execute(LRequest);
    if (LResponse.StatusCode < 200) or (LResponse.StatusCode > 299) then
      raise Exception.CreateFmt('Gemini image generation: %d %s', [LResponse.StatusCode, LResponse.Content]);
    Result := ParseResponse(LResponse.Content);
  finally
    LClient.Free; // and what it owns
  end;
end;

end.
