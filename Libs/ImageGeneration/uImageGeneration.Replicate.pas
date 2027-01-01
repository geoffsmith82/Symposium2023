unit uImageGeneration.Replicate;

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
  TUrls = class
    cancel: string;
    get: string;
  end;

  TPredictionInfo = class
  private
    FId: string;
    FVersion: string;
    FPrompt: string;  // This is part of the 'input' field in the JSON
    FLogs: string;
    FError: Variant;  // or you can use another type if you know more details about possible values
    FStatus: string;
    FCreatedAt: TDateTime; // Note: you might need to convert the JSON date string to TDateTime
    FUrls: TUrls;
  public
    property Id: string read FId write FId;
    property Version: string read FVersion write FVersion;
    property Prompt: string read FPrompt write FPrompt;
    property Logs: string read FLogs write FLogs;
    property Error: Variant read FError write FError;
    property Status: string read FStatus write FStatus;
    property CreatedAt: TDateTime read FCreatedAt write FCreatedAt;
    property Urls: TUrls read FUrls write FUrls;

    constructor Create;
    destructor Destroy; override;
  end;

  TInput = class
  private
    FPrompt: string;
  public
    property Prompt: string read FPrompt write FPrompt;
  end;

  TMetrics = class
  private
    FPredictTime: Double;
  public
    property PredictTime: Double read FPredictTime write FPredictTime;
  end;

  TJsonRepresentation = class
  private
    FId: string;
    FVersion: string;
    FInput: TInput;
    FLogs: string;
    FOutput: TArray<string>;
    FError: Variant;  // Using Variant to handle potential null value
    FStatus: string;
    FCreatedAt: TDateTime;
    FStartedAt: TDateTime;
    FCompletedAt: TDateTime;
    FMetrics: TMetrics;
    FUrls: TUrls;
    procedure ParseJsonToObj(const AJsonStr: string);
  public
    property Id: string read FId write FId;
    property Version: string read FVersion write FVersion;
    property Input: TInput read FInput write FInput;
    property Logs: string read FLogs write FLogs;
    property Output: TArray<string> read FOutput write FOutput;
    property Error: Variant read FError write FError;
    property Status: string read FStatus write FStatus;
    property CreatedAt: TDateTime read FCreatedAt write FCreatedAt;
    property StartedAt: TDateTime read FStartedAt write FStartedAt;
    property CompletedAt: TDateTime read FCompletedAt write FCompletedAt;
    property Metrics: TMetrics read FMetrics write FMetrics;
    property Urls: TUrls read FUrls write FUrls;

    constructor Create;
    destructor Destroy; override;
  end;



  TImageGenerationReplicate = class(TBaseImageGeneration)
  private
    FEndpoint : string;
    FPollTimeoutMs: Integer;
    procedure StopPrediction(const AId: string);
    function WaitForPrediction(APrediction: TPredictionInfo): string;
    function DoGenerate(const APrompt, AModel: string): TGeneratedImagesClass;
    function DeserializePredictionInfo(const AJsonStr: string): TPredictionInfo;
    function GetPredictionDetails(const Prediction: TPredictionInfo; out IsCompleted: Boolean): string;
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  public
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass; override;
    function GetBalance: Double;
    constructor Create(const APIKey: string; const endpoint: string = 'https://api.replicate.com');
    // Replicate runs the model on demand, so a cold start can take longer than
    // the generation itself. Generate blocks for up to this long waiting for
    // the prediction to finish, then raises. Default 120 seconds. A TimeLimit
    // that is longer takes its place.
    property PollTimeoutMs: Integer read FPollTimeoutMs write FPollTimeoutMs;
  end;

implementation

uses
  System.DateUtils,
  System.Diagnostics,
  System.Math,
  uAIRequest
  ;

constructor TJsonRepresentation.Create;
begin
  inherited;
  FInput := TInput.Create;
  FMetrics := TMetrics.Create;
  FUrls := TUrls.Create;
end;

destructor TJsonRepresentation.Destroy;
begin
  FInput.Free;
  FMetrics.Free;
  FUrls.Free;
  inherited;
end;

{ TImageGenerationReplicate }


constructor TImageGenerationReplicate.Create(const APIKey, endpoint: string);
begin
  inherited Create(APIKey);
  FEndPoint := endpoint;
  // Was 40 seconds, which a cold-started image model routinely exceeds.
  FPollTimeoutMs := 120000;
end;

function TImageGenerationReplicate.DeserializePredictionInfo(const AJsonStr: string): TPredictionInfo;
var
  LJsonValue: TJSONValue;
  LJsonObject: TJSONObject;
  LInputObj: TJSONObject;
  LUrlsObj: TJSONObject;
begin
  Result := TPredictionInfo.Create;

  LJsonValue := TJSONObject.ParseJSONValue(AJsonStr);
  if not Assigned(LJsonValue) then
    raise Exception.Create('Invalid JSON string');

  try
    if LJsonValue is TJSONObject then
    begin
      LJsonObject := LJsonValue as TJSONObject;

      Result.Id := LJsonObject.GetValue<string>('id');
      Result.Version := LJsonObject.GetValue<string>('version');

      // Extracting input.prompt
      LInputObj := LJsonObject.GetValue<TJSONObject>('input');
      if Assigned(LInputObj) then
        Result.Prompt := LInputObj.GetValue<string>('prompt');

      Result.Logs := LJsonObject.GetValue<string>('logs', '');
   //   Result.Error := JsonObject.GetValue<Variant>('error');
      Result.Status := LJsonObject.GetValue<string>('status');

      // Convert JSON date string to TDateTime
      Result.CreatedAt := ISO8601ToDate(LJsonObject.GetValue<string>('created_at'));

      // Extracting urls object
      LUrlsObj := LJsonObject.GetValue<TJSONObject>('urls');
      if Assigned(LUrlsObj) then
      begin
        Result.Urls.cancel := LUrlsObj.GetValue<string>('cancel');
        Result.Urls.get := LUrlsObj.GetValue<string>('get');
      end;
    end;
  finally
    LJsonValue.Free;
  end;
end;

function TImageGenerationReplicate.GetPredictionDetails(const Prediction: TPredictionInfo; out IsCompleted: Boolean): string;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJSONValue: TJSONValue;
  LJSONObj: TJSONObject;
  LError: TJSONValue;
  LStatus, LErrorText: string;
begin
  Result := '';
  IsCompleted := False;

  if not Assigned(Prediction) then
    raise Exception.Create('Prediction object is not assigned');

  LRestClient := TRESTClient.Create(FEndpoint);
  try
    LRestRequest := TRESTRequest.Create(nil);
    LRestResponse := TRESTResponse.Create(nil);
    try
      LRestRequest.Client := LRestClient;
      LRestRequest.Response := LRestResponse;

      LRestRequest.Resource := '/v1/predictions/{predictionId}';
      LRestRequest.AddParameter('predictionId', Prediction.Id, TRESTRequestParameterKind.pkURLSEGMENT);

      LRestRequest.Method := rmGET;

      // Adding the Authorization header
      LRestRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [TRESTRequestParameterOption.poDoNotEncode]);

      // Execute the request
      FRequests.Execute(LRestRequest);

      if LRestResponse.StatusCode = 200 then
      begin
        LJSONValue := TJSONObject.ParseJSONValue(LRestResponse.Content);
        try
          if Assigned(LJSONValue) and (LJSONValue is TJSONObject) then
          begin
            LJSONObj := LJSONValue as TJSONObject;
            LStatus := LJSONObj.GetValue<string>('status');
            if LStatus = 'succeeded' then
            begin
              IsCompleted := True;
              Result := LRestResponse.Content;
            end
            else if (LStatus = 'failed') or (LStatus = 'canceled') or (LStatus = 'aborted') then
            begin
              // These are final. Polling on would only end in a misleading
              // timeout, so report what Replicate said.
              LErrorText := '';
              LError := LJSONObj.GetValue('error');
              if Assigned(LError) and not (LError is TJSONNull) then
                LErrorText := ': ' + LError.Value;
              raise Exception.CreateFmt('Replicate: prediction %s%s', [LStatus, LErrorText]);
            end;
          end;
        finally
          LJSONValue.Free;
        end;
      end
      else
      begin
        raise Exception.CreateFmt('Error fetching prediction details: %s', [LRestResponse.Content]);
      end;

    finally
      LRestRequest.Free;
      LRestResponse.Free;
    end;

  finally
    LRestClient.Free;
  end;
end;

procedure TJsonRepresentation.ParseJsonToObj(const AJsonStr: string);
var
  LJsonObj: TJSONObject;
  LJsonValue: TJSONValue;
  LJsonArray: TJSONArray;
  I: Integer;
begin

  LJsonObj := TJSONObject.ParseJSONValue(AJsonStr) as TJSONObject;
  try
    Id := LJsonObj.GetValue<string>('id');
    Version := LJsonObj.GetValue<string>('version');

    LJsonValue := LJsonObj.GetValue('input');
    if Assigned(LJsonValue) and (LJsonValue is TJSONObject) then
      Input.Prompt := TJSONObject(LJsonValue).GetValue<string>('prompt');

    Logs := LJsonObj.GetValue<string>('logs', '');

    LJsonValue := LJsonObj.GetValue('output');
    if Assigned(LJsonValue) and (LJsonValue is TJSONArray) then
    begin
      LJsonArray := LJsonValue as TJSONArray;
      SetLength(FOutput, LJsonArray.Count);
      for I := 0 to LJsonArray.Count - 1 do
        Output[I] := LJsonArray.Items[I].Value;
    end
    else if Assigned(LJsonValue) and (LJsonValue is TJSONString) then
    begin
    //  LJsonArray := LJsonValue as TJSONArray;
      SetLength(FOutput, 1);
     // for I := 0 to LJsonArray.Count - 1 do
        Output[0] := LJsonValue.Value;
    end;

    Error := LJsonObj.GetValue('error').Value;
    Status := LJsonObj.GetValue<string>('status');

    CreatedAt := ISO8601ToDate(LJsonObj.GetValue<string>('created_at'));
    // Not guaranteed to be present
    if LJsonObj.GetValue<string>('started_at', '') <> '' then
      StartedAt := ISO8601ToDate(LJsonObj.GetValue<string>('started_at'));
    CompletedAt := ISO8601ToDate(LJsonObj.GetValue<string>('completed_at'));

    LJsonValue := LJsonObj.GetValue('metrics');
    if Assigned(LJsonValue) and (LJsonValue is TJSONObject) then
      Metrics.PredictTime := TJSONObject(LJsonValue).GetValue<Double>('predict_time');

    LJsonValue := LJsonObj.GetValue('urls');
    if Assigned(LJsonValue) and (LJsonValue is TJSONObject) then
    begin
      Urls.Cancel := TJSONObject(LJsonValue).GetValue<string>('cancel');
      Urls.Get := TJSONObject(LJsonValue).GetValue<string>('get');
    end;
  finally
    LJsonObj.Free;
  end;
end;

// Replicate charges for as long as the model runs, so stop it when nobody
// waits for the result any more
procedure TImageGenerationReplicate.StopPrediction(const AId: string);
const
  PATIENCE = 3000;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
begin
  try
    LClient := TRESTClient.Create(FEndpoint);
    try
      LRequest := TRESTRequest.Create(LClient);
      LRequest.Client := LClient;
      LRequest.Timeout := PATIENCE;
      LRequest.Method := rmPOST;
      LRequest.Resource := '/v1/predictions/{predictionId}/cancel';
      LRequest.AddParameter('predictionId', AId, pkURLSEGMENT);
      LRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey, pkHTTPHEADER, [poDoNotEncode]);
      // Not through FRequests, which sends nothing more after a cancel
      LRequest.Execute;
    finally
      LClient.Free; // and the request
    end;
  except
    // The caller is told why it stopped; that matters more than this
  end;
end;

// Returns the details of the finished prediction
function TImageGenerationReplicate.WaitForPrediction(APrediction: TPredictionInfo): string;
const
  INTERVAL = 500;
var
  LStopwatch: TStopwatch;
  LCompleted: Boolean;
  LPatience: Integer;
begin
  LPatience := Max(PollTimeoutMs, FRequests.SilenceLimitMs);
  LStopwatch := TStopwatch.StartNew;
  try
    repeat
      Result := GetPredictionDetails(APrediction, LCompleted);
      if LCompleted then
        Exit;
      FRequests.Wait(INTERVAL);
    until LStopwatch.ElapsedMilliseconds > LPatience;
  except
    on ELLMStopped do
    begin
      StopPrediction(APrediction.Id);
      raise;
    end;
  end;
  StopPrediction(APrediction.Id);
  // Running out of patience used to fall through and be treated as
  // success, which then indexed an empty output array. Say so instead.
  raise Exception.CreateFmt('Replicate: prediction did not finish within %d seconds',
    [LPatience div 1000]);
end;

function TImageGenerationReplicate.Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass;
var
  LPrompt, LModel: string;
  LResult: TGeneratedImagesClass;
begin
  LPrompt := prompt;
  LModel := modelVersion;
  LResult := nil;
  // It takes several requests, which share the time limit
  FRequests.RunLimited(
    procedure
    begin
      LResult := DoGenerate(LPrompt, LModel);
    end);
  Result := LResult;
end;

function TImageGenerationReplicate.DoGenerate(const APrompt, AModel: string): TGeneratedImagesClass;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJSONBody: TJSONObject;
  LInputJSON: TJSONObject;
  LResponseString: String;
  LPrediction: TPredictionInfo;
  LVersion : string;
  i : Integer;
  LData: TArray<TDataClass>;
  LRepresentation : TJsonRepresentation;
begin
  LVersion := '';
  Result := nil;
  for i := 0 to ModelInfo.Count - 1 do
  begin
    if ModelInfo[i].modelName = AModel then
    begin
      LVersion := ModelInfo[i].version;
      Break;
    end;
  end;

  if LVersion.IsEmpty then
    raise Exception.Create('Could not find model ' + AModel);

  LRestClient := TRESTClient.Create(FEndPoint);
  try
    LRestRequest := TRESTRequest.Create(nil);
    LRestResponse := TRESTResponse.Create(nil);

    try
      LRestRequest.Client := LRestClient;
      LRestRequest.Response := LRestResponse;
      LRestRequest.Resource := '/v1/predictions';
      LRestRequest.Method := rmPOST;

      // Set headers using AddParameter
      LRestRequest.AddParameter('Content-Type', 'application/json', TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
      LRestRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

      // Set JSON body
      LJSONBody := TJSONObject.Create;
      try
        LJSONBody.AddPair('version', LVersion);
        LInputJSON := TJSONObject.Create;
        LInputJSON.AddPair('prompt', APrompt);
        // If you have other parameters like 'n' or 'size' to send with the request, add them to the InputJSON here.
        LJSONBody.AddPair('input', LInputJSON);
        LRestRequest.AddBody(LJSONBody.ToString, ctAPPLICATION_JSON);
      finally
        LJSONBody.Free;
      end;

      FRequests.Execute(LRestRequest);

      // Handle response
      if (LRestResponse.StatusCode = 200) or (LRestResponse.StatusCode = 201) then
      begin
        //ResponseString := RestResponse.Content;  // Return the response content. Modify as necessary.
        LPrediction := DeserializePredictionInfo(LRestResponse.Content);
        try
          LResponseString := WaitForPrediction(LPrediction);
        finally
          FreeAndNil(LPrediction);
        end;

        LRepresentation := TJsonRepresentation.Create;
        try
          LRepresentation.ParseJsonToObj(LResponseString);

          if Length(LRepresentation.Output) = 0 then
            raise Exception.Create('Replicate: prediction finished with no output');

          Result := TGeneratedImagesClass.Create;

          // Output is an array of image URLs. This used to size the result from
          // Length(Output[0]) - the character count of the first URL - leaving
          // the array mostly nil for every caller to trip over.
          SetLength(LData, Length(LRepresentation.Output));
          Result.data := LData;
          for i := 0 to Length(LRepresentation.Output) - 1 do
          begin
            Result.data[i] := TDataClass.Create;
            Result.data[i].url := LRepresentation.Output[i];
          end;
          Result.created := LRepresentation.CreatedAt;
        finally
          FreeAndNil(LRepresentation);
        end;
      end
      else
      begin
        raise Exception.CreateFmt('Error %d: %s', [LRestResponse.StatusCode, LRestResponse.StatusText]);
      end;

    finally
      LRestRequest.Free;
      LRestResponse.Free;
    end;

  finally
    LRestClient.Free;
  end;
end;

function TImageGenerationReplicate.GetBalance: Double;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJSONValue: TJSONObject;
begin
  FModelInfo.Clear;

  LRestClient := TRESTClient.Create(FEndpoint);
  try
    LRestRequest := TRESTRequest.Create(nil);
    LRestResponse := TRESTResponse.Create(nil);
    try
      LRestRequest.Client := LRestClient;
      LRestRequest.Response := LRestResponse;
      LRestRequest.Resource := '/v1/balance';

      LRestRequest.Method := rmGET;

      LRestRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [TRESTRequestParameterOption.poDoNotEncode]);

      FRequests.Execute(LRestRequest);

      if LRestResponse.StatusCode = 200 then
      begin
        LJSONValue := TJSONObject.ParseJSONValue(LRestResponse.Content) as TJSONObject;
        if Assigned(LJSONValue) then
        try
          LJSONValue.TryGetValue('balance', Result);
        finally
          FreeAndNil(LJSONValue);
        end;
      end
      else
        // A failed balance read used to return 0.00 silently, which reads as a
        // real answer.
        raise Exception.CreateFmt('Replicate balance failed, error %d: %s',
          [LRestResponse.StatusCode, LRestResponse.StatusText]);

    finally
      LRestRequest.Free;
      LRestResponse.Free;
    end;

  finally
    LRestClient.Free;
  end;
end;

function TImageGenerationReplicate.GetModelInfo: TObjectList<TImageModelInfo>;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJSONValue: TJSONObject;
  LJSONVersion: TJSONObject;
  LJSONArray: TJSONArray;
  I: Integer;
  LModelInfo: TImageModelInfo;
begin
  if FModelInfo.Count > 0 then
  begin
    Result := FModelInfo;
    Exit;
  end;

  LRestClient := TRESTClient.Create(FEndpoint);
  try
    LRestRequest := TRESTRequest.Create(nil);
    LRestResponse := TRESTResponse.Create(nil);
    try
      LRestRequest.Client := LRestClient;
      LRestRequest.Response := LRestResponse;
      LRestRequest.Resource := '/v1/collections/text-to-image';

      LRestRequest.Method := rmGET;

      LRestRequest.AddParameter('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [TRESTRequestParameterOption.poDoNotEncode]);

      FRequests.Execute(LRestRequest);

      if LRestResponse.StatusCode = 200 then
      begin
        LJSONValue := TJSONObject.ParseJSONValue(LRestResponse.Content) as TJSONObject;

        if Assigned(LJSONValue) and Assigned(LJSONValue.GetValue('models')) then
        begin
          LJSONArray := LJSONValue.GetValue('models') as TJSONArray;
          for I := 0 to LJSONArray.Count - 1 do
          begin
            // Every Replicate model declares its own input schema, so nothing
            // beyond the prompt can be assumed here. Capabilities stay empty
            // and MaxImages stays 1 until this unit reads that schema.
            LModelInfo := TImageModelInfo.Create;
            LModelInfo.modelName := LJSONArray.Items[I].GetValue<string>('name');
            // null for a model that has no published version
            if LJSONArray.Items[I].TryGetValue<TJSONObject>('latest_version', LJSONVersion) and
               Assigned(LJSONVersion.GetValue('id')) then
              LModelInfo.version := LJSONVersion.GetValue<string>('id');
            FModelInfo.Add(LModelInfo);
          end;
        end;

        FreeAndNil(LJSONValue);
      end
      else
        // Returning an empty model list used to be indistinguishable from
        // "this account has no models", which sent callers looking in the
        // wrong place. A bad key shows up here.
        raise Exception.CreateFmt('Replicate model list failed, error %d: %s',
          [LRestResponse.StatusCode, LRestResponse.StatusText]);

    finally
      LRestRequest.Free;
      LRestResponse.Free;
    end;

  finally
    LRestClient.Free;
  end;
  Result := FModelInfo;
end;

{ TPredictionInfo }

constructor TPredictionInfo.Create;
begin
  FUrls := TUrls.Create;
end;

destructor TPredictionInfo.Destroy;
begin
  FreeAndNil(FUrls);
  inherited;
end;

end.
