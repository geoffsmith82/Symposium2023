unit uEmbeddings;

interface

uses
  System.Classes,
  System.JSON,
  System.SysUtils,
  System.Generics.Collections,
  REST.Client,
  REST.Types,
  uAIRequest
  ;

type
  TEmbedding = TArray<Double>;
  TEmbeddings = TArray<TEmbedding>;

  TBaseModelInfo = class
    modelName: string;
    version: string;
  end;


  TEmbeddingService = class abstract(TAIService)
  protected
    FApiKey: string;
    FModel: string;
    FModelInfo : TObjectList<TBaseModelInfo>;
    function GetModelInfo: TObjectList<TBaseModelInfo>; virtual; abstract;
    // Asks for the embeddings of ATexts, in the form that all providers share.
    // APrepare adds what is special: the key, and parameters.
    function RequestEmbeddings(const ABaseURL, AResource, AModel: string;
      const ATexts: TArray<string>; const APrepare: TProc<TRESTRequest>): TEmbeddings;
  public
    function Embeddings(const Texts: TArray<string>): TEmbeddings; virtual; abstract;
    constructor Create(APIKey: string);
    destructor Destroy; override;
    property ModelInfo: TObjectList<TBaseModelInfo> read GetModelInfo;
    // Embedding model to request; each service falls back to its own default when empty
    property Model: string read FModel write FModel;
  end;

function CosineDistance(const Vector1, Vector2: TEmbedding): Double;

implementation


function CosineDistance(const Vector1, Vector2: TEmbedding): Double;
var
  DotProduct, Magnitude1, Magnitude2: Double;
  i: Integer;
begin
  DotProduct := 0;
  Magnitude1 := 0;
  Magnitude2 := 0;

  // Calculate dot product and magnitudes
  for i := 0 to Length(Vector1) - 1 do
  begin
    DotProduct := DotProduct + (Vector1[i] * Vector2[i]);
    Magnitude1 := Magnitude1 + Sqr(Vector1[i]);
    Magnitude2 := Magnitude2 + Sqr(Vector2[i]);
  end;

  Magnitude1 := Sqrt(Magnitude1);
  Magnitude2 := Sqrt(Magnitude2);

  // Calculate cosine distance
  Result := 1 - (DotProduct / (Magnitude1 * Magnitude2));
end;

{ TEmbeddingService }

constructor TEmbeddingService.Create(APIKey: string);
begin
  inherited Create;
  FAPIKey := APIKey;
  FModelInfo := TObjectList<TBaseModelInfo>.Create;
end;

destructor TEmbeddingService.Destroy;
begin
  FreeAndNil(FModelInfo);
  inherited;
end;

// What the provider says is wrong, or the start of a reply that is not JSON
function ErrorText(AResponse: TRESTResponse): string;
const
  SHOWN = 200;
var
  LRoot, LError: TJSONValue;
begin
  Result := '';
  LRoot := TJSONObject.ParseJSONValue(AResponse.Content);
  try
    LError := nil;
    if LRoot is TJSONObject then
      LError := TJSONObject(LRoot).GetValue('error');
    if LError is TJSONObject then
      LError := TJSONObject(LError).GetValue('message');
    if LError is TJSONString then
      Result := LError.Value;
  finally
    LRoot.Free;
  end;
  if Result = '' then
    Result := AResponse.Content.Trim.Substring(0, SHOWN);
end;

function TEmbeddingService.RequestEmbeddings(const ABaseURL, AResource, AModel: string;
  const ATexts: TArray<string>; const APrepare: TProc<TRESTRequest>): TEmbeddings;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LBody: TJSONObject;
  LInput, LList, LVector: TJSONArray;
  LReply: TJSONValue;
  LText: string;
  I, J: Integer;
begin
  Result := nil;
  LClient := nil;
  LRequest := nil;
  LResponse := nil;
  LBody := nil;
  LReply := nil;
  try
    LClient := TRESTClient.Create(ABaseURL);
    LRequest := TRESTRequest.Create(nil);
    LResponse := TRESTResponse.Create(nil);
    LRequest.Client := LClient;
    LRequest.Response := LResponse;
    LRequest.Method := TRESTRequestMethod.rmPOST;
    LRequest.Resource := AResource;
    LRequest.ReadTimeout := 120000; // the default of 30 seconds can be too short

    LBody := TJSONObject.Create;
    LInput := TJSONArray.Create;
    LBody.AddPair('input', LInput);
    for LText in ATexts do
      LInput.Add(LText);
    LBody.AddPair('model', AModel);
    LRequest.AddBody(LBody.ToString, TRESTContentType.ctAPPLICATION_JSON);
    if Assigned(APrepare) then
      APrepare(LRequest);

    FRequests.Execute(LRequest);
    if LResponse.StatusCode <> 200 then
      raise Exception.CreateFmt('Error: %d - %s %s',
        [LResponse.StatusCode, LResponse.StatusText, ErrorText(LResponse)]);

    LReply := TJSONObject.ParseJSONValue(LResponse.Content);
    // Ollama has the vectors themselves, the others have objects with them
    if not (LReply is TJSONObject) or
      not (LReply.TryGetValue<TJSONArray>('data', LList) or
        LReply.TryGetValue<TJSONArray>('embeddings', LList)) then
      raise Exception.Create('The reply has no embeddings: ' + ErrorText(LResponse));
    SetLength(Result, LList.Count);
    for I := 0 to LList.Count - 1 do
    begin
      if LList.Items[I] is TJSONArray then
        LVector := TJSONArray(LList.Items[I])
      else
        LVector := LList.Items[I].GetValue<TJSONArray>('embedding');
      SetLength(Result[I], LVector.Count);
      for J := 0 to LVector.Count - 1 do
        Result[I][J] := (LVector.Items[J] as TJSONNumber).AsDouble;
    end;
  finally
    LReply.Free;
    LBody.Free;
    LRequest.Free;
    LResponse.Free;
    LClient.Free;
  end;
end;

end.
