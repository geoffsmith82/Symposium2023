unit uEmbeddings.Ollama;

interface

uses
  System.Classes,
  System.JSON,
  System.SysUtils,
  System.Generics.Collections,
  REST.Client,
  REST.Types,
  uEmbeddings
  ;

const
  DEFAULT_OLLAMA_ENDPOINT = 'http://localhost:11434';
  DEFAULT_EMBEDDING_MODEL_OLLAMA = 'mxbai-embed-large:latest';

type
  TEmbeddingsOllama = class (TEmbeddingService)
  private
    FEndpoint: string;
  protected
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  public
    // AEndpoint: the Ollama server; empty falls back to localhost:11434.
    constructor Create(const AEndpoint: string = DEFAULT_OLLAMA_ENDPOINT);
    function Embeddings(const Texts: TArray<string>): TEmbeddings; override;
    property Endpoint: string read FEndpoint write FEndpoint;
  end;

implementation

constructor TEmbeddingsOllama.Create(const AEndpoint: string);
begin
  inherited Create(''); // Ollama needs no API key
  if AEndpoint.IsEmpty then
    FEndpoint := DEFAULT_OLLAMA_ENDPOINT
  else
    FEndpoint := AEndpoint;
end;

function TEmbeddingsOllama.Embeddings(const Texts: TArray<string>): TEmbeddings;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LJsonRequest: TJSONArray;
  LDataArray, LEmbeddingArray: TJSONArray;
  LJsonResponse : TJSONObject;
  LJson: TJSONObject;
  I, J: Integer;
begin
  LRestClient := nil;
  LRestRequest := nil;
  LRestResponse := nil;
  LJson := nil;

  try
    LRestClient := TRESTClient.Create(nil);
    LRestRequest := TRESTRequest.Create(nil);
    LRestResponse := TRESTResponse.Create(nil);

    LRestRequest.Client := LRestClient;
    LRestClient.BaseURL := FEndpoint;
    LRestRequest.Resource := '/api/embed';
    LRestRequest.Response := LRestResponse;
    LRestRequest.Method := TRESTRequestMethod.rmPOST;

    LJsonRequest := TJSONArray.Create;
    for I := 0 to High(Texts) do
      LJsonRequest.AddElement(TJSONString.Create(Texts[I]));

    LJson := TJSONObject.Create;
    LJson.AddPair('input', LJsonRequest);

    if FModel.IsEmpty then
      LJson.AddPair('model', DEFAULT_EMBEDDING_MODEL_OLLAMA)
    else
      LJson.AddPair('model', FModel);

    LRestRequest.AddBody(LJson.ToString, TRESTContentType.ctAPPLICATION_JSON);
    LRestRequest.Execute;

    if LRestResponse.StatusCode = 200 then
    begin
      LJsonResponse := TJSONObject.ParseJSONValue(LRestResponse.Content) as TJSONObject;
      try
        LDataArray := LJsonResponse.GetValue<TJSONArray>('embeddings');
        SetLength(Result, LDataArray.Count);

        for I := 0 to LDataArray.Count - 1 do
        begin
          LEmbeddingArray := LDataArray.Items[I] as TJSONArray;
          SetLength(Result[I], LEmbeddingArray.Count);
          for J := 0 to LEmbeddingArray.Count - 1 do
            Result[I][J] := (LEmbeddingArray.Items[J] as TJSONNumber).AsDouble;
        end;
      finally
        FreeAndNil(LJsonResponse);
      end;
    end
    else
      raise Exception.CreateFmt('Error: %d - %s', [LRestResponse.StatusCode, LRestResponse.StatusText]);

  finally
    FreeAndNil(LJson);
    FreeAndNil(LRestResponse);
    FreeAndNil(LRestRequest);
    FreeAndNil(LRestClient);
  end;
end;

function TEmbeddingsOllama.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  modelInfo : TBaseModelInfo;
begin
  if FModelInfo.Count = 0 then
  begin
    modelInfo := TBaseModelInfo.Create;
    modelInfo.modelName := DEFAULT_EMBEDDING_MODEL_OLLAMA;
    modelInfo.version := DEFAULT_EMBEDDING_MODEL_OLLAMA;
    FModelInfo.Add(modelInfo);
  end;
  Result := FModelInfo;
end;

end.
