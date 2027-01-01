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
  LModel: string;
begin
  LModel := FModel;
  if LModel.IsEmpty then
    LModel := DEFAULT_EMBEDDING_MODEL_OLLAMA;
  Result := RequestEmbeddings(FEndpoint, '/api/embed', LModel, Texts, nil);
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
