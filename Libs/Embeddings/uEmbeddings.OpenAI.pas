unit uEmbeddings.OpenAI;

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

type
  TEmbeddingsOpenAI = class (TEmbeddingService)
  private
    FBaseURL: string;
  protected
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  public
    constructor Create(const APIKey: string);
    // The server, for a proxy or one that works like OpenAI's
    property BaseURL: string read FBaseURL write FBaseURL;
    function Embeddings(const Texts: TArray<string>): TEmbeddings; override;
  end;

const
  DEFAULT_EMBEDDING_MODEL_OPENAI = 'text-embedding-3-small';

implementation

constructor TEmbeddingsOpenAI.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FBaseURL := 'https://api.openai.com';
end;

function TEmbeddingsOpenAI.Embeddings(const Texts: TArray<string>): TEmbeddings;
var
  LModel: string;
begin
  LModel := FModel;
  if LModel.IsEmpty then
    LModel := DEFAULT_EMBEDDING_MODEL_OPENAI;
  Result := RequestEmbeddings(FBaseURL, '/v1/embeddings', LModel, Texts,
    procedure(ARequest: TRESTRequest)
    begin
      ARequest.AddAuthParameter('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
    end);
end;

function TEmbeddingsOpenAI.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  modelInfo : TBaseModelInfo;
begin
  if FModelInfo.Count = 0 then
  begin
    modelInfo := TBaseModelInfo.Create;
    modelInfo.modelName := 'text-embedding-3-small';
    modelInfo.version := 'text-embedding-3-small';
    FModelInfo.Add(modelInfo);

    modelInfo := TBaseModelInfo.Create;
    modelInfo.modelName := 'text-embedding-3-large';
    modelInfo.version := 'text-embedding-3-large';
    FModelInfo.Add(modelInfo);

    modelInfo := TBaseModelInfo.Create;
    modelInfo.modelName := 'text-embedding-ada-002';
    modelInfo.version := 'text-embedding-ada-002';
    FModelInfo.Add(modelInfo);
  end;
  Result := FModelInfo;
end;

end.
