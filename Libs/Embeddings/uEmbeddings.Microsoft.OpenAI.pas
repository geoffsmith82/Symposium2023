unit uEmbeddings.Microsoft.OpenAI;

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
  TEmbeddingMicrosoftOpenAI = class(TEmbeddingService)
  protected
    FEndPoint : string;
  public
    function Embeddings(const Texts: TArray<string>): TEmbeddings; override;
    constructor Create(const APIKey: string; const Endpoint: string);
  end;

implementation

const
  // A name that the Azure user chose, so it stays what it was: with another one,
  // programs that rely on it get a 404, or vectors unlike those they have stored
  DEFAULT_DEPLOYMENT = 'text-embedding-ada-002';
  API_VERSION = '2024-10-21'; // same as uLLM.Azure

constructor TEmbeddingMicrosoftOpenAI.Create(const APIKey, Endpoint: string);
begin
  inherited Create(APIKey);
  FEndPoint := Endpoint;
end;

function TEmbeddingMicrosoftOpenAI.Embeddings(const Texts: TArray<string>): TEmbeddings;
var
  LDeployment: string;
begin
  // Model is the name of the deployment, which the Azure user chooses
  LDeployment := FModel;
  if LDeployment = '' then
    LDeployment := DEFAULT_DEPLOYMENT;
  Result := RequestEmbeddings(FEndPoint, '/openai/deployments/{deployment-id}/embeddings',
    LDeployment, Texts,
    procedure(ARequest: TRESTRequest)
    begin
      ARequest.AddParameter('deployment-id', LDeployment, pkURLSEGMENT);
      ARequest.AddParameter('api-version', API_VERSION, pkQUERY);
      // Authorization: Bearer is only for Entra ID tokens
      ARequest.AddAuthParameter('api-key', FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
    end);
end;

end.
