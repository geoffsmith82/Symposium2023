unit uLLM.Ollama;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

const
  DEFAULT_OLLAMA_ENDPOINT = 'http://localhost:11434';

type
  EOllamaError = class(ELLMException);

  // Local LLM chat via Ollama's OpenAI-compatible API. No API key is
  // required; point Endpoint at the Ollama server (default localhost:11434).
  // Chat, tool calling (model permitting), model listing and SSE streaming
  // all come from TOpenAICompatibleLLM.
  TOllama = class(TOpenAICompatibleLLM)
  private
    FEndpoint: string;
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function UserParamName: string; override;
  public
    constructor Create(const AEndpoint: string = DEFAULT_OLLAMA_ENDPOINT);
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    property Endpoint: string read FEndpoint write FEndpoint;
  end;

implementation

uses
  System.SysUtils;

{ TOllama }

constructor TOllama.Create(const AEndpoint: string);
begin
  inherited Create(''); // Ollama needs no API key
  if AEndpoint.IsEmpty then
    FEndpoint := DEFAULT_OLLAMA_ENDPOINT
  else
    FEndpoint := AEndpoint;
end;

function TOllama.BaseURL: string;
begin
  Result := FEndpoint;
end;

function TOllama.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_OLLAMA;
end;

function TOllama.UserParamName: string;
begin
  Result := ''; // listed as not supported
end;

function TOllama.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  if ASetting = csN then
    Result := NO_SUCH_SETTING;
end;

class function TOllama.ErrorClass: ELLMExceptionClass;
begin
  Result := EOllamaError;
end;

end.
