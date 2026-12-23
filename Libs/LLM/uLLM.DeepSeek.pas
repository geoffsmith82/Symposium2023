unit uLLM.DeepSeek;

interface

uses
  System.JSON,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EDeepSeekError = class(ELLMException);

  TDeepSeek = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function ChatCompletionsResource: string; override;
    function ModelsResource: string; override;
    function SeedParamName: string; override;
    function UserParamName: string; override;
    function UseStrictFunctionSchema: Boolean; override;
    function BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
  end;

implementation

{ TDeepSeek }

function TDeepSeek.BaseURL: string;
begin
  Result := 'https://api.deepseek.com';
end;

function TDeepSeek.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_DEEPSEEK;
end;

class function TDeepSeek.ErrorClass: ELLMExceptionClass;
begin
  Result := EDeepSeekError;
end;

function TDeepSeek.ChatCompletionsResource: string;
begin
  Result := '/chat/completions';
end;

function TDeepSeek.SeedParamName: string;
begin
  Result := ''; // none documented
end;

function TDeepSeek.UserParamName: string;
begin
  Result := 'user_id';
end;

function TDeepSeek.UseStrictFunctionSchema: Boolean;
begin
  Result := False; // only available on https://api.deepseek.com/beta
end;

function TDeepSeek.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  Result := inherited BuildRequestBodyJSON(ChatConfig, AMessages);
  // Thinking is on by default. When a request has tools, every later request
  // must then repeat the reasoning_content of all earlier turns or be refused
  // with a 400, and TChatMessage has nowhere to keep it.
  // https://api-docs.deepseek.com/guides/thinking_mode
  if Functions.Count > 0 then
    Result.AddPair('thinking', TJSONObject.Create.AddPair('type', 'disabled'));
end;

function TDeepSeek.ModelsResource: string;
begin
  Result := '/models';
end;

class function TDeepSeek.SupportsStructuredOutput: Boolean;
begin
  // DeepSeek API does not currently support json_schema response_format
  Result := False;
end;

end.
