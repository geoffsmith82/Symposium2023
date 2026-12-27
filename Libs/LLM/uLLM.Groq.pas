unit uLLM.Groq;

interface

uses
  System.JSON,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EGroqError = class(ELLMException);

  TGroqLLM = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function MaxTokensParamName: string; override;
    function BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject; override;
  public
    // Structured output cannot be streamed, so it arrives as a single chunk
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
  end;

implementation

{ TGroqLLM }

function TGroqLLM.BaseURL: string;
begin
  Result := 'https://api.groq.com/openai/';
end;

function TGroqLLM.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_GROQ;
end;

class function TGroqLLM.ErrorClass: ELLMExceptionClass;
begin
  Result := EGroqError;
end;

function TGroqLLM.MaxTokensParamName: string;
begin
  Result := 'max_completion_tokens';
end;

// https://console.groq.com/docs/structured-outputs: "Streaming and tool use
// are not currently supported with Structured Outputs."
function TGroqLLM.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  if Assigned(ChatConfig.ResponseSchema) and (Functions.Count > 0) then
    raise EGroqError.Create('Groq does not support structured output together with functions');
  Result := inherited BuildRequestBodyJSON(ChatConfig, AMessages);
end;

function TGroqLLM.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
begin
  if not Assigned(ChatConfig.ResponseSchema) then
    Exit(inherited ChatCompletionStream(ChatConfig, AMessages, AOnChunk));
  Result := ChatCompletion(ChatConfig, AMessages);
  if Assigned(AOnChunk) then
    AOnChunk(Result.Content, True);
end;

function TGroqLLM.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  case ASetting of
    csN: Result := 'Groq only returns one answer';
    csPresencePenalty, csFrequencyPenalty: Result := 'none of Groq''s models support it yet';
  end;
end;

class function TGroqLLM.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
