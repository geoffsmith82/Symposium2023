unit uLLM.X.Ai;

interface

uses
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EXAiError = class(ELLMException);

  TXGrokAI = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function MaxTokensParamName: string; override;
    function UseStrictFunctionSchema: Boolean; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
  end;

implementation

uses
  System.SysUtils;

{ TXGrokAI }

function TXGrokAI.BaseURL: string;
begin
  Result := 'https://api.x.ai';
end;

function TXGrokAI.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_XAI;
end;

class function TXGrokAI.ErrorClass: ELLMExceptionClass;
begin
  Result := EXAiError;
end;

function TXGrokAI.UseStrictFunctionSchema: Boolean;
begin
  Result := False;
end;

function TXGrokAI.MaxTokensParamName: string;
begin
  Result := 'max_completion_tokens';
end;

class function TXGrokAI.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if Result <> '' then
    Result := 'Grok only accepts plain text documents here. The XAIResponses provider accepts PDF files';
end;

function TXGrokAI.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  // The penalties and n are what the models answered on 2026-12-28. The
  // documentation is less strict.
  case ASetting of
    csPresencePenalty, csFrequencyPenalty:
      Result := 'Grok does not support it';
    csStop:
      // Every current Grok model reasons, unless its name says otherwise
      if not AModel.Contains('non-reasoning') then
        Result := 'Grok''s reasoning models do not support it';
    csN:
      if AModel.IsEmpty or AModel.StartsWith('grok-4.6') or AModel.StartsWith('grok-4.7') then
        Result := 'Grok 4.6 and 4.7 only return one answer';
  end;
end;

class function TXGrokAI.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
