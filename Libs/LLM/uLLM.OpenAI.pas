unit uLLM.OpenAI;

interface

uses
  System.JSON,
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EOpenAIError = class(ELLMException);

  TOpenAI = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function MaxTokensParamName: string; override;
    function SupportsStoreParam: Boolean; override;
    function DocumentPart(AAttachment: TChatAttachment): TJSONObject; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // Chat completions takes PDF files only, and not by address. The Responses
    // API (TOpenAIResponses) also takes addresses and Office files.
    // https://developers.openai.com/api/docs/guides/file-inputs
    class function SupportsDocuments: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
  end;

implementation

uses
  System.SysUtils;

{ TOpenAI }

function TOpenAI.BaseURL: string;
begin
  Result := 'https://api.openai.com';
end;

function TOpenAI.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_OPENAI;
end;

class function TOpenAI.ErrorClass: ELLMExceptionClass;
begin
  Result := EOpenAIError;
end;

function TOpenAI.MaxTokensParamName: string;
begin
  // Newer OpenAI models reject the legacy max_tokens parameter
  Result := 'max_completion_tokens';
end;

function TOpenAI.SupportsStoreParam: Boolean;
begin
  Result := True;
end;

class function TOpenAI.SupportsDocuments: Boolean;
begin
  Result := True;
end;

class function TOpenAI.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if (Result <> '') or AAttachment.IsTextDocument then
    Exit;
  if AAttachment.data.IsEmpty then
    Result := 'OpenAI chat needs the file itself, not a web address. The Responses API accepts addresses'
  else if not SameText(AAttachment.mimeType, MIME_PDF) then
    Result := 'OpenAI chat accepts PDF and plain text files. The Responses API accepts Office files too';
end;

function TOpenAI.DocumentPart(AAttachment: TChatAttachment): TJSONObject;
begin
  CheckDocument(AAttachment);
  Result := FileDataPart(AAttachment);
end;

function TOpenAI.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  if Result = '' then
    Result := OpenAIModelProblem(ASetting, AModel);
end;

class function TOpenAI.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
