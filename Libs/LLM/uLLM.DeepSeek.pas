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
  private
    FUploads: TDocumentUploads;
    function Thinking: Boolean;
  protected
    function DocumentPart(AAttachment: TChatAttachment): TJSONObject; override;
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
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // Documents are uploaded first, and DeepSeek deletes them after a day.
    // The text is read, but not charts and pictures.
    // https://api-docs.deepseek.com/guides/document_parsing
    class function SupportsDocuments: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
  end;

implementation

uses
  System.SysUtils;

{ TDeepSeek }

constructor TDeepSeek.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FUploads := TDocumentUploads.Create;
end;

destructor TDeepSeek.Destroy;
begin
  FreeAndNil(FUploads);
  inherited;
end;

class function TDeepSeek.SupportsDocuments: Boolean;
begin
  Result := True;
end;

class function TDeepSeek.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if (Result = '') and AAttachment.data.IsEmpty then
    Result := 'DeepSeek needs the file itself, not a web address';
end;

function TDeepSeek.DocumentPart(AAttachment: TChatAttachment): TJSONObject;

  // Spreadsheets and e-books are converted without the document parser
  function Purpose: string;
  begin
    if AAttachment.mimeType.Contains('spreadsheet') or AAttachment.mimeType.Contains('ms-excel') or
       AAttachment.mimeType.Contains('epub') or AAttachment.mimeType.Contains('mobipocket') then
      Result := 'user_data'
    else
      Result := 'text_recognition';
  end;

var
  LFileID: string;
begin
  CheckDocument(AAttachment);
  LFileID := FUploads.FileID(Self, AAttachment, BaseURL + '/files', FAPIKey, ErrorClass,
    ['purpose=' + Purpose, 'expires_after[anchor]=created_at',
     'expires_after[seconds]=' + IntToStr(TDocumentUploads.LIFE_SECONDS)]);
  Result := TJSONObject.Create;
  Result.AddPair('type', 'file');
  Result.AddPair('file_id', LFileID);
end;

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

function TDeepSeek.Thinking: Boolean;
begin
  // See BuildRequestBodyJSON
  Result := Functions.Count = 0;
end;

function TDeepSeek.BuildRequestBodyJSON(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
begin
  Result := inherited BuildRequestBodyJSON(ChatConfig, AMessages);
  // Thinking is on by default. When a request has tools, every later request
  // must then repeat the reasoning_content of all earlier turns or be refused
  // with a 400, and TChatMessage has nowhere to keep it.
  // https://api-docs.deepseek.com/guides/thinking_mode
  if not Thinking then
    Result.AddPair('thinking', TJSONObject.Create.AddPair('type', 'disabled'));
end;

function TDeepSeek.ModelsResource: string;
begin
  Result := '/models';
end;

function TDeepSeek.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  case ASetting of
    csN: Result := NO_SUCH_SETTING;
    csPresencePenalty, csFrequencyPenalty: Result := 'DeepSeek no longer supports it';
    csTemperature:
      if Thinking then
        Result := 'it has no effect while DeepSeek is thinking';
    csTopP:
      // The two models are opposites here
      if Thinking = AModel.Contains('-pro') then
        Result := AModel + ' uses a fixed value';
  end;
end;

class function TDeepSeek.SupportsStructuredOutput: Boolean;
begin
  // DeepSeek API does not currently support json_schema response_format
  Result := False;
end;

end.
