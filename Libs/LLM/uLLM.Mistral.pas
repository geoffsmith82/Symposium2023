unit uLLM.Mistral;

interface

uses
  System.JSON,
  REST.Client,
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EMistralError = class(ELLMException);

  TMistral = class(TOpenAICompatibleLLM)
  protected
    function BaseURL: string; override;
    function DefaultModel: string; override;
    class function ErrorClass: ELLMExceptionClass; override;
    function UseStrictFunctionSchema: Boolean; override;
    // Mistral refuses fields it does not know
    function SeedParamName: string; override;
    function UserParamName: string; override;
    // Mistral error bodies carry message/type at the top level rather than
    // inside an "error" object, or a "detail" text or list
    procedure HandleErrorResponse(AResponse: TRESTResponse); override;
    function DocumentPart(AAttachment: TChatAttachment): TJSONObject; override;
  public
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // Mistral OCR extracts the text of PDF, Office and similar files. If that
    // fails the model answers without the document, and there is no error.
    // https://docs.mistral.ai/capabilities/document_ai/document_qna
    class function SupportsDocuments: Boolean; override;
  end;

implementation

uses
  System.SysUtils;

{ TMistral }

function TMistral.BaseURL: string;
begin
  Result := 'https://api.mistral.ai';
end;

function TMistral.DefaultModel: string;
begin
  Result := DEFAULT_MODEL_MISTRAL;
end;

class function TMistral.ErrorClass: ELLMExceptionClass;
begin
  Result := EMistralError;
end;

function TMistral.UseStrictFunctionSchema: Boolean;
begin
  Result := False;
end;

function TMistral.SeedParamName: string;
begin
  Result := 'random_seed';
end;

function TMistral.UserParamName: string;
begin
  Result := '';
end;

procedure TMistral.HandleErrorResponse(AResponse: TRESTResponse);
var
  LJSONResponse: TJSONObject;
  LMessage: string;
  LType: string;
begin
  LMessage := ApiErrorMessage(AResponse.Content, AResponse.StatusText);
  LType := '';
  LJSONResponse := TJSONObject.ParseJSONValue(AResponse.Content) as TJSONObject;
  if Assigned(LJSONResponse) then
  try
    LJSONResponse.TryGetValue<string>('type', LType);
  finally
    FreeAndNil(LJSONResponse);
  end;
  raise EMistralError.CreateFmt(LType, AResponse.StatusCode, LMessage);
end;

class function TMistral.SupportsDocuments: Boolean;
begin
  Result := True;
end;

function TMistral.DocumentPart(AAttachment: TChatAttachment): TJSONObject;
begin
  CheckDocument(AAttachment);
  Result := TJSONObject.Create;
  Result.AddPair('type', 'document_url');
  if AAttachment.data.IsEmpty then
    Result.AddPair('document_url', AAttachment.url)
  else
    Result.AddPair('document_url', AAttachment.DataURL);
end;

function TMistral.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  if ASetting = csTopK then
    Result := '';
end;

class function TMistral.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

end.
