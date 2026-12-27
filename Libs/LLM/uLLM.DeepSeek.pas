unit uLLM.DeepSeek;

interface

uses
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAICompatible
  ;

type
  EDeepSeekError = class(ELLMException);

  TDeepSeek = class(TOpenAICompatibleLLM)
  private type
    TUpload = record
      FileID: string;
      Time: TDateTime;
    end;
  private
    // By content, so a conversation uploads (and pays for) a document once
    FUploads: TDictionary<string, TUpload>;
    FUploadLock: TCriticalSection;
    function UploadDocument(AAttachment: TChatAttachment): string;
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
    // Documents are uploaded first, and DeepSeek deletes them after a day.
    // The text is read, but not charts and pictures.
    // https://api-docs.deepseek.com/guides/document_parsing
    class function SupportsDocuments: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.DateUtils,
  System.Hash,
  System.NetEncoding,
  System.Net.HttpClient,
  System.Net.URLClient,
  System.Net.Mime;

const
  UPLOAD_LIFE_SECONDS = 24 * 60 * 60;
  UPLOAD_REUSE_HOURS = 23; // never offer one that is about to be deleted

{ TDeepSeek }

constructor TDeepSeek.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  FUploads := TDictionary<string, TUpload>.Create;
  FUploadLock := TCriticalSection.Create;
end;

destructor TDeepSeek.Destroy;
begin
  FreeAndNil(FUploads);
  FreeAndNil(FUploadLock);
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
var
  LFileID: string;
begin
  CheckDocument(AAttachment);
  LFileID := UploadDocument(AAttachment);
  Result := TJSONObject.Create;
  Result.AddPair('type', 'file');
  Result.AddPair('file_id', LFileID);
end;

function TDeepSeek.UploadDocument(AAttachment: TChatAttachment): string;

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
  LKey: string;
  LUpload: TUpload;
  LHttp: THTTPClient;
  LForm: TMultipartFormData;
  LResponse: IHTTPResponse;
  LJSON: TJSONValue;
begin
  LKey := THashSHA2.GetHashString(AAttachment.mimeType + ':' + AAttachment.data);
  FUploadLock.Enter;
  try
    if FUploads.TryGetValue(LKey, LUpload) and (HoursBetween(Now, LUpload.Time) < UPLOAD_REUSE_HOURS) then
      Exit(LUpload.FileID);

    LForm := nil;
    LJSON := nil;
    LHttp := THTTPClient.Create;
    try
      LHttp.ResponseTimeout := 150000; // the file is read before the reply
      LForm := TMultipartFormData.Create;
      LForm.AddField('purpose', Purpose); // has to come before the file
      LForm.AddField('expires_after[anchor]', 'created_at');
      LForm.AddField('expires_after[seconds]', IntToStr(UPLOAD_LIFE_SECONDS));
      LForm.AddBytes('file', TNetEncoding.Base64String.DecodeStringToBytes(AAttachment.data),
        AAttachment.FileName, AAttachment.mimeType);
      LUpload.Time := Now;
      LResponse := LHttp.Post(BaseURL + '/files', LForm, nil,
        [TNetHeader.Create('Authorization', 'Bearer ' + FAPIKey)]);
      if (LResponse.StatusCode < 200) or (LResponse.StatusCode >= 300) then
        raise EDeepSeekError.CreateFmt('', LResponse.StatusCode, Format('Could not upload %s: %s',
          [AAttachment.DisplayName, ApiErrorMessage(LResponse.ContentAsString, LResponse.StatusText)]));
      LJSON := TJSONObject.ParseJSONValue(LResponse.ContentAsString);
      if not Assigned(LJSON) or not LJSON.TryGetValue<string>('id', LUpload.FileID) then
        raise EDeepSeekError.Create('The upload reply has no file id');
      FUploads.AddOrSetValue(LKey, LUpload);
      Result := LUpload.FileID;
    finally
      LJSON.Free;
      LForm.Free;
      LHttp.Free;
    end;
  finally
    FUploadLock.Leave;
  end;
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
