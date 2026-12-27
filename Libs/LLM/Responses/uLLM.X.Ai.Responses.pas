unit uLLM.X.Ai.Responses;

// Grok through xAI's Responses API. xAI now calls chat completions, which
// TXGrokAI uses, deprecated, and reads PDF files only here.
//
//   https://docs.grok.com/developers/rest-api-reference/inference/responses
//   https://docs.grok.com/developers/model-capabilities/files/chat-with-files
//
// xAI keeps each response for 30 days, unless the request says otherwise.

interface

uses
  System.JSON,
  System.Generics.Collections,
  uLLM,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types
  ;

type
  EXAIResponsesError = class(EOpenAIResponsesError);

  TXAIResponses = class(TOpenAIResponses)
  private
    FUploads: TDocumentUploads;
  protected
    class function ErrorClass: ELLMExceptionClass; override;
    function UseStrictFunctionSchema: Boolean; override;
    function CreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject; override;
    procedure AddDocument(AItem: TResponseInputItem; AAttachment: TChatAttachment); override;
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
  public
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    // Files are uploaded first, and xAI deletes them after a day
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
  end;

implementation

uses
  System.SysUtils,
  uLLM.X.Ai;

{ TXAIResponses }

constructor TXAIResponses.Create(const APIKey: string);
begin
  inherited Create(APIKey);
  BaseURL := 'https://api.x.ai';
  FUploads := TDocumentUploads.Create;
end;

destructor TXAIResponses.Destroy;
begin
  FreeAndNil(FUploads);
  inherited;
end;

class function TXAIResponses.ErrorClass: ELLMExceptionClass;
begin
  Result := EXAIResponsesError;
end;

function TXAIResponses.UseStrictFunctionSchema: Boolean;
begin
  Result := False; // not documented
end;

function TXAIResponses.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  if ASetting = csTopK then
    Result := '' // only xAI has it here
  else
    Result := inherited SettingProblem(ASetting, AModel);
end;

class function TXAIResponses.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if Result = '' then
    Result := PDFOnlyProblem(AAttachment, 'Grok');
end;

function TXAIResponses.CreateBody(AParams: TResponseCreateParams; AStream: Boolean): TJSONObject;
begin
  Result := inherited CreateBody(AParams, AStream);
  if AParams.Model = '' then
  begin
    Result.RemovePair('model').Free;
    Result.AddPair('model', DEFAULT_MODEL_XAI);
  end;
  // Not allowed together. The stored conversation has its own instructions.
  if AParams.PreviousResponseID <> '' then
    Result.RemovePair('instructions').Free;
end;

procedure TXAIResponses.AddDocument(AItem: TResponseInputItem; AAttachment: TChatAttachment);
begin
  if AAttachment.data = '' then
    AItem.AddFileURL(AAttachment.url)
  else
    // The expiry has to come before the file
    AItem.AddFile(FUploads.FileID(Self, AAttachment, BaseURL + FilesResource, FAPIKey, ErrorClass,
      ['purpose=assistants', 'expires_after=' + IntToStr(TDocumentUploads.LIFE_SECONDS)]));
end;

function TXAIResponses.GetModelInfo: TObjectList<TBaseModelInfo>;
var
  LChat: TXGrokAI;
  LModel, LCopy: TBaseModelInfo;
begin
  Result := FModelInfo;
  if FModelInfo.Count > 0 then
    Exit;
  LChat := TXGrokAI.Create(FAPIKey);
  try
    for LModel in LChat.ModelInfo do
    begin
      LCopy := TBaseModelInfo.Create;
      FModelInfo.Add(LCopy);
      LCopy.modelName := LModel.modelName;
      LCopy.version := LModel.version;
    end;
  finally
    LChat.Free;
  end;
end;

end.
