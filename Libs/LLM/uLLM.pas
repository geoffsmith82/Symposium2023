unit uLLM;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  uLLM.Functions
  ;

const
  // Default model per provider, used when TChatSettings.model is left empty.
  // Kept together so refreshing models is a one-file change.
  DEFAULT_MODEL_OPENAI      = 'gpt-5.2';
  DEFAULT_MODEL_AZURE       = 'gpt-4o';  // doubles as the default deployment name
  DEFAULT_MODEL_ANTHROPIC   = 'claude-opus-5';
  DEFAULT_MODEL_GEMINI      = 'gemini-3.6-flash';
  DEFAULT_MODEL_GROQ        = 'openai/gpt-oss-120b';
  DEFAULT_MODEL_XAI         = 'grok-4.6';
  DEFAULT_MODEL_DEEPSEEK    = 'deepseek-v4-flash';
  DEFAULT_MODEL_MISTRAL     = 'mistral-small-latest';
  DEFAULT_MODEL_OPENROUTER  = 'openai/gpt-4o-mini';  // OpenRouter ids need the vendor/ prefix
  DEFAULT_MODEL_HUGGINGFACE = 'meta-llama/Llama-3.1-70B-Instruct';
  DEFAULT_MODEL_OLLAMA      = 'llama3.2';  // must be pulled on the Ollama server

type
  TOnLog = reference to procedure(inLog:string);
  TRESTClientCreatedProc = reference to procedure(AClient: TObject; ARequest: TObject);
  // Streaming callback: AChunk is the newly received piece of the answer;
  // ADone is True on the final call (AChunk may be empty then).
  TOnChatChunk = reference to procedure(const AChunk: string; ADone: Boolean);

  TChatMessage = class
    Role: string;
    Content: string;
    function AsJSON: TJSONObject; virtual;
  end;

  TChatAttachment = class
    mimeType : string;
    data: string;
    url: string;
  end;

{$M+}
  TFunctionMessage = class(TChatMessage)
  private
    FId : string;
  public
    function_name: string;
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  published
    property Id : string read FId write FId;
  end;

  TFunctionCallMessage = class(TChatMessage)
  private
    FJSON : TJSONObject;
  public
    constructor Create(function_call_json: TJSONArray);
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  end;
{$M-}

{$M+}
  TChatVisionMessage = class(TChatMessage)
  protected
    FImageURLs : TObjectList<TChatAttachment>;
  public
    MessageType: string;
    procedure AddImageURL(const Url: string);
    procedure AddImageFile(const Filename: string; const mimeType: string);
    procedure AddImageStream(stream: TStream; const mimeType: string);
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  published
    property Attachments: TObjectList<TChatAttachment> read FImageURLs;
  end;
{$M-}



  TChatToolCall = record
    Id : String;
    &Type : string;
    FunctionCall: string;
    Arguments: string;
  end;


  TGeminiUsageMetadata = record
    PromptTokenCount: Cardinal;
    CandidatesTokenCount: Cardinal;
    TotalTokenCount: Cardinal;
  end;

  TChatSettings = record
     model : string;
     temperature : Double;
     top_p : Double;
     top_k : Double;
     seed : Integer;
     json_mode : Boolean;
     n : Integer;
     stop : string;
     max_tokens : Integer;
     presence_penalty : Double;
     frequency_penalty : Double;
     user : string;
     store : Boolean;
     // Server-side conversation state (OpenAI Responses API): chain this
     // request onto a stored response. Any number of requests may chain off
     // the SAME id, so a stored context can be forked by several sessions
     // (and shared prefixes hit the provider's prompt cache).
     PreviousResponseID : string;
     ResponseSchema : TClass;
     ResponseSchemaName : string;
     class operator Initialize (out Dest: TChatSettings);
  end;


  TChatResponse = record
    Content : string;
    Role: string;
    Completion_Tokens : Cardinal;
    Finish_Reason: string;
    System_Fingerprint: string;
    Prompt_Tokens : Cardinal;
    // Prompt tokens served from the provider's cache (billed at a reduced
    // rate). 0 when the provider does not report it.
    Cached_Tokens : Cardinal;
    Total_Tokens : Cardinal;
    Tool_Calls : TArray<TChatToolCall>;
    Usage: TGeminiUsageMetadata;
    Log_Id : string;
    Model : string;
    ChatConfig : TChatSettings;
  end;


  TParameterDictionary = TDictionary<string, string>;

  TOnChatMessageMessageResults = procedure(ASessionID: Int64; AChatResponse: TChatResponse) of object;

  TPrompt = class
  private
    FPromptText: string;
    FParameters: TParameterDictionary;
    function ReplaceParameters: string;
    procedure SetParameter(const Key, Value: string);
    function GetParameter(const Key: string): string;
  public
    constructor Create(const APromptText: string);
    destructor Destroy; override;
    function AsString: string;
    property Parameters[const Key: string]: string read GetParameter write SetParameter;
  end;

  ELLMException = class(Exception)
  private
    FStatusCode: Integer;
    FErrorType: string;
  public
    constructor Create(const AMessage: string); overload;
    constructor Create(const AErrorType, AMessage: string); overload;
    constructor CreateFmt(const AErrorType: string; AStatusCode: Integer; const AMessage: string); overload;
    property StatusCode: Integer read FStatusCode;
    property ErrorType: string read FErrorType;
  end;

  ELLMExceptionClass = class of ELLMException;

  ELLMFunctionError = class(ELLMException);
  ELLMJSONError = class(ELLMException);


  TBaseModelInfo = class
    modelName: string;
    version: string;
  end;

{$M+}
  TBaseLLM = class abstract
  private
    FOnLog: TOnLog;
    FMaxToolCallDepth: Integer;
  protected
    FAPIKey : string;
    FFunctions : TFunctionRegistry;
    FModelInfo : TObjectList<TBaseModelInfo>;
    FToolCallDepth: Integer;
    function GetModelInfo: TObjectList<TBaseModelInfo>; virtual; abstract;
    function BuildResponseFormatJSON(ASchema: TClass; const ASchemaName: string): TJSONObject; virtual;
    // Raw JSON schema for ASchema; AStrict additionally enforces OpenAI
    // strict-mode rules (additionalProperties:false, all fields required).
    function BuildSchemaJSON(ASchema: TClass; AStrict: Boolean = True): TJSONObject;
    // Guard the tool-call continuation loop. Call EnterToolCall before
    // re-entering ChatCompletion for a tool_calls response and LeaveToolCall
    // in a matching finally block.
    procedure EnterToolCall;
    procedure LeaveToolCall;
  public
    constructor Create(const APIKey: string);
    destructor Destroy; override;
    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; virtual; abstract;
    // Streamed chat. Providers with server-side streaming override this; the
    // default falls back to a regular ChatCompletion and delivers the whole
    // answer as a single chunk. Blocks the calling thread; AOnChunk fires on
    // that same thread - wrap in a TTask and marshal UI updates yourself.
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; virtual;
    function Completion(const AQuestion: string; const AModel: string): string; virtual; abstract;
    class function CreateChatMessage: TChatMessage; virtual;
    class function CreateChatVisionMessage: TChatVisionMessage; virtual;
    class function SupportsStructuredOutput: Boolean; virtual;
    // True when the provider honors TChatSettings.PreviousResponseID /
    // store (server-side conversation state, e.g. the OpenAI Responses
    // API) and returns the stored response id in TChatResponse.Log_Id.
    // Callers keep the id themselves, so several independent sessions can
    // chain off one stored context.
    class function SupportsServerSideHistory: Boolean; virtual;
    class function SchemaFallbackPrompt(ASchema: TClass): string;
    procedure Log(const AMessage: string);
    property OnLog: TOnLog read FOnLog write FOnLog;
    property MaxToolCallDepth: Integer read FMaxToolCallDepth write FMaxToolCallDepth;
  published
    property ModelInfo: TObjectList<TBaseModelInfo> read GetModelInfo;
    property Functions: TFunctionRegistry read FFunctions;
  end;
{$M-}

var
  OnRESTClientCreated: TRESTClientCreatedProc;

procedure NotifyRESTClientCreated(AClient: TObject; ARequest: TObject);

implementation

uses
  NetEncoding,
  PasDantic.SchemaGenerator
  ;

procedure NotifyRESTClientCreated(AClient: TObject; ARequest: TObject);
begin
  if Assigned(OnRESTClientCreated) then
    OnRESTClientCreated(AClient, ARequest);
end;

{ ELLMException }

constructor ELLMException.Create(const AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := 0;
  FErrorType := '';
end;

constructor ELLMException.Create(const AErrorType, AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := 0;
  FErrorType := AErrorType;
end;

constructor ELLMException.CreateFmt(const AErrorType: string; AStatusCode: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := AStatusCode;
  FErrorType := AErrorType;
end;

procedure TBaseLLM.Log(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AMessage);
end;

{ TPrompt }

constructor TPrompt.Create(const APromptText: string);
begin
  FPromptText := APromptText;
  FParameters := TParameterDictionary.Create;
end;

destructor TPrompt.Destroy;
begin
  FParameters.Free;
  inherited;
end;

function TPrompt.GetParameter(const Key: string): string;
begin
  Result := FParameters[Key];
end;

function TPrompt.AsString: string;
begin
  Result := ReplaceParameters;
end;

function TPrompt.ReplaceParameters: string;
var
  LParam: TPair<string, string>;
begin
  Result := FPromptText;
  for LParam in FParameters do
  begin
    Result := StringReplace(Result, '{' + LParam.Key + '}', LParam.Value, [rfReplaceAll, rfIgnoreCase]);
  end;
end;

procedure TPrompt.SetParameter(const Key: string; const Value: string);
begin
  FParameters.AddOrSetValue(Key, Value);
end;

{ TBaseOpenAI }

constructor TBaseLLM.Create(const APIKey: string);
begin
  FAPIKey := APIKey;
  FModelInfo := TObjectList<TBaseModelInfo>.Create;
  FMaxToolCallDepth := 10;
end;

// Atomic: an LLM instance may serve concurrent requests (the Intelligence
// components allow overlapping calls). The depth budget is shared across
// concurrent tool loops on the same instance.
procedure TBaseLLM.EnterToolCall;
begin
  if AtomicIncrement(FToolCallDepth) > FMaxToolCallDepth then
  begin
    AtomicDecrement(FToolCallDepth);
    raise ELLMFunctionError.CreateFmt('tool_call_depth_exceeded', 0,
      Format('Tool-call loop exceeded MaxToolCallDepth (%d) iterations', [FMaxToolCallDepth]));
  end;
end;

procedure TBaseLLM.LeaveToolCall;
begin
  if AtomicDecrement(FToolCallDepth) < 0 then
    AtomicIncrement(FToolCallDepth);
end;

function TBaseLLM.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
begin
  Result := ChatCompletion(ChatConfig, AMessages);
  if Assigned(AOnChunk) then
    AOnChunk(Result.Content, True);
end;

class function TBaseLLM.CreateChatMessage: TChatMessage;
begin
  Result := TChatMessage.Create;
end;

class function TBaseLLM.CreateChatVisionMessage: TChatVisionMessage;
begin
  Result := TChatVisionMessage.Create;
end;

destructor TBaseLLM.Destroy;
begin
  FreeAndNil(FModelInfo);
  inherited;
end;

class function TBaseLLM.SupportsStructuredOutput: Boolean;
begin
  Result := False;
end;

class function TBaseLLM.SupportsServerSideHistory: Boolean;
begin
  Result := False;
end;

procedure EnforceStrictSchema(AObj: TJSONObject); forward;

procedure EnforceStrictSchema(AObj: TJSONObject);
var
  LType: TJSONValue;
  LProps: TJSONObject;
  LItems: TJSONValue;
  LRequired: TJSONArray;
  I: Integer;
begin
  LType := AObj.GetValue('type');
  if not Assigned(LType) then
    Exit;

  if LType.Value = 'object' then
  begin
    // Add additionalProperties: false if not present
    if AObj.GetValue('additionalProperties') = nil then
      AObj.AddPair('additionalProperties', TJSONBool.Create(False));

    // Ensure ALL properties are in required array (OpenAI strict mode)
    LProps := AObj.GetValue<TJSONObject>('properties');
    if Assigned(LProps) then
    begin
      LRequired := TJSONArray.Create;
      for I := 0 to LProps.Count - 1 do
      begin
        LRequired.Add(LProps.Pairs[I].JsonString.Value);
        // Recurse into each property
        if LProps.Pairs[I].JsonValue is TJSONObject then
          EnforceStrictSchema(TJSONObject(LProps.Pairs[I].JsonValue));
      end;
      // Remove existing required array and replace with complete one
      AObj.RemovePair('required').Free;
      AObj.AddPair('required', LRequired);
    end;
  end
  else if LType.Value = 'array' then
  begin
    LItems := AObj.GetValue('items');
    if Assigned(LItems) and (LItems is TJSONObject) then
      EnforceStrictSchema(TJSONObject(LItems));
  end;
end;

function TBaseLLM.BuildSchemaJSON(ASchema: TClass; AStrict: Boolean): TJSONObject;
begin
  Result := GenerateJSONSchema(ASchema);
  if AStrict then
    EnforceStrictSchema(Result);
end;

function TBaseLLM.BuildResponseFormatJSON(ASchema: TClass; const ASchemaName: string): TJSONObject;
var
  LSchema: TJSONObject;
  LSchemaWrapper: TJSONObject;
begin
  // Default: OpenAI-compatible json_schema response_format
  LSchema := GenerateJSONSchema(ASchema);

  // Recursively enforce strict mode requirements:
  // - additionalProperties: false on all objects
  // - all properties listed in required array
  EnforceStrictSchema(LSchema);

  LSchemaWrapper := TJSONObject.Create;
  LSchemaWrapper.AddPair('name', ASchemaName);
  LSchemaWrapper.AddPair('strict', TJSONBool.Create(True));
  LSchemaWrapper.AddPair('schema', LSchema);

  Result := TJSONObject.Create;
  Result.AddPair('type', 'json_schema');
  Result.AddPair('json_schema', LSchemaWrapper);
end;

class function TBaseLLM.SchemaFallbackPrompt(ASchema: TClass): string;
var
  LSchema: TJSONObject;
begin
  LSchema := GenerateJSONSchema(ASchema);
  try
    Result := 'You must respond with valid JSON matching this schema:' + sLineBreak +
              LSchema.Format;
  finally
    LSchema.Free;
  end;
end;

{ TChatVisionMessage }

procedure TChatVisionMessage.AddImageFile(const filename: string; const mimeType: string);
var
  fs : TFileStream;
begin
  fs := nil;
  try
    fs := TFileStream.Create(filename, fmOpenRead);
    AddImageStream(fs, mimeType);
  finally
    FreeAndNil(fs);
  end;
end;

procedure TChatVisionMessage.AddImageStream(stream: TStream; const mimeType: string);
var
  ds : TStringStream;
  attachment: TChatAttachment;
begin
  ds := TStringStream.Create;
  try
    TNetEncoding.Base64String.Encode(stream, ds);
    attachment := TChatAttachment.Create;
    attachment.mimeType := mimeType;
    attachment.url := '';
    attachment.data := ds.DataString;
    FImageURLs.Add(attachment);
  finally
    FreeAndNil(ds);
  end;
end;

procedure TChatVisionMessage.AddImageURL(const Url: string);
var
  attachment: TChatAttachment;
begin
  attachment := TChatAttachment.Create;
  attachment.mimeType := '';
  attachment.data := '';
  attachment.url := Url;
  FImageURLs.Add(attachment);
end;

function TChatVisionMessage.AsJSON: TJSONObject;
var
  LJSONMsg : TJSONObject;
  LJSONSubMsgArray : TJSONArray;
  LJSONSubTextMsg : TJSONObject;
  LJSONSubImageMsg : TJSONObject;
  LJSONImageURLData : TJSONObject;
  i: Integer;
  urlData : string;
begin
  LJSONMsg := TJSONObject.Create;
  LJSONMsg.AddPair('role', Role.ToLower);
  if FImageURLs.Count = 0 then
  begin
    LJSONMsg.AddPair('content', Content);
  end
  else
  begin
    LJSONSubMsgArray := TJSONArray.Create;
    // Add text part of msg
    LJSONSubTextMsg := TJSONObject.Create;
    LJSONSubTextMsg.AddPair('type', 'text');
    LJSONSubTextMsg.AddPair('text', Content);
    LJSONSubMsgArray.Add(LJSONSubTextMsg);
    // Add images part of msg
    for i := 0 to FImageURLs.Count - 1 do
    begin
      LJSONSubImageMsg := TJSONObject.Create;
      LJSONSubImageMsg.AddPair('type', 'image_url');
      LJSONImageURLData := TJSONObject.Create;
      if not FImageURLs[i].url.IsEmpty then
        LJSONImageURLData.AddPair('url', FImageURLs[i].url)
      else
      begin
        urlData := 'data:' + FImageURLs[i].mimeType + ';base64,' + FImageURLs[i].data;
        LJSONImageURLData.AddPair('url', urlData);
      end;

      LJSONSubImageMsg.AddPair('image_url', LJSONImageURLData);
      LJSONSubMsgArray.Add(LJSONSubImageMsg);
    end;

    LJSONMsg.AddPair('content', LJSONSubMsgArray);
  end;

  Result := LJSONMsg;
end;

constructor TChatVisionMessage.Create;
begin
  inherited;
  FImageURLs := TObjectList<TChatAttachment>.Create;
end;

destructor TChatVisionMessage.Destroy;
begin
  FreeAndNil(FImageURLs);
  inherited;
end;

{ TChatMessage }

function TChatMessage.AsJSON: TJSONObject;
var
  LJSONMsg : TJSONObject;
begin
  LJSONMsg := TJSONObject.Create;
  LJSONMsg.AddPair('role', Role.ToLower);
  LJSONMsg.AddPair('content', Content);
  Result := LJSONMsg;
end;

{ TFunctionMessage }

function TFunctionMessage.AsJSON: TJSONObject;
var
  LJSONMsg : TJSONObject;
begin
  LJSONMsg := TJSONObject.Create;
  LJSONMsg.AddPair('role', 'tool');
  LJSONMsg.AddPair('tool_call_id', FId);
  LJSONMsg.AddPair('name', function_name);
  LJSONMsg.AddPair('content', Content);

  Result := LJSONMsg;
end;

constructor TFunctionMessage.Create;
begin
  inherited;
end;

destructor TFunctionMessage.Destroy;
begin
  inherited;
end;

{ TFunctionCallMessage }

function TFunctionCallMessage.AsJSON: TJSONObject;
begin
  Result := FJSON.Clone as TJSONObject;
  if not Content.IsEmpty then
    Result.AddPair('content', Content);
end;

constructor TFunctionCallMessage.Create(function_call_json: TJSONArray);
begin
  inherited Create;
  FJSON := TJSONObject.Create;
  FJSON.AddPair('tool_calls', function_call_json);
  FJSON.AddPair('role', 'assistant');
end;

destructor TFunctionCallMessage.Destroy;
begin
  FreeAndNil(FJSON);
  inherited;
end;



{ TChatSettings }

class operator TChatSettings.Initialize(out Dest: TChatSettings);
begin
  // A record with a custom Initialize operator gets NO automatic zero-fill
  // for unmanaged fields - every numeric/boolean field must be set here or
  // callers see stack garbage (which providers then send to the API).
  Dest.temperature := 0;
  Dest.top_p := 0;
  Dest.top_k := 0;
  Dest.seed := 0;
  Dest.json_mode := False;
  Dest.n := 1;
  Dest.max_tokens := 0;
  Dest.presence_penalty := 0;
  Dest.frequency_penalty := 0;
  Dest.store := False;
  Dest.ResponseSchema := nil;
  Dest.ResponseSchemaName := '';
end;

end.
