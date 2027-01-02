unit uLLM;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  System.Net.HttpClient,
  REST.Client,
  uLLM.Functions,
  uAIRequest
  ;

const
  // Default model per provider, used when TChatSettings.model is left empty.
  // Kept together so refreshing models is a one-file change.
  DEFAULT_MODEL_OPENAI      = 'gpt-5.2';
  DEFAULT_MODEL_AZURE       = 'gpt-5.4';  // doubles as the default deployment name
  DEFAULT_MODEL_ANTHROPIC   = 'claude-opus-5';
  DEFAULT_MODEL_GEMINI      = 'gemini-3.6-flash';
  DEFAULT_MODEL_GROQ        = 'openai/gpt-oss-120b';
  DEFAULT_MODEL_XAI         = 'grok-4.6';
  DEFAULT_MODEL_DEEPSEEK    = 'deepseek-flash';
  DEFAULT_MODEL_MISTRAL     = 'mistral-small-latest';
  DEFAULT_MODEL_OPENROUTER  = 'openai/gpt-6-luna';  // OpenRouter ids need the vendor/ prefix
  DEFAULT_MODEL_HUGGINGFACE = 'meta-llama/Llama-3.1-70B-Instruct';
  DEFAULT_MODEL_OLLAMA      = 'llama3.2';  // must be pulled on the Ollama server
  DEFAULT_MODEL_BEDROCK     = 'global.anthropic.claude-haiku-5-5';  // the same in every region

  // TChatSettings.temperature when the provider is to choose
  TEMPERATURE_NOT_SET = -1;

type
  TOnLog = uAIRequest.TOnLog;
  TRESTClientCreatedProc = reference to procedure(AClient: TObject; ARequest: TObject);
  // Streaming callback: AChunk is the newly received piece of the answer;
  // ADone is True on the final call (AChunk may be empty then).
  TOnChatChunk = reference to procedure(const AChunk: string; ADone: Boolean);

  TChatMessage = class
    Role: string;
    Content: string;
    function AsJSON: TJSONObject; virtual;
  end;

  TChatAttachmentKind = (cakImage, cakDocument);

  // Holds either data (base64) or a url
  TChatAttachment = class
    mimeType : string;
    data: string;
    url: string;
    Kind: TChatAttachmentKind;
    FileName: string; // documents only, without a path
    function DisplayName: string;
    function DataURL: string;
    // A document held here that is plain text (.txt, .md, .csv, source code).
    // Every provider can read these, because they are sent as ordinary text.
    function IsTextDocument: Boolean;
    function AsText: string;
    // The text with its file name, ready to put in a message
    function AsTextBlock: string;
  end;

  // Turns a document into the provider's own content part
  TDocumentPartFunc = reference to function(AAttachment: TChatAttachment): TJSONObject;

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
    // PDFs, Office files and plain text. The type is worked out from the name
    // and content when mimeType is empty. TBaseLLM.DocumentProblem says
    // whether a provider accepts one.
    procedure AddDocumentFile(const Filename: string; const mimeType: string = '');
    procedure AddDocumentStream(stream: TStream; const Filename: string; const mimeType: string = '');
    // The provider downloads the document, so it has to be publicly available
    procedure AddDocumentURL(const Url: string; const mimeType: string = '');
    // AsJSON with documents written by ADocumentPart
    function BuildJSON(const ADocumentPart: TDocumentPartFunc): TJSONObject;
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  published
    property Attachments: TObjectList<TChatAttachment> read FImageURLs;
  end;
{$M-}



  // A function that the model called
  TChatToolCall = record
    Id : String; // empty when the provider gives none
    &Type : string; // 'function'
    FunctionCall: string; // its name
    Arguments: string; // a JSON object
  end;


  // In US dollars for a million tokens
  TTokenPrice = record
    Input: Double;
    Output: Double;
    CachedInput: Double;
    CacheWrite: Double;
    // 'input,output,cached input,cache write', such as '2.50,15,0.25'. The last
    // two may be left out, and then cost the same as other input.
    class function TryParse(const AText: string; out APrice: TTokenPrice): Boolean; static;
  end;

  // What was used, counted the same way for every provider
  TTokenUsage = record
    InputTokens: Int64;      // everything sent, the next two included
    CachedTokens: Int64;     // read from the provider's cache, at a lower price
    CacheWriteTokens: Int64; // stored in it, which some charge extra for
    OutputTokens: Int64;     // everything the model wrote, its reasoning included
    ReasoningTokens: Int64;
    Requests: Integer;       // a reply takes several when functions are called
    // What the provider says it charged, in US dollars. Only OpenRouter and xAI
    // say so.
    HasReportedCost: Boolean;
    ReportedCost: Double;
    function TotalTokens: Int64;
    // An estimate: a price that depends on the length of the prompt, the time or
    // the service level, and charges for tools such as web search, are not in it
    function Cost(const APrice: TTokenPrice): Double;
    // The 'usage' object of chat completions and of the Responses API
    class function FromOpenAI(AUsage: TJSONObject): TTokenUsage; static;
    class operator Add(const A, B: TTokenUsage): TTokenUsage;
  end;
  PTokenUsage = ^TTokenUsage;

  // The settings that not every provider or model takes
  TChatSetting = (csTemperature, csTopP, csTopK, csSeed, csN, csStop,
    csPresencePenalty, csFrequencyPenalty, csUser, csJsonMode, csStore);

  TChatSettings = record
     model : string;
     // TEMPERATURE_NOT_SET leaves the choice to the provider. 0 is sent, and
     // asks for the most predictable answer.
     temperature : Double;
     top_p : Double;
     top_k : Double;
     seed : Integer;
     json_mode : Boolean;
     n : Integer;
     stop : string; // the answer ends before this text
     max_tokens : Integer;
     presence_penalty : Double;
     frequency_penalty : Double;
     user : string;
     // Lets the provider keep the answer. The Responses providers are told not
     // to when it is off, unless PreviousResponseID is set.
     store : Boolean;
     // Server-side conversation state (OpenAI Responses API): chain this
     // request onto a stored response. Any number of requests may chain off
     // the SAME id, so a stored context can be forked by several sessions
     // (and shared prefixes hit the provider's prompt cache).
     PreviousResponseID : string;
     ResponseSchema : TClass;
     ResponseSchemaName : string;
     class operator Initialize (out Dest: TChatSettings);
     function IsSet(ASetting: TChatSetting): Boolean;
  end;


  TChatResponse = record
  private
    function GetTotalTokens: Int64;
  public
    Content : string;
    Role: string;
    Finish_Reason: string;
    System_Fingerprint: string;
    // The functions that were called on the way to the reply, in order
    Tool_Calls : TArray<TChatToolCall>;
    // All the requests that the reply took
    Usage: TTokenUsage;
    Log_Id : string;
    Model : string;
    ChatConfig : TChatSettings;
    // The same as in Usage
    property Prompt_Tokens: Int64 read Usage.InputTokens write Usage.InputTokens;
    property Cached_Tokens: Int64 read Usage.CachedTokens write Usage.CachedTokens;
    property Completion_Tokens: Int64 read Usage.OutputTokens write Usage.OutputTokens;
    property Total_Tokens: Int64 read GetTotalTokens;
  end;


  TOnChatMessageMessageResults = procedure(ASessionID: Int64; AChatResponse: TChatResponse) of object;

  ELLMException = uAIRequest.ELLMException;
  ELLMExceptionClass = uAIRequest.ELLMExceptionClass;
  ELLMStopped = uAIRequest.ELLMStopped;
  ELLMCancelled = uAIRequest.ELLMCancelled;
  ELLMTimeLimit = uAIRequest.ELLMTimeLimit;

{$M+}
  TBaseLLM = class;
{$M-}

  // For providers that take a document only after it is uploaded. Remembers
  // uploads by content, so a conversation uploads (and pays for) each once.
  TDocumentUploads = class
  public const
    // Ask the provider to delete the file after this time
    LIFE_SECONDS = 24 * 60 * 60;
  private type
    TUpload = record
      FileID: string;
      Time: TDateTime;
    end;
  private
    FUploads: TDictionary<string, TUpload>;
  public
    constructor Create;
    destructor Destroy; override;
    // AFields are 'name=value' form fields, sent in order before the file
    function FileID(ALLM: TBaseLLM; AAttachment: TChatAttachment; const AURL, AAPIKey: string;
      AErrorClass: ELLMExceptionClass; const AFields: TArray<string>): string;
  end;

  ELLMFunctionError = class(ELLMException);
  ELLMJSONError = class(ELLMException);


  TSSEFrameProc = reference to procedure(const AEventName, AData: string);

  // Minimal SSE (text/event-stream) sink. Hand it to THTTPClient.Execute as
  // the response-content stream and it parses frames as bytes arrive,
  // invoking AOnFrame for each complete frame. Call Flush at the end to
  // dispatch a trailing frame that was not terminated by a blank line.
  // Override Write, Flush and Reset for a stream in another format.
  TSSEParserStream = class(TStream)
  private
    FEventName: string;
    FDataBuf: string;
    FFrameCount: Integer;
    FOnFrame: TSSEFrameProc;
    procedure EndFrame;
    procedure ProcessLine(const ALine: string);
  protected
    FPending: TBytes; // not complete yet
    FOtherText: string;
    procedure DoFrame(const AEventName, AData: string);
  public
    constructor Create(AOnFrame: TSSEFrameProc);
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    procedure Flush; virtual;
    // Forgets everything received, ready for another try
    procedure Reset; virtual;
    // Call when a request went well, after Flush. Raises AErrorClass when what
    // came back was not a stream, such as the sign-in page of a network.
    procedure CheckReadable(AErrorClass: ELLMExceptionClass);
    // Whatever was not an SSE field. When the request fails the provider
    // answers with a JSON error document instead of a stream; it ends up here.
    property OtherText: string read FOtherText;
  end;

  TBaseModelInfo = class
    modelName: string;
    version: string;
  end;

{$M+}
  TBaseLLM = class abstract
  private
    FOnLog: TOnLog;
    FMaxToolCallDepth: Integer;
    // By thread: requests that run side by side count their own rounds
    FToolCallDepth: TDictionary<TThreadID, Integer>;
    FRequests: TRequestRunner;
    function GetToolCallDepth: Integer;
    procedure SetToolCallDepth(AValue: Integer);
    function GetMaxToolCallDepth: Integer;
    function GetMaxRetries: Integer;
    procedure SetMaxRetries(AValue: Integer);
    function GetMaxRetryWait: Integer;
    procedure SetMaxRetryWait(AValue: Integer);
    function GetTimeLimit: Integer;
    procedure SetTimeLimit(AValue: Integer);
    function LoadModelInfo: TObjectList<TBaseModelInfo>;
  protected
    FAPIKey : string;
    FFunctions : TFunctionRegistry;
    FModelInfo : TObjectList<TBaseModelInfo>;
    // Takes over the models that ASource lists, with the settings for requests
    // of this one
    procedure CopyModelInfo(ASource: TBaseLLM);
    // Read ModelInfo instead, which has the time limit
    function GetModelInfo: TObjectList<TBaseModelInfo>; virtual; abstract;
    function GetFunctions: TFunctionRegistry;
    class function FunctionRegistryClass: TFunctionRegistryClass; virtual;
    function BuildResponseFormatJSON(ASchema: TClass; const ASchemaName: string): TJSONObject; virtual;
    // Raw JSON schema for ASchema; AStrict additionally enforces OpenAI
    // strict-mode rules (additionalProperties:false, all fields required).
    function BuildSchemaJSON(ASchema: TClass; AStrict: Boolean = True): TJSONObject;
    // Guard the tool-call continuation loop. Call EnterToolCall before
    // re-entering ChatCompletion for a tool_calls response and LeaveToolCall
    // in a matching finally block.
    // Call for each reply that tells what it used
    procedure ReportUsage(const AUsage: TTokenUsage);
    procedure EnterToolCall;
    procedure LeaveToolCall;
    // True when the setting has a value and the provider takes it
    function UseSetting(ASetting: TChatSetting; const ASettings: TChatSettings): Boolean;
    // Logs each setting that has a value but will not be sent, and why. Call
    // once for each request.
    procedure LogUnusedSettings(const ASettings: TChatSettings);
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
    // True when the provider reads PDFs and similar files. Plain text files
    // can be sent to any provider.
    class function SupportsDocuments: Boolean; virtual;
    // Why this provider cannot be sent the document, or '' when it can
    class function DocumentProblem(AAttachment: TChatAttachment): string; virtual;
    // DocumentProblem for a provider that takes PDF files, as data or by
    // address, but no Office files
    class function PDFOnlyProblem(AAttachment: TChatAttachment; const AProvider: string): string;
    // Raises ELLMException when there is a problem
    class procedure CheckDocument(AAttachment: TChatAttachment);
    // True when the provider honors TChatSettings.PreviousResponseID /
    // store (server-side conversation state, e.g. the OpenAI Responses
    // API) and returns the stored response id in TChatResponse.Log_Id.
    // Callers keep the id themselves, so several independent sessions can
    // chain off one stored context.
    class function SupportsServerSideHistory: Boolean; virtual;
    // Why this provider does not take the setting for that model, or '' when
    // it does. Only what the provider documents: anything else is sent, so a
    // model that refuses it says so.
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; virtual;
    class function SchemaFallbackPrompt(ASchema: TClass): string;
    // Sends the request, and again when the provider is busy or has a brief
    // fault. The last reply is left in the response, good or bad. A lost
    // connection or a timeout is not tried again: the provider may have done
    // the work, and charge for it twice.
    procedure ExecuteRequest(ARequest: TRESTRequest);
    // The same for a stream. ANewRequest prepares the request, from the start.
    function ExecuteStream(AHttp: THTTPClient; ASink: TSSEParserStream;
      const ANewRequest: TFunc<IHTTPRequest>): IHTTPResponse;
    // For other kinds of request: AWork sends it and waits for the reply, and
    // AStop breaks it off. AStop is called from another thread when the request
    // is cancelled or runs out of time, perhaps more than once and before the
    // request has started. ELLMCancelled or ELLMTimeLimit is raised then.
    procedure RunStoppable(const AStop, AWork: TProc);
    // Raises one of those when the current request has to stop
    procedure CheckStopped;
    // For other kinds of request: call after a failure. Waits and returns True
    // when it is worth trying again. ARetry starts at 0.
    function WaitToRetry(AStatusCode: Integer; const AHeader: TFunc<string, string>;
      const ABody: string; var ARetry: Integer): Boolean;
    // An empty registry of the kind this provider needs. The caller owns it.
    function NewFunctionRegistry: TFunctionRegistry;
    // The requests that AWork makes with this LLM offer AFunctions to the
    // model, and stop after AMaxToolCallDepth rounds. nil and 0: as set on the
    // LLM. Only the current thread is affected, so requests with different
    // functions can run side by side. What they use is added to AUsage, also
    // when one fails.
    procedure RunWithFunctions(AFunctions: TFunctionRegistry; AMaxToolCallDepth: Integer;
      const AWork: TProc; AUsage: PTokenUsage = nil);
    procedure Log(const AMessage: string);
    property OnLog: TOnLog read FOnLog write FOnLog;
    property MaxToolCallDepth: Integer read GetMaxToolCallDepth write FMaxToolCallDepth;
    // How often to try again when the provider is busy. 0 turns it off.
    property MaxRetries: Integer read GetMaxRetries write SetMaxRetries;
    // When the provider asks for a longer wait than this, in seconds, the
    // request fails straight away
    property MaxRetryWait: Integer read GetMaxRetryWait write SetMaxRetryWait;
    // The longest a reply may take, in seconds. Inside RunWithFunctions that
    // covers everything: retries, and the functions the model calls (one that
    // is running is not broken off). Otherwise it is for each request. 0: only
    // the limits each provider's class has for a server that is silent.
    property TimeLimit: Integer read GetTimeLimit write SetTimeLimit;
  published
    // Asks the provider, the first time. Raises when that fails.
    property ModelInfo: TObjectList<TBaseModelInfo> read LoadModelInfo;
    // Those of the running request, inside RunWithFunctions
    property Functions: TFunctionRegistry read GetFunctions;
  end;
{$M-}

var
  OnRESTClientCreated: TRESTClientCreatedProc;

procedure NotifyRESTClientCreated(AClient: TObject; ARequest: TObject);

// The JSON object in a reply. Raises AErrorClass when it is something else,
// such as the sign-in page of a network. The response owns the result.
function JSONReply(AResponse: TRESTResponse; AErrorClass: ELLMExceptionClass): TJSONObject;

// The provider's own explanation of a failure, from the JSON error document
// ABody. Handles the shapes in use: {"error":{"message"}}, {"error":"text"},
// {"message"}, {"detail":"text"} and {"detail":[{"msg"}]}, each optionally
// wrapped in an array. AFallback when there is none.
function ApiErrorMessage(const ABody, AFallback: string): string;

// Why an OpenAI model does not take a setting, or ''. Not all of this is in
// OpenAI's documentation: it is what the models answered on 2026-12-28, with
// the reasoning effort left at its default.
function OpenAIModelProblem(ASetting: TChatSetting; const AModel: string): string;

const
  MIME_PDF = 'application/pdf';
  MIME_UNKNOWN = 'application/octet-stream';

// The MIME type of a document, from its file name or web address and, when
// AData is given, its content. '' for a web address that does not tell.
function DocumentMimeType(const AFileName: string; const AData: TBytes = nil): string;

procedure AddToolCall(var ACalls: TArray<TChatToolCall>; const AId, AName, AArguments: string);

// For providers that reject limits such as 'minimum' in a schema. As the SDKs
// of Anthropic do, tells the model about them in the description instead.
// https://platform.claude.com/docs/en/build-with-claude/structured-outputs/schema-rules
procedure MoveLimitsToDescription(ASchema: TJSONValue; const ALimits: TArray<string>);

implementation

uses
  NetEncoding,
  System.DateUtils,
  System.Math,
  System.SyncObjs,
  System.Hash,
  System.Net.URLClient,
  System.Net.Mime,
  PasDantic.SchemaGenerator
  ;

// The message for a reply that is not what was asked for. Shows how it starts.
function UnreadableReply(const AText: string): string;
const
  SHOWN = 200;
begin
  Result := AText.Trim.Substring(0, SHOWN);
  if Result = '' then
    Result := 'it is empty';
  Result := 'The reply could not be read: ' + Result;
end;

function DocumentMimeType(const AFileName: string; const AData: TBytes): string;
const
  OFFICE = 'application/vnd.openxmlformats-officedocument.';
  ODF = 'application/vnd.oasis.opendocument.';
  TYPES: array[0..25, 0..1] of string = (
    ('.pdf', MIME_PDF),
    ('.doc', 'application/msword'),
    ('.docx', OFFICE + 'wordprocessingml.document'),
    ('.odt', ODF + 'text'),
    ('.rtf', 'text/rtf'),
    ('.ppt', 'application/vnd.ms-powerpoint'),
    ('.pptx', OFFICE + 'presentationml.presentation'),
    ('.odp', ODF + 'presentation'),
    ('.xls', 'application/vnd.ms-excel'),
    ('.xlsx', OFFICE + 'spreadsheetml.sheet'),
    ('.ods', ODF + 'spreadsheet'),
    ('.epub', 'application/epub+zip'),
    ('.mobi', 'application/x-mobipocket-ebook'),
    ('.eml', 'message/rfc822'),
    ('.txt', 'text/plain'),
    ('.log', 'text/plain'),
    ('.md', 'text/markdown'),
    ('.csv', 'text/csv'),
    ('.tsv', 'text/tab-separated-values'),
    ('.htm', 'text/html'),
    ('.html', 'text/html'),
    ('.css', 'text/css'),
    ('.xml', 'text/xml'),
    ('.json', 'application/json'),
    ('.yaml', 'text/yaml'),
    ('.yml', 'text/yaml'));

  // UTF-16 text has zero bytes too, but starts with a byte order mark
  function LooksLikeText: Boolean;
  var
    LEncoding: TEncoding;
    LByte: Byte;
  begin
    LEncoding := nil;
    if TEncoding.GetBufferEncoding(AData, LEncoding, TEncoding.ANSI) > 0 then
      Exit(True);
    for LByte in AData do
      if LByte = 0 then
        Exit(False);
    Result := True;
  end;

var
  LName: string;
  I: Integer;
begin
  if (Length(AData) > 4) and (AData[0] = Ord('%')) and (AData[1] = Ord('P')) and
     (AData[2] = Ord('D')) and (AData[3] = Ord('F')) then
    Exit(MIME_PDF);

  LName := AFileName.ToLower;
  if LName.Contains('://') then
  begin
    I := LName.IndexOfAny(['?', '#']);
    if I >= 0 then
      LName := LName.Substring(0, I);
  end;
  for I := Low(TYPES) to High(TYPES) do
    if LName.EndsWith(TYPES[I, 0]) then
      Exit(TYPES[I, 1]);

  if AData = nil then
    Result := ''
  else if LooksLikeText then
    Result := 'text/plain'
  else
    Result := MIME_UNKNOWN;
end;

{ TChatAttachment }

function TChatAttachment.DisplayName: string;
begin
  Result := FileName;
  if Result.IsEmpty then
    Result := url;
  if Result.IsEmpty then
    Result := 'the document';
end;

function TChatAttachment.DataURL: string;
begin
  Result := 'data:' + mimeType + ';base64,' + data;
end;

function TChatAttachment.IsTextDocument: Boolean;
begin
  Result := (Kind = cakDocument) and not data.IsEmpty and
    ((mimeType.StartsWith('text/', True) and not SameText(mimeType, 'text/rtf')) or
     SameText(mimeType, 'application/json') or SameText(mimeType, 'application/xml'));
end;

function TChatAttachment.AsText: string;
var
  LBytes: TBytes;
  LEncoding: TEncoding;
  LStart: Integer;
begin
  LBytes := TNetEncoding.Base64String.DecodeStringToBytes(data);
  LEncoding := nil;
  LStart := TEncoding.GetBufferEncoding(LBytes, LEncoding, TEncoding.UTF8);
  if LStart >= Length(LBytes) then
    Exit(''); // nothing but a byte order mark
  try
    Result := LEncoding.GetString(LBytes, LStart, Length(LBytes) - LStart);
  except
    on EEncodingError do // not UTF-8 after all
      Result := TEncoding.ANSI.GetString(LBytes);
  end;
end;

function TChatAttachment.AsTextBlock: string;
begin
  Result := '<document name="' + DisplayName.Replace('"', '') + '">' + sLineBreak +
    AsText + sLineBreak + '</document>';
end;

procedure NotifyRESTClientCreated(AClient: TObject; ARequest: TObject);
begin
  if Assigned(OnRESTClientCreated) then
    OnRESTClientCreated(AClient, ARequest);
end;

function ApiErrorMessage(const ABody, AFallback: string): string;

  function TextOf(AValue: TJSONValue): string;
  var
    LItem: TJSONValue;
  begin
    Result := '';
    if AValue is TJSONString then
      Result := AValue.Value
    else if AValue is TJSONObject then
    begin
      Result := TextOf(TJSONObject(AValue).GetValue('message'));
      if Result = '' then
        Result := TextOf(TJSONObject(AValue).GetValue('msg'));
    end
    else if AValue is TJSONArray then
      for LItem in TJSONArray(AValue) do
      begin
        if Result <> '' then
          Result := Result + '; ';
        Result := Result + TextOf(LItem);
      end;
  end;

var
  LRoot, LValue: TJSONValue;
begin
  Result := '';
  LRoot := TJSONObject.ParseJSONValue(ABody);
  try
    LValue := LRoot;
    if (LValue is TJSONArray) and (TJSONArray(LValue).Count > 0) then
      LValue := TJSONArray(LValue).Items[0];
    if LValue is TJSONObject then
    begin
      Result := TextOf(TJSONObject(LValue).GetValue('error'));
      if Result = '' then
        Result := TextOf(TJSONObject(LValue).GetValue('message'));
      if Result = '' then
        Result := TextOf(TJSONObject(LValue).GetValue('detail'));
    end;
  finally
    LRoot.Free;
  end;
  if Result = '' then
    Result := AFallback;
end;

{ TSSEParserStream }

constructor TSSEParserStream.Create(AOnFrame: TSSEFrameProc);
begin
  inherited Create;
  FOnFrame := AOnFrame;
end;

function TSSEParserStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  Result := 0;
end;

procedure TSSEParserStream.EndFrame;
begin
  if FDataBuf <> '' then
    DoFrame(FEventName, FDataBuf);
  FEventName := '';
  FDataBuf := '';
end;

procedure TSSEParserStream.DoFrame(const AEventName, AData: string);
begin
  Inc(FFrameCount);
  if Assigned(FOnFrame) then
    FOnFrame(AEventName, AData);
end;

procedure TSSEParserStream.CheckReadable(AErrorClass: ELLMExceptionClass);
begin
  if FFrameCount = 0 then
    raise AErrorClass.Create(UnreadableReply(FOtherText));
end;

procedure TSSEParserStream.ProcessLine(const ALine: string);
var
  LChunk: string;
begin
  if ALine = '' then
  begin
    // Blank line ends a frame
    EndFrame;
    Exit;
  end;
  if ALine.StartsWith(':') then
    Exit; // SSE comment / keep-alive
  if ALine.StartsWith('event:') then
    FEventName := ALine.Substring(6).Trim
  else if ALine.StartsWith('data:') then
  begin
    LChunk := ALine.Substring(5);
    if (LChunk <> '') and (LChunk[1] = ' ') then
      Delete(LChunk, 1, 1);
    if FDataBuf = '' then
      FDataBuf := LChunk
    else
      FDataBuf := FDataBuf + #10 + LChunk;
  end
  else if Length(FOtherText) < 65536 then
    FOtherText := FOtherText + ALine + #10;
end;

function TSSEParserStream.Write(const Buffer; Count: Longint): Longint;
var
  LOld: Integer;
  LLastLF: Integer;
  LText: string;
  LLine: string;
  LNL: Integer;
  i: Integer;
begin
  Result := Count;
  if Count <= 0 then
    Exit;
  LOld := Length(FPending);
  SetLength(FPending, LOld + Count);
  Move(Buffer, FPending[LOld], Count);

  // Decode only up to the last complete line so multi-byte UTF-8 sequences
  // never get split (0x0A cannot appear inside a UTF-8 continuation).
  LLastLF := -1;
  for i := High(FPending) downto 0 do
    if FPending[i] = 10 then
    begin
      LLastLF := i;
      Break;
    end;
  if LLastLF < 0 then
    Exit;

  LText := TEncoding.UTF8.GetString(FPending, 0, LLastLF + 1);
  FPending := Copy(FPending, LLastLF + 1, Length(FPending) - LLastLF - 1);

  while True do
  begin
    LNL := Pos(#10, LText);
    if LNL = 0 then
      Break;
    LLine := Copy(LText, 1, LNL - 1);
    Delete(LText, 1, LNL);
    if (LLine <> '') and (LLine[Length(LLine)] = #13) then
      SetLength(LLine, Length(LLine) - 1);
    ProcessLine(LLine);
  end;
end;

procedure TSSEParserStream.Flush;
begin
  if Length(FPending) > 0 then
  begin
    ProcessLine(TEncoding.UTF8.GetString(FPending).TrimRight([#13]));
    FPending := nil;
  end;
  EndFrame;
end;

procedure TSSEParserStream.Reset;
begin
  FPending := nil;
  FEventName := '';
  FDataBuf := '';
  FOtherText := '';
  FFrameCount := 0;
end;

procedure MoveLimitsToDescription(ASchema: TJSONValue; const ALimits: TArray<string>);
var
  LObject: TJSONObject;
  LPair: TJSONPair;
  LItem: TJSONValue;
  LName, LText: string;
begin
  if ASchema is TJSONArray then
    for LItem in TJSONArray(ASchema) do
      MoveLimitsToDescription(LItem, ALimits);
  if not (ASchema is TJSONObject) then
    Exit;
  LObject := TJSONObject(ASchema);

  LText := '';
  for LName in ALimits do
    if Assigned(LObject.GetValue(LName)) then
    begin
      LPair := LObject.RemovePair(LName);
      if LText <> '' then
        LText := LText + ', ';
      LText := LText + LName + ' ' + LPair.JsonValue.ToJSON;
      LPair.Free;
    end;
  if LText <> '' then
  begin
    LPair := LObject.RemovePair('description');
    if Assigned(LPair) then
      LText := LPair.JsonValue.Value + ' (' + LText + ')';
    LPair.Free;
    LObject.AddPair('description', LText);
  end;

  // Property names are the caller's, so look at the schemas, not the names
  if LObject.GetValue('properties') is TJSONObject then
    for LPair in TJSONObject(LObject.GetValue('properties')) do
      MoveLimitsToDescription(LPair.JsonValue, ALimits);
  MoveLimitsToDescription(LObject.GetValue('items'), ALimits);
  MoveLimitsToDescription(LObject.GetValue('anyOf'), ALimits);
end;

function OpenAIModelProblem(ASetting: TChatSetting; const AModel: string): string;

  function Among(const APrefixes: array of string): Boolean;
  var
    LPrefix: string;
  begin
    Result := False;
    for LPrefix in APrefixes do
      Result := Result or AModel.StartsWith(LPrefix);
  end;

begin
  Result := '';
  case ASetting of
    csStop:
      if Among(['gpt-5', 'gpt-6', 'chat-latest']) then
        Result := AModel + ' does not support stop sequences';
    csTemperature, csTopP, csPresencePenalty, csFrequencyPenalty:
      if Among(['gpt-5.5', 'gpt-5.6', 'gpt-6', 'chat-latest']) then
        Result := AModel + ' only accepts the default';
  end;
end;

type
  TFunctionScope = record
    LLM: TBaseLLM;
    Functions: TFunctionRegistry;
    MaxToolCallDepth: Integer;
    Usage: PTokenUsage;
  end;

threadvar
  FunctionScope: TFunctionScope;

function JSONReply(AResponse: TRESTResponse; AErrorClass: ELLMExceptionClass): TJSONObject;
begin
  if not (AResponse.JSONValue is TJSONObject) then
    raise AErrorClass.CreateFmt('', AResponse.StatusCode, UnreadableReply(AResponse.Content));
  Result := TJSONObject(AResponse.JSONValue);
end;

{ TBaseLLM }

procedure TBaseLLM.ReportUsage(const AUsage: TTokenUsage);
begin
  if (FunctionScope.LLM = Self) and Assigned(FunctionScope.Usage) then
    FunctionScope.Usage^ := FunctionScope.Usage^ + AUsage;
end;

class function TBaseLLM.FunctionRegistryClass: TFunctionRegistryClass;
begin
  Result := TFunctionRegistry;
end;

function TBaseLLM.NewFunctionRegistry: TFunctionRegistry;
begin
  Result := FunctionRegistryClass.Create;
  Result.OnLog :=
    procedure(inLog: string)
    begin
      Log(inLog);
    end;
  Result.BeforeCall :=
    procedure
    begin
      CheckStopped;
    end;
end;

function TBaseLLM.GetFunctions: TFunctionRegistry;
begin
  if (FunctionScope.LLM = Self) and Assigned(FunctionScope.Functions) then
    Result := FunctionScope.Functions
  else
    Result := FFunctions;
end;

function TBaseLLM.GetMaxToolCallDepth: Integer;
begin
  if (FunctionScope.LLM = Self) and (FunctionScope.MaxToolCallDepth > 0) then
    Result := FunctionScope.MaxToolCallDepth
  else
    Result := FMaxToolCallDepth;
end;

function TBaseLLM.GetToolCallDepth: Integer;
begin
  TMonitor.Enter(FToolCallDepth);
  try
    if not FToolCallDepth.TryGetValue(TThread.CurrentThread.ThreadID, Result) then
      Result := 0;
  finally
    TMonitor.Exit(FToolCallDepth);
  end;
end;

procedure TBaseLLM.SetToolCallDepth(AValue: Integer);
begin
  TMonitor.Enter(FToolCallDepth);
  try
    if AValue > 0 then
      FToolCallDepth.AddOrSetValue(TThread.CurrentThread.ThreadID, AValue)
    else
      FToolCallDepth.Remove(TThread.CurrentThread.ThreadID);
  finally
    TMonitor.Exit(FToolCallDepth);
  end;
end;

procedure TBaseLLM.RunWithFunctions(AFunctions: TFunctionRegistry; AMaxToolCallDepth: Integer;
  const AWork: TProc; AUsage: PTokenUsage);
var
  LOuter: TFunctionScope;
  LDepth: Integer;
begin
  // A function that the model calls may itself start a request
  LOuter := FunctionScope;
  LDepth := GetToolCallDepth;
  SetToolCallDepth(0);
  FunctionScope.LLM := Self;
  FunctionScope.Functions := AFunctions;
  FunctionScope.MaxToolCallDepth := AMaxToolCallDepth;
  FunctionScope.Usage := AUsage;
  try
    FRequests.RunLimited(AWork);
  finally
    FunctionScope := LOuter;
    SetToolCallDepth(LDepth);
  end;
end;

function TBaseLLM.LoadModelInfo: TObjectList<TBaseModelInfo>;
var
  LResult: TObjectList<TBaseModelInfo>;
begin
  try
    // A long list takes several requests
    FRequests.RunLimited(
      procedure
      begin
        LResult := GetModelInfo;
      end);
  except
    // A part of the list would pass for all of it the next time
    if Assigned(FModelInfo) then
      FModelInfo.Clear;
    raise;
  end;
  Result := LResult;
end;

procedure TBaseLLM.CopyModelInfo(ASource: TBaseLLM);
var
  LModel, LCopy: TBaseModelInfo;
begin
  ASource.MaxRetries := MaxRetries;
  ASource.MaxRetryWait := MaxRetryWait;
  ASource.TimeLimit := TimeLimit;
  ASource.OnLog :=
    procedure(inLog: string)
    begin
      Log(inLog);
    end;
  for LModel in ASource.ModelInfo do
  begin
    LCopy := TBaseModelInfo.Create;
    FModelInfo.Add(LCopy);
    LCopy.modelName := LModel.modelName;
    LCopy.version := LModel.version;
  end;
end;

function TBaseLLM.GetMaxRetries: Integer;
begin
  Result := FRequests.MaxRetries;
end;

procedure TBaseLLM.SetMaxRetries(AValue: Integer);
begin
  FRequests.MaxRetries := AValue;
end;

function TBaseLLM.GetMaxRetryWait: Integer;
begin
  Result := FRequests.MaxRetryWait;
end;

procedure TBaseLLM.SetMaxRetryWait(AValue: Integer);
begin
  FRequests.MaxRetryWait := AValue;
end;

function TBaseLLM.GetTimeLimit: Integer;
begin
  Result := FRequests.TimeLimit;
end;

procedure TBaseLLM.SetTimeLimit(AValue: Integer);
begin
  FRequests.TimeLimit := AValue;
end;

procedure TBaseLLM.CheckStopped;
begin
  FRequests.CheckStopped;
end;

procedure TBaseLLM.RunStoppable(const AStop, AWork: TProc);
begin
  FRequests.RunStoppable(AStop, AWork);
end;

function TBaseLLM.WaitToRetry(AStatusCode: Integer; const AHeader: TFunc<string, string>;
  const ABody: string; var ARetry: Integer): Boolean;
begin
  Result := FRequests.WaitToRetry(AStatusCode, AHeader, ABody, ARetry);
end;

procedure TBaseLLM.ExecuteRequest(ARequest: TRESTRequest);
begin
  FRequests.Execute(ARequest);
end;

function TBaseLLM.ExecuteStream(AHttp: THTTPClient; ASink: TSSEParserStream;
  const ANewRequest: TFunc<IHTTPRequest>): IHTTPResponse;
var
  LRetry, LSilence: Integer;
  LRequest: IHTTPRequest;
  LResponse: IHTTPResponse;
begin
  LRetry := 0;
  LSilence := FRequests.SilenceLimitMs;
  if LSilence > 0 then
    AHttp.ResponseTimeout := LSilence;
  repeat
    ASink.Reset;
    LRequest := ANewRequest();
    RunStoppable(
      procedure
      begin
        BreakOff(LRequest);
      end,
      procedure
      begin
        LResponse := AHttp.Execute(LRequest, ASink);
      end);
    if LResponse.StatusCode < 400 then
      Break;
    ASink.Flush;
  until not WaitToRetry(LResponse.StatusCode,
    function(AName: string): string
    begin
      Result := LResponse.HeaderValue[AName];
    end, ASink.OtherText, LRetry);
  Result := LResponse;
end;

function TBaseLLM.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := '';
end;

function TBaseLLM.UseSetting(ASetting: TChatSetting; const ASettings: TChatSettings): Boolean;
begin
  Result := ASettings.IsSet(ASetting) and (SettingProblem(ASetting, ASettings.model) = '');
end;

procedure TBaseLLM.LogUnusedSettings(const ASettings: TChatSettings);
const
  NAMES: array[TChatSetting] of string = ('temperature', 'top_p', 'top_k', 'seed', 'n', 'stop',
    'presence_penalty', 'frequency_penalty', 'user', 'json_mode', 'store');
var
  LSetting: TChatSetting;
  LProblem: string;
begin
  for LSetting := Low(TChatSetting) to High(TChatSetting) do
    if ASettings.IsSet(LSetting) then
    begin
      LProblem := SettingProblem(LSetting, ASettings.model);
      if LProblem <> '' then
        Log(Format('Setting %s was not sent: %s', [NAMES[LSetting], LProblem]));
    end;
end;

procedure TBaseLLM.Log(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AMessage);
end;

{ TBaseOpenAI }

constructor TBaseLLM.Create(const APIKey: string);
begin
  FAPIKey := APIKey;
  FModelInfo := TObjectList<TBaseModelInfo>.Create;
  FMaxToolCallDepth := 10;
  FToolCallDepth := TDictionary<TThreadID, Integer>.Create;
  FRequests := TRequestRunner.Create;
  FRequests.OnLog :=
    procedure(inLog: string)
    begin
      Log(inLog);
    end;
end;

procedure AddToolCall(var ACalls: TArray<TChatToolCall>; const AId, AName, AArguments: string);
var
  LCall: TChatToolCall;
begin
  LCall.Id := AId;
  LCall.&Type := 'function';
  LCall.FunctionCall := AName;
  LCall.Arguments := AArguments;
  ACalls := ACalls + [LCall];
end;

procedure TBaseLLM.EnterToolCall;
begin
  if GetToolCallDepth >= MaxToolCallDepth then
    raise ELLMFunctionError.CreateFmt('tool_call_depth_exceeded', 0,
      Format('Tool-call loop exceeded MaxToolCallDepth (%d) iterations', [MaxToolCallDepth]));
  SetToolCallDepth(GetToolCallDepth + 1);
end;

procedure TBaseLLM.LeaveToolCall;
begin
  SetToolCallDepth(GetToolCallDepth - 1);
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
  FreeAndNil(FRequests);
  FreeAndNil(FToolCallDepth);
  FreeAndNil(FModelInfo);
  inherited;
end;

class function TBaseLLM.SupportsDocuments: Boolean;
begin
  Result := False;
end;

class function TBaseLLM.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := '';
  if AAttachment.IsTextDocument then
    Exit;
  if not SupportsDocuments then
    Result := 'this provider only accepts plain text documents'
  else if SameText(AAttachment.mimeType, MIME_UNKNOWN) then
    Result := 'its file type is not known';
end;

class function TBaseLLM.PDFOnlyProblem(AAttachment: TChatAttachment; const AProvider: string): string;
begin
  Result := '';
  if AAttachment.IsTextDocument or SameText(AAttachment.mimeType, MIME_PDF) then
    Exit;
  // The address of a PDF does not always say that it is one
  if AAttachment.data.IsEmpty and AAttachment.mimeType.IsEmpty then
    Exit;
  Result := AProvider + ' accepts PDF and plain text files. Convert it to PDF first';
end;

class procedure TBaseLLM.CheckDocument(AAttachment: TChatAttachment);
var
  LProblem: string;
begin
  LProblem := DocumentProblem(AAttachment);
  if LProblem <> '' then
    raise ELLMException.Create(Format('Cannot send %s: %s', [AAttachment.DisplayName, LProblem]));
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

// Lets a property be null: as a second type for a simple one, otherwise (the
// value list of an enum would exclude null) as an alternative.
procedure AllowNull(AProperty: TJSONPair);
var
  LSchema, LNull: TJSONObject;
  LAnyOf: TJSONArray;
  LType: string;
begin
  LSchema := AProperty.JsonValue as TJSONObject;
  if not (LSchema.GetValue('type') is TJSONString) then
    Exit;
  LType := LSchema.GetValue('type').Value;
  if Assigned(LSchema.GetValue('enum')) or (LType = 'object') or (LType = 'array') then
  begin
    LAnyOf := TJSONArray.Create;
    LAnyOf.AddElement(LSchema.Clone as TJSONObject);
    LNull := TJSONObject.Create;
    LNull.AddPair('type', 'null');
    LAnyOf.AddElement(LNull);
    LSchema := TJSONObject.Create;
    LSchema.AddPair('anyOf', LAnyOf);
    AProperty.JsonValue := LSchema; // frees the original
  end
  else
  begin
    LAnyOf := TJSONArray.Create;
    LAnyOf.Add(LType);
    LAnyOf.Add('null');
    LSchema.Get('type').JsonValue := LAnyOf;
  end;
end;

procedure EnforceStrictSchema(AObj: TJSONObject);
var
  LType: TJSONValue;
  LProps: TJSONObject;
  LItems: TJSONValue;
  LRequired: TJSONArray;
  LWasRequired: TJSONArray;
  LName: string;
  I: Integer;

  function IsRequired(const AName: string): Boolean;
  var
    LItem: TJSONValue;
  begin
    if Assigned(LWasRequired) then
      for LItem in LWasRequired do
        if LItem.Value = AName then
          Exit(True);
    Result := False;
  end;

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
      LWasRequired := AObj.GetValue('required') as TJSONArray;
      LRequired := TJSONArray.Create;
      for I := 0 to LProps.Count - 1 do
      begin
        LName := LProps.Pairs[I].JsonString.Value;
        LRequired.Add(LName);
        // Recurse into each property
        if LProps.Pairs[I].JsonValue is TJSONObject then
        begin
          EnforceStrictSchema(TJSONObject(LProps.Pairs[I].JsonValue));
          // An optional property is now required too, so it must be able to
          // say "no value" - or the model has to make one up.
          if not IsRequired(LName) then
            AllowNull(LProps.Pairs[I]);
        end;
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

{ TDocumentUploads }

constructor TDocumentUploads.Create;
begin
  inherited;
  FUploads := TDictionary<string, TUpload>.Create;
end;

destructor TDocumentUploads.Destroy;
begin
  FUploads.Free;
  inherited;
end;

function TDocumentUploads.FileID(ALLM: TBaseLLM; AAttachment: TChatAttachment; const AURL, AAPIKey: string;
  AErrorClass: ELLMExceptionClass; const AFields: TArray<string>): string;
const
  REUSE_HOURS = 23; // never offer one that is about to be deleted
var
  LKey, LField: string;
  LUpload: TUpload;
  LHttp: THTTPClient;
  LForm: TMultipartFormData;
  LResponse: IHTTPResponse;
  LJSON: TJSONValue;
  LSplit: Integer;
begin
  LKey := THashSHA2.GetHashString(AAttachment.mimeType + ':' + AAttachment.data);
  TMonitor.Enter(Self);
  try
    if FUploads.TryGetValue(LKey, LUpload) and (HoursBetween(Now, LUpload.Time) < REUSE_HOURS) then
      Exit(LUpload.FileID);

    LForm := nil;
    LJSON := nil;
    LHttp := THTTPClient.Create;
    try
      LHttp.ResponseTimeout := 150000; // some read the file before they reply
      LForm := TMultipartFormData.Create;
      for LField in AFields do
      begin
        LSplit := LField.IndexOf('=');
        LForm.AddField(LField.Substring(0, LSplit), LField.Substring(LSplit + 1));
      end;
      LForm.AddBytes('file', TNetEncoding.Base64String.DecodeStringToBytes(AAttachment.data),
        AAttachment.FileName, AAttachment.mimeType);
      LUpload.Time := Now;
      LResponse := ALLM.FRequests.Send(LHttp,
        function: IHTTPRequest
        begin
          Result := LHttp.GetRequest('POST', AURL);
          LForm.Stream.Position := 0;
          Result.SourceStream := LForm.Stream;
          Result.SetHeaderValue('Content-Type', LForm.MimeTypeHeader);
          Result.SetHeaderValue('Authorization', 'Bearer ' + AAPIKey);
        end);
      if (LResponse.StatusCode < 200) or (LResponse.StatusCode >= 300) then
        raise AErrorClass.CreateFmt('', LResponse.StatusCode, Format('Could not upload %s: %s',
          [AAttachment.DisplayName, ApiErrorMessage(LResponse.ContentAsString, LResponse.StatusText)]));
      LJSON := TJSONObject.ParseJSONValue(LResponse.ContentAsString);
      if not Assigned(LJSON) or not LJSON.TryGetValue<string>('id', LUpload.FileID) then
        raise AErrorClass.Create('The upload reply has no file id');
      FUploads.AddOrSetValue(LKey, LUpload);
      Result := LUpload.FileID;
    finally
      LJSON.Free;
      LForm.Free;
      LHttp.Free;
    end;
  finally
    TMonitor.Exit(Self);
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

procedure TChatVisionMessage.AddDocumentFile(const Filename: string; const mimeType: string);
var
  LStream: TFileStream;
begin
  LStream := TFileStream.Create(Filename, fmOpenRead or fmShareDenyWrite);
  try
    AddDocumentStream(LStream, Filename, mimeType);
  finally
    LStream.Free;
  end;
end;

procedure TChatVisionMessage.AddDocumentStream(stream: TStream; const Filename: string; const mimeType: string);
var
  LBytes: TBytes;
  LAttachment: TChatAttachment;
begin
  SetLength(LBytes, stream.Size - stream.Position);
  if Length(LBytes) = 0 then
    raise ELLMException.Create(Format('%s is empty', [ExtractFileName(Filename)]));
  stream.ReadBuffer(LBytes, Length(LBytes));

  LAttachment := TChatAttachment.Create;
  FImageURLs.Add(LAttachment);
  LAttachment.Kind := cakDocument;
  LAttachment.FileName := ExtractFileName(Filename);
  LAttachment.mimeType := mimeType;
  if mimeType.IsEmpty then
    LAttachment.mimeType := DocumentMimeType(Filename, LBytes);
  LAttachment.data := TNetEncoding.Base64String.EncodeBytesToString(LBytes);
end;

procedure TChatVisionMessage.AddDocumentURL(const Url: string; const mimeType: string);
var
  LAttachment: TChatAttachment;
begin
  LAttachment := TChatAttachment.Create;
  FImageURLs.Add(LAttachment);
  LAttachment.Kind := cakDocument;
  LAttachment.url := Url;
  LAttachment.mimeType := mimeType;
  if mimeType.IsEmpty then
    LAttachment.mimeType := DocumentMimeType(Url);
end;

function TChatVisionMessage.AsJSON: TJSONObject;
begin
  Result := BuildJSON(nil);
end;

function TChatVisionMessage.BuildJSON(const ADocumentPart: TDocumentPartFunc): TJSONObject;
var
  LJSONMsg : TJSONObject;
  LJSONSubMsgArray : TJSONArray;
  LJSONSubTextMsg : TJSONObject;
  LJSONSubImageMsg : TJSONObject;
  LJSONImageURLData : TJSONObject;
  i: Integer;
  urlData : string;
begin
  // Before anything is created, as this can fail
  if not Assigned(ADocumentPart) then
    for i := 0 to FImageURLs.Count - 1 do
      if FImageURLs[i].Kind = cakDocument then
        TBaseLLM.CheckDocument(FImageURLs[i]);

  LJSONMsg := TJSONObject.Create;
  try
    LJSONMsg.AddPair('role', Role.ToLower);
    if FImageURLs.Count = 0 then
    begin
      LJSONMsg.AddPair('content', Content);
    end
    else
    begin
      LJSONSubMsgArray := TJSONArray.Create;
      LJSONMsg.AddPair('content', LJSONSubMsgArray);
      // Add text part of msg
      LJSONSubTextMsg := TJSONObject.Create;
      LJSONSubTextMsg.AddPair('type', 'text');
      LJSONSubTextMsg.AddPair('text', Content);
      LJSONSubMsgArray.Add(LJSONSubTextMsg);
      // Add images and documents part of msg
      for i := 0 to FImageURLs.Count - 1 do
      begin
        if FImageURLs[i].IsTextDocument then
        begin
          LJSONSubMsgArray.Add(TJSONObject.Create.AddPair('type', 'text')
            .AddPair('text', FImageURLs[i].AsTextBlock));
          Continue;
        end;
        if FImageURLs[i].Kind = cakDocument then
        begin
          LJSONSubMsgArray.Add(ADocumentPart(FImageURLs[i]));
          Continue;
        end;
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
    end;
  except
    LJSONMsg.Free;
    raise;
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

{ TTokenPrice }

class function TTokenPrice.TryParse(const AText: string; out APrice: TTokenPrice): Boolean;
var
  LParts: TArray<string>;
  LValues: array[0..3] of Double;
  I: Integer;
begin
  APrice := Default(TTokenPrice);
  LParts := AText.Split([',']);
  Result := (Length(LParts) >= 2) and (Length(LParts) <= 4);
  if not Result then
    Exit;
  for I := 0 to High(LParts) do
    if not TryStrToFloat(LParts[I].Trim, LValues[I], TFormatSettings.Invariant) or (LValues[I] < 0) then
      Exit(False);
  for I := Length(LParts) to 3 do
    LValues[I] := LValues[0];
  APrice.Input := LValues[0];
  APrice.Output := LValues[1];
  APrice.CachedInput := LValues[2];
  APrice.CacheWrite := LValues[3];
end;

{ TTokenUsage }

function TTokenUsage.TotalTokens: Int64;
begin
  Result := InputTokens + OutputTokens;
end;

function TTokenUsage.Cost(const APrice: TTokenPrice): Double;
begin
  Result := (Max(0, InputTokens - CachedTokens - CacheWriteTokens) * APrice.Input +
    CachedTokens * APrice.CachedInput + CacheWriteTokens * APrice.CacheWrite +
    OutputTokens * APrice.Output) / 1000000;
end;

class function TTokenUsage.FromOpenAI(AUsage: TJSONObject): TTokenUsage;

  // The first of the names that is there
  function Get(const ANames: array of string): Int64;
  var
    LName: string;
  begin
    for LName in ANames do
    begin
      Result := 0;
      if AUsage.TryGetValue<Int64>(LName, Result) then
        Exit;
    end;
    Result := 0;
  end;

const
  TICKS = 10000000000; // of xAI, in a dollar
var
  LTicks: Double;
begin
  Result := Default(TTokenUsage);
  Result.Requests := 1;
  Result.InputTokens := Get(['prompt_tokens', 'input_tokens']);
  Result.OutputTokens := Get(['completion_tokens', 'output_tokens']);
  Result.CachedTokens := Get(['prompt_tokens_details.cached_tokens',
    'input_tokens_details.cached_tokens', 'prompt_cache_hit_tokens']);
  Result.CacheWriteTokens := Get(['prompt_tokens_details.cache_write_tokens',
    'input_tokens_details.cache_write_tokens']);
  Result.ReasoningTokens := Get(['completion_tokens_details.reasoning_tokens',
    'output_tokens_details.reasoning_tokens']);
  // xAI does not always count the reasoning as output. The total tells.
  if (Result.ReasoningTokens > 0) and
     (Get(['total_tokens']) >= Result.TotalTokens + Result.ReasoningTokens) then
    Inc(Result.OutputTokens, Result.ReasoningTokens);

  if AUsage.GetValue('cost') is TJSONNumber then
  begin
    Result.HasReportedCost := True;
    Result.ReportedCost := TJSONNumber(AUsage.GetValue('cost')).AsDouble;
  end
  else if AUsage.GetValue('cost_in_usd_ticks') is TJSONNumber then
  begin
    LTicks := TJSONNumber(AUsage.GetValue('cost_in_usd_ticks')).AsDouble;
    Result.HasReportedCost := True;
    Result.ReportedCost := LTicks / TICKS;
  end;
end;

class operator TTokenUsage.Add(const A, B: TTokenUsage): TTokenUsage;
begin
  Result.InputTokens := A.InputTokens + B.InputTokens;
  Result.CachedTokens := A.CachedTokens + B.CachedTokens;
  Result.CacheWriteTokens := A.CacheWriteTokens + B.CacheWriteTokens;
  Result.OutputTokens := A.OutputTokens + B.OutputTokens;
  Result.ReasoningTokens := A.ReasoningTokens + B.ReasoningTokens;
  Result.Requests := A.Requests + B.Requests;
  // Only when it covers everything
  Result.HasReportedCost := (A.HasReportedCost or (A.Requests = 0)) and
    (B.HasReportedCost or (B.Requests = 0)) and (Result.Requests > 0);
  Result.ReportedCost := 0;
  if Result.HasReportedCost then
    Result.ReportedCost := A.ReportedCost + B.ReportedCost;
end;

function TChatResponse.GetTotalTokens: Int64;
begin
  Result := Usage.TotalTokens;
end;

class operator TChatSettings.Initialize(out Dest: TChatSettings);
begin
  // A record with a custom Initialize operator gets NO automatic zero-fill
  // for unmanaged fields - every numeric/boolean field must be set here or
  // callers see stack garbage (which providers then send to the API).
  Dest.temperature := TEMPERATURE_NOT_SET;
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

function TChatSettings.IsSet(ASetting: TChatSetting): Boolean;
begin
  case ASetting of
    csTemperature: Result := not IsNan(temperature) and (temperature >= 0);
    csTopP: Result := not IsNan(top_p) and (top_p > 0);
    csTopK: Result := not IsNan(top_k) and (top_k > 0);
    csSeed: Result := seed > 0;
    csN: Result := n > 1; // one is the default everywhere
    csStop: Result := stop <> '';
    csPresencePenalty: Result := presence_penalty <> 0;
    csFrequencyPenalty: Result := frequency_penalty <> 0;
    csUser: Result := user <> '';
    csJsonMode: Result := json_mode and not Assigned(ResponseSchema);
    csStore: Result := store;
  else
    Result := False;
  end;
end;

end.
