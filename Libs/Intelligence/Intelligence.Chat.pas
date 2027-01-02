unit Intelligence.Chat;

// TIntelligenceChat - provider-agnostic chat component. Wire it to a
// TIntelligenceConnection, call Send (async, events on the main thread) or
// Ask (blocking), and handle OnChunk/OnResponse/OnStructuredResponse.
// History is provider-neutral, so switching Connection.Provider mid-
// conversation just works. Framework-neutral (VCL, FMX, console).

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Rtti,
  System.Generics.Collections,
  Intelligence.Types,
  Intelligence.Connection,
  uLLM,
  uLLM.Functions;

type
  TIntelligenceAttachment = record
    MimeType: string;
    Data: string; // base64
    Url: string;
    Kind: TChatAttachmentKind;
    FileName: string; // documents only
  end;

  // Provider-neutral history entry (NOT a provider TChatMessage - those are
  // materialized per request via the active provider's message classes).
  TIntelligenceChatMessage = class
  public
    Role: string;
    Content: string;
    Attachments: TArray<TIntelligenceAttachment>;
  end;

  TIntelligenceChatSettings = class(TPersistent)
  private
    FTemperature: Double;
    FTopP: Double;
    FTopK: Double;
    FSeed: Integer;
    FN: Integer;
    FMaxTokens: Integer;
    FJsonMode: Boolean;
    FStore: Boolean;
    FUser: string;
    FStop: string;
    FPresencePenalty: Double;
    FFrequencyPenalty: Double;
    function PresencePenaltyStored: Boolean;
    function FrequencyPenaltyStored: Boolean;
    function TemperatureStored: Boolean;
    function TopPStored: Boolean;
    function TopKStored: Boolean;
    procedure ReadZeroTemperature(AReader: TReader);
    procedure WriteZeroTemperature(AWriter: TWriter);
  protected
    procedure DefineProperties(AFiler: TFiler); override;
  public
    constructor Create;
    procedure Assign(Source: TPersistent); override;
    procedure ApplyTo(var ASettings: TChatSettings);
  // Not every provider and model takes every setting. The connection's OnLog
  // event says which were not sent, and why.
  published
    // -1 leaves the choice to the provider. 0 is sent, and asks for the most
    // predictable answer.
    property Temperature: Double read FTemperature write FTemperature stored TemperatureStored;
    property TopP: Double read FTopP write FTopP stored TopPStored;
    property TopK: Double read FTopK write FTopK stored TopKStored;
    property Seed: Integer read FSeed write FSeed default 0;
    property N: Integer read FN write FN default 0;
    property MaxTokens: Integer read FMaxTokens write FMaxTokens default 0;
    property JsonMode: Boolean read FJsonMode write FJsonMode default False;
    // Lets the provider keep the answers. ServerSideHistory needs that, and
    // turns it on by itself.
    property Store: Boolean read FStore write FStore default False;
    property User: string read FUser write FUser;
    // The answer ends before this text. A model that thinks first may stop
    // there too and answer nothing, so choose text it would not think of.
    property Stop: string read FStop write FStop;
    // From -2 to 2. Higher values discourage repetition.
    property PresencePenalty: Double read FPresencePenalty write FPresencePenalty stored PresencePenaltyStored;
    property FrequencyPenalty: Double read FFrequencyPenalty write FFrequencyPenalty stored FrequencyPenaltyStored;
  end;

  // Carries the per-request state a worker needs. It exists because Delphi 11
  // cannot capture a custom managed record (TChatSettings) in an anonymous
  // method - see DoExecute.
  TChatRequestState = class
  public
    Settings: TChatSettings;
    Messages: TObjectList<TChatMessage>;
    Functions: TFunctionRegistry; // nil: the LLM's own
    MaxToolCallDepth: Integer;
    destructor Destroy; override;
  end;

  TIntelligenceChat = class(TIntelligenceComponent)
  private type
    TRecordedFunction = record
      Instance: TObject;         // RegisterFunctions target (not owned)
      Name: string;              // anonymous registration
      Description: string;
      SchemaJSON: string;        // cloned to a fresh TJSONObject per replay
      Handler: TFunctionHandler;
    end;
  private
    FModel: string;
    FSystemPrompt: TStrings;
    FSettings: TIntelligenceChatSettings;
    FStreaming: Boolean;
    FKeepHistory: Boolean;
    FServerSideHistory: Boolean;
    FServerConversationID: string;
    FMaxToolCallDepth: Integer;
    FHistory: TObjectList<TIntelligenceChatMessage>;
    FPendingAttachments: TArray<TIntelligenceAttachment>;
    FLastResponse: TChatResponse;
    FReplyCount: Integer;
    FTotalUsage: TTokenUsage;
    FCost, FTotalCost: Double;
    FCostKnown, FTotalCostUnknown: Boolean;
    FRecordedFunctions: TList<TRecordedFunction>;
    FOnResponse: TIntelligenceResponseEvent;
    FOnChunk: TIntelligenceChunkEvent;
    FOnStructuredResponse: TIntelligenceStructuredEvent;
    FOnFunctionCall: TIntelligenceFunctionCallEvent;
    FOnLog: TIntelligenceLogEvent;
    procedure SetSystemPrompt(AValue: TStrings);
    procedure SetSettings(AValue: TIntelligenceChatSettings);
    function BuildFunctions(ALLM: TBaseLLM): TFunctionRegistry;
    procedure FreeParsedDeep(AObject: TObject);
    function BuildChatSettings(ALLM: TBaseLLM; ASchemaClass: TClass; const ASchemaName: string): TChatSettings;
    function MaterializeMessages(ALLM: TBaseLLM; ANewestOnly: Boolean = False): TObjectList<TChatMessage>;
    procedure AddPendingDocuments(AMessage: TChatVisionMessage);
    procedure CheckPendingDocuments(ALLM: TBaseLLM);
    procedure CountUsage(const AUsage: TTokenUsage; const AModel, ARequestedModel: string);
    procedure AppendHistory(const ARole, AContent: string; const AAttachments: TArray<TIntelligenceAttachment>);
    procedure DoExecute(const AText: string; ASchemaClass: TClass; const ASchemaName: string; const AContext: TValue);
    function ParseStructured(ASchemaClass: TClass; const AContent: string): TObject;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // Sends a user message. Honors Asynchronous (default True: returns
    // immediately, events fire on the main thread). AContext is a
    // caller-supplied correlation value readable as Context inside the
    // completion events - the natural way to chain requests.
    procedure Send(const AText: string); overload;
    procedure Send(const AText: string; const AContext: TValue); overload;
    // Blocking one-shot question; returns the assistant's reply text.
    // Always synchronous regardless of Asynchronous. When the request fails,
    // the result is '' if OnError is assigned; otherwise Ask raises an error.
    function Ask(const AText: string): string;
    // Stops the requests in flight: retries, and function calls still to come,
    // included. A function that is running is not broken off. No more OnChunk
    // or OnResponse follows. OnCancelled fires once each has stopped, usually
    // within a fraction of a second, and Busy is False then. The question is
    // taken out of the history again. Send and Ask that are waiting for the
    // reply raise EIntelligenceCancelled. The provider may still charge for a
    // request that it had started on.
    // Call it from the main thread, or from an event of this component.
    procedure Cancel;
    // Sends a user message with a structured-output schema; the parsed
    // instance of ASchemaClass arrives in OnStructuredResponse (freed after
    // the event returns).
    procedure SendStructured(const AText: string; ASchemaClass: TClass; const ASchemaName: string = ''); overload;
    procedure SendStructured(const AText: string; ASchemaClass: TClass; const ASchemaName: string; const AContext: TValue); overload;
    // Attaches an image (local file or URL) to the NEXT message sent.
    procedure AddUserImage(const AFileNameOrURL: string; const AMimeType: string = '');
    // Attaches a document to the NEXT message sent. Every provider takes plain
    // text files; those with icDocuments in Connection.Capabilities also take
    // PDFs, and some take Office files or a web address. Sending raises
    // ELLMException when the provider cannot take it, and the document is
    // then dropped. The type is worked out when AMimeType is empty.
    procedure AddUserDocument(const AFileNameOrURL: string; const AMimeType: string = ''); overload;
    procedure AddUserDocument(AStream: TStream; const AFileName: string; const AMimeType: string = ''); overload;
    // The same with what you have already
    procedure AddUserAttachment(const AAttachment: TIntelligenceAttachment);
    procedure ClearHistory;
    // Starts counting TotalUsage and the total cost again
    procedure ResetUsage;
    // What the latest reply cost, in US dollars: what the provider says it
    // charged, or else an estimate from Connection.Prices. False when neither
    // is known.
    function TryGetCost(out ACost: Double): Boolean;
    // The same for everything in TotalUsage. False when any of it is unknown,
    // as the rest would be too low.
    function TryGetTotalCost(out ACost: Double): Boolean;
    // Seeds a prior turn into the history without sending anything - use it
    // to restore a conversation persisted by the application.
    procedure AddHistoryMessage(const ARole, AContent: string);
    // Function-calling: these belong to this component. Others that share the
    // connection neither see them nor clash with their names, and changing
    // provider keeps them. A component without any uses those registered on
    // Connection.LLM.Functions. Pass a TIntelligenceMCPServer to offer the
    // tools of an MCP server.
    procedure RegisterFunctions(const AInstance: TObject);
    procedure RegisterFunction(const AName, ADescription, ASchemaJSON: string; const AHandler: TFunctionHandler);
    property History: TObjectList<TIntelligenceChatMessage> read FHistory;
    property LastResponse: TChatResponse read FLastResponse;
    // The tokens this component has used since it was created or ResetUsage.
    // ClearHistory does not change it. A request that failed counts as far as
    // the provider told what it used.
    property TotalUsage: TTokenUsage read FTotalUsage;
    // The server-side conversation handle (the provider's stored response
    // id) once ServerSideHistory is active. Assign another chat's handle to
    // FORK that conversation: any number of sessions can chain off the same
    // stored context, each continuing independently from that point - the
    // shared prefix is stored (and prompt-cached) server-side, never
    // retransmitted. The seed turns live on the server, not in this
    // component's local History.
    property ConversationHandle: string read FServerConversationID write FServerConversationID;
    property Busy;
  published
    property Connection;
    property Asynchronous;
    // Model for requests; empty uses the provider's default model.
    property Model: string read FModel write FModel;
    property SystemPrompt: TStrings read FSystemPrompt write SetSystemPrompt;
    property Settings: TIntelligenceChatSettings read FSettings write SetSettings;
    property Streaming: Boolean read FStreaming write FStreaming default False;
    property KeepHistory: Boolean read FKeepHistory write FKeepHistory default True;
    // When True and the provider supports it (e.g. the OpenAIResponses
    // provider), the conversation is stored server-side and only NEW
    // messages are sent per request - prior turns are not re-transmitted.
    // Requires KeepHistory=True; providers without support fall back to
    // sending the full history. Local History is still recorded, so
    // switching providers mid-conversation keeps working.
    property ServerSideHistory: Boolean read FServerSideHistory write FServerSideHistory default False;
    // 0 = leave the provider default
    property MaxToolCallDepth: Integer read FMaxToolCallDepth write FMaxToolCallDepth default 0;
    property OnResponse: TIntelligenceResponseEvent read FOnResponse write FOnResponse;
    property OnChunk: TIntelligenceChunkEvent read FOnChunk write FOnChunk;
    property OnStructuredResponse: TIntelligenceStructuredEvent read FOnStructuredResponse write FOnStructuredResponse;
    property OnFunctionCall: TIntelligenceFunctionCallEvent read FOnFunctionCall write FOnFunctionCall;
    property OnLog: TIntelligenceLogEvent read FOnLog write FOnLog;
    property OnCancelled;
    property OnError;
    property OnBusyChanged;
  end;

implementation

uses
  System.IOUtils,
  System.NetEncoding;

{ TChatRequestState }

destructor TChatRequestState.Destroy;
begin
  Messages.Free;
  Functions.Free;
  inherited;
end;

{ TIntelligenceChatSettings }

constructor TIntelligenceChatSettings.Create;
begin
  inherited;
  FTemperature := TEMPERATURE_NOT_SET;
end;

function TIntelligenceChatSettings.TemperatureStored: Boolean;
begin
  Result := FTemperature <> TEMPERATURE_NOT_SET;
end;

// Delphi leaves a decimal property out of the form file when it is 0, stored
// or not, so a temperature of 0 needs an entry of its own.
procedure TIntelligenceChatSettings.DefineProperties(AFiler: TFiler);
begin
  inherited;
  AFiler.DefineProperty('ZeroTemperature', ReadZeroTemperature, WriteZeroTemperature, FTemperature = 0);
end;

procedure TIntelligenceChatSettings.ReadZeroTemperature(AReader: TReader);
begin
  if AReader.ReadBoolean then
    FTemperature := 0;
end;

procedure TIntelligenceChatSettings.WriteZeroTemperature(AWriter: TWriter);
begin
  AWriter.WriteBoolean(True);
end;

function TIntelligenceChatSettings.PresencePenaltyStored: Boolean;
begin
  Result := FPresencePenalty <> 0;
end;

function TIntelligenceChatSettings.FrequencyPenaltyStored: Boolean;
begin
  Result := FFrequencyPenalty <> 0;
end;

function TIntelligenceChatSettings.TopPStored: Boolean;
begin
  Result := FTopP <> 0;
end;

function TIntelligenceChatSettings.TopKStored: Boolean;
begin
  Result := FTopK <> 0;
end;

procedure TIntelligenceChatSettings.Assign(Source: TPersistent);
var
  LSource: TIntelligenceChatSettings;
begin
  if Source is TIntelligenceChatSettings then
  begin
    LSource := TIntelligenceChatSettings(Source);
    FTemperature := LSource.FTemperature;
    FTopP := LSource.FTopP;
    FTopK := LSource.FTopK;
    FSeed := LSource.FSeed;
    FN := LSource.FN;
    FMaxTokens := LSource.FMaxTokens;
    FJsonMode := LSource.FJsonMode;
    FStore := LSource.FStore;
    FUser := LSource.FUser;
    FStop := LSource.FStop;
    FPresencePenalty := LSource.FPresencePenalty;
    FFrequencyPenalty := LSource.FFrequencyPenalty;
  end
  else
    inherited;
end;

procedure TIntelligenceChatSettings.ApplyTo(var ASettings: TChatSettings);
begin
  ASettings.temperature := FTemperature;
  ASettings.top_p := FTopP;
  ASettings.top_k := FTopK;
  ASettings.seed := FSeed;
  if FN > 0 then
    ASettings.n := FN;
  ASettings.max_tokens := FMaxTokens;
  ASettings.json_mode := FJsonMode;
  ASettings.store := FStore;
  ASettings.user := FUser;
  ASettings.stop := FStop;
  ASettings.presence_penalty := FPresencePenalty;
  ASettings.frequency_penalty := FFrequencyPenalty;
end;

{ TIntelligenceChat }

constructor TIntelligenceChat.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FSystemPrompt := TStringList.Create;
  FSettings := TIntelligenceChatSettings.Create;
  FHistory := TObjectList<TIntelligenceChatMessage>.Create(True);
  FRecordedFunctions := TList<TRecordedFunction>.Create;
  FKeepHistory := True;
end;

destructor TIntelligenceChat.Destroy;
begin
  inherited; // waits out any in-flight request first
  FreeAndNil(FRecordedFunctions);
  FreeAndNil(FHistory);
  FreeAndNil(FSettings);
  FreeAndNil(FSystemPrompt);
end;

procedure TIntelligenceChat.SetSystemPrompt(AValue: TStrings);
begin
  FSystemPrompt.Assign(AValue);
end;

procedure TIntelligenceChat.SetSettings(AValue: TIntelligenceChatSettings);
begin
  FSettings.Assign(AValue);
end;

procedure TIntelligenceChat.ResetUsage;
begin
  FTotalUsage := Default(TTokenUsage);
  FCost := 0;
  FTotalCost := 0;
  FCostKnown := False;
  FTotalCostUnknown := False;
end;

function TIntelligenceChat.TryGetCost(out ACost: Double): Boolean;
begin
  ACost := FCost;
  Result := FCostKnown;
end;

function TIntelligenceChat.TryGetTotalCost(out ACost: Double): Boolean;
begin
  ACost := FTotalCost;
  Result := not FTotalCostUnknown;
end;

procedure TIntelligenceChat.CountUsage(const AUsage: TTokenUsage; const AModel, ARequestedModel: string);
var
  LPrice: TTokenPrice;
begin
  FTotalUsage := FTotalUsage + AUsage;
  FCost := 0;
  FCostKnown := AUsage.HasReportedCost;
  if FCostKnown then
    FCost := AUsage.ReportedCost
  else if (AUsage.TotalTokens > 0) and Assigned(Connection) and
    (Connection.TryGetPrice(AModel, LPrice) or Connection.TryGetPrice(ARequestedModel, LPrice)) then
  begin
    FCostKnown := True;
    FCost := AUsage.Cost(LPrice);
  end;
  if FCostKnown then
    FTotalCost := FTotalCost + FCost
  else
    FTotalCostUnknown := True;
end;

procedure TIntelligenceChat.ClearHistory;
begin
  FHistory.Clear;
  FServerConversationID := ''; // next send starts a fresh server-side thread
end;

procedure TIntelligenceChat.AddHistoryMessage(const ARole, AContent: string);
begin
  AppendHistory(ARole, AContent, nil);
end;

procedure TIntelligenceChat.RegisterFunctions(const AInstance: TObject);
var
  LRec: TRecordedFunction;
begin
  LRec := Default(TRecordedFunction);
  LRec.Instance := AInstance;
  FRecordedFunctions.Add(LRec);
  if AInstance is TComponent then
    TComponent(AInstance).FreeNotification(Self);
end;

procedure TIntelligenceChat.Notification(AComponent: TComponent; Operation: TOperation);
var
  I: Integer;
begin
  inherited;
  if (Operation = opRemove) and Assigned(FRecordedFunctions) then
    for I := FRecordedFunctions.Count - 1 downto 0 do
      if FRecordedFunctions[I].Instance = AComponent then
        FRecordedFunctions.Delete(I);
end;

procedure TIntelligenceChat.RegisterFunction(const AName, ADescription, ASchemaJSON: string; const AHandler: TFunctionHandler);
var
  LRec: TRecordedFunction;
begin
  LRec := Default(TRecordedFunction);
  LRec.Name := AName;
  LRec.Description := ADescription;
  LRec.SchemaJSON := ASchemaJSON;
  LRec.Handler := AHandler;
  FRecordedFunctions.Add(LRec);
end;

// A new registry for each request, so that one still running is not affected
// by what is registered later. nil when there are no functions.
function TIntelligenceChat.BuildFunctions(ALLM: TBaseLLM): TFunctionRegistry;
var
  LRec: TRecordedFunction;
  LSchema: TJSONObject;
  LSources: Boolean;
begin
  if FRecordedFunctions.Count = 0 then
    Exit(nil);

  Result := ALLM.NewFunctionRegistry;
  try
    // Those of servers last, so that they cannot take a name of the program's
    for LSources := False to True do
    for LRec in FRecordedFunctions do
    begin
      if IsFunctionSource(LRec.Instance) <> LSources then
        Continue;
      if Assigned(LRec.Handler) then
      begin
        // TFunctionRegistry takes ownership of the schema
        LSchema := TJSONObject.ParseJSONValue(LRec.SchemaJSON) as TJSONObject;
        if not Assigned(LSchema) then
          raise EIntelligenceError.CreateFmt('Invalid schema JSON for function "%s"', [LRec.Name]);
        Result.RegisterFunction(LRec.Name, LRec.Description, LSchema, LRec.Handler);
      end
      else
        Result.RegisterFunctions(LRec.Instance);
    end;
  except
    Result.Free;
    raise;
  end;

  // Route registry logs (tool-call payloads) through the component's events
  Result.OnLog :=
    procedure(AMessage: string)
    var
      LDetail: string;
    begin
      LDetail := AMessage;
      Deliver(
        procedure
        begin
          if Assigned(FOnFunctionCall) then
            FOnFunctionCall(Self, LDetail);
          if Assigned(FOnLog) then
            FOnLog(Self, LDetail);
        end);
    end;
end;

function TIntelligenceChat.BuildChatSettings(ALLM: TBaseLLM; ASchemaClass: TClass; const ASchemaName: string): TChatSettings;
begin
  Result := Default(TChatSettings);
  FSettings.ApplyTo(Result);
  Result.model := FModel;
  if Result.model.IsEmpty then
    Result.model := Connection.DefaultModel;
  if Assigned(ASchemaClass) then
  begin
    Result.ResponseSchema := ASchemaClass;
    if ASchemaName.IsEmpty then
      Result.ResponseSchemaName := ASchemaClass.ClassName.ToLower
    else
      Result.ResponseSchemaName := ASchemaName;
  end;
end;

procedure CopyAttachment(const ASource: TIntelligenceAttachment; ADest: TChatAttachment);
begin
  ADest.Kind := ASource.Kind;
  ADest.FileName := ASource.FileName;
  ADest.mimeType := ASource.MimeType;
  ADest.data := ASource.Data;
  ADest.url := ASource.Url;
end;

function TIntelligenceChat.MaterializeMessages(ALLM: TBaseLLM; ANewestOnly: Boolean): TObjectList<TChatMessage>;
var
  LEntry: TIntelligenceChatMessage;
  LMsg: TChatMessage;
  LVision: TChatVisionMessage;
  LAttachment: TIntelligenceAttachment;
  LDocument: TChatAttachment;
  LBytes: TBytes;
  LStream: TBytesStream;
  LFirstIndex, LIndex: Integer;
begin
  // ANewestOnly: the server already holds the earlier turns (server-side
  // history) - send just the system prompt and the newest entry
  if ANewestOnly and (FHistory.Count > 0) then
    LFirstIndex := FHistory.Count - 1
  else
    LFirstIndex := 0;
  Result := TObjectList<TChatMessage>.Create(True);
  try
    if FSystemPrompt.Text.Trim <> '' then
    begin
      LMsg := ALLM.CreateChatMessage;
      LMsg.Role := 'system';
      LMsg.Content := FSystemPrompt.Text.Trim;
      Result.Add(LMsg);
    end;

    for LIndex := LFirstIndex to FHistory.Count - 1 do
    begin
      LEntry := FHistory[LIndex];
      if Length(LEntry.Attachments) > 0 then
      begin
        LVision := ALLM.CreateChatVisionMessage;
        Result.Add(LVision);
        LVision.Role := LEntry.Role;
        LVision.Content := LEntry.Content;
        for LAttachment in LEntry.Attachments do
        begin
          if LAttachment.Kind = cakDocument then
          begin
            LDocument := TChatAttachment.Create;
            LVision.Attachments.Add(LDocument);
            CopyAttachment(LAttachment, LDocument);
          end
          else if not LAttachment.Url.IsEmpty then
            LVision.AddImageURL(LAttachment.Url)
          else
          begin
            LBytes := TNetEncoding.Base64String.DecodeStringToBytes(LAttachment.Data);
            LStream := TBytesStream.Create(LBytes);
            try
              LVision.AddImageStream(LStream, LAttachment.MimeType);
            finally
              LStream.Free;
            end;
          end;
        end;
      end
      else
      begin
        LMsg := ALLM.CreateChatMessage;
        LMsg.Role := LEntry.Role;
        LMsg.Content := LEntry.Content;
        Result.Add(LMsg);
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TIntelligenceChat.AppendHistory(const ARole, AContent: string; const AAttachments: TArray<TIntelligenceAttachment>);
var
  LEntry: TIntelligenceChatMessage;
begin
  LEntry := TIntelligenceChatMessage.Create;
  LEntry.Role := ARole;
  LEntry.Content := AContent;
  LEntry.Attachments := AAttachments;
  FHistory.Add(LEntry);
end;

procedure TIntelligenceChat.AddUserImage(const AFileNameOrURL: string; const AMimeType: string);
var
  LAttachment: TIntelligenceAttachment;
  LBytes: TBytes;
begin
  LAttachment := Default(TIntelligenceAttachment);
  if AFileNameOrURL.StartsWith('http://', True) or AFileNameOrURL.StartsWith('https://', True) then
    LAttachment.Url := AFileNameOrURL
  else
  begin
    LBytes := TFile.ReadAllBytes(AFileNameOrURL);
    LAttachment.Data := TNetEncoding.Base64String.EncodeBytesToString(LBytes);
    if AMimeType.IsEmpty then
      LAttachment.MimeType := 'image/png'
    else
      LAttachment.MimeType := AMimeType;
  end;
  if not AMimeType.IsEmpty then
    LAttachment.MimeType := AMimeType;
  FPendingAttachments := FPendingAttachments + [LAttachment];
end;

procedure TIntelligenceChat.AddUserAttachment(const AAttachment: TIntelligenceAttachment);
begin
  FPendingAttachments := FPendingAttachments + [AAttachment];
end;

procedure TIntelligenceChat.AddPendingDocuments(AMessage: TChatVisionMessage);
var
  LSource: TChatAttachment;
  LAttachment: TIntelligenceAttachment;
begin
  for LSource in AMessage.Attachments do
  begin
    LAttachment.Kind := LSource.Kind;
    LAttachment.FileName := LSource.FileName;
    LAttachment.MimeType := LSource.mimeType;
    LAttachment.Data := LSource.data;
    LAttachment.Url := LSource.url;
    FPendingAttachments := FPendingAttachments + [LAttachment];
  end;
end;

procedure TIntelligenceChat.AddUserDocument(const AFileNameOrURL: string; const AMimeType: string);
var
  LMessage: TChatVisionMessage;
begin
  LMessage := TChatVisionMessage.Create;
  try
    if AFileNameOrURL.StartsWith('http://', True) or AFileNameOrURL.StartsWith('https://', True) then
      LMessage.AddDocumentURL(AFileNameOrURL, AMimeType)
    else
      LMessage.AddDocumentFile(AFileNameOrURL, AMimeType);
    AddPendingDocuments(LMessage);
  finally
    LMessage.Free;
  end;
end;

procedure TIntelligenceChat.AddUserDocument(AStream: TStream; const AFileName, AMimeType: string);
var
  LMessage: TChatVisionMessage;
begin
  LMessage := TChatVisionMessage.Create;
  try
    LMessage.AddDocumentStream(AStream, AFileName, AMimeType);
    AddPendingDocuments(LMessage);
  finally
    LMessage.Free;
  end;
end;

// A refused document must not reach the history, or every later message in
// the conversation would be refused with it.
procedure TIntelligenceChat.CheckPendingDocuments(ALLM: TBaseLLM);
var
  LAttachment: TIntelligenceAttachment;
  LDocument: TChatAttachment;
begin
  LDocument := TChatAttachment.Create;
  try
    try
      for LAttachment in FPendingAttachments do
        if LAttachment.Kind = cakDocument then
        begin
          CopyAttachment(LAttachment, LDocument);
          ALLM.CheckDocument(LDocument);
        end;
    except
      FPendingAttachments := nil;
      raise;
    end;
  finally
    LDocument.Free;
  end;
end;

function TIntelligenceChat.ParseStructured(ASchemaClass: TClass; const AContent: string): TObject;

  function FindPair(AObj: TJSONObject; const AName: string): TJSONPair;
  var
    i: Integer;
  begin
    for i := 0 to AObj.Count - 1 do
      if SameText(AObj.Pairs[i].JsonString.Value, AName) then
        Exit(AObj.Pairs[i]);
    Result := nil;
  end;

  procedure PopulateObject(AInstance: TObject; AJSON: TJSONObject);
  var
    LCtx: TRttiContext;
    LType: TRttiType;
    LField: TRttiField;
    LPair: TJSONPair;
    LArr: TJSONArray;
    LListObj: TObject;
    LAddMethod: TRttiMethod;
    LInner: TRttiType;
    LGenericName, LInnerName: string;
    i: Integer;
  begin
    LCtx := TRttiContext.Create;
    try
      LType := LCtx.GetType(AInstance.ClassType);
      for LField in LType.GetFields do
      begin
        LPair := FindPair(AJSON, LField.Name);
        if (LPair = nil) or (LPair.JsonValue is TJSONNull) then
          Continue;
        case LField.FieldType.TypeKind of
          tkString, tkUString, tkLString, tkWString:
            LField.SetValue(AInstance, LPair.JsonValue.Value);
          tkInteger:
            LField.SetValue(AInstance, LPair.JsonValue.AsType<Integer>);
          tkInt64:
            LField.SetValue(AInstance, LPair.JsonValue.AsType<Int64>);
          tkFloat:
            LField.SetValue(AInstance, LPair.JsonValue.AsType<Double>);
          tkEnumeration:
            if LField.FieldType.Handle = TypeInfo(Boolean) then
              LField.SetValue(AInstance, SameText(LPair.JsonValue.Value, 'true'));
          tkClass:
            if LField.FieldType.Name.StartsWith('TObjectList<') and (LPair.JsonValue is TJSONArray) then
            begin
              LGenericName := LField.FieldType.ToString;
              LInnerName := Copy(LGenericName, Pos('<', LGenericName) + 1,
                Length(LGenericName) - Pos('<', LGenericName) - 1);
              LInner := LCtx.FindType(LInnerName);
              if Assigned(LInner) and (LInner.TypeKind = tkClass) then
              begin
                LArr := TJSONArray(LPair.JsonValue);
                LListObj := LField.GetValue(AInstance).AsObject;
                if LListObj = nil then
                begin
                  // Construct the TObjectList via its (AOwnsObjects) constructor
                  // so freeing the parsed object frees the items too
                  var LCtor: TRttiMethod := nil;
                  for var LMethod in LCtx.GetType(LField.FieldType.AsInstance.MetaclassType).GetMethods('Create') do
                    if LMethod.IsConstructor and (Length(LMethod.GetParameters) = 1) and
                       (LMethod.GetParameters[0].ParamType.Handle = TypeInfo(Boolean)) then
                    begin
                      LCtor := LMethod;
                      Break;
                    end;
                  if Assigned(LCtor) then
                    LListObj := LCtor.Invoke(LField.FieldType.AsInstance.MetaclassType,
                      [TValue.From<Boolean>(True)]).AsObject
                  else
                    LListObj := LField.FieldType.AsInstance.MetaclassType.Create;
                  LField.SetValue(AInstance, LListObj);
                end;
                LAddMethod := LCtx.GetType(LListObj.ClassType).GetMethod('Add');
                if Assigned(LAddMethod) then
                  for i := 0 to LArr.Count - 1 do
                    if LArr.Items[i] is TJSONObject then
                    begin
                      var LItem := LInner.AsInstance.MetaclassType.Create;
                      PopulateObject(LItem, TJSONObject(LArr.Items[i]));
                      LAddMethod.Invoke(LListObj, [LItem]);
                    end;
              end;
            end
            else if LPair.JsonValue is TJSONObject then
            begin
              LListObj := LField.GetValue(AInstance).AsObject;
              if LListObj = nil then
              begin
                LListObj := LField.FieldType.AsInstance.MetaclassType.Create;
                LField.SetValue(AInstance, LListObj);
              end;
              PopulateObject(LListObj, TJSONObject(LPair.JsonValue));
            end;
        end;
      end;
    finally
      LCtx.Free;
    end;
  end;

var
  LJSON: TJSONValue;
  LText: string;
  LStart, LEnd: Integer;
begin
  // Tolerate markdown fences / prose around the JSON object
  LText := AContent;
  LStart := Pos('{', LText);
  LEnd := LText.LastIndexOf('}');
  if (LStart > 0) and (LEnd >= LStart) then
    LText := Copy(LText, LStart, LEnd - LStart + 2);
  LJSON := TJSONObject.ParseJSONValue(LText);
  if not (LJSON is TJSONObject) then
  begin
    LJSON.Free;
    raise EIntelligenceError.Create('The response is not a valid JSON object for the requested schema');
  end;
  try
    Result := ASchemaClass.Create;
    try
      PopulateObject(Result, TJSONObject(LJSON));
    except
      Result.Free;
      raise;
    end;
  finally
    LJSON.Free;
  end;
end;

procedure TIntelligenceChat.FreeParsedDeep(AObject: TObject);
var
  LCtx: TRttiContext;
  LField: TRttiField;
  LChild: TObject;
begin
  if AObject = nil then
    Exit;
  // Schema classes have no destructors; free their class-typed fields.
  // TObjectLists constructed by ParseStructured own their items.
  LCtx := TRttiContext.Create;
  try
    for LField in LCtx.GetType(AObject.ClassType).GetFields do
      if LField.FieldType.TypeKind = tkClass then
      begin
        LChild := LField.GetValue(AObject).AsObject;
        if Assigned(LChild) then
        begin
          if not LField.FieldType.Name.StartsWith('TObjectList<') then
            FreeParsedDeep(LChild)
          else
            LChild.Free;
          if LField.GetValue(AObject).AsObject = LChild then
            LField.SetValue(AObject, TValue.From<TObject>(nil));
        end;
      end;
  finally
    LCtx.Free;
  end;
  AObject.Free;
end;

procedure TIntelligenceChat.DoExecute(const AText: string; ASchemaClass: TClass; const ASchemaName: string; const AContext: TValue);
var
  LLLM: TBaseLLM;
  LState: TChatRequestState;
  LStreaming: Boolean;
  LResponse: TChatResponse; // written by worker, read after completion
  LUsage: TTokenUsage; // likewise; also has the requests before a failure
  LModel: string;
  LKeepHistory: Boolean;
  LServerSide: Boolean;
  LAsync: Boolean;
  LCostUnknown: Boolean; // stopped while the provider was at work
  LQuestion: TIntelligenceChatMessage;
begin
  // A shared conversation history needs strict request ordering; stateless
  // one-shots (KeepHistory=False) may overlap freely.
  if FKeepHistory and Busy then
    raise EIntelligenceBusy.CreateFmt(
      '%s is busy (KeepHistory=True serializes requests; set KeepHistory=False for concurrent one-shots)',
      [Name]);

  LLLM := RequireLLM;

  // Server-side history: the provider stores the conversation; once a
  // handle exists, only the newest turn is transmitted. Needs KeepHistory
  // (the busy gate above then also protects the conversation handle).
  LServerSide := FServerSideHistory and FKeepHistory and LLLM.SupportsServerSideHistory;

  LState := TChatRequestState.Create;
  try
    LState.Functions := BuildFunctions(LLLM);
    LState.MaxToolCallDepth := FMaxToolCallDepth;
    CheckPendingDocuments(LLLM);
    if not FKeepHistory then
      FHistory.Clear;
    AppendHistory('user', AText, FPendingAttachments);
    LQuestion := FHistory.Last;
    FPendingAttachments := nil;

    // Copy everything the worker needs BEFORE capture. The settings live on a
    // state object rather than in a local because Delphi 11 cannot capture a
    // custom managed record (TChatSettings has a class operator Initialize) in
    // an anonymous method - it fails with internal error C24524. Capturing an
    // object reference is safe on every version. TChatResponse only *contains*
    // such a record, which captures fine, so it stays a local.
    LState.Settings := BuildChatSettings(LLLM, ASchemaClass, ASchemaName);
    if LServerSide then
    begin
      LState.Settings.store := True;
      LState.Settings.PreviousResponseID := FServerConversationID;
    end;
    LState.Messages := MaterializeMessages(LLLM, LServerSide and (FServerConversationID <> ''));
  except
    LState.Free;
    raise;
  end;
  LStreaming := FStreaming;
  LKeepHistory := FKeepHistory;
  LUsage := Default(TTokenUsage);
  LModel := LState.Settings.model;
  LAsync := Asynchronous;
  LCostUnknown := False;

  RunRequest(
    procedure // worker: only touches captured copies
    begin
      try
        try
          LLLM.RunWithFunctions(LState.Functions, LState.MaxToolCallDepth,
            procedure
            begin
              if LStreaming then
                LResponse := LLLM.ChatCompletionStream(LState.Settings, LState.Messages,
                  procedure(const AChunk: string; ADone: Boolean)
                  var
                    LChunkCopy: string;
                    LDoneCopy: Boolean;
                  begin
                    // copy const params before queue-capture
                    LChunkCopy := AChunk;
                    LDoneCopy := ADone;
                    Deliver(
                      procedure
                      begin
                        if Assigned(FOnChunk) then
                          FOnChunk(Self, LChunkCopy, LDoneCopy);
                      end,
                      AContext); // Context reads correctly per chunk even with overlapping streams
                  end)
              else
                LResponse := LLLM.ChatCompletion(LState.Settings, LState.Messages);
            end, @LUsage);
        except
          on E: ELLMStopped do
          begin
            LCostUnknown := E.WasSent;
            raise;
          end;
        end;
      finally
        // Always runs, even when the component was destroyed mid-flight and
        // the completion below is skipped, so nothing leaks.
        FreeAndNil(LState);
      end;
    end,
    procedure(AError: Exception) // completion: main thread (async) / caller (sync)
    var
      LParsed: TObject;
    begin
      if Assigned(AError) then
      begin
        // One that never got a reply has used nothing
        if LUsage.Requests > 0 then
          CountUsage(LUsage, LModel, LModel);
        if LCostUnknown then
        begin
          FCostKnown := False;
          FTotalCostUnknown := True;
        end;
        if AError is EIntelligenceCancelled then
        begin
          if LKeepHistory and (FHistory.IndexOf(LQuestion) >= 0) then
            FHistory.Remove(LQuestion);
          HandleCancelled(AError, LAsync);
          Exit;
        end;
        HandleError(AError);
        Exit;
      end;
      begin
        if LUsage.Requests = 0 then
          LUsage := LResponse.Usage; // an LLM that does not report as it goes
        CountUsage(LUsage, LResponse.Model, LModel);
        FLastResponse := LResponse;
        Inc(FReplyCount);
        if LServerSide then
          FServerConversationID := LResponse.Log_Id; // handle for the next turn (or a fork)
        if LKeepHistory then
          AppendHistory('assistant', LResponse.Content, nil);
        if Assigned(FOnResponse) then
          FOnResponse(Self, LResponse);
        if Assigned(ASchemaClass) then
        begin
          try
            LParsed := ParseStructured(ASchemaClass, LResponse.Content);
          except
            on E: Exception do
            begin
              HandleError(E);
              Exit;
            end;
          end;
          try
            if Assigned(FOnStructuredResponse) then
              FOnStructuredResponse(Self, LResponse, LParsed);
          finally
            // documented contract: freed (deeply) after the event returns
            FreeParsedDeep(LParsed);
          end;
        end;
      end;
    end,
    AContext);
end;

procedure TIntelligenceChat.Send(const AText: string);
begin
  DoExecute(AText, nil, '', TValue.Empty);
end;

procedure TIntelligenceChat.Send(const AText: string; const AContext: TValue);
begin
  DoExecute(AText, nil, '', AContext);
end;

procedure TIntelligenceChat.SendStructured(const AText: string; ASchemaClass: TClass; const ASchemaName: string);
begin
  DoExecute(AText, ASchemaClass, ASchemaName, TValue.Empty);
end;

procedure TIntelligenceChat.SendStructured(const AText: string; ASchemaClass: TClass; const ASchemaName: string; const AContext: TValue);
begin
  DoExecute(AText, ASchemaClass, ASchemaName, AContext);
end;

procedure TIntelligenceChat.Cancel;
begin
  CancelRequests;
end;

function TIntelligenceChat.Ask(const AText: string): string;
var
  LWasAsync: Boolean;
  LReplyCount: Integer;
begin
  LReplyCount := FReplyCount;
  LWasAsync := Asynchronous;
  Asynchronous := False;
  try
    Send(AText);
  finally
    Asynchronous := LWasAsync;
  end;
  // FLastResponse is still that of an earlier question when this one failed
  Result := '';
  if FReplyCount <> LReplyCount then
    Result := FLastResponse.Content;
end;

end.
