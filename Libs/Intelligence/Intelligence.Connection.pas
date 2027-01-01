unit Intelligence.Connection;

// TIntelligenceConnection - the FireDAC-style connection component: pick a
// Provider by name, everything else is generic. Also declares
// TIntelligenceComponent, the base for TIntelligenceChat/Embeddings (and
// future TTS/STT components) with the shared async engine.
//
// Framework-neutral: usable from VCL, FMX and console. In asynchronous mode
// events are delivered with TThread.Queue and fire on the main thread (a
// console app must pump CheckSynchronize); in synchronous mode everything
// runs on the calling thread.
//
// API keys are NEVER stored on the component or in the DFM - they are
// resolved from the encrypted TApiKeyStore at Open time.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Threading,
  System.Rtti,
  Intelligence.Types,
  Intelligence.Providers,
  uLLM,
  uAIRequest,
  uEmbeddings,
  uImageGeneration,
  uTTS,
  uSTT;

type
  TIntelligenceConnection = class;

  // Decouples queued event closures from component lifetime: the destructor
  // detaches, after which any still-queued closure no-ops.
  IIntelligenceRequestContext = interface
    ['{7E1B7C51-27D5-4A56-9A31-B54F1B7A2C10}']
    function IsAttached: Boolean;
    procedure Detach;
    // The program wants no more of this request
    procedure Cancel;
    function IsCancelled: Boolean;
  end;

  // Holds the result of a request until its event has had it. It is freed with
  // the holder when that never happens, because the request was cancelled or
  // the component has gone.
  IResultHolder = interface
    // Frees what it held before
    procedure Put(AResult: TObject);
    function Get: TObject;
  end;

  TResultHolder = class(TInterfacedObject, IResultHolder)
  private
    FResult: TObject;
  public
    destructor Destroy; override;
    procedure Put(AResult: TObject);
    function Get: TObject;
  end;

  TIntelligenceComponent = class(TComponent)
  private
    FConnection: TIntelligenceConnection;
    FAsynchronous: Boolean;
    FPendingCount: Integer;
    FOnError: TIntelligenceErrorEvent;
    FOnBusyChanged: TNotifyEvent;
    FOnCancelled: TNotifyEvent;
    FActiveContexts: TList<IIntelligenceRequestContext>;
    FTasks: TList<ITask>;
    FUserContext: TValue;
    procedure SetConnection(AValue: TIntelligenceConnection);
    function GetBusy: Boolean;
    procedure FinishRequest(const ARequest: IIntelligenceRequestContext; AError: Exception;
      const ADone: TProc<Exception>);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    function RequireConnection: TIntelligenceConnection;
    function RequireLLM: TBaseLLM;
    // The API key and settings of the current provider, for services that this
    // unit does not know. The key is for that service only: do not keep it.
    procedure ResolveSettings(out AApiKey: string; AParams: TStrings);
    // Pending-request counter; OnBusyChanged fires on the 0<->1 transitions.
    procedure BeginPending;
    procedure EndPending;
    procedure HandleError(AException: Exception); virtual;
    // For a component that is still busy with what went wrong: without an
    // OnError handler, the exception waits until it is not
    procedure ReportProblem(const AMessage: string);
    // Call when ADone gets an EIntelligenceCancelled. Fires OnCancelled, and
    // raises it for a synchronous request, which has nothing to return.
    procedure HandleCancelled(AError: Exception; AWasAsynchronous: Boolean);
    // Stops all requests in flight, as soon as they allow. ADone gets an
    // EIntelligenceCancelled, even when the reply has just come in.
    procedure CancelRequests;
    // Runs AWork on a background task (Asynchronous) or inline (sync).
    // Multiple requests may be in flight at once - AWork must only touch
    // state copied before the call. ADone is delivered on the main thread
    // (async) / calling thread (sync) with nil on success or the exception;
    // the pending count is decremented before ADone fires. Completions are
    // delivered one at a time on the main thread.
    procedure RunRequest(const AWork: TProc; const ADone: TProc<Exception>); overload;
    // AContext is the caller-supplied correlation value: it is re-asserted
    // into the Context property immediately before this request's events
    // fire, so handlers always read the value their request was started
    // with, even with several requests in flight.
    procedure RunRequest(const AWork: TProc; const ADone: TProc<Exception>; const AContext: TValue); overload;
    // Delivers AProc to the main thread when asynchronous, inline when not.
    // Safe to call from the worker (e.g. per streaming chunk). The AContext
    // overload asserts the request's Context before AProc runs.
    procedure Deliver(const AProc: TProc); overload;
    procedure Deliver(const AProc: TProc; const AContext: TValue); overload;
    property Connection: TIntelligenceConnection read FConnection write SetConnection;
    property Asynchronous: Boolean read FAsynchronous write FAsynchronous default True;
    property OnError: TIntelligenceErrorEvent read FOnError write FOnError;
    property OnBusyChanged: TNotifyEvent read FOnBusyChanged write FOnBusyChanged;
    property OnCancelled: TNotifyEvent read FOnCancelled write FOnCancelled;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // True while any request is in flight.
    property Busy: Boolean read GetBusy;
    // The context value of the request whose event is currently firing.
    // Read it INSIDE OnResponse/OnChunk/OnImages/OnEmbeddings/OnError to
    // correlate responses and chain the next request - event deliveries are
    // serialized on the main thread, so it is always the firing request's
    // value there. Outside a handler (with several requests in flight) it is
    // simply the most recently asserted value. Objects stored here are NOT
    // owned by the component.
    property Context: TValue read FUserContext;
  end;

  TIntelligenceConnection = class(TComponent)
  private
    FProvider: string;
    FParams: TStrings;
    FApiKeyName: string;
    FLLM: TBaseLLM;
    FModelLister: TIntelligenceComponent;
    FStreamedConnected: Boolean;
    FClients: TList<TIntelligenceComponent>;
    FGeneration: Integer;
    FMaxRetries: Integer;
    FPrices: TStrings;
    FTimeLimit: Integer;
    FOnBeforeConnect: TNotifyEvent;
    FOnAfterConnect: TNotifyEvent;
    FOnLog: TIntelligenceLogEvent;
    FOnModels: TIntelligenceModelsEvent;
    FOnModelsCancelled: TNotifyEvent;
    FOnModelsError: TIntelligenceErrorEvent;
    FOnResolveApiKey: TIntelligenceResolveKeyEvent;
    procedure SetMaxRetries(AValue: Integer);
    procedure SetPrices(AValue: TStrings);
    procedure SetTimeLimit(AValue: Integer);
    procedure SetProvider(const AValue: string);
    procedure SetParams(AValue: TStrings);
    procedure SetApiKeyName(const AValue: string);
    function GetConnected: Boolean;
    procedure SetConnected(AValue: Boolean);
    function GetLLM: TBaseLLM;
    function CreateLLM: TBaseLLM;
    procedure CheckNotDesigning(const AMethod: string);
    procedure ParamsChanged(Sender: TObject);
    function RequireProviderInfo: TIntelligenceProviderInfo;
    function ResolveApiKey(const AInfo: TIntelligenceProviderInfo): string;
    function BuildResolvedParams(const AInfo: TIntelligenceProviderInfo): TStringList;
    procedure CheckClientsNotBusy;
    procedure ApplyRequestSettings(AService: TAIService);
  protected
    procedure Loaded; override;
    procedure DoLog(const AMessage: string);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Open;
    procedure Close;
    // Registered provider names, for populating pickers - offline.
    class procedure GetProviderNames(AList: TStrings);
    // The provider's default model from the registry - offline.
    function DefaultModel: string;
    // Registry capability flags for the current provider - offline.
    function Capabilities: TIntelligenceCapabilities;
    // Lists the provider's live models. Hits the network - raises at design time.
    // Blocks until they are there; ListModels does not.
    procedure GetModels(AList: TStrings);
    // The same in the background, always asking the provider anew. Ends in one
    // of OnModels, OnModelsError and OnModelsCancelled. A list that is still on
    // its way is cancelled first. Chats can go on meanwhile.
    procedure ListModels;
    // Stops ListModels, usually within a fraction of a second. Choosing
    // another Provider does so too. Call it from the main thread.
    procedure CancelListModels;
    // Constructs an embedding service for the current provider; caller owns
    // it. Raises (naming the capable providers) when unsupported.
    function CreateEmbeddingService: TEmbeddingService;
    // Constructs an image generator for the current provider; caller owns
    // it. Raises (naming the capable providers) when unsupported.
    function CreateImageGenerator: TBaseImageGeneration;
    function DefaultImageModel: string;
    // Speech services for the current provider; caller owns the result.
    // Each raises (naming the capable providers) when unsupported.
    function CreateTextToSpeech: TBaseTextToSpeech;
    function CreateSpeechToText: TBaseSpeechToText;
    function DefaultVoice: string;
    function DefaultTranscribeModel: string;
    // The price for AModel from Prices. False when it is not there.
    function TryGetPrice(const AModel: string; out APrice: TTokenPrice): Boolean;
    procedure RegisterClient(AClient: TIntelligenceComponent);
    procedure UnregisterClient(AClient: TIntelligenceComponent);
    // The underlying provider instance; auto-opens on first access.
    property LLM: TBaseLLM read GetLLM;
    // Incremented on every Open - lets clients detect that the LLM instance
    // was replaced (pointer identity is unreliable after free/realloc).
    property Generation: Integer read FGeneration;
  published
    property Provider: string read FProvider write SetProvider;
    // name=value settings such as Endpoint / DeploymentId. Never API keys.
    property Params: TStrings read FParams write SetParams;
    // Overrides which ApiKeyStore entry supplies the key ('' = provider default)
    property ApiKeyName: string read FApiKeyName write SetApiKeyName;
    // How often a request is tried again when the provider is busy.
    // OnLog reports each one.
    property MaxRetries: Integer read FMaxRetries write SetMaxRetries default DEFAULT_MAX_RETRIES;
    // The longest a chat reply, an image, speech, a transcript, embeddings or
    // a list of models may take, in seconds, before it fails with ELLMTimeLimit. The time that speech plays
    // does not count. It covers everything: retries, and the functions the model
    // calls (one that is running is not broken off). 0 sets no limit: a
    // request then only fails when the provider is silent for a long time,
    // from one to five minutes depending on the provider.
    property TimeLimit: Integer read FTimeLimit write SetTimeLimit default 0;
    // What models cost, for TIntelligenceChat.TryGetCost: one on each line, in
    // US dollars for a million tokens, as 'model=input,output,cached input,
    // cache write', such as 'gpt-5.4=2.50,15,0.25'. The last two may be left
    // out, and then cost the same as other input. A dated version of the
    // model, such as gpt-5.4-2026-03-05, has the same price unless it has a
    // line of its own.
    property Prices: TStrings read FPrices write SetPrices;
    property Connected: Boolean read GetConnected write SetConnected default False;
    property OnBeforeConnect: TNotifyEvent read FOnBeforeConnect write FOnBeforeConnect;
    property OnAfterConnect: TNotifyEvent read FOnAfterConnect write FOnAfterConnect;
    property OnLog: TIntelligenceLogEvent read FOnLog write FOnLog;
    // The names of the models that ListModels asked for
    property OnModels: TIntelligenceModelsEvent read FOnModels write FOnModels;
    property OnModelsCancelled: TNotifyEvent read FOnModelsCancelled write FOnModelsCancelled;
    // Without it, a failure of ListModels is raised in the main thread
    property OnModelsError: TIntelligenceErrorEvent read FOnModelsError write FOnModelsError;
    // Supply/override the API key at Open time from an application-owned
    // source. Keys are still never stored in Params or the DFM.
    property OnResolveApiKey: TIntelligenceResolveKeyEvent read FOnResolveApiKey write FOnResolveApiKey;
  end;

implementation

uses
  System.StrUtils,
  ApiKeyStore;

type
  TIntelligenceRequestContext = class(TInterfacedObject, IIntelligenceRequestContext)
  private
    FAttached: Boolean;
    FCancelled: Boolean;
  public
    constructor Create;
    function IsAttached: Boolean;
    procedure Detach;
    procedure Cancel;
    function IsCancelled: Boolean;
  end;

threadvar
  // Of the request that the current thread is working on
  CurrentRequest: IIntelligenceRequestContext;

// Runs AWork as part of a request, so that it can be cancelled
procedure RunAsRequest(const AContext: IIntelligenceRequestContext; const AWork: TProc);
var
  LOuterRequest: IIntelligenceRequestContext;
  LOuterCheck: TFunc<Boolean>;
begin
  // A function that the model calls may start a request of its own
  LOuterRequest := CurrentRequest;
  CurrentRequest := AContext;
  LOuterCheck := SetRequestCancelled(nil);
  SetRequestCancelled(
    function: Boolean
    begin
      Result := AContext.IsCancelled or not AContext.IsAttached or
        (Assigned(LOuterCheck) and LOuterCheck());
    end);
  try
    AWork();
  finally
    SetRequestCancelled(LOuterCheck);
    CurrentRequest := LOuterRequest;
  end;
end;

{ TIntelligenceRequestContext }

constructor TIntelligenceRequestContext.Create;
begin
  inherited Create;
  FAttached := True;
end;

function TIntelligenceRequestContext.IsAttached: Boolean;
begin
  Result := FAttached;
end;

procedure TIntelligenceRequestContext.Detach;
begin
  FAttached := False;
end;

procedure TIntelligenceRequestContext.Cancel;
begin
  FCancelled := True;
end;

function TIntelligenceRequestContext.IsCancelled: Boolean;
begin
  Result := FCancelled;
end;

{ TResultHolder }

destructor TResultHolder.Destroy;
begin
  FResult.Free;
  inherited;
end;

procedure TResultHolder.Put(AResult: TObject);
begin
  FreeAndNil(FResult);
  FResult := AResult;
end;

function TResultHolder.Get: TObject;
begin
  Result := FResult;
end;

{ TIntelligenceComponent }

constructor TIntelligenceComponent.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAsynchronous := True;
  FActiveContexts := TList<IIntelligenceRequestContext>.Create;
  FTasks := TList<ITask>.Create;
end;

destructor TIntelligenceComponent.Destroy;
var
  LContext: IIntelligenceRequestContext;
  LTask: ITask;
begin
  // Detach queued closures, then wait out all in-flight workers so nothing
  // touches a freed component.
  if Assigned(FActiveContexts) then
    for LContext in FActiveContexts do
      LContext.Detach;
  if Assigned(FTasks) then
    for LTask in FTasks do
    try
      LTask.Wait;
    except
      // the worker's exception was already routed via ADone; ignore here
    end;
  Connection := nil; // unregisters the client
  FreeAndNil(FTasks);
  FreeAndNil(FActiveContexts);
  inherited;
end;

procedure TIntelligenceComponent.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FConnection) then
    FConnection := nil;
end;

procedure TIntelligenceComponent.SetConnection(AValue: TIntelligenceConnection);
begin
  if AValue = FConnection then
    Exit;
  if Assigned(FConnection) then
  begin
    FConnection.UnregisterClient(Self);
    FConnection.RemoveFreeNotification(Self);
  end;
  FConnection := AValue;
  if Assigned(FConnection) then
  begin
    FConnection.FreeNotification(Self);
    FConnection.RegisterClient(Self);
  end;
end;

function TIntelligenceComponent.RequireConnection: TIntelligenceConnection;
begin
  if not Assigned(FConnection) then
    raise EIntelligenceError.CreateFmt('%s: Connection is not assigned', [Name]);
  Result := FConnection;
end;

function TIntelligenceComponent.RequireLLM: TBaseLLM;
begin
  Result := RequireConnection.LLM;
end;

procedure TIntelligenceComponent.ResolveSettings(out AApiKey: string; AParams: TStrings);
var
  LInfo: TIntelligenceProviderInfo;
  LResolved: TStringList;
begin
  LInfo := RequireConnection.RequireProviderInfo;
  AApiKey := FConnection.ResolveApiKey(LInfo);
  LResolved := FConnection.BuildResolvedParams(LInfo);
  try
    AParams.Assign(LResolved);
  finally
    LResolved.Free;
  end;
end;

function TIntelligenceComponent.GetBusy: Boolean;
begin
  Result := FPendingCount > 0;
end;

procedure TIntelligenceComponent.BeginPending;
begin
  Inc(FPendingCount);
  if (FPendingCount = 1) and Assigned(FOnBusyChanged) then
    FOnBusyChanged(Self);
end;

procedure TIntelligenceComponent.EndPending;
begin
  if FPendingCount > 0 then
    Dec(FPendingCount);
  if (FPendingCount = 0) and Assigned(FOnBusyChanged) then
    FOnBusyChanged(Self);
end;

procedure TIntelligenceComponent.HandleError(AException: Exception);
begin
  if Assigned(FOnError) then
    FOnError(Self, AException)
  else
    // Re-raise a copy: on the main thread this reaches the framework's normal
    // exception handling (VCL/FMX dialog); in a console it propagates out of
    // CheckSynchronize to the caller.
    raise EIntelligenceError.Create(AException.Message);
end;

procedure TIntelligenceComponent.ReportProblem(const AMessage: string);
var
  LError: EIntelligenceError;
  LMessage: string;
begin
  if Assigned(OnError) then
  begin
    LError := EIntelligenceError.Create(AMessage);
    try
      OnError(Self, LError);
    finally
      LError.Free;
    end;
    Exit;
  end;
  LMessage := AMessage;
  TThread.ForceQueue(nil,
    procedure
    begin
      raise EIntelligenceError.Create(LMessage);
    end);
end;

procedure TIntelligenceComponent.HandleCancelled(AError: Exception; AWasAsynchronous: Boolean);
begin
  if Assigned(FOnCancelled) then
    FOnCancelled(Self);
  if not AWasAsynchronous then
    raise EIntelligenceCancelled.Create(AError.Message);
end;

procedure TIntelligenceComponent.CancelRequests;
var
  LContext: IIntelligenceRequestContext;
begin
  for LContext in FActiveContexts do
    LContext.Cancel;
end;

procedure TIntelligenceComponent.Deliver(const AProc: TProc);
var
  LContext: IIntelligenceRequestContext;
begin
  LContext := CurrentRequest;
  if not FAsynchronous then
  begin
    if not Assigned(LContext) or not LContext.IsCancelled then
      AProc();
    Exit;
  end;
  // Capture a live per-request context so a destroyed component silences
  // the closure (the destructor detaches every context in the list)
  if not Assigned(LContext) then
    if FActiveContexts.Count > 0 then
      LContext := FActiveContexts.Last
    else
      LContext := TIntelligenceRequestContext.Create;
  TThread.Queue(nil,
    procedure
    begin
      if LContext.IsAttached and not LContext.IsCancelled then
        AProc();
    end);
end;

procedure TIntelligenceComponent.Deliver(const AProc: TProc; const AContext: TValue);
begin
  Deliver(
    procedure
    begin
      FUserContext := AContext;
      AProc();
    end);
end;

procedure TIntelligenceComponent.RunRequest(const AWork: TProc; const ADone: TProc<Exception>);
begin
  RunRequest(AWork, ADone, TValue.Empty);
end;

procedure TIntelligenceComponent.FinishRequest(const ARequest: IIntelligenceRequestContext;
  AError: Exception; const ADone: TProc<Exception>);
var
  LCancelled: Exception;
begin
  EndPending;
  FActiveContexts.Remove(ARequest);
  if not ARequest.IsCancelled then
  begin
    ADone(AError);
    Exit;
  end;
  LCancelled := EIntelligenceCancelled.Create('The request was cancelled');
  try
    ADone(LCancelled);
  finally
    LCancelled.Free;
  end;
end;

procedure TIntelligenceComponent.RunRequest(const AWork: TProc; const ADone: TProc<Exception>; const AContext: TValue);
var
  LContext: IIntelligenceRequestContext;
  LTask: ITask;
  LError: Exception;
begin
  FUserContext := AContext;
  LContext := TIntelligenceRequestContext.Create;
  FActiveContexts.Add(LContext);
  BeginPending;

  if not FAsynchronous then
  begin
    LError := nil;
    try
      RunAsRequest(LContext, AWork);
    except
      on E: Exception do
        LError := Exception(AcquireExceptionObject);
    end;
    try
      FinishRequest(LContext, LError, ADone);
    finally
      LError.Free;
    end;
    Exit;
  end;

  LTask := TTask.Run(
    procedure
    var
      LError: Exception;
    begin
      LError := nil;
      // The destructor waits for this thread. RunAsRequest also stops it when
      // the component is on its way out.
      try
        RunAsRequest(LContext, AWork);
      except
        on E: Exception do
          LError := Exception(AcquireExceptionObject);
      end;
      TThread.Queue(nil,
        procedure
        begin
          try
            if LContext.IsAttached then
            begin
              // Re-assert the context so completion events read the value
              // this request was started with (deliveries are serialized on
              // the main thread, so this is race-free)
              FUserContext := AContext;
              FTasks.Remove(LTask);
              FinishRequest(LContext, LError, ADone);
            end;
          finally
            LError.Free;
            LTask := nil; // it holds this procedure, which holds it
          end;
        end);
    end);
  FTasks.Add(LTask);
end;

{ TIntelligenceConnection }

constructor TIntelligenceConnection.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FParams := TStringList.Create;
  TStringList(FParams).OnChange := ParamsChanged;
  FClients := TList<TIntelligenceComponent>.Create;
  FMaxRetries := DEFAULT_MAX_RETRIES;
  FPrices := TStringList.Create;
end;

destructor TIntelligenceConnection.Destroy;
var
  LClient: TIntelligenceComponent;
begin
  FreeAndNil(FModelLister); // waits for its request to stop
  for LClient in FClients.ToArray do
    if LClient.Connection = Self then
      LClient.Connection := nil;
  FreeAndNil(FLLM);
  FreeAndNil(FClients);
  FreeAndNil(FParams);
  FreeAndNil(FPrices);
  inherited;
end;

procedure TIntelligenceConnection.RegisterClient(AClient: TIntelligenceComponent);
begin
  if not FClients.Contains(AClient) then
    FClients.Add(AClient);
end;

procedure TIntelligenceConnection.UnregisterClient(AClient: TIntelligenceComponent);
begin
  FClients.Remove(AClient);
end;

procedure TIntelligenceConnection.CheckClientsNotBusy;
var
  LClient: TIntelligenceComponent;
begin
  for LClient in FClients do
    if LClient.Busy then
      raise EIntelligenceBusy.CreateFmt(
        'Cannot close connection %s: component %s is busy', [Name, LClient.Name]);
end;

procedure TIntelligenceConnection.SetProvider(const AValue: string);
begin
  if SameText(AValue, FProvider) then
  begin
    FProvider := AValue;
    Exit;
  end;
  Close;
  CancelListModels;
  FProvider := AValue;
end;

procedure TIntelligenceConnection.SetParams(AValue: TStrings);
begin
  FParams.Assign(AValue);
end;

procedure TIntelligenceConnection.ParamsChanged(Sender: TObject);
begin
  if Connected then
    Close;
end;

procedure TIntelligenceConnection.SetApiKeyName(const AValue: string);
begin
  if AValue = FApiKeyName then
    Exit;
  Close;
  FApiKeyName := AValue;
end;

function TIntelligenceConnection.GetConnected: Boolean;
begin
  Result := Assigned(FLLM);
end;

procedure TIntelligenceConnection.SetConnected(AValue: Boolean);
begin
  if csLoading in ComponentState then
  begin
    FStreamedConnected := AValue;
    Exit;
  end;
  if AValue = Connected then
    Exit;
  if AValue then
  begin
    if csDesigning in ComponentState then
      raise EIntelligenceError.Create('Cannot open a connection at design time');
    Open;
  end
  else
    Close;
end;

procedure TIntelligenceConnection.Loaded;
begin
  inherited;
  // Streamed Connected=True only takes effect at runtime
  if FStreamedConnected and not (csDesigning in ComponentState) then
    Open;
end;

function TIntelligenceConnection.RequireProviderInfo: TIntelligenceProviderInfo;
begin
  if FProvider.Trim.IsEmpty then
    raise EIntelligenceError.Create(
      'Provider is not set. Available providers: ' +
      string.Join(', ', TIntelligenceProviders.ProviderNames));
  if not TIntelligenceProviders.TryGetProvider(FProvider, Result) then
    raise EIntelligenceError.CreateFmt(
      'Unknown provider "%s". Available providers: %s',
      [FProvider, string.Join(', ', TIntelligenceProviders.ProviderNames)]);
end;

function TIntelligenceConnection.ResolveApiKey(const AInfo: TIntelligenceProviderInfo): string;
var
  LKeyName: string;
begin
  if not FApiKeyName.Trim.IsEmpty then
    LKeyName := FApiKeyName
  else
    LKeyName := AInfo.ApiKeyName;
  if LKeyName.IsEmpty then
    Exit(''); // provider needs no key (e.g. Ollama)

  Result := TApiKeyStore.GetInstance.LoadApiKey(LKeyName);
  // Let the application supply or override the key at runtime (env var,
  // vault, prompt). Nothing is persisted - the value lives only in memory.
  if Assigned(FOnResolveApiKey) then
    FOnResolveApiKey(Self, LKeyName, Result);
  if Result.IsEmpty then
    raise EIntelligenceError.CreateFmt(
      'API key "%s" for provider %s is not configured. ' +
      'Add it to the encrypted key store via the API Keys settings dialog.',
      [LKeyName, AInfo.Name]);
end;

function TIntelligenceConnection.BuildResolvedParams(const AInfo: TIntelligenceProviderInfo): TStringList;
var
  LDef: TIntelligenceParamDef;
  LValue: string;
begin
  Result := TStringList.Create;
  try
    Result.Assign(FParams);
    for LDef in AInfo.ParamDefs do
    begin
      LValue := Result.Values[LDef.Name];
      if LValue.IsEmpty and not LDef.StoreSettingName.IsEmpty then
        LValue := TApiKeyStore.GetInstance.LoadSetting(LDef.StoreSettingName);
      if LValue.IsEmpty then
        LValue := LDef.DefaultValue;
      if LValue.IsEmpty and LDef.Required then
        raise EIntelligenceError.CreateFmt(
          'Provider %s requires the "%s" parameter. Set it in Params%s.',
          [AInfo.Name, LDef.Name,
           string(IfThen(LDef.StoreSettingName <> '',
             ' or as the "' + LDef.StoreSettingName + '" setting in the key store', ''))]);
      Result.Values[LDef.Name] := LValue;
    end;
  except
    Result.Free;
    raise;
  end;
end;

// The provider's class with the settings of this connection. The caller owns it.
function TIntelligenceConnection.CreateLLM: TBaseLLM;
var
  LInfo: TIntelligenceProviderInfo;
  LKey: string;
  LResolved: TStringList;
begin
  LInfo := RequireProviderInfo;
  if not Assigned(LInfo.ChatFactory) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support chat. Chat providers: %s',
      [LInfo.Name, string.Join(', ', TIntelligenceProviders.ChatProviderNames)]);

  LKey := ResolveApiKey(LInfo);
  LResolved := BuildResolvedParams(LInfo);
  try
    Result := LInfo.ChatFactory(LKey, LResolved);
  finally
    LResolved.Free;
  end;
  Result.MaxRetries := FMaxRetries;
  Result.TimeLimit := FTimeLimit;
  Result.OnLog :=
    procedure(inLog: string)
    begin
      DoLog(inLog);
    end;
end;

procedure TIntelligenceConnection.Open;
var
  LLLM: TBaseLLM;
begin
  if Connected then
    Exit;
  LLLM := CreateLLM;
  try
    if Assigned(FOnBeforeConnect) then
      FOnBeforeConnect(Self);
    LLLM.MaxRetries := FMaxRetries; // the event may have changed them
    LLLM.TimeLimit := FTimeLimit;
  except
    LLLM.Free;
    raise;
  end;
  Inc(FGeneration);
  FLLM := LLLM;
  if Assigned(FOnAfterConnect) then
    FOnAfterConnect(Self);
end;

procedure TIntelligenceConnection.SetTimeLimit(AValue: Integer);
begin
  FTimeLimit := AValue;
  if Assigned(FLLM) then
    FLLM.TimeLimit := AValue;
end;

procedure TIntelligenceConnection.SetPrices(AValue: TStrings);
begin
  FPrices.Assign(AValue);
end;

function TIntelligenceConnection.TryGetPrice(const AModel: string; out APrice: TTokenPrice): Boolean;

  // Not '-mini' or '-pro', which are other models at other prices
  function IsVersion(const AText: string): Boolean;
  var
    LChar: Char;
  begin
    Result := AText.StartsWith('-');
    for LChar in AText do
      Result := Result and CharInSet(LChar, ['0'..'9', '-']);
  end;

var
  I, LBest: Integer;
  LName: string;
begin
  APrice := Default(TTokenPrice);
  LBest := -1;
  for I := 0 to FPrices.Count - 1 do
  begin
    LName := FPrices.Names[I].Trim;
    if (LName <> '') and AModel.StartsWith(LName, True) and
       ((AModel.Length = LName.Length) or IsVersion(AModel.Substring(LName.Length))) and
       ((LBest < 0) or (LName.Length > FPrices.Names[LBest].Trim.Length)) then
      LBest := I;
  end;
  Result := (LBest >= 0) and TTokenPrice.TryParse(FPrices.ValueFromIndex[LBest], APrice);
  if (LBest >= 0) and not Result then
    DoLog('Prices: cannot read "' + FPrices[LBest] + '"');
end;

procedure TIntelligenceConnection.SetMaxRetries(AValue: Integer);
begin
  FMaxRetries := AValue;
  if Assigned(FLLM) then
    FLLM.MaxRetries := AValue;
end;

procedure TIntelligenceConnection.Close;
begin
  if not Connected then
    Exit;
  CheckClientsNotBusy;
  FreeAndNil(FLLM);
end;

function TIntelligenceConnection.GetLLM: TBaseLLM;
begin
  if not Connected then
    Open;
  Result := FLLM;
end;

procedure TIntelligenceConnection.DoLog(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(Self, AMessage);
end;

class procedure TIntelligenceConnection.GetProviderNames(AList: TStrings);
var
  LName: string;
begin
  AList.BeginUpdate;
  try
    AList.Clear;
    for LName in TIntelligenceProviders.ProviderNames do
      AList.Add(LName);
  finally
    AList.EndUpdate;
  end;
end;

function TIntelligenceConnection.DefaultModel: string;
begin
  Result := RequireProviderInfo.DefaultModel;
end;

function TIntelligenceConnection.Capabilities: TIntelligenceCapabilities;
begin
  Result := RequireProviderInfo.Capabilities;
end;

procedure TIntelligenceConnection.CheckNotDesigning(const AMethod: string);
begin
  if csDesigning in ComponentState then
    raise EIntelligenceError.CreateFmt('%s performs a network request and is not available at design time', [AMethod]);
end;

procedure TIntelligenceConnection.ListModels;
var
  LLLM: IResultHolder;
  LNames: TArray<string>;
begin
  CheckNotDesigning('ListModels');
  CancelListModels;
  // One of its own, as the other may be busy with a chat
  LLLM := TResultHolder.Create;
  LLLM.Put(CreateLLM);
  if not Assigned(FModelLister) then
    FModelLister := TIntelligenceComponent.Create(nil);
  FModelLister.RunRequest(
    procedure
    var
      LModel: uLLM.TBaseModelInfo;
    begin
      for LModel in TBaseLLM(LLLM.Get).ModelInfo do
        LNames := LNames + [LModel.modelName];
    end,
    procedure(AError: Exception)
    begin
      if AError is EIntelligenceCancelled then
      begin
        if Assigned(FOnModelsCancelled) then
          FOnModelsCancelled(Self);
      end
      else if not Assigned(AError) then
      begin
        if Assigned(FOnModels) then
          FOnModels(Self, LNames);
      end
      else if Assigned(FOnModelsError) then
        FOnModelsError(Self, AError)
      else
        raise EIntelligenceError.Create(AError.Message); // a copy: this one is freed
    end);
end;

procedure TIntelligenceConnection.CancelListModels;
begin
  if Assigned(FModelLister) then
    FModelLister.CancelRequests;
end;

procedure TIntelligenceConnection.GetModels(AList: TStrings);
var
  LModel: uLLM.TBaseModelInfo;
begin
  CheckNotDesigning('GetModels');
  AList.BeginUpdate;
  try
    AList.Clear;
    for LModel in LLM.ModelInfo do
      AList.Add(LModel.modelName);
  finally
    AList.EndUpdate;
  end;
end;

function TIntelligenceConnection.CreateEmbeddingService: TEmbeddingService;
var
  LInfo: TIntelligenceProviderInfo;
  LKey: string;
  LResolved: TStringList;
begin
  LInfo := RequireProviderInfo;
  if not Assigned(LInfo.EmbeddingFactory) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support embeddings. Providers with embeddings: %s',
      [LInfo.Name, string.Join(', ', TIntelligenceProviders.EmbeddingProviderNames)]);
  LKey := ResolveApiKey(LInfo);
  LResolved := BuildResolvedParams(LInfo);
  try
    Result := LInfo.EmbeddingFactory(LKey, LResolved);
    ApplyRequestSettings(Result);
    if Result.Model.IsEmpty then
      Result.Model := LInfo.DefaultEmbeddingModel;
  finally
    LResolved.Free;
  end;
end;

procedure TIntelligenceConnection.ApplyRequestSettings(AService: TAIService);
begin
  AService.MaxRetries := FMaxRetries;
  AService.TimeLimit := FTimeLimit;
  AService.OnLog :=
    procedure(inLog: string)
    begin
      DoLog(inLog);
    end;
end;

function TIntelligenceConnection.CreateImageGenerator: TBaseImageGeneration;
var
  LInfo: TIntelligenceProviderInfo;
  LKey: string;
  LResolved: TStringList;
begin
  LInfo := RequireProviderInfo;
  if not Assigned(LInfo.ImageFactory) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support image generation. Providers with image generation: %s',
      [LInfo.Name, string.Join(', ', TIntelligenceProviders.ImageProviderNames)]);
  LKey := ResolveApiKey(LInfo);
  LResolved := BuildResolvedParams(LInfo);
  try
    Result := LInfo.ImageFactory(LKey, LResolved);
    ApplyRequestSettings(Result);
  finally
    LResolved.Free;
  end;
end;

function TIntelligenceConnection.DefaultImageModel: string;
begin
  Result := RequireProviderInfo.DefaultImageModel;
end;

function TIntelligenceConnection.CreateTextToSpeech: TBaseTextToSpeech;
var
  LInfo: TIntelligenceProviderInfo;
  LKey: string;
  LResolved: TStringList;
begin
  LInfo := RequireProviderInfo;
  if not Assigned(LInfo.TTSFactory) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support text to speech. Providers with text to speech: %s',
      [LInfo.Name, string.Join(', ', TIntelligenceProviders.TextToSpeechProviderNames)]);
  LKey := ResolveApiKey(LInfo);
  LResolved := BuildResolvedParams(LInfo);
  try
    Result := LInfo.TTSFactory(LKey, LResolved);
    ApplyRequestSettings(Result);
  finally
    LResolved.Free;
  end;
end;

function TIntelligenceConnection.CreateSpeechToText: TBaseSpeechToText;
var
  LInfo: TIntelligenceProviderInfo;
  LKey: string;
  LResolved: TStringList;
begin
  LInfo := RequireProviderInfo;
  if not Assigned(LInfo.STTFactory) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support speech to text. Providers with speech to text: %s',
      [LInfo.Name, string.Join(', ', TIntelligenceProviders.SpeechToTextProviderNames)]);
  LKey := ResolveApiKey(LInfo);
  LResolved := BuildResolvedParams(LInfo);
  try
    Result := LInfo.STTFactory(LKey, LResolved);
    ApplyRequestSettings(Result);
  finally
    LResolved.Free;
  end;
end;

function TIntelligenceConnection.DefaultVoice: string;
begin
  Result := RequireProviderInfo.DefaultVoice;
end;

function TIntelligenceConnection.DefaultTranscribeModel: string;
begin
  Result := RequireProviderInfo.DefaultTranscribeModel;
end;

end.
