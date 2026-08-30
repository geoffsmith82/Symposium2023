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
  Intelligence.Types,
  Intelligence.Providers,
  uLLM,
  uEmbeddings,
  uImageGeneration;

type
  TIntelligenceConnection = class;

  // Decouples queued event closures from component lifetime: the destructor
  // detaches, after which any still-queued closure no-ops.
  IIntelligenceRequestContext = interface
    ['{7E1B7C51-27D5-4A56-9A31-B54F1B7A2C10}']
    function IsAttached: Boolean;
    procedure Detach;
  end;

  TIntelligenceComponent = class(TComponent)
  private
    FConnection: TIntelligenceConnection;
    FAsynchronous: Boolean;
    FBusy: Boolean;
    FOnError: TIntelligenceErrorEvent;
    FOnBusyChanged: TNotifyEvent;
    FActiveContexts: TList<IIntelligenceRequestContext>;
    FCurrentTask: ITask;
    procedure SetConnection(AValue: TIntelligenceConnection);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    function RequireConnection: TIntelligenceConnection;
    function RequireLLM: TBaseLLM;
    procedure SetBusy(AValue: Boolean);
    procedure HandleError(AException: Exception); virtual;
    // Runs AWork on a background task (Asynchronous) or inline (sync).
    // AWork must only touch state copied before the call. ADone is delivered
    // on the main thread (async) / calling thread (sync) with nil on success
    // or the exception; Busy is cleared before ADone fires.
    procedure RunRequest(const AWork: TProc; const ADone: TProc<Exception>);
    // Delivers AProc to the main thread when asynchronous, inline when not.
    // Safe to call from the worker (e.g. per streaming chunk).
    procedure Deliver(const AProc: TProc);
    property Connection: TIntelligenceConnection read FConnection write SetConnection;
    property Asynchronous: Boolean read FAsynchronous write FAsynchronous default True;
    property OnError: TIntelligenceErrorEvent read FOnError write FOnError;
    property OnBusyChanged: TNotifyEvent read FOnBusyChanged write FOnBusyChanged;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property Busy: Boolean read FBusy;
  end;

  TIntelligenceConnection = class(TComponent)
  private
    FProvider: string;
    FParams: TStrings;
    FApiKeyName: string;
    FLLM: TBaseLLM;
    FStreamedConnected: Boolean;
    FClients: TList<TIntelligenceComponent>;
    FGeneration: Integer;
    FOnBeforeConnect: TNotifyEvent;
    FOnAfterConnect: TNotifyEvent;
    FOnLog: TIntelligenceLogEvent;
    procedure SetProvider(const AValue: string);
    procedure SetParams(AValue: TStrings);
    procedure SetApiKeyName(const AValue: string);
    function GetConnected: Boolean;
    procedure SetConnected(AValue: Boolean);
    function GetLLM: TBaseLLM;
    procedure ParamsChanged(Sender: TObject);
    function RequireProviderInfo: TIntelligenceProviderInfo;
    function ResolveApiKey(const AInfo: TIntelligenceProviderInfo): string;
    function BuildResolvedParams(const AInfo: TIntelligenceProviderInfo): TStringList;
    procedure CheckClientsNotBusy;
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
    procedure GetModels(AList: TStrings);
    // Constructs an embedding service for the current provider; caller owns
    // it. Raises (naming the capable providers) when unsupported.
    function CreateEmbeddingService: TEmbeddingService;
    // Constructs an image generator for the current provider; caller owns
    // it. Raises (naming the capable providers) when unsupported.
    function CreateImageGenerator: TBaseImageGeneration;
    function DefaultImageModel: string;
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
    property Connected: Boolean read GetConnected write SetConnected default False;
    property OnBeforeConnect: TNotifyEvent read FOnBeforeConnect write FOnBeforeConnect;
    property OnAfterConnect: TNotifyEvent read FOnAfterConnect write FOnAfterConnect;
    property OnLog: TIntelligenceLogEvent read FOnLog write FOnLog;
  end;

implementation

uses
  System.StrUtils,
  ApiKeyStore;

type
  TIntelligenceRequestContext = class(TInterfacedObject, IIntelligenceRequestContext)
  private
    FAttached: Boolean;
  public
    constructor Create;
    function IsAttached: Boolean;
    procedure Detach;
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

{ TIntelligenceComponent }

constructor TIntelligenceComponent.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAsynchronous := True;
  FActiveContexts := TList<IIntelligenceRequestContext>.Create;
end;

destructor TIntelligenceComponent.Destroy;
var
  LContext: IIntelligenceRequestContext;
begin
  // Detach queued closures, then wait out any in-flight worker so nothing
  // touches a freed component.
  if Assigned(FActiveContexts) then
    for LContext in FActiveContexts do
      LContext.Detach;
  if Assigned(FCurrentTask) then
  try
    FCurrentTask.Wait;
  except
    // the worker's exception was already routed via ADone; ignore here
  end;
  Connection := nil; // unregisters the client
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

procedure TIntelligenceComponent.SetBusy(AValue: Boolean);
begin
  if FBusy = AValue then
    Exit;
  FBusy := AValue;
  if Assigned(FOnBusyChanged) then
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

procedure TIntelligenceComponent.Deliver(const AProc: TProc);
var
  LContext: IIntelligenceRequestContext;
begin
  if not FAsynchronous then
  begin
    AProc();
    Exit;
  end;
  // Capture the newest context so a destroyed component silences the closure
  if FActiveContexts.Count > 0 then
    LContext := FActiveContexts.Last
  else
    LContext := TIntelligenceRequestContext.Create;
  TThread.Queue(nil,
    procedure
    begin
      if LContext.IsAttached then
        AProc();
    end);
end;

procedure TIntelligenceComponent.RunRequest(const AWork: TProc; const ADone: TProc<Exception>);
var
  LContext: IIntelligenceRequestContext;
begin
  if FBusy then
    raise EIntelligenceBusy.CreateFmt('%s is busy with a previous request', [Name]);

  if not FAsynchronous then
  begin
    SetBusy(True);
    try
      try
        AWork();
        SetBusy(False);
        ADone(nil);
      except
        on E: Exception do
        begin
          SetBusy(False);
          ADone(E);
        end;
      end;
    finally
      FBusy := False;
    end;
    Exit;
  end;

  SetBusy(True);
  LContext := TIntelligenceRequestContext.Create;
  FActiveContexts.Add(LContext);
  FCurrentTask := TTask.Run(
    procedure
    var
      LError: Exception;
    begin
      LError := nil;
      try
        AWork();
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
              SetBusy(False);
              FActiveContexts.Remove(LContext);
              ADone(LError);
            end;
          finally
            LError.Free;
          end;
        end);
    end);
end;

{ TIntelligenceConnection }

constructor TIntelligenceConnection.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FParams := TStringList.Create;
  TStringList(FParams).OnChange := ParamsChanged;
  FClients := TList<TIntelligenceComponent>.Create;
end;

destructor TIntelligenceConnection.Destroy;
var
  LClient: TIntelligenceComponent;
begin
  for LClient in FClients.ToArray do
    if LClient.Connection = Self then
      LClient.Connection := nil;
  FreeAndNil(FLLM);
  FreeAndNil(FClients);
  FreeAndNil(FParams);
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

procedure TIntelligenceConnection.Open;
var
  LInfo: TIntelligenceProviderInfo;
  LKey: string;
  LResolved: TStringList;
begin
  if Connected then
    Exit;
  LInfo := RequireProviderInfo;
  if not Assigned(LInfo.ChatFactory) then
    raise EIntelligenceError.CreateFmt(
      'Provider "%s" does not support chat. Chat providers: %s',
      [LInfo.Name, string.Join(', ', TIntelligenceProviders.ChatProviderNames)]);

  LKey := ResolveApiKey(LInfo);
  LResolved := BuildResolvedParams(LInfo);
  try
    if Assigned(FOnBeforeConnect) then
      FOnBeforeConnect(Self);
    Inc(FGeneration);
    FLLM := LInfo.ChatFactory(LKey, LResolved);
    FLLM.OnLog :=
      procedure(inLog: string)
      begin
        DoLog(inLog);
      end;
    if Assigned(FOnAfterConnect) then
      FOnAfterConnect(Self);
  finally
    LResolved.Free;
  end;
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

procedure TIntelligenceConnection.GetModels(AList: TStrings);
var
  LModel: uLLM.TBaseModelInfo;
begin
  if csDesigning in ComponentState then
    raise EIntelligenceError.Create('GetModels performs a network request and is not available at design time');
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
    if Result.Model.IsEmpty then
      Result.Model := LInfo.DefaultEmbeddingModel;
  finally
    LResolved.Free;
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
  finally
    LResolved.Free;
  end;
end;

function TIntelligenceConnection.DefaultImageModel: string;
begin
  Result := RequireProviderInfo.DefaultImageModel;
end;

end.
