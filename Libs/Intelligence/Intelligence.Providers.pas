unit Intelligence.Providers;

// Provider registry for the Intelligence component layer: maps a provider
// name (like TFDConnection.DriverName) to factories that construct the
// underlying LLM / embedding service. This unit has NO dependencies on the
// individual provider units - Intelligence.Providers.Builtin registers the
// shipped providers; tests can register mocks.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Generics.Defaults,
  Intelligence.Types,
  uLLM,
  uEmbeddings,
  uImageGeneration,
  uTTS,
  uSTT;

type
  // AApiKey is already resolved (empty when the provider needs no key);
  // AResolvedParams holds Params merged with store settings and defaults.
  TIntelligenceChatFactory = reference to function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM;
  TIntelligenceEmbeddingFactory = reference to function(const AApiKey: string; AResolvedParams: TStrings): TEmbeddingService;
  TIntelligenceImageFactory = reference to function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration;
  TIntelligenceTTSFactory = reference to function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech;
  TIntelligenceSTTFactory = reference to function(const AApiKey: string; AResolvedParams: TStrings): TBaseSpeechToText;

  // Declarative parameter: Params value -> ApiKeyStore setting -> default.
  TIntelligenceParamDef = record
    Name: string;             // e.g. 'Endpoint'
    StoreSettingName: string; // e.g. 'AzureOpenAIEndpoint'; '' = none
    DefaultValue: string;     // '' = none
    Required: Boolean;
    class function Create(const AName, AStoreSettingName, ADefaultValue: string; ARequired: Boolean): TIntelligenceParamDef; static;
  end;

  TIntelligenceProviderInfo = record
    Name: string;               // registry key / display name, e.g. 'OpenAI'
    ApiKeyName: string;         // default TApiKeyStore key name; '' = no key needed
    DefaultModel: string;
    DefaultEmbeddingModel: string;
    DefaultImageModel: string;
    DefaultVoice: string;             // TTS
    DefaultTranscribeModel: string;   // STT
    Capabilities: TIntelligenceCapabilities;
    ParamDefs: TArray<TIntelligenceParamDef>;
    ChatFactory: TIntelligenceChatFactory;           // nil = no chat support
    EmbeddingFactory: TIntelligenceEmbeddingFactory; // nil = no embeddings support
    ImageFactory: TIntelligenceImageFactory;         // nil = no image generation
    TTSFactory: TIntelligenceTTSFactory;             // nil = no text to speech
    STTFactory: TIntelligenceSTTFactory;             // nil = no speech to text
  end;

  TIntelligenceProviders = class
  private
    class var FProviders: TDictionary<string, TIntelligenceProviderInfo>;
    class var FLock: TObject;
    class function Registry: TDictionary<string, TIntelligenceProviderInfo>;
    class function NamesWhere(AChat, AEmbedding, AImage, ATTS, ASTT: Boolean): TArray<string>;
    class destructor Destroy;
  public
    class procedure RegisterProvider(const AInfo: TIntelligenceProviderInfo);
    class procedure UnregisterProvider(const AName: string);
    class function IsRegistered(const AName: string): Boolean;
    class function TryGetProvider(const AName: string; out AInfo: TIntelligenceProviderInfo): Boolean;
    // Sorted, case-preserving provider names
    class function ProviderNames: TArray<string>;
    class function ChatProviderNames: TArray<string>;
    class function EmbeddingProviderNames: TArray<string>;
    class function ImageProviderNames: TArray<string>;
    class function TextToSpeechProviderNames: TArray<string>;
    class function SpeechToTextProviderNames: TArray<string>;
  end;

implementation

{ TIntelligenceParamDef }

class function TIntelligenceParamDef.Create(const AName, AStoreSettingName, ADefaultValue: string; ARequired: Boolean): TIntelligenceParamDef;
begin
  Result.Name := AName;
  Result.StoreSettingName := AStoreSettingName;
  Result.DefaultValue := ADefaultValue;
  Result.Required := ARequired;
end;

{ TIntelligenceProviders }

class function TIntelligenceProviders.Registry: TDictionary<string, TIntelligenceProviderInfo>;
begin
  if not Assigned(FLock) then
  begin
    var LNewLock := TObject.Create;
    if AtomicCmpExchange(Pointer(FLock), Pointer(LNewLock), nil) <> nil then
      LNewLock.Free;
  end;
  TMonitor.Enter(FLock);
  try
    if not Assigned(FProviders) then
      FProviders := TDictionary<string, TIntelligenceProviderInfo>.Create(
        TIStringComparer.Ordinal);
    Result := FProviders;
  finally
    TMonitor.Exit(FLock);
  end;
end;

class destructor TIntelligenceProviders.Destroy;
begin
  FreeAndNil(FProviders);
  FreeAndNil(FLock);
end;

class procedure TIntelligenceProviders.RegisterProvider(const AInfo: TIntelligenceProviderInfo);
var
  LRegistry: TDictionary<string, TIntelligenceProviderInfo>;
begin
  if AInfo.Name.Trim.IsEmpty then
    raise EIntelligenceError.Create('Provider name cannot be empty');
  LRegistry := Registry;
  TMonitor.Enter(FLock);
  try
    if LRegistry.ContainsKey(AInfo.Name) then
      raise EIntelligenceError.CreateFmt('Provider "%s" is already registered', [AInfo.Name]);
    LRegistry.Add(AInfo.Name, AInfo);
  finally
    TMonitor.Exit(FLock);
  end;
end;

class procedure TIntelligenceProviders.UnregisterProvider(const AName: string);
var
  LRegistry: TDictionary<string, TIntelligenceProviderInfo>;
begin
  LRegistry := Registry;
  TMonitor.Enter(FLock);
  try
    LRegistry.Remove(AName);
  finally
    TMonitor.Exit(FLock);
  end;
end;

class function TIntelligenceProviders.IsRegistered(const AName: string): Boolean;
var
  LInfo: TIntelligenceProviderInfo;
begin
  Result := TryGetProvider(AName, LInfo);
end;

class function TIntelligenceProviders.TryGetProvider(const AName: string; out AInfo: TIntelligenceProviderInfo): Boolean;
var
  LRegistry: TDictionary<string, TIntelligenceProviderInfo>;
begin
  LRegistry := Registry;
  TMonitor.Enter(FLock);
  try
    Result := LRegistry.TryGetValue(AName, AInfo);
  finally
    TMonitor.Exit(FLock);
  end;
end;

class function TIntelligenceProviders.NamesWhere(AChat, AEmbedding, AImage, ATTS, ASTT: Boolean): TArray<string>;
var
  LRegistry: TDictionary<string, TIntelligenceProviderInfo>;
  LList: TList<string>;
  LInfo: TIntelligenceProviderInfo;
begin
  LRegistry := Registry;
  LList := TList<string>.Create;
  try
    TMonitor.Enter(FLock);
    try
      for LInfo in LRegistry.Values do
      begin
        if AChat and not Assigned(LInfo.ChatFactory) then
          Continue;
        if AEmbedding and not Assigned(LInfo.EmbeddingFactory) then
          Continue;
        if AImage and not Assigned(LInfo.ImageFactory) then
          Continue;
        if ATTS and not Assigned(LInfo.TTSFactory) then
          Continue;
        if ASTT and not Assigned(LInfo.STTFactory) then
          Continue;
        LList.Add(LInfo.Name);
      end;
    finally
      TMonitor.Exit(FLock);
    end;
    LList.Sort(TIStringComparer.Ordinal);
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

class function TIntelligenceProviders.ProviderNames: TArray<string>;
begin
  Result := NamesWhere(False, False, False, False, False);
end;

class function TIntelligenceProviders.ChatProviderNames: TArray<string>;
begin
  Result := NamesWhere(True, False, False, False, False);
end;

class function TIntelligenceProviders.EmbeddingProviderNames: TArray<string>;
begin
  Result := NamesWhere(False, True, False, False, False);
end;

class function TIntelligenceProviders.ImageProviderNames: TArray<string>;
begin
  Result := NamesWhere(False, False, True, False, False);
end;

class function TIntelligenceProviders.TextToSpeechProviderNames: TArray<string>;
begin
  Result := NamesWhere(False, False, False, True, False);
end;

class function TIntelligenceProviders.SpeechToTextProviderNames: TArray<string>;
begin
  Result := NamesWhere(False, False, False, False, True);
end;

end.
