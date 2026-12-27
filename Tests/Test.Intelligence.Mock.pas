unit Test.Intelligence.Mock;

// Mock provider for offline Intelligence-component tests: a TBaseLLM that
// records what it was called with and returns canned/echoed content, plus a
// mock embedding service. Registered as providers 'Mock', 'Mock2',
// 'MockKeyRequired' and 'MockParamRequired' from this unit's initialization.

interface

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.Generics.Collections,
  Intelligence.Types,
  Intelligence.Providers,
  uLLM,
  uLLM.Functions,
  uEmbeddings,
  uImageGeneration,
  uDALLe2.DTO,
  uTTS,
  uSTT;

type
  TMockLLM = class(TBaseLLM)
  public
    // configure per test (fetch the instance via Connection.LLM as TMockLLM)
    CannedContent: string;  // '' = echo mode: 'ECHO:' + last user content
    ChunkCount: Integer;    // streaming pieces (default 3)
    FailWith: string;       // non-empty: ChatCompletion raises ELLMException
    DelayMS: Integer;
    // captured on each call
    LastSettings: TChatSettings;
    LastRoles: TArray<string>;
    LastContents: TArray<string>;
    LastDocuments: string; // 'name|type|text', one per line
    FunctionsCountAtCall: Integer;
    CallThreadID: TThreadID;
    CallCount: Integer;
    constructor Create;
    destructor Destroy; override;
    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; override;
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    function Completion(const AQuestion: string; const AModel: string): string; override;
    // Emulates server-side conversation state: honors
    // ChatConfig.PreviousResponseID (asserted via LastSettings) and returns
    // 'mock-resp-<n>' in Log_Id like TOpenAIResponses returns response ids.
    class function SupportsServerSideHistory: Boolean; override;
  protected
    function GetModelInfo: TObjectList<uLLM.TBaseModelInfo>; override;
  end;

  TMockEmbeddingService = class(TEmbeddingService)
  public
    LastTexts: TArray<string>;
    LastModel: string;
    constructor Create;
    function Embeddings(const Texts: TArray<string>): TEmbeddings; override;
  protected
    function GetModelInfo: TObjectList<uEmbeddings.TBaseModelInfo>; override;
  end;

  TMockTextToSpeech = class(TBaseTextToSpeech)
  protected
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    constructor Create;
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
  end;

  TMockSpeechToText = class(TBaseSpeechToText)
  public
    constructor Create;
    function SupportedFormats: TArray<string>; override;
    function TranscribeAudio(const FilePath, ModelName: string): string; override;
  end;

  TMockImageGen = class(TBaseImageGeneration)
  public
    constructor Create;
    function Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass; override;
  protected
    function GetModelInfo: TObjectList<TImageModelInfo>; override;
  end;

// The most recently constructed LLM, for test inspection (kept alive by the
// connection until it closes)
var
  LastMockLLM: TMockLLM;
  // Embedding services are created per call and freed immediately, so their
  // captures live at unit level
  MockEmbedLastTexts: TArray<string>;
  MockEmbedLastModel: string;
  MockEmbedDelayMS: Integer; // reset after concurrent-request tests
  // Image generators likewise
  MockImageLastPrompt: string;
  MockImageLastModel: string;
  MockImageLastN: Integer;
  MockImageLastSize: TDALLESize;
  // Speech services are likewise created per call
  MockTTSLastText: string;
  MockTTSLastVoice: string;
  MockSTTLastFile: string;
  MockSTTLastModel: string;

procedure RegisterMockProviders;

implementation

var
  GMockCaptureLock: TObject;

{ TMockLLM }

constructor TMockLLM.Create;
begin
  inherited Create('');
  FFunctions := TFunctionRegistry.Create;
  ChunkCount := 3;
  LastMockLLM := Self;
end;

destructor TMockLLM.Destroy;
begin
  if LastMockLLM = Self then
    LastMockLLM := nil;
  FreeAndNil(FFunctions);
  inherited;
end;

function TMockLLM.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LMsg: TChatMessage;
  LRoles, LContents: TArray<string>;
  LAttachment: TChatAttachment;
  LDocuments: string;
  LCall: Integer;
begin
  // Build capture data in locals first - concurrent requests may run this
  // on several worker threads at once; shared-field writes go under a lock
  LRoles := nil;
  LContents := nil;
  LDocuments := '';
  for LMsg in AMessages do
  begin
    LRoles := LRoles + [LMsg.Role];
    LContents := LContents + [LMsg.Content];
    if LMsg is TChatVisionMessage then
      for LAttachment in TChatVisionMessage(LMsg).Attachments do
        if LAttachment.Kind = cakDocument then
          LDocuments := LDocuments + LAttachment.FileName + '|' + LAttachment.mimeType + '|' +
            LAttachment.AsText + sLineBreak;
  end;
  TMonitor.Enter(Self);
  try
    Inc(CallCount);
    LCall := CallCount;
    CallThreadID := TThread.Current.ThreadID;
    FunctionsCountAtCall := Functions.Count;
    LastSettings := ChatConfig;
    LastRoles := LRoles;
    LastContents := LContents;
    LastDocuments := LDocuments.TrimRight;
  finally
    TMonitor.Exit(Self);
  end;

  if DelayMS > 0 then
    Sleep(DelayMS);
  if FailWith <> '' then
    raise ELLMException.Create(FailWith);

  Result := Default(TChatResponse);
  if CannedContent <> '' then
    Result.Content := CannedContent
  else if Length(LContents) > 0 then
    Result.Content := 'ECHO:' + LContents[High(LContents)]
  else
    Result.Content := 'ECHO:';
  Result.Role := 'assistant';
  Result.Model := ChatConfig.model;
  Result.Finish_Reason := 'stop';
  Result.Prompt_Tokens := 7;
  Result.Completion_Tokens := 5;
  Result.Total_Tokens := 12;
  Result.Log_Id := 'mock-resp-' + LCall.ToString;
end;

class function TMockLLM.SupportsServerSideHistory: Boolean;
begin
  Result := True;
end;

function TMockLLM.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LPieceLen, i: Integer;
  LContent: string;
begin
  Result := ChatCompletion(ChatConfig, AMessages);
  LContent := Result.Content;
  if Assigned(AOnChunk) then
  begin
    if ChunkCount < 1 then
      ChunkCount := 1;
    LPieceLen := (LContent.Length + ChunkCount - 1) div ChunkCount;
    if LPieceLen < 1 then
      LPieceLen := 1;
    i := 0;
    while i < LContent.Length do
    begin
      AOnChunk(LContent.Substring(i, LPieceLen), False);
      Inc(i, LPieceLen);
    end;
    AOnChunk('', True);
  end;
end;

function TMockLLM.Completion(const AQuestion, AModel: string): string;
begin
  Result := 'ECHO:' + AQuestion;
end;

function TMockLLM.GetModelInfo: TObjectList<uLLM.TBaseModelInfo>;
var
  LInfo: uLLM.TBaseModelInfo;
begin
  if FModelInfo.Count = 0 then
  begin
    LInfo := uLLM.TBaseModelInfo.Create;
    LInfo.modelName := 'mock-model';
    FModelInfo.Add(LInfo);
  end;
  Result := FModelInfo;
end;

{ TMockEmbeddingService }

constructor TMockEmbeddingService.Create;
begin
  inherited Create('');
end;

function TMockEmbeddingService.Embeddings(const Texts: TArray<string>): TEmbeddings;
var
  i: Integer;
begin
  if MockEmbedDelayMS > 0 then
    Sleep(MockEmbedDelayMS);
  LastTexts := Copy(Texts);
  LastModel := Model;
  // Unit-level captures can be written from concurrent workers
  TMonitor.Enter(GMockCaptureLock);
  try
    MockEmbedLastTexts := Copy(Texts);
    MockEmbedLastModel := Model;
  finally
    TMonitor.Exit(GMockCaptureLock);
  end;
  SetLength(Result, Length(Texts));
  for i := 0 to High(Texts) do
    Result[i] := [1.0 * (i + 1), 0.5];
end;

function TMockEmbeddingService.GetModelInfo: TObjectList<uEmbeddings.TBaseModelInfo>;
begin
  Result := FModelInfo;
end;

{ TMockTextToSpeech }

constructor TMockTextToSpeech.Create;
begin
  inherited Create('', '');
  FFormatExt := '.wav';
  FDefaultVoice := 'mock-voice';
end;

function TMockTextToSpeech.GetVoices: TObjectList<TVoiceInfo>;
var
  LVoice: TVoiceInfo;
begin
  if FVoicesInfo.Count = 0 then
  begin
    LVoice := TVoiceInfo.Create;
    LVoice.VoiceName := 'mock-voice';
    FVoicesInfo.Add(LVoice);
  end;
  Result := FVoicesInfo;
end;

function TMockTextToSpeech.TextToSpeech(text: string; VoiceName: string): TMemoryStream;
const
  // Smallest valid RIFF/WAVE header with no samples, so the bytes are at
  // least shaped like audio.
  WAV_HEADER: array[0..43] of Byte = (
    $52, $49, $46, $46, $24, $00, $00, $00, $57, $41, $56, $45,
    $66, $6D, $74, $20, $10, $00, $00, $00, $01, $00, $01, $00,
    $44, $AC, $00, $00, $88, $58, $01, $00, $02, $00, $10, $00,
    $64, $61, $74, $61, $00, $00, $00, $00);
begin
  TMonitor.Enter(GMockCaptureLock);
  try
    MockTTSLastText := text;
    MockTTSLastVoice := VoiceName;
  finally
    TMonitor.Exit(GMockCaptureLock);
  end;
  Result := TMemoryStream.Create;
  Result.WriteBuffer(WAV_HEADER, SizeOf(WAV_HEADER));
  Result.Position := 0;
end;

{ TMockSpeechToText }

constructor TMockSpeechToText.Create;
begin
  inherited Create('', '', '');
end;

function TMockSpeechToText.SupportedFormats: TArray<string>;
begin
  Result := ['wav', 'mp3'];
end;

function TMockSpeechToText.TranscribeAudio(const FilePath, ModelName: string): string;
begin
  TMonitor.Enter(GMockCaptureLock);
  try
    MockSTTLastFile := FilePath;
    MockSTTLastModel := ModelName;
  finally
    TMonitor.Exit(GMockCaptureLock);
  end;
  Result := 'TRANSCRIPT:' + TPath.GetFileName(FilePath);
end;

{ TMockImageGen }

constructor TMockImageGen.Create;
begin
  inherited Create('');
end;

function TMockImageGen.Generate(const prompt: string; n: Integer; size: TDALLESize; const modelVersion: string): TGeneratedImagesClass;
var
  LData: TArray<TDataClass>;
  i: Integer;
begin
  MockImageLastPrompt := prompt;
  MockImageLastModel := modelVersion;
  MockImageLastN := n;
  MockImageLastSize := size;
  Result := TGeneratedImagesClass.Create;
  SetLength(LData, n);
  for i := 0 to n - 1 do
  begin
    LData[i] := TDataClass.Create;
    LData[i].url := 'mock://image/' + (i + 1).ToString;
  end;
  Result.data := LData;
end;

function TMockImageGen.GetModelInfo: TObjectList<TImageModelInfo>;
begin
  Result := FModelInfo;
end;

var
  GRegistered: Boolean = False;

procedure RegisterMockProviders;
var
  LInfo: TIntelligenceProviderInfo;
begin
  if GRegistered then
    Exit;
  GRegistered := True;

  // Fully-featured mock (chat + embeddings, no key)
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Mock';
  LInfo.DefaultModel := 'mock-model';
  LInfo.DefaultEmbeddingModel := 'mock-embed';
  LInfo.DefaultImageModel := 'mock-image';
  LInfo.DefaultVoice := 'mock-voice';
  LInfo.DefaultTranscribeModel := 'mock-transcribe';
  LInfo.Capabilities := [icChat, icStreaming, icStructuredOutput, icFunctions,
    icEmbeddings, icImageGeneration, icTextToSpeech, icSpeechToText];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TMockLLM.Create;
    end;
  LInfo.EmbeddingFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TEmbeddingService
    begin
      Result := TMockEmbeddingService.Create;
    end;
  LInfo.ImageFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration
    begin
      Result := TMockImageGen.Create;
    end;
  LInfo.TTSFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
    begin
      Result := TMockTextToSpeech.Create;
    end;
  LInfo.STTFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseSpeechToText
    begin
      Result := TMockSpeechToText.Create;
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // Second mock for provider-switch tests (chat only)
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Mock2';
  LInfo.DefaultModel := 'mock2-model';
  LInfo.Capabilities := [icChat, icStreaming, icFunctions];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TMockLLM.Create;
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // Requires a key that will never exist - failure-path tests
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'MockKeyRequired';
  LInfo.ApiKeyName := '__intelligence_test_missing_key__';
  LInfo.Capabilities := [icChat];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TMockLLM.Create;
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // Requires a param with no store setting and no default
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'MockParamRequired';
  LInfo.Capabilities := [icChat];
  LInfo.ParamDefs := [TIntelligenceParamDef.Create('Endpoint', '', '', True)];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TMockLLM.Create;
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);
end;

initialization
  GMockCaptureLock := TObject.Create;
  RegisterMockProviders;

finalization
  FreeAndNil(GMockCaptureLock);

end.
