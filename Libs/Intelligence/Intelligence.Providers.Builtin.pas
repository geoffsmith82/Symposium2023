unit Intelligence.Providers.Builtin;

// Registers every shipped provider with the Intelligence registry. This is
// the single table to update when a provider is added: name, ApiKeyStore key
// name, defaults, parameters and construction. Apps that want a lean binary
// (or tests that want only mocks) can use Intelligence.Providers without
// this unit.

interface

procedure RegisterBuiltInProviders;

implementation

uses
  System.SysUtils,
  System.Classes,
  Intelligence.Types,
  Intelligence.Providers,
  uLLM,
  uLLM.OpenAI,
  uLLM.OpenAI.Responses,
  uLLM.Anthropic,
  uLLM.Bedrock,
  uLLM.Google.Gemini,
  uLLM.Azure,
  uLLM.Azure.Responses,
  uLLM.Groq,
  uLLM.X.Ai,
  uLLM.X.Ai.Responses,
  uLLM.OpenRouter,
  uLLM.DeepSeek,
  uLLM.HuggingFace,
  uLLM.Mistral,
  uLLM.Ollama,
  uEmbeddings,
  uEmbeddings.OpenAI,
  uEmbeddings.Microsoft.OpenAI,
  uEmbeddings.Ollama,
  uImageGeneration,
  uImageGeneration.OpenAI,
  uImageGeneration.XAI,
  uImageGeneration.Replicate,
  uImageGeneration.Recraft,
  uTTS,
  uTTS.OpenAI,
  uTTS.ElevenLabs,
  uTTS.Microsoft.Cognitive,
  uSTT,
  uSTT.OpenAI.Whisper.Online,
  uSTT.Microsoft;

var
  GRegistered: Boolean = False;

const
  CHAT_CAPS = [icChat, icStreaming, icFunctions];

procedure RegisterKeyOnlyProvider(const AName, AApiKeyName, ADefaultModel: string;
  ACapabilities: TIntelligenceCapabilities; const AChatClass: TIntelligenceChatFactory);
var
  LInfo: TIntelligenceProviderInfo;
begin
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := AName;
  LInfo.ApiKeyName := AApiKeyName;
  LInfo.DefaultModel := ADefaultModel;
  LInfo.Capabilities := ACapabilities;
  LInfo.ChatFactory := AChatClass;
  TIntelligenceProviders.RegisterProvider(LInfo);
end;

procedure RegisterBuiltInProviders;
var
  LInfo: TIntelligenceProviderInfo;
begin
  if GRegistered then
    Exit;
  GRegistered := True;

  // --- OpenAI (chat + embeddings) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'OpenAI';
  LInfo.ApiKeyName := 'chatgpt_apikey';
  LInfo.DefaultModel := DEFAULT_MODEL_OPENAI;
  LInfo.DefaultEmbeddingModel := DEFAULT_EMBEDDING_MODEL_OPENAI;
  LInfo.DefaultImageModel := 'gpt-image-2.6-flare';
  LInfo.DefaultVoice := 'marin';
  LInfo.DefaultTranscribeModel := 'gpt-transcribe';
  LInfo.Capabilities := CHAT_CAPS + [icStructuredOutput, icVision, icDocuments, icEmbeddings,
    icImageGeneration, icTextToSpeech, icSpeechToText, icLiveSpeechToText];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TOpenAI.Create(AApiKey);
    end;
  LInfo.EmbeddingFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TEmbeddingService
    begin
      Result := TEmbeddingsOpenAI.Create(AApiKey);
    end;
  LInfo.ImageFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration
    begin
      Result := TImageGenerationOpenAI.Create(AApiKey);
    end;
  LInfo.TTSFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
    begin
      Result := TOpenAITextToSpeech.Create(AApiKey);
    end;
  LInfo.STTFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseSpeechToText
    begin
      Result := TOpenAiWhisperOnline.Create(AApiKey, '', '');
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- ElevenLabs (text to speech only) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'ElevenLabs';
  LInfo.ApiKeyName := 'ElevenLabsAPIKey';
  LInfo.Capabilities := [icTextToSpeech];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Model', '', DEFAULT_TTS_MODEL_ELEVENLABS, False)
  ];
  LInfo.TTSFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
    var
      LService: TElevenLabsService;
    begin
      LService := TElevenLabsService.Create(AApiKey);
      LService.Model := AResolvedParams.Values['Model'];
      Result := LService;
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- Live speech to text only. Intelligence.LiveSpeechToText has the classes
  // behind these, as they need the microphone and the speakers ---
  RegisterKeyOnlyProvider('Deepgram', 'deepgram_key', '', [icLiveSpeechToText], nil);
  RegisterKeyOnlyProvider('AssemblyAI', 'assemblyai_key', '', [icLiveSpeechToText], nil);
  RegisterKeyOnlyProvider('RevAI', 'revai_key', '', [icLiveSpeechToText], nil);

  // --- Microsoft Cognitive Speech (TTS + STT; Region selects the endpoint) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'MicrosoftSpeech';
  LInfo.ApiKeyName := 'ms_cognative_service_resource_key';
  LInfo.Capabilities := [icTextToSpeech, icSpeechToText];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Region', 'MSSpeechRegion', 'australiaeast', False)
  ];
  LInfo.TTSFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseTextToSpeech
    begin
      Result := TMicrosoftCognitiveService.Create(AApiKey,
        AResolvedParams.Values['Region'] + '.tts.speech.microsoft.com');
    end;
  LInfo.STTFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseSpeechToText
    begin
      Result := TMicrosoftSpeechToText.Create(AApiKey, '',
        AResolvedParams.Values['Region'] + '.stt.speech.microsoft.com');
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- OpenAI Responses API (same key; supports server-side conversation
  // state - enable via TIntelligenceChat.ServerSideHistory so only new
  // messages are transmitted per turn). SSE streaming (single-chunk
  // fallback while functions are registered) ---
  RegisterKeyOnlyProvider('OpenAIResponses', 'chatgpt_apikey', DEFAULT_MODEL_OPENAI,
    [icChat, icStreaming, icFunctions, icStructuredOutput, icVision, icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TOpenAIResponses.Create(AApiKey);
    end);

  // --- Anthropic ---
  RegisterKeyOnlyProvider('Anthropic', 'Claude_APIKey', DEFAULT_MODEL_ANTHROPIC,
    CHAT_CAPS + [icStructuredOutput, icVision, icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TAnthropic.Create(AApiKey);
    end);

  // --- Gemini ---
  RegisterKeyOnlyProvider('Gemini', 'google_AI_APIKey', DEFAULT_MODEL_GEMINI,
    CHAT_CAPS + [icStructuredOutput, icVision, icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TGemini.Create(AApiKey);
    end);

  // --- Azure OpenAI (chat + embeddings; needs Endpoint + DeploymentId) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Azure';
  LInfo.ApiKeyName := 'AzureAPIKey';
  LInfo.DefaultModel := DEFAULT_MODEL_AZURE;
  LInfo.Capabilities := CHAT_CAPS + [icStructuredOutput, icVision, icEmbeddings];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Endpoint', 'AzureOpenAIEndpoint', '', True),
    TIntelligenceParamDef.Create('DeploymentId', '', DEFAULT_MODEL_AZURE, False),
    // For voice chat: the deployment that writes down what the user says
    TIntelligenceParamDef.Create('TranscriptionDeployment', '', '', False)
  ];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TMicrosoftOpenAI.Create(AApiKey,
        AResolvedParams.Values['Endpoint'], AResolvedParams.Values['DeploymentId']);
    end;
  LInfo.EmbeddingFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TEmbeddingService
    begin
      Result := TEmbeddingMicrosoftOpenAI.Create(AApiKey, AResolvedParams.Values['Endpoint']);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- Azure OpenAI through the Responses API (server-side history, PDF
  // files, and function calling on GPT-6) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'AzureResponses';
  LInfo.ApiKeyName := 'AzureAPIKey';
  LInfo.DefaultModel := DEFAULT_MODEL_AZURE;
  LInfo.Capabilities := CHAT_CAPS + [icStructuredOutput, icVision, icDocuments];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Endpoint', 'AzureOpenAIEndpoint', '', True),
    TIntelligenceParamDef.Create('DeploymentId', '', DEFAULT_MODEL_AZURE, False)
  ];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TAzureResponses.Create(AApiKey,
        AResolvedParams.Values['Endpoint'], AResolvedParams.Values['DeploymentId']);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- Amazon Bedrock. Takes a Bedrock API key, not the access key of an AWS
  // user. A model is an inference profile, such as us.anthropic.claude-haiku-5-5,
  // or a model that works without one ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Bedrock';
  LInfo.ApiKeyName := 'Bedrock_APIKey';
  LInfo.DefaultModel := DEFAULT_MODEL_BEDROCK;
  LInfo.Capabilities := CHAT_CAPS + [icStructuredOutput, icVision, icDocuments];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Region', 'AWSRegion', DEFAULT_BEDROCK_REGION, False)
  ];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TBedrock.Create(AApiKey, AResolvedParams.Values['Region']);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- Groq ---
  RegisterKeyOnlyProvider('Groq', 'groq_apikey', DEFAULT_MODEL_GROQ,
    CHAT_CAPS + [icStructuredOutput],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TGroqLLM.Create(AApiKey);
    end);

  // --- xAI (chat + image generation) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'XAI';
  LInfo.ApiKeyName := 'X_AI';
  LInfo.DefaultModel := DEFAULT_MODEL_XAI;
  LInfo.DefaultImageModel := 'grok-imagine-image-2.0';
  LInfo.Capabilities := CHAT_CAPS + [icStructuredOutput, icVision, icImageGeneration];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TXGrokAI.Create(AApiKey);
    end;
  LInfo.ImageFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration
    begin
      Result := TImageGenerationXAI.Create(AApiKey);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- xAI through the Responses API (server-side history and PDF files) ---
  RegisterKeyOnlyProvider('XAIResponses', 'X_AI', DEFAULT_MODEL_XAI,
    CHAT_CAPS + [icStructuredOutput, icVision, icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TXAIResponses.Create(AApiKey);
    end);

  // --- Replicate (image generation only; Model must name a model from the
  // Replicate catalog - there is no stable default) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Replicate';
  LInfo.ApiKeyName := 'Replicate_APIKey';
  LInfo.Capabilities := [icImageGeneration];
  LInfo.ImageFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration
    begin
      Result := TImageGenerationReplicate.Create(AApiKey);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- Recraft (image generation only; raster models return PNG, *_vector
  // models return SVG. Style is an optional Recraft style name such as
  // 'realistic_image' or 'digital_illustration'; empty = model default) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Recraft';
  LInfo.ApiKeyName := 'Recraft_APIKey';
  LInfo.DefaultImageModel := 'recraftv4_1';
  LInfo.Capabilities := [icImageGeneration];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Style', 'RecraftStyle', '', False)
  ];
  LInfo.ImageFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseImageGeneration
    var
      LGen: TImageGenerationRecraft;
    begin
      LGen := TImageGenerationRecraft.Create(AApiKey);
      LGen.Style := AResolvedParams.Values['Style'];
      Result := LGen;
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);

  // --- OpenRouter ---
  RegisterKeyOnlyProvider('OpenRouter', 'OpenRouter_APIKey', DEFAULT_MODEL_OPENROUTER,
    CHAT_CAPS + [icStructuredOutput, icVision, icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TOpenRouter.Create(AApiKey);
    end);

  // --- DeepSeek ---
  RegisterKeyOnlyProvider('DeepSeek', 'Deepseek_Key', DEFAULT_MODEL_DEEPSEEK,
    CHAT_CAPS + [icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TDeepSeek.Create(AApiKey);
    end);

  // --- HuggingFace ---
  RegisterKeyOnlyProvider('HuggingFace', 'HuggingFace_APIKey', DEFAULT_MODEL_HUGGINGFACE,
    CHAT_CAPS,
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := THuggingFaceLLM.Create(AApiKey);
    end);

  // --- Mistral ---
  RegisterKeyOnlyProvider('Mistral', 'Mistral_APIKey', DEFAULT_MODEL_MISTRAL,
    CHAT_CAPS + [icStructuredOutput, icVision, icDocuments],
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TMistral.Create(AApiKey);
    end);

  // --- Ollama (local; no API key; chat + embeddings) ---
  LInfo := Default(TIntelligenceProviderInfo);
  LInfo.Name := 'Ollama';
  LInfo.ApiKeyName := ''; // no key required
  LInfo.DefaultModel := DEFAULT_MODEL_OLLAMA;
  LInfo.DefaultEmbeddingModel := uEmbeddings.Ollama.DEFAULT_EMBEDDING_MODEL_OLLAMA;
  LInfo.Capabilities := CHAT_CAPS + [icEmbeddings];
  LInfo.ParamDefs := [
    TIntelligenceParamDef.Create('Endpoint', 'OllamaEndpoint', DEFAULT_OLLAMA_ENDPOINT, False)
  ];
  LInfo.ChatFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TBaseLLM
    begin
      Result := TOllama.Create(AResolvedParams.Values['Endpoint']);
    end;
  LInfo.EmbeddingFactory :=
    function(const AApiKey: string; AResolvedParams: TStrings): TEmbeddingService
    begin
      Result := TEmbeddingsOllama.Create(AResolvedParams.Values['Endpoint']);
    end;
  TIntelligenceProviders.RegisterProvider(LInfo);
end;

initialization
  RegisterBuiltInProviders;

end.
