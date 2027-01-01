unit Intelligence.Types;

// Shared types for the Intelligence component layer: exceptions, capability
// flags and the classic 'of object' event types surfaced in the Object
// Inspector. Framework-neutral (no VCL/FMX).

interface

uses
  System.SysUtils,
  System.Classes,
  uLLM,
  uEmbeddings,
  uDALLe2.DTO;

type
  EIntelligenceError = class(Exception);
  EIntelligenceBusy = class(EIntelligenceError);
  // The program cancelled the request. A VCL or FMX program shows no message
  // for an EAbort that it does not handle.
  EIntelligenceCancelled = class(EAbort);

  TIntelligenceCapability = (
    icChat,
    icStreaming,
    icStructuredOutput,
    icFunctions,
    icVision,
    icEmbeddings,
    icImageGeneration,
    icTextToSpeech,
    icSpeechToText,
    icDocuments, // PDF files; every chat provider takes plain text files
    icLiveSpeechToText
  );
  TIntelligenceCapabilities = set of TIntelligenceCapability;

  // A voice offered by a text-to-speech provider. Copied out of the
  // provider's own objects so it stays valid after the service is freed.
  TIntelligenceVoice = record
    Name: string;
    Id: string;
    Gender: string;
  end;

  // Classic events - visible in the Object Inspector.
  // In asynchronous mode every event fires on the main thread; in synchronous
  // mode events fire on the calling thread.
  TIntelligenceLogEvent = procedure(Sender: TObject; const AMessage: string) of object;
  TIntelligenceErrorEvent = procedure(Sender: TObject; AException: Exception) of object;
  TIntelligenceChunkEvent = procedure(Sender: TObject; const AChunk: string; ADone: Boolean) of object;
  TIntelligenceResponseEvent = procedure(Sender: TObject; const AResponse: TChatResponse) of object;
  // AParsed is an instance of the schema class populated from the response;
  // it is freed by the component after the event returns.
  TIntelligenceStructuredEvent = procedure(Sender: TObject; const AResponse: TChatResponse; AParsed: TObject) of object;
  TIntelligenceFunctionCallEvent = procedure(Sender: TObject; const ADetail: string) of object;
  // Runtime-only key sourcing. Fires at Open time with whatever the
  // encrypted store held (often empty), letting the application supply a key
  // from its own source - an environment variable, a vault, a prompt. The
  // key exists only for this connection's lifetime: it is never written to
  // Params, the DFM or any other persisted form.
  TIntelligenceResolveKeyEvent = procedure(Sender: TObject; const AKeyName: string; var AKey: string) of object;
  TIntelligenceModelsEvent = procedure(Sender: TObject; const AModels: TArray<string>) of object;
  TIntelligenceEmbeddingsEvent = procedure(Sender: TObject; const ATexts: TArray<string>; const AEmbeddings: TEmbeddings) of object;
  // AImages is freed by the component after the event returns; each entry's
  // url holds the image location, or b64 the image itself, per provider.
  // LoadImageData in uImageGeneration handles both.
  TIntelligenceImagesEvent = procedure(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass) of object;
  // ASpeech holds the synthesised audio and is freed by the component after
  // the event returns; AFileName is '' unless the audio was saved.
  TIntelligenceSpeechEvent = procedure(Sender: TObject; const AText: string;
    ASpeech: TMemoryStream; const AFileName: string) of object;
  TIntelligenceTranscriptionEvent = procedure(Sender: TObject;
    const AFileName, ATranscript: string) of object;

implementation

end.
