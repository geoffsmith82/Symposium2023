unit Intelligence.Types;

// Shared types for the Intelligence component layer: exceptions, capability
// flags and the classic 'of object' event types surfaced in the Object
// Inspector. Framework-neutral (no VCL/FMX).

interface

uses
  System.SysUtils,
  uLLM,
  uEmbeddings,
  uDALLe2.DTO;

type
  EIntelligenceError = class(Exception);
  EIntelligenceBusy = class(EIntelligenceError);

  TIntelligenceCapability = (
    icChat,
    icStreaming,
    icStructuredOutput,
    icFunctions,
    icVision,
    icEmbeddings,
    icImageGeneration
  );
  TIntelligenceCapabilities = set of TIntelligenceCapability;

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
  TIntelligenceEmbeddingsEvent = procedure(Sender: TObject; const ATexts: TArray<string>; const AEmbeddings: TEmbeddings) of object;
  // AImages is freed by the component after the event returns; each entry's
  // url holds the generated image location (or base64 payload, per provider).
  TIntelligenceImagesEvent = procedure(Sender: TObject; const APrompt: string; AImages: TGeneratedImagesClass) of object;

implementation

end.
