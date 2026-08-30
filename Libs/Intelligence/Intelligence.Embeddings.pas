unit Intelligence.Embeddings;

// TIntelligenceEmbeddings - provider-agnostic embeddings component sharing
// the TIntelligenceConnection provider namespace. Async by default with
// OnEmbeddings on the main thread; EmbedSync for blocking use.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  Intelligence.Types,
  Intelligence.Connection,
  uEmbeddings;

type
  TIntelligenceEmbeddings = class(TIntelligenceComponent)
  private
    FModel: string;
    FOnEmbeddings: TIntelligenceEmbeddingsEvent;
    function RunEmbed(const ATexts: TArray<string>): TEmbeddings;
  public
    // Async (honors Asynchronous): result arrives in OnEmbeddings. Requests
    // may overlap; AContext is readable as Context inside the events to
    // correlate them.
    procedure Embed(const ATexts: TArray<string>); overload;
    procedure Embed(const AText: string); overload;
    procedure Embed(const ATexts: TArray<string>; const AContext: TValue); overload;
    procedure Embed(const AText: string; const AContext: TValue); overload;
    // Blocking; returns the vectors directly.
    function EmbedSync(const ATexts: TArray<string>): TEmbeddings;
    property Busy;
  published
    property Connection;
    property Asynchronous;
    // Embedding model; empty uses the provider's default embedding model.
    property Model: string read FModel write FModel;
    property OnEmbeddings: TIntelligenceEmbeddingsEvent read FOnEmbeddings write FOnEmbeddings;
    property OnError;
    property OnBusyChanged;
  end;

implementation

{ TIntelligenceEmbeddings }

function TIntelligenceEmbeddings.RunEmbed(const ATexts: TArray<string>): TEmbeddings;
var
  LService: TEmbeddingService;
begin
  LService := RequireConnection.CreateEmbeddingService;
  try
    if not FModel.IsEmpty then
      LService.Model := FModel;
    Result := LService.Embeddings(ATexts);
  finally
    LService.Free;
  end;
end;

procedure TIntelligenceEmbeddings.Embed(const ATexts: TArray<string>);
begin
  Embed(ATexts, TValue.Empty);
end;

procedure TIntelligenceEmbeddings.Embed(const AText: string);
begin
  Embed(TArray<string>.Create(AText), TValue.Empty);
end;

procedure TIntelligenceEmbeddings.Embed(const ATexts: TArray<string>; const AContext: TValue);
var
  LTexts: TArray<string>;
  LResult: TEmbeddings;
begin
  LTexts := Copy(ATexts); // copy the const dynamic array before capture
  RunRequest(
    procedure
    begin
      LResult := RunEmbed(LTexts);
    end,
    procedure(AError: Exception)
    begin
      if Assigned(AError) then
      begin
        HandleError(AError);
        Exit;
      end;
      if Assigned(FOnEmbeddings) then
        FOnEmbeddings(Self, LTexts, LResult);
    end,
    AContext);
end;

procedure TIntelligenceEmbeddings.Embed(const AText: string; const AContext: TValue);
begin
  Embed(TArray<string>.Create(AText), AContext);
end;

function TIntelligenceEmbeddings.EmbedSync(const ATexts: TArray<string>): TEmbeddings;
begin
  Result := RunEmbed(Copy(ATexts));
end;

end.
