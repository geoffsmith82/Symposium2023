unit uLLM.OpenAI.Responses.Types;

interface

uses
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.Generics.Collections,
  uLLM;

type
  TResponseContentPartKind = (
    rcpInputText,
    rcpInputImage,
    rcpInputFile,
    rcpOutputText,
    rcpRefusal
  );

  TResponseAnnotationKind = (
    rakUnknown,
    rakURLCitation,
    rakFileCitation,
    rakFilePath,
    rakContainerFileCitation
  );

  TResponseAnnotation = class
  public
    Kind: TResponseAnnotationKind;
    RawType: string;
    URL: string;
    Title: string;
    StartIndex: Integer;
    EndIndex: Integer;
    FileID: string;
    FileName: string;
    Index: Integer;       // file_citation: position in the list of files
    FilePath: string;
    ContainerID: string;
    Quote: string;
    class function FromJSON(AJSON: TJSONObject): TResponseAnnotation;
  end;

  TResponseContentPart = class
  private
    FAnnotations: TObjectList<TResponseAnnotation>;
  public
    Kind: TResponseContentPartKind;
    Text: string;
    ImageURL: string;
    ImageDetail: string;
    // input_file: one of FileID (uploaded via the Files API), FileURL, or
    // FileData (a data: URL) with FileName
    FileID: string;
    FileURL: string;
    FileData: string;
    FileName: string;
    Refusal: string;
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject;
    class function FromJSON(AJSON: TJSONObject): TResponseContentPart;
    property Annotations: TObjectList<TResponseAnnotation> read FAnnotations;
  end;

  // TResponseInputItem can represent either an input message, a function-call
  // output, or a raw item. For a message, leave ItemType empty (or 'message')
  // and populate Role + Content. For a function-call output, set
  // ItemType='function_call_output' + CallID + Output.
  TResponseInputItem = class
  private
    FContent: TObjectList<TResponseContentPart>;
    FRaw: TJSONObject;
  public
    ItemType: string;
    Role: string;
    CallID: string;
    Output: string;
    constructor Create;
    destructor Destroy; override;
    procedure AddText(const AText: string);
    procedure AddImageURL(const AURL: string; const ADetail: string = 'auto');
    procedure AddFile(const AFileID: string);
    procedure AddFileURL(const AURL: string);
    procedure AddFileData(const AFileName, ADataURL: string);
    function AsJSON: TJSONObject;
    property Content: TObjectList<TResponseContentPart> read FContent;
  end;

  TResponseToolKind = (
    rtkFunction,
    rtkWebSearch,
    rtkFileSearch,
    rtkCodeInterpreter,
    rtkComputerUse
  );

  TResponseTool = class
  private
    FVectorStoreIDs: TStringList;
  public
    Kind: TResponseToolKind;
    // function
    Name: string;
    Description: string;
    ParametersSchema: TJSONObject;
    StrictMode: Boolean;
    // web_search
    WebSearchContextSize: string;   // 'low' | 'medium' | 'high'
    WebUserCountry: string;
    WebUserCity: string;
    WebUserRegion: string;
    WebUserTimezone: string;
    // file_search
    FileSearchMaxResults: Integer;  // 0 = unset
    FileSearchRanker: string;
    FileSearchScoreThreshold: Double;
    HasFileSearchScoreThreshold: Boolean;
    // code_interpreter: an existing container's id; '' creates one as needed
    ContainerID: string;
    // Ignored: the released computer tool takes no options, only the
    // computer_use_preview form that was shut down on 2026-07-23 did.
    ComputerDisplayWidth: Integer;
    ComputerDisplayHeight: Integer;
    ComputerEnvironment: string;    // 'windows' | 'mac' | 'linux' | 'browser'
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject;
    property VectorStoreIDs: TStringList read FVectorStoreIDs;
  end;

  TResponseTextFormatKind = (
    rtfText,
    rtfJSONObject,
    rtfJSONSchema
  );

  TResponseTextFormat = class
  public
    Kind: TResponseTextFormatKind;
    SchemaName: string;
    Schema: TJSONObject;
    StrictMode: Boolean;
    constructor Create;
    destructor Destroy; override;
    function AsJSON: TJSONObject;
  end;

  TResponseReasoningEffort = (
    rreUnset,
    rreMinimal,
    rreLow,
    rreMedium,
    rreHigh,
    // Newer models take these instead of 'minimal'; see the model's page
    rreNone,
    rreXHigh,
    rreMax
  );

  TResponseReasoning = record
    Effort: TResponseReasoningEffort;
    Summary: string;
    function IsSet: Boolean;
    function AsJSON: TJSONObject;
  end;

  TResponseCreateParams = class
  private
    FInput: TObjectList<TResponseInputItem>;
    FTools: TObjectList<TResponseTool>;
    FTextFormat: TResponseTextFormat;
    FMetadata: TStringList;
    FInclude: TStringList;
    FPromptVariables: TStringList;
  public
    Model: string;
    Instructions: string;
    InputText: string;
    PreviousResponseID: string;
    Store: Boolean;
    HasStore: Boolean;
    Background: Boolean;
    HasBackground: Boolean;
    Temperature: Double;
    HasTemperature: Boolean;
    TopP: Double;
    HasTopP: Boolean;
    TopK: Integer;               // 0 = unset; xAI only
    MaxOutputTokens: Integer;
    MaxToolCalls: Integer;       // 0 = unset
    TopLogprobs: Integer;
    HasTopLogprobs: Boolean;
    ToolChoice: string;
    Truncation: string;          // 'auto' | 'disabled'
    ServiceTier: string;         // 'auto' | 'default' | 'flex' | 'priority' | 'scale'
    User: string;                // deprecated alias
    SafetyIdentifier: string;
    PromptCacheKey: string;
    // Saved prompts were shut down on 2026-11-30: setting PromptID now raises
    PromptID: string;
    PromptVersion: string;
    // Ignored: a Chat Completions option. Usage always comes with the final
    // response.completed event here.
    StreamIncludeUsage: Boolean;
    HasStreamIncludeUsage: Boolean;
    Reasoning: TResponseReasoning;
    ParallelToolCalls: Boolean;
    HasParallelToolCalls: Boolean;

    constructor Create;
    destructor Destroy; override;

    function AddInputMessage(const ARole, AText: string): TResponseInputItem;
    function AddFunctionCallOutput(const ACallID, AOutput: string): TResponseInputItem;
    // Sends an output item of an earlier response back exactly as it arrived.
    // Keeps its own copy.
    function AddOutputItem(AItem: TJSONObject): TResponseInputItem;
    function AddFunctionTool(const AName, ADescription: string;
      AParametersSchemaOwned: TJSONObject; AStrict: Boolean = True): TResponseTool;
    function AddBuiltInTool(AKind: TResponseToolKind): TResponseTool;
    procedure ClearInput;

    property Input: TObjectList<TResponseInputItem> read FInput;
    property Tools: TObjectList<TResponseTool> read FTools;
    property TextFormat: TResponseTextFormat read FTextFormat;
    property Metadata: TStringList read FMetadata;
    property Include: TStringList read FInclude;
    property PromptVariables: TStringList read FPromptVariables;
  end;

  TResponseUsage = record
    InputTokens: Cardinal;
    OutputTokens: Cardinal;
    ReasoningTokens: Cardinal;
    CachedTokens: Cardinal;
    TotalTokens: Cardinal;
    class function FromJSON(AJSON: TJSONObject): TResponseUsage; static;
  end;

  TResponseOutputItem = class
  private
    FContent: TObjectList<TResponseContentPart>;
    FRawItem: TJSONObject;
    FReasoningSummary: TStringList;
    FWebSearchQueries: TStringList;
    FFileSearchQueries: TStringList;
  public
    ItemType: string;     // 'message', 'function_call', 'reasoning', 'web_search_call', ...
    ID: string;
    Status: string;
    Role: string;
    Name: string;         // function_call
    Arguments: string;    // function_call (raw JSON string)
    CallID: string;       // function_call
    // reasoning
    EncryptedContent: string;
    // image_generation_call
    ImageResultB64: string;
    ImageResultURL: string;
    // computer_call / file_search_call / web_search_call share Status above;
    // richer payloads live on RawItem for now.
    constructor Create;
    destructor Destroy; override;
    class function FromJSON(AJSON: TJSONObject): TResponseOutputItem;
    property Content: TObjectList<TResponseContentPart> read FContent;
    property RawItem: TJSONObject read FRawItem;
    property ReasoningSummary: TStringList read FReasoningSummary;
    property WebSearchQueries: TStringList read FWebSearchQueries;
    property FileSearchQueries: TStringList read FFileSearchQueries;
  end;

  TResponseObject = class
  private
    FOutput: TObjectList<TResponseOutputItem>;
    FRawJSON: TJSONObject;
    function GetOutputText: string;
  public
    ID: string;
    CreatedAt: Int64;
    Status: string;         // queued, in_progress, completed, failed, cancelled, incomplete
    Model: string;
    PreviousResponseID: string;
    ErrorMessage: string;
    ErrorCode: string;
    IncompleteReason: string;
    Usage: TResponseUsage; // as the provider gives it
    // Counted as for every provider. From RunWithTools: of all its requests.
    TokenUsage: TTokenUsage;
    // From RunWithTools: the functions that it called
    ToolCalls: TArray<TChatToolCall>;
    constructor Create;
    destructor Destroy; override;
    class function FromJSON(AJSON: TJSONObject): TResponseObject;
    property Output: TObjectList<TResponseOutputItem> read FOutput;
    property OutputText: string read GetOutputText;
    property RawJSON: TJSONObject read FRawJSON;
  end;

  TResponseInputItemList = class
  private
    FData: TObjectList<TResponseOutputItem>;
  public
    FirstID: string;
    LastID: string;
    HasMore: Boolean;
    constructor Create;
    destructor Destroy; override;
    class function FromJSON(AJSON: TJSONObject): TResponseInputItemList;
    property Data: TObjectList<TResponseOutputItem> read FData;
  end;

function ContentPartKindToString(AKind: TResponseContentPartKind): string;
function ToolKindToString(AKind: TResponseToolKind): string;
function ReasoningEffortToString(AEffort: TResponseReasoningEffort): string;

implementation

function ContentPartKindToString(AKind: TResponseContentPartKind): string;
begin
  case AKind of
    rcpInputText:  Result := 'input_text';
    rcpInputImage: Result := 'input_image';
    rcpInputFile:  Result := 'input_file';
    rcpOutputText: Result := 'output_text';
    rcpRefusal:    Result := 'refusal';
  else
    Result := 'input_text';
  end;
end;

function ToolKindToString(AKind: TResponseToolKind): string;
begin
  case AKind of
    rtkFunction:        Result := 'function';
    rtkWebSearch:       Result := 'web_search';
    rtkFileSearch:      Result := 'file_search';
    rtkCodeInterpreter: Result := 'code_interpreter';
    rtkComputerUse:     Result := 'computer';
  else
    Result := 'function';
  end;
end;

function ReasoningEffortToString(AEffort: TResponseReasoningEffort): string;
begin
  case AEffort of
    rreMinimal: Result := 'minimal';
    rreLow:     Result := 'low';
    rreMedium:  Result := 'medium';
    rreHigh:    Result := 'high';
    rreNone:    Result := 'none';
    rreXHigh:   Result := 'xhigh';
    rreMax:     Result := 'max';
  else
    Result := '';
  end;
end;

{ TResponseAnnotation }

class function TResponseAnnotation.FromJSON(AJSON: TJSONObject): TResponseAnnotation;

  function Str(const AName: string): string;
  var V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and not (V is TJSONNull) then Result := V.Value else Result := '';
  end;

  function Int(const AName: string): Integer;
  var V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and not (V is TJSONNull) then
      Result := StrToIntDef(V.Value, 0)
    else
      Result := 0;
  end;

begin
  Result := TResponseAnnotation.Create;
  if not Assigned(AJSON) then Exit;
  Result.RawType := Str('type');
  if Result.RawType = 'url_citation' then Result.Kind := rakURLCitation
  else if Result.RawType = 'file_citation' then Result.Kind := rakFileCitation
  else if Result.RawType = 'file_path' then Result.Kind := rakFilePath
  else if Result.RawType = 'container_file_citation' then Result.Kind := rakContainerFileCitation
  else Result.Kind := rakUnknown;

  Result.URL := Str('url');
  Result.Title := Str('title');
  Result.FileID := Str('file_id');
  Result.FileName := Str('filename');
  Result.Index := Int('index');
  Result.FilePath := Str('file_path');
  Result.ContainerID := Str('container_id');
  Result.Quote := Str('quote'); // not in the current schema
  Result.StartIndex := Int('start_index');
  Result.EndIndex := Int('end_index');
end;

{ TResponseContentPart }

constructor TResponseContentPart.Create;
begin
  inherited;
  FAnnotations := TObjectList<TResponseAnnotation>.Create(True);
end;

destructor TResponseContentPart.Destroy;
begin
  FreeAndNil(FAnnotations);
  inherited;
end;

function TResponseContentPart.AsJSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('type', ContentPartKindToString(Kind));
  case Kind of
    rcpInputText, rcpOutputText:
      Result.AddPair('text', Text);
    rcpInputImage:
      begin
        Result.AddPair('image_url', ImageURL);
        if ImageDetail <> '' then
          Result.AddPair('detail', ImageDetail);
      end;
    rcpInputFile:
      if FileData <> '' then
      begin
        Result.AddPair('filename', FileName);
        Result.AddPair('file_data', FileData);
      end
      else if FileURL <> '' then
        Result.AddPair('file_url', FileURL)
      else
        Result.AddPair('file_id', FileID);
    rcpRefusal:
      Result.AddPair('refusal', Refusal);
  end;
end;

class function TResponseContentPart.FromJSON(AJSON: TJSONObject): TResponseContentPart;
var
  LType: string;
  LVal: TJSONValue;
  LArr: TJSONArray;
  i: Integer;
begin
  Result := TResponseContentPart.Create;
  LType := '';
  LVal := AJSON.GetValue('type');
  if (LVal <> nil) and not (LVal is TJSONNull) then
    LType := LVal.Value;
  if LType = 'output_text' then
    Result.Kind := rcpOutputText
  else if LType = 'input_text' then
    Result.Kind := rcpInputText
  else if LType = 'input_image' then
    Result.Kind := rcpInputImage
  else if LType = 'input_file' then
    Result.Kind := rcpInputFile
  else if LType = 'refusal' then
    Result.Kind := rcpRefusal
  else
    Result.Kind := rcpOutputText;

  LVal := AJSON.GetValue('text');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.Text := LVal.Value;
  LVal := AJSON.GetValue('refusal');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.Refusal := LVal.Value;
  LVal := AJSON.GetValue('image_url');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.ImageURL := LVal.Value;

  LVal := AJSON.GetValue('annotations');
  if (LVal <> nil) and (LVal is TJSONArray) then
  begin
    LArr := TJSONArray(LVal);
    for i := 0 to LArr.Count - 1 do
      if LArr.Items[i] is TJSONObject then
        Result.FAnnotations.Add(
          TResponseAnnotation.FromJSON(TJSONObject(LArr.Items[i])));
  end;
end;

{ TResponseInputItem }

constructor TResponseInputItem.Create;
begin
  inherited;
  FContent := TObjectList<TResponseContentPart>.Create(True);
  Role := 'user';
end;

destructor TResponseInputItem.Destroy;
begin
  FRaw.Free;
  FreeAndNil(FContent);
  inherited;
end;

procedure TResponseInputItem.AddText(const AText: string);
var
  LPart: TResponseContentPart;
begin
  LPart := TResponseContentPart.Create;
  if SameText(Role, 'assistant') then
    LPart.Kind := rcpOutputText
  else
    LPart.Kind := rcpInputText;
  LPart.Text := AText;
  FContent.Add(LPart);
end;

procedure TResponseInputItem.AddImageURL(const AURL, ADetail: string);
var
  LPart: TResponseContentPart;
begin
  LPart := TResponseContentPart.Create;
  LPart.Kind := rcpInputImage;
  LPart.ImageURL := AURL;
  LPart.ImageDetail := ADetail;
  FContent.Add(LPart);
end;

procedure TResponseInputItem.AddFile(const AFileID: string);
var
  LPart: TResponseContentPart;
begin
  LPart := TResponseContentPart.Create;
  LPart.Kind := rcpInputFile;
  LPart.FileID := AFileID;
  FContent.Add(LPart);
end;

procedure TResponseInputItem.AddFileURL(const AURL: string);
var
  LPart: TResponseContentPart;
begin
  LPart := TResponseContentPart.Create;
  LPart.Kind := rcpInputFile;
  LPart.FileURL := AURL;
  FContent.Add(LPart);
end;

procedure TResponseInputItem.AddFileData(const AFileName, ADataURL: string);
var
  LPart: TResponseContentPart;
begin
  LPart := TResponseContentPart.Create;
  LPart.Kind := rcpInputFile;
  LPart.FileName := AFileName;
  LPart.FileData := ADataURL;
  FContent.Add(LPart);
end;

function TResponseInputItem.AsJSON: TJSONObject;
var
  LArr: TJSONArray;
  LText: string;
  i: Integer;
begin
  if Assigned(FRaw) then
    Exit(FRaw.Clone as TJSONObject);
  Result := TJSONObject.Create;
  if SameText(ItemType, 'function_call_output') then
  begin
    Result.AddPair('type', 'function_call_output');
    Result.AddPair('call_id', CallID);
    Result.AddPair('output', Output);
    Exit;
  end;

  if (ItemType <> '') and not SameText(ItemType, 'message') then
    Result.AddPair('type', ItemType);
  Result.AddPair('role', Role.ToLower);
  if SameText(Role, 'assistant') then
  begin
    // Earlier answers go back as plain text; the message form used here does
    // not accept output_text parts.
    LText := '';
    for i := 0 to FContent.Count - 1 do
      LText := LText + FContent[i].Text;
    Result.AddPair('content', LText);
    Exit;
  end;
  LArr := TJSONArray.Create;
  for i := 0 to FContent.Count - 1 do
    LArr.AddElement(FContent[i].AsJSON);
  Result.AddPair('content', LArr);
end;

{ TResponseTool }

constructor TResponseTool.Create;
begin
  inherited;
  FVectorStoreIDs := TStringList.Create;
end;

destructor TResponseTool.Destroy;
begin
  FreeAndNil(ParametersSchema);
  FreeAndNil(FVectorStoreIDs);
  inherited;
end;

function TResponseTool.AsJSON: TJSONObject;
var
  LUserLoc: TJSONObject;
  LArr: TJSONArray;
  LRanking: TJSONObject;
  i: Integer;
begin
  Result := TJSONObject.Create;
  Result.AddPair('type', ToolKindToString(Kind));
  case Kind of
    rtkFunction:
      begin
        Result.AddPair('name', Name);
        if Description <> '' then
          Result.AddPair('description', Description);
        if Assigned(ParametersSchema) then
          Result.AddPair('parameters', ParametersSchema.Clone as TJSONObject);
        Result.AddPair('strict', TJSONBool.Create(StrictMode));
      end;
    rtkWebSearch:
      begin
        if WebSearchContextSize <> '' then
          Result.AddPair('search_context_size', WebSearchContextSize);
        if (WebUserCountry <> '') or (WebUserCity <> '') or
           (WebUserRegion <> '') or (WebUserTimezone <> '') then
        begin
          LUserLoc := TJSONObject.Create;
          LUserLoc.AddPair('type', 'approximate');
          if WebUserCountry <> '' then LUserLoc.AddPair('country', WebUserCountry);
          if WebUserCity <> '' then LUserLoc.AddPair('city', WebUserCity);
          if WebUserRegion <> '' then LUserLoc.AddPair('region', WebUserRegion);
          if WebUserTimezone <> '' then LUserLoc.AddPair('timezone', WebUserTimezone);
          Result.AddPair('user_location', LUserLoc);
        end;
      end;
    rtkFileSearch:
      begin
        if FVectorStoreIDs.Count > 0 then
        begin
          LArr := TJSONArray.Create;
          for i := 0 to FVectorStoreIDs.Count - 1 do
            LArr.Add(FVectorStoreIDs[i]);
          Result.AddPair('vector_store_ids', LArr);
        end;
        if FileSearchMaxResults > 0 then
          Result.AddPair('max_num_results', TJSONNumber.Create(FileSearchMaxResults));
        if (FileSearchRanker <> '') or HasFileSearchScoreThreshold then
        begin
          LRanking := TJSONObject.Create;
          if FileSearchRanker <> '' then
            LRanking.AddPair('ranker', FileSearchRanker);
          if HasFileSearchScoreThreshold then
            LRanking.AddPair('score_threshold',
              TJSONNumber.Create(FileSearchScoreThreshold));
          Result.AddPair('ranking_options', LRanking);
        end;
      end;
    rtkCodeInterpreter:
      if ContainerID <> '' then
        Result.AddPair('container', ContainerID)
      else
        Result.AddPair('container', TJSONObject.Create.AddPair('type', 'auto'));
  end;
end;

{ TResponseTextFormat }

constructor TResponseTextFormat.Create;
begin
  inherited;
  Kind := rtfText;
  StrictMode := True;
end;

destructor TResponseTextFormat.Destroy;
begin
  FreeAndNil(Schema);
  inherited;
end;

function TResponseTextFormat.AsJSON: TJSONObject;
var
  LFormat: TJSONObject;
begin
  Result := TJSONObject.Create;
  LFormat := TJSONObject.Create;
  case Kind of
    rtfText:
      LFormat.AddPair('type', 'text');
    rtfJSONObject:
      LFormat.AddPair('type', 'json_object');
    rtfJSONSchema:
      begin
        LFormat.AddPair('type', 'json_schema');
        LFormat.AddPair('name', SchemaName);
        LFormat.AddPair('strict', TJSONBool.Create(StrictMode));
        if Assigned(Schema) then
          LFormat.AddPair('schema', Schema.Clone as TJSONObject);
      end;
  end;
  Result.AddPair('format', LFormat);
end;

{ TResponseReasoning }

function TResponseReasoning.IsSet: Boolean;
begin
  Result := (Effort <> rreUnset) or (Summary <> '');
end;

function TResponseReasoning.AsJSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  if Effort <> rreUnset then
    Result.AddPair('effort', ReasoningEffortToString(Effort));
  if Summary <> '' then
    Result.AddPair('summary', Summary);
end;

{ TResponseCreateParams }

constructor TResponseCreateParams.Create;
begin
  inherited;
  FInput := TObjectList<TResponseInputItem>.Create(True);
  FTools := TObjectList<TResponseTool>.Create(True);
  FTextFormat := TResponseTextFormat.Create;
  FMetadata := TStringList.Create;
  FInclude := TStringList.Create;
  FPromptVariables := TStringList.Create;
  Store := True;
  HasStore := False;
  HasBackground := False;
  HasTemperature := False;
  HasTopP := False;
  HasTopLogprobs := False;
  HasParallelToolCalls := False;
  HasStreamIncludeUsage := False;
  TopK := 0;
  MaxOutputTokens := 0;
  MaxToolCalls := 0;
  Reasoning.Effort := rreUnset;
end;

destructor TResponseCreateParams.Destroy;
begin
  FreeAndNil(FInput);
  FreeAndNil(FTools);
  FreeAndNil(FTextFormat);
  FreeAndNil(FMetadata);
  FreeAndNil(FInclude);
  FreeAndNil(FPromptVariables);
  inherited;
end;

function TResponseCreateParams.AddInputMessage(const ARole, AText: string): TResponseInputItem;
begin
  Result := TResponseInputItem.Create;
  Result.Role := ARole;
  Result.AddText(AText);
  FInput.Add(Result);
end;

function TResponseCreateParams.AddOutputItem(AItem: TJSONObject): TResponseInputItem;
begin
  Result := TResponseInputItem.Create;
  FInput.Add(Result);
  Result.FRaw := AItem.Clone as TJSONObject;
end;

function TResponseCreateParams.AddFunctionCallOutput(
  const ACallID, AOutput: string): TResponseInputItem;
begin
  Result := TResponseInputItem.Create;
  Result.ItemType := 'function_call_output';
  Result.CallID := ACallID;
  Result.Output := AOutput;
  FInput.Add(Result);
end;

procedure TResponseCreateParams.ClearInput;
begin
  FInput.Clear;
  InputText := '';
end;

function TResponseCreateParams.AddFunctionTool(const AName, ADescription: string;
  AParametersSchemaOwned: TJSONObject; AStrict: Boolean): TResponseTool;
begin
  Result := TResponseTool.Create;
  Result.Kind := rtkFunction;
  Result.Name := AName;
  Result.Description := ADescription;
  Result.ParametersSchema := AParametersSchemaOwned;
  Result.StrictMode := AStrict;
  FTools.Add(Result);
end;

function TResponseCreateParams.AddBuiltInTool(AKind: TResponseToolKind): TResponseTool;
begin
  Result := TResponseTool.Create;
  Result.Kind := AKind;
  FTools.Add(Result);
end;

{ TResponseUsage }

class function TResponseUsage.FromJSON(AJSON: TJSONObject): TResponseUsage;
var
  LDetails: TJSONValue;
  LVal: TJSONValue;
begin
  Result := Default(TResponseUsage);
  if not Assigned(AJSON) then
    Exit;
  LVal := AJSON.GetValue('input_tokens');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.InputTokens := StrToIntDef(LVal.Value, 0);
  LVal := AJSON.GetValue('output_tokens');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.OutputTokens := StrToIntDef(LVal.Value, 0);
  LVal := AJSON.GetValue('total_tokens');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.TotalTokens := StrToIntDef(LVal.Value, 0);
  LDetails := AJSON.GetValue('output_tokens_details');
  if (LDetails <> nil) and (LDetails is TJSONObject) then
  begin
    LVal := TJSONObject(LDetails).GetValue('reasoning_tokens');
    if (LVal <> nil) and not (LVal is TJSONNull) then
      Result.ReasoningTokens := StrToIntDef(LVal.Value, 0);
  end;
  LDetails := AJSON.GetValue('input_tokens_details');
  if (LDetails <> nil) and (LDetails is TJSONObject) then
  begin
    LVal := TJSONObject(LDetails).GetValue('cached_tokens');
    if (LVal <> nil) and not (LVal is TJSONNull) then
      Result.CachedTokens := StrToIntDef(LVal.Value, 0);
  end;
end;

{ TResponseOutputItem }

constructor TResponseOutputItem.Create;
begin
  inherited;
  FContent := TObjectList<TResponseContentPart>.Create(True);
  FReasoningSummary := TStringList.Create;
  FWebSearchQueries := TStringList.Create;
  FFileSearchQueries := TStringList.Create;
end;

destructor TResponseOutputItem.Destroy;
begin
  FreeAndNil(FContent);
  FreeAndNil(FRawItem);
  FreeAndNil(FReasoningSummary);
  FreeAndNil(FWebSearchQueries);
  FreeAndNil(FFileSearchQueries);
  inherited;
end;

class function TResponseOutputItem.FromJSON(AJSON: TJSONObject): TResponseOutputItem;

  function Str(const AName: string): string;
  var V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and not (V is TJSONNull) then Result := V.Value else Result := '';
  end;

  function Obj(const AName: string): TJSONObject;
  var V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and (V is TJSONObject) then Result := TJSONObject(V) else Result := nil;
  end;

  function Arr(const AName: string): TJSONArray;
  var V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and (V is TJSONArray) then Result := TJSONArray(V) else Result := nil;
  end;

var
  LArr: TJSONArray;
  LSub: TJSONObject;
  LSubVal: TJSONValue;
  LActionObj: TJSONObject;
  LResultObj: TJSONObject;
  i: Integer;
begin
  Result := TResponseOutputItem.Create;
  if not Assigned(AJSON) then Exit;

  Result.FRawItem := AJSON.Clone as TJSONObject;

  Result.ItemType := Str('type');
  Result.ID := Str('id');
  Result.Status := Str('status');
  Result.Role := Str('role');
  Result.Name := Str('name');
  Result.Arguments := Str('arguments');
  Result.CallID := Str('call_id');
  Result.EncryptedContent := Str('encrypted_content');

  // message content parts (shared by 'message' items)
  LArr := Arr('content');
  if Assigned(LArr) then
    for i := 0 to LArr.Count - 1 do
      if LArr.Items[i] is TJSONObject then
        Result.FContent.Add(TResponseContentPart.FromJSON(TJSONObject(LArr.Items[i])));

  // reasoning.summary[] — array of { type: "summary_text", text: "..." }
  if SameText(Result.ItemType, 'reasoning') then
  begin
    LArr := Arr('summary');
    if Assigned(LArr) then
      for i := 0 to LArr.Count - 1 do
        if LArr.Items[i] is TJSONObject then
        begin
          LSub := TJSONObject(LArr.Items[i]);
          LSubVal := LSub.GetValue('text');
          if (LSubVal <> nil) and not (LSubVal is TJSONNull) then
            Result.FReasoningSummary.Add(LSubVal.Value);
        end;
  end;

  // web_search_call.action.queries[]; action.query is deprecated, and very
  // old responses had queries[] on the item itself
  if SameText(Result.ItemType, 'web_search_call') then
  begin
    LArr := Arr('queries');
    LActionObj := Obj('action');
    if Assigned(LActionObj) then
    begin
      if LActionObj.GetValue('queries') is TJSONArray then
        LArr := TJSONArray(LActionObj.GetValue('queries'))
      else
      begin
        LSubVal := LActionObj.GetValue('query');
        if (LSubVal <> nil) and not (LSubVal is TJSONNull) then
          Result.FWebSearchQueries.Add(LSubVal.Value);
      end;
    end;
    if Assigned(LArr) then
      for i := 0 to LArr.Count - 1 do
        if LArr.Items[i] <> nil then
          Result.FWebSearchQueries.Add(LArr.Items[i].Value);
  end;

  // file_search_call.queries[]
  if SameText(Result.ItemType, 'file_search_call') then
  begin
    LArr := Arr('queries');
    if Assigned(LArr) then
      for i := 0 to LArr.Count - 1 do
        if LArr.Items[i] <> nil then
          Result.FFileSearchQueries.Add(LArr.Items[i].Value);
  end;

  // image_generation_call.result (b64 or url) — field name varies across
  // API iterations, so check both.
  if SameText(Result.ItemType, 'image_generation_call') then
  begin
    LResultObj := Obj('result');
    if Assigned(LResultObj) then
    begin
      LSubVal := LResultObj.GetValue('b64_json');
      if (LSubVal <> nil) and not (LSubVal is TJSONNull) then
        Result.ImageResultB64 := LSubVal.Value;
      LSubVal := LResultObj.GetValue('url');
      if (LSubVal <> nil) and not (LSubVal is TJSONNull) then
        Result.ImageResultURL := LSubVal.Value;
    end
    else
    begin
      LSubVal := AJSON.GetValue('result');
      if (LSubVal <> nil) and not (LSubVal is TJSONNull) then
        Result.ImageResultB64 := LSubVal.Value;
    end;
  end;
end;

{ TResponseObject }

constructor TResponseObject.Create;
begin
  inherited;
  FOutput := TObjectList<TResponseOutputItem>.Create(True);
end;

destructor TResponseObject.Destroy;
begin
  FreeAndNil(FOutput);
  FreeAndNil(FRawJSON);
  inherited;
end;

function TResponseObject.GetOutputText: string;
var
  i, j: Integer;
  LItem: TResponseOutputItem;
  LPart: TResponseContentPart;
  LSB: TStringBuilder;
begin
  LSB := TStringBuilder.Create;
  try
    for i := 0 to FOutput.Count - 1 do
    begin
      LItem := FOutput[i];
      if not SameText(LItem.ItemType, 'message') then Continue;
      for j := 0 to LItem.Content.Count - 1 do
      begin
        LPart := LItem.Content[j];
        if LPart.Kind = rcpOutputText then
          LSB.Append(LPart.Text)
        else if LPart.Kind = rcpRefusal then
          LSB.Append(LPart.Refusal);
      end;
    end;
    Result := LSB.ToString;
  finally
    LSB.Free;
  end;
end;

class function TResponseObject.FromJSON(AJSON: TJSONObject): TResponseObject;

  function AsObj(const AName: string): TJSONObject;
  var
    V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and (V is TJSONObject) then
      Result := TJSONObject(V)
    else
      Result := nil;
  end;

  function AsArr(const AName: string): TJSONArray;
  var
    V: TJSONValue;
  begin
    V := AJSON.GetValue(AName);
    if (V <> nil) and (V is TJSONArray) then
      Result := TJSONArray(V)
    else
      Result := nil;
  end;

var
  LVal: TJSONValue;
  LObj: TJSONObject;
  LArr: TJSONArray;
  i: Integer;
begin
  Result := TResponseObject.Create;
  if not Assigned(AJSON) then Exit;
  Result.FRawJSON := AJSON.Clone as TJSONObject;

  LVal := AJSON.GetValue('id');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.ID := LVal.Value;
  LVal := AJSON.GetValue('created_at');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.CreatedAt := StrToInt64Def(LVal.Value, 0);
  LVal := AJSON.GetValue('status');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.Status := LVal.Value;
  LVal := AJSON.GetValue('model');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.Model := LVal.Value;
  LVal := AJSON.GetValue('previous_response_id');
  if (LVal <> nil) and not (LVal is TJSONNull) then
    Result.PreviousResponseID := LVal.Value;

  LObj := AsObj('error');
  if Assigned(LObj) then
  begin
    LVal := LObj.GetValue('message');
    if (LVal <> nil) and not (LVal is TJSONNull) then Result.ErrorMessage := LVal.Value;
    LVal := LObj.GetValue('code');
    if (LVal <> nil) and not (LVal is TJSONNull) then Result.ErrorCode := LVal.Value;
  end;

  LObj := AsObj('incomplete_details');
  if Assigned(LObj) then
  begin
    LVal := LObj.GetValue('reason');
    if (LVal <> nil) and not (LVal is TJSONNull) then Result.IncompleteReason := LVal.Value;
  end;

  LObj := AsObj('usage');
  if Assigned(LObj) then
  begin
    Result.Usage := TResponseUsage.FromJSON(LObj);
    Result.TokenUsage := TTokenUsage.FromOpenAI(LObj);
  end;

  LArr := AsArr('output');
  if Assigned(LArr) then
    for i := 0 to LArr.Count - 1 do
      if LArr.Items[i] is TJSONObject then
        Result.FOutput.Add(TResponseOutputItem.FromJSON(TJSONObject(LArr.Items[i])));
end;

{ TResponseInputItemList }

constructor TResponseInputItemList.Create;
begin
  inherited;
  FData := TObjectList<TResponseOutputItem>.Create(True);
end;

destructor TResponseInputItemList.Destroy;
begin
  FreeAndNil(FData);
  inherited;
end;

class function TResponseInputItemList.FromJSON(AJSON: TJSONObject): TResponseInputItemList;
var
  LVal: TJSONValue;
  LArr: TJSONArray;
  i: Integer;
begin
  Result := TResponseInputItemList.Create;
  if not Assigned(AJSON) then Exit;

  LVal := AJSON.GetValue('first_id');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.FirstID := LVal.Value;
  LVal := AJSON.GetValue('last_id');
  if (LVal <> nil) and not (LVal is TJSONNull) then Result.LastID := LVal.Value;
  LVal := AJSON.GetValue('has_more');
  if (LVal <> nil) and not (LVal is TJSONNull) then
    Result.HasMore := SameText(LVal.Value, 'true');

  LVal := AJSON.GetValue('data');
  if (LVal <> nil) and (LVal is TJSONArray) then
  begin
    LArr := TJSONArray(LVal);
    for i := 0 to LArr.Count - 1 do
      if LArr.Items[i] is TJSONObject then
        Result.FData.Add(TResponseOutputItem.FromJSON(TJSONObject(LArr.Items[i])));
  end;
end;

end.
