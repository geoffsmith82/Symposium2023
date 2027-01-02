unit uLLM.Bedrock;

// Amazon Bedrock: models of Anthropic, Amazon, OpenAI, Mistral, Meta and others
// in one AWS account, through the Converse API, which is the same for each.
// https://docs.aws.amazon.com/bedrock/latest/userguide/conversation-inference.html
//
// Needs a Bedrock API key, which the AWS console makes, and not the access key
// and secret of an AWS user.
// https://docs.aws.amazon.com/bedrock/latest/userguide/api-keys.html

interface

uses
  System.Classes,
  System.JSON,
  System.SysUtils,
  System.Generics.Collections,
  System.Net.HttpClient,
  System.Net.URLClient,
  REST.Client,
  REST.Types,
  uLLM,
  uLLM.Functions;

const
  DEFAULT_BEDROCK_REGION = 'us-east-1';

type
  EBedrockError = class(ELLMException);

  // An assistant turn as the model made it, or the user turn with the results
  // of its tools
  TBedrockBlocksMessage = class(TChatMessage)
  private
    FBlocks: TJSONArray;
  public
    // Keeps its own copy of ABlocks, without empty text, which is not accepted
    constructor Create(const ARole: string; ABlocks: TJSONArray);
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
  end;

  TBedrockFunctionRegistry = class(TFunctionRegistry)
  protected
    function ExtractArguments(const AJSONObject: TJSONObject): TJSONObject; override;
  public
    function GetAvailableFunctionsJSON(UseStrict: Boolean = True): TJSONArray; override;
  end;

  // Reads the binary messages that AWS streams in place of server-sent events.
  // https://smithy.io/2.0/aws/amazon-eventstream.html
  TAWSEventStream = class(TSSEParserStream)
  private
    FProblem: string;
    FProblemType: string;
    procedure ReadMessage(AStart, AHeaderSize, ASize: Integer);
  public
    function Write(const Buffer; Count: Longint): Longint; override;
    procedure Flush; override;
    procedure Reset; override;
    // What went wrong after the stream had begun, or ''. Nothing is read after it.
    property Problem: string read FProblem;
    // Such as throttlingException. '' when the stream itself is damaged.
    property ProblemType: string read FProblemType;
  end;

  TBedrock = class(TBaseLLM)
  private
    FRegion: string;
    FBaseURL: string;
    FControlURL: string;
    procedure CreateRESTClientAndRequest(const ABaseURL: string; out AClient: TRESTClient;
      out ARequest: TRESTRequest; out AResponse: TRESTResponse);
    function GetJSON(const AResource: string; const AQuery: TArray<string>): TJSONObject;
    function BuildRequestBodyJSON(var AChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
    function MessageBlocks(AMessage: TChatMessage; ADocumentNames: TStrings): TJSONArray;
    function AttachmentBlock(AAttachment: TChatAttachment; ADocumentNames: TStrings): TJSONObject;
    function ModelPath(const AModel, AOperation: string): string;
    function RunTools(ABlocks: TJSONArray; AMessages: TObjectList<TChatMessage>; var ACalls: TArray<TChatToolCall>): Boolean;
    procedure RaiseError(AStatusCode: Integer; const AErrorType, ABody, AStatusText: string);
  protected
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
    class function FunctionRegistryClass: TFunctionRegistryClass; override;
  public
    // ARegion such as us-east-1 or ap-southeast-2. A short-term key only works
    // in the region that it was made in.
    constructor Create(const APIKey: string; const ARegion: string = DEFAULT_BEDROCK_REGION);
    destructor Destroy; override;
    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; override;
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    function Completion(const AQuestion: string; const AModel: string): string; override;
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // PDF, Word, Excel and web pages, as data only. Not every model reads them.
    class function SupportsDocuments: Boolean; override;
    class function DocumentProblem(AAttachment: TChatAttachment): string; override;
    property Region: string read FRegion;
    // For chats
    property BaseURL: string read FBaseURL write FBaseURL;
    // For the list of models
    property ControlURL: string read FControlURL write FControlURL;
  end;

implementation

uses
  System.NetEncoding;

const
  // The first use of a new schema can take a minute and a half
  REPLY_TIMEOUT = 300000;

type
  TPartKind = (pkText, pkReasoning, pkRedacted, pkTool);

  // A content block that arrives in pieces
  TPart = record
    Kind: TPartKind;
    Text: string; // also the arguments of a tool
    Signature: string;
    Id, Name: string;
    Data: TBytes;
  end;

var
  CrcTable: array[Byte] of Cardinal;

procedure FillCrcTable;
var
  I, J: Integer;
  LValue: Cardinal;
begin
  for I := 0 to 255 do
  begin
    LValue := I;
    for J := 1 to 8 do
      if Odd(LValue) then
        LValue := (LValue shr 1) xor $EDB88320
      else
        LValue := LValue shr 1;
    CrcTable[I] := LValue;
  end;
end;

// The CRC32 of zip files
function Crc32(const AData: TBytes; AStart, ACount: Integer): Cardinal;
var
  I: Integer;
begin
  Result := $FFFFFFFF;
  for I := AStart to AStart + ACount - 1 do
    Result := (Result shr 8) xor CrcTable[Byte(Result) xor AData[I]];
  Result := not Result;
end;

function ReadCardinal(const AData: TBytes; AStart: Integer): Cardinal;
begin
  Result := (Cardinal(AData[AStart]) shl 24) or (Cardinal(AData[AStart + 1]) shl 16) or
    (Cardinal(AData[AStart + 2]) shl 8) or AData[AStart + 3];
end;

{ TAWSEventStream }

procedure TAWSEventStream.Reset;
begin
  inherited;
  FProblem := '';
  FProblemType := '';
end;

function TAWSEventStream.Write(const Buffer; Count: Longint): Longint;
const
  PRELUDE = 12; // size of the message, size of its headers, checksum
  MOST = 32 * 1024 * 1024;
var
  LOld, LStart: Integer;
  LSize, LHeaderSize: Cardinal;
begin
  Result := Count;
  if (Count <= 0) or (FProblem <> '') then
    Exit;
  LOld := Length(FPending);
  SetLength(FPending, LOld + Count);
  Move(Buffer, FPending[LOld], Count);

  // A message starts with its size, so with 0 or 1. Anything else is the JSON
  // of an error, or not from AWS: see Flush.
  if FPending[0] > 1 then
    Exit;

  LStart := 0;
  while (FProblem = '') and (Length(FPending) - LStart >= PRELUDE) do
  begin
    LSize := ReadCardinal(FPending, LStart);
    LHeaderSize := ReadCardinal(FPending, LStart + 4);
    if (Crc32(FPending, LStart, 8) <> ReadCardinal(FPending, LStart + 8)) or
       (LSize > MOST) or (LSize < PRELUDE + 4) or (LHeaderSize > LSize - PRELUDE - 4) then
    begin
      FProblem := 'The reply was damaged on the way';
      Break;
    end;
    if Cardinal(Length(FPending) - LStart) < LSize then
      Break;
    if Crc32(FPending, LStart, LSize - 4) <> ReadCardinal(FPending, LStart + Integer(LSize) - 4) then
      FProblem := 'The reply was damaged on the way'
    else
      ReadMessage(LStart + PRELUDE, LHeaderSize, Integer(LSize) - PRELUDE - 4);
    Inc(LStart, LSize);
  end;
  if FProblem <> '' then
    FPending := nil
  else if LStart > 0 then
    FPending := Copy(FPending, LStart, Length(FPending) - LStart);
end;

// ASize is that of the headers and the content
procedure TAWSEventStream.ReadMessage(AStart, AHeaderSize, ASize: Integer);
const
  // By type: true, false, byte, short, integer, long, bytes, text, time, GUID.
  // -1: the size is in front of it
  SIZES: array[0..9] of Integer = (0, 0, 1, 2, 4, 8, -1, -1, 8, 16);
  TEXT = 7;
var
  LAt, LEnd, LLength: Integer;
  LType: Byte;
  LName, LValue, LKind, LEvent, LError, LMessage, LContent: string;

  function Take(ACount: Integer): Integer;
  begin
    Result := LAt;
    Inc(LAt, ACount);
    if LAt > LEnd then
      raise EBedrockError.Create('');
  end;

begin
  LAt := AStart;
  LEnd := AStart + AHeaderSize;
  try
    while LAt < LEnd do
    begin
      LLength := FPending[Take(1)];
      LName := TEncoding.UTF8.GetString(FPending, Take(LLength), LLength);
      LType := FPending[Take(1)];
      if LType > High(SIZES) then
        raise EBedrockError.Create('');
      LLength := SIZES[LType];
      if LLength < 0 then
      begin
        Take(2);
        LLength := FPending[LAt - 2] shl 8 or FPending[LAt - 1];
      end;
      LValue := '';
      Take(LLength);
      if LType = TEXT then
        LValue := TEncoding.UTF8.GetString(FPending, LAt - LLength, LLength);
      if LName = ':message-type' then
        LKind := LValue
      else if LName = ':event-type' then
        LEvent := LValue
      else if (LName = ':exception-type') or (LName = ':error-code') then
        LError := LValue
      else if LName = ':error-message' then
        LMessage := LValue;
    end;
    LContent := TEncoding.UTF8.GetString(FPending, LEnd, ASize - AHeaderSize);
  except
    on E: Exception do
    begin
      FProblem := 'The reply could not be read';
      Exit;
    end;
  end;

  if (LKind = 'exception') or (LKind = 'error') then
  begin
    FProblemType := LError;
    if LMessage = '' then
      LMessage := LError;
    if LMessage = '' then
      LMessage := 'Bedrock broke off the reply';
    FProblem := ApiErrorMessage(LContent, LMessage);
  end
  else
    DoFrame(LEvent, LContent);
end;

procedure TAWSEventStream.Flush;
begin
  if Length(FPending) = 0 then
    Exit;
  if FPending[0] > 1 then
  try
    FOtherText := TEncoding.UTF8.GetString(FPending);
  except
    on EEncodingError do
      FOtherText := TEncoding.ANSI.GetString(FPending);
  end
  else if FProblem = '' then
    FProblem := 'The reply broke off';
  FPending := nil;
end;

{ TBedrockBlocksMessage }

constructor TBedrockBlocksMessage.Create(const ARole: string; ABlocks: TJSONArray);
var
  I: Integer;
  LText: string;
begin
  inherited Create;
  Role := ARole;
  FBlocks := ABlocks.Clone as TJSONArray;
  for I := FBlocks.Count - 1 downto 0 do
    if FBlocks.Items[I].TryGetValue<string>('text', LText) and (LText.Trim = '') then
      FBlocks.Remove(I).Free;
end;

destructor TBedrockBlocksMessage.Destroy;
begin
  FBlocks.Free;
  inherited;
end;

function TBedrockBlocksMessage.AsJSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('role', Role);
  Result.AddPair('content', FBlocks.Clone as TJSONArray);
end;

{ TBedrockFunctionRegistry }

function TBedrockFunctionRegistry.ExtractArguments(const AJSONObject: TJSONObject): TJSONObject;
var
  LInput: TJSONObject;
begin
  if not AJSONObject.TryGetValue<TJSONObject>('input', LInput) then
    raise ELLMFunctionError.Create('Invalid JSON: "input" field is missing or not a valid JSON object');
  Result := LInput.Clone as TJSONObject;
end;

function TBedrockFunctionRegistry.GetAvailableFunctionsJSON(UseStrict: Boolean): TJSONArray;
var
  LFunction: TFunctionDescription;
  LSpec: TJSONObject;
begin
  Result := TJSONArray.Create;
  for LFunction in FMethods.Values do
  begin
    LSpec := TJSONObject.Create;
    Result.AddElement(TJSONObject.Create.AddPair('toolSpec', LSpec));
    LSpec.AddPair('name', LFunction.Name);
    if LFunction.Description <> '' then // may not be empty
      LSpec.AddPair('description', LFunction.Description);
    LSpec.AddPair('inputSchema', TJSONObject.Create.AddPair('json', LFunction.Parameters.Clone as TJSONObject));
    if UseStrict then
      LSpec.AddPair('strict', TJSONBool.Create(True));
  end;
end;

{ --- What is the same for streamed and whole replies --- }

// Bedrock's inputTokens leaves out what was read from or written to the cache
function ReadUsage(AReply: TJSONObject): TTokenUsage;
var
  LUsage: TJSONObject;
begin
  Result := Default(TTokenUsage);
  Result.Requests := 1;
  if not AReply.TryGetValue<TJSONObject>('usage', LUsage) then
    Exit;
  Result.CachedTokens := LUsage.GetValue<Int64>('cacheReadInputTokens', 0);
  Result.CacheWriteTokens := LUsage.GetValue<Int64>('cacheWriteInputTokens', 0);
  Result.InputTokens := LUsage.GetValue<Int64>('inputTokens', 0) + Result.CachedTokens + Result.CacheWriteTokens;
  Result.OutputTokens := LUsage.GetValue<Int64>('outputTokens', 0);
end;

// The blocks as they would have come in a whole reply
function JoinParts(const AParts: TArray<TPart>): TJSONArray;
var
  LPart: TPart;
  LBlock, LInner: TJSONObject;
  LInput: TJSONValue;
begin
  Result := TJSONArray.Create;
  try
    for LPart in AParts do
    begin
      LBlock := TJSONObject.Create;
      Result.AddElement(LBlock);
      LInner := TJSONObject.Create;
      case LPart.Kind of
        pkText:
          begin
            LInner.Free;
            LBlock.AddPair('text', LPart.Text);
          end;
        pkReasoning:
          begin
            LBlock.AddPair('reasoningContent', TJSONObject.Create.AddPair('reasoningText', LInner));
            LInner.AddPair('text', LPart.Text);
            if LPart.Signature <> '' then
              LInner.AddPair('signature', LPart.Signature);
          end;
        pkRedacted:
          begin
            LBlock.AddPair('reasoningContent', LInner);
            LInner.AddPair('redactedContent', TNetEncoding.Base64String.EncodeBytesToString(LPart.Data));
          end;
        pkTool:
          begin
            LBlock.AddPair('toolUse', LInner);
            LInner.AddPair('toolUseId', LPart.Id);
            LInner.AddPair('name', LPart.Name);
            if LPart.Text.Trim = '' then
              LInput := TJSONObject.Create
            else
              LInput := TJSONObject.ParseJSONValue(LPart.Text);
            if not (LInput is TJSONObject) then
            begin
              LInput.Free;
              raise EBedrockError.Create('Bedrock sent tool input that is not a JSON object');
            end;
            LInner.AddPair('input', LInput);
          end;
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

{ TBedrock }

constructor TBedrock.Create(const APIKey, ARegion: string);
var
  LChar: Char;
  LDomain: string;
begin
  inherited Create(APIKey);
  FFunctions := NewFunctionRegistry;
  FRegion := ARegion.Trim.ToLower;
  if FRegion = '' then
    FRegion := DEFAULT_BEDROCK_REGION;
  // It becomes part of the address that the key is sent to
  for LChar in FRegion do
    if not CharInSet(LChar, ['a'..'z', '0'..'9', '-']) then
      raise EBedrockError.Create(Format('"%s" is not an AWS region', [ARegion]));
  LDomain := FRegion + '.amazonaws.com';
  FBaseURL := 'https://bedrock-runtime.' + LDomain;
  FControlURL := 'https://bedrock.' + LDomain;
end;

destructor TBedrock.Destroy;
begin
  FreeAndNil(FFunctions);
  inherited;
end;

class function TBedrock.FunctionRegistryClass: TFunctionRegistryClass;
begin
  Result := TBedrockFunctionRegistry;
end;

class function TBedrock.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

class function TBedrock.SupportsDocuments: Boolean;
begin
  Result := True;
end;

// What Bedrock calls a kind of document, or ''
function DocumentFormat(const AMimeType: string): string;
const
  FORMATS: array[0..5, 0..1] of string = (
    (MIME_PDF, 'pdf'),
    ('application/msword', 'doc'),
    ('application/vnd.openxmlformats-officedocument.wordprocessingml.document', 'docx'),
    ('application/vnd.ms-excel', 'xls'),
    ('application/vnd.openxmlformats-officedocument.spreadsheetml.sheet', 'xlsx'),
    ('text/html', 'html'));
var
  I: Integer;
begin
  Result := '';
  for I := Low(FORMATS) to High(FORMATS) do
    if SameText(AMimeType, FORMATS[I, 0]) then
      Result := FORMATS[I, 1];
end;

class function TBedrock.DocumentProblem(AAttachment: TChatAttachment): string;
begin
  Result := inherited DocumentProblem(AAttachment);
  if (Result <> '') or AAttachment.IsTextDocument then
    Exit;
  if AAttachment.data.IsEmpty then
    Result := 'Bedrock does not download documents. Attach the file itself'
  else if DocumentFormat(AAttachment.mimeType) = '' then
    Result := 'Bedrock accepts PDF, Word, Excel and plain text files. Convert it to PDF first';
end;

function IsNova(const AModel: string): Boolean;
begin
  Result := AModel.Contains('amazon.nova');
end;

function IsClaude(const AModel: string): Boolean;
begin
  Result := AModel.Contains('anthropic.claude');
end;

// Up to Claude 4.6, such as anthropic.claude-haiku-4-5-20251001-v1:0
function IsOldClaude(const AModel: string): Boolean;
var
  LParts: TArray<string>;
  I: Integer;
begin
  if not IsClaude(AModel) then
    Exit(False);
  LParts := AModel.Substring(AModel.IndexOf('anthropic.claude')).Split(['-', ':']);
  // The first number is the version. A date may follow it.
  for I := 1 to High(LParts) do
    if StrToIntDef(LParts[I], -1) >= 0 then
      Exit((LParts[I].ToInteger < 4) or ((LParts[I] = '4') and
        ((I = High(LParts)) or (StrToIntDef(LParts[I + 1], 0) <= 6) or (LParts[I + 1].Length = 8))));
  Result := True; // claude-v2 and claude-instant-v1
end;

function TBedrock.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  case ASetting of
    csTemperature, csTopP, csTopK:
      // https://docs.aws.amazon.com/bedrock/latest/userguide/model-card-anthropic-claude-opus-4-7.html
      if IsClaude(AModel) and not IsOldClaude(AModel) then
        Result := 'Claude does not take it any more'
      else if (ASetting = csTopK) and not IsClaude(AModel) and not IsNova(AModel) then
        Result := 'Bedrock has no such setting for this model';
    csSeed, csN, csPresencePenalty, csFrequencyPenalty, csUser, csStore:
      Result := 'Bedrock has no such setting';
    csJsonMode:
      Result := 'Bedrock needs a class to describe the JSON: use structured output';
  end;
end;

// Names have few characters to choose from, and each may be used only once
function DocumentName(const AFileName: string; AUsed: TStrings): string;
var
  LChar: Char;
  LBase: string;
  LNumber: Integer;
begin
  LBase := '';
  for LChar in ChangeFileExt(AFileName, '') do
    if CharInSet(LChar, ['a'..'z', 'A'..'Z', '0'..'9', '-', '(', ')', '[', ']']) then
      LBase := LBase + LChar
    else if (LBase <> '') and not LBase.EndsWith(' ') then
      LBase := LBase + ' ';
  LBase := LBase.Substring(0, 190).Trim;
  if LBase = '' then
    LBase := 'Document';
  Result := LBase;
  LNumber := 1;
  while AUsed.IndexOf(Result) >= 0 do
  begin
    Inc(LNumber);
    Result := LBase + ' (' + LNumber.ToString + ')';
  end;
  AUsed.Add(Result);
end;

function TBedrock.AttachmentBlock(AAttachment: TChatAttachment; ADocumentNames: TStrings): TJSONObject;
var
  LInner: TJSONObject;
  LFormat, LKind: string;
begin
  if AAttachment.Kind = cakDocument then
  begin
    CheckDocument(AAttachment);
    if AAttachment.IsTextDocument then
      Exit(TJSONObject.Create.AddPair('text', AAttachment.AsTextBlock));
    LKind := 'document';
    LFormat := DocumentFormat(AAttachment.mimeType);
  end
  else
  begin
    if AAttachment.data = '' then
      raise EBedrockError.Create('Bedrock does not download pictures. Attach the picture itself');
    LKind := 'image';
    LFormat := AAttachment.mimeType.ToLower.Replace('image/', '');
    if LFormat = 'jpg' then
      LFormat := 'jpeg';
    if (LFormat <> 'png') and (LFormat <> 'jpeg') and (LFormat <> 'gif') and (LFormat <> 'webp') then
      raise EBedrockError.Create(Format('Bedrock accepts PNG, JPEG, GIF and WebP pictures, not %s', [AAttachment.mimeType]));
  end;
  LInner := TJSONObject.Create;
  Result := TJSONObject.Create.AddPair(LKind, LInner);
  LInner.AddPair('format', LFormat);
  if LKind = 'document' then
    LInner.AddPair('name', DocumentName(AAttachment.FileName, ADocumentNames));
  LInner.AddPair('source', TJSONObject.Create.AddPair('bytes', AAttachment.data));
end;

function TBedrock.MessageBlocks(AMessage: TChatMessage; ADocumentNames: TStrings): TJSONArray;
var
  LAttachment: TChatAttachment;
  LHasDocument: Boolean;
  LText: string;
begin
  if AMessage is TBedrockBlocksMessage then
    Exit(TBedrockBlocksMessage(AMessage).FBlocks.Clone as TJSONArray);
  Result := TJSONArray.Create;
  try
    LHasDocument := False;
    if AMessage is TChatVisionMessage then
      for LAttachment in TChatVisionMessage(AMessage).Attachments do
      begin
        Result.AddElement(AttachmentBlock(LAttachment, ADocumentNames));
        LHasDocument := LHasDocument or ((LAttachment.Kind = cakDocument) and not LAttachment.IsTextDocument);
      end;
    LText := AMessage.Content;
    if (LText.Trim = '') and LHasDocument then
      LText := 'This is a document.'; // one cannot go without text
    if LText.Trim <> '' then // nor may text be empty
      Result.AddElement(TJSONObject.Create.AddPair('text', LText));
  except
    Result.Free;
    raise;
  end;
end;

function TBedrock.BuildRequestBodyJSON(var AChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TJSONObject;
var
  LMessages, LSystem, LBlocks, LContent: TJSONArray;
  LMessage: TChatMessage;
  LRole, LLastRole: string;
  LInference, LSchema, LJSONSchema: TJSONObject;
  LNames: TStringList;
begin
  if AChatConfig.model = '' then
    AChatConfig.model := DEFAULT_MODEL_BEDROCK;
  LNames := TStringList.Create; // ignores case, which is safer here
  LSystem := TJSONArray.Create;
  Result := TJSONObject.Create;
  try
    LMessages := TJSONArray.Create;
    Result.AddPair('messages', LMessages);
    LContent := nil;
    LLastRole := '';
    for LMessage in AMessages do
    begin
      LRole := LMessage.Role.ToLower;
      if (LRole = 'system') or (LRole = 'developer') then
      begin
        if LMessage.Content.Trim <> '' then
          LSystem.AddElement(TJSONObject.Create.AddPair('text', LMessage.Content));
        Continue;
      end;
      if LRole <> 'assistant' then
        LRole := 'user';
      LBlocks := MessageBlocks(LMessage, LNames);
      try
        if LBlocks.Count = 0 then
          Continue;
        // Many models want the roles to take turns
        if LRole <> LLastRole then
        begin
          LContent := TJSONArray.Create;
          LMessages.AddElement(TJSONObject.Create.AddPair('role', LRole).AddPair('content', LContent));
          LLastRole := LRole;
        end;
        while LBlocks.Count > 0 do
          LContent.AddElement(LBlocks.Remove(0));
      finally
        LBlocks.Free;
      end;
    end;

    LogUnusedSettings(AChatConfig);
    LInference := TJSONObject.Create;
    Result.AddPair('inferenceConfig', LInference);
    if AChatConfig.max_tokens > 0 then
      LInference.AddPair('maxTokens', TJSONNumber.Create(AChatConfig.max_tokens));
    if UseSetting(csTemperature, AChatConfig) then
      LInference.AddPair('temperature', TJSONNumber.Create(AChatConfig.temperature));
    if UseSetting(csTopP, AChatConfig) then
      if IsClaude(AChatConfig.model) and UseSetting(csTemperature, AChatConfig) then
        Log('top_p was not sent: Claude takes either temperature or top_p, not both')
      else
        LInference.AddPair('topP', TJSONNumber.Create(AChatConfig.top_p));
    if UseSetting(csStop, AChatConfig) then
      LInference.AddPair('stopSequences', TJSONArray.Create.Add(AChatConfig.stop));
    // Each maker has its own name for this
    if UseSetting(csTopK, AChatConfig) then
      if IsNova(AChatConfig.model) then
        Result.AddPair('additionalModelRequestFields', TJSONObject.Create.AddPair('inferenceConfig',
          TJSONObject.Create.AddPair('topK', TJSONNumber.Create(Round(AChatConfig.top_k)))))
      else
        Result.AddPair('additionalModelRequestFields',
          TJSONObject.Create.AddPair('top_k', TJSONNumber.Create(Round(AChatConfig.top_k))));

    if Assigned(AChatConfig.ResponseSchema) then
      // Their model cards say that these cannot be held to a schema
      if IsNova(AChatConfig.model) or AChatConfig.model.Contains('meta.llama') then
        LSystem.AddElement(TJSONObject.Create.AddPair('text', SchemaFallbackPrompt(AChatConfig.ResponseSchema)))
      else
      begin
        LJSONSchema := TJSONObject.Create;
        Result.AddPair('outputConfig', TJSONObject.Create.AddPair('textFormat', TJSONObject.Create
          .AddPair('type', 'json_schema')
          .AddPair('structure', TJSONObject.Create.AddPair('jsonSchema', LJSONSchema))));
        if AChatConfig.ResponseSchemaName <> '' then
          LJSONSchema.AddPair('name', AChatConfig.ResponseSchemaName);
        LSchema := BuildSchemaJSON(AChatConfig.ResponseSchema);
        try
          MoveLimitsToDescription(LSchema, ['minimum', 'maximum', 'multipleOf', 'minLength', 'maxLength',
            'minItems', 'maxItems', 'uniqueItems']);
          LJSONSchema.AddPair('schema', LSchema.ToJSON); // as text
        finally
          LSchema.Free;
        end;
      end;

    if LSystem.Count > 0 then
      Result.AddPair('system', LSystem.Clone as TJSONArray);
    if Functions.Count > 0 then
      Result.AddPair('toolConfig', TJSONObject.Create.AddPair('tools', Functions.GetAvailableFunctionsJSON(False)));
    Log(Result.ToJSON);
  except
    Result.Free;
    LSystem.Free;
    LNames.Free;
    raise;
  end;
  LSystem.Free;
  LNames.Free;
end;

procedure TBedrock.CreateRESTClientAndRequest(const ABaseURL: string; out AClient: TRESTClient;
  out ARequest: TRESTRequest; out AResponse: TRESTResponse);
begin
  AClient := TRESTClient.Create(nil);
  ARequest := TRESTRequest.Create(nil);
  AResponse := TRESTResponse.Create(nil);
  AClient.BaseURL := ABaseURL;
  AClient.Accept := 'application/json';
  AClient.AcceptCharset := 'UTF-8';
  ARequest.Client := AClient;
  ARequest.Response := AResponse;
  ARequest.Timeout := REPLY_TIMEOUT;
  ARequest.Params.AddItem('Authorization', 'Bearer ' + FAPIKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);
  NotifyRESTClientCreated(AClient, ARequest);
end;

// A model may be the ARN of an inference profile, with a / in it
function TBedrock.ModelPath(const AModel, AOperation: string): string;
begin
  Result := '/model/' + AModel.Trim.Replace('%', '%25').Replace('/', '%2F').Replace('?', '%3F')
    .Replace('#', '%23').Replace(' ', '%20') + '/' + AOperation;
end;

procedure TBedrock.RaiseError(AStatusCode: Integer; const AErrorType, ABody, AStatusText: string);
var
  LText, LOther: string;
  LValue: TJSONValue;
begin
  LText := ApiErrorMessage(ABody, '');
  if LText = '' then
  begin
    LText := AStatusText;
    LValue := TJSONObject.ParseJSONValue(ABody);
    try
      // Some parts of AWS write it with a capital
      if (LValue is TJSONObject) and LValue.TryGetValue<string>('Message', LOther) and (LOther <> '') then
        LText := LOther;
    finally
      LValue.Free;
    end;
  end;
  // 'ValidationException:http://internal.amazon.com/...'
  raise EBedrockError.CreateFmt((AErrorType + ':').Split([':'])[0], AStatusCode, LText);
end;

// Runs every tool that the model asked for in one turn. That turn and the
// results are added to AMessages together, once all of them have succeeded.
function TBedrock.RunTools(ABlocks: TJSONArray; AMessages: TObjectList<TChatMessage>; var ACalls: TArray<TChatToolCall>): Boolean;
var
  LBlock: TJSONValue;
  LUse, LArguments: TJSONObject;
  LResults: TJSONArray;
  LReturnValue, LInput: string;
begin
  LResults := TJSONArray.Create;
  try
    for LBlock in ABlocks do
      if LBlock.TryGetValue<TJSONObject>('toolUse', LUse) then
      begin
        Functions.InvokeFunction(LUse, LReturnValue);
        if LReturnValue.Trim = '' then
          LReturnValue := '(nothing)'; // text may not be empty
        LResults.AddElement(TJSONObject.Create.AddPair('toolResult', TJSONObject.Create
          .AddPair('toolUseId', LUse.GetValue<string>('toolUseId'))
          .AddPair('content', TJSONArray.Create.Add(TJSONObject.Create.AddPair('text', LReturnValue)))));
        LInput := '{}';
        if LUse.TryGetValue<TJSONObject>('input', LArguments) then
          LInput := LArguments.ToJSON;
        AddToolCall(ACalls, LUse.GetValue<string>('toolUseId'), LUse.GetValue<string>('name'), LInput);
      end;
    Result := LResults.Count > 0;
    if Result then
    begin
      AMessages.Add(TBedrockBlocksMessage.Create('assistant', ABlocks));
      AMessages.Add(TBedrockBlocksMessage.Create('user', LResults));
    end;
  finally
    LResults.Free;
  end;
end;

function TBedrock.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LBody, LReply: TJSONObject;
  LBlocks: TJSONArray;
  LBlock: TJSONValue;
  LText: string;
  LNext: TChatResponse;
begin
  Result := Default(TChatResponse);
  LBody := BuildRequestBodyJSON(ChatConfig, AMessages);
  CreateRESTClientAndRequest(FBaseURL, LClient, LRequest, LResponse);
  try
    LRequest.Method := rmPOST;
    LRequest.Resource := ModelPath(ChatConfig.model, 'converse');
    LRequest.AddBody(LBody.ToJSON, TRESTContentType.ctAPPLICATION_JSON);
    ExecuteRequest(LRequest);
    if LResponse.StatusCode <> 200 then
      RaiseError(LResponse.StatusCode, LResponse.Headers.Values['x-amzn-ErrorType'], LResponse.Content, LResponse.StatusText);

    LReply := JSONReply(LResponse, EBedrockError);
    Log(LReply.ToJSON);
    if not LReply.TryGetValue<TJSONArray>('output.message.content', LBlocks) then
      raise EBedrockError.Create('Invalid response: there is no message in it');
    Result.Model := ChatConfig.model; // the reply does not say
    Result.Log_Id := LResponse.Headers.Values['x-amzn-RequestId'];
    Result.Finish_Reason := LReply.GetValue<string>('stopReason', '');
    Result.Usage := ReadUsage(LReply);
    ReportUsage(Result.Usage);
    for LBlock in LBlocks do
      if LBlock.TryGetValue<string>('text', LText) then
        Result.Content := Result.Content + LText;

    // With any other reason a call may be cut short
    if (Result.Finish_Reason = 'tool_use') and RunTools(LBlocks, AMessages, Result.Tool_Calls) then
    begin
      EnterToolCall;
      try
        LNext := ChatCompletion(ChatConfig, AMessages);
        LNext.Usage := Result.Usage + LNext.Usage;
        LNext.Tool_Calls := Result.Tool_Calls + LNext.Tool_Calls;
        Result := LNext;
      finally
        LeaveToolCall;
      end;
    end;
  finally
    LRequest.Free;
    LResponse.Free;
    LClient.Free;
    LBody.Free;
  end;
end;

function TBedrock.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LHttp: THTTPClient;
  LResponse: IHTTPResponse;
  LBody: TJSONObject;
  LSource: TStringStream;
  LSink: TAWSEventStream;
  LParts: TArray<TPart>;
  LBlocks: TJSONArray;
  LStopReason, LContent: string;
  LUsage: TTokenUsage;
  LNext: TChatResponse;
  LPath: string;
begin
  Result := Default(TChatResponse);
  LUsage := Default(TTokenUsage);
  LUsage.Requests := 1;
  LBlocks := nil;
  LSink := nil;
  LSource := nil;
  LBody := BuildRequestBodyJSON(ChatConfig, AMessages);
  LHttp := THTTPClient.Create;
  try
    LHttp.ConnectionTimeout := 60000;
    LHttp.ResponseTimeout := REPLY_TIMEOUT;
    LSource := TStringStream.Create(LBody.ToJSON, TEncoding.UTF8);
    LPath := FBaseURL + ModelPath(ChatConfig.model, 'converse-stream');

    LSink := TAWSEventStream.Create(
      procedure(const AEventName, AData: string)
      var
        LEvent: TJSONObject;
        LIndex: Integer;
        LText: string;
        LPiece: TJSONObject;
        LPart: ^TPart;
      begin
        LEvent := TJSONObject.ParseJSONValue(AData) as TJSONObject;
        if not Assigned(LEvent) then
          Exit;
        try
          if AEventName = 'messageStop' then
            LStopReason := LEvent.GetValue<string>('stopReason', 'end_turn')
          else if AEventName = 'metadata' then
            LUsage := ReadUsage(LEvent)
          else if (AEventName = 'contentBlockStart') or (AEventName = 'contentBlockDelta') then
          begin
            LIndex := LEvent.GetValue<Integer>('contentBlockIndex', 0);
            if (LIndex < 0) or (LIndex > 10000) then
              Exit;
            // Only tools have a start of their own
            if LIndex > High(LParts) then
              SetLength(LParts, LIndex + 1);
            LPart := @LParts[LIndex];
            if LEvent.TryGetValue<TJSONObject>('start.toolUse', LPiece) then
            begin
              LPart.Kind := pkTool;
              LPart.Id := LPiece.GetValue<string>('toolUseId', '');
              LPart.Name := LPiece.GetValue<string>('name', '');
            end
            else if LEvent.TryGetValue<string>('delta.text', LText) then
            begin
              LPart.Text := LPart.Text + LText;
              LContent := LContent + LText;
              if (LText <> '') and Assigned(AOnChunk) then
                AOnChunk(LText, False);
            end
            else if LEvent.TryGetValue<string>('delta.toolUse.input', LText) then
              LPart.Text := LPart.Text + LText
            else if LEvent.TryGetValue<TJSONObject>('delta.reasoningContent', LPiece) then
            begin
              if LPiece.TryGetValue<string>('redactedContent', LText) then
              begin
                LPart.Kind := pkRedacted;
                LPart.Data := LPart.Data + TNetEncoding.Base64String.DecodeStringToBytes(LText);
              end
              else
              begin
                LPart.Kind := pkReasoning;
                LPart.Text := LPart.Text + LPiece.GetValue<string>('text', '');
                LPart.Signature := LPart.Signature + LPiece.GetValue<string>('signature', '');
              end;
            end;
          end;
        finally
          LEvent.Free;
        end;
      end);

    LResponse := ExecuteStream(LHttp, LSink,
      function: IHTTPRequest
      begin
        Result := LHttp.GetRequest('POST', LPath);
        Result.AddHeader('Authorization', 'Bearer ' + FAPIKey);
        Result.AddHeader('Content-Type', 'application/json');
        Result.AddHeader('Accept', 'application/vnd.amazon.eventstream');
        LSource.Position := 0;
        Result.SourceStream := LSource;
      end);
    LSink.Flush;
    if (LResponse.StatusCode < 200) or (LResponse.StatusCode >= 300) then
      RaiseError(LResponse.StatusCode, LResponse.HeaderValue['x-amzn-ErrorType'], LSink.OtherText, LResponse.StatusText);
    if LSink.Problem <> '' then
      raise EBedrockError.Create(LSink.ProblemType, LSink.Problem);
    LSink.CheckReadable(EBedrockError);
    if LStopReason = '' then
      raise EBedrockError.Create('The reply broke off');
    ReportUsage(LUsage);

    Result.Content := LContent;
    Result.Model := ChatConfig.model;
    Result.Log_Id := LResponse.HeaderValue['x-amzn-RequestId'];
    Result.Finish_Reason := LStopReason;
    Result.Usage := LUsage;

    if LStopReason = 'tool_use' then
    begin
      LBlocks := JoinParts(LParts);
      if RunTools(LBlocks, AMessages, Result.Tool_Calls) then
      begin
        EnterToolCall;
        try
          // This one sends the last chunk
          LNext := ChatCompletionStream(ChatConfig, AMessages, AOnChunk);
          LNext.Usage := Result.Usage + LNext.Usage;
          LNext.Tool_Calls := Result.Tool_Calls + LNext.Tool_Calls;
          Exit(LNext);
        finally
          LeaveToolCall;
        end;
      end;
    end;
    if Assigned(AOnChunk) then
      AOnChunk('', True);
  finally
    LBlocks.Free;
    LSink.Free;
    LSource.Free;
    LHttp.Free;
    LBody.Free;
  end;
end;

function TBedrock.Completion(const AQuestion, AModel: string): string;
var
  LSettings: TChatSettings;
  LMessages: TObjectList<TChatMessage>;
  LMessage: TChatMessage;
begin
  LSettings.model := AModel;
  LMessages := TObjectList<TChatMessage>.Create;
  try
    LMessage := TChatMessage.Create;
    LMessages.Add(LMessage);
    LMessage.Role := 'user';
    LMessage.Content := AQuestion;
    Result := ChatCompletion(LSettings, LMessages).Content;
  finally
    LMessages.Free;
  end;
end;

{ --- The list of models --- }

function TBedrock.GetJSON(const AResource: string; const AQuery: TArray<string>): TJSONObject;
var
  LClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LItem: string;
begin
  CreateRESTClientAndRequest(FControlURL, LClient, LRequest, LResponse);
  try
    LRequest.Method := rmGET;
    LRequest.Resource := AResource;
    for LItem in AQuery do
      LRequest.AddParameter(LItem.Substring(0, LItem.IndexOf('=')), LItem.Substring(LItem.IndexOf('=') + 1), pkQUERY);
    ExecuteRequest(LRequest);
    if LResponse.StatusCode <> 200 then
      RaiseError(LResponse.StatusCode, LResponse.Headers.Values['x-amzn-ErrorType'], LResponse.Content, LResponse.StatusText);
    Result := JSONReply(LResponse, EBedrockError).Clone as TJSONObject;
  finally
    LRequest.Free;
    LResponse.Free;
    LClient.Free;
  end;
end;

// Many models can only be used through an inference profile, which has an id of
// its own, such as us.anthropic.claude-haiku-5-5. So the list has the profiles,
// and the models that work without one.
function TBedrock.GetModelInfo: TObjectList<TBaseModelInfo>;

  function Has(AModel: TJSONValue; const AList, AValue: string): Boolean;
  var
    LList: TJSONArray;
    LItem: TJSONValue;
  begin
    Result := False;
    if AModel.TryGetValue<TJSONArray>(AList, LList) then
      for LItem in LList do
        Result := Result or SameText(LItem.Value, AValue);
  end;

  procedure Add(const AId, AVersion: string);
  var
    LInfo: TBaseModelInfo;
  begin
    LInfo := TBaseModelInfo.Create;
    FModelInfo.Add(LInfo);
    LInfo.modelName := AId;
    LInfo.version := AVersion;
  end;

var
  LReply: TJSONObject;
  LList, LModels: TJSONArray;
  LItem: TJSONValue;
  LChats: TStringList;
  LId, LNext: string;
  LQuery: TArray<string>;
begin
  Result := FModelInfo;
  if FModelInfo.Count > 0 then
    Exit;
  LReply := nil;
  LChats := TStringList.Create;
  try
    try
      LReply := GetJSON('/foundation-models', ['byOutputModality=TEXT']);
      if LReply.TryGetValue<TJSONArray>('modelSummaries', LList) then
        for LItem in LList do
          if Has(LItem, 'inputModalities', 'TEXT') then
          begin
            LId := LItem.GetValue<string>('modelId');
            LChats.Add(LId);
            if Has(LItem, 'inferenceTypesSupported', 'ON_DEMAND') then
              Add(LId, LItem.GetValue<string>('modelLifecycle.startOfLifeTime', ''));
          end;

      LNext := '';
      repeat
        FreeAndNil(LReply);
        LQuery := ['maxResults=1000'];
        if LNext <> '' then
          LQuery := LQuery + ['nextToken=' + LNext];
        LReply := GetJSON('/inference-profiles', LQuery);
        LNext := LReply.GetValue<string>('nextToken', '');
        if LReply.TryGetValue<TJSONArray>('inferenceProfileSummaries', LList) then
          for LItem in LList do
          begin
            // arn:aws:bedrock:us-east-1::foundation-model/<id of the model>
            LId := '';
            if LItem.TryGetValue<TJSONArray>('models', LModels) and (LModels.Count > 0) then
              LId := LModels.Items[0].GetValue<string>('modelArn', '');
            LId := LId.Substring(LId.IndexOf('/') + 1);
            if LChats.IndexOf(LId) < 0 then
              Continue; // makes pictures or sound, or embeddings
            if SameText(LItem.GetValue<string>('type', ''), 'APPLICATION') then
              LId := LItem.GetValue<string>('inferenceProfileArn')
            else
              LId := LItem.GetValue<string>('inferenceProfileId');
            Add(LId, LItem.GetValue<string>('updatedAt', ''));
          end;
      until LNext = '';
    except
      FModelInfo.Clear; // half a list would be taken for all of it
      raise;
    end;
  finally
    LChats.Free;
    LReply.Free;
  end;
end;

initialization
  FillCrcTable;

end.
