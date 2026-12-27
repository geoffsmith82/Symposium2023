unit uLLM.Google.Gemini;

interface

uses
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.Generics.Collections,
  System.StrUtils,
  System.Rtti,
  System.Net.HttpClient,
  REST.Client,
  REST.Types,
  NetEncoding,
  uLLM,
  uLLM.OpenAICompatible,
  uLLM.Functions,
  uAttributes;

type
  // --- Forward Declarations ---
  TGeminiFunctionRegistry = class;

  // --- Gemini Specific Error ---
  EGeminiError = class(ELLMException);

  // --- Helper Records for Gemini API Structures ---


  // One turn of the tool loop as Gemini 'parts': either the model's own parts,
  // which must be sent back exactly as received (they carry the thought
  // signatures and call ids), or the functionResponse parts that answer them.
  TGeminiPartsMessage = class(TChatMessage)
  private
    FParts: TJSONArray;
  public
    // Keeps its own copy of AParts
    constructor Create(const ARole: string; AParts: TJSONArray);
    destructor Destroy; override;
    function AsJSON: TJSONObject; override;
    property Parts: TJSONArray read FParts;
  end;

  TGeminiPart = record
    Text: string;
    // For inlineData (images):
    MimeType: string;
    Data: string; // Assumed to be Base64 encoded data provided by TChatAttachment
    FileUri: string; // A public https address, for Gemini to fetch itself
    class function FromText(AText: string): TGeminiPart; static;
    class function FromAttachment(AAttachment: TChatAttachment): TGeminiPart; static; // Helper for images
  end;

  TGeminiContent = record
    Parts: TArray<TGeminiPart>;
    Role: string; // 'user', 'model', or 'tool'
  end;

  TGeminiCandidate = record
    Content: TGeminiContent;
    FinishReason: string; // e.g., "STOP", "MAX_TOKENS", "SAFETY", "RECITATION", "FUNCTION_CALL"
    SafetyRatings: TJSONArray; // Placeholder, structure depends on API details
    TokenCount: Cardinal; // Often found in usageMetadata instead
    UsageMetadata: TGeminiUsageMetadata; // Added based on API structure
  end;

  // --- Gemini Function Registry ---
  TGeminiFunctionRegistry = class(TFunctionRegistry)
  protected
    // Gemini's OpenAPI-style Schema rejects additionalProperties
    function EmitAdditionalProperties: Boolean; override;
    // The tool loop hands the arguments over in "input" as an object
    function ExtractArguments(const AJSONObject: TJSONObject): TJSONObject; override;
  public
    // Override to generate Gemini-specific function declaration JSON
    function GetAvailableFunctionsJSON(UseStrict: Boolean = False): TJSONArray; override;
  end;

  // --- Main Gemini LLM Class ---
  TGemini = class(TBaseLLM)
  private
    FBaseURL: string;
    FAPIVersion: string;
    procedure FetchModelInfo;
    function ConvertMessagesToGeminiContent(const AMessages: TObjectList<TChatMessage>): TJSONArray;
    procedure ParseGeminiResponse(const AJsonResponse: TJSONObject; out AChatResponse: TChatResponse; AParts: TJSONArray);
    class function FunctionRegistryClass: TFunctionRegistryClass; override;
    function RunTools(AParts: TJSONArray; ACurrent, AOwned: TObjectList<TChatMessage>): Boolean;
    procedure HandleErrorResponse(AResponse: TRESTResponse);
    procedure CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse; const AModel: string);
  protected
    function BuildJSONRequestBody(const AChatConfig: TChatSettings; const AMessages: TObjectList<TChatMessage>): TJSONObject; virtual;
    function GetModelInfo: TObjectList<TBaseModelInfo>; override;
    property APIKey: string read FAPIKey write FAPIKey;
  public
    constructor Create(const AAPIKey: string);
    destructor Destroy; override;
    function ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse; override;
    // Server-side SSE streaming via streamGenerateContent. Falls back to the
    // non-streaming path when functions are registered.
    function ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse; override;
    function Completion(const AQuestion, AModel: string): string; override;
    class function SupportsStructuredOutput: Boolean; override;
    function SettingProblem(ASetting: TChatSetting; const AModel: string): string; override;
    // PDF files, as data or by address. Google also lists Office files, but
    // does not say which models read them through generateContent.
    class function SupportsDocuments: Boolean; override;
  published
    property BaseURL: string read FBaseURL write FBaseURL;
    property APIVersion: string read FAPIVersion write FAPIVersion;
  end;

implementation

uses
  System.IOUtils,
  System.Net.Mime; // Needed for TNetEncoding

// True from that version of Gemini, and for names without a version, such as
// gemini-flash-latest
function GeminiSince(const AModel: string; AMajor, AMinor: Integer): Boolean;
var
  LStart, LEnd: Integer;
  LParts: TArray<string>;
  LMajor, LMinor: Integer;
begin
  if AModel.IsEmpty then
    Exit(GeminiSince(DEFAULT_MODEL_GEMINI, AMajor, AMinor));
  LStart := AModel.IndexOf('gemini-');
  if LStart < 0 then
    Exit(False); // Gemma and others
  Inc(LStart, Length('gemini-'));
  LEnd := LStart;
  while (LEnd < AModel.Length) and CharInSet(AModel.Chars[LEnd], ['0'..'9', '.']) do
    Inc(LEnd);
  if LEnd = LStart then
    Exit(True);
  LParts := AModel.Substring(LStart, LEnd - LStart).Split(['.']);
  LMajor := StrToIntDef(LParts[0], 0);
  LMinor := 0;
  if Length(LParts) > 1 then
    LMinor := StrToIntDef(LParts[1], 0);
  Result := (LMajor > AMajor) or ((LMajor = AMajor) and (LMinor >= AMinor));
end;

// --- TGeminiPart ---
class function TGeminiPart.FromText(AText: string): TGeminiPart;
begin
  Result := Default(TGeminiPart); // Initialize all fields
  Result.Text := AText;
end;

class function TGeminiPart.FromAttachment(AAttachment: TChatAttachment): TGeminiPart;
var
  LBytes: TBytes;
  LMimeType: string;
  k : TMimeTypes.TKind;
begin
   Result := Default(TGeminiPart);
   if not AAttachment.data.IsEmpty then // Prefer direct data
   begin
     Result.MimeType := AAttachment.mimeType;
     Result.Data := AAttachment.data; // Assume already Base64
   end
   else if not AAttachment.url.IsEmpty then // Handle URL if data not present (requires fetch/convert)
   begin
     if AAttachment.url.StartsWith('http://', True) or AAttachment.url.StartsWith('https://', True) then
     begin
       Result.FileUri := AAttachment.url;
       Result.MimeType := AAttachment.mimeType;
       if Result.MimeType.IsEmpty and
          (TMimeTypes.Default.GetFileInfo(AAttachment.url.Split(['?', '#'])[0], LMimeType, k)) then
         Result.MimeType := LMimeType;
     end
     else if TFile.Exists(AAttachment.url) then
     begin
        Result.MimeType := AAttachment.mimeType;
        if Result.MimeType.IsEmpty and TMimeTypes.Default.GetFileInfo(AAttachment.url, LMimeType, k) then
          Result.MimeType := LMimeType;
        LBytes := TFile.ReadAllBytes(AAttachment.url);
        // Base64String: the plain encoder breaks the text into lines
        Result.Data := TNetEncoding.Base64String.EncodeBytesToString(LBytes);
     end;
   end;
end;

// --- TGeminiPartsMessage ---
constructor TGeminiPartsMessage.Create(const ARole: string; AParts: TJSONArray);
begin
  inherited Create;
  Role := ARole;
  FParts := AParts.Clone as TJSONArray;
end;

destructor TGeminiPartsMessage.Destroy;
begin
  FParts.Free;
  inherited;
end;

function TGeminiPartsMessage.AsJSON: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('role', Role);
  Result.AddPair('parts', FParts.Clone as TJSONArray);
end;

// functionResponse.response has to be an object
function ToolResultAsObject(const AResult: string): TJSONObject;
var
  LParsed: TJSONValue;
begin
  LParsed := TJSONObject.ParseJSONValue(AResult);
  if LParsed is TJSONObject then
    Exit(TJSONObject(LParsed));
  if not Assigned(LParsed) then
    LParsed := TJSONString.Create(AResult);
  Result := TJSONObject.Create;
  Result.AddPair('result', LParsed);
end;

// --- TGeminiFunctionRegistry ---

function TGeminiFunctionRegistry.EmitAdditionalProperties: Boolean;
begin
  Result := False;
end;

function TGeminiFunctionRegistry.ExtractArguments(const AJSONObject: TJSONObject): TJSONObject;
var
  LInput: TJSONObject;
begin
  if not AJSONObject.TryGetValue<TJSONObject>('input', LInput) then
    raise ELLMFunctionError.Create('Invalid JSON: "input" field is missing or not a valid JSON object');
  Result := LInput.Clone as TJSONObject;
end;

function TGeminiFunctionRegistry.GetAvailableFunctionsJSON(UseStrict: Boolean): TJSONArray;
var
  FuncDeclarationsArray: TJSONArray;
  FuncDesc: TFunctionDescription;
  FunctionDeclObject: TJSONObject;
  functionName: string;
  functionArray: TArray<string>;
begin
  // Gemini expects an array containing one object, which has a "functionDeclarations" array.
  Result := TJSONArray.Create;
  FuncDeclarationsArray := TJSONArray.Create;

  functionArray := FMethods.Keys.ToArray;

  for functionName in functionArray do
  begin
    if FMethods.TryGetValue(functionName, FuncDesc) then
    begin
      FunctionDeclObject := TJSONObject.Create;
      try
        FunctionDeclObject.AddPair('name', FuncDesc.Name);
        FunctionDeclObject.AddPair('description', FuncDesc.Description);
        // Gemini expects parameters directly in the 'parameters' field using OpenAPI schema
        FunctionDeclObject.AddPair('parameters', FuncDesc.Parameters.Clone as TJSONObject);

        FuncDeclarationsArray.AddElement(FunctionDeclObject);
      except
        FreeAndNil(FunctionDeclObject);
        raise;
      end;
    end;
  end;

  // Wrap the declarations array in the final structure
  if FuncDeclarationsArray.Count > 0 then
  begin
    var ToolsWrapperObject := TJSONObject.Create;
    ToolsWrapperObject.AddPair('functionDeclarations', FuncDeclarationsArray);
    Result.AddElement(ToolsWrapperObject);
  end
  else
    FreeAndNil(FuncDeclarationsArray); // Nothing to add

end;


// --- TGemini ---
class function TGemini.FunctionRegistryClass: TFunctionRegistryClass;
begin
  Result := TGeminiFunctionRegistry;
end;

constructor TGemini.Create(const AAPIKey: string);
begin
  inherited Create(AAPIKey);
  FBaseURL := 'https://generativelanguage.googleapis.com';
  FAPIVersion := 'v1beta';
  FFunctions := NewFunctionRegistry;
end;

destructor TGemini.Destroy;
begin
  FreeAndNil(FFunctions);
  inherited;
end;

procedure TGemini.FetchModelInfo;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LBaseJSONObject: TJSONObject;
  LJSONArray: TJSONArray;
  LJSONModel: TJSONObject;
  LModelObj: TBaseModelInfo;
  LPageToken: string;
  i: Integer;
begin
  FModelInfo.Clear;
  LPageToken := '';
  repeat
    CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse, ''); // Model irrelevant for listing
    try
      LRESTRequest.Resource := Format('/%s/models', [FAPIVersion]);
      LRESTRequest.Method := rmGET;
      LRESTRequest.AddParameter('key', FAPIKey, pkQUERY);
      LRESTRequest.AddParameter('pageSize', '1000', pkQUERY); // the maximum
      if LPageToken <> '' then
        LRESTRequest.AddParameter('pageToken', LPageToken, pkQUERY);
      LPageToken := '';

      LRESTRequest.Execute;

      if LRESTResponse.StatusCode = 200 then
      begin
        LBaseJSONObject := LRESTResponse.JSONValue as TJSONObject;
        if Assigned(LBaseJSONObject) and LBaseJSONObject.TryGetValue<TJSONArray>('models', LJSONArray) then
        begin
          for i := 0 to LJSONArray.Count - 1 do
          begin
            LJSONModel := LJSONArray.Items[i] as TJSONObject;
            LModelObj := TBaseModelInfo.Create;
            // Model names might be prefixed with "models/"
            LModelObj.modelName := LJSONModel.GetValue<string>('name');
            LModelObj.version := LJSONModel.GetValue<string>('version', ''); // Might not always be present
            FModelInfo.Add(LModelObj);
          end;
          LPageToken := LBaseJSONObject.GetValue<string>('nextPageToken', '');
        end;
      end
      else
        HandleErrorResponse(LRESTResponse);
    finally
      FreeAndNil(LRESTClient);
      FreeAndNil(LRESTRequest);
      FreeAndNil(LRESTResponse);
    end;
  until LPageToken = '';
end;

function TGemini.GetModelInfo: TObjectList<TBaseModelInfo>;
begin
  if FModelInfo.Count = 0 then
    FetchModelInfo;
  Result := FModelInfo;
end;

procedure TGemini.CreateRESTClientAndRequest(out AClient: TRESTClient; out ARequest: TRESTRequest; out AResponse: TRESTResponse; const AModel: string);
begin
  AClient := TRESTClient.Create(nil); // Base URL set later if needed
  ARequest := TRESTRequest.Create(nil);
  AResponse := TRESTResponse.Create(nil);

  AClient.BaseURL := Self.FBaseURL; // Set base URL
  ARequest.Client := AClient;
  ARequest.Response := AResponse;

  // Common headers can be added here if necessary
  // ARequest.Params.AddHeader('Content-Type', 'application/json'); // Added automatically by AddBody(TJSONObject)
  NotifyRESTClientCreated(AClient, ARequest);
end;


procedure TGemini.HandleErrorResponse(AResponse: TRESTResponse);
var
  LErrorJson: TJSONObject;
  LErrorMessage: string;
  LErrorType: string;
begin
  LErrorMessage := AResponse.Content;
  LErrorType := 'HTTP Error ' + AResponse.StatusCode.ToString;
  try
    LErrorJson := AResponse.JSONValue as TJSONObject;
    if Assigned(LErrorJson) and LErrorJson.TryGetValue<TJSONObject>('error', LErrorJson) then
    begin
       LErrorMessage := LErrorJson.GetValue<string>('message', LErrorMessage);
       LErrorType := LErrorJson.GetValue<string>('status', LErrorType);
    end;
  except
    // Ignore JSON parsing errors, use raw content
  end;
  Log('Error: ' + LErrorType + ' - ' + LErrorMessage);
  raise EGeminiError.CreateFmt(LErrorType, AResponse.StatusCode, LErrorMessage);
end;

function TGemini.ConvertMessagesToGeminiContent(const AMessages: TObjectList<TChatMessage>): TJSONArray;
var
  LMessage: TChatMessage;
  LParts: TJSONArray;
  LPart: TJSONObject;
  LSource: TJSONObject;
  LAttachment: TChatAttachment;
  LPartRec: TGeminiPart;
  LRole: string;
begin
  Result := TJSONArray.Create;
  for LMessage in AMessages do
  begin
    if SameText(LMessage.Role, 'system') then
      Continue; // see BuildJSONRequestBody

    if LMessage is TGeminiPartsMessage then
    begin
      Result.AddElement(LMessage.AsJSON);
      Continue;
    end;

    // The only roles are 'user' and 'model'
    if SameText(LMessage.Role, 'assistant') or SameText(LMessage.Role, 'model') then
      LRole := 'model'
    else
      LRole := 'user';

    LParts := TJSONArray.Create;
    if not LMessage.Content.IsEmpty then
      LParts.AddElement(TJSONObject.Create.AddPair('text', LMessage.Content));

    if LMessage is TChatVisionMessage then
      for LAttachment in TChatVisionMessage(LMessage).Attachments do
      begin
        if LAttachment.IsTextDocument then
        begin
          LParts.AddElement(TJSONObject.Create.AddPair('text', LAttachment.AsTextBlock));
          Continue;
        end;
        LPartRec := TGeminiPart.FromAttachment(LAttachment);
        if LPartRec.Data.IsEmpty and LPartRec.FileUri.IsEmpty then
        begin
          Log('Skipping attachment due to missing data: ' + LAttachment.url);
          Continue;
        end;
        LSource := TJSONObject.Create;
        if not LPartRec.MimeType.IsEmpty then
          LSource.AddPair('mimeType', LPartRec.MimeType);
        LPart := TJSONObject.Create;
        LParts.AddElement(LPart);
        if LPartRec.FileUri <> '' then
        begin
          LSource.AddPair('fileUri', LPartRec.FileUri);
          LPart.AddPair('fileData', LSource);
        end
        else
        begin
          LSource.AddPair('data', LPartRec.Data);
          LPart.AddPair('inlineData', LSource);
        end;
      end;

    if LParts.Count > 0 then
      Result.AddElement(TJSONObject.Create.AddPair('role', LRole).AddPair('parts', LParts))
    else
      LParts.Free;
  end;
end;


function TGemini.BuildJSONRequestBody(const AChatConfig: TChatSettings; const AMessages: TObjectList<TChatMessage>): TJSONObject;
var
  LGenerationConfig: TJSONObject;
  LContentsArray: TJSONArray;
  LToolsArray: TJSONArray;
  LSystemParts: TJSONArray;
  LMessage: TChatMessage;
  LAttachment: TChatAttachment;
begin
  // Before anything is created, as this can fail
  for LMessage in AMessages do
    if LMessage is TChatVisionMessage then
      for LAttachment in TChatVisionMessage(LMessage).Attachments do
        if LAttachment.Kind = cakDocument then
          CheckDocument(LAttachment);

  Result := TJSONObject.Create;

  // 1. Convert Messages to Gemini 'contents' format
  LContentsArray := ConvertMessagesToGeminiContent(AMessages);
  Result.AddPair('contents', LContentsArray);

  // The system prompt has its own field; 'contents' has no system role
  LSystemParts := TJSONArray.Create;
  for LMessage in AMessages do
    if SameText(LMessage.Role, 'system') and not LMessage.Content.IsEmpty then
      LSystemParts.AddElement(TJSONObject.Create.AddPair('text', LMessage.Content));
  if LSystemParts.Count > 0 then
    Result.AddPair('systemInstruction', TJSONObject.Create.AddPair('parts', LSystemParts))
  else
    LSystemParts.Free;

  // 2. Add Tools (Function Declarations) if functions are registered
  if Functions.Count > 0 then
  begin
    LToolsArray := Functions.GetAvailableFunctionsJSON; // Use overridden version
    if LToolsArray.Count > 0 then
      Result.AddPair('tools', LToolsArray);
    // Optional: Add tool_config if needed
    // var LToolConfig := TJSONObject.Create;
    // var LFuncCallingConfig := TJSONObject.Create;
    // LFuncCallingConfig.AddPair('mode', 'AUTO'); // Or 'ANY', 'NONE'
    // LToolConfig.AddPair('functionCallingConfig', LFuncCallingConfig);
    // Result.AddPair('toolConfig', LToolConfig);
  end;


  // 3. Add Generation Config
  LGenerationConfig := TJSONObject.Create;
  LogUnusedSettings(AChatConfig);
  if UseSetting(csTemperature, AChatConfig) then
    LGenerationConfig.AddPair('temperature', TJSONNumber.Create(AChatConfig.temperature));
  if UseSetting(csTopP, AChatConfig) then
    LGenerationConfig.AddPair('topP', TJSONNumber.Create(AChatConfig.top_p));
  if UseSetting(csTopK, AChatConfig) then // the API expects an integer
     LGenerationConfig.AddPair('topK', TJSONNumber.Create(Round(AChatConfig.top_k)));
  if AChatConfig.max_tokens > 0 then
    LGenerationConfig.AddPair('maxOutputTokens', TJSONNumber.Create(AChatConfig.max_tokens));

  if UseSetting(csSeed, AChatConfig) then
    LGenerationConfig.AddPair('seed', TJSONNumber.Create(AChatConfig.seed));
  if UseSetting(csStop, AChatConfig) then
    LGenerationConfig.AddPair('stopSequences', TJSONArray.Create.Add(AChatConfig.stop));
  if UseSetting(csPresencePenalty, AChatConfig) then
    LGenerationConfig.AddPair('presencePenalty', TJSONNumber.Create(AChatConfig.presence_penalty));
  if UseSetting(csFrequencyPenalty, AChatConfig) then
    LGenerationConfig.AddPair('frequencyPenalty', TJSONNumber.Create(AChatConfig.frequency_penalty));

  // Native structured output: constrain the response to the requested schema.
  // Gemini's Schema object rejects additionalProperties, so use the
  // non-strict form of the generated schema.
  if Assigned(AChatConfig.ResponseSchema) then
  begin
    LGenerationConfig.AddPair('responseMimeType', 'application/json');
    LGenerationConfig.AddPair('responseSchema', BuildSchemaJSON(AChatConfig.ResponseSchema, False));
  end
  else if AChatConfig.json_mode then
    LGenerationConfig.AddPair('responseMimeType', 'application/json');

  Result.AddPair('generationConfig', LGenerationConfig);

  // 4. Add Safety Settings (Optional)
  // var LSafetySettings := TJSONArray.Create;
  // var LSetting := TJSONObject.Create;
  // LSetting.AddPair('category', 'HARM_CATEGORY_SEXUALLY_EXPLICIT');
  // LSetting.AddPair('threshold', 'BLOCK_NONE');
  // LSafetySettings.AddElement(LSetting);
  // Result.AddPair('safetySettings', LSafetySettings);
  Log(Result.ToJSON);
end;

// Fills AChatResponse, and copies the model's parts to AParts for RunTools.
procedure TGemini.ParseGeminiResponse(const AJsonResponse: TJSONObject; out AChatResponse: TChatResponse; AParts: TJSONArray);
var
  LCandidates: TJSONArray;
  LCandidate: TJSONObject;
  LParts: TJSONArray;
  LPart: TJSONValue;
  LUsage: TJSONObject;
begin
  AChatResponse := Default(TChatResponse);
  AChatResponse.Model := AJsonResponse.GetValue<string>('modelVersion', '');

  if AJsonResponse.TryGetValue<TJSONObject>('usageMetadata', LUsage) then
  begin
    // The total also counts thinking tokens, so it can exceed the sum
    LUsage.TryGetValue('promptTokenCount', AChatResponse.Prompt_Tokens);
    LUsage.TryGetValue('candidatesTokenCount', AChatResponse.Completion_Tokens);
    LUsage.TryGetValue('totalTokenCount', AChatResponse.Total_Tokens);
    AChatResponse.Usage.PromptTokenCount := AChatResponse.Prompt_Tokens;
    AChatResponse.Usage.CandidatesTokenCount := AChatResponse.Completion_Tokens;
    AChatResponse.Usage.TotalTokenCount := AChatResponse.Total_Tokens;
  end;

  if not AJsonResponse.TryGetValue<TJSONArray>('candidates', LCandidates) or (LCandidates.Count = 0) then
  begin
    AChatResponse.Finish_Reason := AJsonResponse.GetValue<string>('promptFeedback.blockReason', '');
    if AChatResponse.Finish_Reason <> '' then
      AChatResponse.Content := 'Prompt blocked: ' + AChatResponse.Finish_Reason
    else
      AChatResponse.Finish_Reason := 'NO_CANDIDATES';
    Exit;
  end;

  LCandidate := LCandidates.Items[0] as TJSONObject;
  AChatResponse.Finish_Reason := LCandidate.GetValue<string>('finishReason', 'UNKNOWN');
  if LCandidate.TryGetValue<TJSONArray>('content.parts', LParts) then
    for LPart in LParts do
    begin
      AChatResponse.Content := AChatResponse.Content + LPart.GetValue<string>('text', '');
      AParts.AddElement(LPart.Clone as TJSONValue);
    end;
end;

// Runs every function the model asked for in one turn, then adds that turn and
// the results to ACurrent as one 'model' and one 'user' message. Parallel
// calls must not be interleaved with their responses. AOwned frees them.
function TGemini.RunTools(AParts: TJSONArray; ACurrent, AOwned: TObjectList<TChatMessage>): Boolean;

  procedure Add(AMessage: TChatMessage);
  begin
    AOwned.Add(AMessage);
    ACurrent.Add(AMessage);
  end;

var
  LPart: TJSONValue;
  LCall, LArgs, LWrapper, LResponse: TJSONObject;
  LResults: TJSONArray;
  LName, LId, LReturnValue: string;
begin
  LResults := TJSONArray.Create;
  try
    for LPart in AParts do
    begin
      if not LPart.TryGetValue<TJSONObject>('functionCall', LCall) then
        Continue;
      LName := LCall.GetValue<string>('name', '');
      LWrapper := TJSONObject.Create;
      try
        LWrapper.AddPair('name', LName);
        if LCall.TryGetValue<TJSONObject>('args', LArgs) then
          LWrapper.AddPair('input', LArgs.Clone as TJSONObject)
        else
          LWrapper.AddPair('input', TJSONObject.Create);
        Functions.InvokeFunction(LWrapper, LReturnValue);
      finally
        LWrapper.Free;
      end;

      LResponse := TJSONObject.Create;
      LResults.AddElement(TJSONObject.Create.AddPair('functionResponse', LResponse));
      LId := LCall.GetValue<string>('id', ''); // Gemini 3 and later
      if LId <> '' then
        LResponse.AddPair('id', LId);
      LResponse.AddPair('name', LName);
      LResponse.AddPair('response', ToolResultAsObject(LReturnValue));
    end;

    Result := LResults.Count > 0;
    if Result then
    begin
      Add(TGeminiPartsMessage.Create('model', AParts));
      Add(TGeminiPartsMessage.Create('user', LResults));
    end;
  finally
    LResults.Free;
  end;
end;

function TGemini.Completion(const AQuestion, AModel: string): string;
var
  LChatConfig: TChatSettings;
  LMessages: TObjectList<TChatMessage>;
  LMsg: TChatMessage;
begin
  LChatConfig := Default(TChatSettings);
  LChatConfig.model := AModel;
  LMessages := TObjectList<TChatMessage>.Create(True);
  try
    LMsg := TChatMessage.Create;
    LMsg.Role := 'user';
    LMsg.Content := AQuestion;
    LMessages.Add(LMsg);
    Result := ChatCompletion(LChatConfig, LMessages).Content;
  finally
    FreeAndNil(LMessages);
  end;
end;

class function TGemini.SupportsDocuments: Boolean;
begin
  Result := True;
end;

// https://ai.google.dev/api/generate-content#generationconfig
function TGemini.SettingProblem(ASetting: TChatSetting; const AModel: string): string;
begin
  Result := inherited SettingProblem(ASetting, AModel);
  case ASetting of
    csTemperature, csTopP, csTopK:
      if GeminiSince(AModel, 3, 6) then
        Result := 'Gemini 3.6 and later ignore it';
    csPresencePenalty, csFrequencyPenalty:
      // Documented, but every model tried on 2026-12-28 refused it:
      // "Penalty is not enabled for this model"
      if GeminiSince(AModel, 3, 0) then
        Result := 'Gemini 3 and later do not support it';
    csN:
      Result := 'only one answer is read from Gemini';
    csUser, csStore:
      Result := 'Gemini has no such setting';
  end;
end;

class function TGemini.SupportsStructuredOutput: Boolean;
begin
  Result := True;
end;

function TGemini.ChatCompletionStream(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>; AOnChunk: TOnChatChunk): TChatResponse;
var
  LHttp: THTTPClient;
  LResp: IHTTPResponse;
  LBody: TJSONObject;
  LReqStream: TStringStream;
  LSink: TSSEParserStream;
  LUrl: string;
  LContent: string;
  LModel: string;
  LFinish: string;
  LPromptTokens: Cardinal;
  LCompletionTokens: Cardinal;
  LTotalTokens: Cardinal;
  // Everything the model sent, for replaying the turn after a function call
  LAllParts: TJSONArray;
  LOwned: TObjectList<TChatMessage>;
  LCombined: TObjectList<TChatMessage>;
  LMsgIter: TChatMessage;
begin
  Result := Default(TChatResponse);
  if ChatConfig.model.IsEmpty then
    ChatConfig.model := DEFAULT_MODEL_GEMINI;
  LContent := '';
  LModel := ChatConfig.model;
  LFinish := '';
  LPromptTokens := 0;
  LCompletionTokens := 0;
  LTotalTokens := 0;

  LBody := BuildJSONRequestBody(ChatConfig, AMessages);

  LSink := nil;
  LReqStream := nil;
  LAllParts := TJSONArray.Create;
  LHttp := THTTPClient.Create;
  try
    LHttp.ConnectionTimeout := 60000;
    LHttp.ResponseTimeout := 300000;

    if ChatConfig.model.StartsWith('models/') then
      LUrl := Format('%s/%s/%s:streamGenerateContent?alt=sse&key=%s',
        [FBaseURL, FAPIVersion, ChatConfig.model, FAPIKey])
    else
      LUrl := Format('%s/%s/models/%s:streamGenerateContent?alt=sse&key=%s',
        [FBaseURL, FAPIVersion, ChatConfig.model, FAPIKey]);

    LReqStream := TStringStream.Create(LBody.ToJSON, TEncoding.UTF8);

    LSink := TSSEParserStream.Create(
      procedure(const AEventName, AData: string)
      var
        LJSON: TJSONObject;
        LCandidates: TJSONArray;
        LCandidate: TJSONObject;
        LContentObj: TJSONObject;
        LParts: TJSONArray;
        LPart: TJSONValue;
        LUsage: TJSONObject;
        LChunk: string;
        LStr: string;
      begin
        LJSON := TJSONObject.ParseJSONValue(AData) as TJSONObject;
        if not Assigned(LJSON) then
          Exit;
        try
          LStr := '';
          if LJSON.TryGetValue<string>('modelVersion', LStr) and (LStr <> '') then
            LModel := LStr;
          if LJSON.TryGetValue<TJSONObject>('usageMetadata', LUsage) then
          begin
            LUsage.TryGetValue('promptTokenCount', LPromptTokens);
            LUsage.TryGetValue('candidatesTokenCount', LCompletionTokens);
            LUsage.TryGetValue('totalTokenCount', LTotalTokens);
          end;
          LStr := LJSON.GetValue<string>('promptFeedback.blockReason', '');
          if LStr <> '' then
          begin
            LFinish := LStr;
            LContent := 'Prompt blocked: ' + LStr;
          end;
          if LJSON.TryGetValue<TJSONArray>('candidates', LCandidates) and (LCandidates.Count > 0) then
          begin
            LCandidate := LCandidates.Items[0] as TJSONObject;
            LStr := '';
            if LCandidate.TryGetValue<string>('finishReason', LStr) and (LStr <> '') then
              LFinish := LStr;
            if LCandidate.TryGetValue<TJSONObject>('content', LContentObj) and
               LContentObj.TryGetValue<TJSONArray>('parts', LParts) then
            begin
              for LPart in LParts do
              begin
                LChunk := '';
                LPart.TryGetValue<string>('text', LChunk);
                if LChunk <> '' then
                begin
                  LContent := LContent + LChunk;
                  if Assigned(AOnChunk) then
                    AOnChunk(LChunk, False);
                end;
                // A function call arrives as a whole part. An empty text part
                // is only worth sending back for its signature.
                if (LPart is TJSONObject) and
                   ((LChunk <> '') or not Assigned(TJSONObject(LPart).GetValue('text')) or
                    Assigned(TJSONObject(LPart).GetValue('thoughtSignature'))) then
                  LAllParts.AddElement(LPart.Clone as TJSONValue);
              end;
            end;
          end;
        finally
          LJSON.Free;
        end;
      end);

    LResp := ExecuteStream(LSink,
      function: IHTTPResponse
      var
        LReq: IHTTPRequest;
      begin
        LReq := LHttp.GetRequest('POST', LUrl);
        LReq.AddHeader('Content-Type', 'application/json');
        LReq.AddHeader('Accept', 'text/event-stream');
        LReqStream.Position := 0;
        LReq.SourceStream := LReqStream;
        Result := LHttp.Execute(LReq, LSink);
      end);
    if (LResp.StatusCode < 200) or (LResp.StatusCode >= 300) then
    begin
      LSink.Flush;
      raise EGeminiError.CreateFmt('', LResp.StatusCode,
        ApiErrorMessage(LSink.OtherText, LResp.StatusText));
    end;
    LSink.Flush;

    // If the model asked for functions, run them and continue the streamed
    // conversation with the calls and results appended.
    LOwned := TObjectList<TChatMessage>.Create(True);
    LCombined := TObjectList<TChatMessage>.Create(False);
    try
      for LMsgIter in AMessages do
        LCombined.Add(LMsgIter);
      if RunTools(LAllParts, LCombined, LOwned) then
      begin
        EnterToolCall;
        try
          // The recursive call fires the final done chunk
          Exit(ChatCompletionStream(ChatConfig, LCombined, AOnChunk));
        finally
          LeaveToolCall;
        end;
      end;
    finally
      FreeAndNil(LCombined);
      FreeAndNil(LOwned);
    end;

    Result.Content := LContent;
    Result.Model := LModel;
    Result.Finish_Reason := LFinish;
    Result.Prompt_Tokens := LPromptTokens;
    Result.Completion_Tokens := LCompletionTokens;
    Result.Total_Tokens := LTotalTokens;
    Result.Usage.PromptTokenCount := LPromptTokens;
    Result.Usage.CandidatesTokenCount := LCompletionTokens;
    Result.Usage.TotalTokenCount := LTotalTokens;

    if Assigned(AOnChunk) then
      AOnChunk('', True);
  finally
    FreeAndNil(LSink);
    FreeAndNil(LAllParts);
    FreeAndNil(LReqStream);
    FreeAndNil(LBody);
    FreeAndNil(LHttp);
  end;
end;


function TGemini.ChatCompletion(ChatConfig: TChatSettings; AMessages: TObjectList<TChatMessage>): TChatResponse;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LJSONRequestBody: TJSONObject;
  LJSONResponse: TJSONObject;
  LResource: string;
  LParts: TJSONArray;
  LLoopIteration: Integer;
  LCurrentMessages: TObjectList<TChatMessage>;
  LOwnedMessages: TObjectList<TChatMessage>;
  LContinue: Boolean;
begin
  Result := Default(TChatResponse);
  if ChatConfig.model.IsEmpty then
    ChatConfig.model := DEFAULT_MODEL_GEMINI;
  LLoopIteration := 0;
  LParts := TJSONArray.Create;
  LCurrentMessages := TObjectList<TChatMessage>.Create(False);
  // Messages created for the tool loop are owned here; the caller's messages
  // in LCurrentMessages stay owned by the caller.
  LOwnedMessages := TObjectList<TChatMessage>.Create(True);

  try
    for var msg in AMessages do
      LCurrentMessages.Add(msg);

    repeat
      Inc(LLoopIteration);
      if LLoopIteration > MaxToolCallDepth then
      begin
        Result.Finish_Reason := 'FUNCTION_LOOP_LIMIT';
        Result.Content := 'Exceeded function call limit.';
        Log('Function call loop limit reached.');
        Exit;
      end;

      LContinue := False;
      LParts.Free;
      LParts := TJSONArray.Create;

      // --- Call Gemini API ---
      LRESTClient := nil;
      LRESTRequest := nil;
      LRESTResponse := nil;
      LJSONRequestBody := nil;
      LJSONResponse := nil;
      try
        CreateRESTClientAndRequest(LRESTClient, LRESTRequest, LRESTResponse, ChatConfig.model);

        LResource := Format('/%s/models/%s:generateContent?key=%s', [FAPIVersion, ChatConfig.model, FAPIKey]);
        if ChatConfig.model.StartsWith('models/') then
          LResource := Format('/%s/%s:generateContent?key=%s', [FAPIVersion, ChatConfig.model, FAPIKey]);

        LRESTRequest.Resource := LResource;
        LRESTRequest.Method := rmPOST;

        LJSONRequestBody := BuildJSONRequestBody(ChatConfig, LCurrentMessages);
        Log('Gemini Request: ' + LJSONRequestBody.ToString);
        LRESTRequest.AddBody(LJSONRequestBody, TRESTObjectOwnership.ooApp);

        ExecuteRequest(LRESTRequest);
        Log('Gemini Response Code: ' + LRESTResponse.StatusCode.ToString);
        Log('Gemini Response: ' + LRESTResponse.Content);

        if LRESTResponse.StatusCode = 200 then
        begin
          LJSONResponse := LRESTResponse.JSONValue as TJSONObject;
          if Assigned(LJSONResponse) then
          begin
            ParseGeminiResponse(LJSONResponse, Result, LParts);
            try
              LContinue := RunTools(LParts, LCurrentMessages, LOwnedMessages);
            except
              on E: Exception do
              begin
                Log('Error invoking function: ' + E.Message);
                Result.Finish_Reason := 'FUNCTION_INVOCATION_ERROR';
                Result.Content := 'Error invoking function: ' + E.Message;
                Exit;
              end;
            end;
          end
          else
          begin
            Result.Finish_Reason := 'INVALID_JSON_RESPONSE';
            Result.Content := 'Failed to parse JSON response: ' + LRESTResponse.Content;
            Log(Result.Content);
            Break;
          end;
        end
        else
        begin
          HandleErrorResponse(LRESTResponse);
          Break;
        end;

      finally
        FreeAndNil(LRESTClient);
        FreeAndNil(LRESTRequest);
        FreeAndNil(LRESTResponse);
      end;

    until not LContinue;

  finally
    FreeAndNil(LParts);
    FreeAndNil(LCurrentMessages);
    FreeAndNil(LOwnedMessages);
  end;
end;

end.
