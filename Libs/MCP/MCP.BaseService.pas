unit MCP.BaseService;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.Generics.Collections,
  System.RTTI,
  System.TypInfo,
  MCP.Attributes;

const
  // MCP protocol revisions this service understands, newest last
  MCP_SUPPORTED_PROTOCOL_VERSIONS: array[0..2] of string =
    ('2024-11-05', '2025-03-26', '2025-06-18');
  MCP_LATEST_PROTOCOL_VERSION = '2025-06-18';

type
  /// <summary>
  /// Base MCP Service implementation with core protocol handling
  /// </summary>
  TMCPBaseService = class(TInterfacedObject)
  protected
    // Protocol-related properties
    FProtocolVersion: string;
    FClientInfo: TJSONObject;
    FClientCapabilities: TJSONObject;
    FIsInitialized: Boolean;
    FServiceName: string;
    FServiceVersion: string;
    FServiceInstructions: string;
    // Resources and Prompts related properties
    FResources: TJSONArray;
    FPrompts: TJSONArray;
  protected
    // MCP Protocol implementation
    function CreateInitializeResponse(const RequestID: string): TJSONObject; virtual;
    function CreateJSONRPCResponse(const RequestID: string; inResult: TJSONValue): TJSONObject;
    function CreateJSONRPCErrorResponse(const RequestID: string; ErrorCode: Integer; const ErrorMsg: string; ErrorData: TJSONValue = nil): TJSONObject;
    function HandlePing(const RequestID: string): TJSONObject; virtual;
    function HandleInitialize(Request: TJSONObject): TJSONObject; virtual;
    function HandleToolsList(const RequestID: string): TJSONObject; virtual;
    function HandleToolsCall(const RequestID: string; Params: TJSONObject): TJSONObject; virtual;
    function HandleGetCapabilities(const RequestID: string): TJSONObject; virtual;
    function HandlePromptsList(const RequestID: string): TJSONObject; virtual;
    function HandlePromptsGet(const RequestID: string; Params: TJSONObject): TJSONObject; virtual;
    function HandleResourcesList(const RequestID: string): TJSONObject; virtual;
    function HandleResourcesRead(const RequestID: string; Params: TJSONObject): TJSONObject; virtual;
    // Returns the content for one resource (element shape as in GetResources).
    // Default: reads local files referenced by 'url'; falls back to the
    // resource's description. Override to serve real content.
    function ReadResourceContent(AResource: TJSONObject; var AMimeType: string): string; virtual;
    procedure ProcessJSONRPCRequest(Request: TJSONObject; out Response: TJSONObject); virtual;
    procedure ProcessRequest(const RequestStr: string; out ResponseStr: string); virtual;
    // One message of a request or batch; nil when it must not be answered
    function ProcessMessage(AMessage: TJSONValue): TJSONObject;

    // Tools-related methods
    function GetTools: TJSONArray; virtual;
    
    // Resources-related methods
    function GetResources: TJSONArray; virtual;
    
    // Prompts-related methods
    function GetPrompts: TJSONArray; virtual;

    // Property access
    property ProtocolVersion: string read FProtocolVersion;
    property IsInitialized: Boolean read FIsInitialized;
    property ClientInfo: TJSONObject read FClientInfo;
    property ClientCapabilities: TJSONObject read FClientCapabilities;
  public
    constructor Create(const ServiceName, ServiceVersion, ServiceInstructions: string);
    destructor Destroy; override;
    procedure Run; virtual;
    // Answers the messages in AInput, one per line, until it ends
    procedure Serve(var AInput, AOutput: TextFile);
  end;

implementation

uses
  FMX.Types,
  MCP.MethodProcessor,
  MCP.ServiceInterface;

{ TMCPBaseService }

constructor TMCPBaseService.Create(const ServiceName, ServiceVersion, ServiceInstructions: string);
begin
  inherited Create;

  // Store service information
  FServiceName := ServiceName;
  FServiceVersion := ServiceVersion;
  FServiceInstructions := ServiceInstructions;

  // Set default protocol version
  FProtocolVersion := MCP_LATEST_PROTOCOL_VERSION;
  FIsInitialized := False;
  
  // Initialize resources and prompts arrays
  FResources := TJSONArray.Create;
  FPrompts := TJSONArray.Create;
end;

destructor TMCPBaseService.Destroy;
begin
  // Free protocol-related objects
  if Assigned(FClientInfo) then
    FClientInfo.Free;
  if Assigned(FClientCapabilities) then
    FClientCapabilities.Free;
  
  // Free resources and prompts arrays
  if Assigned(FResources) then
    FResources.Free;
  if Assigned(FPrompts) then
    FPrompts.Free;

  inherited;
end;

function TMCPBaseService.CreateInitializeResponse(const RequestID: string): TJSONObject;
var
  ServerInfo, Capabilities: TJSONObject;
begin
  // Create the base response object
  Result := TJSONObject.Create;
  Result.AddPair('jsonrpc', '2.0');
  Result.AddPair('id', RequestID);

  // Create the response content
  var ResponseContent := TJSONObject.Create;

  // Add server info
  ServerInfo := TJSONObject.Create;
  ServerInfo.AddPair('name', FServiceName);
  ServerInfo.AddPair('version', FServiceVersion);
  ResponseContent.AddPair('serverInfo', ServerInfo);

  // Add protocol version
  ResponseContent.AddPair('protocolVersion', FProtocolVersion);

  // Add capabilities
  Capabilities := TJSONObject.Create;
  var ToolsObj := TJSONObject.Create;
  ToolsObj.AddPair('listChanged', TJSONBool.Create(False));
  Capabilities.AddPair('tools', ToolsObj);
  
  // Add resources capability
  var ResourcesObj := TJSONObject.Create;
  ResourcesObj.AddPair('listChanged', TJSONBool.Create(False));
  Capabilities.AddPair('resources', ResourcesObj);
  
  // Add prompts capability
  var PromptsObj := TJSONObject.Create;
  PromptsObj.AddPair('listChanged', TJSONBool.Create(False));
  Capabilities.AddPair('prompts', PromptsObj);
  
  ResponseContent.AddPair('capabilities', Capabilities);

  // Add instructions
  ResponseContent.AddPair('instructions', FServiceInstructions);

  // Add the response content as the result
  Result.AddPair('result', ResponseContent);
end;

function TMCPBaseService.CreateJSONRPCResponse(const RequestID: string; inResult: TJSONValue): TJSONObject;
var
  Response : TJSONObject;
begin
  // Create the JSON-RPC 2.0 response
  Response := TJSONObject.Create;
  Response.AddPair('jsonrpc', '2.0');
  Response.AddPair('id', RequestID);
  Response.AddPair('result', inResult);

  Result := Response;
end;

function TMCPBaseService.CreateJSONRPCErrorResponse(const RequestID: string; ErrorCode: Integer; const ErrorMsg: string; ErrorData: TJSONValue = nil): TJSONObject;
var
  Error: TJSONObject;
begin
  // Create the JSON-RPC 2.0 error response
  Result := TJSONObject.Create;
  Result.AddPair('jsonrpc', '2.0');

  // Add the ID (if provided)
  if RequestID <> '' then
    Result.AddPair('id', RequestID)
  else
    Result.AddPair('id', TJSONNull.Create);

  // Create the error object
  Error := TJSONObject.Create;
  Error.AddPair('code', TJSONNumber.Create(ErrorCode));
  Error.AddPair('message', ErrorMsg);

  // Add error data if provided
  if Assigned(ErrorData) then
    Error.AddPair('data', ErrorData);

  // Add the error to the response
  Result.AddPair('error', Error);
end;

function TMCPBaseService.HandlePing(const RequestID: string): TJSONObject;
begin
  // Return an empty result for ping
  Result := CreateJSONRPCResponse(RequestID, TJSONObject.Create);
end;

function TMCPBaseService.HandleInitialize(Request: TJSONObject): TJSONObject;
var
  Params: TJSONObject;
  RequestID: string;
  RequestIDValue: TJSONValue;
begin
  // Extract the request ID
  RequestIDValue := Request.GetValue('id');
  if RequestIDValue is TJSONString then
    RequestID := TJSONString(RequestIDValue).Value
  else if RequestIDValue is TJSONNumber then
    RequestID := TJSONNumber(RequestIDValue).ToString
  else
    RequestID := '';

  // Get and store client info and capabilities
  if Request.TryGetValue<TJSONObject>('params', Params) then
  begin
    // Store client capabilities
    if Params.TryGetValue<TJSONObject>('capabilities', FClientCapabilities) then
      FClientCapabilities := Params.GetValue<TJSONObject>('capabilities').Clone as TJSONObject;

    // Store client info
    if Params.TryGetValue<TJSONObject>('clientInfo', FClientInfo) then
      FClientInfo := Params.GetValue<TJSONObject>('clientInfo').Clone as TJSONObject;

    // Negotiate the protocol version: echo the client's requested revision if
    // we know it, otherwise offer the newest revision we support.
    var LRequestedVersion := '';
    if Params.TryGetValue<string>('protocolVersion', LRequestedVersion) then
    begin
      FProtocolVersion := MCP_LATEST_PROTOCOL_VERSION;
      for var LKnown in MCP_SUPPORTED_PROTOCOL_VERSIONS do
        if LKnown = LRequestedVersion then
        begin
          FProtocolVersion := LRequestedVersion;
          Break;
        end;
    end;
  end;

  // Mark as initialized
  FIsInitialized := True;

  // Create and return the initialize response
  Result := CreateInitializeResponse(RequestID);
end;

function TMCPBaseService.GetTools: TJSONArray;
begin
  // Use RTTI to discover tools based on attributes
  Result := TMCPRTTIHelper.GetToolsForObject(Self);
end;

function TMCPBaseService.GetResources: TJSONArray;
begin
  // Return the resources array (override in descendant classes)
  Result := FResources.Clone as TJSONArray;
end;

function TMCPBaseService.GetPrompts: TJSONArray;
begin
  // Return the prompts array (override in descendant classes)
  Result := FPrompts.Clone as TJSONArray;
end;

function TMCPBaseService.HandleToolsList(const RequestID: string): TJSONObject;
var
  ResultObj: TJSONObject;
begin
  // Create the response
  ResultObj := TJSONObject.Create;

  // Get tools array using RTTI
  ResultObj.AddPair('tools', GetTools);

  // Create and return the response
  Result := CreateJSONRPCResponse(RequestID, ResultObj);
end;

// The address clients use for a resource. The specification requires one, so a
// resource without a URL gets one made from its id.
function ResourceUri(AResource: TJSONObject): string;
begin
  Result := AResource.GetValue<string>('url', '');
  if Result = '' then
    Result := 'resource:///' + AResource.GetValue<string>('id', '');
end;

function TMCPBaseService.HandleResourcesList(const RequestID: string): TJSONObject;
var
  ResultObj: TJSONObject;
  LResources, LList: TJSONArray;
  LItem: TJSONValue;
  LEntry: TJSONObject;
begin
  // Create the response
  ResultObj := TJSONObject.Create;

  // Describe each resource with the field names of the specification; the
  // stored form has its own
  LList := TJSONArray.Create;
  ResultObj.AddPair('resources', LList);
  LResources := GetResources;
  try
    for LItem in LResources do
    begin
      LEntry := TJSONObject.Create;
      LList.AddElement(LEntry);
      LEntry.AddPair('uri', ResourceUri(LItem as TJSONObject));
      LEntry.AddPair('name', LItem.GetValue<string>('name', ''));
      if LItem.GetValue<string>('description', '') <> '' then
        LEntry.AddPair('description', LItem.GetValue<string>('description'));
      if LItem.GetValue<string>('content_type', '') <> '' then
        LEntry.AddPair('mimeType', LItem.GetValue<string>('content_type'));
    end;
  finally
    LResources.Free;
  end;

  // Create and return the response
  Result := CreateJSONRPCResponse(RequestID, ResultObj);
end;

function TMCPBaseService.ReadResourceContent(AResource: TJSONObject; var AMimeType: string): string;
var
  LUrl: string;
  LPath: string;
begin
  AMimeType := AResource.GetValue<string>('content_type', '');
  if AMimeType.IsEmpty then
    AMimeType := 'text/plain';

  LUrl := AResource.GetValue<string>('url', '');
  if not LUrl.IsEmpty then
  begin
    LPath := LUrl;
    if LPath.StartsWith('file:///', True) then
      LPath := LPath.Substring(8).Replace('/', '\');
    if TFile.Exists(LPath) then
      Exit(TFile.ReadAllText(LPath));
  end;
  Result := AResource.GetValue<string>('description', '');
end;

function TMCPBaseService.HandleResourcesRead(const RequestID: string; Params: TJSONObject): TJSONObject;
var
  LUri: string;
  LResources: TJSONArray;
  LItem: TJSONValue;
  LResource: TJSONObject;
  LFound: TJSONObject;
  LMime: string;
  LText: string;
  LResultObj: TJSONObject;
  LContents: TJSONArray;
  LContent: TJSONObject;
begin
  LUri := '';
  if Assigned(Params) then
    Params.TryGetValue<string>('uri', LUri);
  if LUri.IsEmpty then
    Exit(CreateJSONRPCErrorResponse(RequestID, -32602, 'Missing required parameter: uri'));

  LFound := nil;
  LResources := GetResources;
  try
    for LItem in LResources do
    begin
      LResource := LItem as TJSONObject;
      if SameText(ResourceUri(LResource), LUri) or
         SameText(LResource.GetValue<string>('id', ''), LUri) then
      begin
        LFound := LResource;
        Break;
      end;
    end;

    if not Assigned(LFound) then
      Exit(CreateJSONRPCErrorResponse(RequestID, -32002, 'Resource not found: ' + LUri));

    LText := ReadResourceContent(LFound, LMime);

    LContent := TJSONObject.Create;
    LContent.AddPair('uri', LUri);
    LContent.AddPair('mimeType', LMime);
    LContent.AddPair('text', LText);
    LContents := TJSONArray.Create;
    LContents.Add(LContent);
    LResultObj := TJSONObject.Create;
    LResultObj.AddPair('contents', LContents);
    Result := CreateJSONRPCResponse(RequestID, LResultObj);
  finally
    LResources.Free;
  end;
end;

function TMCPBaseService.HandlePromptsGet(const RequestID: string; Params: TJSONObject): TJSONObject;
var
  LName: string;
  LArgs: TJSONObject;
  LPrompts: TJSONArray;
  LItem: TJSONValue;
  LPrompt: TJSONObject;
  LFound: TJSONObject;
  LText: string;
  LArgument, LDefault: string;
  LVariables: TJSONArray;
  LPair: TJSONPair;
  LResultObj: TJSONObject;
  LMessages: TJSONArray;
  LMessage: TJSONObject;
  LContent: TJSONObject;
begin
  LName := '';
  if Assigned(Params) then
    Params.TryGetValue<string>('name', LName);
  if LName.IsEmpty then
    Exit(CreateJSONRPCErrorResponse(RequestID, -32602, 'Missing required parameter: name'));

  LFound := nil;
  LPrompts := GetPrompts;
  try
    for LItem in LPrompts do
    begin
      LPrompt := LItem as TJSONObject;
      if SameText(LPrompt.GetValue<string>('name', ''), LName) or
         SameText(LPrompt.GetValue<string>('id', ''), LName) then
      begin
        LFound := LPrompt;
        Break;
      end;
    end;

    if not Assigned(LFound) then
      Exit(CreateJSONRPCErrorResponse(RequestID, -32602, 'Prompt not found: ' + LName));

    // Substitute {variable} placeholders with the supplied arguments
    LText := LFound.GetValue<string>('prompt_text', '');
    if not Params.TryGetValue<TJSONObject>('arguments', LArgs) then
      LArgs := nil;
    if LFound.TryGetValue<TJSONArray>('variables', LVariables) then
      for LItem in LVariables do
      begin
        LArgument := LItem.GetValue<string>('name', '');
        if Assigned(LArgs) and Assigned(LArgs.GetValue(LArgument)) then
          Continue;
        LDefault := LItem.GetValue<string>('default_value', '');
        if (LDefault = '') and LItem.GetValue<Boolean>('required', False) then
          Exit(CreateJSONRPCErrorResponse(RequestID, -32602, 'Missing required argument: ' + LArgument));
        LText := StringReplace(LText, '{' + LArgument + '}', LDefault, [rfReplaceAll, rfIgnoreCase]);
      end;
    if Assigned(LArgs) then
      for LPair in LArgs do
        LText := StringReplace(LText, '{' + LPair.JsonString.Value + '}',
          LPair.JsonValue.Value, [rfReplaceAll, rfIgnoreCase]);

    LContent := TJSONObject.Create;
    LContent.AddPair('type', 'text');
    LContent.AddPair('text', LText);
    LMessage := TJSONObject.Create;
    LMessage.AddPair('role', 'user');
    LMessage.AddPair('content', LContent);
    LMessages := TJSONArray.Create;
    LMessages.Add(LMessage);
    LResultObj := TJSONObject.Create;
    LResultObj.AddPair('description', LFound.GetValue<string>('description', ''));
    LResultObj.AddPair('messages', LMessages);
    Result := CreateJSONRPCResponse(RequestID, LResultObj);
  finally
    LPrompts.Free;
  end;
end;

function TMCPBaseService.HandlePromptsList(const RequestID: string): TJSONObject;
var
  ResultObj: TJSONObject;
  LPrompts, LList, LVariables, LArguments: TJSONArray;
  LItem, LVariable: TJSONValue;
  LEntry, LArgument: TJSONObject;
begin
  // Create the response
  ResultObj := TJSONObject.Create;

  // As with resources, the stored form has names of its own
  LList := TJSONArray.Create;
  ResultObj.AddPair('prompts', LList);
  LPrompts := GetPrompts;
  try
    for LItem in LPrompts do
    begin
      LEntry := TJSONObject.Create;
      LList.AddElement(LEntry);
      LEntry.AddPair('name', LItem.GetValue<string>('name', ''));
      LEntry.AddPair('description', LItem.GetValue<string>('description', ''));
      LArguments := TJSONArray.Create;
      LEntry.AddPair('arguments', LArguments);
      if LItem.TryGetValue<TJSONArray>('variables', LVariables) then
        for LVariable in LVariables do
        begin
          LArgument := TJSONObject.Create;
          LArguments.AddElement(LArgument);
          LArgument.AddPair('name', LVariable.GetValue<string>('name', ''));
          LArgument.AddPair('description', LVariable.GetValue<string>('description', ''));
          // One with a default can be left out
          LArgument.AddPair('required', TJSONBool.Create(
            LVariable.GetValue<Boolean>('required', False) and
            (LVariable.GetValue<string>('default_value', '') = '')));
        end;
    end;
  finally
    LPrompts.Free;
  end;

  // Create and return the response
  Result := CreateJSONRPCResponse(RequestID, ResultObj);
end;

// Whether a tool result is ready-made MCP content: an array of blocks that
// each name their type. Any other array is just data.
function IsContentArray(AValue: TJSONValue): Boolean;
var
  LItem: TJSONValue;
begin
  Result := AValue is TJSONArray;
  if Result then
    for LItem in TJSONArray(AValue) do
      if not (LItem is TJSONObject) or not (TJSONObject(LItem).GetValue('type') is TJSONString) then
        Exit(False);
end;

function ToolResultText(AValue: TJSONValue): string;
begin
  if not Assigned(AValue) then
    Result := ''
  else if AValue is TJSONString then // numbers too
    Result := AValue.Value
  else
    Result := AValue.ToString;
end;

function TMCPBaseService.HandleToolsCall(const RequestID: string; Params: TJSONObject): TJSONObject;
var
  ToolName: string;
  Arguments: TJSONObject;
  ResponseObj: TJSONObject;
  ContentArray: TJSONArray;
  MethodProcessor: TMCPMethodProcessor;
  ResultValue: TJSONValue;
begin
  // Extract tool name and arguments
  if not Params.TryGetValue<string>('name', ToolName) then
  begin
    // Missing tool name
    Result := CreateJSONRPCErrorResponse(RequestID, -32602, 'Missing required parameter: name');
    Exit;
  end;

  MethodProcessor := TMCPMethodProcessor.Create(Self);
  try
    if not Assigned(MethodProcessor.GetToolMethodByName(ToolName)) then
      Exit(CreateJSONRPCErrorResponse(RequestID, -32602, 'Unknown tool: ' + ToolName));
  finally
    MethodProcessor.Free;
  end;

  // Get tool arguments (if any)
  if not Params.TryGetValue<TJSONObject>('arguments', Arguments) then
    Arguments := TJSONObject.Create;

  // Create the response object
  ResponseObj := TJSONObject.Create;

  // Create the content array
  ContentArray := TJSONArray.Create;

  try
    // Use method processor to invoke the tool
    MethodProcessor := TMCPMethodProcessor.Create(Self);
    try
      ResultValue := MethodProcessor.ExecuteToolMethod(ToolName, Arguments);

      if IsContentArray(ResultValue) then
      begin
        // Use the result directly as content
        ResponseObj.AddPair('content', ResultValue);
      end
      else
      begin
        // Create text content from the value
        var TextContent := TJSONObject.Create;
        TextContent.AddPair('type', 'text');
        TextContent.AddPair('text', ToolResultText(ResultValue));
        ContentArray.Add(TextContent);
        ResponseObj.AddPair('content', ContentArray);
      end;
    finally
      MethodProcessor.Free;
    end;
  except
    on E: Exception do
    begin
      // Handle errors
      ResponseObj.AddPair('isError', TJSONBool.Create(True));

      // Create error text content
      var ErrorContent := TJSONObject.Create;
      ErrorContent.AddPair('type', 'text');
      ErrorContent.AddPair('text', 'Error: ' + E.Message);
      ContentArray.Add(ErrorContent);

      // Add content array to response
      ResponseObj.AddPair('content', ContentArray);
    end;
  end;

  // Create the final response
  Result := CreateJSONRPCResponse(RequestID, ResponseObj);
end;

function TMCPBaseService.HandleGetCapabilities(const RequestID: string): TJSONObject;
var
  CapabilitiesObj, CommandsObj: TJSONObject;
  MethodProcessor: TMCPMethodProcessor;
  ToolMethods: TArray<TRttiMethod>;
  ToolAttr: MCPToolAttribute;
begin
  var ResultObj := TJSONObject.Create;

  // Add capabilities
  CapabilitiesObj := TJSONObject.Create;

  // Use method processor to get tool methods
  MethodProcessor := TMCPMethodProcessor.Create(Self);
  try
    ToolMethods := MethodProcessor.GetToolMethods;

    // Add each tool as a capability
    for var Method in ToolMethods do
    begin
      ToolAttr := Method.GetAttribute<MCPToolAttribute>;
      if Assigned(ToolAttr) then
      begin
        CapabilitiesObj.AddPair(ToolAttr.Name, ToolAttr.Description);
      end;
    end;
  finally
    MethodProcessor.Free;
  end;

  // Add resources and prompts capabilities if available
  if GetResources.Count > 0 then
    CapabilitiesObj.AddPair('resources/list', 'List available resources');
    
  if GetPrompts.Count > 0 then
    CapabilitiesObj.AddPair('prompts/list', 'List available prompts');

  ResultObj.AddPair('capabilities', CapabilitiesObj);

  // Add commands - this provides backward compatibility
  // but also makes it more evident what tools are available
  CommandsObj := TJSONObject.Create;
  for var Method in ToolMethods do
  begin
    ToolAttr := Method.GetAttribute<MCPToolAttribute>;
    if Assigned(ToolAttr) then
    begin
      CommandsObj.AddPair(ToolAttr.Name, ToolAttr.Description);
    end;
  end;
  
  // Add resources and prompts commands if available
  if GetResources.Count > 0 then
    CommandsObj.AddPair('resources/list', 'List available resources');
    
  if GetPrompts.Count > 0 then
    CommandsObj.AddPair('prompts/list', 'List available prompts');
    
  ResultObj.AddPair('commands', CommandsObj);

  // Add service description
  ResultObj.AddPair('description', FServiceInstructions);

  // Create and return the response
  Result := CreateJSONRPCResponse(RequestID, ResultObj);
end;

procedure TMCPBaseService.ProcessJSONRPCRequest(Request: TJSONObject; out Response: TJSONObject);
var
  Method: string;
  Params: TJSONObject;
  RequestID: string;
  RequestIDValue: TJSONValue;
  MethodProcessor: TMCPMethodProcessor;
begin
  // Get the method
  if not Request.TryGetValue<string>('method', Method) then
  begin
    Response := CreateJSONRPCErrorResponse('', -32600, 'Invalid Request: missing method');
    Exit;
  end;

  // Get the request ID (if any)
  if Request.TryGetValue<TJSONValue>('id', RequestIDValue) then
  begin
    if RequestIDValue is TJSONString then
      RequestID := TJSONString(RequestIDValue).Value
    else if RequestIDValue is TJSONNumber then
      RequestID := TJSONNumber(RequestIDValue).ToString
    else
      RequestID := '';
  end
  else
    RequestID := '';

  // Get the parameters (if any)
  if not Request.TryGetValue<TJSONObject>('params', Params) then
    Params := TJSONObject.Create;

  // Try to find and execute a method with the same name as the RPC method using RTTI
  MethodProcessor := TMCPMethodProcessor.Create(Self);
  try
    if Assigned(MethodProcessor.GetToolMethodByName(Method)) then
    begin
      // Execute the method
      var ResultValue := MethodProcessor.ExecuteToolMethod(Method, Params);

      // Format the result for MCP response
      var ContentArray := TJSONArray.Create;
      var ResponseContent := TJSONObject.Create;

      if IsContentArray(ResultValue) then
      begin
        ResponseContent.AddPair('content', ResultValue);
      end
      else
      begin
        // Create text content from the value
        var TextContent := TJSONObject.Create;
        TextContent.AddPair('type', 'text');
        TextContent.AddPair('text', ToolResultText(ResultValue));
        ContentArray.Add(TextContent);
        ResponseContent.AddPair('content', ContentArray);
      end;

      // Return the response
      Response := CreateJSONRPCResponse(RequestID, ResponseContent);
      Log.d(Response.ToJSON);
    end
    else
    begin
      // Standard MCP methods
      if Method = 'tools/call' then
      begin
        Response := HandleToolsCall(RequestID, Params);
      end
      else if Method = 'tools/list' then
      begin
        Response := HandleToolsList(RequestID);
      end
      else if Method = 'resources/list' then
      begin
        Response := HandleResourcesList(RequestID);
      end
      else if Method = 'resources/read' then
      begin
        Response := HandleResourcesRead(RequestID, Params);
      end
      else if Method = 'prompts/list' then
      begin
        Response := HandlePromptsList(RequestID);
      end
      else if Method = 'prompts/get' then
      begin
        Response := HandlePromptsGet(RequestID, Params);
      end
      else if Method = 'getCapabilities' then
      begin
        Response := HandleGetCapabilities(RequestID);
      end
      else if Method = 'ping' then
      begin
        Response := HandlePing(RequestID);
      end
      else if Method = 'initialize' then
      begin
        Response := HandleInitialize(Request);
      end
      else if Method = 'notifications/initialized' then
      begin
        // This is a notification and doesn't need a response
        Response := nil;
      end
      else
      begin
        // Method not found
        Response := CreateJSONRPCErrorResponse(RequestID, -32601, Format('Method not found: %s', [Method]));
      end;
    end;
  finally
    MethodProcessor.Free;
  end;
end;

function TMCPBaseService.ProcessMessage(AMessage: TJSONValue): TJSONObject;
var
  LId: TJSONValue;
begin
  if not (AMessage is TJSONObject) then
    Exit(CreateJSONRPCErrorResponse('', -32600, 'Invalid Request: not an object'));

  LId := TJSONObject(AMessage).GetValue('id');
  Result := nil;
  try
    ProcessJSONRPCRequest(TJSONObject(AMessage), Result);
  except
    on E: Exception do
      Result := CreateJSONRPCErrorResponse('', -32603, 'Internal error: ' + E.Message);
  end;
  if not Assigned(Result) then
    Exit;

  // A message without an id is a notification, which is never answered.
  if not Assigned(LId) and Assigned(TJSONObject(AMessage).GetValue('method')) then
    FreeAndNil(Result)
  else if Assigned(LId) then
  begin
    // The handlers pass the id around as text. The client has to get back
    // exactly what it sent: 1 is not "1".
    Result.RemovePair('id').Free;
    Result.AddPair('id', LId.Clone as TJSONValue);
  end;
end;

procedure TMCPBaseService.ProcessRequest(const RequestStr: string; out ResponseStr: string);
var
  LRequest, LItem: TJSONValue;
  LResponse: TJSONObject;
  LBatch: TJSONArray;
begin
  ResponseStr := ''; // No response needed (e.g., for notifications)
  LRequest := TJSONObject.ParseJSONValue(RequestStr);
  LBatch := nil;
  LResponse := nil;
  try
    if not Assigned(LRequest) then
      LResponse := CreateJSONRPCErrorResponse('', -32700, 'Parse error: not valid JSON')
    else if (LRequest is TJSONArray) and (TJSONArray(LRequest).Count > 0) then
    begin
      LBatch := TJSONArray.Create;
      for LItem in TJSONArray(LRequest) do
      begin
        LResponse := ProcessMessage(LItem);
        if Assigned(LResponse) then
          LBatch.AddElement(LResponse);
      end;
      LResponse := nil; // LBatch has them
      if LBatch.Count > 0 then
        ResponseStr := LBatch.ToString;
    end
    else
      LResponse := ProcessMessage(LRequest);

    if Assigned(LResponse) then
      ResponseStr := LResponse.ToString;
  finally
    LResponse.Free;
    LBatch.Free;
    LRequest.Free;
  end;
end;

procedure TMCPBaseService.Run;
begin
  Serve(Input, Output);
end;

procedure TMCPBaseService.Serve(var AInput, AOutput: TextFile);
var
  InputLine, OutputLine: string;
begin
  // Messages must be UTF-8; redirected handles default to the ANSI code page
  SetTextCodePage(AInput, CP_UTF8);
  SetTextCodePage(AOutput, CP_UTF8);
  // The client ends the session by closing our input
  while not Eof(AInput) do
  begin
    try
      // Read request from stdin
      ReadLn(AInput, InputLine);

      // Skip empty lines
      if InputLine.Trim.IsEmpty then
        Continue;

      Log.d('Input: ' + InputLine);

      // Process request and generate response
      ProcessRequest(InputLine, OutputLine);

      // If there's a response, write it to stdout
      if not OutputLine.IsEmpty then
      begin
        Log.d('Output: ' + OutputLine);
        WriteLn(AOutput, OutputLine);
        Flush(AOutput);
      end;
    except
      on E: Exception do
      begin
        // Handle unexpected errors
        var ErrorResponse := CreateJSONRPCErrorResponse('', -32603, 'Internal error: ' + E.Message);
        try
          WriteLn(AOutput, ErrorResponse.ToString);
          Flush(AOutput);
        finally
          ErrorResponse.Free;
        end;
      end;
    end;
  end;
end;

end.
