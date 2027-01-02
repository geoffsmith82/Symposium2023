unit MCP.BaseService;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.IOUtils,
  System.SyncObjs,
  System.Generics.Collections,
  System.RTTI,
  System.TypInfo,
  MCP.Attributes;

const
  // Revisions in which a client opens with initialize, newest last
  MCP_HANDSHAKE_PROTOCOL_VERSIONS: array[0..3] of string =
    ('2024-11-05', '2025-03-26', '2025-06-18', '2025-11-25');
  MCP_LATEST_HANDSHAKE_VERSION = '2025-11-25';
  // From this revision on there is no handshake: each request says in its _meta
  // which revision it follows and what the client can do
  MCP_LATEST_PROTOCOL_VERSION = '2026-07-28';

  MCP_META_PROTOCOL_VERSION = 'io.modelcontextprotocol/protocolVersion';
  MCP_META_CLIENT_CAPABILITIES = 'io.modelcontextprotocol/clientCapabilities';
  MCP_META_CLIENT_INFO = 'io.modelcontextprotocol/clientInfo';
  MCP_META_SERVER_INFO = 'io.modelcontextprotocol/serverInfo';

type
  // The client no longer wants the answer
  EMCPCancelled = class(Exception);

  /// <summary>
  /// Base MCP Service implementation with core protocol handling
  /// </summary>
  TMCPBaseService = class(TInterfacedObject)
  private
    FCancelLock: TCriticalSection; // for the fields below
    FCancelEvent: TEvent;
    FCancelled: Boolean;
    FCancelAll: Boolean;
    FCurrentId: string;            // all ids are JSON: 1 is not "1"
    FExpected: TList<string>;      // requests that are not answered yet
    FUnwanted: TList<string>;      // those of them that were cancelled
    FEndWait: Cardinal;
    FUserName: string;
    procedure Expect(AMessage: TJSONValue);
    function BeginWork(const AId: string): Boolean;
    function EndWork(const AId: string): Boolean;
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
    function CreateServerInfo: TJSONObject;
    function CreateCapabilities: TJSONObject; virtual;
    function CreateJSONRPCResponse(const RequestID: string; inResult: TJSONValue): TJSONObject;
    function CreateJSONRPCErrorResponse(const RequestID: string; ErrorCode: Integer; const ErrorMsg: string; ErrorData: TJSONValue = nil): TJSONObject;
    function HandlePing(const RequestID: string): TJSONObject; virtual;
    function HandleInitialize(Request: TJSONObject): TJSONObject; virtual;
    function HandleDiscover(const RequestID: string): TJSONObject; virtual;
    // How long a client may keep the answer to AMethod (the lists, server/discover
    // and resources/read), and whether it may share it between users. By default
    // it may not keep it. Override this when the answers change rarely.
    procedure GetCaching(const AMethod: string; AParams: TJSONObject;
      var AMilliseconds: Int64; var AShared: Boolean); virtual;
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
    // A request that describes itself in AMeta, as from revision 2026-07-28 on
    function ProcessStatelessRequest(const AMethod, ARequestID: string;
      AParams, AMeta: TJSONObject): TJSONObject;
    // The methods that all revisions have; nil when AMethod is not one
    function ProcessCommonMethod(const AMethod, ARequestID: string; AParams: TJSONObject): TJSONObject;
    // One message of a request or batch; nil when it must not be answered
    function ProcessMessage(AMessage: TJSONValue): TJSONObject;

    // Tools-related methods
    function GetTools: TJSONArray; virtual;
    
    // Resources-related methods
    function GetResources: TJSONArray; virtual;
    
    // Prompts-related methods
    function GetPrompts: TJSONArray; virtual;

    // Property access. These describe the client of the request being answered
    property ProtocolVersion: string read FProtocolVersion;
    property IsInitialized: Boolean read FIsInitialized;
    property ClientInfo: TJSONObject read FClientInfo;
    property ClientCapabilities: TJSONObject read FClientCapabilities;
  public
    constructor Create(const ServiceName, ServiceVersion, ServiceInstructions: string);
    destructor Destroy; override;
    procedure Run; virtual;
    // Answers one message of a client that may be another one than last time,
    // and of which only the revision is known. '' when it gets no answer. One
    // call at a time; see MCP.Server.Http for many.
    function AnswerMessage(const AMessage, AProtocolVersion: string; const AUserName: string = ''): string;
    // Who is asking, for tools, when users sign in to the server: see
    // MCP.Server.SignIn. Otherwise ''.
    property UserName: string read FUserName;
    // Answers the messages in AInput, one per line, until it ends
    procedure Serve(var AInput, AOutput: TextFile);

    // For tools that take long. A client can give up on a request. Its answer is
    // then not sent, but the tool has to stop by itself: these tell it. They may
    // be called in any thread.
    function IsCancelled: Boolean;
    // Raises EMCPCancelled when the request has been cancelled
    procedure CheckCancelled;
    // Sleeps, but not any longer than the client waits. False when it gave up.
    function Pause(AMilliseconds: Cardinal): Boolean;

    // For servers: cancels one request, with its id as JSON, if it is being
    // answered or waits for that. May be called in any thread.
    procedure CancelRequest(const AId: string);
    // Cancels whatever it is at work on, and what comes, until ForgetCancel
    procedure CancelAll;
    procedure ForgetCancel;
    // How long Serve goes on after the input has ended, in milliseconds. Then
    // what is not done is cancelled: the client may be gone. 30 seconds.
    property EndWait: Cardinal read FEndWait write FEndWait;
  end;

implementation

uses
  MCP.MethodProcessor,
  MCP.ServiceInterface;

type
  // Reads what the client sends while the service is at work, so that it can
  // cancel that
  TMCPReader = class(TThread)
  private type
    PTextFile = ^TextFile;
  private
    FLock: TCriticalSection;
    FService: TMCPBaseService; // nil when abandoned
    FInput: PTextFile;
    FEndWait: Cardinal;
    FLines: TQueue<string>;
    FArrived: TEvent;
    FOver: Boolean;            // nothing more will arrive
    FDone: TEvent;             // everything is answered
    procedure Take(const ALine: string);
  protected
    procedure Execute; override;
  public
    constructor Create(AService: TMCPBaseService; AInput: PTextFile);
    destructor Destroy; override;
    // Waits for the next message. False when there are no more.
    function Next(out ALine: string): Boolean;
    // Frees it
    procedure Finish;
    // Leaves it alone, as it may be waiting for a client that says nothing
    procedure Abandon;
  end;

constructor TMCPReader.Create(AService: TMCPBaseService; AInput: PTextFile);
begin
  inherited Create(False); // starts when all of this is done
  FLock := TCriticalSection.Create;
  FService := AService;
  FInput := AInput;
  FEndWait := AService.EndWait;
  FLines := TQueue<string>.Create;
  FArrived := TEvent.Create(nil, False, False, '');
  FDone := TEvent.Create(nil, True, False, '');
end;

destructor TMCPReader.Destroy;
begin
  inherited;
  FDone.Free;
  FArrived.Free;
  FLines.Free;
  FLock.Free;
end;

procedure TMCPReader.Execute;
var
  LLine: string;
begin
  try
    while not Eof(FInput^) do
    begin
      ReadLn(FInput^, LLine);
      if not LLine.Trim.IsEmpty then
        Take(LLine);
    end;
  except
    on E: Exception do
      DebugLog('The input ended: ' + E.Message);
  end;
  FLock.Enter;
  FOver := True;
  FLock.Leave;
  FArrived.SetEvent;
  if FDone.WaitFor(FEndWait) = wrSignaled then
    Exit;
  FLock.Enter;
  try
    if Assigned(FService) then
      FService.CancelAll;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPReader.Take(const ALine: string);
var
  LMessage, LId: TJSONValue;
  LMethod: string;
begin
  LMessage := TJSONObject.ParseJSONValue(ALine);
  FLock.Enter;
  try
    if not Assigned(FService) then
      Exit;
    LMethod := '';
    if LMessage is TJSONObject then
      LMessage.TryGetValue<string>('method', LMethod);
    if LMethod = 'notifications/cancelled' then
    begin
      DebugLog('Input: ' + ALine);
      LId := LMessage.FindValue('params.requestId');
      if Assigned(LId) then
        FService.CancelRequest(LId.ToJSON);
      Exit;
    end;
    FService.Expect(LMessage);
    FLines.Enqueue(ALine);
  finally
    FLock.Leave;
    LMessage.Free;
  end;
  FArrived.SetEvent;
end;

function TMCPReader.Next(out ALine: string): Boolean;
begin
  while True do
  begin
    FLock.Enter;
    try
      if FLines.Count > 0 then
      begin
        ALine := FLines.Dequeue;
        Exit(True);
      end;
      if FOver then
        Exit(False);
    finally
      FLock.Leave;
    end;
    FArrived.WaitFor(INFINITE);
  end;
end;

procedure TMCPReader.Finish;
begin
  FDone.SetEvent;
  WaitFor;
  Free;
end;

procedure TMCPReader.Abandon;
begin
  FLock.Enter;
  FService := nil;
  FLock.Leave;
  FreeOnTerminate := True;
  FDone.SetEvent;
end;

{ TMCPBaseService }

constructor TMCPBaseService.Create(const ServiceName, ServiceVersion, ServiceInstructions: string);
begin
  inherited Create;

  // Store service information
  FServiceName := ServiceName;
  FServiceVersion := ServiceVersion;
  FServiceInstructions := ServiceInstructions;

  FCancelLock := TCriticalSection.Create;
  FCancelEvent := TEvent.Create(nil, True, False, '');
  FExpected := TList<string>.Create;
  FUnwanted := TList<string>.Create;
  FEndWait := 30000;

  // Set default protocol version
  FProtocolVersion := MCP_LATEST_HANDSHAKE_VERSION;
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

  FUnwanted.Free;
  FExpected.Free;
  FCancelEvent.Free;
  FCancelLock.Free;

  inherited;
end;

{ --- Cancelling --- }

// Before the messages are answered, so that they can be cancelled while they
// wait
procedure TMCPBaseService.Expect(AMessage: TJSONValue);
var
  LItem, LId: TJSONValue;
begin
  if AMessage is TJSONArray then
    for LItem in TJSONArray(AMessage) do
      Expect(LItem);
  if not (AMessage is TJSONObject) then
    Exit;
  LId := TJSONObject(AMessage).GetValue('id');
  // The specification does not let a client cancel initialize
  if not Assigned(LId) or (AMessage.GetValue<string>('method', '') = 'initialize') then
    Exit;
  FCancelLock.Enter;
  try
    FExpected.Add(LId.ToJSON);
  finally
    FCancelLock.Leave;
  end;
end;

// False when the answer is not wanted any more
function TMCPBaseService.BeginWork(const AId: string): Boolean;
begin
  FCancelLock.Enter;
  try
    FCurrentId := AId;
    FCancelled := FCancelAll or (AId <> '') and FUnwanted.Contains(AId);
    if FCancelled then
      FCancelEvent.SetEvent
    else
      FCancelEvent.ResetEvent;
    Result := not FCancelled;
  finally
    FCancelLock.Leave;
  end;
end;

// The same. It cannot be cancelled after this.
function TMCPBaseService.EndWork(const AId: string): Boolean;
begin
  FCancelLock.Enter;
  try
    Result := not FCancelled;
    FCurrentId := '';
    FCancelled := False;
    FCancelEvent.ResetEvent;
    FExpected.Remove(AId);
    FUnwanted.Remove(AId);
  finally
    FCancelLock.Leave;
  end;
end;

procedure TMCPBaseService.CancelRequest(const AId: string);
begin
  FCancelLock.Enter;
  try
    // One that is not known has been answered, or never came
    if not FExpected.Contains(AId) then
      Exit;
    if AId = FCurrentId then
    begin
      FCancelled := True;
      FCancelEvent.SetEvent;
    end
    else if not FUnwanted.Contains(AId) then
      FUnwanted.Add(AId);
  finally
    FCancelLock.Leave;
  end;
end;

procedure TMCPBaseService.CancelAll;
begin
  FCancelLock.Enter;
  try
    FCancelAll := True;
    FCancelled := True;
    FCancelEvent.SetEvent;
  finally
    FCancelLock.Leave;
  end;
end;

procedure TMCPBaseService.ForgetCancel;
begin
  FCancelLock.Enter;
  try
    FCancelAll := False;
    FCancelled := False;
    FCancelEvent.ResetEvent;
    FExpected.Clear;
    FUnwanted.Clear;
  finally
    FCancelLock.Leave;
  end;
end;

function TMCPBaseService.IsCancelled: Boolean;
begin
  Result := FCancelled;
end;

procedure TMCPBaseService.CheckCancelled;
begin
  if IsCancelled then
    raise EMCPCancelled.Create('The request was cancelled');
end;

function TMCPBaseService.Pause(AMilliseconds: Cardinal): Boolean;
begin
  Result := FCancelEvent.WaitFor(AMilliseconds) <> wrSignaled;
end;

{ --- Answers --- }

function TMCPBaseService.CreateServerInfo: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('name', FServiceName);
  Result.AddPair('version', FServiceVersion);
end;

function TMCPBaseService.CreateCapabilities: TJSONObject;
var
  LFeature: string;
begin
  Result := TJSONObject.Create;
  for LFeature in ['tools', 'resources', 'prompts'] do
    Result.AddPair(LFeature, TJSONObject.Create(TJSONPair.Create('listChanged', TJSONBool.Create(False))));
end;

function TMCPBaseService.CreateInitializeResponse(const RequestID: string): TJSONObject;
begin
  // Create the base response object
  Result := TJSONObject.Create;
  Result.AddPair('jsonrpc', '2.0');
  Result.AddPair('id', RequestID);

  // Create the response content
  var ResponseContent := TJSONObject.Create;

  // Add server info
  ResponseContent.AddPair('serverInfo', CreateServerInfo);

  // Add protocol version
  ResponseContent.AddPair('protocolVersion', FProtocolVersion);

  // Add capabilities
  ResponseContent.AddPair('capabilities', CreateCapabilities);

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

function TMCPBaseService.HandleDiscover(const RequestID: string): TJSONObject;
var
  LResult: TJSONObject;
  LVersions: TJSONArray;
  I: Integer;
begin
  LVersions := TJSONArray.Create;
  LVersions.Add(MCP_LATEST_PROTOCOL_VERSION);
  for I := High(MCP_HANDSHAKE_PROTOCOL_VERSIONS) downto Low(MCP_HANDSHAKE_PROTOCOL_VERSIONS) do
    LVersions.Add(MCP_HANDSHAKE_PROTOCOL_VERSIONS[I]);
  LResult := TJSONObject.Create;
  LResult.AddPair('supportedVersions', LVersions);
  LResult.AddPair('capabilities', CreateCapabilities);
  LResult.AddPair('instructions', FServiceInstructions);
  Result := CreateJSONRPCResponse(RequestID, LResult);
end;

procedure TMCPBaseService.GetCaching(const AMethod: string; AParams: TJSONObject;
  var AMilliseconds: Int64; var AShared: Boolean);
begin
  // The defaults of the caller stand
end;

function TMCPBaseService.HandleInitialize(Request: TJSONObject): TJSONObject;
var
  Params, LValue: TJSONObject;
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
    FreeAndNil(FClientCapabilities);
    if Params.TryGetValue<TJSONObject>('capabilities', LValue) then
      FClientCapabilities := LValue.Clone as TJSONObject;

    // Store client info
    FreeAndNil(FClientInfo);
    if Params.TryGetValue<TJSONObject>('clientInfo', LValue) then
      FClientInfo := LValue.Clone as TJSONObject;

    // Negotiate the protocol version: echo the client's requested revision if
    // we know it, otherwise offer the newest one that has a handshake.
    var LRequestedVersion := '';
    if Params.TryGetValue<string>('protocolVersion', LRequestedVersion) then
    begin
      FProtocolVersion := MCP_LATEST_HANDSHAKE_VERSION;
      for var LKnown in MCP_HANDSHAKE_PROTOCOL_VERSIONS do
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
  ResultValue, LGiven: TJSONValue;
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
  Arguments := nil;
  LGiven := Params.GetValue('arguments');
  if LGiven is TJSONObject then
    Arguments := TJSONObject(LGiven)
  else if Assigned(LGiven) and not (LGiven is TJSONNull) then
    Exit(CreateJSONRPCErrorResponse(RequestID, -32602, 'Invalid parameter: arguments must be an object'));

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
        FreeAndNil(ContentArray);
        ResponseObj.AddPair('content', ResultValue);
      end
      else
      begin
        // Create text content from the value
        var TextContent := TJSONObject.Create;
        TextContent.AddPair('type', 'text');
        TextContent.AddPair('text', ToolResultText(ResultValue));
        ResultValue.Free;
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

function TMCPBaseService.ProcessCommonMethod(const AMethod, ARequestID: string; AParams: TJSONObject): TJSONObject;
begin
  if AMethod = 'tools/call' then
    Result := HandleToolsCall(ARequestID, AParams)
  else if AMethod = 'tools/list' then
    Result := HandleToolsList(ARequestID)
  else if AMethod = 'resources/list' then
    Result := HandleResourcesList(ARequestID)
  else if AMethod = 'resources/read' then
    Result := HandleResourcesRead(ARequestID, AParams)
  else if AMethod = 'prompts/list' then
    Result := HandlePromptsList(ARequestID)
  else if AMethod = 'prompts/get' then
    Result := HandlePromptsGet(ARequestID, AParams)
  else
    Result := nil;
end;

// Whether a request describes itself, which those of older revisions do not.
// One that has only some of the fields is a faulty request, not an old one.
function IsStateless(const AMethod: string; AMeta: TJSONObject): Boolean;
begin
  if AMethod = 'initialize' then
    Result := False
  else
    Result := (AMethod = 'server/discover') or (Assigned(AMeta) and
      (Assigned(AMeta.GetValue(MCP_META_PROTOCOL_VERSION)) or
       Assigned(AMeta.GetValue(MCP_META_CLIENT_CAPABILITIES))));
end;

function TMCPBaseService.ProcessStatelessRequest(const AMethod, ARequestID: string;
  AParams, AMeta: TJSONObject): TJSONObject;
var
  LVersion, LCapabilities, LInfo: TJSONValue;
  LKnown, LOldVersion: string;
  LOldInfo, LOldCapabilities, LData, LResult, LResultMeta: TJSONObject;
  LSupported: TJSONArray;
  LMilliseconds: Int64;
  LShared, LHandshake: Boolean;
begin
  LVersion := nil;
  LCapabilities := nil;
  LInfo := nil;
  if Assigned(AMeta) then
  begin
    LVersion := AMeta.GetValue(MCP_META_PROTOCOL_VERSION);
    LCapabilities := AMeta.GetValue(MCP_META_CLIENT_CAPABILITIES);
    LInfo := AMeta.GetValue(MCP_META_CLIENT_INFO);
  end;

  if not (LVersion is TJSONString) then
    Exit(CreateJSONRPCErrorResponse(ARequestID, -32602,
      'Missing required _meta field: ' + MCP_META_PROTOCOL_VERSION));
  // Before the other fields, as another revision may have different ones
  if LVersion.Value <> MCP_LATEST_PROTOCOL_VERSION then
  begin
    LSupported := TJSONArray.Create;
    LSupported.Add(MCP_LATEST_PROTOCOL_VERSION);
    // The older ones are supported too, but not in a request like this. To a
    // client that asked for one of them this way, the list must not offer it.
    LHandshake := False;
    for LKnown in MCP_HANDSHAKE_PROTOCOL_VERSIONS do
      LHandshake := LHandshake or (LKnown = LVersion.Value);
    if not LHandshake then
      LSupported.Add(MCP_LATEST_HANDSHAKE_VERSION);
    LData := TJSONObject.Create;
    LData.AddPair('supported', LSupported);
    LData.AddPair('requested', LVersion.Value);
    Exit(CreateJSONRPCErrorResponse(ARequestID, -32022, 'Unsupported protocol version', LData));
  end;
  if not (LCapabilities is TJSONObject) then
    Exit(CreateJSONRPCErrorResponse(ARequestID, -32602,
      'Missing required _meta field: ' + MCP_META_CLIENT_CAPABILITIES));

  // A tool can ask who is calling. That is this request's client, not the one
  // that sent initialize, so the latter is put back afterwards.
  LOldVersion := FProtocolVersion;
  LOldInfo := FClientInfo;
  LOldCapabilities := FClientCapabilities;
  FProtocolVersion := LVersion.Value;
  FClientCapabilities := LCapabilities.Clone as TJSONObject;
  FClientInfo := nil;
  if LInfo is TJSONObject then
    FClientInfo := LInfo.Clone as TJSONObject;
  try
    if AMethod = 'server/discover' then
      Result := HandleDiscover(ARequestID)
    else
      Result := ProcessCommonMethod(AMethod, ARequestID, AParams);
  finally
    FClientInfo.Free;
    FClientCapabilities.Free;
    FProtocolVersion := LOldVersion;
    FClientInfo := LOldInfo;
    FClientCapabilities := LOldCapabilities;
  end;
  if not Assigned(Result) then
    Exit(CreateJSONRPCErrorResponse(ARequestID, -32601, 'Method not found: ' + AMethod));

  // The handlers answer as in the older revisions; this adds what is new
  if Result.TryGetValue<TJSONObject>('error', LData) then
  begin
    // Resource not found has lost its own code
    if LData.GetValue<Integer>('code', 0) = -32002 then
    begin
      LData.RemovePair('code').Free;
      LData.AddPair('code', TJSONNumber.Create(-32602));
    end;
  end
  else if Result.TryGetValue<TJSONObject>('result', LResult) then
  begin
    if not Assigned(LResult.GetValue('resultType')) then
      LResult.AddPair('resultType', 'complete');
    if (AMethod <> 'tools/call') and (AMethod <> 'prompts/get') then
    begin
      LMilliseconds := 0;
      LShared := False;
      GetCaching(AMethod, AParams, LMilliseconds, LShared);
      if LMilliseconds < 0 then
        LMilliseconds := 0;
      LResult.AddPair('ttlMs', TJSONNumber.Create(LMilliseconds));
      if LShared then
        LResult.AddPair('cacheScope', 'public')
      else
        LResult.AddPair('cacheScope', 'private');
    end;
    if not (LResult.GetValue('_meta') is TJSONObject) then
    begin
      LResult.RemovePair('_meta').Free;
      LResult.AddPair('_meta', TJSONObject.Create);
    end;
    LResultMeta := LResult.GetValue('_meta') as TJSONObject;
    if not Assigned(LResultMeta.GetValue(MCP_META_SERVER_INFO)) then
      LResultMeta.AddPair(MCP_META_SERVER_INFO, CreateServerInfo);
  end;
end;

procedure TMCPBaseService.ProcessJSONRPCRequest(Request: TJSONObject; out Response: TJSONObject);
var
  Method: string;
  Params, LNoParams, LMeta: TJSONObject;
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
  LNoParams := nil;
  if not Request.TryGetValue<TJSONObject>('params', Params) then
  begin
    LNoParams := TJSONObject.Create;
    Params := LNoParams;
  end;

  MethodProcessor := TMCPMethodProcessor.Create(Self);
  try
    LMeta := nil;
    if Params.GetValue('_meta') is TJSONObject then
      LMeta := TJSONObject(Params.GetValue('_meta'));
    if IsStateless(Method, LMeta) then
    begin
      Response := ProcessStatelessRequest(Method, RequestID, Params, LMeta);
      Exit;
    end;

    // Try to find and execute a method with the same name as the RPC method using RTTI
    if Assigned(MethodProcessor.GetToolMethodByName(Method)) then
    begin
      // Execute the method
      var ResultValue := MethodProcessor.ExecuteToolMethod(Method, Params);

      // Format the result for MCP response
      var ContentArray := TJSONArray.Create;
      var ResponseContent := TJSONObject.Create;

      if IsContentArray(ResultValue) then
      begin
        ContentArray.Free;
        ResponseContent.AddPair('content', ResultValue);
      end
      else
      begin
        // Create text content from the value
        var TextContent := TJSONObject.Create;
        TextContent.AddPair('type', 'text');
        TextContent.AddPair('text', ToolResultText(ResultValue));
        ResultValue.Free;
        ContentArray.Add(TextContent);
        ResponseContent.AddPair('content', ContentArray);
      end;

      // Return the response
      Response := CreateJSONRPCResponse(RequestID, ResponseContent);
      DebugLog(Response.ToJSON);
    end
    else
    begin
      // Standard MCP methods
      Response := ProcessCommonMethod(Method, RequestID, Params);
      if Assigned(Response) then
        Exit;
      if Method = 'getCapabilities' then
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
    LNoParams.Free;
  end;
end;

function TMCPBaseService.ProcessMessage(AMessage: TJSONValue): TJSONObject;
var
  LId: TJSONValue;
  LIdText: string;
  LWanted: Boolean;
begin
  if not (AMessage is TJSONObject) then
    Exit(CreateJSONRPCErrorResponse('', -32600, 'Invalid Request: not an object'));

  LId := TJSONObject(AMessage).GetValue('id');
  LIdText := '';
  if Assigned(LId) then
    LIdText := LId.ToJSON;
  Result := nil;
  LWanted := BeginWork(LIdText);
  try
    if LWanted then
      ProcessJSONRPCRequest(TJSONObject(AMessage), Result);
  except
    on E: Exception do
      Result := CreateJSONRPCErrorResponse('', -32603, 'Internal error: ' + E.Message);
  end;
  if not EndWork(LIdText) then
  begin
    DebugLog('Cancelled: ' + LIdText);
    FreeAndNil(Result);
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

function TMCPBaseService.AnswerMessage(const AMessage, AProtocolVersion, AUserName: string): string;
var
  LMessage: TJSONValue;
begin
  LMessage := TJSONObject.ParseJSONValue(AMessage);
  try
    Expect(LMessage);
  finally
    LMessage.Free;
  end;
  FreeAndNil(FClientInfo);
  FreeAndNil(FClientCapabilities);
  FProtocolVersion := AProtocolVersion;
  FIsInitialized := True;
  FUserName := AUserName;
  try
    ProcessRequest(AMessage, Result);
  finally
    FUserName := '';
    ForgetCancel;
  end;
end;

procedure TMCPBaseService.Run;
begin
  Serve(Input, Output);
end;

procedure TMCPBaseService.Serve(var AInput, AOutput: TextFile);
var
  InputLine, OutputLine: string;
  LReader: TMCPReader;
begin
  // Messages must be UTF-8; redirected handles default to the ANSI code page
  SetTextCodePage(AInput, CP_UTF8);
  SetTextCodePage(AOutput, CP_UTF8);
  // Another thread reads, and this one answers: one message at a time, in order.
  // The client ends the session by closing our input.
  LReader := TMCPReader.Create(Self, @AInput);
  try
    while LReader.Next(InputLine) do
    begin
      try
        DebugLog('Input: ' + InputLine);

        // Process request and generate response
        ProcessRequest(InputLine, OutputLine);

        // If there's a response, write it to stdout
        if not OutputLine.IsEmpty then
        begin
          DebugLog('Output: ' + OutputLine);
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
  except
    LReader.Abandon; // nobody takes our answers
    raise;
  end;
  LReader.Finish;
  ForgetCancel;
end;

end.
