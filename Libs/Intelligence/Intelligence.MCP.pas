unit Intelligence.MCP;

// TIntelligenceMCPServer - lets a chat use the tools of an MCP server, with any
// provider that supports functions. Say how to start the server, call Open, and
// give it to the chat:
//
//   MCPServer.Command := 'C:\Servers\WeatherMCPService.exe';
//   MCPServer.OnApproveCall := AskTheUser;
//   MCPServer.Open;
//   Chat.RegisterFunctions(MCPServer);
//
// The model decides which tools to call, and may be misled by what it reads. A
// tool can change files or send data, so each call needs the approval of your
// program unless you turn that off.
//
// No VCL or FMX. The server has to be a program on this computer, and so far
// that computer has to run Windows.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  MCP.Client,
  uLLM.Functions,
  Intelligence.Types;

type
  TMCPApproval = (
    maAsk,               // OnApproveCall decides about every call
    maAskUnlessReadOnly, // not about tools that only read, by the server's own account
    maNever              // every call goes ahead
  );

  TMCPApproveEvent = procedure(Sender: TObject; const ATool: TMCPTool; const AArguments: string;
    var AAllow: Boolean) of object;

  TIntelligenceMCPServer = class;

  // What the calls in other threads use. It outlives the component if need be.
  IMCPConnection = interface
    function Client: TMCPClient;
    // The component has gone, or is closed
    procedure Detach;
    function Run(const ATool: TMCPTool; const AArguments: string): string;
  end;

  TIntelligenceMCPServer = class(TComponent, IFunctionSource)
  private
    FConnection: IMCPConnection;
    FCommand: string;
    FArguments, FEnvironment, FStoredKeys, FAllowedTools: TStrings;
    FFolder: string;
    FToolPrefix: string;
    FApproval: TMCPApproval;
    FTimeLimit: Integer;
    FActive: Boolean;
    FOpening: Boolean;
    FTools: TArray<TMCPTool>;
    FToolsOutdated: Boolean;
    FOnApproveCall: TMCPApproveEvent;
    FOnOpened: TNotifyEvent;
    FOnError: TIntelligenceErrorEvent;
    FOnLog: TIntelligenceLogEvent;
    FOnCreateTransport: TFunc<TMCPTransport>;
    procedure SetArguments(AValue: TStrings);
    procedure SetEnvironment(AValue: TStrings);
    procedure SetStoredKeys(AValue: TStrings);
    procedure SetAllowedTools(AValue: TStrings);
    function GetProtocolVersion: string;
    function GetServerName: string;
    function GetInstructions: string;
    function NewConnection: IMCPConnection;
    function RequireClient: TMCPClient;
    function Offers(const ATool: TMCPTool): Boolean;
    function FunctionName(ARegistry: TFunctionRegistry; const ATool: string): string;
    // IFunctionSource
    procedure AddFunctionsTo(ARegistry: TFunctionRegistry);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // Starts the server and gets the list of its tools. Waits for that, which
    // takes long when a package manager has to download the server first.
    procedure Open;
    // The same without waiting. OnOpened or OnError follows.
    procedure OpenInBackground;
    // Ends the server. Chats that it was given to go on without its tools, and
    // have them again after the next Open.
    procedure Close;
    // Asks the server again. Not needed for servers that tell of a change, as
    // those of older revisions may do.
    procedure RefreshTools;
    // For the program itself, so without OnApproveCall. AArguments is a JSON
    // object. Raises EMCPError when the server cannot do it; the tool's own
    // failure is in the result.
    function CallTool(const AName: string; const AArguments: string = ''): TMCPToolResult;
    // True from Open to Close. If the server ends by itself in between, it is
    // started again at the next call.
    property Active: Boolean read FActive;
    property Opening: Boolean read FOpening;
    // All tools of the server, also those that AllowedTools leaves out
    property Tools: TArray<TMCPTool> read FTools;
    property ServerName: string read GetServerName;
    property ProtocolVersion: string read GetProtocolVersion;
    // What the server says about how to use its tools. You may want it in the
    // chat's SystemPrompt; it is not put there by itself, as it is the
    // server's text and not yours.
    property Instructions: string read GetInstructions;
    // For other ways to reach a server than starting a program
    property OnCreateTransport: TFunc<TMCPTransport> read FOnCreateTransport write FOnCreateTransport;
  published
    // A full path, or the name of a program in PATH such as npx or uvx.
    // Changes to this and the next ones take effect at the next Open.
    property Command: string read FCommand write FCommand;
    // One on each line, without quotes
    property Arguments: TStrings read FArguments write SetArguments;
    // For the server, as NAME=value. Keep keys and passwords out of here, as
    // it is stored in the form; they belong in StoredKeys.
    property Environment: TStrings read FEnvironment write SetEnvironment;
    // The same for secrets, as NAME=name of the key in the ApiKeyStore
    property StoredKeys: TStrings read FStoredKeys write SetStoredKeys;
    property WorkingFolder: string read FFolder write FFolder;
    // The tools that the chat gets, one on each line. Empty: all of them.
    property AllowedTools: TStrings read FAllowedTools write SetAllowedTools;
    // Put before the name of each tool, to tell those of several servers apart
    property ToolPrefix: string read FToolPrefix write FToolPrefix;
    property Approval: TMCPApproval read FApproval write FApproval default maAsk;
    // The longest a tool may take, in seconds. 0: no limit. The time limit of
    // the chat holds as well.
    property TimeLimit: Integer read FTimeLimit write FTimeLimit default 60;
    // In the main thread. The call waits for it. AAllow starts as False.
    property OnApproveCall: TMCPApproveEvent read FOnApproveCall write FOnApproveCall;
    property OnOpened: TNotifyEvent read FOnOpened write FOnOpened;
    // OpenInBackground failed
    property OnError: TIntelligenceErrorEvent read FOnError write FOnError;
    // What the server writes in its log, among others. In the main thread.
    property OnLog: TIntelligenceLogEvent read FOnLog write FOnLog;
  end;

implementation

uses
  System.Generics.Collections,
  uAIRequest,
  ApiKeyStore,
  MCP.Client.Process;

const
  // What all providers accept
  MAX_NAME = 64;

type
  // The question whether a tool may be called, on its way to the main thread
  TQuestion = class(TInterfacedObject)
    Answered: TEvent;
    Allow: Boolean;
    Abandoned: Boolean;
    constructor Create;
    destructor Destroy; override;
  end;

  TMCPConnection = class(TInterfacedObject, IMCPConnection)
  private
    FClient: TMCPClient;
    // Only used in the main thread
    FServer: TIntelligenceMCPServer;
    FDetached: Boolean;
    function Approved(const ATool: TMCPTool; const AArguments: string): Boolean;
    procedure Log(AMessage: string);
  public
    constructor Create(AServer: TIntelligenceMCPServer; AClient: TMCPClient);
    destructor Destroy; override;
    function Client: TMCPClient;
    procedure Detach;
    function Run(const ATool: TMCPTool; const AArguments: string): string;
  end;

{ TQuestion }

constructor TQuestion.Create;
begin
  inherited;
  Answered := TEvent.Create(nil, True, False, '');
end;

destructor TQuestion.Destroy;
begin
  Answered.Free;
  inherited;
end;

{ TMCPConnection }

constructor TMCPConnection.Create(AServer: TIntelligenceMCPServer; AClient: TMCPClient);
begin
  inherited Create;
  FServer := AServer;
  FClient := AClient;
  FClient.OnLog := Log;
  FClient.OnToolsChanged :=
    procedure
    var
      LKeep: IMCPConnection;
    begin
      LKeep := Self;
      TThread.Queue(nil,
        procedure
        begin
          if Assigned(LKeep) and Assigned(FServer) then
            FServer.FToolsOutdated := True;
        end);
    end;
end;

destructor TMCPConnection.Destroy;
begin
  FDetached := True; // nobody is left to tell
  FClient.Free;
  inherited;
end;

function TMCPConnection.Client: TMCPClient;
begin
  Result := FClient;
end;

procedure TMCPConnection.Detach;
begin
  FDetached := True;
  FServer := nil;
  FClient.Close;
end;

procedure TMCPConnection.Log(AMessage: string);
var
  LKeep: IMCPConnection;
  LMessage: string;
begin
  if FDetached then
    Exit;
  LKeep := Self;
  LMessage := AMessage;
  TThread.Queue(nil,
    procedure
    begin
      if Assigned(LKeep) and Assigned(FServer) and Assigned(FServer.FOnLog) then
        FServer.FOnLog(FServer, LMessage);
    end);
end;

// Not with Synchronize: the main thread may be waiting for this request to stop
// because its chat is being freed.
function TMCPConnection.Approved(const ATool: TMCPTool; const AArguments: string): Boolean;
var
  LQuestion: TQuestion;
  LKeep, LKeepQuestion: IInterface;
  LTool: TMCPTool;
  LArguments: string;
  LAsk: TThreadProcedure;
begin
  LQuestion := TQuestion.Create;
  LKeepQuestion := LQuestion;
  LKeep := Self;
  LTool := ATool;
  LArguments := AArguments;
  LAsk :=
    procedure
    begin
      try
        if not Assigned(LKeep) or not Assigned(LKeepQuestion) or LQuestion.Abandoned or not Assigned(FServer) then
          Exit;
        if (FServer.FApproval = maNever) or
           ((FServer.FApproval = maAskUnlessReadOnly) and LTool.ReadOnlyHint) then
          LQuestion.Allow := True
        else if Assigned(FServer.FOnApproveCall) then
          FServer.FOnApproveCall(FServer, LTool, LArguments, LQuestion.Allow);
      finally
        LQuestion.Answered.SetEvent;
      end;
    end;
  if TThread.CurrentThread.ThreadID = MainThreadID then
    LAsk()
  else
  begin
    TThread.Queue(nil, LAsk);
    try
      while (LQuestion.Answered.WaitFor(50) <> wrSignaled) and not FDetached do
        FClient.CheckStopped;
    except
      LQuestion.Abandoned := True;
      raise;
    end;
  end;
  Result := LQuestion.Allow and not FDetached;
end;

// The model gets to read what went wrong, and may try something else. Only
// when the request itself has to stop is an exception raised.
function TMCPConnection.Run(const ATool: TMCPTool; const AArguments: string): string;
var
  LResult: TMCPToolResult;
begin
  if not FDetached and not Approved(ATool, AArguments) then
    if not FDetached then
      Exit('Error: the user did not allow this call');
  FClient.CheckStopped; // the user may have taken a while
  try
    if FDetached then
      raise EMCPError.Create('the MCP server was closed');
    if not FClient.IsOpen then
    begin
      Log('The MCP server is started again');
      FClient.Open;
      if FDetached then // in the meantime
      begin
        FClient.Close;
        raise EMCPError.Create('the MCP server was closed');
      end;
    end;
    LResult := FClient.CallTool(ATool.Name, AArguments);
    Result := LResult.Text;
    if LResult.IsError and not Result.StartsWith('Error', True) then
      Result := 'Error: ' + Result;
  except
    on E: ELLMStopped do
    begin
      FClient.CheckStopped; // raises when the whole request has to stop
      if not (E is ELLMTimeLimit) then
        raise;
      Result := 'Error: the tool took too long';
    end;
    on E: EMCPError do
      Result := 'Error: ' + E.Message;
  end;
end;

{ TIntelligenceMCPServer }

constructor TIntelligenceMCPServer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FArguments := TStringList.Create;
  FEnvironment := TStringList.Create;
  FStoredKeys := TStringList.Create;
  FAllowedTools := TStringList.Create;
  FTimeLimit := 60;
end;

destructor TIntelligenceMCPServer.Destroy;
begin
  Close;
  FArguments.Free;
  FEnvironment.Free;
  FStoredKeys.Free;
  FAllowedTools.Free;
  inherited;
end;

procedure TIntelligenceMCPServer.SetArguments(AValue: TStrings);
begin
  FArguments.Assign(AValue);
end;

procedure TIntelligenceMCPServer.SetEnvironment(AValue: TStrings);
begin
  FEnvironment.Assign(AValue);
end;

procedure TIntelligenceMCPServer.SetStoredKeys(AValue: TStrings);
begin
  FStoredKeys.Assign(AValue);
end;

procedure TIntelligenceMCPServer.SetAllowedTools(AValue: TStrings);
begin
  FAllowedTools.Assign(AValue);
end;

function TIntelligenceMCPServer.GetProtocolVersion: string;
begin
  Result := '';
  if Assigned(FConnection) then
    Result := FConnection.Client.ProtocolVersion;
end;

function TIntelligenceMCPServer.GetServerName: string;
begin
  Result := '';
  if Assigned(FConnection) then
    Result := FConnection.Client.ServerName;
end;

function TIntelligenceMCPServer.GetInstructions: string;
begin
  Result := '';
  if Assigned(FConnection) then
    Result := FConnection.Client.Instructions;
end;

function TIntelligenceMCPServer.NewConnection: IMCPConnection;
var
  LTransport: TMCPTransport;
  LClient: TMCPClient;
  LEnvironment: TStringList;
  I: Integer;
  LKey: string;
begin
  if csDesigning in ComponentState then
    raise EIntelligenceError.Create('An MCP server cannot be opened in the form designer');
  if Assigned(FOnCreateTransport) then
    LTransport := FOnCreateTransport()
  else
  begin
    LEnvironment := TStringList.Create;
    try
      LEnvironment.Assign(FEnvironment);
      for I := 0 to FStoredKeys.Count - 1 do
        if FStoredKeys[I].Trim <> '' then
        begin
          LKey := TApiKeyStore.GetInstance.LoadApiKey(FStoredKeys.ValueFromIndex[I]);
          if LKey = '' then
            raise EIntelligenceError.CreateFmt('There is no key "%s" in the ApiKeyStore', [FStoredKeys.ValueFromIndex[I]]);
          LEnvironment.Add(FStoredKeys.Names[I] + '=' + LKey);
        end;
      LTransport := TMCPProcessTransport.Create(FCommand, FArguments.ToStringArray,
        LEnvironment.ToStringArray, FFolder);
    finally
      LEnvironment.Free;
    end;
  end;
  LClient := TMCPClient.Create(LTransport);
  LClient.TimeLimit := FTimeLimit;
  Result := TMCPConnection.Create(Self, LClient);
end;

function TIntelligenceMCPServer.RequireClient: TMCPClient;
begin
  if not FActive then
    raise EMCPError.Create('The MCP server is not open. Call Open first.');
  Result := FConnection.Client;
  if not Result.IsOpen then
    Result.Open;
end;

procedure TIntelligenceMCPServer.Open;
var
  LConnection: IMCPConnection;
begin
  if FActive then
    Exit;
  Close; // one that is being opened
  LConnection := NewConnection;
  try
    LConnection.Client.Open;
    FTools := LConnection.Client.ListTools;
  except
    LConnection.Detach;
    raise;
  end;
  FConnection := LConnection;
  FToolsOutdated := False;
  FActive := True;
  if Assigned(FOnOpened) then
    FOnOpened(Self);
end;

procedure TIntelligenceMCPServer.OpenInBackground;
var
  LConnection: IMCPConnection;
begin
  if FActive or FOpening then
    Exit;
  LConnection := NewConnection;
  FConnection := LConnection;
  FOpening := True;
  TThread.CreateAnonymousThread(
    procedure
    var
      LTools: TArray<TMCPTool>;
      LError: TObject;
    begin
      LError := nil;
      try
        LConnection.Client.Open;
        LTools := LConnection.Client.ListTools;
      except
        LError := AcquireExceptionObject as TObject;
      end;
      TThread.Queue(nil,
        procedure
        var
          LUnhandled: Exception;
        begin
          try
            // Closed or freed in the meantime. In that case Self may not exist.
            if not Assigned((LConnection as TMCPConnection).FServer) then
            begin
              LConnection.Client.Close;
              Exit;
            end;
            FOpening := False;
            if Assigned(LError) then
            begin
              Close;
              if not Assigned(FOnError) then
              begin
                LUnhandled := LError as Exception;
                LError := nil;
                raise LUnhandled; // the program shows it
              end;
              FOnError(Self, LError as Exception);
              Exit;
            end;
            FTools := LTools;
            FToolsOutdated := False;
            FActive := True;
            if Assigned(FOnOpened) then
              FOnOpened(Self);
          finally
            LError.Free;
          end;
        end);
    end).Start;
end;

procedure TIntelligenceMCPServer.Close;
var
  LConnection: IMCPConnection;
begin
  FActive := False;
  FOpening := False;
  FTools := nil;
  LConnection := FConnection;
  FConnection := nil;
  if Assigned(LConnection) then
    LConnection.Detach;
end;

procedure TIntelligenceMCPServer.RefreshTools;
begin
  FTools := RequireClient.ListTools;
  FToolsOutdated := False;
end;

function TIntelligenceMCPServer.CallTool(const AName, AArguments: string): TMCPToolResult;
begin
  Result := RequireClient.CallTool(AName, AArguments);
end;

{ --- For the chat --- }

function TIntelligenceMCPServer.Offers(const ATool: TMCPTool): Boolean;
var
  LName: string;
begin
  Result := Trim(FAllowedTools.Text) = '';
  for LName in FAllowedTools do
    Result := Result or (LName.Trim = ATool.Name);
end;

// Providers allow fewer characters in a name than MCP does. Another tool may
// have the name already, which would make the request fail.
function TIntelligenceMCPServer.FunctionName(ARegistry: TFunctionRegistry; const ATool: string): string;
var
  I, LNumber: Integer;
  LBase, LSuffix: string;
begin
  LBase := FToolPrefix + ATool;
  for I := 1 to LBase.Length do
    if not CharInSet(LBase[I], ['a'..'z', 'A'..'Z', '0'..'9', '_', '-']) then
      LBase[I] := '_';
  if not CharInSet(LBase[1], ['a'..'z', 'A'..'Z', '_']) then
    LBase := '_' + LBase;
  Result := LBase.Substring(0, MAX_NAME);
  LNumber := 1;
  while ARegistry.Contains(Result) do
  begin
    Inc(LNumber);
    LSuffix := '_' + LNumber.ToString;
    Result := LBase.Substring(0, MAX_NAME - LSuffix.Length) + LSuffix;
  end;
end;

procedure TIntelligenceMCPServer.AddFunctionsTo(ARegistry: TFunctionRegistry);

  // A procedure of its own, as each handler has to keep its own tool
  procedure Add(const AConnection: IMCPConnection; const ATool: TMCPTool);
  var
    LTool: TMCPTool;
    LConnection: IMCPConnection;
    LSchema: TJSONValue;
  begin
    LTool := ATool;
    LConnection := AConnection;
    LSchema := TJSONObject.ParseJSONValue(ATool.InputSchema);
    if not (LSchema is TJSONObject) then
    begin
      LSchema.Free;
      Exit;
    end;
    TJSONObject(LSchema).RemovePair('$schema').Free;
    // Some providers refuse a schema without them
    if not Assigned(TJSONObject(LSchema).GetValue('type')) then
      TJSONObject(LSchema).AddPair('type', 'object');
    if not Assigned(TJSONObject(LSchema).GetValue('properties')) then
      TJSONObject(LSchema).AddPair('properties', TJSONObject.Create);
    ARegistry.RegisterFunction(FunctionName(ARegistry, LTool.Name), LTool.Description, TJSONObject(LSchema),
      function(const AArguments: TJSONObject): string
      begin
        Result := LConnection.Run(LTool, AArguments.ToJSON);
      end, True);
  end;

var
  LTool: TMCPTool;
begin
  if not FActive then
    Exit;
  if (FApproval <> maNever) and not Assigned(FOnApproveCall) then
    raise EIntelligenceError.CreateFmt('%s needs OnApproveCall to decide whether a tool may be called. ' +
      'Set Approval to maNever to allow every call.', [Name]);
  if FToolsOutdated then
    RefreshTools;
  for LTool in FTools do
    if Offers(LTool) then
      Add(FConnection, LTool);
end;

end.
