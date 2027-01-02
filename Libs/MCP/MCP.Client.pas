unit MCP.Client;

// Uses the tools, resources and prompts of an MCP server:
// https://modelcontextprotocol.io/specification
//
// Understands revision 2026-07-28, in which each request stands on its own, and
// the older ones, which open with a handshake. Open finds out which of them the
// server speaks. How the messages travel is up to the transport; see
// MCP.Client.Process for a server that is a program on this computer, and
// MCP.Client.Http for one at a web address.
//
// For a component that gives the tools to a chat, see Intelligence.MCP.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  uAIRequest;

type
  EMCPError = class(Exception)
  private
    FCode: Integer;
  public
    constructor CreateCode(ACode: Integer; const AMessage: string);
    // The JSON-RPC error code of the server, or 0
    property Code: Integer read FCode;
  end;

  TMCPTool = record
    Name: string;
    Title: string; // for people; may be empty
    Description: string;
    InputSchema: string; // JSON Schema of the arguments
    // What the server says about the tool. Nothing makes it tell the truth.
    ReadOnlyHint: Boolean;
    DestructiveHint: Boolean;
  end;

  // Carries messages to and from a server. Each is one JSON text. When a
  // request cannot be delivered, a transport may answer it itself, with one of
  // the error codes below.
  TMCPTransport = class abstract
  private
    FOnMessage: TProc<string>;
    FOnClosed: TProc<string>;
    FOnLog: TProc<string>;
  protected
    procedure DoMessage(const AMessage: string);
    procedure DoClosed(const AReason: string);
    procedure DoLog(const AMessage: string);
  public
    // May be used again after Close
    procedure Open; virtual; abstract;
    // No more events follow once it returns
    procedure Close; virtual; abstract;
    // Does not wait for the server. May be called from any thread.
    procedure Send(const AMessage: string); virtual; abstract;
    // The revision that the messages after this one are in
    procedure UseVersion(const AVersion: string); virtual;
    // The server has forgotten us, and a new handshake follows. Requests that
    // are still under way go on.
    procedure ForgetSession; virtual;
    // False when the tool cannot be used over this connection
    function AcceptTool(const ATool: TMCPTool; out AReason: string): Boolean; virtual;
    // True when silence only means that the server is slow
    function AlwaysAnswers: Boolean; virtual;
    // Follows ERROR_SIGN_IN. Has the user sign in and waits for it; raises when
    // nothing comes of it. AStop tells when to give up.
    procedure SignIn(const AStop: TFunc<Boolean>); virtual;
    // These fire in a thread of the transport
    property OnMessage: TProc<string> read FOnMessage write FOnMessage;
    // The server ended the connection; not after Close
    property OnClosed: TProc<string> read FOnClosed write FOnClosed;
    property OnLog: TProc<string> read FOnLog write FOnLog;
  end;

  TMCPToolResult = record
    Text: string;
    IsError: Boolean; // the tool ran and failed; Text says why
    JSON: string; // the whole result, with pictures and the like
  end;

  // Something that can be read from a server, such as a file
  TMCPResourceInfo = record
    Uri: string;
    Name: string;
    Title: string; // for people; may be empty
    Description: string;
    MimeType: string; // may be empty
    Size: Int64; // in bytes; -1 when the server does not say
    // The title, or else the name
    function Caption: string;
  end;

  // A whole family of resources. Put your own values in place of the {names}
  // in UriTemplate (see RFC 6570), and read the result with ReadResource.
  TMCPResourceTemplate = record
    UriTemplate: string;
    Name: string;
    Title: string;
    Description: string;
    MimeType: string;
  end;

  TMCPContentKind = (
    mckText,
    mckImage,
    mckAudio,
    mckFile, // from a resource: Text, or Data when it is not text
    mckLink, // to a resource that is not included
    mckOther
  );

  // From a server, so nothing in it is to be trusted
  TMCPContent = record
  private
    procedure ReadFile(AValue: TJSONValue);
    procedure ReadBlock(AValue: TJSONValue);
  public
    Kind: TMCPContentKind;
    Text: string;
    Data: TBytes;
    MimeType: string; // may be empty
    Uri: string;
    Name: string; // of a link
    // For people or a model to read. Says so when it is not text.
    function AsText: string;
  end;

  TMCPPromptArgument = record
    Name: string;
    Title: string;
    Description: string;
    Required: Boolean;
  end;

  // A text that a server has ready for the user, with values to fill in
  TMCPPromptInfo = record
    Name: string;
    Title: string; // for people; may be empty
    Description: string;
    Arguments: TArray<TMCPPromptArgument>;
    function Caption: string;
  end;

  TMCPPromptMessage = record
    Role: string; // user or assistant
    Content: TMCPContent;
  end;

  TMCPPromptResult = record
    Description: string;
    Messages: TArray<TMCPPromptMessage>;
  end;

  // All methods may be called from several threads at once. They wait for the
  // server, and stop with ELLMCancelled or ELLMTimeLimit as other requests do.
  TMCPClient = class(TAIService)
  private type
    TPending = class
      Event: TEvent;
      Reply: TJSONObject; // owned; nil when the connection ended
      constructor Create;
      destructor Destroy; override;
    end;
  private
    FTransport: TMCPTransport;
    FClientName, FClientVersion: string;
    FLock: TCriticalSection; // for FPending, FOpen, FCloseReason
    FOpenLock: TCriticalSection; // one Open or Close at a time
    FPending: TObjectDictionary<Integer, TPending>;
    FLastId: Integer;
    FOpen: Boolean;      // the server is ready for requests
    FOpenCount: Integer;
    FConnected: Boolean; // the transport is open
    FClosing: Boolean;
    FCloseReason: string;
    FStateless: Boolean;
    FProtocolVersion: string;
    FServerName, FServerVersion: string;
    FInstructions: string;
    FHasTools, FHasResources, FHasPrompts: Boolean;
    FProbeMilliseconds: Integer;
    FOpenSeconds: Integer;
    FOnToolsChanged: TProc;
    procedure Receive(AMessage: string);
    procedure ReceiveOne(AMessage: TJSONObject);
    procedure AnswerServer(AId: TJSONValue; const AMethod: string);
    procedure ConnectionEnded(AReason: string);
    procedure UseCapabilities(AResult: TJSONObject);
    procedure CheckOpen;
    // Gives each item of a list to AWork, from all of its pages
    procedure ListAll(const AMethod, AList: string; const AWork: TProc<TJSONValue>);
    procedure Connect;
    procedure Disconnect;
    procedure DoOpen(ANewSession: Boolean);
    procedure OpenWithHandshake(AProbe: TPending);
    procedure UseDiscovered(AResult: TJSONObject);
    function GetIsOpen: Boolean;
    function NewPending(out AId: Integer): TPending;
    procedure RemovePending(AId: Integer);
    procedure SendRequest(AId: Integer; const AMethod: string; AParams: TJSONObject; AStateless: Boolean);
    procedure Notify(const AMethod: string; AParams: TJSONObject);
    procedure RaiseEnded;
    // The result of AReply, which stays the owner. Raises what it says is wrong.
    function ResultOf(AReply: TJSONObject): TJSONObject;
    // False when it takes too long. Raises when this thread's work has to stop.
    function WaitForReply(APending: TPending; AMilliseconds: Cardinal): Boolean;
    // Owns AParams. The caller owns the reply.
    function RequestOnce(const AMethod: string; AParams: TJSONObject): TJSONObject;
    // The same, in a new session when the server has ended the old one
    function RequestInSession(const AMethod: string; AParams: TJSONObject): TJSONObject;
    // Does AWork, and again after the user has signed in when that is needed
    procedure WithSignIn(const AWork: TProc);
    // The same as RequestInSession, with a sign-in
    function Request(const AMethod: string; AParams: TJSONObject): TJSONObject;
  public
    // Owns ATransport. The name and version are those of your program; the
    // server gets to see them.
    constructor Create(ATransport: TMCPTransport; const AClientName: string = 'Delphi MCP client';
      const AClientVersion: string = '1.0');
    destructor Destroy; override;
    procedure Open;
    // Requests that are still waiting fail with EMCPError
    procedure Close;
    function ListTools: TArray<TMCPTool>;
    // AArguments is a JSON object, or ''
    function CallTool(const AName: string; const AArguments: string = ''): TMCPToolResult;
    // These lists are empty when the server has no such thing
    function ListResources: TArray<TMCPResourceInfo>;
    function ListResourceTemplates: TArray<TMCPResourceTemplate>;
    // Usually one, but a folder may give all of its files
    function ReadResource(const AUri: string): TArray<TMCPContent>;
    function ListPrompts: TArray<TMCPPromptInfo>;
    // AArguments are Name=value
    function GetPrompt(const AName: string; const AArguments: TArray<string> = nil): TMCPPromptResult;
    // Raises ELLMStopped when the request that this thread works on has to stop
    procedure CheckStopped;

    // False as well when the server has ended by itself
    property IsOpen: Boolean read GetIsOpen;
    property ProtocolVersion: string read FProtocolVersion;
    property ServerName: string read FServerName;
    property ServerVersion: string read FServerVersion;
    // What the server says about how to use it
    property Instructions: string read FInstructions;
    // A server of an older revision may keep silent when asked about the new
    // one. After this long it is taken to be old.
    property ProbeMilliseconds: Integer read FProbeMilliseconds write FProbeMilliseconds;
    // The longest Open waits for the handshake, in seconds. It may take a while
    // when a package manager has to download the server first.
    property OpenSeconds: Integer read FOpenSeconds write FOpenSeconds;
    // The server has other tools now. Fires in a thread of the transport. Only
    // servers of the older revisions tell.
    property OnToolsChanged: TProc read FOnToolsChanged write FOnToolsChanged;
  end;

const
  // From a transport: the request did not get an answer from the server
  ERROR_NO_ANSWER = 1;
  // From a transport: the server no longer knows us, and did not do the request
  ERROR_SESSION_ENDED = 2;
  // From a transport: the user has to sign in first. See SignIn.
  ERROR_SIGN_IN = 3;

implementation

uses
  System.NetEncoding;

const
  STATELESS_VERSION = '2026-07-28';
  // Newest first
  HANDSHAKE_VERSIONS: array[0..3] of string = ('2025-11-25', '2025-06-18', '2025-03-26', '2024-11-05');

  // Only servers of the new revision have these
  ERROR_HEADER_MISMATCH = -32020;
  ERROR_MISSING_CAPABILITY = -32021;
  ERROR_UNSUPPORTED_VERSION = -32022;
  ERROR_METHOD_NOT_FOUND = -32601;
  // A server that keeps handing out pages must not keep us busy for ever
  MAX_PAGES = 1000;

{ EMCPError }

constructor EMCPError.CreateCode(ACode: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  FCode := ACode;
end;

{ TMCPResourceInfo }

function TMCPResourceInfo.Caption: string;
begin
  Result := Title;
  if Result = '' then
    Result := Name;
  if Result = '' then
    Result := Uri;
end;

{ TMCPPromptInfo }

function TMCPPromptInfo.Caption: string;
begin
  Result := Title;
  if Result = '' then
    Result := Name;
end;

{ TMCPContent }

// What the specification calls the contents of a resource
procedure TMCPContent.ReadFile(AValue: TJSONValue);
var
  LBlob: string;
begin
  Kind := mckFile;
  Uri := AValue.GetValue<string>('uri', '');
  MimeType := AValue.GetValue<string>('mimeType', '');
  Text := AValue.GetValue<string>('text', '');
  if AValue.TryGetValue<string>('blob', LBlob) then
    Data := TNetEncoding.Base64.DecodeStringToBytes(LBlob);
end;

procedure TMCPContent.ReadBlock(AValue: TJSONValue);
var
  LType: string;
  LFile: TJSONObject;
begin
  LType := AValue.GetValue<string>('type', '');
  MimeType := AValue.GetValue<string>('mimeType', '');
  if LType = 'text' then
  begin
    Kind := mckText;
    Text := AValue.GetValue<string>('text', '');
  end
  else if (LType = 'image') or (LType = 'audio') then
  begin
    Kind := mckImage;
    if LType = 'audio' then
      Kind := mckAudio;
    Data := TNetEncoding.Base64.DecodeStringToBytes(AValue.GetValue<string>('data', ''));
  end
  else if (LType = 'resource') and AValue.TryGetValue<TJSONObject>('resource', LFile) then
    ReadFile(LFile)
  else if LType = 'resource_link' then
  begin
    Kind := mckLink;
    Uri := AValue.GetValue<string>('uri', '');
    Name := AValue.GetValue<string>('name', '');
  end
  else
  begin
    Kind := mckOther;
    Name := LType;
  end;
end;

function TMCPContent.AsText: string;
begin
  case Kind of
    mckText:
      Result := Text;
    mckFile:
      if Data = nil then
        Result := Text
      else
        Result := '[file ' + Uri + ']';
    mckLink:
      Result := '[link ' + Uri + ' ' + Name + ']';
    mckImage:
      Result := Format('[image %s, which cannot be shown here]', [MimeType]);
    mckAudio:
      Result := Format('[audio %s, which cannot be shown here]', [MimeType]);
  else
    Result := Format('[%s %s, which cannot be shown here]', [Name, MimeType]);
  end;
end;

{ TMCPTransport }

procedure TMCPTransport.DoMessage(const AMessage: string);
begin
  if Assigned(FOnMessage) then
    FOnMessage(AMessage);
end;

procedure TMCPTransport.DoClosed(const AReason: string);
begin
  if Assigned(FOnClosed) then
    FOnClosed(AReason);
end;

procedure TMCPTransport.DoLog(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AMessage);
end;

procedure TMCPTransport.UseVersion(const AVersion: string);
begin
  // Most do not care
end;

procedure TMCPTransport.SignIn(const AStop: TFunc<Boolean>);
begin
  raise EMCPError.Create('Signing in is not possible over this connection');
end;

procedure TMCPTransport.ForgetSession;
begin
  // Only for those that have sessions
end;

function TMCPTransport.AcceptTool(const ATool: TMCPTool; out AReason: string): Boolean;
begin
  AReason := '';
  Result := True;
end;

function TMCPTransport.AlwaysAnswers: Boolean;
begin
  Result := False;
end;

{ TMCPClient.TPending }

constructor TMCPClient.TPending.Create;
begin
  inherited;
  Event := TEvent.Create(nil, True, False, '');
end;

destructor TMCPClient.TPending.Destroy;
begin
  Reply.Free;
  Event.Free;
  inherited;
end;

{ TMCPClient }

constructor TMCPClient.Create(ATransport: TMCPTransport; const AClientName, AClientVersion: string);
begin
  inherited Create;
  FTransport := ATransport;
  FClientName := AClientName;
  FClientVersion := AClientVersion;
  FLock := TCriticalSection.Create;
  FOpenLock := TCriticalSection.Create;
  FPending := TObjectDictionary<Integer, TPending>.Create([doOwnsValues]);
  FProbeMilliseconds := 5000;
  FOpenSeconds := 60;
  TimeLimit := 60;
  FTransport.OnMessage := Receive;
  FTransport.OnClosed := ConnectionEnded;
  FTransport.OnLog :=
    procedure(AMessage: string)
    begin
      if Assigned(OnLog) then
        OnLog(AMessage);
    end;
end;

destructor TMCPClient.Destroy;
begin
  if Assigned(FOpenLock) then
    Close;
  FTransport.Free;
  FPending.Free;
  FOpenLock.Free;
  FLock.Free;
  inherited;
end;

procedure TMCPClient.CheckStopped;
begin
  FRequests.CheckStopped;
end;

function TMCPClient.GetIsOpen: Boolean;
begin
  FLock.Enter;
  try
    Result := FOpen;
  finally
    FLock.Leave;
  end;
end;

{ --- Messages --- }

function TMCPClient.NewPending(out AId: Integer): TPending;
begin
  FLock.Enter;
  try
    if FClosing or not FConnected then
      RaiseEnded;
    Inc(FLastId);
    AId := FLastId;
    Result := TPending.Create;
    FPending.Add(AId, Result);
  finally
    FLock.Leave;
  end;
end;

procedure TMCPClient.RemovePending(AId: Integer);
begin
  FLock.Enter;
  try
    FPending.Remove(AId);
  finally
    FLock.Leave;
  end;
end;

procedure TMCPClient.RaiseEnded;
begin
  if FCloseReason <> '' then
    raise EMCPError.Create(FCloseReason)
  else
    raise EMCPError.Create('The MCP server is not open');
end;

// Owns AParams
procedure TMCPClient.SendRequest(AId: Integer; const AMethod: string; AParams: TJSONObject; AStateless: Boolean);
var
  LRequest, LMeta: TJSONObject;
begin
  LRequest := TJSONObject.Create;
  try
    LRequest.AddPair('jsonrpc', '2.0');
    LRequest.AddPair('id', TJSONNumber.Create(AId));
    LRequest.AddPair('method', AMethod);
    LRequest.AddPair('params', AParams);
    if AStateless then
    begin
      LMeta := TJSONObject.Create;
      AParams.AddPair('_meta', LMeta);
      LMeta.AddPair('io.modelcontextprotocol/protocolVersion', STATELESS_VERSION);
      LMeta.AddPair('io.modelcontextprotocol/clientCapabilities', TJSONObject.Create);
      LMeta.AddPair('io.modelcontextprotocol/clientInfo',
        TJSONObject.Create.AddPair('name', FClientName).AddPair('version', FClientVersion));
    end;
    FTransport.Send(LRequest.ToJSON);
  finally
    LRequest.Free;
  end;
end;

// Owns AParams, which may be nil
procedure TMCPClient.Notify(const AMethod: string; AParams: TJSONObject);
var
  LMessage: TJSONObject;
begin
  LMessage := TJSONObject.Create;
  try
    LMessage.AddPair('jsonrpc', '2.0');
    LMessage.AddPair('method', AMethod);
    if Assigned(AParams) then
      LMessage.AddPair('params', AParams);
    FTransport.Send(LMessage.ToJSON);
  finally
    LMessage.Free;
  end;
end;

procedure TMCPClient.Receive(AMessage: string);
var
  LValue, LItem: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AMessage);
  try
    if LValue is TJSONObject then
      ReceiveOne(TJSONObject(LValue))
    else if LValue is TJSONArray then // revision 2025-03-26 allows several at once
    begin
      for LItem in TJSONArray(LValue) do
        if LItem is TJSONObject then
          ReceiveOne(TJSONObject(LItem));
    end
    else if Assigned(OnLog) then // some servers write other things among the messages
      OnLog('Not a message: ' + AMessage);
  finally
    LValue.Free;
  end;
end;

procedure TMCPClient.ReceiveOne(AMessage: TJSONObject);
var
  LId: TJSONValue;
  LMethod: string;
  LNumber: Integer;
  LPending: TPending;
begin
  LId := AMessage.GetValue('id');
  if AMessage.GetValue('method') is TJSONString then
  begin
    LMethod := AMessage.GetValue('method').Value;
    if Assigned(LId) then
      AnswerServer(LId, LMethod)
    else if LMethod = 'notifications/tools/list_changed' then
    begin
      if Assigned(FOnToolsChanged) then
        FOnToolsChanged();
    end
    else if (LMethod = 'notifications/message') and Assigned(OnLog) then
      OnLog(AMessage.ToJSON);
    Exit;
  end;

  if not Assigned(LId) or not TryStrToInt(LId.Value, LNumber) then
    Exit;
  FLock.Enter;
  try
    // One that was given up may still be answered
    if FPending.TryGetValue(LNumber, LPending) and not Assigned(LPending.Reply) then
    begin
      LPending.Reply := AMessage.Clone as TJSONObject;
      LPending.Event.SetEvent;
    end;
  finally
    FLock.Leave;
  end;
end;

// Servers of the older revisions can ask things too. We offer none of it, but
// one that gets no answer may wait for ever.
procedure TMCPClient.AnswerServer(AId: TJSONValue; const AMethod: string);
var
  LAnswer: TJSONObject;
begin
  LAnswer := TJSONObject.Create;
  try
    LAnswer.AddPair('jsonrpc', '2.0');
    LAnswer.AddPair('id', AId.Clone as TJSONValue);
    if AMethod = 'ping' then
      LAnswer.AddPair('result', TJSONObject.Create)
    else
      LAnswer.AddPair('error', TJSONObject.Create
        .AddPair('code', TJSONNumber.Create(-32601))
        .AddPair('message', 'Method not found: ' + AMethod));
    FTransport.Send(LAnswer.ToJSON);
  finally
    LAnswer.Free;
  end;
end;

procedure TMCPClient.ConnectionEnded(AReason: string);
var
  LPending: TPending;
begin
  FLock.Enter;
  try
    FOpen := False;
    FConnected := False;
    FCloseReason := AReason;
    for LPending in FPending.Values do
      LPending.Event.SetEvent;
  finally
    FLock.Leave;
  end;
end;

function TMCPClient.ResultOf(AReply: TJSONObject): TJSONObject;
var
  LError: TJSONObject;
  LType: string;
begin
  if not Assigned(AReply) then
  begin
    FLock.Enter;
    try
      RaiseEnded;
    finally
      FLock.Leave;
    end;
  end;
  if AReply.GetValue('error') is TJSONObject then
  begin
    LError := TJSONObject(AReply.GetValue('error'));
    raise EMCPError.CreateCode(LError.GetValue<Integer>('code', 0),
      LError.GetValue<string>('message', 'The MCP server reported an error'));
  end;
  if not (AReply.GetValue('result') is TJSONObject) then
    raise EMCPError.Create('The MCP server sent an answer without a result');
  Result := TJSONObject(AReply.GetValue('result'));
  // Older revisions do not have this
  LType := Result.GetValue<string>('resultType', 'complete');
  if LType = 'input_required' then
    raise EMCPError.Create('The MCP server asks for more input, which this program does not support')
  else if LType <> 'complete' then
    raise EMCPError.CreateFmt('The MCP server sent an unknown kind of result: %s', [LType]);
end;

procedure TMCPClient.WithSignIn(const AWork: TProc);
const
  // The second time is for a server that turns out to want more permissions
  MAX_SIGN_INS = 2;
var
  I: Integer;

  procedure CheckClosing;
  begin
    FLock.Enter;
    try
      if FClosing then
        RaiseEnded;
    finally
      FLock.Leave;
    end;
  end;

begin
  for I := 0 to MAX_SIGN_INS do
  begin
    try
      AWork();
      Exit;
    except
      on E: EMCPError do
        if (E.Code <> ERROR_SIGN_IN) or (I = MAX_SIGN_INS) then
          raise;
    end;
    CheckClosing;
    try
      FTransport.SignIn(
        function: Boolean
        begin
          Result := FClosing;
        end);
    except
      CheckClosing; // says so better
      raise;
    end;
    CheckClosing;
  end;
end;

function TMCPClient.Request(const AMethod: string; AParams: TJSONObject): TJSONObject;
var
  LReply: TJSONObject;
begin
  LReply := nil;
  try
    WithSignIn(
      procedure
      begin
        LReply := RequestInSession(AMethod, AParams.Clone as TJSONObject);
      end);
  finally
    AParams.Free;
  end;
  Result := LReply;
end;

function TMCPClient.RequestInSession(const AMethod: string; AParams: TJSONObject): TJSONObject;
var
  LCopy: TJSONObject;
  LCount: Integer;
begin
  LCopy := AParams.Clone as TJSONObject;
  try
    FLock.Enter;
    LCount := FOpenCount;
    FLock.Leave;
    try
      Result := RequestOnce(AMethod, AParams);
      Exit;
    except
      on E: EMCPError do
        if E.Code <> ERROR_SESSION_ENDED then
          raise;
    end;
    FLock.Enter;
    try
      if FClosing then
        RaiseEnded;
      if FOpenCount = LCount then // no other thread was first
        FOpen := False;
    finally
      FLock.Leave;
    end;
    DoOpen(True);
    Result := LCopy;
    LCopy := nil;
    Result := RequestOnce(AMethod, Result);
  finally
    LCopy.Free;
  end;
end;

function TMCPClient.WaitForReply(APending: TPending; AMilliseconds: Cardinal): Boolean;
var
  LEnd: UInt64;
begin
  LEnd := TThread.GetTickCount64 + AMilliseconds;
  repeat
    Result := APending.Event.WaitFor(50) = wrSignaled;
    if not Result then
      FRequests.CheckStopped;
  until Result or (TThread.GetTickCount64 >= LEnd);
end;

function TMCPClient.RequestOnce(const AMethod: string; AParams: TJSONObject): TJSONObject;
var
  LPending: TPending;
  LId: Integer;
  LOwned: TJSONObject;
begin
  LOwned := AParams;
  try
    FRequests.CheckStopped;
    LPending := NewPending(LId);
    try
      try
        FRequests.RunStoppable(
          procedure
          begin
            LPending.Event.SetEvent;
          end,
          procedure
          begin
            LOwned := nil;
            SendRequest(LId, AMethod, AParams, FStateless);
            LPending.Event.WaitFor(INFINITE);
          end);
      except
        on ELLMStopped do
        begin
          Notify('notifications/cancelled', TJSONObject.Create
            .AddPair('requestId', TJSONNumber.Create(LId)));
          raise;
        end;
      end;
      FLock.Enter;
      try
        Result := LPending.Reply;
        LPending.Reply := nil;
      finally
        FLock.Leave;
      end;
    finally
      RemovePending(LId);
    end;
  finally
    LOwned.Free;
  end;
  try
    ResultOf(Result);
  except
    Result.Free;
    raise;
  end;
end;

{ --- Opening --- }

procedure TMCPClient.Connect;
begin
  FLock.Enter;
  try
    FCloseReason := '';
    FConnected := True; // before it can report that the server has ended
  finally
    FLock.Leave;
  end;
  try
    FTransport.Open;
  except
    FLock.Enter;
    try
      FConnected := False;
    finally
      FLock.Leave;
    end;
    raise;
  end;
end;

procedure TMCPClient.Disconnect;
var
  LPending: TPending;
begin
  FTransport.Close;
  FLock.Enter;
  try
    FOpen := False;
    FConnected := False;
    // Nobody is going to answer these any more
    for LPending in FPending.Values do
      LPending.Event.SetEvent;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPClient.Open;
begin
  WithSignIn(
    procedure
    begin
      DoOpen(False);
    end);
end;

// ANewSession: over the connection that there is
procedure TMCPClient.DoOpen(ANewSession: Boolean);
var
  LProbe: TPending;
  LId: Integer;
  LError: TJSONObject;
  LSupported: TJSONArray;
  LItem: TJSONValue;
  LVersion: string;
  LKnown, LEnded: Boolean;
  LCode: Integer;
begin
  FOpenLock.Enter;
  try
    if IsOpen then
      Exit;
    if ANewSession then
      FTransport.ForgetSession
    else
    begin
      FClosing := False;
      FTransport.Close; // what is left of a server that has ended
      Connect;
    end;
    try
      FStateless := False;
      FServerName := '';
      FServerVersion := '';
      FInstructions := '';

      LProbe := NewPending(LId);
      try
        SendRequest(LId, 'server/discover', TJSONObject.Create, True);
        if FTransport.AlwaysAnswers then
        begin
          if not WaitForReply(LProbe, Cardinal(FOpenSeconds) * 1000) then
            raise EMCPError.CreateFmt('The MCP server did not answer within %d seconds', [FOpenSeconds]);
        end
        else
          WaitForReply(LProbe, FProbeMilliseconds);
        FLock.Enter;
        try
          LEnded := not FConnected;
          if FClosing then
            RaiseEnded;
        finally
          FLock.Leave;
        end;

        if LEnded and not Assigned(LProbe.Reply) then
        begin
          // It may have ended because of the question
          FTransport.Close;
          Connect;
          OpenWithHandshake(nil);
        end
        else if Assigned(LProbe.Reply) and (LProbe.Reply.GetValue('result') is TJSONObject) then
          UseDiscovered(ResultOf(LProbe.Reply))
        else
        begin
          // An old server answers with an error of any other kind
          LCode := 0;
          if Assigned(LProbe.Reply) and LProbe.Reply.TryGetValue<TJSONObject>('error', LError) then
            LCode := LError.GetValue<Integer>('code', 0);
          if (LCode = ERROR_NO_ANSWER) or (LCode = ERROR_SIGN_IN) or (LCode = ERROR_HEADER_MISMATCH) or (LCode = ERROR_MISSING_CAPABILITY) then
            ResultOf(LProbe.Reply) // raises it
          else if LCode = ERROR_UNSUPPORTED_VERSION then
          begin
            LKnown := False;
            if LError.TryGetValue<TJSONArray>('data.supported', LSupported) then
              for LItem in LSupported do
                for LVersion in HANDSHAKE_VERSIONS do
                  LKnown := LKnown or (LItem.Value = LVersion);
            if not LKnown then
              raise EMCPError.Create('The MCP server does not support any revision that this program knows');
          end;
          OpenWithHandshake(LProbe);
        end;
      finally
        RemovePending(LId);
      end;

      FLock.Enter;
      try
        if FClosing or not FConnected then
          RaiseEnded;
        FOpen := True;
        Inc(FOpenCount);
      finally
        FLock.Leave;
      end;
    except
      Disconnect;
      raise;
    end;
  finally
    FOpenLock.Leave;
  end;
end;

procedure TMCPClient.UseCapabilities(AResult: TJSONObject);
begin
  FHasTools := Assigned(AResult.FindValue('capabilities.tools'));
  FHasResources := Assigned(AResult.FindValue('capabilities.resources'));
  FHasPrompts := Assigned(AResult.FindValue('capabilities.prompts'));
end;

// AResult is the answer to server/discover
procedure TMCPClient.UseDiscovered(AResult: TJSONObject);
var
  LVersions: TJSONArray;
  LItem: TJSONValue;
  LMeta: TJSONObject;
  LInfo: TJSONValue;
  LFound: Boolean;
begin
  LFound := False;
  if AResult.TryGetValue<TJSONArray>('supportedVersions', LVersions) then
    for LItem in LVersions do
      LFound := LFound or (LItem.Value = STATELESS_VERSION);
  if not LFound then
  begin
    OpenWithHandshake(nil);
    Exit;
  end;

  FStateless := True;
  FProtocolVersion := STATELESS_VERSION;
  FTransport.UseVersion(FProtocolVersion);
  UseCapabilities(AResult);
  FInstructions := AResult.GetValue<string>('instructions', '');
  if AResult.GetValue('_meta') is TJSONObject then
  begin
    LMeta := TJSONObject(AResult.GetValue('_meta'));
    LInfo := LMeta.GetValue('io.modelcontextprotocol/serverInfo');
    if LInfo is TJSONObject then
    begin
      FServerName := LInfo.GetValue<string>('name', '');
      FServerVersion := LInfo.GetValue<string>('version', '');
    end;
  end;
end;

// AProbe is the earlier question about the new revision, if it can still be
// answered. That happens when the server takes long to start.
procedure TMCPClient.OpenWithHandshake(AProbe: TPending);
var
  LPending: TPending;
  LId: Integer;
  LParams, LResult: TJSONObject;
  LVersion: string;
  LKnown: Boolean;
begin
  LPending := NewPending(LId);
  try
    LParams := TJSONObject.Create;
    LParams.AddPair('protocolVersion', HANDSHAKE_VERSIONS[0]);
    LParams.AddPair('capabilities', TJSONObject.Create);
    LParams.AddPair('clientInfo',
      TJSONObject.Create.AddPair('name', FClientName).AddPair('version', FClientVersion));
    SendRequest(LId, 'initialize', LParams, False);
    if not WaitForReply(LPending, Cardinal(FOpenSeconds) * 1000) then
      raise EMCPError.CreateFmt('The MCP server did not answer within %d seconds', [FOpenSeconds]);

    if Assigned(AProbe) and Assigned(AProbe.Reply) and (AProbe.Reply.GetValue('result') is TJSONObject) then
    begin
      UseDiscovered(ResultOf(AProbe.Reply));
      if FStateless then
        Exit;
    end;

    LResult := ResultOf(LPending.Reply);
    FProtocolVersion := LResult.GetValue<string>('protocolVersion', '');
    LKnown := False;
    for LVersion in HANDSHAKE_VERSIONS do
      LKnown := LKnown or (LVersion = FProtocolVersion);
    if not LKnown then
      raise EMCPError.CreateFmt('The MCP server uses revision "%s", which this program does not know', [FProtocolVersion]);
    UseCapabilities(LResult);
    FInstructions := LResult.GetValue<string>('instructions', '');
    FServerName := LResult.GetValue<string>('serverInfo.name', '');
    FServerVersion := LResult.GetValue<string>('serverInfo.version', '');
  finally
    RemovePending(LId);
  end;
  FTransport.UseVersion(FProtocolVersion);
  Notify('notifications/initialized', nil);
end;

procedure TMCPClient.Close;
var
  LPending: TPending;
begin
  FLock.Enter;
  try
    FClosing := True;
    FOpen := False;
    FCloseReason := 'The MCP server was closed';
    for LPending in FPending.Values do
      LPending.Event.SetEvent; // also gets Open to give up
  finally
    FLock.Leave;
  end;
  FOpenLock.Enter;
  try
    Disconnect;
  finally
    FOpenLock.Leave;
  end;
end;

{ --- Lists --- }

procedure TMCPClient.CheckOpen;
begin
  if IsOpen then
    Exit;
  FLock.Enter;
  try
    RaiseEnded;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPClient.ListAll(const AMethod, AList: string; const AWork: TProc<TJSONValue>);
var
  LParams, LReply, LResult: TJSONObject;
  LItems: TJSONArray;
  LItem, LCursor: TJSONValue;
  LPage: Integer;
  LNext: string;
  LMore: Boolean;
begin
  LPage := 0;
  LNext := '';
  repeat
    LParams := TJSONObject.Create;
    if LPage > 0 then
      LParams.AddPair('cursor', LNext);
    LReply := Request(AMethod, LParams);
    try
      LResult := ResultOf(LReply);
      if LResult.TryGetValue<TJSONArray>(AList, LItems) then
        for LItem in LItems do
          AWork(LItem);
      // An empty cursor is one too
      LCursor := LResult.GetValue('nextCursor');
      LMore := LCursor is TJSONString;
      if LMore then
        LNext := LCursor.Value;
    finally
      LReply.Free;
    end;
    Inc(LPage);
    if LPage >= MAX_PAGES then
      raise EMCPError.CreateFmt('The answer of the MCP server to %s does not come to an end', [AMethod]);
  until not LMore;
end;

{ --- Tools --- }

function TMCPClient.ListTools: TArray<TMCPTool>;
var
  LList: TList<TMCPTool>;
begin
  CheckOpen;
  if not FHasTools then
    Exit(nil);
  LList := TList<TMCPTool>.Create;
  try
    ListAll('tools/list', 'tools',
      procedure(AItem: TJSONValue)
      var
        LTool: TMCPTool;
        LReason: string;
      begin
        LTool := Default(TMCPTool);
        LTool.Name := AItem.GetValue<string>('name', '');
        if LTool.Name = '' then
          Exit;
        LTool.Title := AItem.GetValue<string>('title', AItem.GetValue<string>('annotations.title', ''));
        LTool.Description := AItem.GetValue<string>('description', '');
        LTool.InputSchema := '{"type":"object","properties":{}}';
        if AItem.FindValue('inputSchema') is TJSONObject then
          LTool.InputSchema := AItem.FindValue('inputSchema').ToJSON;
        LTool.ReadOnlyHint := AItem.GetValue<Boolean>('annotations.readOnlyHint', False);
        LTool.DestructiveHint := not LTool.ReadOnlyHint and
          AItem.GetValue<Boolean>('annotations.destructiveHint', True);
        if FTransport.AcceptTool(LTool, LReason) then
          LList.Add(LTool)
        else if Assigned(OnLog) then
          OnLog(Format('The tool %s of the MCP server is left out: %s', [LTool.Name, LReason]));
      end);
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

function TMCPClient.CallTool(const AName, AArguments: string): TMCPToolResult;
var
  LParams, LReply, LResult: TJSONObject;
  LArguments, LBlock: TJSONValue;
  LContent: TJSONArray;
  LPart: TMCPContent;
  LCopy: TJSONObject;
begin
  LArguments := nil;
  if AArguments.Trim <> '' then
  begin
    LArguments := TJSONObject.ParseJSONValue(AArguments);
    if not (LArguments is TJSONObject) then
    begin
      LArguments.Free;
      raise EMCPError.Create('The arguments of a tool must be a JSON object');
    end;
  end
  else
    LArguments := TJSONObject.Create;
  LParams := TJSONObject.Create;
  LParams.AddPair('name', AName);
  LParams.AddPair('arguments', LArguments);
  LReply := nil;
  LCopy := LParams.Clone as TJSONObject;
  try
    try
      LReply := Request('tools/call', LParams);
    except
      on E: EMCPError do
        if E.Code <> ERROR_HEADER_MISMATCH then
          raise;
    end;
    if not Assigned(LReply) then
    begin
      // The server wants an argument in a header. The list says which, and it
      // may have changed since we got it.
      ListTools;
      LParams := LCopy;
      LCopy := nil;
      LReply := Request('tools/call', LParams);
    end;
  finally
    LCopy.Free;
  end;
  try
    LResult := ResultOf(LReply);
    Result.Text := '';
    Result.IsError := LResult.GetValue<Boolean>('isError', False);
    Result.JSON := LResult.ToJSON;
    if LResult.TryGetValue<TJSONArray>('content', LContent) then
      for LBlock in LContent do
      begin
        if Result.Text <> '' then
          Result.Text := Result.Text + sLineBreak;
        LPart := Default(TMCPContent);
        LPart.ReadBlock(LBlock);
        Result.Text := Result.Text + LPart.AsText;
      end;
    // The same data as in the text, which a server may leave out
    if (Result.Text = '') and Assigned(LResult.GetValue('structuredContent')) then
      Result.Text := LResult.GetValue('structuredContent').ToJSON;
  finally
    LReply.Free;
  end;
end;

{ --- Resources --- }

function TMCPClient.ListResources: TArray<TMCPResourceInfo>;
var
  LList: TList<TMCPResourceInfo>;
begin
  CheckOpen;
  if not FHasResources then
    Exit(nil);
  LList := TList<TMCPResourceInfo>.Create;
  try
    ListAll('resources/list', 'resources',
      procedure(AItem: TJSONValue)
      var
        LResource: TMCPResourceInfo;
      begin
        LResource.Uri := AItem.GetValue<string>('uri', '');
        if LResource.Uri = '' then
          Exit;
        LResource.Name := AItem.GetValue<string>('name', '');
        LResource.Title := AItem.GetValue<string>('title', '');
        LResource.Description := AItem.GetValue<string>('description', '');
        LResource.MimeType := AItem.GetValue<string>('mimeType', '');
        LResource.Size := AItem.GetValue<Int64>('size', -1);
        LList.Add(LResource);
      end);
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

function TMCPClient.ListResourceTemplates: TArray<TMCPResourceTemplate>;
var
  LList: TList<TMCPResourceTemplate>;
begin
  CheckOpen;
  if not FHasResources then
    Exit(nil);
  LList := TList<TMCPResourceTemplate>.Create;
  try
    try
      ListAll('resources/templates/list', 'resourceTemplates',
        procedure(AItem: TJSONValue)
        var
          LTemplate: TMCPResourceTemplate;
        begin
          LTemplate.UriTemplate := AItem.GetValue<string>('uriTemplate', '');
          if LTemplate.UriTemplate = '' then
            Exit;
          LTemplate.Name := AItem.GetValue<string>('name', '');
          LTemplate.Title := AItem.GetValue<string>('title', '');
          LTemplate.Description := AItem.GetValue<string>('description', '');
          LTemplate.MimeType := AItem.GetValue<string>('mimeType', '');
          LList.Add(LTemplate);
        end);
    except
      // Many servers with resources leave this out
      on E: EMCPError do
        if E.Code <> ERROR_METHOD_NOT_FOUND then
          raise;
    end;
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

function TMCPClient.ReadResource(const AUri: string): TArray<TMCPContent>;
var
  LReply: TJSONObject;
  LContents: TJSONArray;
  LItem: TJSONValue;
  LContent: TMCPContent;
begin
  Result := nil;
  LReply := Request('resources/read', TJSONObject.Create.AddPair('uri', AUri));
  try
    if ResultOf(LReply).TryGetValue<TJSONArray>('contents', LContents) then
      for LItem in LContents do
      begin
        LContent := Default(TMCPContent);
        LContent.ReadFile(LItem);
        if LContent.Uri = '' then
          LContent.Uri := AUri;
        Result := Result + [LContent];
      end;
  finally
    LReply.Free;
  end;
end;

{ --- Prompts --- }

function TMCPClient.ListPrompts: TArray<TMCPPromptInfo>;
var
  LList: TList<TMCPPromptInfo>;
begin
  CheckOpen;
  if not FHasPrompts then
    Exit(nil);
  LList := TList<TMCPPromptInfo>.Create;
  try
    ListAll('prompts/list', 'prompts',
      procedure(AItem: TJSONValue)
      var
        LPrompt: TMCPPromptInfo;
        LArguments: TJSONArray;
        LValue: TJSONValue;
        LArgument: TMCPPromptArgument;
      begin
        LPrompt := Default(TMCPPromptInfo);
        LPrompt.Name := AItem.GetValue<string>('name', '');
        if LPrompt.Name = '' then
          Exit;
        LPrompt.Title := AItem.GetValue<string>('title', '');
        LPrompt.Description := AItem.GetValue<string>('description', '');
        if AItem.TryGetValue<TJSONArray>('arguments', LArguments) then
          for LValue in LArguments do
          begin
            LArgument.Name := LValue.GetValue<string>('name', '');
            LArgument.Title := LValue.GetValue<string>('title', '');
            LArgument.Description := LValue.GetValue<string>('description', '');
            LArgument.Required := LValue.GetValue<Boolean>('required', False);
            LPrompt.Arguments := LPrompt.Arguments + [LArgument];
          end;
        LList.Add(LPrompt);
      end);
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

function TMCPClient.GetPrompt(const AName: string; const AArguments: TArray<string>): TMCPPromptResult;
var
  LParams, LValues, LReply, LAnswer: TJSONObject;
  LMessages: TJSONArray;
  LItem: TJSONValue;
  LBlock: TJSONObject;
  LMessage: TMCPPromptMessage;
  LArgument: string;
  LAt: Integer;
begin
  for LArgument in AArguments do
    if LArgument.IndexOf('=') < 1 then
      raise EMCPError.CreateFmt('"%s" is not a value for a prompt. It must be Name=value.', [LArgument]);
  LParams := TJSONObject.Create;
  LParams.AddPair('name', AName);
  LValues := TJSONObject.Create;
  LParams.AddPair('arguments', LValues);
  for LArgument in AArguments do
  begin
    LAt := LArgument.IndexOf('=');
    LValues.AddPair(LArgument.Substring(0, LAt), LArgument.Substring(LAt + 1));
  end;

  LReply := Request('prompts/get', LParams);
  try
    LAnswer := ResultOf(LReply);
    Result.Description := LAnswer.GetValue<string>('description', '');
    Result.Messages := nil;
    if LAnswer.TryGetValue<TJSONArray>('messages', LMessages) then
      for LItem in LMessages do
        if LItem.TryGetValue<TJSONObject>('content', LBlock) then
        begin
          LMessage := Default(TMCPPromptMessage);
          LMessage.Role := LItem.GetValue<string>('role', 'user');
          LMessage.Content.ReadBlock(LBlock);
          Result.Messages := Result.Messages + [LMessage];
        end;
  finally
    LReply.Free;
  end;
end;

end.
