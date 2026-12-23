unit uBaseSpeechRecognition;

interface

uses
  Classes,
  System.SysUtils,
  System.Generics.Collections
  ;

type
  TOnHandleMessage = procedure(const msg: string) of object;
  TOnConnect = procedure(Sender: TObject) of object;

  // Queued behind the audio to end the thread
  TExitStream = class(TMemoryStream);
  // Queued behind the audio to mark the end of a recording
  TFinishStream = class(TMemoryStream);

type
  // Sends queued audio to a streaming service. The loop is here; each service
  // supplies the socket and says how it wants its audio.
  TBaseSendThread = class(TThread)
  strict private
    procedure SendPending(APending: TMemoryStream; ALast: Boolean);
    procedure WaitForLastResults;
    procedure ReportError(const AMessage: string);
  strict protected
    FQueueItems : TThreadedQueue<TMemoryStream>;
  protected
    FProblem : string; // why the service closed the connection
    FErrorMessage : string; // sent by the service before it did
    // True once the service has accepted the WebSocket
    function Connected: Boolean; virtual; abstract;
    // Raises when the service does not accept the connection
    procedure Connect; virtual; abstract;
    procedure RaiseRefused(const AService: string; AStatusCode: Integer; const AReason: string);
    // Reads the code and reason in a WebSocket close frame
    procedure NoteClose(AData: TStream);
    procedure Disconnect; virtual; abstract;
    // Handles whatever has arrived on the socket
    procedure ProcessMessages; virtual; abstract;
    // What tells the service that there is no more audio
    function EndMessage: string; virtual; abstract;
    // Limits on the bytes in one message, at 32 bytes a millisecond
    function MinChunk: Integer; virtual;
    function MaxChunk: Integer; virtual;
    // The least a service accepts even at the end; shorter gets silence added
    function SmallestChunk: Integer; virtual;
    procedure Execute; override;
  public
    OnHandleSpeechRecognitionCompletion: TOnHandleMessage;
    OnConnect: TOnConnect;
    OnDisconnect: TOnConnect;
    // Called once in the main thread when the service refuses the connection or
    // ends it with an error. Audio is then dropped until the next Finish.
    OnError: TOnHandleMessage;
    procedure Add(ms: TMemoryStream);
    // Sends what is left of the recording and waits for the last results
    procedure Finish;
    // Acts on one message from the service. Called in the main thread.
    procedure HandlePacket(const APacket: string); virtual; abstract;
    procedure WriteData(data: string); virtual; abstract;
    procedure WriteDataStream(m: TStream); virtual; abstract;
    constructor Create(CreateSuspended: Boolean); virtual;
    destructor Destroy; override;
  end;

{$M+}
  TBaseSpeechRecognition = class
  protected
    FResourceKey : string;
    FSendThread : TBaseSendThread;
    FStarted : Boolean;
  private
    function GetOnHandleMessage: TOnHandleMessage;
    procedure SetOnConnect(const Value: TOnConnect);
    procedure SetOnDisconnect(const Value: TOnConnect);
    procedure SetOnHandleMessage(const Value: TOnHandleMessage);
    function GetOnConnect: TOnConnect;
    function GetOnDisconnect: TOnConnect;
    function GetOnError: TOnHandleMessage;
    procedure SetOnError(const Value: TOnHandleMessage);
  public
    constructor Create(const AResourceKey, AHost: string);
    destructor Destroy; override;
    procedure Finish; virtual;
    procedure Add(ms: TMemoryStream);
    procedure Resume; virtual;

  published
    property OnHandleSpeechRecognitionCompletion: TOnHandleMessage read GetOnHandleMessage write SetOnHandleMessage;
    property OnConnect: TOnConnect read GetOnConnect write SetOnConnect;
    property OnDisconnect: TOnConnect read GetOnDisconnect write SetOnDisconnect;
    property OnError: TOnHandleMessage read GetOnError write SetOnError;
  end;
{$M-}


implementation

{ TBaseSendThread }

constructor TBaseSendThread.Create(CreateSuspended: Boolean);
begin
  inherited Create(CreateSuspended);
  FQueueItems := TThreadedQueue<TMemoryStream>.Create;
end;

procedure TBaseSendThread.Add(ms: TMemoryStream);
begin
  FQueueItems.PushItem(ms);
end;

procedure TBaseSendThread.Finish;
begin
  Add(TFinishStream.Create);
end;

function TBaseSendThread.MinChunk: Integer;
begin
  Result := 3200; // 100 ms
end;

function TBaseSendThread.MaxChunk: Integer;
begin
  Result := 32000; // a second
end;

function TBaseSendThread.SmallestChunk: Integer;
begin
  Result := 0;
end;

destructor TBaseSendThread.Destroy;
begin
  // In this order, or the thread can go back to waiting for the queue
  Terminate;
  if Assigned(FQueueItems) then
    Add(TExitStream.Create);
  inherited; // waits for it
  while Assigned(FQueueItems) and (FQueueItems.QueueSize > 0) do
    FQueueItems.PopItem.Free;
  FreeAndNil(FQueueItems);
end;

procedure TBaseSendThread.SendPending(APending: TMemoryStream; ALast: Boolean);
var
  LPart, LRest: TMemoryStream;
  LSize, LPosition: Int64;
begin
  if (APending.Size = 0) or (not ALast and (APending.Size < MinChunk)) then
    Exit;
  if not Connected then
  begin
    FProblem := '';
    FErrorMessage := '';
    Connect;
  end;
  LPosition := 0;
  while (LPosition < APending.Size) and (ALast or (APending.Size - LPosition >= MinChunk)) do
  begin
    LPart := TMemoryStream.Create;
    try
      LSize := APending.Size - LPosition;
      if LSize > MaxChunk then
        LSize := MaxChunk;
      APending.Position := LPosition;
      LPart.CopyFrom(APending, LSize);
      Inc(LPosition, LSize);
      if LPart.Size < SmallestChunk then
      begin
        LSize := LPart.Size;
        LPart.Size := SmallestChunk;
        FillChar((PByte(LPart.Memory) + LSize)^, SmallestChunk - LSize, 0);
      end;
      LPart.Position := 0;
      WriteDataStream(LPart);
    finally
      LPart.Free;
    end;
  end;
  // What is too short to send now goes in front of the next piece
  LRest := TMemoryStream.Create;
  try
    APending.Position := LPosition;
    if LPosition < APending.Size then
      LRest.CopyFrom(APending, APending.Size - LPosition);
    APending.Clear;
    if LRest.Size > 0 then
      APending.CopyFrom(LRest, 0);
  finally
    LRest.Free;
  end;
  ProcessMessages;
  if FProblem <> '' then
    raise Exception.Create(FProblem);
end;

procedure TBaseSendThread.RaiseRefused(const AService: string; AStatusCode: Integer; const AReason: string);
begin
  if AStatusCode = 0 then
    raise Exception.CreateFmt('%s could not be reached', [AService]);
  if AStatusCode = 401 then
    raise Exception.CreateFmt('%s did not accept the API key (%s)', [AService, AReason]);
  raise Exception.CreateFmt('%s refused the connection (%s)', [AService, AReason]);
end;

procedure TBaseSendThread.NoteClose(AData: TStream);
var
  LBytes: TBytes;
  LCode: Integer;
  LReason: string;
begin
  if not Assigned(AData) or (AData.Size < 2) then
    Exit;
  SetLength(LBytes, AData.Size);
  AData.Position := 0;
  AData.ReadBuffer(LBytes[0], Length(LBytes));
  LCode := LBytes[0] shl 8 or LBytes[1];
  LReason := FErrorMessage;
  if LReason = '' then
    LReason := TEncoding.UTF8.GetString(LBytes, 2, Length(LBytes) - 2);
  if LCode > 1001 then // not a normal end, nor the server going away
    FProblem := Format('The service ended the connection (%d %s)', [LCode, LReason]);
end;

procedure TBaseSendThread.ReportError(const AMessage: string);
begin
  Queue(procedure()
  begin
    if Assigned(OnError) then
      OnError(AMessage);
  end);
end;

procedure TBaseSendThread.WaitForLastResults;
const
  LAST_RESULTS_MS = 3000;
var
  LWaited: Integer;
begin
  WriteData(EndMessage);
  // The service sends its last results and then closes the connection
  LWaited := 0;
  while Connected and not Terminated and (LWaited < LAST_RESULTS_MS) do
  begin
    ProcessMessages;
    Sleep(20);
    Inc(LWaited, 20);
  end;
  Disconnect;
  if FProblem <> '' then
    raise Exception.Create(FProblem);
end;

procedure TBaseSendThread.Execute;
var
  LItem, LPending: TMemoryStream;
  LFinish, LFailed: Boolean;
begin
  LFailed := False;
  LPending := TMemoryStream.Create;
  try
    while not Terminated do
    begin
      LItem := FQueueItems.PopItem;
      try
        if LItem is TExitStream then
          Exit;
        LFinish := LItem is TFinishStream;
        if not LFinish and not LFailed and (LItem.Size > 0) then
        begin
          LPending.Position := LPending.Size;
          LPending.CopyFrom(LItem, 0);
        end;
      finally
        LItem.Free;
      end;

      // After a failure, only the end of the recording matters
      if LFailed then
      begin
        LFailed := not LFinish;
        Continue;
      end;

      try
        SendPending(LPending, LFinish);
        if LFinish and Connected then
          WaitForLastResults;
      except
        // Would otherwise end the thread without a word
        on E: Exception do
        begin
          LFailed := not LFinish;
          LPending.Clear;
          Disconnect;
          ReportError(E.Message);
        end;
      end;
    end;
  finally
    LPending.Free;
    Disconnect;
  end;
end;

destructor TBaseSpeechRecognition.Destroy;
begin
  FreeAndNil(FSendThread);
  inherited;
end;

procedure TBaseSpeechRecognition.Finish;
begin
  if FStarted then
    FSendThread.Finish;
end;

procedure TBaseSpeechRecognition.Resume;
begin
  if not FStarted then
    FSendThread.Start;
  FStarted := True;
end;

{ TBaseSpeechRecognition }

procedure TBaseSpeechRecognition.Add(ms: TMemoryStream);
begin
  FSendThread.Add(ms);
end;

constructor TBaseSpeechRecognition.Create(const AResourceKey, AHost: string);
begin
  FResourceKey := AResourceKey;
end;

function TBaseSpeechRecognition.GetOnConnect: TOnConnect;
begin
  Result := FSendThread.OnConnect;
end;

function TBaseSpeechRecognition.GetOnDisconnect: TOnConnect;
begin
  Result := FSendThread.OnDisconnect;
end;

function TBaseSpeechRecognition.GetOnHandleMessage: TOnHandleMessage;
begin
  Result := FSendThread.OnHandleSpeechRecognitionCompletion;
end;

procedure TBaseSpeechRecognition.SetOnConnect(const Value: TOnConnect);
begin
  FSendThread.OnConnect := Value;;
end;

procedure TBaseSpeechRecognition.SetOnDisconnect(const Value: TOnConnect);
begin
  FSendThread.OnDisconnect := Value;
end;

function TBaseSpeechRecognition.GetOnError: TOnHandleMessage;
begin
  Result := FSendThread.OnError;
end;

procedure TBaseSpeechRecognition.SetOnError(const Value: TOnHandleMessage);
begin
  FSendThread.OnError := Value;
end;

procedure TBaseSpeechRecognition.SetOnHandleMessage(const Value: TOnHandleMessage);
begin
  FSendThread.OnHandleSpeechRecognitionCompletion := Value;
end;

end.
