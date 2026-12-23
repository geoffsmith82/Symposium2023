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
  strict protected
    FQueueItems : TThreadedQueue<TMemoryStream>;
  protected
    function Connected: Boolean; virtual; abstract;
    procedure Connect; virtual; abstract;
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
    Connect;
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
end;

procedure TBaseSendThread.Execute;
const
  LAST_RESULTS_MS = 3000;
var
  LItem, LPending: TMemoryStream;
  LWaited: Integer;
begin
  LPending := TMemoryStream.Create;
  try
    while not Terminated do
    begin
      LItem := FQueueItems.PopItem;
      try
        if LItem is TExitStream then
          Exit;
        if not (LItem is TFinishStream) then
        begin
          LPending.Position := LPending.Size;
          if LItem.Size > 0 then
            LPending.CopyFrom(LItem, 0);
          SendPending(LPending, False);
          Continue;
        end;
      finally
        LItem.Free;
      end;

      SendPending(LPending, True);
      if not Connected then
        Continue;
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

procedure TBaseSpeechRecognition.SetOnHandleMessage(const Value: TOnHandleMessage);
begin
  FSendThread.OnHandleSpeechRecognitionCompletion := Value;
end;

end.
