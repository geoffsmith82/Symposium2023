unit uBaseSpeechRecognition;

interface

uses
  Classes,
  System.SysUtils,
  System.SyncObjs,
  System.Generics.Collections
  ;

const
  // What the services are sent: 16-bit mono PCM at this rate
  SPEECH_SAMPLE_RATE = 16000;

type
  TOnHandleMessage = procedure(const msg: string) of object;
  TOnConnect = procedure(Sender: TObject) of object;

  // Queued behind the audio to end the thread
  TExitStream = class(TMemoryStream);
  // Queued behind the audio to mark the end of a recording
  TFinishStream = class(TMemoryStream);
  // Connects before there is any audio
  TOpenStream = class(TMemoryStream);

type
  // Sends queued audio to a streaming service. The loop is here; each service
  // supplies the socket and says how it wants its audio.
  TBaseSendThread = class(TThread)
  strict private
    // Without a limit: a full queue would block the microphone while the
    // service is slow to answer
    FItems : TQueue<TMemoryStream>;
    FItemsLock : TCriticalSection;
    FWake : TEvent;
    FLastSent : UInt64;
    function NextItem: TMemoryStream;
    procedure OpenConnection;
    procedure SendPending(APending: TMemoryStream; ALast: Boolean);
    procedure WaitForLastResults;
    procedure RaiseProblem;
    procedure ReportError(const AMessage: string);
    procedure ReportFinished;
  protected
    FProblem : string; // why the service closed the connection
    FErrorMessage : string; // sent by the service before it did
    // True once the service has accepted the WebSocket
    function Connected: Boolean; virtual; abstract;
    // Raises when the service does not accept the connection
    procedure Connect; virtual; abstract;
    // ACode is that of WebSocket, or 0 when none was given
    procedure NoteClose(ACode: Integer; const AReason: string);
    procedure Disconnect; virtual; abstract;
    // Handles whatever has arrived on the socket
    procedure ProcessMessages; virtual; abstract;
    // What tells the service that there is no more audio
    function EndMessage: string; virtual; abstract;
    procedure SendEnd; virtual;
    // True when nothing more is to come, for a service that does not close the
    // connection by itself
    function HasLastResults: Boolean; virtual;
    // How long to wait for them, in ms
    function LastResultsTime: Integer; virtual;
    // Sent now and then when there is no audio, '' when the service needs none
    function KeepAliveMessage: string; virtual;
    // Limits on the bytes in one message, at 32 bytes a millisecond
    function MinChunk: Integer; virtual;
    function MaxChunk: Integer; virtual;
    // The least a service accepts even at the end; shorter gets silence added
    function SmallestChunk: Integer; virtual;
    procedure Execute; override;
    procedure ReportText(const AText: string);
    procedure ReportPartial(const AText: string);
  public
    URL : string;
    // '' for the service's default. Used when it connects.
    Model : string;
    Language : string;
    OnHandleSpeechRecognitionCompletion: TOnHandleMessage;
    // What has been understood so far of what is being said. Each call replaces
    // the one before, until OnHandleSpeechRecognitionCompletion has the whole.
    OnPartialResult: TOnHandleMessage;
    OnConnect: TOnConnect;
    OnDisconnect: TOnConnect;
    // Called once in the main thread when the service refuses the connection or
    // ends it with an error. Audio is then dropped until the next Finish.
    OnError: TOnHandleMessage;
    // After the last results of a recording that was ended with Finish
    OnFinished: TOnConnect;
    procedure Add(ms: TMemoryStream);
    // Connects now, instead of when there is audio to send
    procedure Open;
    // Sends what is left of the recording and waits for the last results
    procedure Finish;
    // Acts on one message from the service. Called in the main thread.
    procedure HandlePacket(const APacket: string); virtual; abstract;
    procedure WriteData(data: string); virtual; abstract;
    procedure WriteDataStream(m: TStream); virtual; abstract;
    constructor Create(CreateSuspended: Boolean); virtual;
    destructor Destroy; override;
  end;

  TSpeechRecognitionClass = class of TBaseSpeechRecognition;

{$M+}
  TBaseSpeechRecognition = class
  protected
    FResourceKey : string;
    FSendThread : TBaseSendThread;
    FStarted : Boolean;
    function CreateSendThread: TBaseSendThread; virtual; abstract;
  private
    function GetModel: string;
    procedure SetModel(const Value: string);
    function GetLanguage: string;
    procedure SetLanguage(const Value: string);
    function GetURL: string;
    procedure SetURL(const Value: string);
    function GetOnPartialResult: TOnHandleMessage;
    procedure SetOnPartialResult(const Value: TOnHandleMessage);
    function GetOnFinished: TOnConnect;
    procedure SetOnFinished(const Value: TOnConnect);
    function GetOnHandleMessage: TOnHandleMessage;
    procedure SetOnConnect(const Value: TOnConnect);
    procedure SetOnDisconnect(const Value: TOnConnect);
    procedure SetOnHandleMessage(const Value: TOnHandleMessage);
    function GetOnConnect: TOnConnect;
    function GetOnDisconnect: TOnConnect;
    function GetOnError: TOnHandleMessage;
    procedure SetOnError(const Value: TOnHandleMessage);
  public
    constructor Create(const AResourceKey: string); virtual;
    destructor Destroy; override;
    class function ProviderName: string; virtual; abstract;
    // The first is what the service uses by default. Others may exist: any
    // name is passed on.
    class function Models: TArray<string>; virtual; abstract;
    procedure Open;
    procedure Finish; virtual;
    procedure Add(ms: TMemoryStream);
    procedure Resume; virtual;
    // Changes to these take effect at the next connection
    property URL: string read GetURL write SetURL;
    property Model: string read GetModel write SetModel;
    // A code such as en, es or fr. Without one, most services expect English.
    property Language: string read GetLanguage write SetLanguage;

  published
    property OnPartialResult: TOnHandleMessage read GetOnPartialResult write SetOnPartialResult;
    property OnFinished: TOnConnect read GetOnFinished write SetOnFinished;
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
  FItems := TQueue<TMemoryStream>.Create;
  FItemsLock := TCriticalSection.Create;
  FWake := TEvent.Create(nil, False, False, '');
end;

procedure TBaseSendThread.Add(ms: TMemoryStream);
begin
  FItemsLock.Enter;
  try
    FItems.Enqueue(ms);
  finally
    FItemsLock.Leave;
  end;
  FWake.SetEvent;
end;

// Waits for something to do. While connected it gives up after a moment, and
// returns nil, so that results are not left until there is more audio.
function TBaseSendThread.NextItem: TMemoryStream;
const
  POLL_MS = 20;
begin
  Result := nil;
  while not Terminated do
  begin
    FItemsLock.Enter;
    try
      if FItems.Count > 0 then
        Exit(FItems.Dequeue);
    finally
      FItemsLock.Leave;
    end;
    if not Connected then
      FWake.WaitFor(INFINITE)
    else if FWake.WaitFor(POLL_MS) = wrTimeout then
      Exit;
  end;
end;

procedure TBaseSendThread.Open;
begin
  Add(TOpenStream.Create);
end;

procedure TBaseSendThread.Finish;
begin
  Add(TFinishStream.Create);
end;

procedure TBaseSendThread.SendEnd;
begin
  WriteData(EndMessage);
end;

function TBaseSendThread.HasLastResults: Boolean;
begin
  Result := False;
end;

function TBaseSendThread.LastResultsTime: Integer;
begin
  Result := 3000;
end;

function TBaseSendThread.KeepAliveMessage: string;
begin
  Result := '';
end;

procedure TBaseSendThread.ReportText(const AText: string);
begin
  if Assigned(OnHandleSpeechRecognitionCompletion) then
    OnHandleSpeechRecognitionCompletion(AText);
end;

procedure TBaseSendThread.ReportPartial(const AText: string);
begin
  if Assigned(OnPartialResult) then
    OnPartialResult(AText);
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
  // Waiting for the thread hands over what it has queued, and the owner may
  // have freed what its handlers need
  OnHandleSpeechRecognitionCompletion := nil;
  OnPartialResult := nil;
  OnConnect := nil;
  OnDisconnect := nil;
  OnError := nil;
  OnFinished := nil;
  // In this order, or the thread can go back to waiting for the queue
  Terminate;
  if Assigned(FWake) then
    FWake.SetEvent;
  inherited; // waits for it
  while Assigned(FItems) and (FItems.Count > 0) do
    FItems.Dequeue.Free;
  FItems.Free;
  FItemsLock.Free;
  FWake.Free;
end;

procedure TBaseSendThread.OpenConnection;
begin
  if Connected then
    Exit;
  FProblem := '';
  FErrorMessage := '';
  Connect;
  FLastSent := TThread.GetTickCount64;
end;

procedure TBaseSendThread.RaiseProblem;
begin
  if FProblem <> '' then
    raise Exception.Create(FProblem);
end;

procedure TBaseSendThread.SendPending(APending: TMemoryStream; ALast: Boolean);
var
  LPart, LRest: TMemoryStream;
  LSize, LPosition: Int64;
begin
  if (APending.Size = 0) or (not ALast and (APending.Size < MinChunk)) then
    Exit;
  OpenConnection;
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
      FLastSent := TThread.GetTickCount64;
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
  RaiseProblem;
end;

procedure TBaseSendThread.NoteClose(ACode: Integer; const AReason: string);
var
  LReason: string;
begin
  LReason := FErrorMessage;
  if LReason = '' then
    LReason := AReason;
  // Not a normal end, nor the server going away, nor an end without a code
  if (ACode > 1001) and (ACode <> 1005) then
    FProblem := Format('The service ended the connection (%d %s)', [ACode, LReason]);
end;

procedure TBaseSendThread.ReportError(const AMessage: string);
begin
  Queue(procedure()
  begin
    if Assigned(OnError) then
      OnError(AMessage);
  end);
end;

procedure TBaseSendThread.ReportFinished;
begin
  Queue(procedure()
  begin
    if Assigned(OnFinished) then
      OnFinished(Self);
  end);
end;

procedure TBaseSendThread.WaitForLastResults;
var
  LWaited: Integer;
begin
  SendEnd;
  // Most services send their last results and then close the connection
  LWaited := 0;
  while Connected and not Terminated and not HasLastResults and (LWaited < LastResultsTime) do
  begin
    ProcessMessages;
    Sleep(20);
    Inc(LWaited, 20);
  end;
  Disconnect;
  RaiseProblem;
end;

procedure TBaseSendThread.Execute;
const
  KEEP_ALIVE_MS = 4000;
var
  LItem, LPending: TMemoryStream;
  LFinish, LOpen, LIdle, LFailed: Boolean;
begin
  LFailed := False;
  LPending := TMemoryStream.Create;
  try
    while not Terminated do
    begin
      LItem := NextItem;
      try
        if (LItem is TExitStream) or Terminated then
          Exit;
        LIdle := not Assigned(LItem);
        LFinish := LItem is TFinishStream;
        LOpen := LItem is TOpenStream;
        if Assigned(LItem) and not LFinish and not LFailed and (LItem.Size > 0) then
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
        if LFinish then
          ReportFinished;
        Continue;
      end;

      try
        if LOpen then
          OpenConnection;
        SendPending(LPending, LFinish);
        if LFinish and Connected then
          WaitForLastResults
        else if LIdle and Connected then
        begin
          if (KeepAliveMessage <> '') and (TThread.GetTickCount64 - FLastSent > KEEP_ALIVE_MS) then
          begin
            WriteData(KeepAliveMessage);
            FLastSent := TThread.GetTickCount64;
          end;
          ProcessMessages;
          RaiseProblem;
        end;
      except
        on E: EAbort do
          Exit; // being freed while it was connecting
        // Would otherwise end the thread without a word
        on E: Exception do
        begin
          LFailed := not LFinish;
          LPending.Clear;
          Disconnect;
          ReportError(E.Message);
        end;
      end;
      if LFinish then
        ReportFinished;
    end;
  finally
    LPending.Free;
    Disconnect;
  end;
end;

{ TBaseSpeechRecognition }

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

procedure TBaseSpeechRecognition.Add(ms: TMemoryStream);
begin
  FSendThread.Add(ms);
end;

constructor TBaseSpeechRecognition.Create(const AResourceKey: string);
begin
  inherited Create;
  FResourceKey := AResourceKey;
  FSendThread := CreateSendThread;
end;

procedure TBaseSpeechRecognition.Open;
begin
  FSendThread.Open;
end;

function TBaseSpeechRecognition.GetURL: string;
begin
  Result := FSendThread.URL;
end;

procedure TBaseSpeechRecognition.SetURL(const Value: string);
begin
  FSendThread.URL := Value;
end;

function TBaseSpeechRecognition.GetModel: string;
begin
  Result := FSendThread.Model;
end;

procedure TBaseSpeechRecognition.SetModel(const Value: string);
begin
  FSendThread.Model := Value;
end;

function TBaseSpeechRecognition.GetLanguage: string;
begin
  Result := FSendThread.Language;
end;

procedure TBaseSpeechRecognition.SetLanguage(const Value: string);
begin
  FSendThread.Language := Value;
end;

function TBaseSpeechRecognition.GetOnPartialResult: TOnHandleMessage;
begin
  Result := FSendThread.OnPartialResult;
end;

procedure TBaseSpeechRecognition.SetOnPartialResult(const Value: TOnHandleMessage);
begin
  FSendThread.OnPartialResult := Value;
end;

function TBaseSpeechRecognition.GetOnFinished: TOnConnect;
begin
  Result := FSendThread.OnFinished;
end;

procedure TBaseSpeechRecognition.SetOnFinished(const Value: TOnConnect);
begin
  FSendThread.OnFinished := Value;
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
