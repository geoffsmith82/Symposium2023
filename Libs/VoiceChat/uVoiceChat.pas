unit uVoiceChat;

// Spoken conversations with a model that listens and talks over one open
// connection. TBaseVoiceChat is what a program uses, whichever provider is
// behind it; each provider has a descendant in its own unit.
//
//   FChat := TOpenAIVoiceChat.Create(LApiKey);
//   FChat.Output := TWaveOutStream.Create;
//   FChat.OnTranscript := ShowTranscript;
//   FChat.Connect;
//   ...
//   FChat.SendAudio(LBytes);   // from the microphone, once connected
//
// Events and registered functions run in the main thread. SendAudio may be
// called from any thread; call everything else from the main thread.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.Generics.Collections,
  uAudioStream,
  uLLM.Functions;

type
  EVoiceChatError = class(Exception);

  TVoiceChatState = (vcsDisconnected, vcsConnecting, vcsConnected);
  TVoiceSpeaker = (vsUser, vsAssistant);

  TBaseVoiceChat = class;
  TVoiceChatClass = class of TBaseVoiceChat;

  TVoiceErrorEvent = procedure(Sender: TObject; const AMessage: string) of object;
  // AText is everything said so far in the turn AId, not just what is new. The
  // first call for a turn can have no text yet: it fixes the order of the turns,
  // because what the user said is often written down after the answer has begun.
  TVoiceTranscriptEvent = procedure(Sender: TObject; ASpeaker: TVoiceSpeaker;
    const AId, AText: string; AFinal: Boolean) of object;
  TVoiceSpeakingEvent = procedure(Sender: TObject; ASpeaking: Boolean) of object;
  TVoiceAudioEvent = procedure(Sender: TObject; const AData: TBytes) of object;
  TVoiceFunctionEvent = procedure(Sender: TObject; const AName, AArguments, AResult: string) of object;

  TBaseVoiceChat = class
  private type
    // Something the assistant said that may not have been heard in full
    TSpokenItem = record
      Id: string;
      Start: Int64; // in the sound handed to Output since it was opened
      Size: Int64;
    end;
  private
    FApiKey: string;
    FBaseURL: string;
    FModel: string;
    FVoice: string;
    FInstructions: string;
    FSampleRate: Integer;
    FFunctions: TFunctionRegistry;
    FOutput: IAudioStreamOutput;
    FState: TVoiceChatState;
    FLink: TThread;
    FOutbox: TQueue<string>;
    FOutboxLock: TCriticalSection;
    FWake: TEvent;
    FAccepting: Boolean; // guarded by FOutboxLock
    FTexts: TDictionary<string, string>;
    FSpoken: TList<TSpokenItem>;
    FHandedOver: Int64; // sound given to Output, less what was thrown away
    FStoppedReply: string;
    FOnConnected: TNotifyEvent;
    FOnDisconnected: TNotifyEvent;
    FOnError: TVoiceErrorEvent;
    FOnTranscript: TVoiceTranscriptEvent;
    FOnUserSpeaking: TVoiceSpeakingEvent;
    FOnAudio: TVoiceAudioEvent;
    FOnFunctionCall: TVoiceFunctionEvent;
    function NextMessage(out AMessage: string): Boolean;
    procedure Received(const AMessage: string);
    procedure LinkOpened;
    procedure LinkClosed(const AProblem: string);
    procedure CloseLink;
    procedure SetAccepting(AValue: Boolean);
    procedure SetSampleRate(AValue: Integer);
  protected
    property ApiKey: string read FApiKey;

    // --- What each provider supplies ---
    function ConnectURL: string; virtual; abstract;
    procedure AddHeaders(AHeaders: TStrings); virtual; abstract;
    // Sent as soon as the connection is open. The provider's answer to it
    // should lead to SessionReady.
    function SessionMessage: string; virtual; abstract;
    // May be called from any thread
    function AudioMessage(const AData: TBytes): string; virtual; abstract;
    procedure HandleMessage(const AMessage: string); virtual; abstract;
    procedure DoSendText(const AText: string); virtual; abstract;
    // Stops an answer that is still being made
    procedure CancelReply; virtual; abstract;
    // The answer being made or played, '' when there is none
    function CurrentReply: string; virtual; abstract;
    // Tells the provider how much of an item was heard before it was cut short
    procedure Truncate(const AItemId: string; AHeardMs: Integer); virtual; abstract;
    procedure ResetConversation; virtual;

    // --- What a provider reports ---
    procedure SessionReady;
    // Ends the connection when it comes before SessionReady
    procedure ReportError(const AMessage: string);
    procedure PlayAudio(const AReplyId, AItemId: string; const AData: TBytes);
    procedure AddTranscript(ASpeaker: TVoiceSpeaker; const AId, AMore: string);
    procedure SetTranscript(ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure UserSpeaking(ASpeaking: Boolean);
    // A failure becomes the result, so that the model can talk about it
    function RunFunction(const AName, AArguments: string): string;

    procedure Send(const AMessage: string);
    procedure StopTalking;
  public
    constructor Create(const AApiKey: string); virtual;
    destructor Destroy; override;

    class function ProviderName: string; virtual; abstract;
    class function DefaultBaseURL: string; virtual; abstract;
    // The first of each is the default. Others may exist: any name is passed on.
    class function Models: TArray<string>; virtual; abstract;
    class function Voices: TArray<string>; virtual; abstract;
    class function SampleRates: TArray<Integer>; virtual; abstract;

    // Settings that only one provider has, as name=value; the others ignore them
    procedure ApplySettings(ASettings: TStrings); virtual;
    // Returns at once; OnConnected or OnError follows
    procedure Connect;
    procedure Disconnect;
    // 16-bit mono PCM at SampleRate. Ignored while not connected.
    procedure SendAudio(const AData: TBytes); overload;
    procedure SendAudio(AData: TStream); overload;
    procedure SendText(const AText: string);
    // Makes the assistant stop talking. Speaking to it does the same.
    procedure Interrupt;

    property State: TVoiceChatState read FState;
    // Changes to these take effect at the next Connect
    property BaseURL: string read FBaseURL write FBaseURL;
    property Model: string read FModel write FModel;
    property Voice: string read FVoice write FVoice;
    property Instructions: string read FInstructions write FInstructions;
    property SampleRate: Integer read FSampleRate write SetSampleRate;
    property Functions: TFunctionRegistry read FFunctions;
    // Where the answers are played. Without one, use OnAudio.
    property Output: IAudioStreamOutput read FOutput write FOutput;

    property OnConnected: TNotifyEvent read FOnConnected write FOnConnected;
    property OnDisconnected: TNotifyEvent read FOnDisconnected write FOnDisconnected;
    property OnError: TVoiceErrorEvent read FOnError write FOnError;
    property OnTranscript: TVoiceTranscriptEvent read FOnTranscript write FOnTranscript;
    property OnUserSpeaking: TVoiceSpeakingEvent read FOnUserSpeaking write FOnUserSpeaking;
    property OnAudio: TVoiceAudioEvent read FOnAudio write FOnAudio;
    property OnFunctionCall: TVoiceFunctionEvent read FOnFunctionCall write FOnFunctionCall;
  end;

implementation

uses
  System.JSON,
  System.StrUtils,
  System.Math,
  System.Diagnostics,
  OverbyteIcsTypes,
  OverbyteIcsWebSocketCli,
  uSecureWebSocket;

const
  BYTES_PER_SAMPLE = 2;
  CONNECT_TIMEOUT_MS = 15000;

type
  // Owns the socket: only this thread touches it
  TVoiceLink = class(TThread)
  private
    FChat: TBaseVoiceChat;
    FProvider: string;
    FURL: string;
    FHeaders: TStringList;
    FSocket: TSecureWebSocket;
    FRequestDone: Boolean;
    FProblem: string;
    procedure RequestDone(Sender: TObject; RqType: THttpRequest; ErrCode: Word);
    procedure FrameReceived(Sender: TSslWebSocketCli; const APacket: string; var AFrame: TWebSocketReceivedFrame);
    procedure NoteClose(AData: TStream);
    procedure PassOn(const AMessage: string);
    function RefusalText: string;
    procedure Open;
    procedure Run;
    procedure SayGoodbye;
  protected
    procedure Execute; override;
  public
    constructor Create(AChat: TBaseVoiceChat);
    destructor Destroy; override;
  end;

{ TVoiceLink }

constructor TVoiceLink.Create(AChat: TBaseVoiceChat);
begin
  inherited Create(True);
  FChat := AChat;
  FProvider := AChat.ProviderName;
  FURL := AChat.ConnectURL;
  FHeaders := TStringList.Create;
  AChat.AddHeaders(FHeaders);
end;

destructor TVoiceLink.Destroy;
begin
  inherited; // waits for Execute, and drops what it queued
  FHeaders.Free;
end;

procedure TVoiceLink.RequestDone(Sender: TObject; RqType: THttpRequest; ErrCode: Word);
begin
  FRequestDone := True;
end;

procedure TVoiceLink.FrameReceived(Sender: TSslWebSocketCli; const APacket: string; var AFrame: TWebSocketReceivedFrame);
var
  LBytes: TBytes;
begin
  if AFrame.Kind = wsfkClose then
    NoteClose(AFrame.Data)
  else if AFrame.Kind = wsfkText then
    PassOn(APacket)
  else if (AFrame.Kind = wsfkBin) and Assigned(AFrame.Data) then
  begin
    // Google sends its JSON like this
    SetLength(LBytes, AFrame.Data.Size);
    AFrame.Data.Position := 0;
    AFrame.Data.ReadBuffer(LBytes, Length(LBytes));
    PassOn(TEncoding.UTF8.GetString(LBytes));
  end;
end;

procedure TVoiceLink.PassOn(const AMessage: string);
var
  LMessage: string;
begin
  LMessage := AMessage;
  Queue(procedure
    begin
      FChat.Received(LMessage);
    end);
end;

procedure TVoiceLink.NoteClose(AData: TStream);
var
  LBytes: TBytes;
  LCode: Integer;
begin
  if not Assigned(AData) or (AData.Size < 2) then
    Exit;
  SetLength(LBytes, AData.Size);
  AData.Position := 0;
  AData.ReadBuffer(LBytes[0], Length(LBytes));
  LCode := LBytes[0] shl 8 or LBytes[1];
  if LCode > 1000 then
    FProblem := Trim(Format('%s ended the conversation (%d) %s',
      [FProvider, LCode, TEncoding.UTF8.GetString(LBytes, 2, Length(LBytes) - 2)]));
end;

function TVoiceLink.RefusalText: string;
var
  LBody: TJSONValue;
begin
  Result := FSocket.NoAnswerText;
  if Result <> '' then
    Exit(Format('%s could not be reached: %s', [FProvider, Result]));

  // The reason is in the body: {"error":"..."} or {"error":{"message":"..."}}
  Result := '';
  LBody := TJSONObject.ParseJSONValue(FSocket.ResponseRaw);
  try
    if LBody is TJSONObject then
      if not LBody.TryGetValue<string>('error.message', Result) then
        LBody.TryGetValue<string>('error', Result);
  finally
    LBody.Free;
  end;
  if Result = '' then
    Result := FSocket.ReasonPhrase;
  Result := Format('%s refused the connection: %s', [FProvider, Result]);
end;

procedure TVoiceLink.Open;
var
  LWatch: TStopwatch;
begin
  FSocket := TSecureWebSocket.Create(nil);
  FSocket.ExtraHeaders.AddStrings(FHeaders);
  FSocket.Connection := 'Upgrade';
  FSocket.OnWSFrameRcvd := FrameReceived;
  FSocket.OnRestRequestDone := RequestDone;

  // Not the blocking kind of connect: Disconnect must not have to wait for it
  FSocket.WSConnect(FURL, True);
  LWatch := TStopwatch.StartNew;
  while not Terminated and not FSocket.IsWSConnected do
  begin
    if FRequestDone then
      raise EVoiceChatError.Create(RefusalText);
    if LWatch.ElapsedMilliseconds > CONNECT_TIMEOUT_MS then
      raise EVoiceChatError.CreateFmt('%s did not answer in time', [FProvider]);
    FSocket.ProcessMessages;
    Sleep(5);
  end;
end;

procedure TVoiceLink.Run;
var
  LMessage: string;
begin
  while not Terminated and FSocket.IsWSConnected do
  begin
    while FChat.NextMessage(LMessage) do
      FSocket.WSSendText(nil, LMessage);
    FSocket.ProcessMessages;
    // Wakes for something to send; what arrives is picked up each 10 ms
    FChat.FWake.WaitFor(10);
  end;
end;

procedure TVoiceLink.SayGoodbye;
var
  LWatch: TStopwatch;
begin
  if not FSocket.IsWSConnected then
    Exit;
  FSocket.WSClose(wscrNormalClosure, '');
  LWatch := TStopwatch.StartNew;
  while FSocket.IsWSConnected and (LWatch.ElapsedMilliseconds < 200) do
  begin
    FSocket.ProcessMessages;
    Sleep(5);
  end;
end;

procedure TVoiceLink.Execute;
begin
  try
    try
      Open;
      if not Terminated then
      begin
        Queue(FChat.LinkOpened);
        Run;
      end;
      if Terminated then
        SayGoodbye;
    finally
      FreeAndNil(FSocket);
    end;
  except
    on E: Exception do
      FProblem := E.Message;
  end;
  if not Terminated then
    Queue(procedure
      begin
        FChat.LinkClosed(FProblem);
      end);
end;

{ TBaseVoiceChat }

constructor TBaseVoiceChat.Create(const AApiKey: string);
begin
  inherited Create;
  FApiKey := AApiKey;
  FBaseURL := DefaultBaseURL;
  FModel := Models[0];
  FVoice := Voices[0];
  FSampleRate := SampleRates[0];
  FFunctions := TFunctionRegistry.Create;
  FOutbox := TQueue<string>.Create;
  FOutboxLock := TCriticalSection.Create;
  FWake := TEvent.Create(nil, False, False, '');
  FTexts := TDictionary<string, string>.Create;
  FSpoken := TList<TSpokenItem>.Create;
end;

destructor TBaseVoiceChat.Destroy;
begin
  if Assigned(FOutboxLock) then
    CloseLink; // no events while being freed
  FSpoken.Free;
  FTexts.Free;
  FWake.Free;
  FOutboxLock.Free;
  FOutbox.Free;
  FFunctions.Free;
  inherited;
end;

procedure TBaseVoiceChat.SetSampleRate(AValue: Integer);
var
  LRate: Integer;
begin
  for LRate in SampleRates do
    if LRate = AValue then
    begin
      FSampleRate := AValue;
      Exit;
    end;
  raise EVoiceChatError.CreateFmt('%s does not use sound at %d samples a second', [ProviderName, AValue]);
end;

procedure TBaseVoiceChat.SetAccepting(AValue: Boolean);
begin
  FOutboxLock.Enter;
  try
    FAccepting := AValue;
    if not AValue then
      FOutbox.Clear;
  finally
    FOutboxLock.Leave;
  end;
end;

procedure TBaseVoiceChat.Send(const AMessage: string);
begin
  FOutboxLock.Enter;
  try
    FOutbox.Enqueue(AMessage);
  finally
    FOutboxLock.Leave;
  end;
  FWake.SetEvent;
end;

function TBaseVoiceChat.NextMessage(out AMessage: string): Boolean;
begin
  FOutboxLock.Enter;
  try
    Result := FOutbox.Count > 0;
    if Result then
      AMessage := FOutbox.Dequeue;
  finally
    FOutboxLock.Leave;
  end;
end;

procedure TBaseVoiceChat.ResetConversation;
begin
  FTexts.Clear;
  FSpoken.Clear;
  FHandedOver := 0;
  FStoppedReply := '';
end;

procedure TBaseVoiceChat.ApplySettings(ASettings: TStrings);
begin
  // Most need none
end;

procedure TBaseVoiceChat.Connect;
begin
  if FState <> vcsDisconnected then
    Exit;
  if FApiKey = '' then
    raise EVoiceChatError.CreateFmt('An API key is needed for %s', [ProviderName]);
  if FBaseURL = '' then
    raise EVoiceChatError.CreateFmt('The address of %s is not set', [ProviderName]);
  ResetConversation;
  SetAccepting(False);
  if Assigned(FOutput) then
    FOutput.Open(FSampleRate);
  FLink := TVoiceLink.Create(Self);
  FState := vcsConnecting;
  FLink.Start;
end;

procedure TBaseVoiceChat.CloseLink;
begin
  SetAccepting(False);
  FState := vcsDisconnected;
  FreeAndNil(FLink);
  if Assigned(FOutput) then
    FOutput.Close;
end;

procedure TBaseVoiceChat.Disconnect;
begin
  if FState = vcsDisconnected then
    Exit;
  CloseLink;
  if Assigned(FOnDisconnected) then
    FOnDisconnected(Self);
end;

// Waiting for the connection thread to end still runs what it has queued, so
// these three can come after the conversation is over
procedure TBaseVoiceChat.Received(const AMessage: string);
begin
  if FState <> vcsDisconnected then
    HandleMessage(AMessage);
end;

procedure TBaseVoiceChat.LinkOpened;
begin
  if FState = vcsConnecting then
    Send(SessionMessage);
end;

procedure TBaseVoiceChat.LinkClosed(const AProblem: string);
var
  LProblem: string;
begin
  if FState = vcsDisconnected then
    Exit;
  LProblem := AProblem; // belongs to the thread that is about to be freed
  if (LProblem = '') and (FState = vcsConnecting) then
    LProblem := Format('%s closed the connection', [ProviderName]);
  if (LProblem <> '') and Assigned(FOnError) then
    FOnError(Self, LProblem);
  Disconnect;
end;

procedure TBaseVoiceChat.SessionReady;
begin
  if FState <> vcsConnecting then
    Exit; // later changes to the session are confirmed as well
  FState := vcsConnected;
  SetAccepting(True);
  if Assigned(FOnConnected) then
    FOnConnected(Self);
end;

procedure TBaseVoiceChat.ReportError(const AMessage: string);
var
  LFatal: Boolean;
begin
  LFatal := FState = vcsConnecting;
  if Assigned(FOnError) then
    FOnError(Self, AMessage);
  if LFatal then
    Disconnect;
end;

procedure TBaseVoiceChat.SendAudio(const AData: TBytes);
var
  LMessage: string;
begin
  if (Length(AData) = 0) or not FAccepting then
    Exit;
  LMessage := AudioMessage(AData);
  FOutboxLock.Enter;
  try
    if not FAccepting then
      Exit; // disconnected in the meantime
    FOutbox.Enqueue(LMessage);
  finally
    FOutboxLock.Leave;
  end;
  FWake.SetEvent;
end;

procedure TBaseVoiceChat.SendAudio(AData: TStream);
var
  LBytes: TBytes;
begin
  SetLength(LBytes, AData.Size);
  AData.Position := 0;
  AData.ReadBuffer(LBytes, Length(LBytes));
  SendAudio(LBytes);
end;

procedure TBaseVoiceChat.SendText(const AText: string);
begin
  if FState <> vcsConnected then
    raise EVoiceChatError.Create('Connect before sending a message');
  Interrupt;
  DoSendText(AText);
end;

procedure TBaseVoiceChat.Interrupt;
begin
  if FState <> vcsConnected then
    Exit;
  CancelReply;
  StopTalking;
end;

procedure TBaseVoiceChat.PlayAudio(const AReplyId, AItemId: string; const AData: TBytes);
var
  LItem: TSpokenItem;
  LLast: Integer;
begin
  // The rest of an answer that was interrupted can still be on its way
  if (AReplyId <> '') and (AReplyId = FStoppedReply) then
    Exit;
  LLast := FSpoken.Count - 1;
  if (LLast >= 0) and (FSpoken[LLast].Id = AItemId) then
  begin
    LItem := FSpoken[LLast];
    Inc(LItem.Size, Length(AData));
    FSpoken[LLast] := LItem;
  end
  else
  begin
    // Those before it that have been heard no longer matter
    if Assigned(FOutput) then
      while (FSpoken.Count > 0) and (FSpoken[0].Start + FSpoken[0].Size <= FOutput.PlayedBytes) do
        FSpoken.Delete(0);
    LItem.Id := AItemId;
    LItem.Start := FHandedOver;
    LItem.Size := Length(AData);
    FSpoken.Add(LItem);
  end;
  Inc(FHandedOver, Length(AData));
  if Assigned(FOutput) then
    FOutput.Play(AData);
  if Assigned(FOnAudio) then
    FOnAudio(Self, AData);
end;

// Cuts the sound, and tells the provider where, so that the model knows what
// was heard and what was not
procedure TBaseVoiceChat.StopTalking;
var
  LItem: TSpokenItem;
  LPlayed, LHeard: Int64;
begin
  FStoppedReply := CurrentReply;
  if Assigned(FOutput) then
  begin
    LPlayed := FOutput.PlayedBytes;
    FOutput.Clear;
    for LItem in FSpoken do
    begin
      LHeard := EnsureRange(LPlayed - LItem.Start, 0, LItem.Size);
      if (LHeard < LItem.Size) and (LItem.Id <> '') then
        Truncate(LItem.Id, LHeard * 1000 div (FSampleRate * BYTES_PER_SAMPLE));
    end;
    FHandedOver := FOutput.PlayedBytes;
  end;
  FSpoken.Clear;
end;

procedure TBaseVoiceChat.UserSpeaking(ASpeaking: Boolean);
begin
  if ASpeaking then
    StopTalking;
  if Assigned(FOnUserSpeaking) then
    FOnUserSpeaking(Self, ASpeaking);
end;

procedure TBaseVoiceChat.AddTranscript(ASpeaker: TVoiceSpeaker; const AId, AMore: string);
var
  LText: string;
begin
  if not FTexts.TryGetValue(AId, LText) then
    LText := '';
  SetTranscript(ASpeaker, AId, LText + AMore, False);
end;

procedure TBaseVoiceChat.SetTranscript(ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
begin
  if AFinal then
    FTexts.Remove(AId)
  else
    FTexts.AddOrSetValue(AId, AText);
  if Assigned(FOnTranscript) then
    FOnTranscript(Self, ASpeaker, AId, AText, AFinal);
end;

function TBaseVoiceChat.RunFunction(const AName, AArguments: string): string;
var
  LCall: TJSONObject;
begin
  LCall := TJSONObject.Create;
  try
    LCall.AddPair('name', AName);
    // A function without parameters can be called with no arguments at all
    LCall.AddPair('arguments', IfThen(Trim(AArguments) = '', '{}', AArguments));
    try
      FFunctions.InvokeFunction(LCall, Result);
    except
      on E: Exception do
        Result := 'Error: ' + E.Message;
    end;
  finally
    LCall.Free;
  end;
  if Assigned(FOnFunctionCall) then
    FOnFunctionCall(Self, AName, AArguments, Result);
end;

end.
