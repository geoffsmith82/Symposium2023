unit Test.VoiceChat;

// Checks the voice chat classes against the public documentation:
//   OpenAI  https://developers.openai.com/api/docs/guides/realtime-conversations
//   xAI     https://docs.x.ai/developers/model-capabilities/audio/speech-to-speech
//   Google  https://ai.google.dev/api/live
// A WebSocket server on 127.0.0.1 plays the provider: no key is used, nothing
// is charged, and no microphone or speaker is needed.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  OverbyteIcsHttpAppServer,
  OverbyteIcsWebSocketCli,
  OverbyteIcsWebSocketSrv,
  DUnitX.TestFramework,
  uAudioStream,
  uLLM.Functions,
  uVoiceChat;

type
  // Has one function, which takes until Release, or until it has to stop
  TSlowSource = class(TInterfacedPersistent, IFunctionSource)
  private
    procedure AddFunctionsTo(ARegistry: TFunctionRegistry);
  public
    Started, Stopped: Integer;
    Release: Boolean;
    ThreadID: TThreadID;
  end;

  TVoiceServer = class
  private
    FServer: THttpAppSrv;
    FClient: THttpWSSrvConn;
    FReceived: TObjectList<TJSONObject>;
    procedure ClientConnect(Sender, AClient: TObject; AError: Word);
    procedure Handshake(AClient: THttpWSSrvConn; var AOK: Boolean; var AWelcome: string);
    procedure FrameReceived(AClient: THttpWSSrvConn; const APacket: string; var AFrame: TWebSocketReceivedFrame);
  public
    Refuse: Boolean;
    Silent: Boolean; // does not confirm the session
    Path, Query, Authorization, GoogleKey, AzureKey: string;
    constructor Create;
    destructor Destroy; override;
    function URL: string;
    procedure Pump;
    procedure Say(const AMessage: string);
    procedure SayBinary(const AMessage: string);
    procedure Close(AReason: TWebSocketCloseReason; const AText: string);
    // The messages of one type, or all of them for ''
    function CountOf(const AType: string): Integer;
    function Message(const AType: string; AIndex: Integer = 0): TJSONObject;
    function Types: string;
  end;

  // A speaker that plays only as much as a test says
  TFakeOutput = class(TInterfacedObject, IAudioStreamOutput)
  public
    Rate: Integer;
    IsOpen: Boolean;
    Given: Integer;
    Heard: Int64;
    Clears: Integer;
    procedure Open(ASampleRate: Integer);
    procedure Close;
    procedure Play(const AData: TBytes);
    procedure Clear;
    function PlayedBytes: Int64;
  end;

  [TestFixture]
  TVoiceChatTests = class
  private
    FServer: TVoiceServer;
    FChat: TBaseVoiceChat;
    FOutput: TFakeOutput;
    FOutputRef: IAudioStreamOutput;
    FLog: TStringList; // what the program was told, in order
    FErrors: TStringList;
    FSource: TSlowSource;
    procedure Call(const AId, AName: string);
    procedure StartSlowTool(AClass: TVoiceChatClass);
    procedure Start(AClass: TVoiceChatClass; AConnect: Boolean = True);
    procedure WaitFor(const ACondition: TFunc<Boolean>; const AWhat: string);
    procedure WaitForSent(const AType: string; ACount: Integer = 1);
    procedure Settle;
    procedure Reply(const AId: string);
    procedure Speak(const AReply, AItem: string; ABytes: Integer);
    procedure GeminiSays(const AContent: string);
    procedure NoteError(Sender: TObject; const AMessage: string);
    procedure NoteTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure NoteConnected(Sender: TObject);
    procedure NoteDisconnected(Sender: TObject);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure OpenAI_Session_Matches;
    [Test] procedure XAI_Session_Matches;
    [Test] procedure Azure_Session_Matches;
    [Test] procedure Azure_Address_Comes_From_The_Endpoint;
    [Test] procedure Azure_Can_Leave_Out_Transcription;
    [Test] procedure Failed_Transcription_Is_Reported_Once;
    [Test] procedure Sample_Rate_Must_Be_Supported;
    [Test] procedure Audio_Is_Sent_Only_While_Connected;
    [Test] procedure Turns_Are_Written_Down_In_Order;
    [Test] procedure XAI_Transcript_Updates_Replace_Each_Other;
    [Test] procedure Interruption_Tells_What_Was_Heard;
    [Test] procedure Nothing_Is_Cut_From_What_Was_Heard;
    [Test] procedure Interrupt_Cancels_Only_An_Unfinished_Reply;
    [Test] procedure Text_Is_Sent_As_A_User_Turn;
    [Test] procedure Functions_Are_Offered_And_Answered;
    [Test] procedure A_Failing_Function_Is_Reported_To_The_Model;
    [Test] procedure A_Cut_Off_Reply_Calls_Nothing;
    [Test] procedure A_Tool_Does_Not_Hold_Up_The_Conversation;
    [Test] procedure Own_Functions_Stay_In_The_Main_Thread;
    [Test] procedure A_Tool_Waits_For_The_Reply_Before_Its_Own;
    [Test] procedure A_Tool_Leaves_The_Answer_To_What_The_User_Says;
    [Test] procedure A_Refused_Answer_Is_Asked_For_Again;
    [Test] procedure Disconnect_Stops_A_Tool;
    [Test] procedure Free_Stops_A_Tool;
    [Test] procedure Large_Messages_Arrive_Whole;
    [Test] procedure Refused_Connection_Is_Reported;
    [Test] procedure Unreachable_Server_Is_Reported;
    [Test] procedure Rejected_Settings_End_The_Conversation;
    [Test] procedure Later_Errors_Do_Not_End_It;
    [Test] procedure Close_Reason_Is_Reported;
    [Test] procedure Can_Connect_Again;
    [Test] procedure Disconnect_Does_Not_Wait_For_A_Slow_Server;
    [Test] procedure Free_While_Talking_Is_Safe;
    [Test] procedure Gemini_Session_Matches;
    [Test] procedure Gemini_Input_Matches;
    [Test] procedure Gemini_Turns_Are_Written_Down_In_Order;
    [Test] procedure Gemini_Interruption_Drops_The_Rest;
    [Test] procedure Gemini_Interruption_Needs_No_Voice_Activity;
    [Test] procedure Gemini_Functions_Are_Answered_Together;
    [Test] procedure Gemini_Can_Cancel_A_Tool;
    [Test] procedure Gemini_Large_Messages_Arrive_Whole;
    [Test] procedure Gemini_Refusal_Is_Reported;
    [Test] procedure Quiet_Microphone_Is_Made_Louder;
    [Test] procedure Loud_Microphone_Is_Left_Alone;
  end;

implementation

uses
  System.NetEncoding,
  System.Diagnostics,
  System.SyncObjs,
  IdContext,
  IdTCPServer,
  IdSocketHandle,
  uAIRequest,
  uAutoVolume,
  uVoiceChat.Azure,
  uVoiceChat.Gemini,
  uVoiceChat.OpenAI,
  uVoiceChat.XAI;

{ TSlowSource }

procedure TSlowSource.AddFunctionsTo(ARegistry: TFunctionRegistry);
begin
  ARegistry.RegisterFunction('look', 'Takes a while', TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
    function(const AArguments: TJSONObject): string
    begin
      ThreadID := TThread.CurrentThread.ThreadID;
      TInterlocked.Increment(Started);
      while not Release do
      begin
        if IsRequestCancelled then
        begin
          TInterlocked.Increment(Stopped);
          raise ELLMCancelled.Create('stopped');
        end;
        Sleep(2);
      end;
      Result := 'found';
    end);
end;

{ TVoiceServer }

// Google's messages have no type, but one part that is named after what it is
function TypeOf(AMessage: TJSONObject): string;
begin
  Result := AMessage.GetValue<string>('type', '');
  if (Result = '') and (AMessage.Count > 0) then
    Result := AMessage.Pairs[0].JsonString.Value;
end;

constructor TVoiceServer.Create;
begin
  inherited;
  FReceived := TObjectList<TJSONObject>.Create(True);
  FServer := THttpAppSrv.Create(nil);
  FServer.Addr := '127.0.0.1';
  FServer.Port := '0';
  FServer.ClientClass := THttpWSSrvConn;
  FServer.OnClientConnect := ClientConnect;
  FServer.Start;
end;

destructor TVoiceServer.Destroy;
begin
  FServer.Stop;
  FServer.Free;
  FReceived.Free;
  inherited;
end;

function TVoiceServer.URL: string;
begin
  Result := 'ws://127.0.0.1:' + FServer.WSocketServer.GetXPort + '/v1/realtime';
end;

procedure TVoiceServer.ClientConnect(Sender, AClient: TObject; AError: Word);
begin
  FClient := AClient as THttpWSSrvConn;
  FClient.OnWSHandshake := Handshake;
  FClient.OnWSFrameRcvd := FrameReceived;
end;

procedure TVoiceServer.Handshake(AClient: THttpWSSrvConn; var AOK: Boolean; var AWelcome: string);
begin
  Path := AClient.WSReqPage;
  Query := AClient.WSReqParams;
  Authorization := Trim(AClient.RequestHeader.Values['Authorization']);
  AzureKey := Trim(AClient.RequestHeader.Values['api-key']);
  GoogleKey := Trim(AClient.RequestHeader.Values['x-goog-api-key']);
  AOK := not Refuse;
end;

procedure TVoiceServer.FrameReceived(AClient: THttpWSSrvConn; const APacket: string; var AFrame: TWebSocketReceivedFrame);
var
  LMessage: TJSONObject;
begin
  if AFrame.Kind <> wsfkText then
    Exit;
  LMessage := TJSONObject.ParseJSONValue(APacket) as TJSONObject;
  FReceived.Add(LMessage);
  if (TypeOf(LMessage) = 'session.update') and not Silent then
    Say('{"type":"session.updated","session":{}}')
  else if (TypeOf(LMessage) = 'setup') and not Silent then
    SayBinary('{"setupComplete":{}}');
end;

procedure TVoiceServer.Pump;
begin
  FServer.ProcessMessages;
end;

procedure TVoiceServer.Say(const AMessage: string);
begin
  FClient.WSSendText(nil, AMessage);
end;

procedure TVoiceServer.SayBinary(const AMessage: string);
var
  LStream: TStringStream;
begin
  LStream := TStringStream.Create(AMessage, TEncoding.UTF8);
  try
    FClient.WSSendBinaryStream(nil, LStream);
  finally
    LStream.Free;
  end;
end;

procedure TVoiceServer.Close(AReason: TWebSocketCloseReason; const AText: string);
begin
  FClient.WSClose(AReason, AText);
end;

function TVoiceServer.CountOf(const AType: string): Integer;
var
  LMessage: TJSONObject;
begin
  Result := 0;
  for LMessage in FReceived do
    if (AType = '') or (TypeOf(LMessage) = AType) then
      Inc(Result);
end;

function TVoiceServer.Message(const AType: string; AIndex: Integer): TJSONObject;
var
  LMessage: TJSONObject;
begin
  for LMessage in FReceived do
    if TypeOf(LMessage) = AType then
    begin
      if AIndex = 0 then
        Exit(LMessage);
      Dec(AIndex);
    end;
  raise Exception.CreateFmt('No %s was sent, only: %s', [AType, Types]);
end;

function TVoiceServer.Types: string;
var
  LMessage: TJSONObject;
begin
  Result := '';
  for LMessage in FReceived do
    Result := Trim(Result + ' ' + TypeOf(LMessage));
end;

{ TFakeOutput }

procedure TFakeOutput.Open(ASampleRate: Integer);
begin
  Rate := ASampleRate;
  IsOpen := True;
  Given := 0;
  Heard := 0;
end;

procedure TFakeOutput.Close;
begin
  IsOpen := False;
end;

procedure TFakeOutput.Play(const AData: TBytes);
begin
  Inc(Given, Length(AData));
end;

procedure TFakeOutput.Clear;
begin
  Inc(Clears);
end;

function TFakeOutput.PlayedBytes: Int64;
begin
  Result := Heard;
end;

{ TVoiceChatTests }

procedure TVoiceChatTests.Setup;
begin
  FServer := TVoiceServer.Create;
  FLog := TStringList.Create;
  FErrors := TStringList.Create;
  FOutput := TFakeOutput.Create;
  FOutputRef := FOutput;
end;

procedure TVoiceChatTests.TearDown;
begin
  FreeAndNil(FChat);
  FreeAndNil(FSource);
  FOutputRef := nil;
  FreeAndNil(FErrors);
  FreeAndNil(FLog);
  FreeAndNil(FServer);
end;

procedure TVoiceChatTests.NoteError(Sender: TObject; const AMessage: string);
begin
  FErrors.Add(AMessage);
end;

procedure TVoiceChatTests.NoteTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
const
  NAMES: array[TVoiceSpeaker] of string = ('user', 'assistant');
begin
  FLog.Add(Format('%s %s "%s"%s', [NAMES[ASpeaker], AId, AText, StringOfChar('.', Ord(AFinal))]));
end;

procedure TVoiceChatTests.NoteConnected(Sender: TObject);
begin
  FLog.Add('connected');
end;

procedure TVoiceChatTests.NoteDisconnected(Sender: TObject);
begin
  FLog.Add('disconnected');
end;

procedure TVoiceChatTests.WaitFor(const ACondition: TFunc<Boolean>; const AWhat: string);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while not ACondition() do
  begin
    if LWatch.ElapsedMilliseconds > 5000 then
      Assert.Fail(Format('Waited in vain for %s. Sent: %s. Errors: %s', [AWhat, FServer.Types, FErrors.CommaText]));
    FServer.Pump;
    CheckSynchronize(1);
  end;
end;

procedure TVoiceChatTests.WaitForSent(const AType: string; ACount: Integer);
begin
  WaitFor(function: Boolean
    begin
      Result := FServer.CountOf(AType) >= ACount;
    end, AType);
end;

// Long enough for anything that should not happen to have happened
procedure TVoiceChatTests.Settle;
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while LWatch.ElapsedMilliseconds < 120 do
  begin
    FServer.Pump;
    CheckSynchronize(1);
  end;
end;

procedure TVoiceChatTests.Start(AClass: TVoiceChatClass; AConnect: Boolean);
begin
  FChat := AClass.Create('test-key');
  FChat.BaseURL := FServer.URL;
  FChat.Output := FOutputRef;
  FChat.OnError := NoteError;
  FChat.OnTranscript := NoteTranscript;
  FChat.OnConnected := NoteConnected;
  FChat.OnDisconnected := NoteDisconnected;
  if not AConnect then
    Exit;
  FChat.Connect;
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsConnected;
    end, 'the connection');
end;

procedure TVoiceChatTests.Reply(const AId: string);
begin
  FServer.Say('{"type":"response.created","response":{"id":"' + AId + '","status":"in_progress"}}');
end;

procedure TVoiceChatTests.Speak(const AReply, AItem: string; ABytes: Integer);
var
  LSound: TBytes;
begin
  SetLength(LSound, ABytes);
  FServer.Say(Format('{"type":"response.output_audio.delta","response_id":"%s","item_id":"%s","content_index":0,"delta":"%s"}',
    [AReply, AItem, TNetEncoding.Base64.EncodeBytesToString(LSound).Replace(sLineBreak, '')]));
end;

procedure TVoiceChatTests.OpenAI_Session_Matches;
var
  LSession: TJSONObject;
begin
  Start(TOpenAIVoiceChat, False);
  FChat.Instructions := 'Be brief.';
  FChat.Voice := 'cedar';
  FChat.Connect;
  WaitForSent('session.update');
  Assert.AreEqual('/v1/realtime', FServer.Path);
  Assert.AreEqual('model=gpt-realtime-2.1', FServer.Query);
  Assert.AreEqual('Bearer test-key', FServer.Authorization);

  LSession := FServer.Message('session.update').GetValue<TJSONObject>('session');
  Assert.AreEqual('realtime', LSession.GetValue<string>('type'));
  Assert.AreEqual('Be brief.', LSession.GetValue<string>('instructions'));
  Assert.AreEqual('["audio"]', LSession.GetValue<TJSONArray>('output_modalities').ToJSON);
  Assert.AreEqual('audio/pcm', LSession.GetValue<string>('audio.input.format.type'));
  Assert.AreEqual(24000, LSession.GetValue<Integer>('audio.input.format.rate'));
  Assert.AreEqual('semantic_vad', LSession.GetValue<string>('audio.input.turn_detection.type'));
  Assert.AreEqual('gpt-transcribe', LSession.GetValue<string>('audio.input.transcription.model'));
  Assert.AreEqual(24000, LSession.GetValue<Integer>('audio.output.format.rate'));
  Assert.AreEqual('cedar', LSession.GetValue<string>('audio.output.voice'));
  Assert.IsNull(LSession.GetValue('tools'), 'there are none');
end;

procedure TVoiceChatTests.XAI_Session_Matches;
var
  LSession: TJSONObject;
begin
  Start(TXAIVoiceChat, False);
  FChat.SampleRate := 16000;
  FChat.Connect;
  WaitForSent('session.update');
  Assert.AreEqual('model=grok-voice-latest', FServer.Query);
  Assert.AreEqual('Bearer test-key', FServer.Authorization);

  LSession := FServer.Message('session.update').GetValue<TJSONObject>('session');
  Assert.AreEqual('eve', LSession.GetValue<string>('voice'));
  Assert.AreEqual('server_vad', LSession.GetValue<string>('turn_detection.type'));
  Assert.AreEqual(16000, LSession.GetValue<Integer>('audio.input.format.rate'));
  Assert.AreEqual(16000, LSession.GetValue<Integer>('audio.output.format.rate'));
  Assert.AreEqual('grok-transcribe', LSession.GetValue<string>('audio.input.transcription.model'));
  Assert.AreEqual(16000, FOutput.Rate, 'the speaker has to match');
end;

// https://learn.microsoft.com/azure/foundry/openai/how-to/realtime-audio-websockets
procedure TVoiceChatTests.Azure_Session_Matches;
var
  LSession: TJSONObject;
begin
  Start(TAzureVoiceChat, False);
  FChat.Model := 'my deployment';
  (FChat as TAzureVoiceChat).TranscriptionDeployment := 'my-transcriber';
  FChat.Connect;
  WaitForSent('session.update');
  Assert.AreEqual('test-key', FServer.AzureKey);
  Assert.AreEqual('', FServer.Authorization, 'that is for Entra tokens');
  // The deployment, and no api-version
  Assert.AreEqual('model=my%20deployment', FServer.Query.Replace('+', '%20'));

  LSession := FServer.Message('session.update').GetValue<TJSONObject>('session');
  Assert.AreEqual('realtime', LSession.GetValue<string>('type'));
  Assert.AreEqual('server_vad', LSession.GetValue<string>('audio.input.turn_detection.type'));
  Assert.AreEqual('my-transcriber', LSession.GetValue<string>('audio.input.transcription.model'));
  Assert.AreEqual(24000, LSession.GetValue<Integer>('audio.input.format.rate'));
  Assert.AreEqual('marin', LSession.GetValue<string>('audio.output.voice'));
end;

procedure TVoiceChatTests.Azure_Address_Comes_From_The_Endpoint;
const
  EXPECTED = 'wss://my-resource.openai.azure.com/openai/v1/realtime';
var
  LChat: TAzureVoiceChat;
  LEndpoint: string;
begin
  LChat := TAzureVoiceChat.Create('test-key');
  try
    for LEndpoint in ['https://my-resource.openai.azure.com', 'https://my-resource.openai.azure.com/',
      'https://my-resource.openai.azure.com/openai/v1/', ' my-resource.openai.azure.com '] do
    begin
      LChat.BaseURL := '';
      LChat.Endpoint := LEndpoint;
      Assert.AreEqual(EXPECTED, LChat.BaseURL, LEndpoint);
    end;
    LChat.Endpoint := '';
    Assert.WillRaiseWithMessage(LChat.Connect, EVoiceChatError, 'The address of Azure OpenAI is not set');
    Assert.AreEqual(Ord(vcsDisconnected), Ord(LChat.State));
  finally
    LChat.Free;
  end;
end;

procedure TVoiceChatTests.Azure_Can_Leave_Out_Transcription;
begin
  Start(TAzureVoiceChat, False);
  (FChat as TAzureVoiceChat).TranscriptionDeployment := '';
  FChat.Connect;
  WaitForSent('session.update');
  Assert.IsNull(FServer.Message('session.update').FindValue('session.audio.input.transcription'));
end;

procedure TVoiceChatTests.Failed_Transcription_Is_Reported_Once;
const
  FAILED = '{"type":"conversation.item.input_audio_transcription.failed","item_id":"%s",' +
    '"error":{"type":"transcription_error","message":"No such deployment"}}';
begin
  Start(TAzureVoiceChat);
  FServer.Say(Format(FAILED, ['u1']));
  FServer.Say(Format(FAILED, ['u2']));
  Settle;
  Assert.AreEqual(1, FErrors.Count);
  Assert.AreEqual('Azure OpenAI could not write down what you said: No such deployment', FErrors[0]);
  Assert.AreEqual(Ord(vcsConnected), Ord(FChat.State));
end;

procedure TVoiceChatTests.Sample_Rate_Must_Be_Supported;
begin
  Start(TOpenAIVoiceChat, False);
  Assert.WillRaise(procedure
    begin
      FChat.SampleRate := 16000;
    end, EVoiceChatError);
  Assert.AreEqual(24000, FChat.SampleRate);
end;

procedure TVoiceChatTests.Audio_Is_Sent_Only_While_Connected;
var
  LSound: TBytes;
  LThread: TThread;
  I: Integer;
begin
  SetLength(LSound, 4800);
  for I := 0 to High(LSound) do
    LSound[I] := Byte(I * 7);
  Start(TOpenAIVoiceChat, False);
  FChat.SendAudio(LSound);
  FChat.Connect;
  FChat.SendAudio(LSound);
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsConnected;
    end, 'the connection');
  Settle;
  Assert.AreEqual(0, FServer.CountOf('input_audio_buffer.append'), 'sent too soon');

  // A recorder calls from a thread of its own
  LThread := TThread.CreateAnonymousThread(procedure
    begin
      FChat.SendAudio(LSound);
    end);
  LThread.Start;
  WaitForSent('input_audio_buffer.append');
  Assert.AreEqual(LSound, TNetEncoding.Base64.DecodeStringToBytes(
    FServer.Message('input_audio_buffer.append').GetValue<string>('audio')));

  FChat.Disconnect;
  FChat.SendAudio(LSound);
  Settle;
  Assert.AreEqual(1, FServer.CountOf('input_audio_buffer.append'));
end;

procedure TVoiceChatTests.Turns_Are_Written_Down_In_Order;
begin
  Start(TOpenAIVoiceChat);
  FServer.Say('{"type":"input_audio_buffer.speech_started","item_id":"u1","audio_start_ms":0}');
  FServer.Say('{"type":"input_audio_buffer.speech_stopped","item_id":"u1","audio_end_ms":900}');
  FServer.Say('{"type":"input_audio_buffer.committed","item_id":"u1"}');
  Reply('r1');
  FServer.Say('{"type":"response.output_audio_transcript.delta","response_id":"r1","item_id":"a1","delta":"Good "}');
  FServer.Say('{"type":"conversation.item.input_audio_transcription.completed","item_id":"u1","transcript":"Hello"}');
  FServer.Say('{"type":"response.output_audio_transcript.delta","response_id":"r1","item_id":"a1","delta":"day"}');
  FServer.Say('{"type":"response.output_audio_transcript.done","response_id":"r1","item_id":"a1","transcript":"Good day"}');
  WaitFor(function: Boolean
    begin
      Result := FLog.Count >= 6;
    end, 'the transcripts');
  Assert.AreEqual('connected|user u1 ""|assistant a1 "Good "|user u1 "Hello".|assistant a1 "Good day"|assistant a1 "Good day".',
    string.Join('|', FLog.ToStringArray));
end;

procedure TVoiceChatTests.XAI_Transcript_Updates_Replace_Each_Other;
begin
  Start(TXAIVoiceChat);
  FServer.Say('{"type":"conversation.item.input_audio_transcription.updated","item_id":"u1","transcript":"I scream"}');
  FServer.Say('{"type":"conversation.item.input_audio_transcription.updated","item_id":"u1","transcript":"Ice cream please"}');
  FServer.Say('{"type":"conversation.item.input_audio_transcription.completed","item_id":"u1","transcript":"Ice cream please","status":"in_progress"}');
  FServer.Say('{"type":"conversation.item.input_audio_transcription.completed","item_id":"u1","transcript":"Ice cream, please"}');
  WaitFor(function: Boolean
    begin
      Result := FLog.Count >= 5;
    end, 'the transcripts');
  Assert.AreEqual('connected|user u1 "I scream"|user u1 "Ice cream please"|user u1 "Ice cream please"|user u1 "Ice cream, please".',
    string.Join('|', FLog.ToStringArray));
end;

procedure TVoiceChatTests.Interruption_Tells_What_Was_Heard;
begin
  Start(TOpenAIVoiceChat);
  Reply('r1');
  Speak('r1', 'a1', 48000); // a second
  Speak('r1', 'a2', 48000);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 96000;
    end, 'the sound');
  FOutput.Heard := 48000 + 12000; // all of the first, a quarter of the second

  FServer.Say('{"type":"input_audio_buffer.speech_started","item_id":"u1"}');
  WaitForSent('conversation.item.truncate');
  Assert.AreEqual(1, FOutput.Clears);
  Assert.AreEqual('a2', FServer.Message('conversation.item.truncate').GetValue<string>('item_id'));
  Assert.AreEqual(250, FServer.Message('conversation.item.truncate').GetValue<Integer>('audio_end_ms'));
  Assert.AreEqual(0, FServer.Message('conversation.item.truncate').GetValue<Integer>('content_index'));

  // The rest of that answer was on its way. The next one counts from its start.
  Speak('r1', 'a2', 4800);
  Reply('r2');
  Speak('r2', 'a3', 9600);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given >= 105600;
    end, 'the next answer');
  Assert.AreEqual(105600, FOutput.Given, 'the stopped answer went on');
  FOutput.Heard := FOutput.Heard + 4800;
  FServer.Say('{"type":"input_audio_buffer.speech_started","item_id":"u2"}');
  WaitForSent('conversation.item.truncate', 2);
  Settle;
  Assert.AreEqual(2, FServer.CountOf('conversation.item.truncate'));
  Assert.AreEqual('a3', FServer.Message('conversation.item.truncate', 1).GetValue<string>('item_id'));
  Assert.AreEqual(100, FServer.Message('conversation.item.truncate', 1).GetValue<Integer>('audio_end_ms'));
  Assert.AreEqual(0, FServer.CountOf('response.cancel'), 'the server does that itself');
end;

procedure TVoiceChatTests.Nothing_Is_Cut_From_What_Was_Heard;
begin
  Start(TOpenAIVoiceChat);
  Reply('r1');
  Speak('r1', 'a1', 4800);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 4800;
    end, 'the sound');
  FOutput.Heard := 4800;
  FServer.Say('{"type":"input_audio_buffer.speech_started","item_id":"u1"}');
  Settle;
  Assert.AreEqual(1, FOutput.Clears);
  Assert.AreEqual(0, FServer.CountOf('conversation.item.truncate'));
end;

procedure TVoiceChatTests.Interrupt_Cancels_Only_An_Unfinished_Reply;
begin
  Start(TOpenAIVoiceChat);
  FChat.Interrupt;
  Settle;
  Assert.AreEqual('session.update', FServer.Types);

  Reply('r1');
  Speak('r1', 'a1', 4800);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 4800;
    end, 'the sound');
  FChat.Interrupt;
  WaitForSent('conversation.item.truncate');
  Assert.AreEqual('session.update response.cancel conversation.item.truncate', FServer.Types);

  // The answer was finished after all
  FServer.Say('{"type":"error","error":{"code":"response_cancel_not_active","message":"No active response"}}');
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"cancelled","output":[]}}');
  Settle;
  Assert.AreEqual(0, FErrors.Count);
  FChat.Interrupt;
  Settle;
  Assert.AreEqual(1, FServer.CountOf('response.cancel'));
end;

procedure TVoiceChatTests.Text_Is_Sent_As_A_User_Turn;
var
  LItem: TJSONObject;
begin
  Start(TOpenAIVoiceChat);
  FChat.SendText('Caf'#$00E9' "open"?');
  WaitForSent('response.create');
  Assert.AreEqual('session.update conversation.item.create response.create', FServer.Types);
  LItem := FServer.Message('conversation.item.create').GetValue<TJSONObject>('item');
  Assert.AreEqual('message', LItem.GetValue<string>('type'));
  Assert.AreEqual('user', LItem.GetValue<string>('role'));
  Assert.AreEqual('input_text', LItem.GetValue<string>('content[0].type'));
  Assert.AreEqual('Caf'#$00E9' "open"?', LItem.GetValue<string>('content[0].text'));
end;

procedure TVoiceChatTests.Functions_Are_Offered_And_Answered;
var
  LTool: TJSONObject;
begin
  Start(TOpenAIVoiceChat, False);
  FChat.Functions.RegisterFunction('get_time', 'The time in a city',
    TJSONObject.ParseJSONValue('{"type":"object","properties":{"city":{"type":"string"}},"required":["city"]}') as TJSONObject,
    function(const AArguments: TJSONObject): string
    begin
      Result := 'noon in ' + AArguments.GetValue<string>('city');
    end);
  FChat.Connect;
  WaitForSent('session.update');
  LTool := FServer.Message('session.update').GetValue<TJSONObject>('session.tools[0]');
  Assert.AreEqual('function', LTool.GetValue<string>('type'));
  Assert.AreEqual('get_time', LTool.GetValue<string>('name'), 'not inside another object');
  Assert.AreEqual('The time in a city', LTool.GetValue<string>('description'));
  Assert.AreEqual('string', LTool.GetValue<string>('parameters.properties.city.type'));

  // The first is announced twice, the second only at the end
  Reply('r1');
  FServer.Say('{"type":"response.function_call_arguments.done","response_id":"r1","item_id":"f1","call_id":"c1","name":"get_time","arguments":"{\"city\":\"Perth\"}"}');
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"completed","output":[' +
    '{"type":"function_call","call_id":"c1","name":"get_time","arguments":"{\"city\":\"Perth\"}"},' +
    '{"type":"function_call","call_id":"c2","name":"get_time","arguments":"{\"city\":\"Hobart\"}"}]}}');
  WaitForSent('response.create');
  Settle;
  Assert.AreEqual('session.update conversation.item.create conversation.item.create response.create', FServer.Types);
  Assert.AreEqual('function_call_output', FServer.Message('conversation.item.create').GetValue<string>('item.type'));
  Assert.AreEqual('c1', FServer.Message('conversation.item.create').GetValue<string>('item.call_id'));
  Assert.AreEqual('noon in Perth', FServer.Message('conversation.item.create').GetValue<string>('item.output'));
  Assert.AreEqual('c2', FServer.Message('conversation.item.create', 1).GetValue<string>('item.call_id'));
  Assert.AreEqual('noon in Hobart', FServer.Message('conversation.item.create', 1).GetValue<string>('item.output'));
end;

procedure TVoiceChatTests.A_Failing_Function_Is_Reported_To_The_Model;
begin
  Start(TXAIVoiceChat);
  Reply('r1');
  FServer.Say('{"type":"response.function_call_arguments.done","call_id":"c1","name":"unknown","arguments":"{}"}');
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"completed"}}');
  WaitForSent('response.create');
  Assert.StartsWith('Error: ', FServer.Message('conversation.item.create').GetValue<string>('item.output'));
  Assert.AreEqual(Ord(vcsConnected), Ord(FChat.State));
end;

procedure TVoiceChatTests.A_Cut_Off_Reply_Calls_Nothing;
begin
  Start(TOpenAIVoiceChat);
  Reply('r1');
  FServer.Say('{"type":"response.function_call_arguments.done","call_id":"c1","name":"get_time","arguments":"{\"ci"}');
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"cancelled","output":[]}}');
  Settle;
  Assert.AreEqual('session.update', FServer.Types);
  Assert.AreEqual(0, FErrors.Count);
end;

// A reply that does nothing but call a function
procedure TVoiceChatTests.Call(const AId, AName: string);
begin
  Reply('r' + AId);
  FServer.Say(Format('{"type":"response.done","response":{"id":"r%0:s","status":"completed","output":[' +
    '{"type":"function_call","call_id":"%0:s","name":"%1:s","arguments":"{}"}]}}', [AId, AName]));
end;

procedure TVoiceChatTests.StartSlowTool(AClass: TVoiceChatClass);
begin
  Start(AClass, False);
  FSource := TSlowSource.Create;
  FChat.Functions.RegisterFunctions(FSource);
  FChat.Connect;
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsConnected;
    end, 'the connection');
  if AClass = TGeminiVoiceChat then
    FServer.SayBinary('{"toolCall":{"functionCalls":[{"id":"c1","name":"look"},{"id":"c2","name":"look"}]}}')
  else
    Call('c1', 'look');
  WaitFor(function: Boolean
    begin
      Result := FSource.Started = 1;
    end, 'the tool');
end;

procedure TVoiceChatTests.A_Tool_Does_Not_Hold_Up_The_Conversation;
begin
  StartSlowTool(TOpenAIVoiceChat);
  Assert.AreNotEqual(MainThreadID, FSource.ThreadID);
  Speak('r0', 'a0', 400);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 400;
    end, 'sound during the tool');
  Settle;
  Assert.AreEqual('session.update', FServer.Types, 'no output yet');

  FSource.Release := True;
  WaitForSent('response.create');
  Settle;
  Assert.AreEqual('session.update conversation.item.create response.create', FServer.Types);
  Assert.AreEqual('c1', FServer.Message('conversation.item.create').GetValue<string>('item.call_id'));
  Assert.AreEqual('found', FServer.Message('conversation.item.create').GetValue<string>('item.output'));
end;

// They may use the screen. All of one reply are still answered together.
procedure TVoiceChatTests.Own_Functions_Stay_In_The_Main_Thread;
var
  LThread: TThreadID;
begin
  LThread := 0;
  Start(TOpenAIVoiceChat, False);
  FSource := TSlowSource.Create;
  FChat.Functions.RegisterFunctions(FSource);
  FChat.Functions.RegisterFunction('mine', '', TJSONObject.Create,
    function(const AArguments: TJSONObject): string
    begin
      LThread := TThread.CurrentThread.ThreadID;
      Result := 'own';
    end);
  FChat.Connect;
  WaitForSent('session.update');
  Reply('r1');
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"completed","output":[' +
    '{"type":"function_call","call_id":"c1","name":"look","arguments":"{}"},' +
    '{"type":"function_call","call_id":"c2","name":"mine","arguments":"{}"}]}}');
  WaitFor(function: Boolean
    begin
      Result := FSource.Started = 1;
    end, 'the tool');
  Assert.AreEqual(MainThreadID, LThread);
  Settle;
  Assert.AreEqual(0, FServer.CountOf('conversation.item.create'));
  FSource.Release := True;
  WaitForSent('response.create');
  Settle;
  Assert.AreEqual('session.update conversation.item.create conversation.item.create response.create', FServer.Types);
  Assert.AreEqual('found', FServer.Message('conversation.item.create').GetValue<string>('item.output'));
  Assert.AreEqual('own', FServer.Message('conversation.item.create', 1).GetValue<string>('item.output'));
end;

// The provider refuses to make two at a time
procedure TVoiceChatTests.A_Tool_Waits_For_The_Reply_Before_Its_Own;
begin
  StartSlowTool(TOpenAIVoiceChat);
  Reply('r2');
  Settle;
  FSource.Release := True;
  WaitForSent('conversation.item.create');
  Settle;
  Assert.AreEqual(0, FServer.CountOf('response.create'));
  FServer.Say('{"type":"response.done","response":{"id":"r2","status":"completed","output":[]}}');
  WaitForSent('response.create');
  Reply('r3');
  FServer.Say('{"type":"response.done","response":{"id":"r3","status":"completed","output":[]}}');
  Settle;
  Assert.AreEqual(1, FServer.CountOf('response.create'), 'once is enough');
end;

procedure TVoiceChatTests.A_Tool_Leaves_The_Answer_To_What_The_User_Says;
begin
  StartSlowTool(TXAIVoiceChat);
  FServer.Say('{"type":"input_audio_buffer.speech_started","item_id":"u1"}');
  Settle;
  FSource.Release := True;
  WaitForSent('conversation.item.create');
  FServer.Say('{"type":"input_audio_buffer.speech_stopped","item_id":"u1"}');
  Reply('r2');
  FServer.Say('{"type":"response.done","response":{"id":"r2","status":"completed","output":[]}}');
  Settle;
  Assert.AreEqual(0, FServer.CountOf('response.create'), 'the provider begins that answer itself');
end;

procedure TVoiceChatTests.A_Refused_Answer_Is_Asked_For_Again;
begin
  StartSlowTool(TOpenAIVoiceChat);
  FSource.Release := True;
  WaitForSent('response.create');
  Reply('r2');
  FServer.Say('{"type":"error","error":{"code":"conversation_already_has_active_response","message":"Busy"}}');
  Settle;
  Assert.AreEqual(1, FServer.CountOf('response.create'));
  FServer.Say('{"type":"response.done","response":{"id":"r2","status":"completed","output":[]}}');
  WaitForSent('response.create', 2);
  Assert.AreEqual('', FErrors.CommaText);
end;

procedure TVoiceChatTests.Disconnect_Stops_A_Tool;
begin
  StartSlowTool(TOpenAIVoiceChat);
  FChat.Disconnect;
  Assert.AreEqual(1, FSource.Stopped);
  FSource.Release := True;
  FChat.Connect;
  WaitForSent('session.update', 2);
  Settle;
  Assert.AreEqual('session.update session.update', FServer.Types, 'the next conversation does not get the output');
end;

procedure TVoiceChatTests.Free_Stops_A_Tool;
begin
  StartSlowTool(TOpenAIVoiceChat);
  FreeAndNil(FChat);
  Assert.AreEqual(1, FSource.Stopped);
  Settle;
  Assert.AreEqual('connected', FLog.CommaText, 'no events while being freed');
end;

procedure TVoiceChatTests.Large_Messages_Arrive_Whole;
begin
  Start(TOpenAIVoiceChat);
  Reply('r1');
  Speak('r1', 'a1', 300000);
  Speak('r1', 'a1', 200);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 300200;
    end, 'the sound');
  Assert.AreEqual(300200, FOutput.Given);
end;

procedure TVoiceChatTests.Refused_Connection_Is_Reported;
begin
  FServer.Refuse := True;
  Start(TOpenAIVoiceChat, False);
  FChat.Connect;
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsDisconnected;
    end, 'the refusal');
  Assert.AreEqual(1, FErrors.Count);
  Assert.Contains(FErrors[0], 'OpenAI refused the connection');
  Assert.AreEqual('disconnected', FLog.CommaText);
  Assert.IsFalse(FOutput.IsOpen);
end;

procedure TVoiceChatTests.Unreachable_Server_Is_Reported;
begin
  Start(TXAIVoiceChat, False);
  FChat.BaseURL := 'ws://127.0.0.1:1/v1/realtime'; // nothing listens there
  FChat.Connect;
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsDisconnected;
    end, 'the failure');
  Assert.AreEqual(1, FErrors.Count);
  Assert.Contains(FErrors[0], 'xAI Grok could not be reached');
end;

procedure TVoiceChatTests.Rejected_Settings_End_The_Conversation;
begin
  FServer.Silent := True;
  Start(TOpenAIVoiceChat, False);
  FChat.Connect;
  WaitForSent('session.update');
  FServer.Say('{"type":"error","error":{"type":"invalid_request_error","code":"invalid_value","message":"Invalid voice"}}');
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsDisconnected;
    end, 'the end');
  Assert.AreEqual('OpenAI: Invalid voice', FErrors.Text.Trim);
  Assert.AreEqual('disconnected', FLog.CommaText);
end;

procedure TVoiceChatTests.Later_Errors_Do_Not_End_It;
begin
  Start(TOpenAIVoiceChat);
  FServer.Say('{"type":"error","error":{"message":"Something small"}}');
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"failed","status_details":{"error":{"message":"Quota used up"}}}}');
  FServer.Say('not json');
  FServer.Say('{"type":"something.new"}');
  Settle;
  Assert.AreEqual('OpenAI: Something small|OpenAI could not answer: Quota used up', string.Join('|', FErrors.ToStringArray));
  Assert.AreEqual(Ord(vcsConnected), Ord(FChat.State));
end;

procedure TVoiceChatTests.Close_Reason_Is_Reported;
begin
  Start(TOpenAIVoiceChat);
  FServer.Close(wscrGoingAway, 'session limit reached');
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsDisconnected;
    end, 'the end');
  Assert.AreEqual(1, FErrors.Count);
  Assert.Contains(FErrors[0], 'session limit reached');
end;

procedure TVoiceChatTests.Can_Connect_Again;
begin
  Start(TOpenAIVoiceChat);
  FChat.Disconnect;
  FChat.Disconnect;
  FChat.Connect;
  FChat.Connect;
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsConnected;
    end, 'the second connection');
  Assert.AreEqual('connected,disconnected,connected', FLog.CommaText);
  Assert.AreEqual(0, FErrors.Count);
  Assert.IsTrue(FOutput.IsOpen);
end;

type
  TSlowServer = class
    procedure Execute(AContext: TIdContext);
  end;

procedure TSlowServer.Execute(AContext: TIdContext);
begin
  Sleep(20); // takes the connection and never answers
  AContext.Connection.CheckForGracefulDisconnect(False);
end;

procedure TVoiceChatTests.Disconnect_Does_Not_Wait_For_A_Slow_Server;
var
  LSlow: TSlowServer;
  LListener: TIdTCPServer;
  LBinding: TIdSocketHandle;
  LWatch: TStopwatch;
begin
  LSlow := TSlowServer.Create;
  LListener := TIdTCPServer.Create(nil);
  try
    LBinding := LListener.Bindings.Add;
    LBinding.IP := '127.0.0.1';
    LBinding.Port := 0;
    LListener.OnExecute := LSlow.Execute;
    LListener.Active := True;
    Start(TOpenAIVoiceChat, False);
    FChat.BaseURL := Format('ws://127.0.0.1:%d/', [LListener.Bindings[0].Port]);
    FChat.Connect;
    Settle;
    Assert.AreEqual(Ord(vcsConnecting), Ord(FChat.State));
    LWatch := TStopwatch.StartNew;
    FChat.Disconnect;
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 1000, 'the program would hang');
    Assert.AreEqual(0, FErrors.Count);
  finally
    FreeAndNil(FChat);
    LListener.Active := False;
    LListener.Free;
    LSlow.Free;
  end;
end;

procedure TVoiceChatTests.Free_While_Talking_Is_Safe;
var
  I: Integer;
begin
  Start(TOpenAIVoiceChat);
  Reply('r1');
  for I := 1 to 50 do
    Speak('r1', 'a1', 4800);
  FServer.Pump;
  Sleep(50);
  FLog.Clear;
  FreeAndNil(FChat);
  Settle;
  Assert.AreEqual(0, FLog.Count, 'an event after the end');
  Assert.IsFalse(FOutput.IsOpen);
end;

procedure TVoiceChatTests.Gemini_Session_Matches;
var
  LSetup: TJSONObject;
begin
  Start(TGeminiVoiceChat, False);
  FChat.Instructions := 'Be brief.';
  FChat.Voice := 'Kore';
  FChat.Functions.RegisterFunction('get_time', 'The time in a city',
    TJSONObject.ParseJSONValue('{"type":"object","properties":{"city":{"type":"string"}}}') as TJSONObject,
    function(const AArguments: TJSONObject): string
    begin
      Result := '';
    end);
  FChat.Connect;
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsConnected;
    end, 'the connection');
  Assert.AreEqual('test-key', FServer.GoogleKey);
  Assert.AreEqual('', FServer.Query, 'the key is not in the URL');
  Assert.AreEqual(24000, FOutput.Rate);

  LSetup := FServer.Message('setup').GetValue<TJSONObject>('setup');
  Assert.AreEqual('models/gemini-live-1', LSetup.GetValue<string>('model'));
  Assert.AreEqual('["AUDIO"]', LSetup.GetValue<TJSONArray>('generationConfig.responseModalities').ToJSON);
  Assert.AreEqual('Kore', LSetup.GetValue<string>('generationConfig.speechConfig.voiceConfig.prebuiltVoiceConfig.voiceName'));
  Assert.AreEqual('Be brief.', LSetup.GetValue<string>('systemInstruction.parts[0].text'));
  Assert.AreEqual('get_time', LSetup.GetValue<string>('tools[0].functionDeclarations[0].name'));
  Assert.AreEqual('string', LSetup.GetValue<string>('tools[0].functionDeclarations[0].parametersJsonSchema.properties.city.type'));
  Assert.AreEqual('BLOCKING', LSetup.GetValue<string>('tools[0].functionDeclarations[0].behavior'));
  Assert.AreEqual('{}', LSetup.GetValue<TJSONObject>('inputAudioTranscription').ToJSON);
  Assert.AreEqual('{}', LSetup.GetValue<TJSONObject>('outputAudioTranscription').ToJSON);
  Assert.AreEqual('{}', LSetup.GetValue<TJSONObject>('contextWindowCompression.slidingWindow').ToJSON);
end;

procedure TVoiceChatTests.Gemini_Input_Matches;
begin
  Start(TGeminiVoiceChat);
  FChat.SendAudio(TBytes.Create(1, 2, 3, 4));
  FChat.SendText('Say "hi"');
  WaitForSent('clientContent');
  Assert.AreEqual('setup realtimeInput clientContent', FServer.Types);
  Assert.AreEqual('{"mimeType":"audio/pcm;rate=24000","data":"AQIDBA=="}',
    FServer.Message('realtimeInput').GetValue<TJSONObject>('realtimeInput.audio').ToJSON);
  Assert.AreEqual('user', FServer.Message('clientContent').GetValue<string>('clientContent.turns[0].role'));
  Assert.AreEqual('Say "hi"', FServer.Message('clientContent').GetValue<string>('clientContent.turns[0].parts[0].text'));
  Assert.IsTrue(FServer.Message('clientContent').GetValue<Boolean>('clientContent.turnComplete'));
end;

procedure TVoiceChatTests.GeminiSays(const AContent: string);
begin
  FServer.SayBinary('{"serverContent":{' + AContent + '}}');
end;

// What the user said can arrive after the answer has begun
procedure TVoiceChatTests.Gemini_Turns_Are_Written_Down_In_Order;
begin
  Start(TGeminiVoiceChat);
  GeminiSays('"modelTurn":{"parts":[{"text":"a thought","thought":true},{"inlineData":{"mimeType":"audio/pcm;rate=24000","data":"AQIDBA=="}}]},"outputTranscription":{"text":"It is"}');
  GeminiSays('"inputTranscription":{"text":"What time"}');
  GeminiSays('"inputTranscription":{"text":" is it?"}');
  GeminiSays('"outputTranscription":{"text":" noon."}');
  GeminiSays('"generationComplete":true');
  GeminiSays('"turnComplete":true,"interactionStatus":"IDLE"');
  GeminiSays('"inputTranscription":{"text":"Thanks"}');
  WaitFor(function: Boolean
    begin
      Result := FLog.Count >= 10;
    end, 'the transcripts');
  Assert.AreEqual('connected|user user1 ""|assistant reply2 "It is"|user user1 "What time"|user user1 "What time is it?"|' +
    'assistant reply2 "It is noon."|assistant reply2 "It is noon.".|user user1 "What time is it?".|user user3 ""|user user3 "Thanks"',
    string.Join('|', FLog.ToStringArray));
  Assert.AreEqual(4, FOutput.Given);
end;

procedure TVoiceChatTests.Gemini_Interruption_Drops_The_Rest;
const
  SOUND = '"modelTurn":{"parts":[{"inlineData":{"mimeType":"audio/pcm;rate=24000","data":"AQIDBA=="}}]}';
begin
  Start(TGeminiVoiceChat);
  GeminiSays(SOUND);
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 4;
    end, 'the sound');
  FServer.SayBinary('{"voiceActivity":{"type":"ACTIVITY_START","audioOffset":"1s"}}');
  GeminiSays(SOUND); // was on its way
  GeminiSays('"interrupted":true');
  GeminiSays('"turnComplete":true');
  GeminiSays('"inputTranscription":{"text":"Stop"}');
  FServer.SayBinary('{"voiceActivity":{"type":"ACTIVITY_END","audioOffset":"2s"}}');
  WaitFor(function: Boolean
    begin
      Result := FLog.IndexOf('user user3 "Stop"') >= 0;
    end, 'the user');
  Assert.AreEqual(4, FOutput.Given, 'the rest was played');
  Assert.IsTrue(FOutput.Clears > 0);
  // The next answer is heard again
  GeminiSays(SOUND + ',"outputTranscription":{"text":"Sorry"}');
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 8;
    end, 'the next answer');
  Assert.AreEqual('connected|user user1 ""|user user3 ""|user user3 "Stop"|assistant reply4 "Sorry"',
    string.Join('|', FLog.ToStringArray));
end;

// The documentation does not say when voiceActivity is sent
procedure TVoiceChatTests.Gemini_Interruption_Needs_No_Voice_Activity;
begin
  Start(TGeminiVoiceChat);
  GeminiSays('"outputTranscription":{"text":"Once upon"}');
  GeminiSays('"interrupted":true');
  GeminiSays('"turnComplete":true');
  GeminiSays('"inputTranscription":{"text":"Stop"}');
  GeminiSays('"outputTranscription":{"text":"Sorry"}');
  WaitFor(function: Boolean
    begin
      Result := FLog.Count >= 7;
    end, 'the transcripts');
  Assert.AreEqual('connected|user user1 ""|assistant reply2 "Once upon"|assistant reply2 "Once upon".|' +
    'user user3 ""|user user3 "Stop"|assistant reply4 "Sorry"', string.Join('|', FLog.ToStringArray));
  Assert.IsTrue(FOutput.Clears > 0);
end;

procedure TVoiceChatTests.Gemini_Functions_Are_Answered_Together;
var
  LResponses: TJSONArray;
begin
  Start(TGeminiVoiceChat, False);
  FChat.Functions.RegisterFunction('get_time', 'The time in a city',
    TJSONObject.ParseJSONValue('{"type":"object","properties":{"city":{"type":"string"}}}') as TJSONObject,
    function(const AArguments: TJSONObject): string
    begin
      Result := 'noon in ' + AArguments.GetValue<string>('city');
    end);
  FChat.Connect;
  WaitForSent('setup');
  FServer.SayBinary('{"toolCall":{"functionCalls":[{"id":"c1","name":"get_time","args":{"city":"Perth"}},{"id":"c2","name":"unknown"}]}}');
  WaitForSent('toolResponse');
  Settle;
  Assert.AreEqual('setup toolResponse', FServer.Types);
  LResponses := FServer.Message('toolResponse').GetValue<TJSONArray>('toolResponse.functionResponses');
  Assert.AreEqual(2, LResponses.Count);
  Assert.AreEqual('{"id":"c1","name":"get_time","response":{"result":"noon in Perth"}}', LResponses[0].ToJSON);
  Assert.AreEqual('c2', LResponses[1].GetValue<string>('id'));
  Assert.StartsWith('Error: ', LResponses[1].GetValue<string>('response.result'));
end;

// It does so when the user interrupts
procedure TVoiceChatTests.Gemini_Can_Cancel_A_Tool;
begin
  StartSlowTool(TGeminiVoiceChat);
  FServer.SayBinary('{"toolCallCancellation":{"ids":["c1"]}}');
  WaitFor(function: Boolean
    begin
      Result := FSource.Started = 2;
    end, 'the other tool');
  Assert.AreEqual(1, FSource.Stopped);
  FSource.Release := True;
  WaitForSent('toolResponse');
  Assert.AreEqual('[{"id":"c2","name":"look","response":{"result":"found"}}]',
    FServer.Message('toolResponse').GetValue<TJSONArray>('toolResponse.functionResponses').ToJSON);

  FSource.Release := False;
  FServer.SayBinary('{"toolCall":{"functionCalls":[{"id":"c3","name":"look"}]}}');
  WaitFor(function: Boolean
    begin
      Result := FSource.Started = 3;
    end, 'the third tool');
  FServer.SayBinary('{"toolCallCancellation":{"ids":["c3"]}}');
  WaitFor(function: Boolean
    begin
      Result := FSource.Stopped = 2;
    end, 'the cancellation');
  Settle;
  Assert.AreEqual(1, FServer.CountOf('toolResponse'), 'there is nothing left to answer');
end;

procedure TVoiceChatTests.Gemini_Large_Messages_Arrive_Whole;
var
  LSound: TBytes;
begin
  Start(TGeminiVoiceChat);
  SetLength(LSound, 300000);
  GeminiSays('"modelTurn":{"parts":[{"inlineData":{"data":"' +
    TNetEncoding.Base64.EncodeBytesToString(LSound).Replace(sLineBreak, '') + '"}}]}');
  WaitFor(function: Boolean
    begin
      Result := FOutput.Given = 300000;
    end, 'the sound');
  Assert.AreEqual(300000, FOutput.Given);
end;

// What the service does when there is nothing left to pay with
procedure TVoiceChatTests.Gemini_Refusal_Is_Reported;
begin
  FServer.Silent := True;
  Start(TGeminiVoiceChat, False);
  FChat.Connect;
  WaitForSent('setup');
  FServer.Close(wscrInternalServerError, 'Your prepayment credits are depleted.');
  WaitFor(function: Boolean
    begin
      Result := FChat.State = vcsDisconnected;
    end, 'the end');
  Assert.AreEqual(1, FErrors.Count);
  Assert.Contains(FErrors[0], 'Your prepayment credits are depleted.');
end;

// Puts pieces of 100 ms with this peak through it. Returns the last peak.
function PeakAfter(AVolume: TAutoVolume; APeak, APieces: Integer): Integer;
var
  LSound: array[0..2399] of SmallInt;
  I, J: Integer;
begin
  Result := 0;
  for J := 1 to APieces do
  begin
    for I := 0 to High(LSound) do
      LSound[I] := Round(APeak * Sin(I * Pi / 20));
    AVolume.Process(@LSound, SizeOf(LSound));
    Result := 0;
    for I := 0 to High(LSound) do
      if Abs(Integer(LSound[I])) > Result then
        Result := Abs(Integer(LSound[I]));
  end;
end;

procedure TVoiceChatTests.Quiet_Microphone_Is_Made_Louder;
var
  LVolume: TAutoVolume;
begin
  LVolume := TAutoVolume.Create;
  try
    Assert.IsTrue(PeakAfter(LVolume, 1500, 1) > 10000, 'the first word counts');
    Assert.IsTrue(PeakAfter(LVolume, 20000, 1) <= 20000, 'a sudden loud word is distorted');
    Assert.IsTrue(PeakAfter(LVolume, 1500, 1) < 3000, 'a pause changes little');
    Assert.IsTrue(PeakAfter(LVolume, 1500, 300) > 10000, 'it recovers');
    Assert.AreEqual(0, PeakAfter(LVolume, 0, 1000));
  finally
    LVolume.Free;
  end;
end;

procedure TVoiceChatTests.Loud_Microphone_Is_Left_Alone;
var
  LVolume: TAutoVolume;
begin
  LVolume := TAutoVolume.Create;
  try
    Assert.AreEqual(30000, PeakAfter(LVolume, 30000, 3));
    Assert.AreEqual(91, LVolume.Level);
  finally
    LVolume.Free;
  end;
end;

end.
