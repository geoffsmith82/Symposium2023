unit Test.Intelligence.LiveSpeechToText;

// TIntelligenceLiveSpeechToText, and the recognition classes under it, against
// a server on 127.0.0.1 that plays each service. No real key or microphone is
// used. What is sent and received follows the public documentation:
//   Deepgram     https://developers.deepgram.com/reference/speech-to-text/listen-streaming
//   AssemblyAI   https://www.assemblyai.com/docs/api-reference/streaming-api/streaming-api
//   Rev AI       https://docs.rev.ai/api/streaming/

interface

uses
  System.SysUtils,
  System.Classes,
  DUnitX.TestFramework,
  OverbyteIcsWebSocketCli,
  OverbyteIcsWebSocketSrv,
  OverbyteIcsHttpAppServer,
  Intelligence.Connection,
  Intelligence.LiveSpeechToText;

type
  // Reads the frames itself. The server class of ICS 9.7 gets a range check
  // error when a frame with sound arrives in parts, as the tests have those
  // checks on. Programs are not affected: only what a server receives is masked.
  TSpeechConnection = class(THttpWSSrvConn)
  private
    FInput: TBytes;
    FMessage: TBytes;
    FMessageKind: Byte;
    function TakeFrame: Boolean;
  public
    OnMessage: procedure(AKind: Byte; const AData: TBytes) of object;
    procedure ConnectionDataAvailable(Sender: TObject; ErrCode: Word); override;
  end;

  TSpeechServer = class
  private
    FServer: THttpAppSrv;
    FClient: THttpWSSrvConn;
    procedure ClientConnect(Sender, AClient: TObject; AError: Word);
    procedure Handshake(AClient: THttpWSSrvConn; var AOK: Boolean; var AWelcome: string);
    procedure MessageReceived(AKind: Byte; const AData: TBytes);
  public
    Query: string;
    Authorization: string;
    Connections: Integer;
    Audio: TMemoryStream;
    Texts: TStringList; // what came as text
    Refuse: Boolean;
    LastWords: string;  // sent after the message that ends the recording
    constructor Create;
    destructor Destroy; override;
    procedure Pump;
    procedure Say(const AMessage: string);
    procedure Close(AReason: TWebSocketCloseReason; const AText: string);
    function URL: string;
  end;

  [TestFixture]
  TLiveSpeechToTextTests = class
  private
    FServer: TSpeechServer;
    FConnection: TIntelligenceConnection;
    FSpeech: TIntelligenceLiveSpeechToText;
    FLog: TStringList; // the events, in order
    FStartAgain: Boolean;
    FStopOnText: Boolean;
    FRaiseOnText: Boolean;
    procedure WaitFor(const ACondition: TFunc<Boolean>; const AWhat: string);
    procedure WaitForLog(const ALine: string);
    procedure Settle(AMilliseconds: Integer = 120);
    procedure Start(const AProvider: string = 'Deepgram');
    procedure Stop;
    procedure SendSound(ABytes: Integer; AValue: Byte = 1);
    function Log: string;
    procedure GiveKey(Sender: TObject; const AKeyName: string; var AKey: string);
    procedure NoteStarted(Sender: TObject);
    procedure NoteStopped(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure NotePartial(Sender: TObject; const AText: string);
    procedure NoteText(Sender: TObject; const AText: string);
    procedure NoteUnhandled(Sender: TObject);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Deepgram_Request_Matches;
    [Test] procedure AssemblyAI_Request_Matches;
    [Test] procedure RevAI_Request_Matches;
    [Test] procedure Deepgram_Text_Grows_And_Is_Completed;
    [Test] procedure Deepgram_Partial_That_Was_Nothing_Is_Cleared;
    [Test] procedure AssemblyAI_Text_Grows_And_Is_Completed;
    [Test] procedure RevAI_Text_Grows_And_Is_Completed;
    [Test] procedure Results_Arrive_Without_More_Sound;
    [Test] procedure Pauses_Do_Not_End_The_Connection;
    [Test] procedure Stop_Waits_For_The_Last_Text;
    [Test] procedure Unfinished_Text_Is_Not_Lost;
    [Test] procedure Sound_Before_The_Connection_Is_Sent;
    [Test] procedure Muted_Sends_Silence;
    [Test] procedure Busy_Until_Stopped;
    [Test] procedure Can_Start_Again_From_OnStopped;
    [Test] procedure Cannot_Start_Before_The_Last_Text;
    [Test] procedure Can_Stop_From_OnText;
    [Test] procedure Failing_Handler_Does_Not_Keep_It_Busy;
    [Test] procedure Refusal_Is_Reported_And_Stops;
    [Test] procedure Error_While_Listening_Stops;
    [Test] procedure Free_While_Listening_Is_Safe;
    [Test] procedure Free_Does_Not_Wait_For_A_Slow_Server;
    [Test] procedure Missing_Microphone_Is_Explained;
    [Test] procedure Incomplete_Settings_Are_Explained;
    [Test] procedure Lists_Need_No_Connection_To_The_Internet;
    [Test] procedure Form_File_Keeps_Settings_But_No_Key;
  end;

implementation

uses
  System.Diagnostics,
  System.NetEncoding,
  Intelligence.Types,
  Intelligence.Providers.Builtin;

const
  TEST_KEY = 'test-key';
  SECOND = 32000;
  DEEPGRAM_PART = '{"type":"Results","is_final":%s,"speech_final":%s,' +
    '"channel":{"alternatives":[{"transcript":"%s"}]}}';
  ASSEMBLY_TURN = '{"type":"Turn","turn_order":0,"end_of_turn":%s,"transcript":"%s"}';

{ TSpeechConnection }

const
  FRAME_CONTINUED = 0;
  FRAME_TEXT = 1;
  FRAME_SOUND = 2;
  FRAME_CLOSE = 8;

procedure TSpeechConnection.ConnectionDataAvailable(Sender: TObject; ErrCode: Word);
var
  LBuffer: TBytes;
  LSize: Integer;
begin
  if not WSClient then
  begin
    inherited; // still HTTP
    Exit;
  end;
  SetLength(LBuffer, 65536);
  LSize := Receive(@LBuffer[0], Length(LBuffer));
  if LSize <= 0 then
    Exit;
  FInput := FInput + Copy(LBuffer, 0, LSize);
  while TakeFrame do;
end;

// RFC 6455, section 5.2
function TSpeechConnection.TakeFrame: Boolean;
var
  LHeader, LSize, I: Integer;
  LKind: Byte;
  LData: TBytes;
  LLast: Boolean;
begin
  Result := False;
  if Length(FInput) < 6 then
    Exit;
  LHeader := 2;
  LSize := FInput[1] and $7F;
  if LSize = 126 then
  begin
    LSize := FInput[2] shl 8 or FInput[3];
    LHeader := 4;
  end
  else if LSize = 127 then
    raise Exception.Create('larger than ICS makes them');
  if Length(FInput) < LHeader + 4 + LSize then
    Exit;
  Result := True;
  LLast := FInput[0] and $80 <> 0;
  LKind := FInput[0] and $0F;
  LData := Copy(FInput, LHeader + 4, LSize);
  for I := 0 to High(LData) do
    LData[I] := LData[I] xor FInput[LHeader + I mod 4];
  Delete(FInput, 0, LHeader + 4 + LSize);

  if LKind = FRAME_CLOSE then
    CloseDelayed
  else if LKind in [FRAME_CONTINUED, FRAME_TEXT, FRAME_SOUND] then
  begin
    if LKind <> FRAME_CONTINUED then
    begin
      FMessageKind := LKind;
      FMessage := nil;
    end;
    FMessage := FMessage + LData;
    if LLast then
      OnMessage(FMessageKind, FMessage);
  end;
end;

{ TSpeechServer }

constructor TSpeechServer.Create;
begin
  inherited;
  Audio := TMemoryStream.Create;
  Texts := TStringList.Create;
  FServer := THttpAppSrv.Create(nil);
  FServer.Addr := '127.0.0.1';
  FServer.Port := '0';
  FServer.ClientClass := TSpeechConnection;
  FServer.OnClientConnect := ClientConnect;
  FServer.Start;
end;

destructor TSpeechServer.Destroy;
begin
  FServer.Stop;
  FServer.Free;
  Texts.Free;
  Audio.Free;
  inherited;
end;

function TSpeechServer.URL: string;
begin
  Result := 'ws://127.0.0.1:' + FServer.WSocketServer.GetXPort + '/listen?a=b';
end;

procedure TSpeechServer.ClientConnect(Sender, AClient: TObject; AError: Word);
begin
  FClient := AClient as THttpWSSrvConn;
  FClient.OnWSHandshake := Handshake;
  TSpeechConnection(FClient).OnMessage := MessageReceived;
end;

procedure TSpeechServer.Handshake(AClient: THttpWSSrvConn; var AOK: Boolean; var AWelcome: string);
begin
  Inc(Connections);
  Query := AClient.WSReqParams;
  Authorization := Trim(AClient.RequestHeader.Values['Authorization']);
  AOK := not Refuse;
  // Rev AI, which wants no sound before this
  if Query.Contains('access_token') then
    AWelcome := '{"type":"connected","id":"s1"}';
end;

procedure TSpeechServer.MessageReceived(AKind: Byte; const AData: TBytes);
begin
  if AKind = FRAME_SOUND then
    Audio.WriteBuffer(AData, Length(AData))
  else
  begin
    Texts.Add(TEncoding.UTF8.GetString(AData));
    if Texts[Texts.Count - 1].Contains('KeepAlive') then
      Exit;
    if LastWords <> '' then
      Say(LastWords);
    Close(wscrNormalClosure, '');
  end;
end;

procedure TSpeechServer.Pump;
begin
  FServer.ProcessMessages;
end;

procedure TSpeechServer.Say(const AMessage: string);
begin
  FClient.WSSendText(nil, AMessage);
end;

procedure TSpeechServer.Close(AReason: TWebSocketCloseReason; const AText: string);
begin
  FClient.WSClose(AReason, AText);
end;

{ TLiveSpeechToTextTests }

procedure TLiveSpeechToTextTests.Setup;
begin
  FServer := TSpeechServer.Create;
  FLog := TStringList.Create;
  FStartAgain := False;
  FStopOnText := False;
  FRaiseOnText := False;

  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Params.Values[LIVE_SPEECH_URL_PARAM] := FServer.URL;
  FConnection.OnResolveApiKey := GiveKey;

  FSpeech := TIntelligenceLiveSpeechToText.Create(nil);
  FSpeech.Connection := FConnection;
  FSpeech.UseMicrophone := False;
  FSpeech.OnStarted := NoteStarted;
  FSpeech.OnStopped := NoteStopped;
  FSpeech.OnError := NoteError;
  FSpeech.OnPartialText := NotePartial;
  FSpeech.OnText := NoteText;
end;

procedure TLiveSpeechToTextTests.TearDown;
begin
  FreeAndNil(FSpeech);
  FreeAndNil(FConnection);
  FreeAndNil(FLog);
  FreeAndNil(FServer);
end;

// Replaces a key that this PC may really have
procedure TLiveSpeechToTextTests.GiveKey(Sender: TObject; const AKeyName: string; var AKey: string);
begin
  AKey := TEST_KEY;
end;

procedure TLiveSpeechToTextTests.NoteStarted(Sender: TObject);
begin
  Assert.IsTrue(Sender = FSpeech, 'the sender is the component');
  FLog.Add('started');
end;

procedure TLiveSpeechToTextTests.NoteStopped(Sender: TObject);
begin
  Assert.IsTrue(Sender = FSpeech, 'the sender is the component');
  FLog.Add('stopped');
  if FStartAgain then
  begin
    FStartAgain := False;
    FSpeech.Start;
  end;
end;

procedure TLiveSpeechToTextTests.NoteError(Sender: TObject; AException: Exception);
begin
  Assert.IsTrue(Sender = FSpeech, 'the sender is the component');
  FLog.Add('error ' + AException.Message);
end;

procedure TLiveSpeechToTextTests.NotePartial(Sender: TObject; const AText: string);
begin
  Assert.IsTrue(Sender = FSpeech, 'the sender is the component');
  FLog.Add('(' + AText + ')');
end;

procedure TLiveSpeechToTextTests.NoteText(Sender: TObject; const AText: string);
begin
  Assert.IsTrue(Sender = FSpeech, 'the sender is the component');
  FLog.Add('[' + AText + ']');
  if FStopOnText then
    FSpeech.Stop;
  if FRaiseOnText then
    raise EProgrammerNotFound.Create('a fault in the program');
end;

procedure TLiveSpeechToTextTests.NoteUnhandled(Sender: TObject);
begin
  FLog.Add('unhandled ' + (ExceptObject as Exception).Message);
end;

function TLiveSpeechToTextTests.Log: string;
begin
  Result := string.Join('|', FLog.ToStringArray);
end;

procedure TLiveSpeechToTextTests.WaitFor(const ACondition: TFunc<Boolean>; const AWhat: string);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while not ACondition() do
  begin
    if LWatch.ElapsedMilliseconds > 6000 then
      Assert.Fail(Format('Waited in vain for %s. Received: %s. Log: %s', [AWhat, FServer.Texts.CommaText, Log]));
    FServer.Pump;
    CheckSynchronize(1);
  end;
end;

procedure TLiveSpeechToTextTests.WaitForLog(const ALine: string);
begin
  WaitFor(function: Boolean
    begin
      Result := FLog.IndexOf(ALine) >= 0;
    end, ALine);
end;

procedure TLiveSpeechToTextTests.Settle(AMilliseconds: Integer);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while LWatch.ElapsedMilliseconds < AMilliseconds do
  begin
    FServer.Pump;
    CheckSynchronize(1);
  end;
end;

procedure TLiveSpeechToTextTests.Start(const AProvider: string);
begin
  FConnection.Provider := AProvider;
  FSpeech.Start;
  WaitForLog('started');
  Settle(30); // Rev AI says that it is ready a little later
end;

procedure TLiveSpeechToTextTests.Stop;
begin
  FSpeech.Stop;
  WaitForLog('stopped');
end;

procedure TLiveSpeechToTextTests.SendSound(ABytes: Integer; AValue: Byte);
var
  LData: TBytes;
begin
  SetLength(LData, ABytes);
  FillChar(LData[0], ABytes, AValue);
  FSpeech.SendAudio(LData);
end;

{ --- What is sent --- }

procedure TLiveSpeechToTextTests.Deepgram_Request_Matches;
begin
  Start;
  Assert.AreEqual('Token ' + TEST_KEY, FServer.Authorization);
  Assert.AreEqual('a=b&model=nova-3', FServer.Query);
  SendSound(SECOND);
  Stop;
  Assert.AreEqual(SECOND, Integer(FServer.Audio.Size));
  Assert.AreEqual('{"type":"CloseStream"}', FServer.Texts[0]);

  FLog.Clear;
  FSpeech.Model := 'nova-2';
  FSpeech.Language := 'es';
  Start;
  Assert.AreEqual('a=b&model=nova-2&language=es', FServer.Query);
end;

procedure TLiveSpeechToTextTests.AssemblyAI_Request_Matches;
begin
  Start('AssemblyAI');
  Assert.AreEqual(TEST_KEY, FServer.Authorization);
  Assert.AreEqual('a=b', FServer.Query);
  SendSound(SECOND + 10); // what is left at the end would be too short to send
  Stop;
  Assert.AreEqual(SECOND + 640, Integer(FServer.Audio.Size));
  Assert.AreEqual('{"type":"Terminate"}', FServer.Texts[0]);

  FLog.Clear;
  FSpeech.Model := 'universal-3-6-pro';
  FSpeech.Language := 'es';
  Start('AssemblyAI');
  Assert.AreEqual('a=b&speech_model=universal-3-6-pro&language_codes=["es"]', TNetEncoding.URL.Decode(FServer.Query));
  Assert.DoesNotContain(FServer.Query, '"');
end;

procedure TLiveSpeechToTextTests.RevAI_Request_Matches;
const
  CONTENT = '&content_type=audio/x-raw;layout=interleaved;rate=16000;format=S16LE;channels=1';
begin
  Start('RevAI');
  Assert.AreEqual('a=b&access_token=' + TEST_KEY + CONTENT, FServer.Query);
  SendSound(SECOND);
  Stop;
  Assert.AreEqual(SECOND, Integer(FServer.Audio.Size));
  Assert.AreEqual('EOS', FServer.Texts[0]);

  FLog.Clear;
  FSpeech.Model := 'machine_v2';
  FSpeech.Language := 'zh'; // which Rev AI calls cmn
  Start('RevAI');
  Assert.AreEqual('a=b&access_token=' + TEST_KEY + '&transcriber=machine_v2&language=cmn' + CONTENT, FServer.Query);
end;

{ --- What comes back --- }

procedure TLiveSpeechToTextTests.Deepgram_Text_Grows_And_Is_Completed;
begin
  Start;
  FServer.Say(Format(DEEPGRAM_PART, ['false', 'false', 'turn the']));
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'false', 'turn the lights']));
  FServer.Say(Format(DEEPGRAM_PART, ['false', 'false', 'off']));
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'true', 'off please']));
  WaitForLog('[turn the lights off please]');
  Assert.AreEqual('started|(turn the)|(turn the lights)|(turn the lights off)|[turn the lights off please]', Log);
end;

procedure TLiveSpeechToTextTests.Deepgram_Partial_That_Was_Nothing_Is_Cleared;
begin
  Start;
  FServer.Say(Format(DEEPGRAM_PART, ['false', 'false', 'hm']));
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'true', '']));
  FServer.Say(Format(DEEPGRAM_PART, ['false', 'false', '']));
  WaitForLog('()');
  Settle;
  Assert.AreEqual('started|(hm)|()', Log);
end;

procedure TLiveSpeechToTextTests.AssemblyAI_Text_Grows_And_Is_Completed;
begin
  Start('AssemblyAI');
  FServer.Say('{"type":"Begin","id":"x","expires_at":1}');
  FServer.Say(Format(ASSEMBLY_TURN, ['false', 'My name']));
  FServer.Say(Format(ASSEMBLY_TURN, ['false', 'My name is']));
  FServer.Say(Format(ASSEMBLY_TURN, ['true', 'My name is Sonny.']));
  WaitForLog('[My name is Sonny.]');
  Assert.AreEqual('started|(My name)|(My name is)|[My name is Sonny.]', Log);
end;

procedure TLiveSpeechToTextTests.RevAI_Text_Grows_And_Is_Completed;
begin
  Start('RevAI');
  FServer.Say('{"type":"partial","elements":[{"type":"text","value":"hi"}]}');
  FServer.Say('{"type":"partial","elements":[{"type":"text","value":"hi"},{"type":"text","value":"there"}]}');
  FServer.Say('{"type":"final","elements":[{"type":"text","value":"Hi"},' +
    '{"type":"punct","value":" "},{"type":"text","value":"there"},{"type":"punct","value":"."}]}');
  WaitForLog('[Hi there.]');
  Assert.AreEqual('started|(hi)|(hi there)|[Hi there.]', Log);
end;

procedure TLiveSpeechToTextTests.Results_Arrive_Without_More_Sound;
begin
  Start;
  SendSound(SECOND);
  Settle;
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'true', 'hello']));
  WaitForLog('[hello]');
end;

// Deepgram ends a connection that is quiet for 12 seconds
procedure TLiveSpeechToTextTests.Pauses_Do_Not_End_The_Connection;
begin
  Start;
  WaitFor(function: Boolean
    begin
      Result := FServer.Texts.Count > 0;
    end, 'a sign of life');
  Assert.AreEqual('{"type":"KeepAlive"}', FServer.Texts[0]);
  Assert.AreEqual('started', Log);
end;

{ --- Starting and stopping --- }

procedure TLiveSpeechToTextTests.Stop_Waits_For_The_Last_Text;
begin
  FServer.LastWords := Format(DEEPGRAM_PART, ['true', 'true', 'good bye']);
  Start;
  SendSound(1000); // too little to be sent before the end
  FSpeech.Stop;
  Assert.IsTrue(FSpeech.State = lssStopping);
  WaitForLog('stopped');
  Assert.AreEqual('started|[good bye]|stopped', Log);
  Assert.AreEqual(1000, Integer(FServer.Audio.Size));
  Assert.IsTrue(FSpeech.State = lssStopped);
end;

procedure TLiveSpeechToTextTests.Unfinished_Text_Is_Not_Lost;
begin
  Start('AssemblyAI');
  FServer.Say(Format(ASSEMBLY_TURN, ['false', 'and another thing']));
  WaitForLog('(and another thing)');
  Stop;
  Assert.AreEqual('started|(and another thing)|[and another thing]|stopped', Log);
end;

procedure TLiveSpeechToTextTests.Sound_Before_The_Connection_Is_Sent;
var
  I: Integer;
begin
  FConnection.Provider := 'RevAI';
  FSpeech.Start;
  // More than a few pieces: the microphone must never have to wait
  for I := 1 to 50 do
    SendSound(3200);
  Assert.AreEqual('', Log, 'not connected yet');
  WaitForLog('started');
  Stop;
  Assert.AreEqual(50 * 3200, Integer(FServer.Audio.Size));
end;

procedure TLiveSpeechToTextTests.Muted_Sends_Silence;
var
  I: Integer;
begin
  Start;
  FSpeech.Muted := True;
  SendSound(SECOND);
  Stop;
  Assert.AreEqual(SECOND, Integer(FServer.Audio.Size));
  for I := 0 to SECOND - 1 do
    if PByte(FServer.Audio.Memory)[I] <> 0 then
      Assert.Fail('this was heard');
end;

procedure TLiveSpeechToTextTests.Busy_Until_Stopped;
begin
  Assert.IsFalse(FSpeech.Busy);
  Start;
  Assert.IsTrue(FSpeech.State = lssListening);
  Assert.IsTrue(FSpeech.Busy);
  FSpeech.Start; // changes nothing
  FSpeech.Stop;
  Assert.IsTrue(FSpeech.Busy);
  FSpeech.Stop; // nor does this
  WaitForLog('stopped');
  Assert.IsFalse(FSpeech.Busy);
  Settle;
  Assert.AreEqual('started|stopped', Log);
  Assert.AreEqual(1, FServer.Connections);
end;

procedure TLiveSpeechToTextTests.Can_Start_Again_From_OnStopped;
begin
  FStartAgain := True;
  Start;
  Stop;
  WaitFor(function: Boolean
    begin
      Result := Log = 'started|stopped|started';
    end, 'a second start');
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'true', 'again']));
  WaitForLog('[again]');
  Assert.IsTrue(FSpeech.Busy);
end;

procedure TLiveSpeechToTextTests.Cannot_Start_Before_The_Last_Text;
begin
  Start;
  FSpeech.Stop;
  Assert.WillRaise(
    procedure
    begin
      FSpeech.Start;
    end, EIntelligenceError);
  WaitForLog('stopped');
  FLog.Clear;
  Start;
end;

procedure TLiveSpeechToTextTests.Can_Stop_From_OnText;
begin
  FStopOnText := True;
  Start;
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'true', 'stop']));
  WaitForLog('stopped');
  Assert.AreEqual('started|[stop]|stopped', Log);
end;

procedure TLiveSpeechToTextTests.Failing_Handler_Does_Not_Keep_It_Busy;
var
  LBefore: procedure(Sender: TObject) of object;
begin
  Start('AssemblyAI');
  FServer.Say(Format(ASSEMBLY_TURN, ['false', 'oops']));
  WaitForLog('(oops)');
  FRaiseOnText := True;
  LBefore := ApplicationHandleException;
  ApplicationHandleException := NoteUnhandled;
  try
    Stop;
  finally
    ApplicationHandleException := LBefore;
  end;
  Assert.AreEqual('started|(oops)|[oops]|stopped|unhandled a fault in the program', Log);
  Assert.IsFalse(FSpeech.Busy);
  Assert.IsTrue(FSpeech.State = lssStopped);
end;

{ --- When it goes wrong --- }

procedure TLiveSpeechToTextTests.Refusal_Is_Reported_And_Stops;
begin
  FServer.Refuse := True;
  FConnection.Provider := 'Deepgram';
  FSpeech.Start;
  WaitForLog('stopped');
  Assert.AreEqual(2, FLog.Count, Log);
  Assert.StartsWith('error Deepgram refused the connection', FLog[0]);
  Assert.IsFalse(FSpeech.Busy);

  FServer.Refuse := False;
  FLog.Clear;
  Start; // can be tried again
end;

procedure TLiveSpeechToTextTests.Error_While_Listening_Stops;
begin
  Start('AssemblyAI');
  FServer.Say(Format(ASSEMBLY_TURN, ['false', 'I was saying']));
  FServer.Say('{"type":"Error","error_code":3005,"error":"Something broke"}');
  Settle(50); // ICS would send the close message first
  FServer.Close(wscrPolicyViolation, '');
  WaitForLog('stopped');
  Settle;
  Assert.AreEqual(5, FLog.Count, Log);
  Assert.Contains(FLog[2], 'Something broke');
  Assert.AreEqual('[I was saying]', FLog[3]);
end;

procedure TLiveSpeechToTextTests.Free_While_Listening_Is_Safe;
begin
  Start;
  SendSound(SECOND);
  FServer.Say(Format(DEEPGRAM_PART, ['true', 'true', 'hello']));
  FServer.Pump;
  FreeAndNil(FSpeech);
  Settle;
  Assert.AreEqual('started', Log);
end;

procedure TLiveSpeechToTextTests.Free_Does_Not_Wait_For_A_Slow_Server;
var
  LWatch: TStopwatch;
  I: Integer;
begin
  // It answers only while it is pumped
  FConnection.Provider := 'Deepgram';
  FSpeech.Start;
  for I := 1 to 30 do
    SendSound(3200);
  Sleep(100);
  LWatch := TStopwatch.StartNew;
  FreeAndNil(FSpeech);
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 1000, Format('%d ms', [LWatch.ElapsedMilliseconds]));
end;

procedure TLiveSpeechToTextTests.Missing_Microphone_Is_Explained;
begin
  FConnection.Provider := 'Deepgram';
  FSpeech.UseMicrophone := True;
  FSpeech.Microphone := 'No such microphone';
  try
    FSpeech.Start;
    Assert.Fail('it started');
  except
    on E: EIntelligenceError do
      Assert.AreEqual('The microphone could not be used: there is no "No such microphone"', E.Message);
  end;
  Assert.IsFalse(FSpeech.Busy);
  FSpeech.UseMicrophone := False;
  Start;
  Assert.AreEqual(1, FServer.Connections);
end;

procedure TLiveSpeechToTextTests.Incomplete_Settings_Are_Explained;

  procedure CheckRefused(const AReason: string);
  begin
    try
      FSpeech.Start;
    except
      on E: EIntelligenceError do
      begin
        Assert.Contains(E.Message, AReason);
        Exit;
      end;
    end;
    Assert.Fail('it started, in spite of: ' + AReason);
  end;

begin
  FConnection.Provider := 'OpenAI';
  Assert.IsFalse(FSpeech.SupportsLiveSpeech);
  CheckRefused('Providers that do: AssemblyAI, Deepgram, RevAI');
  FSpeech.Connection := nil;
  Assert.IsFalse(FSpeech.SupportsLiveSpeech);
  CheckRefused('Connection is not assigned');
  Assert.IsFalse(FSpeech.Busy);
end;

procedure TLiveSpeechToTextTests.Lists_Need_No_Connection_To_The_Internet;
var
  LList: TStringList;
  LProvider: string;
begin
  LList := TStringList.Create;
  try
    TIntelligenceLiveSpeechToText.GetProviderNames(LList);
    Assert.AreEqual('AssemblyAI,Deepgram,RevAI', LList.CommaText);
    for LProvider in LList.ToStringArray do
    begin
      FConnection.Provider := LProvider;
      Assert.IsTrue(FSpeech.SupportsLiveSpeech);
      Assert.IsTrue(icLiveSpeechToText in FConnection.Capabilities, LProvider);
      FSpeech.GetModels(LList);
      Assert.IsTrue(LList.Count > 0, LProvider);
    end;
  finally
    LList.Free;
  end;
end;

procedure TLiveSpeechToTextTests.Form_File_Keeps_Settings_But_No_Key;
var
  LBinary: TMemoryStream;
  LText: TStringStream;
  LCopy: TIntelligenceLiveSpeechToText;
begin
  FSpeech.Model := 'nova-2';
  FSpeech.Language := 'fr';
  FSpeech.Microphone := 'Headset';
  Start; // so that a key has been used
  LCopy := TIntelligenceLiveSpeechToText.Create(nil);
  LBinary := TMemoryStream.Create;
  LText := TStringStream.Create;
  try
    LBinary.WriteComponent(FSpeech);
    LBinary.Position := 0;
    ObjectBinaryToText(LBinary, LText);
    Assert.DoesNotContain(LText.DataString, TEST_KEY);
    LBinary.Position := 0;
    LBinary.ReadComponent(LCopy);
    Assert.AreEqual('nova-2', LCopy.Model);
    Assert.AreEqual('fr', LCopy.Language);
    Assert.AreEqual('Headset', LCopy.Microphone);
    Assert.IsFalse(LCopy.UseMicrophone);
  finally
    LText.Free;
    LBinary.Free;
    LCopy.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TLiveSpeechToTextTests);

end.
