unit Test.Intelligence.VoiceChat;

// TIntelligenceVoiceChat against the same stand-in server as Test.VoiceChat:
// no real key, microphone or speaker is used.

interface

uses
  System.SysUtils,
  System.Classes,
  DUnitX.TestFramework,
  Test.VoiceChat,
  Test.MCP.Client,
  MCP.Client,
  Intelligence.MCP,
  Intelligence.Connection,
  Intelligence.VoiceChat,
  uAudioStream,
  uVoiceChat;

type
  [TestFixture]
  TIntelligenceVoiceChatTests = class
  private
    FServer: TVoiceServer;
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceVoiceChat;
    FOutput: TFakeOutput;
    FOutputRef: IAudioStreamOutput;
    FLog: TStringList; // the events, in order
    FStartAgain: Boolean;
    FStopOnTranscript: Boolean;
    FUnhandled: string;
    FTools: TIntelligenceMCPServer;
    FToolService: TToolService;
    FTransport: TScriptTransport;
    FAllow: Boolean;
    procedure StartWithTools;
    procedure Approve(Sender: TObject; const ATool: TMCPTool; const AArguments: string; var AAllow: Boolean);
    procedure WaitFor(const ACondition: TFunc<Boolean>; const AWhat: string);
    procedure WaitForLog(const ALine: string);
    procedure Start;
    procedure Settle;
    procedure GiveKey(Sender: TObject; const AKeyName: string; var AKey: string);
    procedure NoteStarted(Sender: TObject);
    procedure NoteStopped(Sender: TObject);
    procedure NoteError(Sender: TObject; AException: Exception);
    procedure NoteTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker; const AId, AText: string; AFinal: Boolean);
    procedure NoteAudio(Sender: TObject; const AData: TBytes);
    procedure NoteFunction(Sender: TObject; const AName, AArguments, AResult: string);
    procedure NoteBusy(Sender: TObject);
    procedure NoteUnhandled(Sender: TObject);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Settings_Reach_The_Provider;
    [Test] procedure Empty_Settings_Use_The_Defaults;
    [Test] procedure Provider_Decides_The_Protocol;
    [Test] procedure Azure_Settings_Come_From_The_Connection;
    [Test] procedure Functions_Survive_A_Change_Of_Provider;
    [Test] procedure MCP_Tools_Run_In_The_Background;
    [Test] procedure MCP_Tools_Need_Approval;
    [Test] procedure Stop_Does_Not_Wait_For_An_MCP_Tool;
    [Test] procedure Closing_The_MCP_Server_Answers_The_Model;
    [Test] procedure Events_Come_From_The_Component;
    [Test] procedure Output_Replaces_The_Speakers;
    [Test] procedure Busy_While_The_Conversation_Lasts;
    [Test] procedure Starting_Twice_Changes_Nothing;
    [Test] procedure Can_Start_Again_From_OnStopped;
    [Test] procedure Can_Stop_From_An_Event;
    [Test] procedure Free_While_Talking_Is_Safe;
    [Test] procedure Refusal_Is_Reported_And_Stops;
    [Test] procedure Error_Without_Handler_Is_Raised_Afterwards;
    [Test] procedure Missing_Microphone_Still_Allows_Typing;
    [Test] procedure Muted_Sends_No_Sound;
    [Test] procedure Incomplete_Settings_Are_Explained;
    [Test] procedure Lists_Need_No_Connection_To_The_Internet;
    [Test] procedure Form_File_Keeps_Settings_But_No_Key;
  end;

implementation

uses
  System.JSON,
  System.Diagnostics,
  System.NetEncoding,
  OverbyteIcsWebSocketCli,
  Intelligence.Types,
  Intelligence.Providers.Builtin;

const
  TEST_KEY = 'test-key';
  NO_PARAMETERS = '{"type":"object","properties":{}}';

procedure TIntelligenceVoiceChatTests.Setup;
begin
  FServer := TVoiceServer.Create;
  FLog := TStringList.Create;
  FOutput := TFakeOutput.Create;
  FOutputRef := FOutput;
  FStartAgain := False;
  FStopOnTranscript := False;

  FConnection := TIntelligenceConnection.Create(nil);
  FConnection.Provider := 'OpenAI';
  FConnection.Params.Values[VOICE_URL_PARAM] := FServer.URL;
  FConnection.OnResolveApiKey := GiveKey;

  FChat := TIntelligenceVoiceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.UseMicrophone := False;
  FChat.Output := FOutputRef;
  FChat.OnStarted := NoteStarted;
  FChat.OnStopped := NoteStopped;
  FChat.OnError := NoteError;
  FChat.OnTranscript := NoteTranscript;
end;

procedure TIntelligenceVoiceChatTests.TearDown;
begin
  FreeAndNil(FChat);
  FreeAndNil(FTools);
  FreeAndNil(FConnection);
  FOutputRef := nil;
  FreeAndNil(FLog);
  FreeAndNil(FServer);
  CheckSynchronize; // what was still on its way must do no harm
  FreeAndNil(FToolService);
end;

// Replaces a key that this PC may really have
procedure TIntelligenceVoiceChatTests.GiveKey(Sender: TObject; const AKeyName: string; var AKey: string);
begin
  AKey := TEST_KEY;
end;

procedure TIntelligenceVoiceChatTests.NoteStarted(Sender: TObject);
begin
  Assert.IsTrue(Sender = FChat, 'the sender is the component');
  FLog.Add('started');
end;

procedure TIntelligenceVoiceChatTests.NoteStopped(Sender: TObject);
begin
  Assert.IsTrue(Sender = FChat, 'the sender is the component');
  FLog.Add('stopped');
  if FStartAgain then
  begin
    FStartAgain := False;
    FChat.Start;
  end;
end;

procedure TIntelligenceVoiceChatTests.NoteError(Sender: TObject; AException: Exception);
begin
  Assert.IsTrue(Sender = FChat, 'the sender is the component');
  FLog.Add('error ' + AException.Message);
end;

procedure TIntelligenceVoiceChatTests.NoteTranscript(Sender: TObject; ASpeaker: TVoiceSpeaker;
  const AId, AText: string; AFinal: Boolean);
begin
  Assert.IsTrue(Sender = FChat, 'the sender is the component');
  FLog.Add('said ' + AText);
  if FStopOnTranscript then
    FChat.Stop;
end;

procedure TIntelligenceVoiceChatTests.NoteAudio(Sender: TObject; const AData: TBytes);
begin
  Assert.IsTrue(Sender = FChat, 'the sender is the component');
  FLog.Add(Format('audio %d', [Length(AData)]));
end;

procedure TIntelligenceVoiceChatTests.NoteFunction(Sender: TObject; const AName, AArguments, AResult: string);
begin
  Assert.IsTrue(Sender = FChat, 'the sender is the component');
  FLog.Add(Format('called %s: %s', [AName, AResult]));
end;

procedure TIntelligenceVoiceChatTests.NoteBusy(Sender: TObject);
begin
  FLog.Add('busy ' + BoolToStr(FChat.Busy, True));
end;

procedure TIntelligenceVoiceChatTests.NoteUnhandled(Sender: TObject);
begin
  FUnhandled := (ExceptObject as EIntelligenceError).Message;
end;

procedure TIntelligenceVoiceChatTests.WaitFor(const ACondition: TFunc<Boolean>; const AWhat: string);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while not ACondition() do
  begin
    if LWatch.ElapsedMilliseconds > 5000 then
      Assert.Fail(Format('Waited in vain for %s. Sent: %s. Log: %s', [AWhat, FServer.Types, FLog.CommaText]));
    FServer.Pump;
    CheckSynchronize(1);
  end;
end;

procedure TIntelligenceVoiceChatTests.WaitForLog(const ALine: string);
begin
  WaitFor(function: Boolean
    begin
      Result := FLog.IndexOf(ALine) >= 0;
    end, ALine);
end;

procedure TIntelligenceVoiceChatTests.Settle;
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

procedure TIntelligenceVoiceChatTests.Start;
begin
  FChat.Start;
  WaitForLog('started');
end;

procedure TIntelligenceVoiceChatTests.Settings_Reach_The_Provider;
var
  LSession: TJSONObject;
begin
  FChat.Model := 'my-model';
  FChat.Voice := 'cedar';
  FChat.Instructions.Text := 'Be brief.';
  FChat.RegisterFunction('current_time', 'Gives the time', NO_PARAMETERS,
    function(const AArguments: TJSONObject): string
    begin
      Result := 'noon';
    end);
  Start;
  Assert.AreEqual('Bearer ' + TEST_KEY, FServer.Authorization);
  Assert.AreEqual('model=my-model', FServer.Query);
  LSession := FServer.Message('session.update').GetValue<TJSONObject>('session');
  Assert.AreEqual('Be brief.', LSession.GetValue<string>('instructions'));
  Assert.AreEqual('cedar', LSession.GetValue<string>('audio.output.voice'));
  Assert.AreEqual('current_time', LSession.GetValue<string>('tools[0].name'));
end;

procedure TIntelligenceVoiceChatTests.Empty_Settings_Use_The_Defaults;
begin
  Start;
  Assert.AreEqual('model=gpt-realtime-2.1', FServer.Query);
  Assert.AreEqual('marin', FServer.Message('session.update').GetValue<string>('session.audio.output.voice'));
  Assert.AreEqual(24000, FChat.SampleRate);
end;

procedure TIntelligenceVoiceChatTests.Provider_Decides_The_Protocol;
begin
  FConnection.Provider := 'gemini'; // names are not case-sensitive
  Start;
  Assert.AreEqual(TEST_KEY, FServer.GoogleKey);
  Assert.AreEqual(1, FServer.CountOf('setup'));
end;

procedure TIntelligenceVoiceChatTests.Azure_Settings_Come_From_The_Connection;
begin
  FConnection.Provider := 'Azure';
  FConnection.Params.Values['Endpoint'] := 'https://my-resource.openai.azure.com';
  FConnection.Params.Values['TranscriptionDeployment'] := 'my-transcriber';
  Start; // VoiceURL goes before the endpoint
  Assert.AreEqual(TEST_KEY, FServer.AzureKey);
  Assert.AreEqual('my-transcriber',
    FServer.Message('session.update').GetValue<string>('session.audio.input.transcription.model'));
end;

procedure TIntelligenceVoiceChatTests.Functions_Survive_A_Change_Of_Provider;
begin
  FChat.OnFunctionCall := NoteFunction;
  FChat.RegisterFunction('current_time', 'Gives the time', NO_PARAMETERS,
    function(const AArguments: TJSONObject): string
    begin
      Result := 'noon';
    end);
  Start;
  FChat.Stop;
  FLog.Clear;

  FConnection.Provider := 'Gemini';
  Start;
  FServer.SayBinary('{"toolCall":{"functionCalls":[{"id":"c1","name":"current_time","args":{}}]}}');
  WaitForLog('called current_time: noon');
end;

procedure TIntelligenceVoiceChatTests.Approve(Sender: TObject; const ATool: TMCPTool; const AArguments: string;
  var AAllow: Boolean);
begin
  Assert.AreEqual(MainThreadID, TThread.CurrentThread.ThreadID);
  FLog.Add('asked ' + ATool.Name);
  AAllow := FAllow;
end;

// The server does not answer a call of 'ping' by itself. The model calls it.
procedure TIntelligenceVoiceChatTests.StartWithTools;
begin
  FToolService := TToolService.Create;
  FTools := TIntelligenceMCPServer.Create(nil);
  FTools.OnApproveCall := Approve;
  FTools.OnCreateTransport :=
    function: TMCPTransport
    begin
      FTransport := TScriptTransport.Create(
        function(const AMethod: string; AMessage: TJSONObject; const AId: string): string
        begin
          if AMethod = 'tools/call' then
            Exit('');
          Result := FToolService.Process(AMessage.ToJSON);
        end);
      Result := FTransport;
    end;
  FTools.Open;
  FChat.OnFunctionCall := NoteFunction;
  FChat.RegisterFunctions(FTools);
  Start;
  FServer.Say('{"type":"response.done","response":{"id":"r1","status":"completed","output":[' +
    '{"type":"function_call","call_id":"c1","name":"ping","arguments":"{}"}]}}');
  WaitForLog('asked ping');
  if FAllow then
    WaitFor(function: Boolean
      begin
        Result := FTransport.Log.Contains('tools/call');
      end, 'the call');
end;

procedure TIntelligenceVoiceChatTests.MCP_Tools_Run_In_The_Background;
var
  LId: Integer;
begin
  FAllow := True;
  StartWithTools;
  Settle; // gets here while the tool is at work
  Assert.AreEqual(0, FServer.CountOf('conversation.item.create'));
  for LId := 1 to 9 do // whichever it is; the others are ignored
    FTransport.Say(Format('{"jsonrpc":"2.0","id":%d,"result":{"resultType":"complete","content":[{"type":"text","text":"pong"}]}}', [LId]));
  WaitForLog('called ping: pong');
  WaitFor(function: Boolean
    begin
      Result := FServer.CountOf('response.create') = 1;
    end, 'the answer');
  Assert.AreEqual('pong', FServer.Message('conversation.item.create').GetValue<string>('item.output'));
end;

procedure TIntelligenceVoiceChatTests.MCP_Tools_Need_Approval;
begin
  FAllow := False;
  StartWithTools;
  WaitForLog('called ping: Error: the user did not allow this call');
  Assert.DoesNotContain(FTransport.Log, 'tools/call');
end;

procedure TIntelligenceVoiceChatTests.Stop_Does_Not_Wait_For_An_MCP_Tool;
var
  LWatch: TStopwatch;
begin
  FAllow := True;
  StartWithTools;
  LWatch := TStopwatch.StartNew;
  FChat.Stop;
  Assert.IsTrue(LWatch.ElapsedMilliseconds < 2000, 'took ' + LWatch.ElapsedMilliseconds.ToString + ' ms');
  Settle;
  Assert.AreEqual('started,"asked ping",stopped', FLog.CommaText);
  Assert.IsTrue(FTools.Active, 'the server is still there for the next one');
end;

procedure TIntelligenceVoiceChatTests.Closing_The_MCP_Server_Answers_The_Model;
begin
  FAllow := True;
  StartWithTools;
  FreeAndNil(FTools);
  WaitFor(function: Boolean
    begin
      Result := FServer.CountOf('response.create') = 1;
    end, 'the answer');
  Assert.StartsWith('Error: ', FServer.Message('conversation.item.create').GetValue<string>('item.output'));
end;

procedure TIntelligenceVoiceChatTests.Events_Come_From_The_Component;
begin
  FChat.OnAudio := NoteAudio;
  Start;
  FServer.Say('{"type":"response.created","response":{"id":"r1","status":"in_progress"}}');
  FServer.Say('{"type":"response.output_audio_transcript.delta","response_id":"r1","item_id":"i1","delta":"Hello"}');
  FServer.Say('{"type":"response.output_audio.delta","response_id":"r1","item_id":"i1","content_index":0,"delta":"AAAAAA=="}');
  WaitForLog('audio 4');
  FChat.Stop;
  Assert.AreEqual('started,"said Hello","audio 4",stopped', FLog.CommaText);
end;

procedure TIntelligenceVoiceChatTests.Output_Replaces_The_Speakers;
begin
  FChat.OnAudio := NoteAudio;
  Start;
  Assert.IsTrue(FOutput.IsOpen);
  FServer.Say('{"type":"response.output_audio.delta","response_id":"r1","item_id":"i1","content_index":0,"delta":"AAAAAA=="}');
  WaitForLog('audio 4');
  Assert.AreEqual(4, FOutput.Given);
  FChat.Stop;
  Assert.IsFalse(FOutput.IsOpen);
end;

procedure TIntelligenceVoiceChatTests.Busy_While_The_Conversation_Lasts;
begin
  FChat.OnBusyChanged := NoteBusy;
  Assert.IsFalse(FChat.Busy);
  Start;
  Assert.IsTrue(FChat.State = vcsConnected);
  FChat.Stop;
  Assert.IsTrue(FChat.State = vcsDisconnected);
  Assert.AreEqual('"busy True",started,"busy False",stopped', FLog.CommaText);
end;

procedure TIntelligenceVoiceChatTests.Starting_Twice_Changes_Nothing;
begin
  FChat.Start;
  FChat.Start;
  WaitForLog('started');
  FChat.Start;
  Settle;
  Assert.AreEqual(1, FServer.CountOf('session.update'));
  FChat.Stop;
  FChat.Stop;
  Assert.AreEqual('started,stopped', FLog.CommaText);
  Assert.IsFalse(FChat.Busy);
end;

procedure TIntelligenceVoiceChatTests.Can_Start_Again_From_OnStopped;
begin
  FStartAgain := True;
  Start;
  FChat.Stop;
  WaitFor(function: Boolean
    begin
      Result := FLog.Count = 3;
    end, 'the second conversation');
  Assert.AreEqual('started,stopped,started', FLog.CommaText);
  Assert.IsTrue(FChat.Busy);

  // Also when it was the provider that ended it
  FLog.Clear;
  FStartAgain := True;
  FServer.Say('{"type":"response.created","response":{"id":"r1"}}');
  FServer.Close(wscrNormalClosure, '');
  WaitFor(function: Boolean
    begin
      Result := FLog.IndexOf('started') > FLog.IndexOf('stopped');
    end, 'the third conversation');
  Assert.AreEqual(3, FServer.CountOf('session.update'));
end;

procedure TIntelligenceVoiceChatTests.Can_Stop_From_An_Event;
begin
  FStopOnTranscript := True;
  Start;
  FServer.Say('{"type":"response.output_audio_transcript.delta","response_id":"r1","item_id":"i1","delta":"Hello"}');
  FServer.Say('{"type":"response.output_audio_transcript.delta","response_id":"r1","item_id":"i1","delta":" there"}');
  WaitForLog('stopped');
  Settle;
  Assert.AreEqual('started,"said Hello",stopped', FLog.CommaText);
end;

procedure TIntelligenceVoiceChatTests.Free_While_Talking_Is_Safe;
begin
  Start;
  FServer.Say('{"type":"response.output_audio_transcript.delta","response_id":"r1","item_id":"i1","delta":"Hello"}');
  FServer.Pump;
  FreeAndNil(FChat);
  Settle;
  Assert.AreEqual('started', FLog.CommaText);
end;

procedure TIntelligenceVoiceChatTests.Refusal_Is_Reported_And_Stops;
begin
  FServer.Refuse := True;
  FChat.Start;
  WaitForLog('stopped');
  Assert.AreEqual(2, FLog.Count);
  Assert.StartsWith('error OpenAI refused the connection', FLog[0]);
  Assert.IsFalse(FChat.Busy);
end;

procedure TIntelligenceVoiceChatTests.Error_Without_Handler_Is_Raised_Afterwards;
var
  LBefore: procedure(Sender: TObject) of object;
begin
  FServer.Refuse := True;
  FChat.OnError := nil;
  FUnhandled := '';
  // Where a program shows its error box
  LBefore := ApplicationHandleException;
  ApplicationHandleException := NoteUnhandled;
  try
    FChat.Start;
    WaitFor(function: Boolean
      begin
        Result := FUnhandled <> '';
      end, 'an exception');
  finally
    ApplicationHandleException := LBefore;
  end;
  Assert.StartsWith('OpenAI refused the connection', FUnhandled);
  Assert.AreEqual('stopped', FLog.CommaText, 'it was finished first');
end;

procedure TIntelligenceVoiceChatTests.Missing_Microphone_Still_Allows_Typing;
begin
  FChat.UseMicrophone := True;
  FChat.Microphone := 'No such microphone';
  Start;
  Assert.AreEqual(2, FLog.Count);
  Assert.AreEqual('error The microphone could not be used: there is no "No such microphone"', FLog[0]);
  FChat.SendText('Hello');
  WaitFor(function: Boolean
    begin
      Result := FServer.CountOf('conversation.item.create') = 1;
    end, 'the message');
end;

procedure TIntelligenceVoiceChatTests.Muted_Sends_No_Sound;
begin
  Start;
  FChat.Muted := True;
  FChat.SendAudio([1, 2, 3, 4]);
  Settle;
  Assert.AreEqual(0, FServer.CountOf('input_audio_buffer.append'));
  FChat.Muted := False;
  FChat.SendAudio([1, 2, 3, 4]);
  WaitFor(function: Boolean
    begin
      Result := FServer.CountOf('input_audio_buffer.append') = 1;
    end, 'the sound');
end;

procedure TIntelligenceVoiceChatTests.Incomplete_Settings_Are_Explained;

  procedure CheckRefused(const AExpected: string);
  begin
    try
      FChat.Start;
    except
      on E: EIntelligenceError do
      begin
        Assert.Contains(E.Message, AExpected);
        Assert.IsFalse(FChat.Busy);
        Exit;
      end;
    end;
    Assert.Fail('Nothing was raised: ' + AExpected);
  end;

begin
  FConnection.Provider := 'Anthropic';
  CheckRefused('Providers with voice chat: Azure, Gemini, OpenAI, XAI');
  Assert.IsFalse(FChat.SupportsVoiceChat);

  FConnection.Provider := 'OpenAI';
  FConnection.OnResolveApiKey := nil;
  FConnection.ApiKeyName := '__intelligence_test_missing_key__';
  CheckRefused('is not configured');

  FConnection.OnResolveApiKey := GiveKey;
  FChat.RegisterFunction('broken', '', '[]',
    function(const AArguments: TJSONObject): string
    begin
      Result := '';
    end);
  CheckRefused('Invalid schema JSON for function "broken"');

  FChat.Connection := nil;
  CheckRefused('Connection is not assigned');
end;

procedure TIntelligenceVoiceChatTests.Lists_Need_No_Connection_To_The_Internet;
var
  LList: TStringList;
begin
  LList := TStringList.Create;
  try
    TIntelligenceVoiceChat.GetProviderNames(LList);
    Assert.AreEqual('Azure,Gemini,OpenAI,XAI', LList.CommaText);
    FConnection.Provider := 'XAI';
    FChat.GetModels(LList);
    Assert.AreEqual('grok-voice-latest', LList[0]);
    FChat.GetVoices(LList);
    Assert.AreEqual('eve', LList[0]);
  finally
    LList.Free;
  end;
end;

procedure TIntelligenceVoiceChatTests.Form_File_Keeps_Settings_But_No_Key;
var
  LBinary: TMemoryStream;
  LText: TStringStream;
  LCopy: TIntelligenceVoiceChat;
begin
  FChat.Voice := 'cedar';
  FChat.Microphone := 'Headset';
  FChat.Instructions.Text := 'Be brief.';
  Start; // so that a key has been used
  LCopy := TIntelligenceVoiceChat.Create(nil);
  LBinary := TMemoryStream.Create;
  LText := TStringStream.Create;
  try
    LBinary.WriteComponent(FChat);
    LBinary.Position := 0;
    ObjectBinaryToText(LBinary, LText);
    Assert.DoesNotContain(LText.DataString, TEST_KEY);
    LBinary.Position := 0;
    LBinary.ReadComponent(LCopy);
    Assert.AreEqual('cedar', LCopy.Voice);
    Assert.AreEqual('Headset', LCopy.Microphone);
    Assert.AreEqual('Be brief.', Trim(LCopy.Instructions.Text));
    Assert.IsFalse(LCopy.UseMicrophone);
    Assert.IsTrue(LCopy.UseSpeakers);
  finally
    LText.Free;
    LBinary.Free;
    LCopy.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TIntelligenceVoiceChatTests);

end.
