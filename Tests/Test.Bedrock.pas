unit Test.Bedrock;

// Amazon Bedrock, checked against its documentation as of 2027-01-02. A server
// in this program plays the service: no network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  DUnitX.TestFramework,
  Test.LocalServer,
  uLLM,
  uLLM.Bedrock;

type
  [TestFixture]
  TBedrockTests = class
  private
    FServer: TLocalServer;
    FLLM: TBedrock;
    FMessages: TObjectList<TChatMessage>;
    FSettings: TChatSettings;
    FReplies: TArray<string>;
    FChunks: string;
    FStatus: Integer;
    FErrorType: string;
    procedure Say(const ARole, AText: string);
    function Attach: TChatVisionMessage;
    function Stream(const AEvents: TArray<string>): TChatResponse;
    procedure AddPing(const AAnswer: string = 'pong');
    // The part of request AIndex, as JSON
    function Sent(const APath: string; AIndex: Integer = 0): string;
    procedure CheckFails(const AWork: TProc; const AMessage: string; AStatus: Integer = 0; const AType: string = '');
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Request_And_Reply;
    [Test] procedure Region_Is_In_The_Address;
    [Test] procedure Model_In_The_Path;
    [Test] procedure Roles_Take_Turns_And_Empty_Text_Is_Left_Out;
    [Test] procedure Pictures_And_Documents;
    [Test] procedure What_Cannot_Be_Attached;
    [Test] procedure Settings_Have_Their_Places;
    [Test] procedure Structured_Output;
    [Test] procedure Tools_Get_The_Turn_Back_As_It_Was;
    [Test] procedure Streamed_Tools_Get_The_Same_Turn;
    [Test] procedure Text_Is_Streamed;
    [Test] procedure Stream_In_Small_Pieces;
    [Test] procedure Stream_Examples_Of_AWS;
    [Test] procedure Trouble_In_The_Stream;
    [Test] procedure Damaged_Streams_Are_Noticed;
    [Test] procedure Errors_Say_What_Is_Wrong;
    [Test] procedure Daily_Limit_Is_Not_Retried;
    [Test] procedure Models_And_Profiles_Are_Listed;
    [Test] procedure Component_Uses_The_Region;
  end;

implementation

uses
  System.NetEncoding,
  PasDantic.Attributes,
  Intelligence.Types,
  Intelligence.Connection,
  Intelligence.Providers.Builtin;

type
  TGrade = class
  public
    [Range(1, 5)]
    Points: Integer;
    Note: string;
  end;

  TKeys = class
    class procedure Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
  end;

const
  USAGE = '"usage":{"inputTokens":50,"outputTokens":30,"totalTokens":130,"cacheReadInputTokens":40,"cacheWriteInputTokens":10}';
  HELLO = '{"output":{"message":{"role":"assistant","content":[{"text":"hel"},{"text":"lo"}]}},' +
    '"stopReason":"end_turn",' + USAGE + ',"metrics":{"latencyMs":5}}';
  THOUGHTS = '{"reasoningContent":{"reasoningText":{"text":"hmm","signature":"sig"}}},' +
    '{"reasoningContent":{"redactedContent":"AAEC"}}';
  CALLS = '{"toolUse":{"toolUseId":"c1","name":"ping","input":{"a":1}}},{"toolUse":{"toolUseId":"c2","name":"ping","input":{}}}';
  CALL = '{"output":{"message":{"role":"assistant","content":[' + THOUGHTS + ',{"text":""},' + CALLS + ']}},' +
    '"stopReason":"tool_use",' + USAGE + '}';
  // After the calls: what has to be sent
  TURN = '[' + THOUGHTS + ',' + CALLS + ']';
  RESULTS = '[{"toolResult":{"toolUseId":"c1","content":[{"text":"pong"}]}},{"toolResult":{"toolUseId":"c2","content":[{"text":"pong"}]}}]';
  STOP = 'messageStop {"stopReason":"end_turn"}';
  COUNTS = 'metadata {' + USAGE + ',"metrics":{"latencyMs":5}}';

class procedure TKeys.Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := AKeyName + '-value';
end;

procedure TBedrockTests.Setup;
begin
  FSettings := Default(TChatSettings);
  FSettings.temperature := TEMPERATURE_NOT_SET;
  FReplies := [HELLO];
  FStatus := 200;
  FErrorType := '';
  FChunks := '';
  FMessages := TObjectList<TChatMessage>.Create;
  FServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := FStatus;
      FServer.ReplyHeaders.Values['x-amzn-RequestId'] := 'r-1';
      if FErrorType <> '' then
        FServer.ReplyHeaders.Values['x-amzn-ErrorType'] := FErrorType;
      FServer.ReplyHeaders.Values['retry-after-ms'] := '1';
      Result := FReplies[0];
      if Length(FReplies) > 1 then
        Delete(FReplies, 0, 1);
    end);
  FLLM := TBedrock.Create('the-key');
  FLLM.BaseURL := FServer.URL;
  FLLM.ControlURL := FServer.URL;
end;

procedure TBedrockTests.TearDown;
begin
  FreeAndNil(FLLM);
  FreeAndNil(FServer);
  FreeAndNil(FMessages);
end;

procedure TBedrockTests.Say(const ARole, AText: string);
var
  LMessage: TChatMessage;
begin
  LMessage := TChatMessage.Create;
  LMessage.Role := ARole;
  LMessage.Content := AText;
  FMessages.Add(LMessage);
end;

function TBedrockTests.Attach: TChatVisionMessage;
begin
  Result := FLLM.CreateChatVisionMessage;
  FMessages.Add(Result);
  Result.Role := 'user';
end;

function TBedrockTests.Stream(const AEvents: TArray<string>): TChatResponse;
begin
  if AEvents <> nil then
    FReplies := [AwsStream(AEvents)];
  FChunks := '';
  Result := FLLM.ChatCompletionStream(FSettings, FMessages,
    procedure(const AChunk: string; ADone: Boolean)
    begin
      FChunks := FChunks + AChunk + '|';
      if ADone then
        FChunks := FChunks + 'done';
    end);
end;

procedure TBedrockTests.AddPing(const AAnswer: string);
begin
  FLLM.Functions.RegisterFunction('ping', 'Answers', TJSONObject.ParseJSONValue(
    '{"type":"object","properties":{"a":{"type":"integer"}}}') as TJSONObject,
    function(const AArgs: TJSONObject): string
    begin
      Result := AAnswer;
    end);
end;

function TBedrockTests.Sent(const APath: string; AIndex: Integer): string;
var
  LBody, LPart: TJSONValue;
begin
  LBody := TJSONObject.ParseJSONValue(FServer.Body(AIndex));
  try
    LPart := LBody.FindValue(APath);
    if Assigned(LPart) then
      Result := LPart.ToJSON.Replace('\/', '/')
    else
      Result := '';
  finally
    LBody.Free;
  end;
end;

procedure TBedrockTests.CheckFails(const AWork: TProc; const AMessage: string; AStatus: Integer; const AType: string);
begin
  try
    AWork();
  except
    on E: ELLMException do
    begin
      Assert.Contains(E.Message, AMessage);
      Assert.AreEqual(AStatus, E.StatusCode);
      Assert.AreEqual(AType, E.ErrorType);
      Exit;
    end;
  end;
  Assert.Fail('no error, but expected: ' + AMessage);
end;

procedure TBedrockTests.Request_And_Reply;
var
  LReply: TChatResponse;
begin
  Say('system', 'be brief');
  Say('user', 'Gr' + #$00FC + 'ezi');
  LReply := FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('hello', LReply.Content);
  Assert.AreEqual('end_turn', LReply.Finish_Reason);
  Assert.AreEqual(DEFAULT_MODEL_BEDROCK, LReply.Model);
  Assert.AreEqual('r-1', LReply.Log_Id);
  Assert.AreEqual(Int64(100), LReply.Usage.InputTokens);
  Assert.AreEqual(Int64(40), LReply.Usage.CachedTokens);
  Assert.AreEqual(Int64(10), LReply.Usage.CacheWriteTokens);
  Assert.AreEqual(Int64(30), LReply.Usage.OutputTokens);
  Assert.AreEqual(Int64(130), LReply.Usage.TotalTokens);

  Assert.AreEqual('POST /model/' + DEFAULT_MODEL_BEDROCK + '/converse', FServer.Request(0));
  Assert.AreEqual('Bearer the-key', FServer.Header(0, 'Authorization'));
  Assert.Contains(FServer.Header(0, 'Content-Type'), 'application/json');
  Assert.AreEqual('{"messages":[{"role":"user","content":[{"text":"Gr' + #$00FC + 'ezi"}]}],"inferenceConfig":{},' +
    '"system":[{"text":"be brief"}]}', FServer.Body(0).Replace('\u00FC', #$00FC));
  Assert.AreEqual('hello', FLLM.Completion('hi', 'amazon.nova-lite-v1:0'));
end;

procedure TBedrockTests.Region_Is_In_The_Address;
var
  LLLM: TBedrock;
  LBad: string;
begin
  LLLM := TBedrock.Create('k', ' AP-southeast-2 ');
  try
    Assert.AreEqual('https://bedrock-runtime.ap-southeast-2.amazonaws.com', LLLM.BaseURL);
    Assert.AreEqual('https://bedrock.ap-southeast-2.amazonaws.com', LLLM.ControlURL);
  finally
    LLLM.Free;
  end;
  LLLM := TBedrock.Create('k', '');
  try
    Assert.AreEqual('us-east-1', LLLM.Region);
  finally
    LLLM.Free;
  end;
  // The key would go to that server
  for LBad in ['evil.example/', 'us-east-1@evil.example', 'a.b', 'x#'] do
    CheckFails(procedure begin TBedrock.Create('k', LBad).Free end, 'is not an AWS region');
end;

procedure TBedrockTests.Model_In_The_Path;
const
  ARN = 'arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/abc';
var
  LLine: string;
  I: Integer;
begin
  Say('user', 'hi');
  FSettings.model := ARN;
  FLLM.ChatCompletion(FSettings, FMessages);
  Stream(['messageStart {"role":"assistant"}', STOP]);
  for I := 0 to 1 do
  begin
    // A / would end the name of the model. Both forms of : are the same.
    LLine := FServer.FirstLine(I).Replace('%3A', ':');
    Assert.AreEqual('POST /model/' + ARN.Replace('/', '%2F') + '/converse' + Copy('-stream', 1, I * 7) + ' HTTP/1.1', LLine);
  end;
end;

procedure TBedrockTests.Roles_Take_Turns_And_Empty_Text_Is_Left_Out;
begin
  Say('system', 'one');
  Say('user', 'a');
  Say('user', 'b');
  Say('assistant', '  ');
  Say('user', 'c');
  Say('assistant', 'd');
  Say('system', 'two');
  Say('user', 'e');
  FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('[{"role":"user","content":[{"text":"a"},{"text":"b"},{"text":"c"}]},' +
    '{"role":"assistant","content":[{"text":"d"}]},{"role":"user","content":[{"text":"e"}]}]', Sent('messages'));
  Assert.AreEqual('[{"text":"one"},{"text":"two"}]', Sent('system'));
end;

procedure AddFile(AMessage: TChatVisionMessage; const AName, AText: string);
var
  LStream: TBytesStream;
begin
  LStream := TBytesStream.Create(TEncoding.UTF8.GetBytes(AText));
  try
    AMessage.AddDocumentStream(LStream, AName);
  finally
    LStream.Free;
  end;
end;

procedure AddPicture(AMessage: TChatVisionMessage; const AType: string);
var
  LStream: TBytesStream;
begin
  LStream := TBytesStream.Create(TBytes.Create(1, 2, 3));
  try
    AMessage.AddImageStream(LStream, AType);
  finally
    LStream.Free;
  end;
end;

procedure TBedrockTests.Pictures_And_Documents;
var
  LMessage: TChatVisionMessage;
begin
  LMessage := Attach;
  AddPicture(LMessage, 'image/jpg');
  AddFile(LMessage, 'Q3__report (v1.2).pdf', '%PDF-1');
  AddFile(LMessage, 'notes.md', 'buy milk');
  LMessage.Content := 'read';
  LMessage := Attach; // the same name again, and no question
  AddFile(LMessage, 'q3 report (v1 2).docx', 'x');
  FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('{"image":{"format":"jpeg","source":{"bytes":"AQID"}}}', Sent('messages[0].content[0]'));
  Assert.AreEqual('{"document":{"format":"pdf","name":"Q3 report (v1 2)","source":{"bytes":"JVBERi0x"}}}',
    Sent('messages[0].content[1]'));
  Assert.Contains(Sent('messages[0].content[2].text'), 'buy milk');
  Assert.AreEqual('"read"', Sent('messages[0].content[3].text'));
  Assert.AreEqual('"docx"', Sent('messages[0].content[4].document.format'));
  Assert.AreEqual('"q3 report (v1 2) (2)"', Sent('messages[0].content[4].document.name'));
end;

procedure TBedrockTests.What_Cannot_Be_Attached;

  procedure Check(const ASetup: TProc<TChatVisionMessage>; const AReason: string);
  begin
    FMessages.Clear;
    ASetup(Attach);
    CheckFails(procedure begin FLLM.ChatCompletion(FSettings, FMessages) end, AReason);
  end;

begin
  Check(procedure(M: TChatVisionMessage) begin M.AddImageURL('https://example.com/a.png') end, 'Attach the picture itself');
  Check(procedure(M: TChatVisionMessage) begin M.AddDocumentURL('https://example.com/a.pdf') end, 'Attach the file itself');
  Check(procedure(M: TChatVisionMessage) begin AddPicture(M, 'image/bmp') end, 'not image/bmp');
  Check(procedure(M: TChatVisionMessage) begin AddFile(M, 'a.pptx', 'x') end, 'Convert it to PDF');
  Assert.AreEqual(0, FServer.CountOf('POST'));
end;

procedure TBedrockTests.Settings_Have_Their_Places;
var
  LModel: string;
begin
  Say('user', 'hi');
  FSettings.model := 'us.anthropic.claude-haiku-4-5-20251001-v1:0';
  FSettings.temperature := 0;
  FSettings.top_p := 0.5;
  FSettings.top_k := 20;
  FSettings.max_tokens := 99;
  FSettings.stop := 'END';
  FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('{"maxTokens":99,"temperature":0.0,"stopSequences":["END"]}', Sent('inferenceConfig'), 'Claude takes one of the two');
  Assert.AreEqual('{"top_k":20}', Sent('additionalModelRequestFields'));
  FSettings.model := 'amazon.nova-lite-v1:0';
  FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('{"inferenceConfig":{"topK":20}}', Sent('additionalModelRequestFields', 1));
  Assert.AreEqual('{"maxTokens":99,"temperature":0.0,"topP":0.5,"stopSequences":["END"]}', Sent('inferenceConfig', 1));
  for LModel in ['us.anthropic.claude-haiku-4-5-20251001-v1:0', 'anthropic.claude-sonnet-4-20250514-v1:0',
    'eu.anthropic.claude-sonnet-4-6', 'anthropic.claude-3-haiku-20240307-v1:0', 'anthropic.claude-v2:1'] do
    Assert.AreEqual('', FLLM.SettingProblem(csTemperature, LModel), LModel);
  for LModel in ['anthropic.claude-opus-4-7', 'us.anthropic.claude-opus-4-8-v1:0', 'global.anthropic.claude-haiku-5-5',
    'anthropic.claude-fable-5-20260601-v1:0'] do
    Assert.AreNotEqual('', FLLM.SettingProblem(csTemperature, LModel), LModel);
end;

procedure TBedrockTests.Structured_Output;
var
  LSchema: string;
begin
  Say('user', 'hi');
  FSettings.ResponseSchema := TGrade;
  FSettings.ResponseSchemaName := 'grade';
  FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('"json_schema"', Sent('outputConfig.textFormat.type'));
  Assert.AreEqual('"grade"', Sent('outputConfig.textFormat.structure.jsonSchema.name'));
  LSchema := Sent('outputConfig.textFormat.structure.jsonSchema.schema');
  Assert.StartsWith('"{\"', LSchema, 'text, not an object');
  Assert.Contains(LSchema, '\"additionalProperties\":false');
  Assert.DoesNotContain(LSchema, '\"minimum\"');
  Assert.Contains(LSchema, 'minimum 1');
  // Nova cannot be held to one, so it is asked
  FSettings.model := 'amazon.nova-pro-v1:0';
  FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('', Sent('outputConfig', 1));
  Assert.Contains(Sent('system[0].text', 1), 'matching this schema');
end;

procedure TBedrockTests.Tools_Get_The_Turn_Back_As_It_Was;
var
  LReply: TChatResponse;
begin
  AddPing;
  Say('user', 'go');
  FReplies := [CALL, HELLO];
  LReply := FLLM.ChatCompletion(FSettings, FMessages);
  Assert.AreEqual('hello', LReply.Content);
  Assert.AreEqual(2, Integer(Length(LReply.Tool_Calls)));
  Assert.AreEqual('c1 ping {"a":1}', LReply.Tool_Calls[0].Id + ' ' + LReply.Tool_Calls[0].FunctionCall + ' ' +
    LReply.Tool_Calls[0].Arguments);
  Assert.AreEqual(2, LReply.Usage.Requests);
  Assert.AreEqual(Int64(200), LReply.Usage.InputTokens);
  Assert.AreEqual('[{"toolSpec":{"name":"ping","description":"Answers","inputSchema":{"json":' +
    '{"type":"object","properties":{"a":{"type":"integer"}}}}}}]', Sent('toolConfig.tools'));
  Assert.AreEqual(TURN, Sent('messages[1].content', 1));
  Assert.AreEqual('"user"', Sent('messages[2].role', 1));
  Assert.AreEqual(RESULTS, Sent('messages[2].content', 1));
end;

procedure TBedrockTests.Streamed_Tools_Get_The_Same_Turn;
var
  LReply: TChatResponse;
begin
  AddPing;
  Say('user', 'go');
  FReplies := [AwsStream(['messageStart {"role":"assistant"}',
      'contentBlockDelta {"contentBlockIndex":0,"delta":{"reasoningContent":{"text":"h"}}}',
      'contentBlockDelta {"contentBlockIndex":0,"delta":{"reasoningContent":{"text":"mm"}}}',
      'contentBlockDelta {"contentBlockIndex":0,"delta":{"reasoningContent":{"signature":"sig"}}}',
      'contentBlockStop {"contentBlockIndex":0}',
      'contentBlockDelta {"contentBlockIndex":1,"delta":{"reasoningContent":{"redactedContent":"AAEC"}}}',
      'contentBlockDelta {"contentBlockIndex":2,"delta":{"text":""}}',
      'contentBlockStart {"contentBlockIndex":3,"start":{"toolUse":{"toolUseId":"c1","name":"ping"}}}',
      'contentBlockDelta {"contentBlockIndex":3,"delta":{"toolUse":{"input":"{\"a\""}}}',
      'contentBlockDelta {"contentBlockIndex":3,"delta":{"toolUse":{"input":":1}"}}}',
      'contentBlockStart {"contentBlockIndex":4,"start":{"toolUse":{"toolUseId":"c2","name":"ping"}}}',
      'contentBlockDelta {"contentBlockIndex":4,"delta":{"toolUse":{"input":""}}}',
      'messageStop {"stopReason":"tool_use"}', COUNTS]),
    AwsStream(['contentBlockDelta {"contentBlockIndex":0,"delta":{"text":"fine"}}', STOP, COUNTS])];
  LReply := Stream(nil);
  Assert.AreEqual('fine', LReply.Content);
  Assert.AreEqual('fine||done', FChunks);
  Assert.AreEqual(Int64(200), LReply.Usage.InputTokens);
  Assert.AreEqual(2, LReply.Usage.Requests);
  Assert.AreEqual(2, Integer(Length(LReply.Tool_Calls)));
  Assert.AreEqual(TURN, Sent('messages[1].content', 1));
  Assert.AreEqual(RESULTS, Sent('messages[2].content', 1));
end;

procedure TBedrockTests.Text_Is_Streamed;
var
  LReply: TChatResponse;
begin
  Say('user', 'go');
  LReply := Stream(['messageStart {"role":"assistant"}',
    'contentBlockDelta {"contentBlockIndex":0,"delta":{"text":"Z' + #$00FC + 'rich "}}',
    'contentBlockDelta {"contentBlockIndex":0,"delta":{"text":"' + #$6771 + '"}}',
    'contentBlockStop {"contentBlockIndex":0}', 'somethingNew {"x":1}', STOP, COUNTS]);
  Assert.AreEqual('Z' + #$00FC + 'rich |' + #$6771 + '||done', FChunks);
  Assert.AreEqual('Z' + #$00FC + 'rich ' + #$6771, LReply.Content);
  Assert.AreEqual('end_turn', LReply.Finish_Reason);
  Assert.AreEqual(Int64(130), LReply.Usage.TotalTokens);
  Assert.AreEqual('r-1', LReply.Log_Id);
  Assert.AreEqual('Bearer the-key', FServer.Header(0, 'Authorization'));
  Assert.AreEqual('POST /model/' + DEFAULT_MODEL_BEDROCK + '/converse-stream', FServer.Request(0));
end;

function BytesOf(const AStream: string): TBytes;
begin
  Result := TNetEncoding.Base64String.DecodeStringToBytes(AStream.Substring(AStream.IndexOf(':') + 1));
end;

procedure TBedrockTests.Stream_In_Small_Pieces;
var
  LBytes: TBytes;
  LSink: TAWSEventStream;
  LGot: string;
  LSize, LAt, LCount: Integer;
begin
  LBytes := BytesOf(AwsStream(['one {"a":1}', 'two {"b":"' + #$6771 + '"}', 'three {}']));
  for LSize in [1, 2, 3, 7, 11, 13, 50, 100000] do
  begin
    LGot := '';
    LSink := TAWSEventStream.Create(
      procedure(const AEventName, AData: string)
      begin
        LGot := LGot + AEventName + AData + ';';
      end);
    try
      LAt := 0;
      while LAt < Length(LBytes) do
      begin
        LCount := Length(LBytes) - LAt;
        if LCount > LSize then
          LCount := LSize;
        LSink.Write(LBytes[LAt], LCount);
        Inc(LAt, LCount);
      end;
      LSink.Flush;
      Assert.AreEqual('', LSink.Problem);
      Assert.AreEqual('one{"a":1};two{"b":"' + #$6771 + '"};three{};', LGot, LSize.ToString);
    finally
      LSink.Free;
    end;
  end;
end;

// From the tests of AWS's own libraries: a message without anything in it, and
// one with a header and content
procedure TBedrockTests.Stream_Examples_Of_AWS;
var
  LBytes: TBytes;
  LSink: TAWSEventStream;
  LGot: string;
begin
  LBytes := TBytes.Create(0, 0, 0, $10, 0, 0, 0, 0, $05, $C2, $48, $EB, $7D, $98, $C8, $FF) +
    TBytes.Create(0, 0, 0, $3D, 0, 0, 0, $20, $07, $FD, $83, $96, $0C) + TEncoding.UTF8.GetBytes('content-type') +
    TBytes.Create(7, 0, $10) + TEncoding.UTF8.GetBytes('application/json{''foo'':''bar''}') +
    TBytes.Create($8D, $9C, $08, $B1);
  LSink := TAWSEventStream.Create(
    procedure(const AEventName, AData: string)
    begin
      LGot := LGot + '[' + AData + ']';
    end);
  try
    LSink.Write(LBytes[0], Length(LBytes));
    LSink.Flush;
    Assert.AreEqual('', LSink.Problem);
    Assert.AreEqual('[][{''foo'':''bar''}]', LGot);
  finally
    LSink.Free;
  end;
end;

procedure TBedrockTests.Trouble_In_The_Stream;
const
  START = 'contentBlockDelta {"contentBlockIndex":0,"delta":{"text":"so"}}';
begin
  Say('user', 'go');
  CheckFails(procedure begin Stream([START, '!throttlingException {"message":"Too many requests"}', STOP]) end,
    'Too many requests', 0, 'throttlingException');
  Assert.AreEqual('so|', FChunks);
  CheckFails(procedure begin Stream([START, '!modelStreamErrorException {}']) end,
    'modelStreamErrorException', 0, 'modelStreamErrorException');
  CheckFails(procedure begin Stream([START]) end, 'The reply broke off');
  AddPing;
  CheckFails(procedure begin Stream(['contentBlockStart {"contentBlockIndex":0,"start":{"toolUse":{"toolUseId":"c1","name":"ping"}}}',
    'contentBlockDelta {"contentBlockIndex":0,"delta":{"toolUse":{"input":"{\"a"}}}', 'messageStop {"stopReason":"tool_use"}']) end,
    'not a JSON object');
end;

procedure TBedrockTests.Damaged_Streams_Are_Noticed;
var
  LGood, LBytes: TBytes;
  LSink: TAWSEventStream;
  I: Integer;
begin
  LGood := BytesOf(AwsStream(['one {"a":1}']));
  // Any byte, changed in any place
  for I := 0 to High(LGood) do
  begin
    LBytes := Copy(LGood);
    LBytes[I] := LBytes[I] xor $20;
    LSink := TAWSEventStream.Create(
      procedure(const AEventName, AData: string)
      begin
        Assert.Fail('read a damaged message');
      end);
    try
      LSink.Write(LBytes[0], Length(LBytes));
      LSink.Flush;
      Assert.IsTrue((LSink.Problem <> '') or (LSink.OtherText <> ''), I.ToString);
      LSink.Reset;
      Assert.AreEqual('', LSink.Problem);
    finally
      LSink.Free;
    end;
  end;
  // Cut short
  LSink := TAWSEventStream.Create(nil);
  try
    LSink.Write(LGood[0], Length(LGood) - 1);
    LSink.Flush;
    Assert.AreEqual('The reply broke off', LSink.Problem);
  finally
    LSink.Free;
  end;
end;

procedure TBedrockTests.Errors_Say_What_Is_Wrong;
var
  LStream: Boolean;
begin
  Say('user', 'go');
  FStatus := 400;
  FErrorType := 'ValidationException:http://internal.amazon.com/coral/';
  FReplies := ['{"message":"The provided model identifier is invalid."}'];
  for LStream := False to True do
    CheckFails(
      procedure
      begin
        if LStream then Stream(nil) else FLLM.ChatCompletion(FSettings, FMessages);
      end, 'The provided model identifier is invalid.', 400, 'ValidationException');
  FStatus := 403;
  FErrorType := 'AccessDeniedException';
  FReplies := ['{"Message":"Bearer Token has expired"}'];
  CheckFails(procedure begin FLLM.ChatCompletion(FSettings, FMessages) end, 'Bearer Token has expired', 403, 'AccessDeniedException');
end;

procedure TBedrockTests.Daily_Limit_Is_Not_Retried;
begin
  Say('user', 'go');
  FStatus := 429;
  FReplies := ['{"message":"Too many tokens per day, please wait before trying again."}'];
  CheckFails(procedure begin FLLM.ChatCompletion(FSettings, FMessages) end, 'per day', 429);
  Assert.AreEqual(1, FServer.CountOf('POST'));
  FReplies := ['{"message":"Too many tokens, please wait before trying again."}'];
  CheckFails(procedure begin FLLM.ChatCompletion(FSettings, FMessages) end, 'Too many', 429);
  Assert.AreEqual(5, FServer.CountOf('POST'));
end;

procedure TBedrockTests.Models_And_Profiles_Are_Listed;

  function Model(const AId, AInput, AInference: string): string;
  begin
    Result := '{"modelId":"' + AId + '","inputModalities":["' + AInput + '"],"outputModalities":["TEXT"],' +
      '"inferenceTypesSupported":[' + AInference + ']}';
  end;

  function Profile(const AId, AModel, AType: string): string;
  begin
    Result := '{"inferenceProfileId":"' + AId + '","inferenceProfileArn":"arn:aws:bedrock:us-east-1:1:x/' + AId + '",' +
      '"type":"' + AType + '","models":[{"modelArn":"arn:aws:bedrock:us-east-1::foundation-model/' + AModel + '"}]}';
  end;

var
  LInfo: TBaseModelInfo;
  LNames: string;
begin
  FReplies := ['{"modelSummaries":[' + Model('amazon.nova-lite-v1:0', 'TEXT', '"ON_DEMAND"') + ',' +
      Model('anthropic.claude-haiku-5-5', 'TEXT', '') + ',' + Model('listen', 'SPEECH', '"ON_DEMAND"') + ']}',
    '{"inferenceProfileSummaries":[' + Profile('us.anthropic.claude-haiku-5-5', 'anthropic.claude-haiku-5-5', 'SYSTEM_DEFINED') +
      ',' + Profile('us.stability.pictures', 'stability.pictures', 'SYSTEM_DEFINED') + '],"nextToken":"n/2="}',
    '{"inferenceProfileSummaries":[' + Profile('mine', 'amazon.nova-lite-v1:0', 'APPLICATION') + ']}'];
  for LInfo in FLLM.ModelInfo do
    LNames := LNames + LInfo.modelName + ' ';
  Assert.AreEqual('amazon.nova-lite-v1:0 us.anthropic.claude-haiku-5-5 arn:aws:bedrock:us-east-1:1:x/mine ', LNames);
  Assert.AreEqual('GET /foundation-models', FServer.Request(0));
  Assert.Contains(FServer.Query(0), 'byOutputModality=TEXT');
  Assert.AreEqual('GET /inference-profiles', FServer.Request(1));
  Assert.Contains(FServer.Query(2).Replace('%2F', '/').Replace('%3D', '='), 'nextToken=n/2=');
  Assert.AreEqual('Bearer the-key', FServer.Header(2, 'Authorization'));
end;

procedure TBedrockTests.Component_Uses_The_Region;
var
  LConnection: TIntelligenceConnection;
begin
  RegisterBuiltInProviders;
  LConnection := TIntelligenceConnection.Create(nil);
  try
    LConnection.Provider := 'Bedrock';
    LConnection.OnResolveApiKey := TKeys.Resolve;
    LConnection.Params.Values['Region'] := 'eu-west-2';
    LConnection.Open;
    Assert.IsTrue(LConnection.LLM is TBedrock);
    Assert.AreEqual('eu-west-2', TBedrock(LConnection.LLM).Region);
    TBedrock(LConnection.LLM).BaseURL := FServer.URL;
    LConnection.LLM.Completion('hi', '');
    Assert.AreEqual('Bearer Bedrock_APIKey-value', FServer.Header(0, 'Authorization'));
  finally
    LConnection.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TBedrockTests);

end.
