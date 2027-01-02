unit Test.LocalServer;

// Regression tests that need an HTTP peer but no provider: a server on
// 127.0.0.1 plays the provider, so nothing leaves this machine, no API key is
// used and nothing is charged.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  IdContext,
  IdCustomHTTPServer,
  IdHTTPServer,
  DUnitX.TestFramework;

type
  // Given 'GET /path' and the request body, returns the response body.
  TLocalResponder = reference to function(const ARequest, ABody: string; var AStatus: Integer): string;

  TLocalServer = class
  private
    FServer: TIdHTTPServer;
    FResponder: TLocalResponder;
    FRequests: TStringList;
    FFirstLines: TStringList;
    FBodies: TStringList;
    FHeaders: TStringList;
    FQueries: TStringList;
    FLock: TCriticalSection;
    FReplyHeaders: TStringList;
    procedure HandleCommand(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo);
    procedure AcceptAnyAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
  public
    constructor Create(const AResponder: TLocalResponder);
    destructor Destroy; override;
    function URL: string;
    // Extra headers for the reply, as 'Name=value'. The responder sets them;
    // they are empty again for the next request.
    property ReplyHeaders: TStringList read FReplyHeaders;
    // How many requests so far started with APrefix, e.g. 'GET /v1/models'.
    function CountOf(const APrefix: string): Integer;
    // What the client sent, by request number from 0. Read them only after
    // the call under test has returned.
    function Body(AIndex: Integer): string;
    function Header(AIndex: Integer; const AName: string): string;
    function Query(AIndex: Integer): string;
    function Request(AIndex: Integer): string;
    // The first line as it came, 'GET /a%2Fb?c=d HTTP/1.1'
    function FirstLine(AIndex: Integer): string;
  end;

// A reply in the binary format that AWS streams. Each event is 'name {json}',
// or '!name {json}' for an exception.
function AwsStream(const AEvents: TArray<string>): string;

type

  [TestFixture]
  TImageProviderHttpTests = class
  public
    [Test] procedure OpenAI_Base64_Result_Loads_As_Bytes;
    [Test] procedure Linked_Result_Is_Downloaded;
    [Test] procedure Failed_Download_Raises;
    [Test] procedure Empty_Entry_Raises;
    [Test] procedure Svg_Is_Recognised;
    [Test] procedure Replicate_Failure_Is_Reported_At_Once;
    [Test] procedure XAI_Generate_Keeps_Count_Without_Listing_Models;
  end;

  [TestFixture]
  TResponsesToolLoopTests = class
  public
    [Test] procedure Streaming_Loop_Raises_At_The_Limit;
    [Test] procedure Reply_After_The_Last_Permitted_Round_Is_Returned;
    [Test] procedure Whole_Replies_Have_The_Same_Limit;
    [Test] procedure RunWithTools_Takes_A_Limit_Of_Its_Own;
  end;

  [TestFixture]
  TKeyStoreFileTests = class
  private
    FFileName: string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Malformed_Store_Is_Never_Overwritten;
    [Test] procedure Missing_And_Empty_Stores_Accept_A_Setting;
    [Test] procedure Saving_A_Setting_Keeps_The_Keys;
    [Test] procedure Empty_Values_Are_Removed_From_The_File;
    [Test] procedure Names_With_Dots_And_Brackets_Work;
    [Test] procedure Keys_Are_Not_Readable_In_The_File;
    [Test] procedure Keys_For_The_Whole_Machine_Are_Locked_To_The_User;
  end;

implementation

uses
  Winapi.Windows,
  System.JSON,
  System.IOUtils,
  System.Diagnostics,
  System.NetEncoding,
  System.ZLib,
  System.Generics.Collections,
  IdGlobal,
  ApiKeyStore,
  ApiKeyStore.Windows,
  uDALLe2.DTO,
  uImageGeneration,
  uImageGeneration.OpenAI,
  uImageGeneration.Replicate,
  uImageGeneration.XAI,
  uLLM,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types;

const
  AWS_MARK = 'aws-stream:';

type
  // Points the real store at a scratch file instead of the user's own.
  TScratchKeyStore = class(TWindowsApiKeyStore)
  public
    FileName: string;
  protected
    function StoreFileName: string; override;
  end;

  TCryptBlob = record
    Size: Cardinal;
    Data: PByte;
  end;

function CryptProtectData(const AIn: TCryptBlob; ADescription: PChar; AEntropy, AReserved, APrompt: Pointer;
  AFlags: Cardinal; out AOut: TCryptBlob): BOOL; stdcall; external 'Crypt32.dll';

function TScratchKeyStore.StoreFileName: string;
begin
  Result := FileName;
end;

{ TLocalServer }

constructor TLocalServer.Create(const AResponder: TLocalResponder);
begin
  inherited Create;
  FResponder := AResponder;
  FRequests := TStringList.Create;
  FFirstLines := TStringList.Create;
  FBodies := TStringList.Create;
  FHeaders := TStringList.Create;
  FQueries := TStringList.Create;
  FLock := TCriticalSection.Create;
  FReplyHeaders := TStringList.Create;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := HandleCommand; // Indy sends POST here too
  FServer.OnParseAuthentication := AcceptAnyAuthentication;
  with FServer.Bindings.Add do
  begin
    IP := '127.0.0.1';
    Port := 0; // any free port
  end;
  FServer.Active := True;
end;

destructor TLocalServer.Destroy;
begin
  FServer.Active := False;
  FServer.Free;
  FRequests.Free;
  FFirstLines.Free;
  FBodies.Free;
  FHeaders.Free;
  FQueries.Free;
  FLock.Free;
  FReplyHeaders.Free;
  inherited;
end;

// Without this Indy answers 401 to every scheme except Basic.
procedure TLocalServer.AcceptAnyAuthentication(AContext: TIdContext;
  const AAuthType, AAuthData: string; var VUsername, VPassword: string;
  var VHandled: Boolean);
begin
  VHandled := True;
end;

function TLocalServer.URL: string;
begin
  Result := 'http://127.0.0.1:' + FServer.Bindings[0].Port.ToString;
end;

function TLocalServer.CountOf(const APrefix: string): Integer;
var
  LRequest: string;
begin
  Result := 0;
  FLock.Enter;
  try
    for LRequest in FRequests do
      if LRequest.StartsWith(APrefix) then
        Inc(Result);
  finally
    FLock.Leave;
  end;
end;

function TLocalServer.Body(AIndex: Integer): string;
begin
  Result := FBodies[AIndex];
end;

function TLocalServer.Query(AIndex: Integer): string;
begin
  Result := FQueries[AIndex];
end;

function AwsStream(const AEvents: TArray<string>): string;
var
  LAll, LMessage: TBytes;
  LEvent, LName: string;

  procedure Add(const ABytes: TBytes);
  begin
    LMessage := LMessage + ABytes;
  end;

  procedure AddNumber(AValue: Cardinal);
  begin
    Add(TBytes.Create(Byte(AValue shr 24), Byte(AValue shr 16), Byte(AValue shr 8), Byte(AValue)));
  end;

  procedure AddHeader(const AName, AValue: string);
  begin
    Add(TBytes.Create(Length(AName)) + TEncoding.UTF8.GetBytes(AName) + TBytes.Create(7, 0, Length(AValue)) +
      TEncoding.UTF8.GetBytes(AValue));
  end;

  procedure AddChecksum;
  begin
    AddNumber(crc32(0, @LMessage[0], Length(LMessage)));
  end;

var
  LHeaders, LContent: TBytes;
begin
  LAll := nil;
  for LEvent in AEvents do
  begin
    LName := LEvent.Substring(0, LEvent.IndexOf(' '));
    LContent := TEncoding.UTF8.GetBytes(LEvent.Substring(LName.Length + 1));
    LMessage := nil;
    if LName.StartsWith('!') then
    begin
      AddHeader(':exception-type', LName.Substring(1));
      AddHeader(':content-type', 'application/json');
      AddHeader(':message-type', 'exception');
    end
    else
    begin
      AddHeader(':event-type', LName);
      AddHeader(':content-type', 'application/json');
      AddHeader(':message-type', 'event');
    end;
    LHeaders := LMessage;
    LMessage := nil;
    AddNumber(16 + Length(LHeaders) + Length(LContent));
    AddNumber(Length(LHeaders));
    AddChecksum;
    Add(LHeaders + LContent);
    AddChecksum;
    LAll := LAll + LMessage;
  end;
  Result := AWS_MARK + TNetEncoding.Base64String.EncodeBytesToString(LAll);
end;

function TLocalServer.FirstLine(AIndex: Integer): string;
begin
  FLock.Enter;
  try
    Result := FFirstLines[AIndex];
  finally
    FLock.Leave;
  end;
end;

function TLocalServer.Request(AIndex: Integer): string;
begin
  Result := FRequests[AIndex];
end;

function TLocalServer.Header(AIndex: Integer; const AName: string): string;
var
  LLine: string;
begin
  Result := '';
  for LLine in FHeaders[AIndex].Split([#10]) do
    if LLine.ToLower.StartsWith(AName.ToLower + ':') then
      Exit(LLine.Substring(Length(AName) + 1).Trim);
end;

procedure TLocalServer.HandleCommand(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
var
  LRequest, LBody: string;
  LStatus, I: Integer;
begin
  LRequest := ARequestInfo.Command + ' ' + ARequestInfo.Document;
  LBody := '';
  if Assigned(ARequestInfo.PostStream) then
  begin
    ARequestInfo.PostStream.Position := 0;
    LBody := ReadStringFromStream(ARequestInfo.PostStream, -1, IndyTextEncoding_UTF8);
  end
  else
    LBody := ARequestInfo.FormParams; // Indy has read a form already
  LStatus := 200;
  FLock.Enter;
  try
    FRequests.Add(LRequest);
    FFirstLines.Add(ARequestInfo.RawHTTPCommand);
    FBodies.Add(LBody);
    FQueries.Add(ARequestInfo.QueryParams);
    FHeaders.Add(ARequestInfo.RawHeaders.Text.Replace(#13, ''));
    FReplyHeaders.Clear;
    AResponseInfo.ContentText := FResponder(LRequest, LBody, LStatus);
    for I := 0 to FReplyHeaders.Count - 1 do
      AResponseInfo.CustomHeaders.AddValue(FReplyHeaders.Names[I], FReplyHeaders.ValueFromIndex[I]);
  finally
    FLock.Leave;
  end;
  AResponseInfo.ResponseNo := LStatus;
  if AResponseInfo.ContentText.StartsWith(AWS_MARK) then
  begin
    AResponseInfo.ContentStream := TBytesStream.Create(
      TNetEncoding.Base64String.DecodeStringToBytes(AResponseInfo.ContentText.Substring(Length(AWS_MARK))));
    AResponseInfo.ContentText := '';
    AResponseInfo.ContentType := 'application/vnd.amazon.eventstream';
    Exit;
  end;
  if AResponseInfo.ContentText.StartsWith('event:') then
    AResponseInfo.ContentType := 'text/event-stream'
  else
    AResponseInfo.ContentType := 'application/json';
  AResponseInfo.CharSet := 'utf-8';
end;

{ TImageProviderHttpTests }

procedure TImageProviderHttpTests.OpenAI_Base64_Result_Loads_As_Bytes;
var
  LServer: TLocalServer;
  LGen: TImageGenerationOpenAI;
  LImages: TGeneratedImagesClass;
  LData: TMemoryStream;
  LBytes: TBytes;
begin
  LBytes := TBytes.Create($89, $50, $4E, $47, 1, 2, 3);
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := '{"data":[{"b64_json":"' + TNetEncoding.Base64String.EncodeBytesToString(LBytes) + '"}]}';
    end);
  LGen := TImageGenerationOpenAI.Create('dummy-key', LServer.URL);
  LImages := nil;
  LData := nil;
  try
    LImages := LGen.Generate('a cat', 1, DALLE1024, 'gpt-image-2');
    Assert.AreEqual(1, Integer(Length(LImages.data)));
    LData := LoadImageData(LImages.data[0]);
    Assert.AreEqual(Int64(Length(LBytes)), LData.Size);
    Assert.AreEqual(Int64(0), LData.Position);
    Assert.IsTrue(CompareMem(LData.Memory, @LBytes[0], Length(LBytes)), 'bytes differ');
  finally
    LData.Free;
    LImages.Free;
    LGen.Free;
    LServer.Free;
  end;
end;

procedure TImageProviderHttpTests.Linked_Result_Is_Downloaded;
var
  LServer: TLocalServer;
  LItem: TDataClass;
  LData: TMemoryStream;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := 'image-bytes';
    end);
  LItem := TDataClass.Create;
  LData := nil;
  try
    LItem.url := LServer.URL + '/image.png';
    LData := LoadImageData(LItem);
    Assert.AreEqual(Int64(11), LData.Size);
  finally
    LData.Free;
    LItem.Free;
    LServer.Free;
  end;
end;

procedure TImageProviderHttpTests.Failed_Download_Raises;
var
  LServer: TLocalServer;
  LItem: TDataClass;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 404;
      Result := 'gone';
    end);
  LItem := TDataClass.Create;
  try
    LItem.url := LServer.URL + '/image.png';
    Assert.WillRaise(procedure begin LoadImageData(LItem).Free; end, Exception);
  finally
    LItem.Free;
    LServer.Free;
  end;
end;

procedure TImageProviderHttpTests.Empty_Entry_Raises;
var
  LItem: TDataClass;
begin
  LItem := TDataClass.Create;
  try
    Assert.WillRaise(procedure begin LoadImageData(LItem).Free; end, Exception);
  finally
    LItem.Free;
  end;
end;

procedure TImageProviderHttpTests.Svg_Is_Recognised;

  function Check(const AText: string): Boolean;
  var
    LStream: TMemoryStream;
    LBytes: TBytes;
  begin
    LStream := TMemoryStream.Create;
    try
      LBytes := TEncoding.UTF8.GetBytes(AText);
      if Length(LBytes) > 0 then
        LStream.WriteBuffer(LBytes, Length(LBytes));
      Result := IsSvgData(LStream);
    finally
      LStream.Free;
    end;
  end;

begin
  Assert.IsTrue(Check('<?xml version="1.0"?><svg xmlns="http://www.w3.org/2000/svg"/>'));
  Assert.IsFalse(Check('PNG data'));
  Assert.IsFalse(Check(''));
end;

procedure TImageProviderHttpTests.Replicate_Failure_Is_Reported_At_Once;
const
  PREDICTION = '{"id":"p1","version":"v1","input":{"prompt":"x"},"logs":"",' +
    '"status":"%s","error":%s,"created_at":"2026-01-01T00:00:00Z",' +
    '"urls":{"cancel":"c","get":"g"}}';
var
  LServer: TLocalServer;
  LGen: TImageGenerationReplicate;
  LWatch: TStopwatch;
  LMessage: string;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.StartsWith('POST') then
      begin
        AStatus := 201;
        Result := Format(PREDICTION, ['starting', 'null']);
      end
      else if ARequest.Contains('/v1/predictions/') then
        Result := Format(PREDICTION, ['failed', '"NSFW content detected"'])
      else
        Result := '{"models":[{"name":"m","latest_version":{"id":"v1"}}]}';
    end);
  LGen := TImageGenerationReplicate.Create('dummy-key', LServer.URL);
  try
    LGen.PollTimeoutMs := 5000;
    LMessage := '';
    LWatch := TStopwatch.StartNew;
    try
      LGen.Generate('x', 1, DALLE1024, 'm').Free;
    except
      on E: Exception do
        LMessage := E.Message;
    end;
    Assert.Contains(LMessage, 'NSFW content detected');
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 4000, 'kept polling a failed prediction');
  finally
    LGen.Free;
    LServer.Free;
  end;
end;

procedure TImageProviderHttpTests.XAI_Generate_Keeps_Count_Without_Listing_Models;
var
  LServer: TLocalServer;
  LGen: TImageGenerationXAI;
  LSentBody: string;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest.StartsWith('POST') then
        LSentBody := ABody;
      Result := '{"data":[{"url":"http://example.com/1.jpg"}]}';
    end);
  LGen := TImageGenerationXAI.Create('dummy-key', LServer.URL);
  try
    LGen.Generate('x', 4, DALLE1024, 'an-alias-not-in-the-list').Free;
    Assert.Contains(LSentBody, '"n":4');
    Assert.AreEqual(0, LServer.CountOf('GET'), 'generating must not list the models');
    LGen.Generate('x', 99, DALLE1024, 'an-alias-not-in-the-list').Free;
    Assert.Contains(LSentBody, '"n":10');
  finally
    LGen.Free;
    LServer.Free;
  end;
end;

{ TResponsesToolLoopTests }

const
  TOOL_CALL_TURN =
    'event: response.output_item.added'#10 +
    'data: {"type":"response.output_item.added","item":{"type":"function_call","name":"ping","call_id":"c1"}}'#10#10 +
    'event: response.function_call_arguments.delta'#10 +
    'data: {"type":"response.function_call_arguments.delta","delta":"{}"}'#10#10 +
    'event: response.function_call_arguments.done'#10 +
    'data: {"type":"response.function_call_arguments.done","arguments":"{}"}'#10#10 +
    'event: response.completed'#10 +
    'data: {"type":"response.completed","response":{"id":"r1","object":"response","status":"completed","model":"m","output":[]}}'#10#10;
  TEXT_TURN =
    'event: response.output_text.delta'#10 +
    'data: {"type":"response.output_text.delta","delta":"finished"}'#10#10 +
    'event: response.completed'#10 +
    'data: {"type":"response.completed","response":{"id":"r2","object":"response","status":"completed","model":"m","output":[]}}'#10#10;

type
  TLoopKind = (lkStream, lkWhole, lkRunWithTools);

// Runs a chat against a server that asks for the tool AToolTurns times.
// lkRunWithTools passes AMaxDepth itself, with another MaxToolCallDepth.
function RunToolLoop(AToolTurns, AMaxDepth: Integer; out ACalls: Integer; AKind: TLoopKind = lkStream): string;
const
  WHOLE = '{"id":"r","object":"response","status":"completed","model":"m","output":[%s]}';
  CALL_ITEM = '{"type":"function_call","call_id":"c1","name":"ping","arguments":"{}"}';
  TEXT_ITEM = '{"type":"message","role":"assistant","content":[{"type":"output_text","text":"finished","annotations":[]}]}';
var
  LServer: TLocalServer;
  LLLM: TOpenAIResponses;
  LMessages: TObjectList<TChatMessage>;
  LMessage: TChatMessage;
  LSettings: TChatSettings;
  LTurn, LCalls: Integer;
  LParams: TResponseCreateParams;
  LResponse: TResponseObject;
begin
  LTurn := 0;
  LCalls := 0;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Inc(LTurn);
      if AKind = lkStream then
      begin
        if LTurn <= AToolTurns then
          Result := TOOL_CALL_TURN
        else
          Result := TEXT_TURN;
      end
      else if LTurn <= AToolTurns then
        Result := Format(WHOLE, [CALL_ITEM])
      else
        Result := Format(WHOLE, [TEXT_ITEM]);
    end);
  LLLM := TOpenAIResponses.Create('dummy-key');
  LMessages := TObjectList<TChatMessage>.Create;
  try
    LLLM.BaseURL := LServer.URL;
    LLLM.MaxToolCallDepth := AMaxDepth;
    LLLM.Functions.RegisterFunction('ping', 'Answers pong',
      TJSONObject.ParseJSONValue('{"type":"object","properties":{}}') as TJSONObject,
      function(const AArgs: TJSONObject): string
      begin
        Inc(LCalls);
        Result := 'pong';
      end);
    LMessage := TChatMessage.Create;
    LMessage.Role := 'user';
    LMessage.Content := 'go';
    LMessages.Add(LMessage);
    LSettings.model := 'm';
    try
      case AKind of
        lkStream:
          Result := LLLM.ChatCompletionStream(LSettings, LMessages, nil).Content;
        lkWhole:
          Result := LLLM.ChatCompletion(LSettings, LMessages).Content;
        lkRunWithTools:
          begin
            LLLM.MaxToolCallDepth := 1;
            LParams := TResponseCreateParams.Create;
            try
              LParams.Model := 'm';
              LParams.InputText := 'go';
              LResponse := LLLM.RunWithTools(LParams, AMaxDepth);
              Result := LResponse.OutputText;
              LResponse.Free;
            finally
              LParams.Free;
            end;
          end;
      end;
    finally
      ACalls := LCalls;
    end;
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure TResponsesToolLoopTests.Streaming_Loop_Raises_At_The_Limit;
var
  LCalls: Integer;
begin
  // A model that never stops asking used to end in an empty reply.
  Assert.WillRaise(procedure begin RunToolLoop(1000, 3, LCalls); end, EOpenAIResponsesError);
  Assert.AreEqual(3, LCalls, 'every permitted round should have run');
end;

procedure TResponsesToolLoopTests.Reply_After_The_Last_Permitted_Round_Is_Returned;
var
  LCalls: Integer;
begin
  Assert.AreEqual('finished', RunToolLoop(3, 3, LCalls));
  Assert.AreEqual(3, LCalls);
end;

procedure TResponsesToolLoopTests.Whole_Replies_Have_The_Same_Limit;
var
  LCalls: Integer;
begin
  // They used to stop after 8 rounds, whatever the limit was, with no text
  Assert.WillRaise(procedure begin RunToolLoop(1000, 3, LCalls, lkWhole); end, EOpenAIResponsesError);
  Assert.AreEqual(3, LCalls);
  Assert.AreEqual('finished', RunToolLoop(3, 3, LCalls, lkWhole));
  Assert.AreEqual(3, LCalls);
  Assert.AreEqual('finished', RunToolLoop(12, 12, LCalls, lkWhole));
  Assert.AreEqual(12, LCalls);
end;

procedure TResponsesToolLoopTests.RunWithTools_Takes_A_Limit_Of_Its_Own;
var
  LCalls: Integer;
begin
  Assert.AreEqual('finished', RunToolLoop(2, 2, LCalls, lkRunWithTools));
  Assert.WillRaise(procedure begin RunToolLoop(3, 2, LCalls, lkRunWithTools); end, EOpenAIResponsesError);
  Assert.AreEqual(2, LCalls);
  // 0 is MaxToolCallDepth, which is 1 here
  Assert.WillRaise(procedure begin RunToolLoop(2, 0, LCalls, lkRunWithTools); end, EOpenAIResponsesError);
  Assert.AreEqual(1, LCalls);
end;

{ TKeyStoreFileTests }

procedure TKeyStoreFileTests.Setup;
begin
  FFileName := TPath.Combine(TPath.GetTempPath, 'keystore_' + TPath.GetGUIDFileName + '.json');
end;

procedure TKeyStoreFileTests.TearDown;
begin
  if TFile.Exists(FFileName) then
    TFile.Delete(FFileName);
end;

procedure TKeyStoreFileTests.Malformed_Store_Is_Never_Overwritten;
const
  DAMAGED = '{"chatgpt_apikey":"abc", "X_AI":"de';
var
  LStore: TScratchKeyStore;
begin
  TFile.WriteAllText(FFileName, DAMAGED);
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    Assert.WillRaise(procedure begin LStore.SaveSetting('s', 'v'); end, Exception);
    Assert.WillRaise(procedure begin LStore.SaveApiKey('k', 'v'); end, Exception);
    Assert.AreEqual(DAMAGED, TFile.ReadAllText(FFileName), 'the damaged file must be left alone');
  finally
    LStore.Free;
  end;
end;

procedure TKeyStoreFileTests.Missing_And_Empty_Stores_Accept_A_Setting;
var
  LStore: TScratchKeyStore;
begin
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    LStore.SaveSetting('s', 'first');
    Assert.AreEqual('first', LStore.LoadSetting('s'));
    TFile.WriteAllText(FFileName, '');
    LStore.SaveSetting('s', 'second');
    Assert.AreEqual('second', LStore.LoadSetting('s'));
  finally
    LStore.Free;
  end;
end;

procedure TKeyStoreFileTests.Saving_A_Setting_Keeps_The_Keys;
var
  LStore: TScratchKeyStore;
begin
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    LStore.SaveApiKey('k', 'secret');
    LStore.SaveSetting('s', 'v');
    Assert.AreEqual('secret', LStore.LoadApiKey('k'));
  finally
    LStore.Free;
  end;
end;

procedure TKeyStoreFileTests.Empty_Values_Are_Removed_From_The_File;
var
  LStore: TScratchKeyStore;
begin
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    LStore.SaveApiKey('k', 'secret');
    LStore.SaveSetting('s', 'v');
    LStore.SaveApiKey('k', '');
    LStore.SaveSetting('s', '');
    Assert.AreEqual('', LStore.LoadApiKey('k'));
    Assert.AreEqual('{}', TFile.ReadAllText(FFileName));
  finally
    LStore.Free;
  end;
end;

procedure TKeyStoreFileTests.Names_With_Dots_And_Brackets_Work;
var
  LStore: TScratchKeyStore;
begin
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    LStore.SaveApiKey('my.key[0]', 'secret');
    LStore.SaveSetting('my.setting', 'v');
    Assert.AreEqual('secret', LStore.LoadApiKey('my.key[0]'));
    Assert.AreEqual('v', LStore.LoadSetting('my.setting'));
  finally
    LStore.Free;
  end;
end;

procedure TKeyStoreFileTests.Keys_Are_Not_Readable_In_The_File;
var
  LStore: TScratchKeyStore;
begin
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    LStore.SaveApiKey('k', 'secret');
    Assert.IsFalse(TFile.ReadAllText(FFileName).Contains('secret'));
  finally
    LStore.Free;
  end;
end;

// As the key store encrypted before: any user of the computer could decrypt it
function EncryptForMachine(const AText: string): string;
var
  LText, LData: TBytes;
  LIn, LOut: TCryptBlob;
begin
  LText := TEncoding.UTF8.GetBytes(AText);
  LIn.Size := Length(LText);
  LIn.Data := PByte(LText);
  if not CryptProtectData(LIn, nil, nil, nil, nil, 4, LOut) then
    RaiseLastOSError;
  SetLength(LData, LOut.Size);
  Move(LOut.Data^, LData[0], LOut.Size);
  LocalFree(HLOCAL(LOut.Data));
  Result := TNetEncoding.Base64String.EncodeBytesToString(LData);
end;

// The flags that an encrypted value was made with
function FlagsOf(const AStored: string): Cardinal;
begin
  Result := PCardinal(@TNetEncoding.Base64String.DecodeStringToBytes(AStored)[40])^;
end;

procedure TKeyStoreFileTests.Keys_For_The_Whole_Machine_Are_Locked_To_The_User;
var
  LStore: TScratchKeyStore;
  LFile: TJSONObject;
  LOld, LBroken, LText: string;
begin
  LOld := EncryptForMachine('secret one');
  Assert.AreEqual<Cardinal>(4, FlagsOf(LOld) and 4);
  LBroken := LOld.Substring(0, LOld.Length - 24) + 'AAAAAAAAAAAAAAAAAAAAAAAA';
  LFile := TJSONObject.Create;
  try
    LFile.AddPair('k', LOld);
    LFile.AddPair('never.read', EncryptForMachine('zw'#$00E9'i'));
    LFile.AddPair('broken', LBroken);
    LFile.AddPair('s', 'australiaeast');
    TFile.WriteAllText(FFileName, LFile.ToJSON);
  finally
    LFile.Free;
  end;
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    Assert.AreEqual('secret one', LStore.LoadApiKey('k'));
    Assert.AreEqual<Cardinal>(0, FlagsOf(LStore.LoadSetting('k')) and 4, 'the key that was read');
    Assert.AreEqual<Cardinal>(0, FlagsOf(LStore.LoadSetting('never.read')) and 4, 'the other key');
    Assert.AreEqual('secret one', LStore.LoadApiKey('k'));
    Assert.AreEqual('zw'#$00E9'i', LStore.LoadApiKey('never.read'));
    Assert.AreEqual(LBroken, LStore.LoadSetting('broken'), 'what cannot be decrypted is left alone');
    Assert.AreEqual('australiaeast', LStore.LoadSetting('s'));
    Assert.IsFalse(TFile.Exists(FFileName + '.new'));
  finally
    LStore.Free;
  end;
  LText := TFile.ReadAllText(FFileName);
  LStore := TScratchKeyStore.Create;
  try
    LStore.FileName := FFileName;
    Assert.AreEqual('secret one', LStore.LoadApiKey('k'));
    LStore.SaveApiKey('k2', 'new');
    Assert.AreEqual<Cardinal>(0, FlagsOf(LStore.LoadSetting('k2')) and 4, 'a new key');
    LStore.SaveApiKey('k2', '');
  finally
    LStore.Free;
  end;
  Assert.AreEqual(LText, TFile.ReadAllText(FFileName), 'converted once only');
end;

initialization
  TDUnitX.RegisterTestFixture(TImageProviderHttpTests);
  TDUnitX.RegisterTestFixture(TResponsesToolLoopTests);
  TDUnitX.RegisterTestFixture(TKeyStoreFileTests);

end.
