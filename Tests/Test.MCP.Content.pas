unit Test.MCP.Content;

// The resources and prompts of an MCP server, and how they get into a chat. The
// servers are played in this program: our own weather server, and scripts for
// what it does not have. No network and no API key.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  DUnitX.TestFramework,
  Test.LocalServer,
  Test.MCP.Client,
  WeatherService,
  MCP.Client,
  Intelligence.MCP,
  Intelligence.Connection,
  Intelligence.Chat;

type
  TWeatherServer = class(TWeatherMCPService)
  public
    function Process(const ARequest: string): string;
  end;

  [TestFixture]
  TMCPContentTests = class
  private
    FAnswers: TDictionary<string, string>; // the results, by method
    FOld: Boolean; // the server does not know the new revision
    FAsked: TStringList; // the requests, in order
    FHttp: TLocalServer;
    FConnection: TIntelligenceConnection;
    FChat: TIntelligenceChat;
    FServer: TIntelligenceMCPServer;
    FWeather: TWeatherServer;
    function Play(const AMethod: string; AMessage: TJSONObject; const AId: string): string;
    function PlayModel(const ARequest, ABody: string; var AStatus: Integer): string;
    procedure Use(const AProvider: string);
    procedure UseWeather(AOld: Boolean);
    procedure GivePrompt(const AMessages: string);
    procedure CheckFails(const AWork: TProc; const AMessage: string);
    function LastBody: string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Resources_Are_Listed_From_All_Pages;
    [Test] procedure Templates_Are_Listed;
    [Test] procedure Server_May_Leave_Out_Templates;
    [Test] procedure Server_Without_Them_Is_Not_Asked;
    [Test] procedure Text_And_Binary_Resources_Are_Read;
    [Test] procedure Missing_Resource_Is_An_Error;
    [Test] procedure Prompts_Are_Listed_With_Their_Arguments;
    [Test] procedure Arguments_Of_A_Prompt_Arrive;
    [Test] procedure Messages_Of_All_Kinds_Are_Read;
    [Test] procedure Request_For_Input_Is_An_Error;
    [Test] procedure Weather_Server_Can_Be_Used;
    [Test] procedure Old_Weather_Server_Can_Be_Used;
    [Test] procedure Closed_Server_Is_An_Error;
    [Test] procedure Every_Kind_Of_Provider_Gets_A_Text;
    [Test] procedure Pictures_And_PDFs_Are_Attached;
    [Test] procedure Unusual_Text_Is_Plain_Text;
    [Test] procedure All_Parts_Of_A_Resource_Are_Attached;
    [Test] procedure Empty_Resource_Is_An_Error;
    [Test] procedure Names_Hold_No_Folders;
    [Test] procedure Prompt_Becomes_One_Question;
    [Test] procedure Conversation_Goes_In_The_History;
    [Test] procedure Prompt_That_Ends_With_An_Answer;
    [Test] procedure Conversation_Needs_A_History;
    [Test] procedure Faulty_Prompt_Changes_Nothing;
    [Test] procedure Conversation_Kept_By_The_Provider_Is_Refused;
  end;

implementation

uses
  System.NetEncoding,
  uLLM,
  uLLM.Anthropic,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses;

const
  CAPABILITIES = '"capabilities":{"resources":{},"prompts":{}}';
  NONE = 'none';

type
  TKeys = class
    class procedure Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
  end;

class procedure TKeys.Resolve(Sender: TObject; const AKeyName: string; var AApiKey: string);
begin
  AApiKey := 'k';
end;

function TWeatherServer.Process(const ARequest: string): string;
begin
  ProcessRequest(ARequest, Result);
end;

{ TMCPContentTests }

procedure TMCPContentTests.Setup;
begin
  FOld := False;
  FAnswers := TDictionary<string, string>.Create;
  FAnswers.Add('server/discover', '{"resultType":"complete","supportedVersions":["2026-07-28"],' + CAPABILITIES + '}');
  FAnswers.Add('initialize', '{"protocolVersion":"2025-06-18",' + CAPABILITIES + ',"serverInfo":{"name":"Old","version":"1"}}');
  FAsked := TStringList.Create;
  FHttp := TLocalServer.Create(PlayModel);
  FConnection := TIntelligenceConnection.Create(nil);
  FChat := TIntelligenceChat.Create(nil);
  FChat.Connection := FConnection;
  FChat.Model := 'm';
  FServer := TIntelligenceMCPServer.Create(nil);
  FServer.Name := 'Server';
  FServer.OnCreateTransport :=
    function: TMCPTransport
    begin
      Result := TScriptTransport.Create(Play);
    end;
  Use('Ollama');
end;

procedure TMCPContentTests.TearDown;
begin
  FreeAndNil(FChat);
  FreeAndNil(FServer);
  CheckSynchronize;
  FreeAndNil(FConnection);
  FreeAndNil(FHttp);
  FreeAndNil(FWeather);
  FreeAndNil(FAsked);
  FreeAndNil(FAnswers);
end;

function TMCPContentTests.Play(const AMethod: string; AMessage: TJSONObject; const AId: string): string;
var
  LResult: string;
begin
  TMonitor.Enter(FAsked);
  try
    FAsked.Add(AMessage.ToJSON);
  finally
    TMonitor.Exit(FAsked);
  end;
  if FOld and (AMethod = 'server/discover') then
    Exit('{"jsonrpc":"2.0","id":' + AId + ',"error":{"code":-32601,"message":"no"}}');
  if Assigned(FWeather) then
    Exit(FWeather.Process(AMessage.ToJSON));
  if AId = '' then
    Exit('');
  // A second page is under the cursor
  if not FAnswers.TryGetValue(AMethod + AMessage.GetValue<string>('params.cursor', ''), LResult) then
    Exit('{"jsonrpc":"2.0","id":' + AId + ',"error":{"code":-32601,"message":"no ' + AMethod + '"}}');
  if LResult.StartsWith('-') then
    Result := '{"jsonrpc":"2.0","id":' + AId + ',"error":{"code":' + LResult + ',"message":"not found"}}'
  else
    Result := '{"jsonrpc":"2.0","id":' + AId + ',"result":' + LResult + '}';
end;

function TMCPContentTests.PlayModel(const ARequest, ABody: string; var AStatus: Integer): string;
begin
  if ARequest.Contains('/v1/messages') then
    Result := '{"content":[{"type":"text","text":"fine"}],"stop_reason":"end_turn","model":"m","id":"a"}'
  else if ARequest.Contains('generateContent') then
    Result := '{"candidates":[{"content":{"role":"model","parts":[{"text":"fine"}]},"finishReason":"STOP"}]}'
  else if ARequest.Contains('/responses') then
    Result := '{"id":"r","status":"completed","model":"m","output":[{"type":"message","id":"i","role":"assistant",' +
      '"status":"completed","content":[{"type":"output_text","text":"fine","annotations":[]}]}]}'
  else
    Result := '{"id":"a","model":"m","choices":[{"index":0,"finish_reason":"stop","message":' +
      '{"role":"assistant","content":"fine"}}]}';
end;

procedure TMCPContentTests.Use(const AProvider: string);
begin
  FConnection.Close;
  FConnection.Provider := AProvider;
  FConnection.OnResolveApiKey := TKeys.Resolve;
  if AProvider = 'Ollama' then
    FConnection.Params.Values['Endpoint'] := FHttp.URL;
  FConnection.Open;
  if FConnection.LLM is TAnthropic then
    TAnthropic(FConnection.LLM).BaseURL := FHttp.URL
  else if FConnection.LLM is TGemini then
    TGemini(FConnection.LLM).BaseURL := FHttp.URL
  else if FConnection.LLM is TOpenAIResponses then
    TOpenAIResponses(FConnection.LLM).BaseURL := FHttp.URL;
end;

procedure TMCPContentTests.CheckFails(const AWork: TProc; const AMessage: string);
begin
  try
    AWork();
  except
    on E: Exception do
    begin
      Assert.Contains(E.Message, AMessage);
      Exit;
    end;
  end;
  Assert.Fail('no error, but expected: ' + AMessage);
end;

// What the provider got
function TMCPContentTests.LastBody: string;
begin
  Result := FHttp.Body(FHttp.CountOf('') - 1);
end;

{ --- Resources --- }

procedure TMCPContentTests.Resources_Are_Listed_From_All_Pages;
var
  LList: TArray<TMCPResourceInfo>;
begin
  FAnswers.Add('resources/list', '{"resources":[{"uri":"file:///a.txt","name":"a.txt","title":"The A","description":"d",' +
    '"mimeType":"text/plain","size":5000000000},{"name":"has no address"}],"nextCursor":"p2"}');
  FAnswers.Add('resources/listp2', '{"resources":[{"uri":"file:///b","name":"b"}]}');
  FServer.Open;
  LList := FServer.ListResources;
  Assert.AreEqual(2, Integer(Length(LList)));
  Assert.AreEqual('file:///a.txt', LList[0].Uri);
  Assert.AreEqual('The A', LList[0].Caption);
  Assert.AreEqual('text/plain', LList[0].MimeType);
  Assert.AreEqual(Int64(5000000000), LList[0].Size);
  Assert.AreEqual('b', LList[1].Caption);
  Assert.AreEqual(Int64(-1), LList[1].Size);
end;

procedure TMCPContentTests.Templates_Are_Listed;
var
  LList: TArray<TMCPResourceTemplate>;
begin
  FAnswers.Add('resources/templates/list', '{"resourceTemplates":[{"uriTemplate":"file:///{path}","name":"Files","mimeType":"text/plain"}]}');
  FServer.Open;
  LList := FServer.ListResourceTemplates;
  Assert.AreEqual(1, Integer(Length(LList)));
  Assert.AreEqual('file:///{path}', LList[0].UriTemplate);
  Assert.AreEqual('Files', LList[0].Name);
end;

procedure TMCPContentTests.Server_May_Leave_Out_Templates;
begin
  FServer.Open;
  Assert.AreEqual(0, Integer(Length(FServer.ListResourceTemplates)));
  // Any other failure is told
  FAnswers.Add('resources/templates/list', '-32603');
  CheckFails(procedure begin FServer.ListResourceTemplates end, 'not found');
end;

procedure TMCPContentTests.Server_Without_Them_Is_Not_Asked;
begin
  FAnswers['server/discover'] := '{"resultType":"complete","supportedVersions":["2026-07-28"],"capabilities":{}}';
  FServer.Open;
  Assert.AreEqual(0, Integer(Length(FServer.ListResources)));
  Assert.AreEqual(0, Integer(Length(FServer.ListResourceTemplates)));
  Assert.AreEqual(0, Integer(Length(FServer.ListPrompts)));
  Assert.AreEqual(1, FAsked.Count);
end;

procedure TMCPContentTests.Text_And_Binary_Resources_Are_Read;
var
  LRead: TArray<TMCPContent>;
begin
  FAnswers.Add('resources/read', '{"contents":[{"uri":"file:///a","mimeType":"text/plain","text":"Z\u00fc"},' +
    '{"uri":"file:///b","blob":"AAEC"}]}');
  FServer.Open;
  LRead := FServer.ReadResource('file:///x');
  Assert.Contains(FAsked[FAsked.Count - 1], '"uri":"file:');
  Assert.AreEqual(2, Integer(Length(LRead)));
  Assert.AreEqual('Z' + #$00FC, LRead[0].Text);
  Assert.AreEqual('Z' + #$00FC, LRead[0].AsText);
  Assert.AreEqual(0, Integer(Length(LRead[0].Data)));
  Assert.AreEqual(3, Integer(Length(LRead[1].Data)));
  Assert.AreEqual(2, Integer(LRead[1].Data[2]));
  Assert.AreEqual('[file file:///b]', LRead[1].AsText);
end;

procedure TMCPContentTests.Missing_Resource_Is_An_Error;
begin
  FAnswers.Add('resources/read', '-32602');
  FServer.Open;
  CheckFails(procedure begin FServer.ReadResource('file:///x') end, 'not found');
  CheckFails(procedure begin FServer.AddResourceTo(FChat, 'file:///x') end, 'not found');
end;

{ --- Prompts --- }

procedure TMCPContentTests.Prompts_Are_Listed_With_Their_Arguments;
var
  LList: TArray<TMCPPromptInfo>;
begin
  FAnswers.Add('prompts/list', '{"prompts":[{"name":"review","title":"Review code","description":"d","arguments":' +
    '[{"name":"code","description":"The code","required":true},{"name":"style"}]},{"name":"plain"}]}');
  FServer.Open;
  LList := FServer.ListPrompts;
  Assert.AreEqual(2, Integer(Length(LList)));
  Assert.AreEqual('Review code', LList[0].Caption);
  Assert.AreEqual(2, Integer(Length(LList[0].Arguments)));
  Assert.AreEqual('The code', LList[0].Arguments[0].Description);
  Assert.IsTrue(LList[0].Arguments[0].Required);
  Assert.IsFalse(LList[0].Arguments[1].Required);
  Assert.AreEqual('plain', LList[1].Caption);
  Assert.AreEqual(0, Integer(Length(LList[1].Arguments)));
end;

procedure TMCPContentTests.GivePrompt(const AMessages: string);
begin
  FAnswers.AddOrSetValue('prompts/get', '{"description":"d","messages":[' + AMessages + ']}');
end;

procedure TMCPContentTests.Arguments_Of_A_Prompt_Arrive;
var
  LRequest: TJSONValue;
begin
  GivePrompt('{"role":"user","content":{"type":"text","text":"t"}}');
  FServer.Open;
  Assert.AreEqual('d', FServer.GetPrompt('p', ['code=a = b' + #10 + 'c', 'style=']).Description);
  LRequest := TJSONObject.ParseJSONValue(FAsked[FAsked.Count - 1]);
  try
    Assert.AreEqual('p', LRequest.GetValue<string>('params.name'));
    Assert.AreEqual('a = b' + #10 + 'c', LRequest.GetValue<string>('params.arguments.code'));
    Assert.AreEqual('', LRequest.GetValue<string>('params.arguments.style', NONE));
  finally
    LRequest.Free;
  end;
  CheckFails(procedure begin FServer.GetPrompt('p', ['code']) end, 'Name=value');
end;

procedure TMCPContentTests.Messages_Of_All_Kinds_Are_Read;
var
  LMessages: TArray<TMCPPromptMessage>;
begin
  GivePrompt('{"role":"user","content":{"type":"text","text":"t"}},' +
    '{"role":"assistant","content":{"type":"image","data":"AAEC","mimeType":"image/png"}},' +
    '{"role":"user","content":{"type":"audio","data":"AAEC","mimeType":"audio/wav"}},' +
    '{"role":"user","content":{"type":"resource","resource":{"uri":"file:///a","text":"inside"}}},' +
    '{"role":"user","content":{"type":"resource_link","uri":"file:///b","name":"B"}},' +
    '{"role":"user","content":{"type":"smell"}}');
  FServer.Open;
  LMessages := FServer.GetPrompt('p').Messages;
  Assert.AreEqual(6, Integer(Length(LMessages)));
  Assert.AreEqual('t', LMessages[0].Content.Text);
  Assert.AreEqual('assistant', LMessages[1].Role);
  Assert.IsTrue(LMessages[1].Content.Kind = mckImage);
  Assert.AreEqual(3, Integer(Length(LMessages[1].Content.Data)));
  Assert.IsTrue(LMessages[2].Content.Kind = mckAudio);
  Assert.IsTrue(LMessages[3].Content.Kind = mckFile);
  Assert.AreEqual('inside', LMessages[3].Content.Text);
  Assert.AreEqual('[link file:///b B]', LMessages[4].Content.AsText);
  Assert.IsTrue(LMessages[5].Content.Kind = mckOther);
end;

procedure TMCPContentTests.Request_For_Input_Is_An_Error;
begin
  FAnswers.Add('prompts/get', '{"resultType":"input_required","inputRequests":{}}');
  FAnswers.Add('resources/read', '{"resultType":"input_required","inputRequests":{}}');
  FServer.Open;
  CheckFails(procedure begin FServer.GetPrompt('p') end, 'asks for more input');
  CheckFails(procedure begin FServer.ReadResource('x') end, 'asks for more input');
end;

{ --- Our own server --- }

procedure TMCPContentTests.UseWeather(AOld: Boolean);
var
  LResources: TArray<TMCPResourceInfo>;
  LPrompts: TArray<TMCPPromptInfo>;
  LQuestion: string;
begin
  FOld := AOld;
  FWeather := TWeatherServer.Create('k');
  FServer.Open;
  Assert.AreEqual(AOld, FServer.ProtocolVersion <> '2026-07-28');
  LResources := FServer.ListResources;
  Assert.AreEqual(3, Integer(Length(LResources)));
  Assert.AreEqual('Weather Data Sources', LResources[0].Caption);
  Assert.Contains(FServer.ReadResource(LResources[0].Uri)[0].Text, 'sources of weather data');
  CheckFails(procedure begin FServer.ReadResource('x:///nope') end, 'not found');
  Assert.AreEqual(0, Integer(Length(FServer.ListResourceTemplates)));

  LPrompts := FServer.ListPrompts;
  Assert.AreEqual(3, Integer(Length(LPrompts)));
  Assert.AreEqual('location', LPrompts[0].Arguments[0].Name);
  Assert.IsTrue(LPrompts[0].Arguments[0].Required);
  CheckFails(procedure begin FServer.GetPrompt(LPrompts[0].Name, ['location=Bendigo']) end, 'temperature');
  LQuestion := FServer.PreparePrompt(FChat, LPrompts[0].Name,
    ['location=Bendigo', 'temperature=21', 'condition=Sunny', 'humidity=40', 'wind_speed=12']);
  Assert.Contains(LQuestion, 'forecast for Bendigo');
  FServer.AddResourceTo(FChat, LResources[0].Uri);
  Assert.AreEqual('fine', FChat.Ask(LQuestion));
  Assert.Contains(LastBody, 'Bendigo');
  Assert.Contains(LastBody, 'sources of weather data');
end;

procedure TMCPContentTests.Weather_Server_Can_Be_Used;
begin
  UseWeather(False);
end;

procedure TMCPContentTests.Old_Weather_Server_Can_Be_Used;
begin
  UseWeather(True);
end;

procedure TMCPContentTests.Closed_Server_Is_An_Error;
begin
  CheckFails(procedure begin FServer.ListResources end, 'not open');
  CheckFails(procedure begin FServer.PreparePrompt(FChat, 'p') end, 'not open');
end;

{ --- In a chat --- }

procedure TMCPContentTests.Every_Kind_Of_Provider_Gets_A_Text;
var
  LProvider: string;
begin
  FAnswers.Add('resources/read', '{"contents":[{"uri":"file:///notes/to%20do.md","mimeType":"text/markdown; charset=utf-8","text":"buy milk"}]}');
  FServer.Open;
  for LProvider in ['Ollama', 'Anthropic', 'Gemini', 'OpenAIResponses'] do
  begin
    Use(LProvider);
    FChat.ClearHistory;
    FServer.AddResourceTo(FChat, 'file:///notes/to%20do.md');
    Assert.AreEqual('fine', FChat.Ask('what?'), LProvider);
    Assert.Contains(LastBody, 'to do.md', LProvider);
    Assert.Contains(LastBody, 'what?', LProvider);
    Assert.IsTrue(LastBody.Contains('buy milk') or
      LastBody.Contains(TNetEncoding.Base64String.Encode('buy milk')), LProvider);
  end;
end;

procedure TMCPContentTests.Pictures_And_PDFs_Are_Attached;
var
  LAttachments: TArray<TIntelligenceAttachment>;
begin
  Use('Anthropic');
  FAnswers.Add('resources/read', '{"contents":[{"uri":"x:///cat.jpg","mimeType":"image/jpeg","blob":"AAEC"},' +
    '{"uri":"x:///report","mimeType":"application/octet-stream","blob":"' +
    TNetEncoding.Base64String.Encode('%PDF-1.4') + '"}]}');
  FServer.Open;
  FServer.AddResourceTo(FChat, 'x:///all');
  FChat.Ask('what?');
  LAttachments := FChat.History[0].Attachments;
  Assert.AreEqual(2, Integer(Length(LAttachments)));
  Assert.IsTrue(LAttachments[0].Kind = cakImage);
  Assert.AreEqual('image/jpeg', LAttachments[0].MimeType);
  Assert.AreEqual('AAEC', LAttachments[0].Data);
  Assert.IsTrue(LAttachments[1].Kind = cakDocument);
  Assert.AreEqual('application/pdf', LAttachments[1].MimeType);
  Assert.AreEqual('report.pdf', LAttachments[1].FileName);
  Assert.Contains(LastBody, '"type":"image"');
  Assert.Contains(LastBody, '"type":"document"');
end;

procedure TMCPContentTests.Unusual_Text_Is_Plain_Text;
begin
  FAnswers.Add('resources/read', '{"contents":[{"uri":"x:///a.ts","mimeType":"application/typescript","text":"let a"}]}');
  FServer.Open;
  FServer.AddResourceTo(FChat, 'x:///a.ts');
  FChat.Ask('what?');
  Assert.AreEqual('text/plain', FChat.History[0].Attachments[0].MimeType);
  Assert.Contains(LastBody, 'let a');
end;

procedure TMCPContentTests.All_Parts_Of_A_Resource_Are_Attached;
begin
  FAnswers.Add('resources/read', '{"contents":[{"uri":"x:///d/a","text":"first"},{"uri":"x:///d/b","text":"second"}]}');
  FServer.Open;
  FServer.AddResourceTo(FChat, 'x:///d');
  FChat.Ask('what?');
  Assert.Contains(LastBody, 'first');
  Assert.Contains(LastBody, 'second');
  // Only with that question
  Assert.AreEqual(2, Integer(Length(FChat.History[0].Attachments)));
  FChat.Ask('and?');
  Assert.AreEqual(0, Integer(Length(FChat.History.Last.Attachments)));
end;

procedure TMCPContentTests.Empty_Resource_Is_An_Error;
begin
  FAnswers.Add('resources/read', '{"contents":[]}');
  FServer.Open;
  CheckFails(procedure begin FServer.AddResourceTo(FChat, 'x:///a') end, 'nothing in the resource');
  // One of several that is empty does not leave the others behind
  FAnswers['resources/read'] := '{"contents":[{"uri":"x:///a","text":"first"},{"uri":"x:///b","text":""}]}';
  CheckFails(procedure begin FServer.AddResourceTo(FChat, 'x:///a') end, 'empty');
  FChat.Ask('what?');
  Assert.DoesNotContain(LastBody, 'first');
end;

procedure TMCPContentTests.Names_Hold_No_Folders;
var
  LCase: string;
  LPair: TArray<string>;
begin
  FServer.Open;
  for LCase in ['https://e.com/docs/?a=b/c docs', 'file:///c:/a/..%2F..%2Fb%5Cc.txt .._.._b_c.txt',
    'x:// x_', '50% 50%'] do
  begin
    LPair := LCase.Split([' ']);
    FAnswers.AddOrSetValue('resources/read', '{"contents":[{"uri":"' + LPair[0] + '","text":"t"}]}');
    FChat.ClearHistory;
    FServer.AddResourceTo(FChat, LPair[0]);
    FChat.Ask('what?');
    Assert.AreEqual(LPair[1], FChat.History[0].Attachments[0].FileName, LPair[0]);
  end;
end;

procedure TMCPContentTests.Prompt_Becomes_One_Question;
var
  LQuestion: string;
begin
  GivePrompt('{"role":"user","content":{"type":"resource","resource":{"uri":"x:///a.txt","text":"inside"}}},' +
    '{"role":"user","content":{"type":"text","text":"Review this"}},' +
    '{"role":"user","content":{"type":"text","text":"Be kind"}},' +
    '{"role":"user","content":{"type":"resource_link","uri":"x:///b","name":"B"}}');
  FServer.Open;
  LQuestion := FServer.PreparePrompt(FChat, 'p');
  Assert.AreEqual(string.Join(sLineBreak + sLineBreak, ['Review this', 'Be kind', '[link x:///b B]']), LQuestion);
  Assert.AreEqual(0, Integer(FChat.History.Count));
  FChat.Ask(LQuestion);
  Assert.AreEqual(2, Integer(FChat.History.Count));
  Assert.Contains(LastBody, 'inside');
  Assert.Contains(LastBody, 'Review this');
end;

procedure TMCPContentTests.Conversation_Goes_In_The_History;
var
  LProvider: string;
begin
  GivePrompt('{"role":"user","content":{"type":"image","data":"AAEC","mimeType":"image/png"}},' +
    '{"role":"user","content":{"type":"text","text":"What is it?"}},' +
    '{"role":"assistant","content":{"type":"text","text":"A cat"}},' +
    '{"role":"user","content":{"type":"image","data":"AAED","mimeType":"image/png"}},' +
    '{"role":"user","content":{"type":"text","text":"And this?"}}');
  FServer.Open;
  for LProvider in ['Ollama', 'Anthropic', 'Gemini', 'OpenAIResponses'] do
  begin
    Use(LProvider);
    FChat.ClearHistory;
    Assert.AreEqual('fine', FChat.Ask(FServer.PreparePrompt(FChat, 'p')), LProvider);
    Assert.AreEqual(4, Integer(FChat.History.Count), LProvider);
    Assert.AreEqual('What is it?', FChat.History[0].Content);
    Assert.AreEqual('AAEC', FChat.History[0].Attachments[0].Data);
    Assert.AreEqual('assistant', FChat.History[1].Role);
    Assert.AreEqual('AAED', FChat.History[2].Attachments[0].Data);
    Assert.Contains(LastBody, 'AAEC', LProvider);
    Assert.Contains(LastBody, 'A cat', LProvider);
    Assert.Contains(LastBody, 'AAED', LProvider);
  end;
end;

procedure TMCPContentTests.Prompt_That_Ends_With_An_Answer;
begin
  GivePrompt('{"role":"user","content":{"type":"text","text":"Help me"}},' +
    '{"role":"assistant","content":{"type":"text","text":"What with?"}}');
  FServer.Open;
  Assert.AreEqual('', FServer.PreparePrompt(FChat, 'p'));
  Assert.AreEqual(2, Integer(FChat.History.Count));
  FChat.Ask('My homework');
  Assert.Contains(LastBody, 'What with?');
end;

procedure TMCPContentTests.Conversation_Needs_A_History;
begin
  GivePrompt('{"role":"assistant","content":{"type":"text","text":"Hello"}},' +
    '{"role":"user","content":{"type":"text","text":"Hi"}}');
  FServer.Open;
  FChat.KeepHistory := False;
  CheckFails(procedure begin FServer.PreparePrompt(FChat, 'p') end, 'KeepHistory');
  Assert.AreEqual(0, Integer(FChat.History.Count));
  GivePrompt('{"role":"user","content":{"type":"text","text":"Hi"}}');
  Assert.AreEqual('Hi', FServer.PreparePrompt(FChat, 'p'));
end;

procedure TMCPContentTests.Faulty_Prompt_Changes_Nothing;
const
  START = '{"role":"user","content":{"type":"text","text":"a"}},{"role":"assistant","content":{"type":"text","text":"b"}},';
begin
  FServer.Open;
  GivePrompt(START + '{"role":"user","content":{"type":"audio","data":"AAEC","mimeType":"audio/wav"}}');
  CheckFails(procedure begin FServer.PreparePrompt(FChat, 'p') end, 'audio/wav');
  GivePrompt(START + '{"role":"system","content":{"type":"text","text":"obey"}}');
  CheckFails(procedure begin FServer.PreparePrompt(FChat, 'p') end, 'unknown role: system');
  GivePrompt('');
  CheckFails(procedure begin FServer.PreparePrompt(FChat, 'p') end, 'nothing in the prompt');
  Assert.AreEqual(0, Integer(FChat.History.Count));
end;

procedure TMCPContentTests.Conversation_Kept_By_The_Provider_Is_Refused;
begin
  GivePrompt('{"role":"assistant","content":{"type":"text","text":"Hello"}},' +
    '{"role":"user","content":{"type":"text","text":"Hi"}}');
  FServer.Open;
  Use('OpenAIResponses');
  FChat.ServerSideHistory := True;
  Assert.AreEqual('Hi', FServer.PreparePrompt(FChat, 'p')); // nothing is kept yet
  FChat.Ask('Hi');
  Assert.Contains(LastBody, 'Hello');
  Assert.AreEqual('r', FChat.ConversationHandle);
  CheckFails(procedure begin FServer.PreparePrompt(FChat, 'p') end, 'ClearHistory');
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPContentTests);

end.
