unit Test.ResponsesProviders;

// Checks Grok and Azure through the Responses API against the published
// documentation, read on 2026-12-27. TLocalServer plays the provider, so
// there is no network and no API key.
//
//   xAI    https://docs.grok.com/developers/rest-api-reference/inference/responses
//          https://docs.grok.com/developers/files/managing-files
//          https://docs.grok.com/developers/tools/function-calling
//   Azure  https://learn.microsoft.com/azure/foundry/openai/how-to/responses

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TResponsesProviderTests = class
  public
    [Test] procedure Grok_Uploads_A_Document_Once;
    [Test] procedure Grok_Takes_Addresses_But_Not_Office_Files;
    [Test] procedure Grok_Follow_Up_Has_No_Instructions;
    [Test] procedure Grok_Streamed_Call_Arrives_Whole;
    [Test] procedure Grok_Error_Text_Is_Reported;
    [Test] procedure Azure_Uses_Its_Own_Address_Key_And_Deployment;
    [Test] procedure Azure_Streams;
    [Test] procedure Azure_Calls_Functions;
    [Test] procedure Azure_Takes_PDF_Files_Only;
    [Test] procedure Azure_Error_Code_Is_Reported;
    [Test] procedure Unstored_Call_Sends_Everything_Back;
    [Test] procedure Unstored_Streamed_Call_Sends_Everything_Back;
    [Test] procedure Unstored_InputText_Is_Sent_Back;
    [Test] procedure Following_A_Stored_Response_Stores;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.NetEncoding,
  System.Generics.Collections,
  Test.LocalServer,
  uLLM,
  uLLM.OpenAI.Responses,
  uLLM.OpenAI.Responses.Types,
  uLLM.X.Ai.Responses,
  uLLM.Azure.Responses;

const
  PDF_TEXT = '%PDF-1.4 x';
  DONE = '{"id":"r2","object":"response","status":"completed","model":"m","output":[' +
    '{"type":"message","role":"assistant","content":[{"type":"output_text","text":"done","annotations":[]}]}]}';
  CALL_ITEM = '{"type":"function_call","call_id":"c1","name":"ping","arguments":"{\"a\":1}"}';
  CALL = '{"id":"r1","object":"response","status":"completed","model":"m","output":[' + CALL_ITEM + ']}';

type
  TBody = reference to procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>);

function Sse(const AEvent, AData: string): string;
begin
  Result := 'event: ' + AEvent + #10 + 'data: ' + AData + #10#10;
end;

function StreamedDone: string;
begin
  Result := Sse('response.output_text.delta', '{"delta":"done"}') +
    Sse('response.completed', '{"response":' + DONE + '}');
end;

// Gives AReplies in turn; uploads are answered separately
procedure Run(AAzure: Boolean; const AReplies: TArray<string>; const ABody: TBody; AStatusCode: Integer = 200);
var
  LServer: TLocalServer;
  LLLM: TOpenAIResponses;
  LMessages: TObjectList<TChatMessage>;
  LSystem: TChatMessage;
  LUser: TChatVisionMessage;
  LTurn: Integer;
begin
  LTurn := 0;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := AStatusCode;
      if ARequest = 'POST /v1/files' then
        Exit('{"id":"file_1","object":"file"}');
      Result := AReplies[LTurn];
      Inc(LTurn);
    end);
  if AAzure then
    LLLM := TAzureResponses.Create('azure-key', LServer.URL + '/', 'my-deployment')
  else
  begin
    LLLM := TXAIResponses.Create('k');
    LLLM.BaseURL := LServer.URL;
  end;
  LMessages := TObjectList<TChatMessage>.Create;
  try
    LSystem := TChatMessage.Create;
    LMessages.Add(LSystem);
    LSystem.Role := 'system';
    LSystem.Content := 'be brief';
    LUser := LLLM.CreateChatVisionMessage;
    LMessages.Add(LUser);
    LUser.Role := 'user';
    LUser.Content := 'go';
    ABody(LServer, LLLM, LMessages);
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure Attach(AMessages: TObjectList<TChatMessage>; const AName, AText: string);
var
  LStream: TStringStream;
begin
  LStream := TStringStream.Create(AText);
  try
    TChatVisionMessage(AMessages[1]).AddDocumentStream(LStream, AName);
  finally
    LStream.Free;
  end;
end;

procedure RegisterPing(ALLM: TBaseLLM; ACalls: TStrings);
begin
  ALLM.Functions.RegisterFunction('ping', 'Answers pong', TJSONObject.ParseJSONValue(
    '{"type":"object","properties":{"a":{"type":"integer"}},"required":["a"],"additionalProperties":false}') as TJSONObject,
    function(const AArgs: TJSONObject): string
    begin
      ACalls.Add(AArgs.ToJSON);
      Result := 'pong';
    end);
end;

function MessageOf(ALLM: TBaseLLM; AMessages: TObjectList<TChatMessage>): string;
var
  LSettings: TChatSettings;
begin
  Result := '';
  try
    ALLM.ChatCompletion(LSettings, AMessages);
  except
    on E: ELLMException do
      Result := E.ErrorType + '|' + E.Message;
  end;
end;

{ TResponsesProviderTests }

procedure TResponsesProviderTests.Grok_Uploads_A_Document_Once;
begin
  Run(False, [DONE, DONE],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LSettings: TChatSettings;
      LUpload: string;
    begin
      Attach(AMessages, 'a.pdf', PDF_TEXT);
      Assert.AreEqual('done', ALLM.ChatCompletion(LSettings, AMessages).Content);
      ALLM.ChatCompletion(LSettings, AMessages);
      Assert.AreEqual(1, AServer.CountOf('POST /v1/files'));
      Assert.AreEqual(2, AServer.CountOf('POST /v1/responses'));
      LUpload := AServer.Body(0);
      Assert.Contains(LUpload, PDF_TEXT);
      // xAI refuses an expiry that comes after the file
      Assert.IsTrue(LUpload.Contains('name="expires_after"'));
      Assert.IsTrue(LUpload.IndexOf('name="expires_after"') < LUpload.IndexOf('name="file"'));
      Assert.Contains(AServer.Body(1), '{"type":"input_file","file_id":"file_1"}');
      Assert.Contains(AServer.Body(1), '"model":"' + DEFAULT_MODEL_XAI + '"');
      Assert.Contains(AServer.Body(1), '"instructions":"be brief"');
    end);
end;

procedure TResponsesProviderTests.Grok_Takes_Addresses_But_Not_Office_Files;
begin
  Run(False, [DONE],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LSettings: TChatSettings;
    begin
      TChatVisionMessage(AMessages[1]).AddDocumentURL('https://example.com/a.pdf');
      ALLM.ChatCompletion(LSettings, AMessages);
      Assert.Contains(AServer.Body(0).Replace('\/', '/'),
        '{"type":"input_file","file_url":"https://example.com/a.pdf"}');
      Attach(AMessages, 'a.docx', 'x');
      Assert.Contains(MessageOf(ALLM, AMessages), 'Convert it to PDF');
    end);
end;

procedure TResponsesProviderTests.Grok_Follow_Up_Has_No_Instructions;
var
  LCalls: TStringList;
begin
  LCalls := TStringList.Create;
  try
    Run(False, [CALL, DONE],
      procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
      var
        LSettings: TChatSettings;
      begin
        RegisterPing(ALLM, LCalls);
        LSettings.store := True;
        Assert.AreEqual('done', ALLM.ChatCompletion(LSettings, AMessages).Content);
        Assert.AreEqual('{"a":1}', LCalls.Text.Trim);
        Assert.Contains(AServer.Body(1), '"previous_response_id":"r1"');
        Assert.Contains(AServer.Body(1), '{"type":"function_call_output","call_id":"c1","output":"pong"}');
        // They cannot be combined with previous_response_id
        Assert.DoesNotContain(AServer.Body(1), 'instructions');
      end);
  finally
    LCalls.Free;
  end;
end;

procedure TResponsesProviderTests.Grok_Streamed_Call_Arrives_Whole;
var
  LCalls: TStringList;
begin
  LCalls := TStringList.Create;
  try
    Run(False, [Sse('response.output_item.done', '{"item":' + CALL_ITEM + '}') +
      Sse('response.completed', '{"response":' + CALL + '}'), StreamedDone],
      procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
      var
        LSettings: TChatSettings;
      begin
        RegisterPing(ALLM, LCalls);
        LSettings.store := True;
        Assert.AreEqual('done', ALLM.ChatCompletionStream(LSettings, AMessages, nil).Content);
        Assert.AreEqual('{"a":1}', LCalls.Text.Trim); // once
        Assert.DoesNotContain(AServer.Body(1), 'instructions');
      end);
  finally
    LCalls.Free;
  end;
end;

procedure TResponsesProviderTests.Grok_Error_Text_Is_Reported;
begin
  Run(False, ['{"code":"invalid","error":"no such model"}'],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    begin
      Assert.Contains(MessageOf(ALLM, AMessages), 'no such model');
    end, 400);
end;

procedure CheckAzure(AServer: TLocalServer);
begin
  Assert.AreEqual('POST /openai/v1/responses', AServer.Request(0));
  Assert.AreEqual('azure-key', AServer.Header(0, 'api-key'));
  Assert.AreEqual('', AServer.Header(0, 'Authorization'));
  Assert.Contains(AServer.Body(0), '"model":"my-deployment"');
  Assert.DoesNotContain(AServer.Body(0), 'another-model');
end;

procedure TResponsesProviderTests.Azure_Uses_Its_Own_Address_Key_And_Deployment;
begin
  Run(True, [DONE],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LSettings: TChatSettings;
    begin
      LSettings.model := 'another-model';
      Assert.AreEqual('done', ALLM.ChatCompletion(LSettings, AMessages).Content);
      CheckAzure(AServer);
    end);
end;

procedure TResponsesProviderTests.Azure_Streams;
begin
  Run(True, [StreamedDone],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LSettings: TChatSettings;
    begin
      LSettings.model := 'another-model';
      Assert.AreEqual('done', ALLM.ChatCompletionStream(LSettings, AMessages, nil).Content);
      CheckAzure(AServer);
    end);
end;

procedure TResponsesProviderTests.Azure_Calls_Functions;
var
  LCalls: TStringList;
begin
  LCalls := TStringList.Create;
  try
    Run(True, [CALL, DONE],
      procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
      var
        LSettings: TChatSettings;
      begin
        RegisterPing(ALLM, LCalls);
        Assert.AreEqual('done', ALLM.ChatCompletion(LSettings, AMessages).Content);
        Assert.AreEqual(1, LCalls.Count);
        Assert.Contains(AServer.Body(1), '"instructions":"be brief"');
      end);
  finally
    LCalls.Free;
  end;
end;

procedure TResponsesProviderTests.Azure_Takes_PDF_Files_Only;
begin
  Run(True, [DONE],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LSettings: TChatSettings;
    begin
      Attach(AMessages, 'a.pdf', PDF_TEXT);
      ALLM.ChatCompletion(LSettings, AMessages);
      Assert.Contains(AServer.Body(0).Replace('\/', '/'),
        '{"type":"input_file","filename":"a.pdf","file_data":"data:application/pdf;base64,' +
        TNetEncoding.Base64String.Encode(PDF_TEXT) + '"}');
      Attach(AMessages, 'a.docx', 'x');
      Assert.Contains(MessageOf(ALLM, AMessages), 'Convert it to PDF');
    end);
end;

procedure TResponsesProviderTests.Azure_Error_Code_Is_Reported;
begin
  Run(True, ['{"error":{"code":"DeploymentNotFound","message":"no deployment"}}'],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LError: string;
    begin
      LError := MessageOf(ALLM, AMessages);
      Assert.Contains(LError, 'DeploymentNotFound|');
      Assert.Contains(LError, 'no deployment');
    end, 404);
end;

const
  // As the documentation has it: reasoning comes with its encrypted text, and
  // fields this code does not know have to survive too
  THOUGHT = '{"id":"rs_1","type":"reasoning","summary":[],"status":"completed","encrypted_content":"SECRET==","extra":{"x":1}}';
  THOUGHT_CALL = '{"id":"r1","object":"response","status":"completed","model":"m","output":[' + THOUGHT + ',' + CALL_ITEM + ']}';

procedure CheckUnstored(AServer: TLocalServer; ALLM: TOpenAIResponses; AStream: Boolean; AMessages: TObjectList<TChatMessage>);
var
  LSettings: TChatSettings;
  LCalls: TStringList;
  LAnswer: string;
begin
  LCalls := TStringList.Create;
  try
    RegisterPing(ALLM, LCalls);
    if AStream then
      LAnswer := ALLM.ChatCompletionStream(LSettings, AMessages, nil).Content
    else
      LAnswer := ALLM.ChatCompletion(LSettings, AMessages).Content;
    Assert.AreEqual('done', LAnswer);
    Assert.AreEqual(1, LCalls.Count);
    Assert.Contains(AServer.Body(0), '"store":false');
    Assert.Contains(AServer.Body(1), '"store":false');
    // Nothing was kept, so there is nothing to refer to
    Assert.DoesNotContain(AServer.Body(1), 'previous_response_id');
    Assert.Contains(AServer.Body(1), '"instructions":"be brief"');
    Assert.Contains(AServer.Body(1), '"text":"go"}]},' + THOUGHT + ',' + CALL_ITEM +
      ',{"type":"function_call_output","call_id":"c1","output":"pong"}]');
  finally
    LCalls.Free;
  end;
end;

procedure TResponsesProviderTests.Unstored_Call_Sends_Everything_Back;
var
  LAzure: Boolean;
begin
  for LAzure in [False, True] do
    Run(LAzure, [THOUGHT_CALL, DONE],
      procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
      begin
        CheckUnstored(AServer, ALLM, False, AMessages);
      end);
end;

procedure TResponsesProviderTests.Unstored_Streamed_Call_Sends_Everything_Back;
var
  LFirst: string;
begin
  // The items arrive one by one, or only in the last event
  for LFirst in [
    Sse('response.output_item.done', '{"item":' + THOUGHT + '}') +
      Sse('response.output_item.done', '{"item":' + CALL_ITEM + '}') +
      Sse('response.completed', '{"response":' + THOUGHT_CALL + '}'),
    Sse('response.output_item.added', '{"item":{"type":"function_call","name":"ping","call_id":"c1"}}') +
      Sse('response.function_call_arguments.delta', '{"delta":"{\"a\":1}"}') +
      Sse('response.function_call_arguments.done', '{}') +
      Sse('response.completed', '{"response":' + THOUGHT_CALL + '}')] do
    Run(False, [LFirst, StreamedDone],
      procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
      begin
        CheckUnstored(AServer, ALLM, True, AMessages);
      end);
end;

procedure TResponsesProviderTests.Unstored_InputText_Is_Sent_Back;
var
  LCalls: TStringList;
begin
  LCalls := TStringList.Create;
  try
    Run(True, [CALL, DONE],
      procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
      var
        LParams: TResponseCreateParams;
      begin
        RegisterPing(ALLM, LCalls);
        LParams := TResponseCreateParams.Create;
        try
          LParams.InputText := 'the question';
          LParams.Store := False;
          LParams.HasStore := True;
          ALLM.RunWithTools(LParams).Free;
        finally
          LParams.Free;
        end;
        Assert.Contains(AServer.Body(1), 'the question');
        Assert.Contains(AServer.Body(1), CALL_ITEM);
      end);
  finally
    LCalls.Free;
  end;
end;

procedure TResponsesProviderTests.Following_A_Stored_Response_Stores;
begin
  Run(True, [DONE],
    procedure(AServer: TLocalServer; ALLM: TOpenAIResponses; AMessages: TObjectList<TChatMessage>)
    var
      LSettings: TChatSettings;
    begin
      LSettings.PreviousResponseID := 'r0';
      ALLM.ChatCompletion(LSettings, AMessages);
      Assert.Contains(AServer.Body(0), '"store":true');
      Assert.Contains(AServer.Body(0), '"previous_response_id":"r0"');
    end);
end;

initialization
  TDUnitX.RegisterTestFixture(TResponsesProviderTests);

end.
