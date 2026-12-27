unit Test.Documents;

// Checks how documents are sent to each provider against the published
// documentation, read on 2026-12-27. No network and no API key.
//
//   OpenAI       https://developers.openai.com/api/docs/guides/file-inputs
//   Anthropic    https://platform.claude.com/docs/en/build-with-claude/pdf-support
//   Gemini       https://ai.google.dev/api/generate-content
//   Mistral      https://docs.mistral.ai/capabilities/document_ai/document_qna
//   OpenRouter   https://openrouter.ai/docs/guides/overview/multimodal/pdfs
//   DeepSeek     https://api-docs.deepseek.com/guides/document_parsing

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TDocumentTests = class
  public
    [Test] procedure Type_Comes_From_Name_And_Content;
    [Test] procedure Text_Is_Decoded;
    [Test] procedure Empty_File_Is_Refused;
    [Test] procedure Every_Provider_Takes_Text_Files;
    [Test] procedure Capability_Matches_The_Provider;
    [Test] procedure Providers_Without_Documents_Refuse_A_PDF;
    [Test] procedure OpenAI_Chat_Takes_PDF_Data_Only;
    [Test] procedure OpenRouter_Takes_PDF_Data_Only;
    [Test] procedure Responses_Takes_Files_And_Addresses;
    [Test] procedure Claude_Takes_PDF_And_Addresses;
    [Test] procedure Gemini_Takes_Files_And_Addresses;
    [Test] procedure Mistral_Takes_Files_And_Addresses;
    [Test] procedure DeepSeek_Uploads_A_Document_Once;
    [Test] procedure DeepSeek_Upload_Failure_Is_Reported;
    [Test] procedure Images_Are_Still_Images;
    [Test] procedure Chat_Component_Sends_Documents;
    [Test] procedure Refused_Document_Does_Not_Stay_In_The_History;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.JSON,
  System.NetEncoding,
  System.Generics.Collections,
  Test.LocalServer,
  Test.Intelligence.Mock,
  uLLM,
  uLLM.OpenAICompatible,
  uLLM.OpenAI,
  uLLM.OpenAI.Responses,
  uLLM.Azure,
  uLLM.Anthropic,
  uLLM.Google.Gemini,
  uLLM.Groq,
  uLLM.X.Ai,
  uLLM.Mistral,
  uLLM.DeepSeek,
  uLLM.OpenRouter,
  uLLM.HuggingFace,
  uLLM.Ollama,
  Intelligence.Types,
  Intelligence.Providers,
  Intelligence.Providers.Builtin,
  Intelligence.Connection,
  Intelligence.Chat;

const
  PDF_TEXT = '%PDF-1.4 x';
  PDF_LINK = 'https://example.com/a/report.pdf?v=2';
  DOCX_TYPE = 'application/vnd.openxmlformats-officedocument.wordprocessingml.document';

type
  TOpenCompatible = class(TOpenAICompatibleLLM);

  TOpenGemini = class(TGemini)
  public
    function Body(AMessages: TObjectList<TChatMessage>): TJSONObject;
  end;

  TLocalDeepSeek = class(TDeepSeek)
  public
    URL: string;
    function BaseURL: string; override;
  end;

  TSetup = reference to procedure(AMessage: TChatVisionMessage);

function TOpenGemini.Body(AMessages: TObjectList<TChatMessage>): TJSONObject;
var
  LSettings: TChatSettings;
begin
  Result := BuildJSONRequestBody(LSettings, AMessages);
end;

function TLocalDeepSeek.BaseURL: string;
begin
  Result := URL;
end;

function Base64(const AText: string): string;
begin
  Result := TNetEncoding.Base64String.Encode(AText);
end;

function DataURL(const AType, AText: string): string;
begin
  Result := 'data:' + AType + ';base64,' + Base64(AText);
end;

// Adds a document called AName holding AText
function Doc(const AName, AText: string): TSetup;
begin
  Result :=
    procedure(AMessage: TChatVisionMessage)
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
end;

function Link(const AURL: string): TSetup;
begin
  Result :=
    procedure(AMessage: TChatVisionMessage)
    begin
      AMessage.AddDocumentURL(AURL);
    end;
end;

function Messages(ALLM: TBaseLLM; const ASetup: TSetup): TObjectList<TChatMessage>;
var
  LMessage: TChatVisionMessage;
begin
  Result := TObjectList<TChatMessage>.Create;
  try
    LMessage := ALLM.CreateChatVisionMessage;
    Result.Add(LMessage);
    LMessage.Role := 'user';
    LMessage.Content := 'read it';
    ASetup(LMessage);
  except
    Result.Free;
    raise;
  end;
end;

// The request ALLM would send. Frees ALLM.
function BodyOf(ALLM: TBaseLLM; const ASetup: TSetup): string;
var
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LBody: TJSONObject;
begin
  LBody := nil;
  LMessages := nil;
  try
    LMessages := Messages(ALLM, ASetup);
    if ALLM is TOpenGemini then
      LBody := TOpenGemini(ALLM).Body(LMessages)
    else if ALLM is TAnthropic then
      LBody := LMessages[0].AsJSON
    else
      LBody := TOpenCompatible(ALLM).BuildRequestBodyJSON(LSettings, LMessages);
    Result := LBody.ToJSON.Replace('\/', '/');
  finally
    LBody.Free;
    LMessages.Free;
    ALLM.Free;
  end;
end;

function ResponsesBody(const ASetup: TSetup): string;
var
  LServer: TLocalServer;
  LLLM: TOpenAIResponses;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
begin
  LMessages := nil;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      Result := '{"id":"r1","object":"response","status":"completed","model":"m","output":[]}';
    end);
  LLLM := TOpenAIResponses.Create('k');
  try
    LLLM.BaseURL := LServer.URL;
    LMessages := Messages(LLLM, ASetup);
    LLLM.ChatCompletion(LSettings, LMessages);
    Result := LServer.Body(0).Replace('\/', '/');
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
end;

procedure Refused(ALLM: TBaseLLM; const ASetup: TSetup; const AReason: string);
var
  LMessage: string;
begin
  LMessage := '';
  try
    BodyOf(ALLM, ASetup);
  except
    on E: ELLMException do
      LMessage := E.Message;
  end;
  Assert.Contains(LMessage, AReason);
end;

{ TDocumentTests }

procedure TDocumentTests.Type_Comes_From_Name_And_Content;
begin
  Assert.AreEqual('application/pdf', DocumentMimeType('A.PDF'));
  Assert.AreEqual(DOCX_TYPE, DocumentMimeType('a.docx'));
  Assert.AreEqual('application/pdf', DocumentMimeType(PDF_LINK));
  // Many addresses do not tell
  Assert.AreEqual('', DocumentMimeType('https://arxiv.org/pdf/1805.04770'));
  // The content decides when the name does not
  Assert.AreEqual('application/pdf', DocumentMimeType('scan', TEncoding.UTF8.GetBytes(PDF_TEXT)));
  Assert.AreEqual('text/plain', DocumentMimeType('Unit1.pas', TEncoding.UTF8.GetBytes('unit Unit1;')));
  Assert.AreEqual('text/plain', DocumentMimeType('Unit1.pas', TBytes.Create($FF, $FE, $41, $00)));
  Assert.AreEqual('application/octet-stream', DocumentMimeType('a.dcu', TBytes.Create(1, 0, 2)));
end;

procedure CheckText(const ABytes: TBytes; const AExpected: string);
var
  LAttachment: TChatAttachment;
begin
  LAttachment := TChatAttachment.Create;
  try
    LAttachment.data := TNetEncoding.Base64String.EncodeBytesToString(ABytes);
    Assert.AreEqual(AExpected, LAttachment.AsText);
  finally
    LAttachment.Free;
  end;
end;

procedure TDocumentTests.Text_Is_Decoded;
const
  CAFE = 'caf'#$00E9;
begin
  CheckText(TEncoding.UTF8.GetBytes(CAFE), CAFE);
  CheckText(TEncoding.UTF8.GetPreamble + TEncoding.UTF8.GetBytes(CAFE), CAFE);
  CheckText(TEncoding.Unicode.GetPreamble + TEncoding.Unicode.GetBytes(CAFE), CAFE);
  CheckText(TEncoding.UTF8.GetPreamble, '');
  // An old file in the Windows character set is not valid UTF-8
  CheckText(TEncoding.ANSI.GetBytes(CAFE), CAFE);
end;

procedure TDocumentTests.Empty_File_Is_Refused;
begin
  Refused(TOpenAI.Create('k'), Doc('a.pdf', ''), 'a.pdf is empty');
end;

procedure TDocumentTests.Every_Provider_Takes_Text_Files;
var
  LNotes: TSetup;
  LBody: string;
begin
  LNotes := Doc('notes.md', 'buy milk');
  for LBody in [
    BodyOf(TOpenAI.Create('k'), LNotes),
    BodyOf(TMicrosoftOpenAI.Create('k', 'https://x', 'd'), LNotes),
    BodyOf(TAnthropic.Create('k'), LNotes),
    BodyOf(TOpenGemini.Create('k'), LNotes),
    BodyOf(TGroqLLM.Create('k'), LNotes),
    BodyOf(TXGrokAI.Create('k'), LNotes),
    BodyOf(TMistral.Create('k'), LNotes),
    BodyOf(TDeepSeek.Create('k'), LNotes),
    BodyOf(TOpenRouter.Create('k'), LNotes),
    BodyOf(THuggingFaceLLM.Create('k'), LNotes),
    BodyOf(TOllama.Create, LNotes),
    ResponsesBody(LNotes)] do
  begin
    Assert.Contains(LBody, '"text":"<document name=\"notes.md\">\r\nbuy milk\r\n</document>"');
    Assert.Contains(LBody, '"read it"');
  end;
end;

procedure TDocumentTests.Capability_Matches_The_Provider;
var
  LName: string;
  LInfo: TIntelligenceProviderInfo;
  LParams: TStringList;
  LLLM: TBaseLLM;
begin
  RegisterBuiltInProviders;
  LParams := TStringList.Create;
  try
    LParams.Values['Endpoint'] := 'https://example.com';
    LParams.Values['DeploymentId'] := 'd';
    for LName in TIntelligenceProviders.ChatProviderNames do
    begin
      if LName.StartsWith('Mock') then
        Continue;
      Assert.IsTrue(TIntelligenceProviders.TryGetProvider(LName, LInfo));
      LLLM := LInfo.ChatFactory('k', LParams);
      try
        Assert.AreEqual(LLLM.SupportsDocuments, icDocuments in LInfo.Capabilities, LName);
      finally
        LLLM.Free;
      end;
    end;
  finally
    LParams.Free;
  end;
end;

procedure TDocumentTests.Providers_Without_Documents_Refuse_A_PDF;
const
  REASON = 'Cannot send a.pdf: this provider only accepts plain text';
begin
  Refused(TGroqLLM.Create('k'), Doc('a.pdf', PDF_TEXT), REASON);
  Refused(TXGrokAI.Create('k'), Doc('a.pdf', PDF_TEXT), 'The XAIResponses provider accepts PDF');
  Refused(TMicrosoftOpenAI.Create('k', 'https://x', 'd'), Doc('a.pdf', PDF_TEXT), 'The AzureResponses provider accepts PDF');
  Refused(THuggingFaceLLM.Create('k'), Doc('a.pdf', PDF_TEXT), REASON);
  Refused(TOllama.Create, Doc('a.pdf', PDF_TEXT), REASON);
end;

procedure TDocumentTests.OpenAI_Chat_Takes_PDF_Data_Only;
begin
  Assert.Contains(BodyOf(TOpenAI.Create('k'), Doc('C:\docs\a.pdf', PDF_TEXT)),
    '{"type":"file","file":{"filename":"a.pdf","file_data":"' + DataURL('application/pdf', PDF_TEXT) + '"}}');
  Refused(TOpenAI.Create('k'), Doc('a.docx', 'x'), 'Responses API');
  Refused(TOpenAI.Create('k'), Link(PDF_LINK), 'not a web address');
end;

procedure TDocumentTests.OpenRouter_Takes_PDF_Data_Only;
begin
  Assert.Contains(BodyOf(TOpenRouter.Create('k'), Doc('a.pdf', PDF_TEXT)),
    '{"type":"file","file":{"filename":"a.pdf","file_data":"' + DataURL('application/pdf', PDF_TEXT) + '"}}');
  Refused(TOpenRouter.Create('k'), Doc('a.docx', 'x'), 'PDF and plain text');
  Refused(TOpenRouter.Create('k'), Link(PDF_LINK), 'not a web address');
end;

procedure TDocumentTests.Responses_Takes_Files_And_Addresses;
begin
  Assert.Contains(ResponsesBody(Doc('a.pdf', PDF_TEXT)),
    '{"type":"input_file","filename":"a.pdf","file_data":"' + DataURL('application/pdf', PDF_TEXT) + '"}');
  Assert.Contains(ResponsesBody(Doc('a.docx', 'x')),
    '{"type":"input_file","filename":"a.docx","file_data":"' + DataURL(DOCX_TYPE, 'x') + '"}');
  Assert.Contains(ResponsesBody(Link(PDF_LINK)), '{"type":"input_file","file_url":"' + PDF_LINK + '"}');
end;

procedure TDocumentTests.Claude_Takes_PDF_And_Addresses;
begin
  // Documents go before the question
  Assert.AreEqual('{"role":"user","content":[{"type":"document","title":"a.pdf","source":' +
    '{"type":"base64","media_type":"application/pdf","data":"' + Base64(PDF_TEXT) + '"}},' +
    '{"type":"text","text":"read it"}]}',
    BodyOf(TAnthropic.Create('k'), Doc('a.pdf', PDF_TEXT)));
  Assert.Contains(BodyOf(TAnthropic.Create('k'), Link('https://arxiv.org/pdf/1805.04770')),
    '{"type":"document","source":{"type":"url","url":"https://arxiv.org/pdf/1805.04770"}}');
  Refused(TAnthropic.Create('k'), Doc('a.docx', 'x'), 'Convert it to PDF');
  Refused(TAnthropic.Create('k'), Link('https://example.com/a.docx'), 'Convert it to PDF');
end;

procedure TDocumentTests.Gemini_Takes_Files_And_Addresses;
begin
  Assert.Contains(BodyOf(TOpenGemini.Create('k'), Doc('a.pdf', PDF_TEXT)),
    '{"inlineData":{"mimeType":"application/pdf","data":"' + Base64(PDF_TEXT) + '"}}');
  Assert.Contains(BodyOf(TOpenGemini.Create('k'), Link(PDF_LINK)),
    '{"fileData":{"mimeType":"application/pdf","fileUri":"' + PDF_LINK + '"}}');
  Refused(TOpenGemini.Create('k'), Doc('a.dcu', 'x'#0'y'), 'file type is not known');
end;

procedure TDocumentTests.Mistral_Takes_Files_And_Addresses;
begin
  Assert.Contains(BodyOf(TMistral.Create('k'), Doc('a.docx', 'x')),
    '{"type":"document_url","document_url":"' + DataURL(DOCX_TYPE, 'x') + '"}');
  Assert.Contains(BodyOf(TMistral.Create('k'), Link(PDF_LINK)),
    '{"type":"document_url","document_url":"' + PDF_LINK + '"}');
end;

procedure TDocumentTests.DeepSeek_Uploads_A_Document_Once;
var
  LServer: TLocalServer;
  LLLM: TLocalDeepSeek;
  LMessages: TObjectList<TChatMessage>;
  LSettings: TChatSettings;
  LUpload: string;
  LTurn: Integer;
begin
  LMessages := nil;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      if ARequest = 'POST /files' then
        Result := '{"id":"file-api-1","object":"file"}'
      else
        Result := '{"choices":[{"message":{"role":"assistant","content":"ok"},"finish_reason":"stop"}]}';
    end);
  LLLM := TLocalDeepSeek.Create('k');
  try
    LLLM.URL := LServer.URL;
    // The chat component makes new messages for every request
    for LTurn := 1 to 2 do
    begin
      FreeAndNil(LMessages);
      LMessages := Messages(LLLM, Doc('a.pdf', PDF_TEXT));
      Assert.AreEqual('ok', LLLM.ChatCompletion(LSettings, LMessages).Content);
    end;
    Assert.AreEqual(1, LServer.CountOf('POST /files'));
    Assert.AreEqual(2, LServer.CountOf('POST /chat/completions'));
    Assert.AreEqual('Bearer k', LServer.Header(0, 'Authorization'));

    LUpload := LServer.Body(0);
    Assert.Contains(LUpload, 'text_recognition');
    Assert.Contains(LUpload, 'expires_after[seconds]');
    Assert.Contains(LUpload, 'filename="a.pdf"');
    Assert.Contains(LUpload, PDF_TEXT);
    // DeepSeek needs the purpose before the file
    Assert.IsTrue(LUpload.IndexOf('name="purpose"') < LUpload.IndexOf('name="file"'));
    Assert.Contains(LServer.Body(2), '{"type":"file","file_id":"file-api-1"}');

    // Spreadsheets do not go through the document parser
    FreeAndNil(LMessages);
    LMessages := Messages(LLLM, Doc('a.xlsx', 'x'));
    LLLM.ChatCompletion(LSettings, LMessages);
    Assert.Contains(LServer.Body(3), 'user_data');
  finally
    LMessages.Free;
    LLLM.Free;
    LServer.Free;
  end;
  Refused(TDeepSeek.Create('k'), Link(PDF_LINK), 'not a web address');
end;

procedure TDocumentTests.DeepSeek_Upload_Failure_Is_Reported;
var
  LServer: TLocalServer;
  LLLM: TLocalDeepSeek;
begin
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 413;
      Result := '{"error":{"message":"file too large"}}';
    end);
  try
    LLLM := TLocalDeepSeek.Create('k');
    LLLM.URL := LServer.URL;
    Refused(LLLM, Doc('a.pdf', PDF_TEXT), 'Could not upload a.pdf: file too large');
  finally
    LServer.Free;
  end;
end;

procedure TDocumentTests.Images_Are_Still_Images;
begin
  Assert.Contains(BodyOf(TOpenAI.Create('k'),
    procedure(AMessage: TChatVisionMessage)
    begin
      AMessage.AddImageURL('https://example.com/a.png');
    end), '{"type":"image_url","image_url":{"url":"https://example.com/a.png"}}');
end;

procedure WithChat(const AProvider: string; const AProc: TProc<TIntelligenceChat>);
var
  LConnection: TIntelligenceConnection;
  LChat: TIntelligenceChat;
begin
  RegisterMockProviders;
  LConnection := TIntelligenceConnection.Create(nil);
  LChat := TIntelligenceChat.Create(nil);
  try
    LConnection.Provider := AProvider;
    LChat.Connection := LConnection;
    AProc(LChat);
  finally
    LChat.Free;
    LConnection.Free;
  end;
end;

procedure TDocumentTests.Chat_Component_Sends_Documents;
begin
  WithChat('Mock',
    procedure(AChat: TIntelligenceChat)
    var
      LFile: string;
    begin
      LFile := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.txt');
      TFile.WriteAllText(LFile, 'buy milk');
      try
        AChat.AddUserDocument(LFile);
      finally
        TFile.Delete(LFile);
      end;
      AChat.Ask('read it');
      Assert.AreEqual(TPath.GetFileName(LFile) + '|text/plain|buy milk', LastMockLLM.LastDocuments);
      // It stays part of the conversation, but is not attached again
      AChat.Ask('and now?');
      Assert.AreEqual(TPath.GetFileName(LFile) + '|text/plain|buy milk', LastMockLLM.LastDocuments);
    end);
end;

procedure TDocumentTests.Refused_Document_Does_Not_Stay_In_The_History;
begin
  WithChat('Mock',
    procedure(AChat: TIntelligenceChat)
    var
      LStream: TStringStream;
      LError: string;
    begin
      LStream := TStringStream.Create(PDF_TEXT);
      try
        AChat.AddUserDocument(LStream, 'a.pdf');
      finally
        LStream.Free;
      end;
      LError := '';
      try
        AChat.Ask('read it');
      except
        on E: ELLMException do
          LError := E.Message;
      end;
      Assert.Contains(LError, 'Cannot send a.pdf');
      Assert.AreEqual(0, Integer(AChat.History.Count));
      Assert.AreEqual('ECHO:hello', AChat.Ask('hello'));
    end);
end;

initialization
  TDUnitX.RegisterTestFixture(TDocumentTests);

end.
