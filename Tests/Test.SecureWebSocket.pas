unit Test.SecureWebSocket;

// Checks that no API key goes to a server whose certificate is not trusted.
// A server on 127.0.0.1 with a certificate of its own plays the impostor.

interface

uses
  System.SysUtils,
  System.Classes,
  OverbyteIcsSslBase,
  OverbyteIcsHttpAppServer,
  OverbyteIcsWebSocketCli,
  OverbyteIcsWebSocketSrv,
  DUnitX.TestFramework,
  uBaseSpeechRecognition,
  uVoiceChat;

type
  [TestFixture]
  TSecureWebSocketTests = class
  private
    FCertificate: string;
    FContext: TSslContext;
    FServer: TSslHttpAppSrv;
    FRequests: Integer; // that got through the encryption
    FErrors: TStringList;
    procedure ClientConnect(Sender, AClient: TObject; AError: Word);
    procedure Handshake(AClient: THttpWSSrvConn; var AOK: Boolean; var AWelcome: string);
    procedure NoteSpeechError(const AMessage: string);
    procedure NoteChatError(Sender: TObject; const AMessage: string);
    function URL: string;
    procedure WaitFor(const ACondition: TFunc<Boolean>);
    procedure CheckRecogniser(AThread: TBaseSendThread);
    procedure CheckVoiceChat(AClass: TVoiceChatClass);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    // Without this the others could pass because the server does not work
    [Test] procedure The_Impostor_Fools_A_Plain_Socket;
    [Test] procedure Deepgram_Is_Not_Fooled;
    [Test] procedure AssemblyAI_Is_Not_Fooled;
    [Test] procedure OpenAI_Is_Not_Fooled;
    [Test] procedure RevAI_Is_Not_Fooled;
    [Test] procedure Voice_Chat_Is_Not_Fooled;
  end;

implementation

uses
  System.IOUtils,
  System.Diagnostics,
  OverbyteIcsSslX509Utils,
  uDeepGram.SpeechToText,
  uAssemblyAI.SpeechToText,
  uOpenAI.SpeechToText,
  uRevAI.SpeechToText,
  uVoiceChat.Gemini,
  uVoiceChat.OpenAI,
  uVoiceChat.XAI;

procedure TSecureWebSocketTests.Setup;
begin
  FRequests := 0;
  FErrors := TStringList.Create;
  FCertificate := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName + '.pem');
  CreateSelfSignCertEx(FCertificate, '127.0.0.1', nil);
  FContext := TSslContext.Create(nil);
  FContext.SslCertFile := FCertificate;
  FContext.SslPrivKeyFile := FCertificate;
  FServer := TSslHttpAppSrv.Create(nil);
  FServer.Addr := '127.0.0.1';
  FServer.Port := '0';
  FServer.ClientClass := THttpWSSrvConn;
  FServer.OnClientConnect := ClientConnect;
  FServer.SslContext := FContext;
  FServer.SslEnable := True;
  FServer.Start;
end;

procedure TSecureWebSocketTests.TearDown;
begin
  if Assigned(FServer) then
    FServer.Stop;
  FreeAndNil(FServer);
  FreeAndNil(FContext);
  if TFile.Exists(FCertificate) then
    TFile.Delete(FCertificate);
  FreeAndNil(FErrors);
end;

function TSecureWebSocketTests.URL: string;
begin
  Result := 'wss://127.0.0.1:' + FServer.WSocketServer.GetXPort + '/v1/listen';
end;

procedure TSecureWebSocketTests.ClientConnect(Sender, AClient: TObject; AError: Word);
begin
  (AClient as THttpWSSrvConn).OnWSHandshake := Handshake;
end;

procedure TSecureWebSocketTests.Handshake(AClient: THttpWSSrvConn; var AOK: Boolean; var AWelcome: string);
begin
  Inc(FRequests);
end;

procedure TSecureWebSocketTests.NoteSpeechError(const AMessage: string);
begin
  FErrors.Add(AMessage);
end;

procedure TSecureWebSocketTests.NoteChatError(Sender: TObject; const AMessage: string);
begin
  FErrors.Add(AMessage);
end;

procedure TSecureWebSocketTests.WaitFor(const ACondition: TFunc<Boolean>);
var
  LWatch: TStopwatch;
begin
  LWatch := TStopwatch.StartNew;
  while not ACondition() and (LWatch.ElapsedMilliseconds < 5000) do
  begin
    FServer.ProcessMessages;
    CheckSynchronize(1);
  end;
end;

procedure TSecureWebSocketTests.The_Impostor_Fools_A_Plain_Socket;
var
  LSocket: TSslWebSocketCli;
begin
  LSocket := TSslWebSocketCli.Create(nil);
  try
    LSocket.Connection := 'Upgrade';
    LSocket.WSConnect(URL, True);
    WaitFor(function: Boolean
      begin
        LSocket.ProcessMessages;
        Result := LSocket.IsWSConnected;
      end);
    Assert.IsTrue(LSocket.IsWSConnected, LSocket.ReasonPhrase);
    Assert.AreEqual(1, FRequests);
  finally
    LSocket.Free;
  end;
end;

procedure TSecureWebSocketTests.CheckRecogniser(AThread: TBaseSendThread);
var
  LAudio: TMemoryStream;
begin
  try
    AThread.OnError := NoteSpeechError;
    AThread.Start;
    LAudio := TMemoryStream.Create;
    LAudio.Size := 32000;
    AThread.Add(LAudio);
    WaitFor(function: Boolean
      begin
        Result := (FErrors.Count > 0) or (FRequests > 0);
      end);
    Assert.AreEqual(0, FRequests, 'the key was sent');
    Assert.Contains(FErrors.Text, 'certificate is not trusted');
  finally
    AThread.Free;
  end;
end;

procedure TSecureWebSocketTests.Deepgram_Is_Not_Fooled;
var
  LThread: TDeepGramSendThread;
begin
  LThread := TDeepGramSendThread.Create(True, 'test-key');
  LThread.URL := URL;
  CheckRecogniser(LThread);
end;

procedure TSecureWebSocketTests.AssemblyAI_Is_Not_Fooled;
var
  LThread: TAssemblyAiSendThread;
begin
  LThread := TAssemblyAiSendThread.Create(True, 'test-key');
  LThread.URL := URL;
  CheckRecogniser(LThread);
end;

procedure TSecureWebSocketTests.OpenAI_Is_Not_Fooled;
var
  LThread: TOpenAISendThread;
begin
  LThread := TOpenAISendThread.Create(True, 'test-key');
  LThread.URL := URL;
  CheckRecogniser(LThread);
end;

procedure TSecureWebSocketTests.RevAI_Is_Not_Fooled;
var
  LThread: TRevAiSendThread;
begin
  LThread := TRevAiSendThread.Create(True, 'test-key');
  LThread.URL := URL;
  CheckRecogniser(LThread);
end;

procedure TSecureWebSocketTests.CheckVoiceChat(AClass: TVoiceChatClass);
var
  LChat: TBaseVoiceChat;
begin
  FErrors.Clear;
  LChat := AClass.Create('test-key');
  try
    LChat.BaseURL := URL;
    LChat.OnError := NoteChatError;
    LChat.Connect;
    WaitFor(function: Boolean
      begin
        Result := (FErrors.Count > 0) or (FRequests > 0);
      end);
    Assert.AreEqual(0, FRequests, 'the key was sent');
    Assert.Contains(FErrors.Text, 'certificate is not trusted');
  finally
    LChat.Free;
  end;
end;

procedure TSecureWebSocketTests.Voice_Chat_Is_Not_Fooled;
begin
  CheckVoiceChat(TOpenAIVoiceChat);
  CheckVoiceChat(TXAIVoiceChat);
  CheckVoiceChat(TGeminiVoiceChat);
end;

initialization
  TDUnitX.RegisterTestFixture(TSecureWebSocketTests);

end.
