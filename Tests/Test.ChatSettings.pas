unit Test.ChatSettings;

// Every chat setting has to reach the provider, or be named in the log with
// the reason it did not. Checked against the published documentation, read on
// 2026-12-27. No network and no API key.

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TChatSettingTests = class
  public
    [Test] procedure Every_Setting_Is_Sent_Or_Logged;
    [Test] procedure Unset_Settings_Are_Neither_Sent_Nor_Logged;
    [Test] procedure Temperature_Zero_Is_Sent;
    [Test] procedure Component_Settings_Reach_The_Request;
    [Test] procedure Settings_Use_The_Providers_Own_Names;
    [Test] procedure Claude_Takes_No_Sampling_Settings;
    [Test] procedure Gemini_Depends_On_The_Model;
    [Test] procedure Grok_And_OpenAI_Depend_On_The_Model;
    [Test] procedure DeepSeek_Depends_On_Thinking;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  Test.LocalServer,
  Intelligence.Chat,
  uLLM,
  uLLM.OpenAICompatible,
  uLLM.OpenAI,
  uLLM.Azure,
  uLLM.Groq,
  uLLM.X.Ai,
  uLLM.DeepSeek,
  uLLM.Mistral,
  uLLM.OpenRouter,
  uLLM.HuggingFace,
  uLLM.Ollama,
  uLLM.Anthropic,
  uLLM.Bedrock,
  uLLM.Google.Gemini,
  uLLM.OpenAI.Responses,
  uLLM.X.Ai.Responses,
  uLLM.Azure.Responses;

type
  TOpenCompatible = class(TOpenAICompatibleLLM);
  TOpenGemini = class(TGemini);

  TExpected = record
    Setting: TChatSetting;
    Name: string;   // in the log
    Marker: string; // in the request, whatever the provider calls it
  end;

const
  SETTINGS: array[0..10] of TExpected = (
    (Setting: csTemperature; Name: 'temperature'; Marker: ':0.25'),
    (Setting: csTopP; Name: 'top_p'; Marker: ':0.75'),
    (Setting: csTopK; Name: 'top_k'; Marker: ':41'),
    (Setting: csSeed; Name: 'seed'; Marker: ':1234'),
    (Setting: csN; Name: 'n'; Marker: '"n":3'),
    (Setting: csStop; Name: 'stop'; Marker: '["ZZSTOP"]'),
    (Setting: csPresencePenalty; Name: 'presence_penalty'; Marker: ':0.5'),
    (Setting: csFrequencyPenalty; Name: 'frequency_penalty'; Marker: ':1.5'),
    (Setting: csUser; Name: 'user'; Marker: '"zzuser"'),
    (Setting: csJsonMode; Name: 'json_mode'; Marker: 'json'),
    (Setting: csStore; Name: 'store'; Marker: '"store":true')
  );
  PROVIDERS: array[0..14] of string = ('Bedrock', 'OpenAI', 'OpenAIResponses', 'Azure', 'AzureResponses',
    'Anthropic', 'Gemini', 'Groq', 'XAI', 'XAIResponses', 'DeepSeek', 'Mistral', 'OpenRouter',
    'HuggingFace', 'Ollama');

function CreateLLM(const AProvider, AURL: string): TBaseLLM;
begin
  Result := nil;
  if AProvider = 'OpenAI' then Result := TOpenAI.Create('k')
  else if AProvider = 'Azure' then Result := TMicrosoftOpenAI.Create('k', AURL, 'gpt-5.4')
  else if AProvider = 'Groq' then Result := TGroqLLM.Create('k')
  else if AProvider = 'XAI' then Result := TXGrokAI.Create('k')
  else if AProvider = 'DeepSeek' then Result := TDeepSeek.Create('k')
  else if AProvider = 'Mistral' then Result := TMistral.Create('k')
  else if AProvider = 'OpenRouter' then Result := TOpenRouter.Create('k')
  else if AProvider = 'HuggingFace' then Result := THuggingFaceLLM.Create('k')
  else if AProvider = 'Ollama' then Result := TOllama.Create
  else if AProvider = 'Gemini' then Result := TGemini.Create('k')
  else if AProvider = 'Anthropic' then
  begin
    Result := TAnthropic.Create('k');
    TAnthropic(Result).BaseURL := AURL;
  end
  else if AProvider = 'Bedrock' then
  begin
    Result := TBedrock.Create('k');
    TBedrock(Result).BaseURL := AURL;
  end
  else if AProvider = 'OpenAIResponses' then Result := TOpenAIResponses.Create('k')
  else if AProvider = 'XAIResponses' then Result := TXAIResponses.Create('k')
  else if AProvider = 'AzureResponses' then Result := TAzureResponses.Create('k', AURL, 'gpt-5.4')
  else
    Assert.Fail(AProvider);
  if Result is TOpenAIResponses then
    TOpenAIResponses(Result).BaseURL := AURL;
end;

// The request AProvider would send, and the log
procedure Send(const AProvider: string; const ASettings: TChatSettings; out ABody, ALog: string;
  ATools: Boolean = False);
var
  LServer: TLocalServer;
  LLLM: TBaseLLM;
  LMessages: TObjectList<TChatMessage>;
  LMessage: TChatMessage;
  LJSON: TJSONObject;
  LLog: TStringList;
begin
  LJSON := nil;
  LLLM := nil;
  LLog := TStringList.Create;
  LMessages := TObjectList<TChatMessage>.Create;
  LServer := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := 400; // only the request matters
      Result := '{"error":{"message":"stop here"}}';
    end);
  try
    LMessage := TChatMessage.Create;
    LMessages.Add(LMessage);
    LMessage.Role := 'user';
    LMessage.Content := 'go';
    LLLM := CreateLLM(AProvider, LServer.URL);
    LLLM.OnLog :=
      procedure(AText: string)
      begin
        if AText.StartsWith('Setting ') then
          LLog.Add(AText);
      end;
    if ATools then
      LLLM.Functions.RegisterFunction('ping', 'Answers pong', TJSONObject.ParseJSONValue(
        '{"type":"object","properties":{},"additionalProperties":false}') as TJSONObject,
        function(const AArgs: TJSONObject): string
        begin
          Result := 'pong';
        end);

    if LLLM is TOpenAICompatibleLLM then
      LJSON := TOpenCompatible(LLLM).BuildRequestBodyJSON(ASettings, LMessages)
    else if LLLM is TGemini then
      LJSON := TOpenGemini(LLLM).BuildJSONRequestBody(ASettings, LMessages)
    else
    begin
      try
        LLLM.ChatCompletion(ASettings, LMessages);
      except
        on ELLMException do; // the 400
      end;
      ABody := LServer.Body(0);
    end;
    if Assigned(LJSON) then
      ABody := LJSON.ToJSON;
    ALog := LLog.Text;
  finally
    LJSON.Free;
    LLLM.Free;
    LServer.Free;
    LMessages.Free;
    LLog.Free;
  end;
end;

procedure SetAll(var ASettings: TChatSettings);
begin
  ASettings.temperature := 0.25;
  ASettings.top_p := 0.75;
  ASettings.top_k := 41;
  ASettings.seed := 1234;
  ASettings.n := 3;
  ASettings.stop := 'ZZSTOP';
  ASettings.presence_penalty := 0.5;
  ASettings.frequency_penalty := 1.5;
  ASettings.user := 'zzuser';
  ASettings.json_mode := True;
  ASettings.store := True;
end;

// The settings that were sent, such as 'temperature,top_p'
function Sent(const AProvider, AModel: string; ATools: Boolean = False): string;
var
  LSettings: TChatSettings;
  LBody, LLog: string;
  LItem: TExpected;
  LSent, LLogged: Boolean;
begin
  Result := '';
  SetAll(LSettings);
  LSettings.model := AModel;
  Send(AProvider, LSettings, LBody, LLog, ATools);
  Assert.IsTrue(LBody.Contains('go'), AProvider + ' made no request');
  for LItem in SETTINGS do
  begin
    LSent := LBody.Contains(LItem.Marker);
    LLogged := LLog.Contains('Setting ' + LItem.Name + ' was not sent: ');
    Assert.IsTrue(LSent xor LLogged, Format('%s %s: %s, sent %s, logged %s. %s',
      [AProvider, AModel, LItem.Name, BoolToStr(LSent, True), BoolToStr(LLogged, True), LBody]));
    if LSent then
      Result := Result + ',' + LItem.Name;
  end;
  Result := Result.Substring(1);
end;

{ TChatSettingTests }

procedure TChatSettingTests.Every_Setting_Is_Sent_Or_Logged;

  procedure Check(const AProvider, AExpected: string; const AModel: string = '');
  begin
    Assert.AreEqual(AExpected, Sent(AProvider, AModel), AProvider + ' ' + AModel);
  end;

const
  RESPONSES_API = 'temperature,top_p,user,json_mode,store';
begin
  Check('OpenAI', 'temperature,top_p,seed,n,presence_penalty,frequency_penalty,user,json_mode,store');
  Check('Azure', 'temperature,top_p,seed,n,presence_penalty,frequency_penalty,user,json_mode');
  Check('OpenAIResponses', RESPONSES_API);
  Check('AzureResponses', RESPONSES_API);
  Check('XAIResponses', 'temperature,top_p,top_k,user,json_mode,store');
  Check('Anthropic', 'stop,user');
  Check('Bedrock', 'stop');
  Check('Bedrock', 'temperature,top_p,top_k,stop', 'amazon.nova-lite-v1:0');
  Check('Bedrock', 'temperature,top_p,stop', 'openai.gpt-oss-120b-1:0');
  Check('Bedrock', 'stop', 'global.anthropic.claude-sonnet-5-6');
  Check('Gemini', 'seed,stop,json_mode');
  Check('Groq', 'temperature,top_p,seed,stop,user,json_mode');
  Check('XAI', 'temperature,top_p,seed,user,json_mode');
  Check('DeepSeek', 'top_p,stop,user,json_mode');
  Check('Mistral', 'temperature,top_p,top_k,seed,n,stop,presence_penalty,frequency_penalty,json_mode');
  Check('OpenRouter', 'temperature,top_p,top_k,seed,stop,presence_penalty,frequency_penalty,user,json_mode',
    'mistralai/mistral-small');
  Check('OpenRouter', 'top_k,seed,user,json_mode', 'openai/gpt-6-luna');
  Check('HuggingFace', 'temperature,top_p,seed,stop,presence_penalty,frequency_penalty,json_mode');
  Check('Ollama', 'temperature,top_p,seed,stop,presence_penalty,frequency_penalty,json_mode');
end;

procedure TChatSettingTests.Unset_Settings_Are_Neither_Sent_Nor_Logged;
var
  LProvider, LBody, LLog, LName: string;
  LSettings: TChatSettings;
begin
  for LProvider in PROVIDERS do
  begin
    Send(LProvider, LSettings, LBody, LLog);
    Assert.AreEqual('', LLog, LProvider);
    for LName in ['temperature', 'top_p', 'topP', 'top_k', 'topK', 'seed', '"n"', 'stop', 'penalty', 'Penalty', 'user_id'] do
      Assert.DoesNotContain(LBody, LName, LProvider);
    // These keep every answer unless told not to
    if LProvider.EndsWith('Responses') then
      Assert.Contains(LBody, '"store":false', LProvider)
    else
      Assert.DoesNotContain(LBody, 'store', LProvider);
  end;
end;

procedure TChatSettingTests.Temperature_Zero_Is_Sent;
var
  LSettings: TChatSettings;
  LBody, LLog: string;
begin
  LSettings.temperature := 0;
  Send('OpenAI', LSettings, LBody, LLog);
  Assert.Contains(LBody, '"temperature":0');
  Send('OpenAIResponses', LSettings, LBody, LLog);
  Assert.Contains(LBody, '"temperature":0');
  LSettings.model := 'gemini-2.5-flash';
  Send('Gemini', LSettings, LBody, LLog);
  Assert.Contains(LBody, '"temperature":0');
end;

procedure TChatSettingTests.Component_Settings_Reach_The_Request;
var
  LFrom, LChat: TIntelligenceChat;
  LSettings: TChatSettings;
  LStream: TMemoryStream;
begin
  LStream := nil;
  LChat := nil;
  LFrom := TIntelligenceChat.Create(nil);
  try
    LFrom.Settings.ApplyTo(LSettings);
    Assert.IsFalse(LSettings.IsSet(csTemperature), 'not set by default');

    // Through a form file, where only stored properties survive
    LFrom.Settings.Temperature := 0;
    LFrom.Settings.Stop := 'END';
    LFrom.Settings.PresencePenalty := 0.5;
    LFrom.Settings.FrequencyPenalty := -0.5;
    LStream := TMemoryStream.Create;
    LStream.WriteComponent(LFrom);
    LStream.Position := 0;
    LChat := TIntelligenceChat.Create(nil);
    LStream.ReadComponent(LChat);
    LFrom.Settings := LChat.Settings; // and through Assign
    LFrom.Settings.ApplyTo(LSettings);
    Assert.IsTrue(LSettings.IsSet(csTemperature));
    Assert.AreEqual(0.0, LSettings.temperature, 0.0);
    Assert.AreEqual('END', LSettings.stop);
    Assert.AreEqual(0.5, LSettings.presence_penalty, 0.0001);
    Assert.AreEqual(-0.5, LSettings.frequency_penalty, 0.0001);
  finally
    LStream.Free;
    LChat.Free;
    LFrom.Free;
  end;
end;

procedure TChatSettingTests.Settings_Use_The_Providers_Own_Names;
var
  LSettings: TChatSettings;
  LBody, LLog: string;
begin
  SetAll(LSettings);
  LSettings.model := 'gemini-2.5-flash';
  Send('Gemini', LSettings, LBody, LLog);
  Assert.Contains(LBody, '"stopSequences":["ZZSTOP"]');
  Assert.Contains(LBody, '"presencePenalty":0.5');
  Assert.Contains(LBody, '"frequencyPenalty":1.5');
  Assert.Contains(LBody, '"topK":41');
  LSettings.model := '';
  Send('Anthropic', LSettings, LBody, LLog);
  Assert.Contains(LBody, '"stop_sequences":["ZZSTOP"]');
  Send('Mistral', LSettings, LBody, LLog);
  Assert.Contains(LBody, '"random_seed":1234');
  Assert.Contains(LBody, '"stop":["ZZSTOP"]');
end;

procedure TChatSettingTests.Claude_Takes_No_Sampling_Settings;
var
  LModel: string;
begin
  // API version 2026-10-21 refuses them for the older models too
  for LModel in ['claude-haiku-4-5', 'claude-opus-4-6', 'claude-opus-4-7', 'claude-haiku-5-5'] do
    Assert.AreEqual('stop,user', Sent('Anthropic', LModel), LModel);
end;

procedure TChatSettingTests.Gemini_Depends_On_The_Model;
const
  REST = 'seed,stop,json_mode';
begin
  Assert.AreEqual('temperature,top_p,top_k,seed,stop,presence_penalty,frequency_penalty,json_mode',
    Sent('Gemini', 'gemini-2.5-flash'));
  Assert.AreEqual('temperature,top_p,top_k,' + REST, Sent('Gemini', 'models/gemini-3.5-flash'));
  Assert.AreEqual(REST, Sent('Gemini', 'models/gemini-3.6-flash'));
  Assert.AreEqual(REST, Sent('Gemini', 'gemini-4-neon'));
  Assert.AreEqual(REST, Sent('Gemini', 'gemini-flash-latest'));
end;

procedure TChatSettingTests.Grok_And_OpenAI_Depend_On_The_Model;
begin
  // As the models themselves answered on 2026-12-28
  Assert.AreEqual('temperature,top_p,seed,n,stop,user,json_mode', Sent('XAI', 'grok-4.20-0309-non-reasoning'));
  Assert.AreEqual('temperature,top_p,seed,n,user,json_mode', Sent('XAI', 'grok-4.5'));
  Assert.AreEqual('temperature,top_p,seed,user,json_mode', Sent('XAI', 'grok-4.7'));
  Assert.AreEqual('temperature,top_p,seed,n,stop,presence_penalty,frequency_penalty,user,json_mode,store',
    Sent('OpenAI', 'gpt-4.1-mini'));
  Assert.AreEqual('temperature,top_p,seed,n,presence_penalty,frequency_penalty,user,json_mode,store',
    Sent('OpenAI', 'gpt-5.4'));
  Assert.AreEqual('seed,n,user,json_mode,store', Sent('OpenAI', 'gpt-5.5'));
  Assert.AreEqual('seed,n,user,json_mode,store', Sent('OpenAI', 'gpt-6-luna'));
  Assert.AreEqual('user,json_mode,store', Sent('OpenAIResponses', 'gpt-6-luna'));
end;

procedure TChatSettingTests.DeepSeek_Depends_On_Thinking;
begin
  // Functions turn thinking off
  Assert.AreEqual('temperature,stop,user,json_mode', Sent('DeepSeek', 'deepseek-flash', True));
  Assert.AreEqual('stop,user,json_mode', Sent('DeepSeek', 'deepseek-v4-pro'));
  Assert.AreEqual('temperature,top_p,stop,user,json_mode', Sent('DeepSeek', 'deepseek-v4-pro', True));
end;

initialization
  TDUnitX.RegisterTestFixture(TChatSettingTests);

end.
