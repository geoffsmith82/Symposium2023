unit uVoiceChat.Gemini;

// The Gemini Live API: https://ai.google.dev/api/live
// It differs from the OpenAI Realtime protocol in ways that matter here:
// - turns have no ids, so they are numbered here
// - what the user said can be written down at any time, even after the answer
// - there is no way to say how much of an answer was heard

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  uVoiceChat;

type
  TGeminiVoiceChat = class(TBaseVoiceChat)
  private
    FTurnCount: Integer;
    FReply: string; // the last answer
    FReplying: Boolean; // it is not complete yet
    FReplyText: string;
    FUserTurn: string; // '' when the user has not said anything new
    FUserText: string;
    FAnswered: Boolean; // an answer has begun since FUserTurn did
    procedure SendObject(AObject: TJSONObject);
    procedure BeginUserTurn;
    procedure EndUserTurn;
    procedure BeginReply;
    procedure EndReply;
    procedure ContentReceived(AContent: TJSONObject);
    procedure CallReceived(ACall: TJSONObject);
    procedure CallsCancelled(ACancellation: TJSONObject);
  protected
    function ConnectURL: string; override;
    procedure AddHeaders(AHeaders: TStrings); override;
    function SessionMessage: string; override;
    function AudioMessage(const AData: TBytes): string; override;
    procedure HandleMessage(const AMessage: string); override;
    procedure DoSendText(const AText: string); override;
    procedure CancelReply; override;
    function CurrentReply: string; override;
    procedure Truncate(const AItemId: string; AHeardMs: Integer); override;
    procedure ResetConversation; override;
    procedure FunctionsDone(const ACalls: TArray<TVoiceCall>); override;
  public
    class function ProviderName: string; override;
    class function DefaultBaseURL: string; override;
    class function Models: TArray<string>; override;
    class function Voices: TArray<string>; override;
    class function SampleRates: TArray<Integer>; override;
  end;

implementation

uses
  System.NetEncoding;

class function TGeminiVoiceChat.ProviderName: string;
begin
  Result := 'Google Gemini';
end;

class function TGeminiVoiceChat.DefaultBaseURL: string;
begin
  Result := 'wss://generativelanguage.googleapis.com/ws/' +
    'google.ai.generativelanguage.v1beta.GenerativeService.BidiGenerateContent';
end;

// gemini-live-duplex-1 is not one of these: it uses another protocol
class function TGeminiVoiceChat.Models: TArray<string>;
begin
  Result := ['gemini-live-1', 'gemini-4-live', 'gemini-3.8-live'];
end;

class function TGeminiVoiceChat.Voices: TArray<string>;
begin
  Result := ['Zephyr', 'Puck', 'Charon', 'Kore', 'Fenrir', 'Leda', 'Orus', 'Aoede', 'Callirrhoe', 'Autonoe',
    'Enceladus', 'Iapetus', 'Umbriel', 'Algieba', 'Despina', 'Erinome', 'Algenib', 'Rasalgethi', 'Laomedeia',
    'Achernar', 'Alnilam', 'Schedar', 'Gacrux', 'Pulcherrima', 'Achird', 'Zubenelgenubi', 'Vindemiatrix',
    'Sadachbia', 'Sadaltager', 'Sulafat'];
end;

// Answers always come at this rate; the microphone may use any
class function TGeminiVoiceChat.SampleRates: TArray<Integer>;
begin
  Result := [24000];
end;

procedure TGeminiVoiceChat.ResetConversation;
begin
  inherited;
  FTurnCount := 0;
  FReply := '';
  FReplying := False;
  FReplyText := '';
  FUserTurn := '';
  FUserText := '';
  FAnswered := False;
end;

function TGeminiVoiceChat.ConnectURL: string;
begin
  Result := BaseURL;
end;

// Not in the URL, as in Google's examples: URLs end up in logs
procedure TGeminiVoiceChat.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('x-goog-api-key: ' + ApiKey);
end;

procedure TGeminiVoiceChat.SendObject(AObject: TJSONObject);
begin
  try
    Send(AObject.ToJSON);
  finally
    AObject.Free;
  end;
end;

function Wrap(const AName: string; AValue: TJSONValue): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair(AName, AValue);
end;

function OneItem(AValue: TJSONValue): TJSONArray;
begin
  Result := TJSONArray.Create;
  Result.AddElement(AValue);
end;

function TGeminiVoiceChat.SessionMessage: string;
var
  LMessage, LSetup, LGeneration, LFunction, LDeclaration: TJSONObject;
  LRegistered, LDeclarations: TJSONArray;
  LItem: TJSONValue;
begin
  LSetup := TJSONObject.Create;
  LMessage := Wrap('setup', LSetup);
  try
    if Model.StartsWith('models/') then
      LSetup.AddPair('model', Model)
    else
      LSetup.AddPair('model', 'models/' + Model);

    LGeneration := TJSONObject.Create;
    LSetup.AddPair('generationConfig', LGeneration);
    LGeneration.AddPair('responseModalities', OneItem(TJSONString.Create('AUDIO')));
    LGeneration.AddPair('speechConfig', Wrap('voiceConfig', Wrap('prebuiltVoiceConfig',
      Wrap('voiceName', TJSONString.Create(Voice)))));

    if Instructions <> '' then
      LSetup.AddPair('systemInstruction', Wrap('parts', OneItem(Wrap('text', TJSONString.Create(Instructions)))));

    if Functions.Count > 0 then
    begin
      LDeclarations := TJSONArray.Create;
      LSetup.AddPair('tools', OneItem(Wrap('functionDeclarations', LDeclarations)));
      LRegistered := Functions.GetAvailableFunctionsJSON(False);
      try
        for LItem in LRegistered do
        begin
          LFunction := LItem.GetValue<TJSONObject>('function');
          LDeclaration := TJSONObject.Create;
          LDeclarations.AddElement(LDeclaration);
          LDeclaration.AddPair('name', LFunction.GetValue<string>('name'));
          LDeclaration.AddPair('description', LFunction.GetValue<string>('description'));
          LDeclaration.AddPair('parametersJsonSchema', LFunction.GetValue<TJSONObject>('parameters').Clone as TJSONObject);
          // Otherwise it goes on talking without the result
          LDeclaration.AddPair('behavior', 'BLOCKING');
        end;
      finally
        LRegistered.Free;
      end;
    end;

    LSetup.AddPair('inputAudioTranscription', TJSONObject.Create);
    LSetup.AddPair('outputAudioTranscription', TJSONObject.Create);
    // Without this a conversation ends after 15 minutes
    LSetup.AddPair('contextWindowCompression', Wrap('slidingWindow', TJSONObject.Create));
    Result := LMessage.ToJSON;
  finally
    LMessage.Free;
  end;
end;

function TGeminiVoiceChat.AudioMessage(const AData: TBytes): string;
var
  LEncoding: TBase64Encoding;
begin
  LEncoding := TBase64Encoding.Create(0); // the shared one breaks lines
  try
    Result := Format('{"realtimeInput":{"audio":{"mimeType":"audio/pcm;rate=%d","data":"%s"}}}',
      [SampleRate, LEncoding.EncodeBytesToString(AData)]);
  finally
    LEncoding.Free;
  end;
end;

// As clientContent, which stops an answer that is still being made;
// realtimeInput does not promise to
procedure TGeminiVoiceChat.DoSendText(const AText: string);
var
  LTurn, LContent: TJSONObject;
begin
  LTurn := TJSONObject.Create;
  LTurn.AddPair('role', 'user');
  LTurn.AddPair('parts', OneItem(Wrap('text', TJSONString.Create(AText))));
  LContent := Wrap('turns', OneItem(LTurn));
  LContent.AddPair('turnComplete', TJSONBool.Create(True));
  SendObject(Wrap('clientContent', LContent));
end;

procedure TGeminiVoiceChat.CancelReply;
begin
  // There is no message for this. The rest of the answer is not played.
end;

function TGeminiVoiceChat.CurrentReply: string;
begin
  Result := FReply;
end;

procedure TGeminiVoiceChat.Truncate(const AItemId: string; AHeardMs: Integer);
begin
  // Nor for this: the service assumes that answers are played as they arrive
end;

procedure TGeminiVoiceChat.BeginUserTurn;
begin
  if (FUserTurn <> '') and not FAnswered then
    Exit; // more of the same
  EndUserTurn;
  Inc(FTurnCount);
  FUserTurn := 'user' + IntToStr(FTurnCount);
  AddTranscript(vsUser, FUserTurn, '');
end;

procedure TGeminiVoiceChat.EndUserTurn;
begin
  if FUserText <> '' then
    SetTranscript(vsUser, FUserTurn, FUserText, True);
  FUserTurn := '';
  FUserText := '';
  FAnswered := False;
end;

procedure TGeminiVoiceChat.BeginReply;
begin
  if FReplying then
    Exit;
  // What the user said may still have to come, and belongs before this
  BeginUserTurn;
  FAnswered := True;
  Inc(FTurnCount);
  FReply := 'reply' + IntToStr(FTurnCount);
  FReplying := True;
  FReplyText := '';
end;

procedure TGeminiVoiceChat.EndReply;
begin
  if FReplying and (FReplyText <> '') then
    SetTranscript(vsAssistant, FReply, FReplyText, True);
  FReplying := False;
  // Unless the user has begun to say something new
  if FAnswered then
    EndUserTurn;
end;

// One message can have several of these at once
procedure TGeminiVoiceChat.ContentReceived(AContent: TJSONObject);
var
  LParts: TJSONArray;
  LPart: TJSONValue;
  LText: string;
begin
  LText := AContent.GetValue<string>('inputTranscription.text', '');
  if LText <> '' then
  begin
    if FUserTurn = '' then
      BeginUserTurn;
    FUserText := FUserText + LText;
    AddTranscript(vsUser, FUserTurn, LText);
  end;

  if AContent.TryGetValue<TJSONArray>('modelTurn.parts', LParts) then
    for LPart in LParts do
    begin
      LText := LPart.GetValue<string>('inlineData.data', '');
      if LText = '' then
        Continue; // the text of a thought, for instance
      BeginReply;
      PlayAudio(FReply, FReply, TNetEncoding.Base64.DecodeStringToBytes(LText));
    end;

  LText := AContent.GetValue<string>('outputTranscription.text', '');
  if LText <> '' then
  begin
    BeginReply;
    FReplyText := FReplyText + LText;
    AddTranscript(vsAssistant, FReply, LText);
  end;

  if AContent.GetValue<Boolean>('interrupted', False) then
  begin
    StopTalking;
    EndReply;
  end;
  if AContent.GetValue<Boolean>('turnComplete', False) then
    EndReply;
end;

procedure TGeminiVoiceChat.CallReceived(ACall: TJSONObject);
var
  LCalls: TJSONArray;
  LValue: TJSONValue;
  LArguments: TJSONObject;
  LCall: TVoiceCall;
  LAll: TArray<TVoiceCall>;
begin
  if not ACall.TryGetValue<TJSONArray>('functionCalls', LCalls) then
    Exit;
  LAll := [];
  for LValue in LCalls do
  begin
    LCall := Default(TVoiceCall);
    LCall.Id := LValue.GetValue<string>('id', '');
    LCall.Name := LValue.GetValue<string>('name', '');
    if LValue.TryGetValue<TJSONObject>('args', LArguments) then
      LCall.Arguments := LArguments.ToJSON;
    LAll := LAll + [LCall];
  end;
  RunFunctions(LAll);
end;

// The user said something else before the output was there
procedure TGeminiVoiceChat.CallsCancelled(ACancellation: TJSONObject);
var
  LIds: TJSONArray;
  LId: TJSONValue;
  LAll: TArray<string>;
begin
  if not ACancellation.TryGetValue<TJSONArray>('ids', LIds) then
    Exit;
  LAll := [];
  for LId in LIds do
    LAll := LAll + [LId.Value];
  CancelFunctions(LAll);
end;

procedure TGeminiVoiceChat.FunctionsDone(const ACalls: TArray<TVoiceCall>);
var
  LResponses: TJSONArray;
  LResponse: TJSONObject;
  LCall: TVoiceCall;
begin
  LResponses := TJSONArray.Create;
  for LCall in ACalls do
  begin
    LResponse := TJSONObject.Create;
    LResponses.AddElement(LResponse);
    LResponse.AddPair('id', LCall.Id);
    LResponse.AddPair('name', LCall.Name);
    LResponse.AddPair('response', Wrap('result', TJSONString.Create(LCall.Output)));
  end;
  SendObject(Wrap('toolResponse', Wrap('functionResponses', LResponses)));
end;

procedure TGeminiVoiceChat.HandleMessage(const AMessage: string);
var
  LValue: TJSONValue;
  LMessage, LPart: TJSONObject;
  LType: string;
begin
  LValue := TJSONObject.ParseJSONValue(AMessage);
  try
    if not (LValue is TJSONObject) then
      Exit;
    LMessage := TJSONObject(LValue);

    if LMessage.TryGetValue<TJSONObject>('setupComplete', LPart) then
      SessionReady;

    if LMessage.TryGetValue<TJSONObject>('voiceActivity', LPart) then
    begin
      LType := LPart.GetValue<string>('type', '');
      if LType = 'ACTIVITY_START' then
      begin
        UserSpeaking(True);
        BeginUserTurn;
      end
      else if LType = 'ACTIVITY_END' then
        UserSpeaking(False);
    end;

    if LMessage.TryGetValue<TJSONObject>('serverContent', LPart) then
      ContentReceived(LPart);
    if LMessage.TryGetValue<TJSONObject>('toolCall', LPart) then
      CallReceived(LPart);
    if LMessage.TryGetValue<TJSONObject>('toolCallCancellation', LPart) then
      CallsCancelled(LPart);

    if LMessage.TryGetValue<TJSONObject>('goAway', LPart) then
      ReportError(Format('%s will end the conversation in %s',
        [ProviderName, LPart.GetValue<string>('timeLeft', 'a moment')]));
    if LMessage.TryGetValue<TJSONObject>('error', LPart) then
      ReportError(Format('%s: %s', [ProviderName, LPart.GetValue<string>('message', LPart.ToJSON)]));
  finally
    LValue.Free;
  end;
end;

end.
