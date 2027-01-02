unit uVoiceChat.Realtime;

// The OpenAI Realtime protocol, which other providers have taken over:
//   https://developers.openai.com/api/docs/guides/realtime-conversations
// A provider that uses it only has to say what goes in its session settings.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  uVoiceChat;

type
  TRealtimeVoiceChat = class(TBaseVoiceChat)
  private
    FReply: string; // the id of the last response
    FReplying: Boolean; // it is still being made
    FCalls: TList<TVoiceCall>;
    FUserSpeaking: Boolean;
    FAnswerDue: Boolean; // functions have output that no answer has used yet
    FTranscriptionFailed: Boolean;
    procedure SendObject(AObject: TJSONObject);
    procedure AskForAnswer;
    procedure NoteCall(ACall: TJSONObject);
    procedure ReplyDone(AMessage: TJSONObject);
    procedure ErrorReceived(AMessage: TJSONObject);
    procedure TranscriptionFailed(AMessage: TJSONObject);
  protected
    function ConnectURL: string; override;
    function SessionMessage: string; override;
    function AudioMessage(const AData: TBytes): string; override;
    procedure HandleMessage(const AMessage: string); override;
    procedure DoSendText(const AText: string); override;
    procedure CancelReply; override;
    function CurrentReply: string; override;
    procedure Truncate(const AItemId: string; AHeardMs: Integer); override;
    procedure ResetConversation; override;
    procedure FunctionsDone(const ACalls: TArray<TVoiceCall>); override;

    // Each provider adds what is its own. AInput and AOutput are audio.input
    // and audio.output, which already have the format.
    procedure AddSettings(ASession, AInput, AOutput: TJSONObject); virtual; abstract;
    function FunctionList: TJSONArray;
  public
    constructor Create(const AApiKey: string); override;
    destructor Destroy; override;
  end;

implementation

uses
  System.NetEncoding;

constructor TRealtimeVoiceChat.Create(const AApiKey: string);
begin
  inherited;
  FCalls := TList<TVoiceCall>.Create;
end;

destructor TRealtimeVoiceChat.Destroy;
begin
  inherited; // first: it ends the connection
  FCalls.Free;
end;

procedure TRealtimeVoiceChat.ResetConversation;
begin
  inherited;
  FTranscriptionFailed := False;
  FReply := '';
  FReplying := False;
  FUserSpeaking := False;
  FAnswerDue := False;
  FCalls.Clear;
end;

function TRealtimeVoiceChat.ConnectURL: string;
begin
  Result := BaseURL + '?model=' + TNetEncoding.URL.Encode(Model);
end;

procedure TRealtimeVoiceChat.SendObject(AObject: TJSONObject);
begin
  try
    Send(AObject.ToJSON);
  finally
    AObject.Free;
  end;
end;

// The registry describes functions as chat completions wants them, one level
// deeper than here
function TRealtimeVoiceChat.FunctionList: TJSONArray;
var
  LRegistered: TJSONArray;
  LItem: TJSONValue;
  LFunction, LTool: TJSONObject;
begin
  Result := TJSONArray.Create;
  LRegistered := Functions.GetAvailableFunctionsJSON(False);
  try
    for LItem in LRegistered do
    begin
      LFunction := LItem.GetValue<TJSONObject>('function');
      LTool := TJSONObject.Create;
      LTool.AddPair('type', 'function');
      LTool.AddPair('name', LFunction.GetValue<string>('name'));
      LTool.AddPair('description', LFunction.GetValue<string>('description'));
      LTool.AddPair('parameters', LFunction.GetValue<TJSONObject>('parameters').Clone as TJSONObject);
      Result.AddElement(LTool);
    end;
  finally
    LRegistered.Free;
  end;
end;

function TRealtimeVoiceChat.SessionMessage: string;

  function PartWithFormat: TJSONObject;
  var
    LFormat: TJSONObject;
  begin
    LFormat := TJSONObject.Create;
    LFormat.AddPair('type', 'audio/pcm');
    LFormat.AddPair('rate', TJSONNumber.Create(SampleRate));
    Result := TJSONObject.Create;
    Result.AddPair('format', LFormat);
  end;

var
  LMessage, LSession, LAudio, LInput, LOutput: TJSONObject;
begin
  LMessage := TJSONObject.Create;
  try
    LMessage.AddPair('type', 'session.update');
    LSession := TJSONObject.Create;
    LMessage.AddPair('session', LSession);
    if Instructions <> '' then
      LSession.AddPair('instructions', Instructions);
    if Functions.Count > 0 then
      LSession.AddPair('tools', FunctionList);
    LAudio := TJSONObject.Create;
    LSession.AddPair('audio', LAudio);
    LInput := PartWithFormat;
    LAudio.AddPair('input', LInput);
    LOutput := PartWithFormat;
    LAudio.AddPair('output', LOutput);
    AddSettings(LSession, LInput, LOutput);
    Result := LMessage.ToJSON;
  finally
    LMessage.Free;
  end;
end;

function TRealtimeVoiceChat.AudioMessage(const AData: TBytes): string;
var
  LEncoding: TBase64Encoding;
begin
  LEncoding := TBase64Encoding.Create(0); // the shared one breaks lines
  try
    Result := '{"type":"input_audio_buffer.append","audio":"' + LEncoding.EncodeBytesToString(AData) + '"}';
  finally
    LEncoding.Free;
  end;
end;

procedure TRealtimeVoiceChat.DoSendText(const AText: string);
var
  LMessage, LItem, LPart: TJSONObject;
  LContent: TJSONArray;
begin
  LPart := TJSONObject.Create;
  LPart.AddPair('type', 'input_text');
  LPart.AddPair('text', AText);
  LContent := TJSONArray.Create;
  LContent.AddElement(LPart);
  LItem := TJSONObject.Create;
  LItem.AddPair('type', 'message');
  LItem.AddPair('role', 'user');
  LItem.AddPair('content', LContent);
  LMessage := TJSONObject.Create;
  LMessage.AddPair('type', 'conversation.item.create');
  LMessage.AddPair('item', LItem);
  SendObject(LMessage);
  Send('{"type":"response.create"}');
  FAnswerDue := False; // this one will do
end;

procedure TRealtimeVoiceChat.CancelReply;
begin
  if FReplying then
    Send('{"type":"response.cancel"}');
end;

function TRealtimeVoiceChat.CurrentReply: string;
begin
  Result := FReply;
end;

procedure TRealtimeVoiceChat.Truncate(const AItemId: string; AHeardMs: Integer);
var
  LMessage: TJSONObject;
begin
  LMessage := TJSONObject.Create;
  LMessage.AddPair('type', 'conversation.item.truncate');
  LMessage.AddPair('item_id', AItemId);
  LMessage.AddPair('content_index', TJSONNumber.Create(0));
  LMessage.AddPair('audio_end_ms', TJSONNumber.Create(AHeardMs));
  SendObject(LMessage);
end;

// Calls are announced as they are made and listed again when the response is
// done; not every provider need do both
procedure TRealtimeVoiceChat.NoteCall(ACall: TJSONObject);
var
  LCall, LKnown: TVoiceCall;
begin
  LCall := Default(TVoiceCall);
  LCall.Id := ACall.GetValue<string>('call_id', '');
  LCall.Name := ACall.GetValue<string>('name', '');
  LCall.Arguments := ACall.GetValue<string>('arguments', '');
  if (LCall.Id = '') or (LCall.Name = '') then
    Exit;
  for LKnown in FCalls do
    if LKnown.Id = LCall.Id then
      Exit;
  FCalls.Add(LCall);
end;

procedure TRealtimeVoiceChat.ReplyDone(AMessage: TJSONObject);
var
  LResponse: TJSONObject;
  LOutput: TJSONArray;
  LValue: TJSONValue;
  LStatus, LReason: string;
  LCalls: TArray<TVoiceCall>;
begin
  FReplying := False;
  LStatus := 'completed';
  if AMessage.TryGetValue<TJSONObject>('response', LResponse) then
  begin
    LStatus := LResponse.GetValue<string>('status', LStatus);
    if (LStatus = 'completed') and LResponse.TryGetValue<TJSONArray>('output', LOutput) then
      for LValue in LOutput do
        if LValue.GetValue<string>('type', '') = 'function_call' then
          NoteCall(LValue as TJSONObject);
  end;
  LCalls := FCalls.ToArray;
  FCalls.Clear;
  if LStatus = 'failed' then
  begin
    LReason := LResponse.GetValue<string>('status_details.error.message', '');
    if LReason = '' then
      LReason := 'no reason was given';
    ReportError(Format('%s could not answer: %s', [ProviderName, LReason]));
  end;
  // An answer that was cut off may hold half a call
  if (LStatus = 'completed') and (Length(LCalls) > 0) then
    RunFunctions(LCalls);
  AskForAnswer; // functions may have finished during this one
end;

procedure TRealtimeVoiceChat.FunctionsDone(const ACalls: TArray<TVoiceCall>);
var
  LMessage, LItem: TJSONObject;
  LCall: TVoiceCall;
begin
  for LCall in ACalls do
  begin
    LItem := TJSONObject.Create;
    LItem.AddPair('type', 'function_call_output');
    LItem.AddPair('call_id', LCall.Id);
    LItem.AddPair('output', LCall.Output);
    LMessage := TJSONObject.Create;
    LMessage.AddPair('type', 'conversation.item.create');
    LMessage.AddPair('item', LItem);
    SendObject(LMessage);
  end;
  FAnswerDue := True; // one for all of them
  AskForAnswer;
end;

// Only one answer can be made at a time. When the user is talking, the answer to
// that will have the output as well.
procedure TRealtimeVoiceChat.AskForAnswer;
begin
  if (State <> vcsConnected) or not FAnswerDue or FReplying or FUserSpeaking then
    Exit;
  FAnswerDue := False;
  Send('{"type":"response.create"}');
end;

procedure TRealtimeVoiceChat.ErrorReceived(AMessage: TJSONObject);
var
  LText: string;
begin
  // The answer ended just as it was being stopped
  if AMessage.GetValue<string>('error.code', '') = 'response_cancel_not_active' then
    Exit;
  // The provider had just begun one of its own. Ask again after that.
  if AMessage.GetValue<string>('error.code', '') = 'conversation_already_has_active_response' then
  begin
    FAnswerDue := True;
    Exit;
  end;
  LText := AMessage.GetValue<string>('error.message', '');
  if LText = '' then
    LText := AMessage.GetValue<string>('message', '');
  if LText = '' then
    LText := AMessage.ToJSON;
  ReportError(Format('%s: %s', [ProviderName, LText]));
end;

// Whatever is wrong is likely to be wrong for every turn: once is enough
procedure TRealtimeVoiceChat.TranscriptionFailed(AMessage: TJSONObject);
begin
  if FTranscriptionFailed then
    Exit;
  FTranscriptionFailed := True;
  ReportError(Format('%s could not write down what you said: %s',
    [ProviderName, AMessage.GetValue<string>('error.message', 'no reason given')]));
end;

procedure TRealtimeVoiceChat.HandleMessage(const AMessage: string);
var
  LValue: TJSONValue;
  LMessage: TJSONObject;
  LType, LItem: string;
begin
  LValue := TJSONObject.ParseJSONValue(AMessage);
  try
    if not (LValue is TJSONObject) then
      Exit;
    LMessage := TJSONObject(LValue);
    LType := LMessage.GetValue<string>('type', '');
    LItem := LMessage.GetValue<string>('item_id', '');

    if (LType = 'response.output_audio.delta') or (LType = 'response.audio.delta') then
      PlayAudio(LMessage.GetValue<string>('response_id', ''), LItem,
        TNetEncoding.Base64.DecodeStringToBytes(LMessage.GetValue<string>('delta', '')))
    else if LType = 'response.output_audio_transcript.delta' then
      AddTranscript(vsAssistant, LItem, LMessage.GetValue<string>('delta', ''))
    else if LType = 'response.output_audio_transcript.done' then
      SetTranscript(vsAssistant, LItem, LMessage.GetValue<string>('transcript', ''), True)

    else if LType = 'input_audio_buffer.speech_started' then
    begin
      FUserSpeaking := True;
      UserSpeaking(True);
    end
    else if LType = 'input_audio_buffer.speech_stopped' then
    begin
      FUserSpeaking := False;
      UserSpeaking(False);
    end
    else if LType = 'input_audio_buffer.committed' then
      AddTranscript(vsUser, LItem, '')
    else if LType = 'conversation.item.input_audio_transcription.delta' then
      AddTranscript(vsUser, LItem, LMessage.GetValue<string>('delta', ''))
    else if LType = 'conversation.item.input_audio_transcription.updated' then
      SetTranscript(vsUser, LItem, LMessage.GetValue<string>('transcript', ''), False)
    else if LType = 'conversation.item.input_audio_transcription.completed' then
      // Grok also sends this during the turn, with a status that says so
      SetTranscript(vsUser, LItem, LMessage.GetValue<string>('transcript', ''),
        LMessage.GetValue<string>('status', '') <> 'in_progress')

    else if LType = 'conversation.item.input_audio_transcription.failed' then
      TranscriptionFailed(LMessage)

    else if LType = 'response.created' then
    begin
      FReply := LMessage.GetValue<string>('response.id', '');
      FReplying := True;
      FAnswerDue := False; // it has the output that was sent before it
      FCalls.Clear;
    end
    else if LType = 'response.function_call_arguments.done' then
      NoteCall(LMessage)
    else if LType = 'response.done' then
      ReplyDone(LMessage)

    else if LType = 'session.updated' then
      SessionReady
    else if LType = 'error' then
      ErrorReceived(LMessage);
  finally
    LValue.Free;
  end;
end;

end.
