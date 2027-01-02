unit uTTS.ElevenLabs;

interface

uses
  REST.Client,
  REST.Types,
  System.SysUtils,
  System.Generics.Collections,
  System.Classes,
  System.JSON,
  uTTS
  ;

const
  // https://elevenlabs.io/docs/overview/models
  DEFAULT_TTS_MODEL_ELEVENLABS = 'eleven_multilingual_v2';

type
  EElevenLabsVoiceUnavailable = class(Exception);

  TElevenLabsService = class(TBaseTextToSpeech)
  private
    FBaseURL: string;
    FModel: string;
    FReplaceMissingVoice: Boolean;
    function AccountVoice(const AExcept: string): string;
  protected
    function GetVoiceList(VoicesInfo: TObjectList<TVoiceInfo>): Boolean;
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    constructor Create(const AResourceKey: string);
    destructor Destroy; override;
    procedure SendTextToSpeechRequest(const apiKey: string; const voice: string; const text: string; out responseStream: TMemoryStream);
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
    property BaseURL: string read FBaseURL write FBaseURL;
    // Such as eleven_v4 or eleven_flash_v2_5. They differ in price and speed.
    property Model: string read FModel write FModel;
    // Speak with the first voice of the account when the requested one no
    // longer exists or is not in the plan. False raises the error instead.
    property ReplaceMissingVoice: Boolean read FReplaceMissingVoice write FReplaceMissingVoice;
  end;

implementation

constructor TElevenLabsService.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, '');
  FBaseURL := 'https://api.elevenlabs.io';
  FModel := DEFAULT_TTS_MODEL_ELEVENLABS;
end;

function TElevenLabsService.GetVoices: TObjectList<TVoiceInfo>;
begin
  if FVoicesInfo.Count = 0 then
    GetVoiceList(FVoicesInfo);
  Result := FVoicesInfo;
end;

destructor TElevenLabsService.Destroy;
begin
  inherited;
end;

function TElevenLabsService.GetVoiceList(VoicesInfo: TObjectList<TVoiceInfo>): Boolean;
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LReply, LItem: TJSONValue;
  LVoices: TJSONArray;
  LVoice : TVoiceInfo;
  LPageToken: string;
begin
  LPageToken := '';
  LRESTClient := TRESTClient.Create(FBaseURL);
  try
    LRESTRequest := TRESTRequest.Create(LRESTClient);
    LRESTResponse := TRESTResponse.Create(LRESTClient);
    LRESTRequest.Client := LRESTClient;
    LRESTRequest.Response := LRESTResponse;
    LRESTRequest.Method := TRESTRequestMethod.rmGET;
    LRESTRequest.Resource := '/v2/voices';
    repeat
      LRESTRequest.Params.Clear;
      LRESTRequest.Params.AddHeader('accept', 'application/json');
      LRESTRequest.AddParameter('xi-api-key', FResourceKey, pkHTTPHEADER, [poDoNotEncode]);
      LRESTRequest.AddParameter('page_size', '100', pkQUERY); // the most allowed
      if LPageToken <> '' then
        LRESTRequest.AddParameter('next_page_token', LPageToken, pkQUERY);
      FRequests.Execute(LRESTRequest);
      CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);

      LPageToken := '';
      LReply := TJSONObject.ParseJSONValue(LRESTResponse.Content);
      try
        if Assigned(LReply) and LReply.TryGetValue<TJSONArray>('voices', LVoices) then
        begin
          for LItem in LVoices do
          begin
            LVoice := TVoiceInfo.Create;
            VoicesInfo.Add(LVoice);
            LVoice.VoiceId := LItem.GetValue<string>('voice_id');
            LVoice.VoiceName := LItem.GetValue<string>('name', '');
            LVoice.VoiceGender := LItem.GetValue<string>('labels.gender', '');
          end;
          if LReply.GetValue<Boolean>('has_more', False) then
            LPageToken := LReply.GetValue<string>('next_page_token', '');
        end;
      finally
        LReply.Free;
      end;
    until LPageToken = '';
  finally
    LRESTClient.Free; // and what it owns
  end;
  Result := True;
end;

// Whether an error reply says that this account cannot use the voice, by the
// codes in https://elevenlabs.io/docs/eleven-api/resources/errors
function IsVoiceUnavailable(const ABody: string): Boolean;
var
  LReply: TJSONValue;
  LCode: string;
begin
  LReply := TJSONObject.ParseJSONValue(ABody);
  try
    Result := False;
    if Assigned(LReply) then
    begin
      LCode := LReply.GetValue<string>('detail.code', '');
      Result := (LCode = 'voice_not_found') or (LCode = 'voice_access_denied') or
        (LCode = 'subscription_required'); // library voices need a paid plan
    end;
  finally
    LReply.Free;
  end;
end;

procedure TElevenLabsService.SendTextToSpeechRequest(const apiKey: string; const voice: string; const text: string; out responseStream: TMemoryStream);
var
  LRESTClient: TRESTClient;
  LRESTRequest: TRESTRequest;
  LRESTResponse: TRESTResponse;
  LSize : Integer;
  LJsonBody : TJSONObject;
begin
  LRESTClient := TRESTClient.Create(Format('%s/v1/text-to-speech/%s', [FBaseURL, voice]));
  LRESTRequest := TRESTRequest.Create(LRESTClient);
  LRESTResponse := TRESTResponse.Create(LRESTClient);
  responseStream := nil;
  try
    LRESTRequest.Method := rmPOST;
    LRESTRequest.AddParameter('xi-api-key', apiKey, pkHTTPHEADER, [poDoNotEncode]);
    LRESTRequest.AddParameter('Content-Type', 'application/json', pkHTTPHEADER, [poDoNotEncode]);
    LRESTRequest.AddParameter('accept', 'audio/mpeg', pkHTTPHEADER, [poDoNotEncode]);
    LJsonBody := TJSONObject.Create;
    try
      LJsonBody.AddPair('text', text);
      LJsonBody.AddPair('model_id', FModel);
      LRESTRequest.AddBody(LJsonBody.ToJson, ctAPPLICATION_JSON);
    finally
      FreeAndNil(LJsonBody);
    end;
    LRESTRequest.Response := LRESTResponse;

    LRESTRequest.ReadTimeout := 120000; // the default of 30 seconds can be too short
    FRequests.Execute(LRESTRequest);
    if (LRESTResponse.StatusCode >= 400) and IsVoiceUnavailable(LRESTResponse.Content) then
      raise EElevenLabsVoiceUnavailable.CreateFmt('%s: voice %s is not available: %s',
        [ClassName, voice, LRESTResponse.Content]);
    CheckStatus(LRESTResponse.StatusCode, LRESTResponse.StatusText, LRESTResponse.Content);
    responseStream := TMemoryStream.Create;
    LSize := Length(LRESTResponse.RawBytes);
    responseStream.Write(LRESTResponse.RawBytes, LSize);
  finally
    LRESTRequest.Free;
    LRESTResponse.Free;
    LRESTClient.Free;
  end;
end;

// The first voice of the account other than AExcept. The voices built into every
// account end on 31 December 2026, so no voice id can be relied on.
function TElevenLabsService.AccountVoice(const AExcept: string): string;
var
  LVoice: TVoiceInfo;
begin
  for LVoice in Voices do
    if LVoice.VoiceId <> AExcept then
      Exit(LVoice.VoiceId);
  raise Exception.Create('The ElevenLabs account has no other voice. Add one in the voice library');
end;

function TElevenLabsService.TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream;
begin
  if VoiceName.IsEmpty then
    VoiceName := AccountVoice('');
  try
    SendTextToSpeechRequest(FResourceKey, VoiceName, text, Result);
  except
    on EElevenLabsVoiceUnavailable do
    begin
      if not FReplaceMissingVoice then
        raise;
      SendTextToSpeechRequest(FResourceKey, AccountVoice(VoiceName), text, Result);
    end;
  end;
end;

end.
