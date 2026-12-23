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

type
  TElevenLabsService = class(TBaseTextToSpeech)
  private
    FBaseURL: string;
  protected
    function GetVoiceList(VoicesInfo: TObjectList<TVoiceInfo>): Boolean;
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    constructor Create(const AResourceKey: string);
    destructor Destroy; override;
    procedure SendTextToSpeechRequest(const apiKey: string; const voice: string; const text: string; out responseStream: TMemoryStream);
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
    property BaseURL: string read FBaseURL write FBaseURL;
  end;

implementation

constructor TElevenLabsService.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, '');
  FBaseURL := 'https://api.elevenlabs.io';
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
      LRESTRequest.Execute;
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
      LRESTRequest.AddBody(LJsonBody.ToJson, ctAPPLICATION_JSON);
    finally
      FreeAndNil(LJsonBody);
    end;
    LRESTRequest.Response := LRESTResponse;

    LRESTRequest.Execute;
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

function TElevenLabsService.TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream;
begin
  if VoiceName.IsEmpty then
  begin
    // The voices built into every account end on 31 December 2026, and those of
    // the voice library are for paid plans only, so ask what this account has.
    if Voices.Count = 0 then
      raise Exception.Create('The ElevenLabs account has no voices. Add one in the voice library');
    VoiceName := Voices[0].VoiceId;
  end;
  SendTextToSpeechRequest(FResourceKey, VoiceName, text, Result);
end;

end.
