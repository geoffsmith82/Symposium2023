unit uTTS.OpenAI;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  REST.Client,
  REST.Types,
  uTTS
  ;


type
  TOpenAITextToSpeech = class(TBaseTextToSpeech)
  strict private
    FModel: string;
  strict protected
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
    constructor Create(const AResourceKey: string);
    // TTS model to use; e.g. 'gpt-4o-mini-tts', 'tts-1-hd', 'tts-1'.
    // NOTE: OpenAI shuts down all of these on 6 January 2027. Its replacement,
    // gpt-realtime-2.1-mini, is not available on /v1/audio/speech; it needs
    // the Realtime API, which this unit does not implement.
    property Model: string read FModel write FModel;
    property BaseURL: string read FHost write FHost;
  end;

const
  DEFAULT_TTS_MODEL_OPENAI = 'gpt-4o-mini-tts';

implementation

{ TOpenAITextToSpeech }

constructor TOpenAITextToSpeech.Create(const AResourceKey: string);
begin
  inherited Create(AResourceKey, 'https://api.openai.com');
  FDefaultVoice := 'nova';
  FModel := DEFAULT_TTS_MODEL_OPENAI;
end;

function TOpenAITextToSpeech.GetVoices: TObjectList<TVoiceInfo>;
var
  voice : TVoiceInfo;
begin
  FVoicesInfo.Clear;
  voice := TVoiceInfo.Create;
  voice.VoiceName := 'Alloy';
  voice.VoiceId := 'alloy';
  voice.VoiceGender := 'female';
  FVoicesInfo.Add(voice);

  voice := TVoiceInfo.Create;
  voice.VoiceName := 'Echo';
  voice.VoiceId := 'echo';
  voice.VoiceGender := 'male';
  FVoicesInfo.Add(voice);

  voice := TVoiceInfo.Create;
  voice.VoiceName := 'Fable';
  voice.VoiceId := 'fable';
  voice.VoiceGender := 'male';
  FVoicesInfo.Add(voice);

  voice := TVoiceInfo.Create;
  voice.VoiceName := 'Onyx';
  voice.VoiceId := 'onyx';
  voice.VoiceGender := 'male';
  FVoicesInfo.Add(voice);

  voice := TVoiceInfo.Create;
  voice.VoiceName := 'Nova';
  voice.VoiceId := 'nova';
  voice.VoiceGender := 'female';
  FVoicesInfo.Add(voice);

  voice := TVoiceInfo.Create;
  voice.VoiceName := 'Shimmer';
  voice.VoiceId := 'shimmer';
  voice.VoiceGender := 'female';
  FVoicesInfo.Add(voice);

  Result := FVoicesInfo;
end;

function TOpenAITextToSpeech.TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream;
var
  RESTClient: TRESTClient;
  RESTRequest: TRESTRequest;
  RESTResponse: TRESTResponse;
  JSONPayload: TJSONObject;
begin
  Result := TMemoryStream.Create;

  // Initialize REST components
  RESTClient := TRESTClient.Create(nil);
  RESTRequest := TRESTRequest.Create(nil);
  RESTResponse := TRESTResponse.Create(nil);

  try
    // Configure RESTClient
    RESTClient.BaseURL := FHost + '/v1/audio/speech';

    // Configure RESTRequest
    RESTRequest.Client := RESTClient;
    RESTRequest.Response := RESTResponse;
    RESTRequest.Method := rmPOST;

    // Add Authorization header using AddAuthParameter
    RESTRequest.AddAuthParameter('Authorization', 'Bearer ' + FResourceKey, TRESTRequestParameterKind.pkHTTPHEADER, [poDoNotEncode]);

    // Create JSON payload
    JSONPayload := TJSONObject.Create;
    try
      JSONPayload.AddPair('model', FModel);
      JSONPayload.AddPair('input', text);
      // Required by the API
      if VoiceName <> '' then
        JSONPayload.AddPair('voice', VoiceName)
      else
        JSONPayload.AddPair('voice', FDefaultVoice);

      RESTRequest.Body.Add(JSONPayload);

      // Execute the request
      RESTRequest.Execute;

      // The response content should be the binary of the mp3
      if RESTResponse.StatusCode = 200 then
      begin
        Result.WriteBuffer(RESTResponse.RawBytes[0], Length(RESTResponse.RawBytes));
        Result.Position := 0; // Reset the position for reading
      end
      else
      begin
        Result.Free; // Important: Free the memory stream if we're not returning it
        raise Exception.CreateFmt('Error from OpenAI: %s', [RESTResponse.Content]);
      end;

    finally
      JSONPayload.Free;
    end;

  finally
    // Clean up the REST components
    RESTClient.Free;
    RESTRequest.Free;
    RESTResponse.Free;
  end;
end;

end.
