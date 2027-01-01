unit uSTT.Microsoft;

interface

uses
  uSTT,
  System.Classes,
  REST.Client,
  REST.Types,
  System.JSON,
  System.SysUtils
  ;

type
  TMicrosoftSpeechToText = class(TBaseSpeechToText)
  public
    function SupportedFormats(): TArray<string>; override;
    function TranscribeAudio(const FilePath, ModelName: string): string; override;
  end;

implementation

uses
  System.IOUtils
  ;

{ TMicrosoftSpeechToText }

function TMicrosoftSpeechToText.SupportedFormats: TArray<string>;
begin
  SetLength(Result, 2);
  Result[0] := 'wav';
  Result[1] := 'ogg';
end;

function TMicrosoftSpeechToText.TranscribeAudio(const FilePath, ModelName: string): string;
var
  LRestClient: TRESTClient;
  LRestRequest: TRESTRequest;
  LRestResponse: TRESTResponse;
  LFileStream : TFileStream;
  LURL : string;
  LContentType : string;
  LReply : TJSONValue;
begin
  Result := '';

  if not IsFileSupported(FilePath) then
    raise Exception.Create('Unsupported file format');
  if FHost = '' then
    raise Exception.Create('Set the host of the speech resource, e.g. australiaeast.stt.speech.microsoft.com');

  LURL := FHost;
  if not LURL.Contains('://') then
    LURL := 'https://' + LURL;
  // The only two types the service takes
  if SameText(TPath.GetExtension(FilePath), '.ogg') then
    LContentType := 'audio/ogg; codecs=opus'
  else
    LContentType := 'audio/wav; codecs=audio/pcm; samplerate=16000';

  LFileStream := nil;
  LRestClient := TRESTClient.Create(LURL);
  try
    LRestRequest := TRESTRequest.Create(LRestClient);
    LRestResponse := TRESTResponse.Create(LRestClient);
    LRestRequest.Client := LRestClient;
    LRestRequest.Response := LRestResponse;
    LRestRequest.Method := rmPOST;
    LRestRequest.Resource := '/speech/recognition/conversation/cognitiveservices/v1';
    LRestRequest.AddParameter('language', 'en-US', pkQUERY);
    LRestRequest.AddParameter('format', 'simple', pkQUERY);
    LRestRequest.Params.AddItem('Ocp-Apim-Subscription-Key', FResourceKey, pkHTTPHEADER, [poDoNotEncode]);
    LRestRequest.Params.AddItem('Accept', 'application/json', pkHTTPHEADER, [poDoNotEncode]);
    LFileStream := TFileStream.Create(FilePath, fmOpenRead or fmShareDenyWrite);
    LRestRequest.AddBody(LFileStream, ctAPPLICATION_OCTET_STREAM);
    LRestRequest.Params.AddItem('Content-Type', LContentType, pkHTTPHEADER, [poDoNotEncode]);
    LRestRequest.ReadTimeout := 120000; // the default of 30 seconds can be too short
    FRequests.Execute(LRestRequest);
    CheckStatus(LRestResponse.StatusCode, LRestResponse.StatusText, LRestResponse.Content);

    // DisplayText is only there when speech was recognised
    LReply := TJSONObject.ParseJSONValue(LRestResponse.Content);
    try
      if Assigned(LReply) then
        Result := LReply.GetValue<string>('DisplayText', '');
    finally
      LReply.Free;
    end;
  finally
    LRestClient.Free; // and what it owns
    LFileStream.Free;
  end;
end;

end.
