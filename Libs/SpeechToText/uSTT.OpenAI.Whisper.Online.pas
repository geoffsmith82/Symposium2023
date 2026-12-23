unit uSTT.OpenAI.Whisper.Online;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Net.HttpClient,
  System.Net.HttpClientComponent,
  System.Net.Mime,
  System.IOUtils,
  System.JSON,
  uSTT;

type
  TOpenAiWhisperOnline = class(TBaseSpeechToText)
  private
    FBaseURL: string;
  public
    procedure AfterConstruction; override;
    property BaseURL: string read FBaseURL write FBaseURL;
    function SupportedFormats(): TArray<string>; override;
    function TranscribeAudio(const FilePath, ModelName: string): string; override;
  end;

implementation

procedure TOpenAiWhisperOnline.AfterConstruction;
begin
  inherited;
  FBaseURL := 'https://api.openai.com';
end;

function TOpenAiWhisperOnline.SupportedFormats: TArray<string>;
begin
  SetLength(Result, 9);
  Result[0] := 'mp3';
  Result[1] := 'mp4';
  Result[2] := 'mpeg';
  Result[3] := 'mpga';
  Result[4] := 'm4a';
  Result[5] := 'wav';
  Result[6] := 'webm';
  Result[7] := 'flac';
  Result[8] := 'ogg';
end;

function ErrorText(const AResponse: IHTTPResponse): string;
var
  LJSON: TJSONValue;
begin
  LJSON := TJSONObject.ParseJSONValue(AResponse.ContentAsString(TEncoding.UTF8));
  try
    if not Assigned(LJSON) or not LJSON.TryGetValue<string>('error.message', Result) then
      Result := AResponse.StatusText;
  finally
    LJSON.Free;
  end;
end;

function TOpenAiWhisperOnline.TranscribeAudio(const FilePath, ModelName: string): string;
var
  LHTTPClient: TNetHttpClient;
  LRequest: TNetHttpRequest;
  LResponse: IHttpResponse;
  LFormData: TMultipartFormData;
  LUrl : string;
  LMime : TMimeTypes;
  LMimeType : string;
  LKind : TMimeTypes.TKind;
  LJSON : TJSONValue;
begin
  if not IsFileSupported(FilePath) then
  begin
    raise Exception.Create('Unsupported file format');
  end;

  LHTTPClient := TNetHttpClient.Create(nil);
  LRequest := TNetHttpRequest.Create(nil);
  LResponse := nil;
  LFormData := TMultipartFormData.Create;

  try
    LHTTPClient.CustomHeaders['Authorization'] := 'Bearer ' + FResourceKey;

    LMime := TMimeTypes.Default;
    LMime.GetExtInfo(TPath.GetExtension(FilePath), LMimeType, LKind);
    LFormData.AddFile('file', FilePath, LMimeType);
    LFormData.AddField('model', ModelName);
    LUrl := FBaseURL + '/v1/audio/transcriptions';
    LResponse := LHTTPClient.Post(LUrl, LFormData);
    if LResponse.StatusCode <> 200 then
      raise Exception.CreateFmt('OpenAI transcription failed, error %d: %s',
        [LResponse.StatusCode, ErrorText(LResponse)]);
    // The transcript is the "text" field of a JSON object
    LJSON := TJSONObject.ParseJSONValue(LResponse.ContentAsString(TEncoding.UTF8));
    try
      if not Assigned(LJSON) or not LJSON.TryGetValue<string>('text', Result) then
        raise Exception.Create('OpenAI transcription: unexpected response');
    finally
      LJSON.Free;
    end;
  finally
    LHTTPClient.Free;
    LRequest.Free;
    LFormData.Free;
  end;
end;


end.
