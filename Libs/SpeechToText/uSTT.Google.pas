unit uSTT.Google;

interface

uses uSTT,
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.IniFiles,
  System.IOUtils,
  System.Net.URLClient,
  REST.Client,
  REST.Types,
  System.NetEncoding,
  REST.Authenticator.EnhancedOAuth,
  uGoogleSignIn
  ;

type
  TGoogleSpeechToText = class(TBaseSpeechToText)
  strict private
    FSignIn : TGoogleSignIn;
    FSecretKey : string;
    function GetOAuth2: TEnhancedOAuth2Authenticator;
    function Base64EncodedFile(const filename:string): string;
    function CreateRequestJSON(const FilePath, ModelName: string): TJSONObject;
  public
    function SupportedFormats: TArray<string>; override;
    function TranscribeAudio(const FilePath, ModelName: string): string; override;
    // Opens the browser for the user to sign in, and returns
    procedure Authenticate;
    constructor Create(const AResourceKey: string; const ASecretKey: string; const AApplicationName: string; AHost: string; Settings: TIniFile);
    destructor Destroy; override;
    property OAuth2: TEnhancedOAuth2Authenticator read GetOAuth2;
    // For what happens when the user signs in, see uGoogleSignIn
    property SignIn: TGoogleSignIn read FSignIn;
  end;

implementation

{ TGoogleSpeechToText }

constructor TGoogleSpeechToText.Create(const AResourceKey: string; const ASecretKey: string;const AApplicationName: string; AHost: string; Settings: TIniFile);
begin
  inherited Create(AResourceKey, AApplicationName, AHost);
  if FHost = '' then
    FHost := 'https://speech.googleapis.com';
  FSecretKey := ASecretKey;
  FSignIn := TGoogleSignIn.Create(FResourceKey, FSecretKey, Settings);
end;

procedure TGoogleSpeechToText.Authenticate;
begin
  FSignIn.Start;
end;

function TGoogleSpeechToText.GetOAuth2: TEnhancedOAuth2Authenticator;
begin
  Result := FSignIn.OAuth2;
end;


function TGoogleSpeechToText.Base64EncodedFile(const filename:string): string;
var
  Lfs : TFileStream;
  LMem : TStringStream;
begin
  Lfs := nil;
  LMem := nil;
  Result := '';
  try
    Lfs := TFileStream.Create(filename, fmOpenRead);
    LMem := TStringStream.Create;
    if TNetEncoding.Base64String.Encode(Lfs, LMem) > 0 then
    begin
      Result := LMem.DataString;
    end;
  finally
    FreeAndNil(Lfs);
    FreeAndNil(LMem);
  end;
end;

function TGoogleSpeechToText.SupportedFormats(): TArray<string>;
begin
  Result := ['flac', 'mp3', 'ogg', 'wav'];
end;

// The sample rate of the first frame of an MP3 file, or 0
function Mp3SampleRate(const AData: TBytes): Integer;
const
  RATES: array[0..2] of Integer = (44100, 48000, 32000);
var
  I, LRate: Integer;
begin
  Result := 0;
  I := 0;
  // An ID3v2 tag comes first. Its size is four groups of seven bits.
  if (Length(AData) > 10) and (AData[0] = Ord('I')) and (AData[1] = Ord('D')) and (AData[2] = Ord('3')) then
    I := 10 + (AData[6] shl 21) + (AData[7] shl 14) + (AData[8] shl 7) + AData[9];
  while I < Length(AData) - 2 do
  begin
    if (AData[I] = $FF) and (AData[I + 1] and $E0 = $E0) then
    begin
      LRate := (AData[I + 2] shr 2) and 3;
      if LRate < 3 then
        case (AData[I + 1] shr 3) and 3 of
          0: Exit(RATES[LRate] div 4); // MPEG 2.5
          2: Exit(RATES[LRate] div 2); // MPEG 2
          3: Exit(RATES[LRate]);       // MPEG 1
        end;
    end;
    Inc(I);
  end;
end;

// The rate in the header of an Ogg Opus file, or the 48000 all of it decodes to
function OpusSampleRate(const AData: TBytes): Integer;
const
  MAGIC: array[0..7] of Byte = (Ord('O'), Ord('p'), Ord('u'), Ord('s'), Ord('H'), Ord('e'), Ord('a'), Ord('d'));
var
  I, LRate: Integer;
begin
  Result := 48000;
  for I := 0 to Length(AData) - 16 do
    if CompareMem(@AData[I], @MAGIC[0], Length(MAGIC)) then
    begin
      LRate := PInteger(@AData[I + 12])^;
      if (LRate = 8000) or (LRate = 12000) or (LRate = 16000) or (LRate = 24000) then
        Result := LRate;
      Exit;
    end;
end;

function TGoogleSpeechToText.CreateRequestJSON(const FilePath, ModelName: string): TJSONObject;
var
  LConfig: TJSONObject;
  LExt: string;
  LRate: Integer;
begin
  LConfig := TJSONObject.Create;
  Result := TJSONObject.Create;
  Result.AddPair('config', LConfig);
  // WAV and FLAC files say themselves what they hold. The others need the
  // encoding and the sample rate.
  LExt := TPath.GetExtension(FilePath).ToLower;
  LRate := 0;
  if LExt = '.mp3' then
  begin
    LConfig.AddPair('encoding', 'MP3');
    LRate := Mp3SampleRate(TFile.ReadAllBytes(FilePath));
  end
  else if LExt = '.ogg' then
  begin
    LConfig.AddPair('encoding', 'OGG_OPUS');
    LRate := OpusSampleRate(TFile.ReadAllBytes(FilePath));
  end;
  if LRate > 0 then
    LConfig.AddPair('sampleRateHertz', TJSONNumber.Create(LRate));
  LConfig.AddPair('languageCode', 'en-US');
  LConfig.AddPair('model', 'default');
  Result.AddPair('audio', TJSONObject.Create.AddPair('content', Base64EncodedFile(FilePath)));
end;

destructor TGoogleSpeechToText.Destroy;
begin
  FreeAndNil(FSignIn);
  inherited;
end;

function TGoogleSpeechToText.TranscribeAudio(const FilePath, ModelName: string): string;
var
  LRestClient: TRESTClient;
  LRequest: TRESTRequest;
  LResponse: TRESTResponse;
  LJsonBody: TJSONObject;
  LReply, LPart: TJSONValue;
  LResults: TJSONArray;
begin
  if not IsFileSupported(FilePath) then
    raise Exception.Create('Unsupported file format');

  Result := '';
  LRestClient := TRESTClient.Create(FHost);
  try
    LRequest := TRESTRequest.Create(LRestClient);
    LResponse := TRESTResponse.Create(LRestClient);
    LRequest.Client := LRestClient;
    LRequest.Response := LResponse;
    LRequest.Method := rmPOST;
    LRequest.Resource := '/v1p1beta1/speech:recognize'; // v1 has no MP3
    FSignIn.Prepare;
    LRestClient.Authenticator := FSignIn.OAuth2;

    LJsonBody := CreateRequestJSON(FilePath, ModelName);
    try
      LRequest.AddBody(LJsonBody.ToJSON, ctAPPLICATION_JSON);
    finally
      LJsonBody.Free;
    end;
    LRequest.ReadTimeout := 120000; // the default of 30 seconds can be too short
    FRequests.Execute(LRequest);
    CheckStatus(LResponse.StatusCode, LResponse.StatusText, LResponse.Content);

    // One result for each part of the audio, and none for silence
    LReply := TJSONObject.ParseJSONValue(LResponse.Content);
    try
      if Assigned(LReply) and LReply.TryGetValue<TJSONArray>('results', LResults) then
        for LPart in LResults do
          Result := Result + LPart.GetValue<string>('alternatives[0].transcript', '');
    finally
      LReply.Free;
    end;
  finally
    LRestClient.Free; // and what it owns
  end;
end;

end.
