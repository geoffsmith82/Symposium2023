unit uTTS.Amazon.Polly;

interface

uses
  System.Classes,
  System.SysUtils,
  System.JSON,
  System.Generics.Collections,
  System.Net.URLClient,
  System.Net.HttpClient,
  System.NetEncoding,
  System.Hash,
  Data.Cloud.AmazonAPI,
  Data.Cloud.CloudAPI,
  AWS.Polly,
  AWS.Runtime.ClientConfig,
  AWS.Runtime.Credentials,
  AWS.RegionEndpoints,
  AWS.RegionEndpoint,
  uTTS
  ;

type
  TAmazonPollyService = class(TBaseTextToSpeech)
  private
    FAccessKey : string;
    FSecretKey: string;
    FRegion: IRegionEndpointEx;
    FServiceURL: string;
    // The engine to use for each voice id
    FEngines: TDictionary<string, string>;
    function CreateClient: TAmazonPollyClient;
  protected
    function GetVoices: TObjectList<TVoiceInfo>; override;
  public
    constructor Create(const AccountName:string; const AccountKey: string; const Region: string);
    destructor Destroy; override;
    function TextToSpeech(text: string; VoiceName: string = ''): TMemoryStream; override;
    // Set to use an endpoint other than the region's own
    property ServiceURL: string read FServiceURL write FServiceURL;
  end;

implementation

constructor TAmazonPollyService.Create(const AccountName:string; const AccountKey: string; const Region: string);
begin
  inherited Create('', '');
  FAccessKey := AccountName;
  FSecretKey := AccountKey;
  FEngines := TDictionary<string, string>.Create;
  FDefaultVoice := 'Olivia';

  FRegion := TRegionEndpoint.GetEndpoint(Region, '');
end;

destructor TAmazonPollyService.Destroy;
begin
  FEngines.Free;
  inherited;
end;

function TAmazonPollyService.CreateClient: TAmazonPollyClient;
var
  LConfig: TAmazonPollyConfig;
  LConfigRef: IClientConfig;
  LCredentials: IAWSCredentials;
begin
  LCredentials := TBasicAWSCredentials.Create(FAccessKey, FSecretKey);
  LConfig := TAmazonPollyConfig.Create;
  LConfigRef := LConfig;
  LConfig.RegionEndpoint := FRegion;
  if FServiceURL <> '' then
    LConfig.ServiceURL := FServiceURL;
  Result := TAmazonPollyClient.Create(LCredentials, LConfigRef);
end;

function TAmazonPollyService.GetVoices: TObjectList<TVoiceInfo>;
var
  LPolly : TAmazonPollyClient;
  LRequest : IDescribeVoicesRequest;
  LResponse : IDescribeVoicesResponse;
  LPollyVoice : TVoice;
  i : Integer;
  LVoice : TVoiceInfo;
begin
  if FVoicesInfo.Count = 0 then
  begin
    LPolly := CreateClient;
    try
      LRequest := TDescribeVoicesRequest.Create;
      LResponse := LPolly.DescribeVoices(LRequest);
      for i  := 0 to LResponse.Voices.Count - 1 do
      begin
        LPollyVoice := LResponse.Voices[i];
        LVoice := TVoiceInfo.Create;
        LVoice.VoiceName := LPollyVoice.Name;
        LVoice.VoiceId := LPollyVoice.Id.Value;
        LVoice.VoiceGender := LPollyVoice.Gender.Value;
        FVoicesInfo.Add(LVoice);
        if LPollyVoice.SupportedEngines.Contains('neural') or (LPollyVoice.SupportedEngines.Count = 0) then
          FEngines.AddOrSetValue(LVoice.VoiceId, 'neural')
        else
          FEngines.AddOrSetValue(LVoice.VoiceId, LPollyVoice.SupportedEngines[0]);
      end;
    finally
      LResponse := nil;
      FreeAndNil(LPolly);
    end;
  end;
  Result := FVoicesInfo;
end;

function TAmazonPollyService.TextToSpeech(text, VoiceName: string): TMemoryStream;
var
  LPolly : TAmazonPollyClient;
  LRequest : ISynthesizeSpeechRequest;
  LResponse : ISynthesizeSpeechResponse;
  LEngine : string;
begin
  if VoiceName.IsEmpty then
    VoiceName := FDefaultVoice;
  // Asking for an engine the voice does not have is an error
  GetVoices;
  if not FEngines.TryGetValue(VoiceName, LEngine) then
    raise Exception.CreateFmt('Amazon Polly has no voice "%s"', [VoiceName]);

  LPolly := CreateClient;
  try
    LRequest := TSynthesizeSpeechRequest.Create;
    LRequest.Text := text;
    LRequest.OutputFormat := 'mp3';
    LRequest.VoiceId := VoiceName;
    LRequest.SetEngine(LEngine);
    LResponse := LPolly.SynthesizeSpeech(LRequest);
    Result := TMemoryStream.Create;
    Result.CopyFrom(LResponse.AudioStream, LResponse.AudioStream.Size);
  finally
    FreeAndNil(LPolly);
  end;
end;

end.
