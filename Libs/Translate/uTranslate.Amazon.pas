unit uTranslate.Amazon;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Hash,
  System.Generics.Collections,
  AWS.Translate,
  AWS.Runtime.ClientConfig,
  AWS.Runtime.Credentials,
  AWS.RegionEndpoints,
  AWS.RegionEndpoint,
  AWS.Internal.IRegionEndpoint,
  uTranslate
  ;

type
  TAmazonTranslate = class(TBaseTranslate)
  strict private
    FAccessKey: string;
    FSecretKey: string;
    FRegion: IRegionEndpointEx;
    FServiceURL: string;
    procedure LoadLanguages(AList: TObjectList<TLanguageInfo>);
  public
    constructor Create(const AccessKey, SecretKey: string; Region: string);
    function Translate(const SourceText: string; const toLang: string; const fromLang: string): string; override;
    function FromLanguages: TObjectList<TLanguageInfo>; override;
    function ToLanguages: TObjectList<TLanguageInfo>; override;
    // Set to use an endpoint other than the region's own
    property ServiceURL: string read FServiceURL write FServiceURL;
  end;

implementation

constructor TAmazonTranslate.Create(const AccessKey, SecretKey: string; Region: string);
begin
  inherited Create('');
  FAccessKey := AccessKey;
  FSecretKey := SecretKey;
  FRegion := TRegionEndpoint.GetEndpoint(Region, '');
end;

procedure TAmazonTranslate.LoadLanguages(AList: TObjectList<TLanguageInfo>);

  procedure Add(const ACode, AName: string);
  var
    LInfo: TLanguageInfo;
  begin
    LInfo := TLanguageInfo.Create;
    LInfo.LanguageCode := ACode;
    LInfo.LanguageName := AName;
    AList.Add(LInfo);
  end;

begin
  Add('de', 'German');
  Add('en', 'English');
  Add('es', 'Spanish');
  Add('fr', 'French');
  Add('it', 'Italian');
  Add('ja', 'Japanese');
  Add('ko', 'Korean');
  Add('pt', 'Portuguese');
  Add('zh', 'Chinese (Simplified)');
  Add('zh-TW', 'Chinese (Traditional)');
end;

function TAmazonTranslate.FromLanguages: TObjectList<TLanguageInfo>;
var
  LInfo: TLanguageInfo;
begin
  FFromLanguages.Clear;
  LInfo := TLanguageInfo.Create;
  LInfo.LanguageCode := 'auto';
  LInfo.LanguageName := 'auto';
  FFromLanguages.Add(LInfo);
  LoadLanguages(FFromLanguages);
  Result := FFromLanguages;
end;

function TAmazonTranslate.ToLanguages: TObjectList<TLanguageInfo>;
begin
  FToLanguages.Clear;
  LoadLanguages(FToLanguages);
  Result := FToLanguages;
end;

function TAmazonTranslate.Translate(const SourceText: string; const toLang: string; const fromLang: string): string;
var
  LAwsTranslate : TAmazonTranslateClient;
  LResponse : ITranslateTextResponse;
  Credentials : IAWSCredentials;
  Request : ITranslateTextRequest;
  Config : TAmazonTranslateConfig;
  ConfigRef : IClientConfig;
begin
  Credentials  := TBasicAWSCredentials.Create(FAccessKey, FSecretKey);
  Config := TAmazonTranslateConfig.Create;
  ConfigRef := Config;
  Config.RegionEndpoint := FRegion;
  if FServiceURL <> '' then
    Config.ServiceURL := FServiceURL;
  LAwsTranslate := TAmazonTranslateClient.Create(Credentials, ConfigRef);
  Request := TTranslateTextRequest.Create;
  if fromLang = '' then
    Request.SourceLanguageCode := 'auto'
  else
    Request.SourceLanguageCode := fromLang;
  Request.TargetLanguageCode := toLang;
  Request.Text := SourceText;
  try
    LResponse := LAwsTranslate.TranslateText(Request);
    Result := LResponse.TranslatedText;
  finally
    LAwsTranslate.Free;
  end;
end;

end.
