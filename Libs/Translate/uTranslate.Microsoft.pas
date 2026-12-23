unit uTranslate.Microsoft;

interface
uses
  System.Generics.Collections,
  System.SysUtils,
  System.Classes,
  System.JSON,
  REST.Types,
  REST.Client,
  REST.Response.Adapter,
  uTranslate
  ;
type
  TMicrosoftTranslate = class(TBaseTranslate)
  private
    FRESTClient: TRESTClient;
    FRESTRequest: TRESTRequest;
    FRESTResponse: TRESTResponse;
    FRegion: string;
    procedure LoadLanguages(AList: TObjectList<TLanguageInfo>);
    procedure CheckResponse;
  public
    constructor Create(const SubscriptionKey, Endpoint: string);
    destructor Destroy; override;
    function Translate(const SourceText: string; const toLang: string; const fromLang: string): string; override;
    function FromLanguages: TObjectList<TLanguageInfo>; override;
    function ToLanguages: TObjectList<TLanguageInfo>; override;
    // e.g. australiaeast. Set it unless the key is for a global resource
    property Region: string read FRegion write FRegion;
  end;
implementation

constructor TMicrosoftTranslate.Create(const SubscriptionKey, Endpoint: string);
begin
  inherited Create(SubscriptionKey);
  FRESTClient := TRESTClient.Create(nil);
  FRESTClient.BaseURL := Endpoint;
  FRESTRequest := TRESTRequest.Create(nil);
  FRESTResponse := TRESTResponse.Create(nil);
  FRESTRequest.Client := FRESTClient;
  FRESTRequest.Response := FRESTResponse;
end;

procedure TMicrosoftTranslate.CheckResponse;
begin
  if (FRESTResponse.StatusCode < 200) or (FRESTResponse.StatusCode > 299) then
    raise Exception.CreateFmt('Microsoft Translator: %d %s', [FRESTResponse.StatusCode, FRESTResponse.Content]);
end;

procedure TMicrosoftTranslate.LoadLanguages(AList: TObjectList<TLanguageInfo>);
var
  LReply: TJSONValue;
  LLanguages: TJSONObject;
  LPair: TJSONPair;
  LInfo: TLanguageInfo;
begin
  FRESTRequest.Params.Clear;
  FRESTRequest.ClearBody;
  FRESTRequest.Method := rmGET;
  FRESTRequest.Resource := 'languages';
  FRESTRequest.AddParameter('api-version', '3.0', pkQUERY);
  FRESTRequest.AddParameter('scope', 'translation', pkQUERY);
  FRESTRequest.Execute;
  CheckResponse;

  LReply := TJSONObject.ParseJSONValue(FRESTResponse.Content);
  try
    if Assigned(LReply) and LReply.TryGetValue<TJSONObject>('translation', LLanguages) then
      for LPair in LLanguages do
      begin
        LInfo := TLanguageInfo.Create;
        AList.Add(LInfo);
        LInfo.LanguageCode := LPair.JsonString.Value;
        LInfo.LanguageName := LPair.JsonValue.GetValue<string>('name', LInfo.LanguageCode);
      end;
  finally
    LReply.Free;
  end;
end;

destructor TMicrosoftTranslate.Destroy;
begin
  FreeAndNil(FRESTClient);
  FreeAndNil(FRESTResponse);
  FreeAndNil(FRESTRequest);

  inherited;
end;

function TMicrosoftTranslate.FromLanguages: TObjectList<TLanguageInfo>;
var
  LInfo: TLanguageInfo;
begin
  FFromLanguages.Clear;
  // The service detects the language when it is not told
  LInfo := TLanguageInfo.Create;
  LInfo.LanguageName := 'auto';
  LInfo.LanguageCode := 'auto';
  FFromLanguages.Add(LInfo);
  LoadLanguages(FFromLanguages);
  Result := FFromLanguages;
end;

function TMicrosoftTranslate.ToLanguages: TObjectList<TLanguageInfo>;
begin
  FToLanguages.Clear;
  LoadLanguages(FToLanguages);
  Result := FToLanguages;
end;

function TMicrosoftTranslate.Translate(const SourceText: string; const toLang: string; const fromLang: string): string;
var
  LBody: TJSONArray;
  LReply: TJSONValue;
begin
  if SourceText.Trim.IsEmpty or toLang.Trim.IsEmpty then
    Exit('');

  FRESTRequest.Params.Clear;
  FRESTRequest.ClearBody;
  FRESTRequest.Method := rmPOST;
  FRESTRequest.Resource := 'translate';
  FRESTRequest.AddParameter('api-version', '3.0', pkQUERY);
  FRESTRequest.AddParameter('to', toLang, pkQUERY);
  // Without "from" the language is detected; "auto" is not a language code
  if not fromLang.Trim.IsEmpty and not SameText(fromLang, 'auto') then
    FRESTRequest.AddParameter('from', fromLang, pkQUERY);
  // The key can be sent as it is, with no need to fetch a token first
  FRESTRequest.AddParameter('Ocp-Apim-Subscription-Key', FAPIKey, pkHTTPHEADER, [poDoNotEncode]);
  if FRegion <> '' then
    FRESTRequest.AddParameter('Ocp-Apim-Subscription-Region', FRegion, pkHTTPHEADER, [poDoNotEncode]);
  LBody := TJSONArray.Create(TJSONObject.Create.AddPair('text', SourceText));
  try
    FRESTRequest.AddBody(LBody.ToJSON, ctAPPLICATION_JSON);
  finally
    LBody.Free;
  end;
  FRESTRequest.Execute;
  CheckResponse;

  LReply := TJSONObject.ParseJSONValue(FRESTResponse.Content);
  try
    if Assigned(LReply) then
      Result := LReply.GetValue<string>('[0].translations[0].text', '')
    else
      Result := '';
  finally
    LReply.Free;
  end;
end;

end.

