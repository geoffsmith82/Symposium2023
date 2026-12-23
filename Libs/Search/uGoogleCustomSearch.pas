unit uGoogleCustomSearch;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.JSON,
  REST.Client,
  REST.Types
  ;

type
  TGoogleSearchItem = record
    Title: string;
    Link: string;
    Snippet: string;
  end;

  TGoogleSearchInformation = record
    searchTime : Double;
    totalResults : Int64;
  end;

  TGoogleSearchResult = record
    Items: TArray<TGoogleSearchItem>;
    SearchInformation: TGoogleSearchInformation;
  end;

  // Google closes this API on 1 January 2027. It names Vertex AI Search as the
  // replacement for searching up to 50 sites.
  TGoogleCustomSearch = class
  strict private
    FApiKey: string;
    FCx: string;
    FRestClient: TRESTClient;
    FRestRequest: TRESTRequest;
    FRestResponse: TRESTResponse;
    function GetBaseURL: string;
    procedure SetBaseURL(const AValue: string);
  public
    constructor Create(const AApiKey, ACx: string);
    destructor Destroy; override;
    function Search(const AQuery: string; AStart: Integer = 1): TGoogleSearchResult;
    property BaseURL: string read GetBaseURL write SetBaseURL;
  end;

implementation


constructor TGoogleCustomSearch.Create(const AApiKey, ACx: string);
begin
  inherited Create;
  FApiKey := AApiKey;
  FCx := ACx;

  FRestClient := TRESTClient.Create('https://www.googleapis.com/customsearch/v1');
  FRestRequest := TRESTRequest.Create(nil);
  FRestResponse := TRESTResponse.Create(nil);

  FRestRequest.Client := FRestClient;
  FRestRequest.Response := FRestResponse;
  FRestRequest.Method := TRESTRequestMethod.rmGET;
end;

function TGoogleCustomSearch.GetBaseURL: string;
begin
  Result := FRestClient.BaseURL;
end;

procedure TGoogleCustomSearch.SetBaseURL(const AValue: string);
begin
  FRestClient.BaseURL := AValue;
end;

destructor TGoogleCustomSearch.Destroy;
begin
  FreeAndNil(FRestRequest);
  FreeAndNil(FRestResponse);
  FreeAndNil(FRestClient);

  inherited Destroy;
end;

function TGoogleCustomSearch.Search(const AQuery: string; AStart: Integer = 1): TGoogleSearchResult;
var
  LJsonResult, LJsonItem: TJSONObject;
  LJsonItems: TJSONArray;
  LSearchItem: TGoogleSearchItem;
  i : Integer;
begin
  Result := Default(TGoogleSearchResult);
  FRestRequest.Params.Clear;

  FRestRequest.AddParameter('key', FApiKey, TRESTRequestParameterKind.pkGETorPOST);
  FRestRequest.AddParameter('cx', FCx, TRESTRequestParameterKind.pkGETorPOST);
  FRestRequest.AddParameter('q', AQuery, TRESTRequestParameterKind.pkGETorPOST);
  FRestRequest.AddParameter('start', AStart.ToString, TRESTRequestParameterKind.pkGETorPOST);

  FRestRequest.Execute;

  if FRestResponse.StatusCode = 200 then
  begin
    LJsonResult := TJSONObject.ParseJSONValue(FRestResponse.JSONText) as TJSONObject;
    try
      // There is no "items" when nothing was found
      if LJsonResult.TryGetValue<TJSONArray>('items', LJsonItems) then
      begin
        SetLength(Result.Items, LJsonItems.Count);
        for i := 0 to LJsonItems.Count - 1 do
        begin
          LJsonItem := LJsonItems[i] as TJSONObject;
          LSearchItem.Title := LJsonItem.GetValue<string>('title', '');
          LSearchItem.Link := LJsonItem.GetValue<string>('link', '');
          LSearchItem.Snippet := LJsonItem.GetValue<string>('snippet', '');
          Result.Items[i] := LSearchItem;
        end;
      end;
      Result.SearchInformation.searchTime := LJsonResult.GetValue<Double>('searchInformation.searchTime', 0);
      Result.SearchInformation.totalResults :=
        StrToInt64Def(LJsonResult.GetValue<string>('searchInformation.totalResults', ''), 0);
    finally
      FreeAndNil(LJsonResult);
    end;
  end
  else
    raise Exception.CreateFmt('Error: %d %s', [FRestResponse.StatusCode, FRestResponse.StatusText]);
end;

end.
