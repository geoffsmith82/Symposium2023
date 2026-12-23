unit uOpenAIRelay;

// Passes a request on to OpenAI and brings back whatever it answers.

interface

type
  TRelayReply = record
    StatusCode: Integer;
    ContentType: string;
    Body: string;
  end;

const
  OPENAI_URL = 'https://api.openai.com';

// AMethod is GET or POST. A refusal is an answer like any other, so the caller
// gets OpenAI's own status and error message. A streamed answer arrives whole.
function RelayRequest(const AMethod, AURL, AApiKey, ABody: string): TRelayReply;

implementation

uses
  System.SysUtils,
  System.Classes,
  System.Net.URLClient,
  System.Net.HttpClient;

function RelayRequest(const AMethod, AURL, AApiKey, ABody: string): TRelayReply;
var
  LClient: THTTPClient;
  LRequest: IHTTPRequest;
  LResponse: IHTTPResponse;
  LBody: TStringStream;
begin
  LBody := TStringStream.Create(ABody, TEncoding.UTF8);
  LClient := THTTPClient.Create;
  try
    LClient.ResponseTimeout := 600000; // reasoning models can think for minutes
    LRequest := LClient.GetRequest(AMethod, AURL);
    LRequest.AddHeader('Authorization', 'Bearer ' + AApiKey);
    if ABody <> '' then
    begin
      LRequest.AddHeader('Content-Type', 'application/json');
      LRequest.SourceStream := LBody;
    end;
    LResponse := LClient.Execute(LRequest);
    Result.StatusCode := LResponse.StatusCode;
    Result.ContentType := LResponse.HeaderValue['Content-Type'];
    Result.Body := LResponse.ContentAsString(TEncoding.UTF8);
  finally
    LClient.Free;
    LBody.Free;
  end;
end;

end.
