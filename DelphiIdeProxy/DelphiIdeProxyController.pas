unit DelphiIdeProxyController;

interface

uses
  System.SysUtils,
  System.IOUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  Web.HTTPApp,
  MVCFramework,
  MVCFramework.Commons
  ;

type
  [MVCPath('/')]
  TDelphiIdeProxyController = class(TMVCController)
  protected
    procedure OnBeforeAction(AContext: TWebContext; const AActionName: string; var AHandled: Boolean); override;
    procedure OnAfterAction(AContext: TWebContext; const AActionName: string); override;
  private
    FAPiKeyId: string;
    procedure Relay(const AMethod, APath, ABody: string);

  public
    [MVCPath('/v1/chat/completions')]
    [MVCHTTPMethod([httpPOST])]
    procedure CreateCompletion;

    [MVCPath('/v1/models')]
    [MVCHTTPMethod([httpGET])]
    procedure GetModels;
  end;

implementation

uses
  uOpenAIRelay,
  MVCFramework.Logger,
  System.DateUtils
  ;


procedure TDelphiIdeProxyController.CreateCompletion;
var
  RequestBody: TJSONObject;
  OriginalMessages, NewMessages: TJSONArray;
  MessageObj, CopiedObj: TJSONObject;
  i: Integer;
  SystemMsg: string;
begin
  RequestBody := TJSONObject.ParseJSONValue(Context.Request.Body) as TJSONObject;
  if not Assigned(RequestBody) then
    raise EMVCException.Create(HTTP_STATUS.BadRequest, 'Request body must be a JSON object');

  try
    // Retrieve or create the original messages array
    OriginalMessages := RequestBody.GetValue<TJSONArray>('messages');
    if not Assigned(OriginalMessages) then
      OriginalMessages := TJSONArray.Create;

    // Create a new messages array
    NewMessages := TJSONArray.Create;

    // Add the system message first
    MessageObj := TJSONObject.Create;
    MessageObj.AddPair('role', 'system');
    SystemMsg := TPath.Combine(TPath.GetDirectoryName(ParamStr(0)), 'Data\SystemMsg.txt');
    if TFile.Exists(SystemMsg) then
      SystemMsg := TFile.ReadAllText(SystemMsg)
    else
      SystemMsg := '';
    MessageObj.AddPair('content', 'You are a helpful assistant inside the Delphi IDE. ' + SystemMsg);
    NewMessages.AddElement(MessageObj);

    // Append the original messages
    for i := 0 to OriginalMessages.Count - 1 do
    begin
      CopiedObj := OriginalMessages.Items[i].Clone as TJSONObject;
      NewMessages.AddElement(CopiedObj);
    end;

    // Replace the messages array in the request
    RequestBody.RemovePair('messages');
    RequestBody.AddPair('messages', NewMessages);

    // Proxy the request
    Relay('POST', '/v1/chat/completions', RequestBody.ToJSON);
  finally
    FreeAndNil(RequestBody);
  end;
end;

procedure TDelphiIdeProxyController.GetModels;
begin
  Relay('GET', '/v1/models', '');
end;

procedure TDelphiIdeProxyController.OnAfterAction(AContext: TWebContext; const AActionName: string);
begin
  inherited;
end;

procedure TDelphiIdeProxyController.OnBeforeAction(AContext: TWebContext; const AActionName: string; var AHandled: Boolean);
var
  LParts: TArray<string>;
begin
  inherited;
  FAPiKeyId := '';
  LParts := Context.Request.Headers['Authorization'].Split([' ']);
  if Length(LParts) >= 2 then
    FAPiKeyId := LParts[1]
  else if Length(LParts) = 1 then
    FAPiKeyId := LParts[0];
end;

procedure TDelphiIdeProxyController.Relay(const AMethod, APath, ABody: string);
var
  LReply: TRelayReply;
begin
  LReply := RelayRequest(AMethod, OPENAI_URL + APath, FAPiKeyId, ABody);
  // The IDE shows OpenAI's own error message when it gets it as it was sent
  Context.Response.StatusCode := LReply.StatusCode;
  ContentType := LReply.ContentType;
  Render(LReply.Body);
end;

end.

