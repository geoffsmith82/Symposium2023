program WeatherMCPService;

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Net.HttpClient,
  System.NetEncoding,
  System.Generics.Collections,
  System.IOUtils,
  System.RTTI,
  MCP.BaseService in '..\Libs\MCP\MCP.BaseService.pas',
  MCP.Attributes in '..\Libs\MCP\MCP.Attributes.pas',
  MCP.ServiceInterface in '..\Libs\MCP\MCP.ServiceInterface.pas',
  MCP.MethodProcessor in '..\Libs\MCP\MCP.MethodProcessor.pas',
  WeatherApi in 'WeatherApi.pas',
  WeatherService in 'WeatherService.pas',
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  MCP.Prompts in '..\Libs\MCP\MCP.Prompts.pas',
  MCP.Resources in '..\Libs\MCP\MCP.Resources.pas',
  MCP.OAuth.Common in '..\Libs\MCP\MCP.OAuth.Common.pas',
  MCP.Server.SignIn in '..\Libs\MCP\MCP.Server.SignIn.pas',
  MCP.Server.Tokens in '..\Libs\MCP\MCP.Server.Tokens.pas',
  MCP.Server.Crypto in '..\Libs\MCP\MCP.Server.Crypto.pas',
  MCP.Server.Http in '..\Libs\MCP\MCP.Server.Http.pas';

// Main program entry point. Runs as a local program, or with --http at a web
// address: see RunMCPService.
var
  APIKeyStore: TApiKeyStore;
  APIKey: string;
begin
  try
    // Check for API key in command line arguments
    if (ParamCount >= 1) and not ParamStr(1).StartsWith('--') then
      APIKey := ParamStr(1)
    else
    begin
      // If no API key provided, check for environment variable
      APIKey := GetEnvironmentVariable('WEATHER_API_KEY');
      if APIKey.IsEmpty then
      begin
        APIKeyStore := TApiKeyStore.GetInstance;
        APIKey := APIKeyStore.LoadApiKey('WEATHER_API_KEY');
      end;
    end;

    // Create and run the service
    RunMCPService(
      function: TMCPBaseService
      begin
        Result := TWeatherMCPService.Create(APIKey);
      end,
      function: string
      begin
        Result := TApiKeyStore.GetInstance.LoadApiKey('MCP_SERVER_KEY');
      end);
  except
    on E: Exception do
    begin
      var ErrorObj := TJSONObject.Create;
      try
        ErrorObj.AddPair('jsonrpc', '2.0');
        ErrorObj.AddPair('id', TJSONNull.Create);

        var Error := TJSONObject.Create;
        Error.AddPair('code', TJSONNumber.Create(-32603));
        Error.AddPair('message', 'Service initialization error: ' + E.Message);

        ErrorObj.AddPair('error', Error);

        WriteLn(ErrorObj.ToString);
      finally
        ErrorObj.Free;
      end;
    end;
  end;
end.
