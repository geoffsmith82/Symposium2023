program ResponsesDemo;

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  System.Generics.Collections,
  ApiKeyStore in '..\..\..\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\..\..\ApiKeyStore\ApiKeyStore.Windows.pas',
  uAttributes in '..\..\uAttributes.pas',
  uLLM in '..\..\uLLM.pas',
  uAIRequest in '..\..\uAIRequest.pas',
  uLLM.Functions in '..\..\uLLM.Functions.pas',
  uLLM.OpenAI.Responses.Types in '..\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\uLLM.OpenAI.Responses.pas',
  uLLM.OpenAI.Responses.Streaming in '..\uLLM.OpenAI.Responses.Streaming.pas';

type
  TDemoTools = class
  public
    [FunctionDescription('Get the current temperature in a given city, in Celsius.')]
    function GetWeather(
      [ParamDescription('City name, e.g. Sydney')] City: string): string;
  end;

function TDemoTools.GetWeather(City: string): string;
begin
  // Canned answer — just enough to prove the round-trip works.
  if SameText(City, 'Sydney') then
    Result := '{"city":"Sydney","temperature_c":22,"conditions":"sunny"}'
  else if SameText(City, 'Reykjavik') then
    Result := '{"city":"Reykjavik","temperature_c":3,"conditions":"overcast"}'
  else
    Result := Format('{"city":"%s","temperature_c":15,"conditions":"unknown"}', [City]);
end;

procedure WebSearchTest(const AAPIKey: string);
var
  LSvc: TOpenAIResponses;
  LParams: TResponseCreateParams;
  LResp: TResponseObject;
  LItem: TResponseOutputItem;
  LPart: TResponseContentPart;
  LAnn: TResponseAnnotation;
  i, j, k: Integer;
  LQueryCount, LCitationCount: Integer;
begin
  Writeln;
  Writeln('--- built-in web_search test ---');
  LSvc := TOpenAIResponses.Create(AAPIKey);
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := DEFAULT_MODEL_OPENAI;
    LParams.InputText :=
      'In one short sentence, what was the top technology news story today? Cite a source.';
    LParams.AddBuiltInTool(rtkWebSearch);

    LResp := LSvc.CreateResponse(LParams);
    try
      Writeln('status: ', LResp.Status);
      Writeln('answer: ', LResp.OutputText);

      LQueryCount := 0;
      LCitationCount := 0;
      for i := 0 to LResp.Output.Count - 1 do
      begin
        LItem := LResp.Output[i];
        if SameText(LItem.ItemType, 'web_search_call') then
        begin
          for j := 0 to LItem.WebSearchQueries.Count - 1 do
          begin
            Inc(LQueryCount);
            Writeln('  query: ', LItem.WebSearchQueries[j]);
          end;
        end
        else if SameText(LItem.ItemType, 'message') then
        begin
          for j := 0 to LItem.Content.Count - 1 do
          begin
            LPart := LItem.Content[j];
            for k := 0 to LPart.Annotations.Count - 1 do
            begin
              LAnn := LPart.Annotations[k];
              if LAnn.Kind = rakURLCitation then
              begin
                Inc(LCitationCount);
                Writeln('  cite: ', LAnn.Title, ' <', LAnn.URL, '>');
              end;
            end;
          end;
        end;
      end;
      Writeln('queries=', LQueryCount, ' citations=', LCitationCount);
    finally
      LResp.Free;
    end;
  finally
    LParams.Free;
    LSvc.Free;
  end;
end;

procedure ToolCallTest(const AAPIKey: string);
var
  LSvc: TOpenAIResponses;
  LTools: TDemoTools;
  LParams: TResponseCreateParams;
  LResp: TResponseObject;
begin
  Writeln;
  Writeln('--- tool-calling test ---');
  LSvc := TOpenAIResponses.Create(AAPIKey);
  LTools := TDemoTools.Create;
  LParams := TResponseCreateParams.Create;
  try
    LSvc.Functions.RegisterFunction(@TDemoTools.GetWeather, LTools);
    LParams.Model := DEFAULT_MODEL_OPENAI;
    LParams.Instructions := 'Use the provided tools when they can answer the user.';
    LParams.InputText :=
      'What is the weather in Sydney and Reykjavik right now? Answer in one short sentence.';

    LResp := LSvc.RunWithTools(LParams);
    try
      Writeln('final status: ', LResp.Status);
      Writeln('final text:   ', LResp.OutputText);
      Writeln('total tokens: ', LResp.Usage.TotalTokens);
    finally
      LResp.Free;
    end;
  finally
    LParams.Free;
    LTools.Free;
    LSvc.Free;
  end;
end;

procedure StreamingTest(const AAPIKey: string);
var
  LStream: TOpenAIResponsesStream;
  LParams: TResponseCreateParams;
begin
  Writeln;
  Writeln('--- streaming test ---');
  LStream := TOpenAIResponsesStream.Create(AAPIKey);
  LParams := TResponseCreateParams.Create;
  try
    LParams.Model := DEFAULT_MODEL_OPENAI;
    LParams.InputText := 'Count from one to five slowly, one number per line.';
    LStream.OnEvent :=
      procedure(const E: TResponseStreamEvent)
      begin
        case E.Kind of
          rseOutputTextDelta:
            Write(E.Delta);
          rseCompleted:
            begin
              Writeln;
              if Assigned(E.FinalResponse) then
                Writeln('[completed — status=', E.FinalResponse.Status,
                  ' tokens=', E.FinalResponse.Usage.TotalTokens, ']');
            end;
          rseFailed, rseError:
            Writeln(sLineBreak, '[stream error: ', E.EventName, ']');
        end;
      end;
    LStream.Run(LParams);
  finally
    LParams.Free;
    LStream.Free;
  end;
end;

procedure SmokeTest;
var
  LAPIKey: string;
  LSvc: TOpenAIResponses;
  LParams: TResponseCreateParams;
  LResponse: TResponseObject;
  LRetrieved: TResponseObject;
begin
  LAPIKey := TApiKeyStore.GetInstance.LoadApiKey('chatgpt_apikey');
  if LAPIKey = '' then
    LAPIKey := GetEnvironmentVariable('OPENAI_API_KEY');
  if LAPIKey = '' then
  begin
    Writeln('No OpenAI key found in ApiKeyStore (chatgpt_apikey) or OPENAI_API_KEY env var.');
    Exit;
  end;

  LSvc := TOpenAIResponses.Create(LAPIKey);
  try
    LParams := TResponseCreateParams.Create;
    try
      LParams.Model := DEFAULT_MODEL_OPENAI;
      LParams.InputText := 'Say hi in exactly three words.';
      LResponse := LSvc.CreateResponse(LParams);
      try
        Writeln('id:       ', LResponse.ID);
        Writeln('status:   ', LResponse.Status);
        Writeln('model:    ', LResponse.Model);
        Writeln('text:     ', LResponse.OutputText);
        Writeln('in tok:   ', LResponse.Usage.InputTokens);
        Writeln('out tok:  ', LResponse.Usage.OutputTokens);
        Writeln('tot tok:  ', LResponse.Usage.TotalTokens);

        Writeln;
        Writeln('--- retrieve round-trip ---');
        LRetrieved := LSvc.RetrieveResponse(LResponse.ID);
        try
          Writeln('retrieved status: ', LRetrieved.Status);
        finally
          LRetrieved.Free;
        end;

        Writeln;
        Writeln('--- delete ---');
        LSvc.DeleteResponse(LResponse.ID);
        Writeln('deleted ok');

        StreamingTest(LAPIKey);
        ToolCallTest(LAPIKey);
        WebSearchTest(LAPIKey);
      finally
        LResponse.Free;
      end;
    finally
      LParams.Free;
    end;
  finally
    LSvc.Free;
  end;
end;

begin
  try
    SmokeTest;
  except
    on E: Exception do
    begin
      Writeln(Format('%s: %s', [E.ClassName, E.Message]));
      ExitCode := 1;
    end;
  end;
  if DebugHook <> 0 then
  begin
    Writeln;
    Write('Press ENTER to exit...');
    Readln;
  end;
end.
