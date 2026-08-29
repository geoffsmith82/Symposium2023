unit uLLM.OpenAI.Responses.Streaming;

// Streaming support for the OpenAI Responses API (SSE, text/event-stream).
//
// Usage:
//   LStream := TOpenAIResponsesStream.Create(APIKey);
//   LStream.OnEvent := procedure(const E: TResponseStreamEvent)
//     begin
//       if E.Kind = rseOutputTextDelta then Write(E.Delta);
//     end;
//   LStream.Run(LParams);   // blocks the calling thread until the stream ends.
//
// Run() is synchronous — if you need a background thread, wrap the call in a
// TTask or TThread. FOnEvent is invoked on the same thread that called Run.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Net.HttpClient,
  System.Net.URLClient,
  uLLM.OpenAI.Responses.Types;

type
  TResponseStreamEventKind = (
    rseUnknown,
    rseCreated,
    rseInProgress,
    rseOutputItemAdded,
    rseOutputItemDone,
    rseContentPartAdded,
    rseContentPartDone,
    rseOutputTextDelta,
    rseOutputTextDone,
    rseRefusalDelta,
    rseRefusalDone,
    rseFunctionCallArgumentsDelta,
    rseFunctionCallArgumentsDone,
    rseReasoningSummaryDelta,
    rseReasoningSummaryDone,
    rseCompleted,
    rseFailed,
    rseIncomplete,
    rseError
  );

  TResponseStreamEvent = record
    Kind: TResponseStreamEventKind;
    EventName: string;
    Delta: string;
    ItemIndex: Integer;
    ContentIndex: Integer;
    Data: TJSONObject;        // parsed SSE data payload (not owned by caller)
    FinalResponse: TResponseObject; // non-nil on rseCompleted/rseIncomplete/rseFailed; not owned by caller
  end;

  TResponseStreamEventProc = reference to procedure(const AEvent: TResponseStreamEvent);

  EOpenAIResponsesStreamError = class(Exception);

  TOpenAIResponsesStream = class
  private
    FAPIKey: string;
    FBaseURL: string;
    FOnEvent: TResponseStreamEventProc;
    function MapEventName(const AName: string): TResponseStreamEventKind;
    procedure DispatchFrame(const AEventName, ADataJSON: string);
  public
    constructor Create(const APIKey: string);
    procedure Run(AParams: TResponseCreateParams);
    property BaseURL: string read FBaseURL write FBaseURL;
    property OnEvent: TResponseStreamEventProc read FOnEvent write FOnEvent;
  end;

implementation

uses
  uLLM.OpenAI.Responses;

constructor TOpenAIResponsesStream.Create(const APIKey: string);
begin
  inherited Create;
  FAPIKey := APIKey;
  FBaseURL := 'https://api.openai.com';
end;

function TOpenAIResponsesStream.MapEventName(
  const AName: string): TResponseStreamEventKind;
begin
  if AName = 'response.created' then Exit(rseCreated);
  if AName = 'response.in_progress' then Exit(rseInProgress);
  if AName = 'response.output_item.added' then Exit(rseOutputItemAdded);
  if AName = 'response.output_item.done' then Exit(rseOutputItemDone);
  if AName = 'response.content_part.added' then Exit(rseContentPartAdded);
  if AName = 'response.content_part.done' then Exit(rseContentPartDone);
  if AName = 'response.output_text.delta' then Exit(rseOutputTextDelta);
  if AName = 'response.output_text.done' then Exit(rseOutputTextDone);
  if AName = 'response.refusal.delta' then Exit(rseRefusalDelta);
  if AName = 'response.refusal.done' then Exit(rseRefusalDone);
  if AName = 'response.function_call_arguments.delta' then Exit(rseFunctionCallArgumentsDelta);
  if AName = 'response.function_call_arguments.done' then Exit(rseFunctionCallArgumentsDone);
  if (AName = 'response.reasoning_summary_text.delta') or
     (AName = 'response.reasoning_summary.delta') then Exit(rseReasoningSummaryDelta);
  if (AName = 'response.reasoning_summary_text.done') or
     (AName = 'response.reasoning_summary.done') then Exit(rseReasoningSummaryDone);
  if AName = 'response.completed' then Exit(rseCompleted);
  if AName = 'response.failed' then Exit(rseFailed);
  if AName = 'response.incomplete' then Exit(rseIncomplete);
  if AName = 'error' then Exit(rseError);
  Result := rseUnknown;
end;

procedure TOpenAIResponsesStream.DispatchFrame(
  const AEventName, ADataJSON: string);
var
  LEvt: TResponseStreamEvent;
  LJSON: TJSONValue;
  LObj: TJSONObject;
  LVal: TJSONValue;
  LRespVal: TJSONValue;
  LFinal: TResponseObject;
begin
  if not Assigned(FOnEvent) then Exit;
  if ADataJSON = '' then Exit;

  LJSON := TJSONObject.ParseJSONValue(ADataJSON);
  if not (LJSON is TJSONObject) then
  begin
    LJSON.Free;
    Exit;
  end;
  LObj := TJSONObject(LJSON);
  LFinal := nil;
  try
    LEvt := Default(TResponseStreamEvent);
    LEvt.EventName := AEventName;
    if AEventName <> '' then
      LEvt.Kind := MapEventName(AEventName)
    else
    begin
      LVal := LObj.GetValue('type');
      if (LVal <> nil) and not (LVal is TJSONNull) then
      begin
        LEvt.EventName := LVal.Value;
        LEvt.Kind := MapEventName(LVal.Value);
      end;
    end;
    LEvt.Data := LObj;

    LVal := LObj.GetValue('delta');
    if (LVal <> nil) and not (LVal is TJSONNull) then
      LEvt.Delta := LVal.Value;
    LVal := LObj.GetValue('output_index');
    if (LVal <> nil) and not (LVal is TJSONNull) then
      LEvt.ItemIndex := StrToIntDef(LVal.Value, 0);
    LVal := LObj.GetValue('content_index');
    if (LVal <> nil) and not (LVal is TJSONNull) then
      LEvt.ContentIndex := StrToIntDef(LVal.Value, 0);

    if LEvt.Kind in [rseCompleted, rseIncomplete, rseFailed] then
    begin
      LRespVal := LObj.GetValue('response');
      if (LRespVal <> nil) and (LRespVal is TJSONObject) then
      begin
        LFinal := TResponseObject.FromJSON(TJSONObject(LRespVal));
        LEvt.FinalResponse := LFinal;
      end;
    end;

    FOnEvent(LEvt);
  finally
    LFinal.Free;
    LObj.Free;
  end;
end;

procedure TOpenAIResponsesStream.Run(AParams: TResponseCreateParams);
var
  LHttp: THTTPClient;
  LReq: IHTTPRequest;
  LResp: IHTTPResponse;
  LReqBody: TJSONObject;
  LReqStream: TStringStream;
  LContent: TStream;
  LBuffer: TBytes;
  LRead: Integer;
  LAccum: string;
  LChunk: string;
  LNL: Integer;
  LLine: string;
  LEventName: string;
  LDataBuf: string;
begin
  LHttp := THTTPClient.Create;
  try
    LReq := LHttp.GetRequest('POST', FBaseURL + '/v1/responses');
    LReq.AddHeader('Authorization', 'Bearer ' + FAPIKey);
    LReq.AddHeader('Content-Type', 'application/json');
    LReq.AddHeader('Accept', 'text/event-stream');

    LReqBody := TOpenAIResponses.BuildCreateBody(AParams, True);
    try
      LReqStream := TStringStream.Create(LReqBody.ToJSON, TEncoding.UTF8);
    finally
      LReqBody.Free;
    end;

    try
      LReq.SourceStream := LReqStream;
      LResp := LHttp.Execute(LReq);
      if (LResp.StatusCode < 200) or (LResp.StatusCode >= 300) then
        raise EOpenAIResponsesStreamError.CreateFmt(
          'Responses stream HTTP %d: %s',
          [LResp.StatusCode, LResp.StatusText]);

      LContent := LResp.ContentStream;
      SetLength(LBuffer, 4096);
      LAccum := '';
      LEventName := '';
      LDataBuf := '';

      repeat
        LRead := LContent.Read(LBuffer, Length(LBuffer));
        if LRead <= 0 then Break;
        LAccum := LAccum + TEncoding.UTF8.GetString(LBuffer, 0, LRead);

        // SSE frames are separated by blank lines; lines by LF.
        while True do
        begin
          LNL := Pos(#10, LAccum);
          if LNL = 0 then Break;
          LLine := Copy(LAccum, 1, LNL - 1);
          Delete(LAccum, 1, LNL);
          // Strip trailing CR
          if (LLine <> '') and (LLine[Length(LLine)] = #13) then
            SetLength(LLine, Length(LLine) - 1);

          if LLine = '' then
          begin
            // End of frame — dispatch and reset
            if LDataBuf <> '' then
              DispatchFrame(LEventName, LDataBuf);
            LEventName := '';
            LDataBuf := '';
            Continue;
          end;

          if LLine.StartsWith(':') then
            Continue; // SSE comment

          if LLine.StartsWith('event:') then
          begin
            LChunk := LLine.Substring(6).Trim;
            LEventName := LChunk;
          end
          else if LLine.StartsWith('data:') then
          begin
            LChunk := LLine.Substring(5);
            if (LChunk <> '') and (LChunk[1] = ' ') then
              Delete(LChunk, 1, 1);
            if LDataBuf = '' then
              LDataBuf := LChunk
            else
              LDataBuf := LDataBuf + #10 + LChunk;
          end;
        end;
      until False;

      // Flush trailing frame if the stream ended without a blank line.
      if LDataBuf <> '' then
        DispatchFrame(LEventName, LDataBuf);
    finally
      LReqStream.Free;
    end;
  finally
    LHttp.Free;
  end;
end;

end.
