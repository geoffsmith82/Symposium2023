unit uAIRequest;

// What the classes for chat, images, speech and other services share when they send a
// request: trying again when the provider is busy, cancelling, and the time
// limit.

interface

uses
  System.SysUtils,
  System.Classes,
  System.Net.HttpClient,
  REST.Client;

type
  TOnLog = reference to procedure(inLog:string);

  ELLMException = class(Exception)
  private
    FStatusCode: Integer;
    FErrorType: string;
  public
    constructor Create(const AMessage: string); overload;
    constructor Create(const AErrorType, AMessage: string); overload;
    constructor CreateFmt(const AErrorType: string; AStatusCode: Integer; const AMessage: string); overload;
    property StatusCode: Integer read FStatusCode;
    property ErrorType: string read FErrorType;
  end;

  ELLMExceptionClass = class of ELLMException;

  // The program stopped the request, or its time limit did
  ELLMStopped = class(ELLMException)
  private
    FWasSent: Boolean;
  public
    // True when the provider was at work on it, and so may charge for it. How
    // much is not known.
    property WasSent: Boolean read FWasSent;
  end;
  ELLMCancelled = class(ELLMStopped);
  ELLMTimeLimit = class(ELLMStopped);

  // Sends requests. The settings are for all threads that use it.
  TRequestRunner = class
  private
    FMaxRetries: Integer;
    FMaxRetryWait: Integer;
    FTimeLimit: Integer;
    FOnLog: TOnLog;
    procedure Log(const AMessage: string);
  public
    constructor Create;
    // Sends the request, and again when the provider is busy or has a brief
    // fault. The last reply is left in the response, good or bad. A lost
    // connection or a timeout is not tried again: the provider may have done
    // the work, and charge for it twice.
    procedure Execute(ARequest: TRESTRequest);
    // The same with Delphi's HTTP client. ANewRequest prepares the request,
    // from the start.
    function Send(AHttp: THTTPClient; const ANewRequest: TFunc<IHTTPRequest>): IHTTPResponse;
    // For other kinds of request: AWork sends it and waits for the reply, and
    // AStop breaks it off. AStop is called from another thread when the request
    // is cancelled or runs out of time, perhaps more than once and before the
    // request has started. ELLMCancelled or ELLMTimeLimit is raised then.
    procedure RunStoppable(const AStop, AWork: TProc);
    // For work that takes several requests: TimeLimit is for all of it. Inside
    // other work that has a limit, whichever ends first counts.
    procedure RunLimited(const AWork: TProc);
    // Raises one of those when the current request has to stop
    procedure CheckStopped;
    // Sleeps, and raises one of those as soon as the request has to stop
    procedure Wait(AMilliseconds: Int64);
    // For other kinds of request: call after a failure. Waits and returns True
    // when it is worth trying again. ARetry starts at 0.
    function WaitToRetry(AStatusCode: Integer; const AHeader: TFunc<string, string>;
      const ABody: string; var ARetry: Integer): Boolean;
    // How long to wait for a silent server when there is a time limit, so that
    // the limit comes first. In milliseconds; 0 when there is no limit.
    function SilenceLimitMs: Integer;
    // How often to try again when the provider is busy. 0 turns it off.
    property MaxRetries: Integer read FMaxRetries write FMaxRetries;
    // When the provider asks for a longer wait than this, in seconds, the
    // request fails straight away
    property MaxRetryWait: Integer read FMaxRetryWait write FMaxRetryWait;
    // The longest a request may take with its retries, in seconds. 0: no limit
    property TimeLimit: Integer read FTimeLimit write FTimeLimit;
    property OnLog: TOnLog read FOnLog write FOnLog;
  end;

  // A service whose requests are tried again when the provider is busy, can be
  // cancelled, and have a time limit
  TAIService = class abstract
  private
    function GetMaxRetries: Integer;
    procedure SetMaxRetries(AValue: Integer);
    function GetTimeLimit: Integer;
    procedure SetTimeLimit(AValue: Integer);
    function GetOnLog: TOnLog;
    procedure SetOnLog(const AValue: TOnLog);
  protected
    // Send requests with this
    FRequests: TRequestRunner;
  public
    constructor Create;
    destructor Destroy; override;
    // Everything that AWork asks of this service shares one TimeLimit
    procedure RunLimited(const AWork: TProc);
    // How often to try again when the provider is busy. 0 turns it off.
    property MaxRetries: Integer read GetMaxRetries write SetMaxRetries;
    // The longest a request may take with its retries, in seconds, before it
    // raises ELLMTimeLimit. 0: no limit but that of each provider's class.
    property TimeLimit: Integer read GetTimeLimit write SetTimeLimit;
    // Tells of each retry. Fires in the thread that made the request.
    property OnLog: TOnLog read GetOnLog write SetOnLog;
  end;

const
  DEFAULT_MAX_RETRIES = 3;

// How long to wait before trying a failed request again, in milliseconds, or
// -1 when that would not help. ARetry is 0 for the first retry.
function RetryDelay(AStatusCode: Integer; const AHeader: TFunc<string, string>;
  const ABody: string; ARetry: Integer): Int64;

// Lets the requests of the current thread be cancelled: they stop when ACheck
// returns True. It is called from other threads too. Returns the check that was
// there before, to put back when done.
function SetRequestCancelled(const ACheck: TFunc<Boolean>): TFunc<Boolean>;

// True when the request that the current thread works on has been cancelled
function IsRequestCancelled: Boolean;

// For the AStop of RunStoppable: breaks off a request of Delphi's HTTP client
procedure BreakOff(const ARequest: IHTTPRequest); overload;
procedure BreakOff(ARequest: TRESTRequest); overload;

implementation

uses
  {$IFDEF LINUX}
  System.Curl,
  {$ENDIF}
  System.DateUtils,
  System.Math,
  System.SyncObjs;

type
  TLimit = record
    Deadline: UInt64; // in ticks; 0 for none
    TimeLimit: Integer; // that it comes from
  end;

  TStopReason = (srNone, srCancelled, srTimeLimit);

  // Watches over one request, and breaks it off when it has to stop
  TRequestWatcher = class(TThread)
  private
    FCancelled: TFunc<Boolean>;
    FDeadline: UInt64;
    FStop: TProc;
    FDone: TEvent;
    FReason: TStopReason;
  protected
    procedure Execute; override;
  public
    constructor Create(const ACancelled: TFunc<Boolean>; ADeadline: UInt64; const AStop: TProc);
    destructor Destroy; override;
    // Ends the watch. FStop is not called any more after this.
    function Finish: TStopReason;
    property Reason: TStopReason read FReason;
  end;

threadvar
  RequestCancelled: TFunc<Boolean>;
  CurrentLimit: TLimit;
  {$IFDEF LINUX}
  CurrentWatcher: TRequestWatcher;
  {$ENDIF}

{$IFDEF LINUX}
// On Linux, the Cancel of Delphi's HTTP client frees the curl handle that the
// other thread is still using, and that thread may never return. Instead, curl
// asks at least once a second whether to go on. It asks in the thread that
// sends the request. Delphi calls curl through variables, and TRESTRequest
// does not give access to its handle, so this takes the place of one of them.
var
  CurlPerform: function(ACurl: PCURL): CURLcode; cdecl;

function CurlProgress(AData: Pointer; ADownTotal, ADown, AUpTotal, AUp: curl_off_t): Integer; cdecl;
begin
  Result := Ord(Assigned(CurrentWatcher) and (CurrentWatcher.Reason <> srNone));
end;

function StoppableCurlPerform(ACurl: PCURL): CURLcode; cdecl;
begin
  // Other requests, such as those of an MCP client, may have their own
  if Assigned(CurrentWatcher) then
  begin
    curl_easy_setopt(ACurl, CURLOPT_XFERINFOFUNCTION, @CurlProgress);
    curl_easy_setopt(ACurl, CURLOPT_NOPROGRESS, 0);
  end;
  Result := CurlPerform(ACurl);
end;
{$ENDIF}

procedure BreakOff(const ARequest: IHTTPRequest);
begin
  {$IFNDEF LINUX}
  ARequest.Cancel;
  {$ENDIF}
end;

procedure BreakOff(ARequest: TRESTRequest);
begin
  {$IFNDEF LINUX}
  ARequest.Cancel;
  {$ENDIF}
end;

{ ELLMException }

constructor ELLMException.Create(const AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := 0;
  FErrorType := '';
end;

constructor ELLMException.Create(const AErrorType, AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := 0;
  FErrorType := AErrorType;
end;

constructor ELLMException.CreateFmt(const AErrorType: string; AStatusCode: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := AStatusCode;
  FErrorType := AErrorType;
end;

function StopReason(const ACancelled: TFunc<Boolean>; ADeadline: UInt64): TStopReason;
begin
  if Assigned(ACancelled) and ACancelled() then
    Result := srCancelled
  else if (ADeadline > 0) and (TThread.GetTickCount64 >= ADeadline) then
    Result := srTimeLimit
  else
    Result := srNone;
end;

procedure RaiseStopped(AReason: TStopReason; ATimeLimit: Integer; AWasSent: Boolean);
var
  LError: ELLMStopped;
begin
  if AReason = srCancelled then
    LError := ELLMCancelled.Create('The request was cancelled')
  else
    LError := ELLMTimeLimit.Create(Format('There was no complete reply within the time limit of %d seconds', [ATimeLimit]));
  LError.FWasSent := AWasSent;
  raise LError;
end;

function SetRequestCancelled(const ACheck: TFunc<Boolean>): TFunc<Boolean>;
begin
  Result := RequestCancelled;
  RequestCancelled := ACheck;
end;

function IsRequestCancelled: Boolean;
begin
  Result := Assigned(RequestCancelled) and RequestCancelled();
end;

// Seconds, or a date such as 'Wed, 21 Oct 2026 07:28:00 GMT'. -1 when neither.
function RetryAfterMs(const AValue: string): Int64;
const
  MONTHS = 'JanFebMarAprMayJunJulAugSepOctNovDec';
var
  LSeconds: Double;
  LParts: TArray<string>;
  LTime: TDateTime;
  LMonth: Integer;
  LDate: TDateTime;
begin
  Result := -1;
  if TryStrToFloat(AValue, LSeconds, TFormatSettings.Invariant) then
  begin
    if LSeconds >= 0 then
      Result := Round(Min(LSeconds, 1E9) * 1000);
    Exit;
  end;
  LParts := AValue.Split([' ']);
  if Length(LParts) <> 6 then
    Exit;
  LMonth := MONTHS.IndexOf(LParts[2]);
  if (LMonth >= 0) and (LMonth mod 3 = 0) and
     TryEncodeDate(StrToIntDef(LParts[3], 0), LMonth div 3 + 1, StrToIntDef(LParts[1], 0), LDate) and
     TryStrToTime(LParts[4], LTime, TFormatSettings.Invariant) then
    Result := Max(0, MilliSecondsBetween(LDate + LTime, TTimeZone.Local.ToUniversalTime(Now)) *
      CompareDateTime(LDate + LTime, TTimeZone.Local.ToUniversalTime(Now)));
end;

function RetryDelay(AStatusCode: Integer; const AHeader: TFunc<string, string>;
  const ABody: string; ARetry: Integer): Int64;
const
  // A 429 also reports limits that last until someone pays or a day or month
  // is over
  LASTING: array[0..10] of string = (
    'insufficient_quota', 'credit_balance', 'available credits', 'billing_not_active', // OpenAI, xAI
    'spend_limit', 'usage_limit_exceeded', // OpenAI, Anthropic
    'quota_exceeded', 'PerDay', // Gemini
    'monthly',
    'tokens per day, please wait', // Bedrock
    'Request too large'); // Groq, OpenAI: more than a whole minute's allowance

  // A little extra, so that many clients do not all come back at once
  function Jitter(AMax: Cardinal): Cardinal;
  begin
    Result := TGUID.NewGuid.D1 mod AMax;
  end;

var
  LText, LShould: string;
  LValue: string;
  LAt: Int64;
  LPos: Integer;
begin
  Result := -1;
  LShould := AHeader('x-should-retry');
  if SameText(LShould, 'false') then
    Exit;
  if not SameText(LShould, 'true') then
  begin
    case AStatusCode of
      408, 429, 498, 500, 502, 503, 504, 529: ; // 498 Groq, 529 Anthropic
    else
      Exit;
    end;
    if AStatusCode = 429 then
    begin
      for LText in LASTING do
        if ABody.Contains(LText) then
          Exit;
      // Mistral without a subscription
      if AHeader('x-ratelimit-limit-req-minute') = '0' then
        Exit;
    end;
  end;

  if TryStrToInt64(AHeader('retry-after-ms'), Result) and (Result >= 0) then
    Exit(Result + Jitter(250));
  Result := RetryAfterMs(AHeader('retry-after').Trim);
  if Result >= 0 then
    Exit(Result + Jitter(250));

  // Gemini puts it in the body: "retryDelay": "34s"
  LPos := ABody.IndexOf('"retryDelay"');
  if LPos >= 0 then
  begin
    LValue := ABody.Substring(LPos + Length('"retryDelay"')).TrimLeft([':', ' ', '"', #9]);
    Result := RetryAfterMs(LValue.Substring(0, Max(0, LValue.IndexOf('s'))));
    if Result >= 0 then
      Exit(Result + Jitter(250));
  end;

  // OpenRouter's daily limits: the time in milliseconds since 1970. Others
  // use this name for a number of seconds, which is not meant for retries.
  if TryStrToInt64(AHeader('x-ratelimit-reset'), LAt) and (LAt > 1000000000000) then
    Exit(Max(0, LAt - DateTimeToUnix(Now, False) * 1000) + Jitter(250));

  // 1, 2, 4... seconds, and up to half as much again
  Result := Int64(1000) shl Min(ARetry, 5);
  Result := Result + Jitter(Result div 2);
end;

{ TRequestWatcher }

constructor TRequestWatcher.Create(const ACancelled: TFunc<Boolean>; ADeadline: UInt64; const AStop: TProc);
begin
  FCancelled := ACancelled;
  FDeadline := ADeadline;
  FStop := AStop;
  FDone := TEvent.Create(nil, True, False, '');
  inherited Create(False);
end;

destructor TRequestWatcher.Destroy;
begin
  Finish;
  inherited;
  FDone.Free;
end;

procedure TRequestWatcher.Execute;
const
  STEP = 50;
begin
  while FDone.WaitFor(STEP) = wrTimeout do
  begin
    if FReason = srNone then
      FReason := StopReason(FCancelled, FDeadline);
    // Again each time: Delphi forgets a cancel that comes before the start
    if FReason <> srNone then
    try
      FStop();
    except
      // the request has ended by itself
    end;
  end;
end;

function TRequestWatcher.Finish: TStopReason;
begin
  FDone.SetEvent;
  // Not WaitFor: in the main thread that also runs what other threads queued
  while not Finished do
    TThread.Sleep(0);
  Result := FReason;
end;

{ TRequestRunner }

constructor TRequestRunner.Create;
begin
  inherited;
  FMaxRetries := DEFAULT_MAX_RETRIES;
  FMaxRetryWait := 60;
end;

procedure TRequestRunner.Log(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AMessage);
end;

procedure TRequestRunner.CheckStopped;
var
  LReason: TStopReason;
begin
  LReason := StopReason(RequestCancelled, CurrentLimit.Deadline);
  if LReason <> srNone then
    RaiseStopped(LReason, CurrentLimit.TimeLimit, False);
end;

procedure TRequestRunner.RunStoppable(const AStop, AWork: TProc);
var
  LWatcher: TRequestWatcher;
  {$IFDEF LINUX}
  LOuter: TRequestWatcher;
  {$ENDIF}
  LDeadline: UInt64;
  LTimeLimit: Integer;
  LReason: TStopReason;
begin
  CheckStopped;
  LDeadline := CurrentLimit.Deadline;
  LTimeLimit := CurrentLimit.TimeLimit;
  if (LDeadline = 0) and (FTimeLimit > 0) then
  begin
    LTimeLimit := FTimeLimit;
    LDeadline := TThread.GetTickCount64 + UInt64(FTimeLimit) * 1000;
  end;
  if (LDeadline = 0) and not Assigned(RequestCancelled) then
  begin
    AWork();
    Exit;
  end;

  LWatcher := TRequestWatcher.Create(RequestCancelled, LDeadline, AStop);
  {$IFDEF LINUX}
  LOuter := CurrentWatcher;
  CurrentWatcher := LWatcher;
  {$ENDIF}
  try
    try
      AWork();
    except
      // Breaking it off gives all kinds of errors
      if LWatcher.Finish = srNone then
        raise;
    end;
    LReason := LWatcher.Finish;
  finally
    {$IFDEF LINUX}
    CurrentWatcher := LOuter;
    {$ENDIF}
    LWatcher.Free;
  end;
  if LReason <> srNone then
    RaiseStopped(LReason, LTimeLimit, True);
end;

// With a time limit, the wait for a silent server must not end before it. 0
// when there is no limit.
function TRequestRunner.SilenceLimitMs: Integer;
begin
  Result := Max(FTimeLimit, CurrentLimit.TimeLimit);
  if Result > 0 then
    Result := Min(Int64(Result) + 10, MaxInt div 1000) * 1000;
end;

procedure TRequestRunner.RunLimited(const AWork: TProc);
var
  LOuter: TLimit;
  LDeadline: UInt64;
begin
  LOuter := CurrentLimit;
  if FTimeLimit > 0 then
  begin
    LDeadline := TThread.GetTickCount64 + UInt64(FTimeLimit) * 1000;
    // The time of a request that is waiting for this one goes on
    if (LOuter.Deadline = 0) or (LDeadline < LOuter.Deadline) then
    begin
      CurrentLimit.Deadline := LDeadline;
      CurrentLimit.TimeLimit := FTimeLimit;
    end;
  end;
  try
    AWork();
  finally
    CurrentLimit := LOuter;
  end;
end;

procedure TRequestRunner.Wait(AMilliseconds: Int64);
const
  STEP = 50;
begin
  repeat
    CheckStopped;
    TThread.Sleep(Max(0, Min(AMilliseconds, STEP)));
    Dec(AMilliseconds, STEP);
  until AMilliseconds <= 0;
end;

function TRequestRunner.WaitToRetry(AStatusCode: Integer; const AHeader: TFunc<string, string>;
  const ABody: string; var ARetry: Integer): Boolean;
var
  LDelay: Int64;
begin
  Result := False;
  if ARetry >= FMaxRetries then
    Exit;
  LDelay := RetryDelay(AStatusCode, AHeader, ABody, ARetry);
  if LDelay < 0 then
    Exit;
  if LDelay > Int64(FMaxRetryWait) * 1000 + 250 then
  begin
    Log(Format('The provider is busy (%d) and asks to wait %d seconds, which is too long',
      [AStatusCode, LDelay div 1000]));
    Exit;
  end;
  if (CurrentLimit.Deadline > 0) and
     (TThread.GetTickCount64 + UInt64(LDelay) >= CurrentLimit.Deadline) then
  begin
    Log(Format('The provider is busy (%d), and there is no time left to try again', [AStatusCode]));
    Exit;
  end;
  Inc(ARetry);
  Log(Format('The provider is busy (%d). Trying again in %.1f seconds (%d of %d)',
    [AStatusCode, LDelay / 1000, ARetry, FMaxRetries]));
  Wait(LDelay);
  Result := True;
end;

procedure TRequestRunner.Execute(ARequest: TRESTRequest);
var
  LRetry, LSilence: Integer;
begin
  LRetry := 0;
  LSilence := SilenceLimitMs;
  if LSilence > 0 then
    ARequest.ReadTimeout := LSilence;
  // A 500 is a reply like any other: the caller reads the message in it
  ARequest.Client.RaiseExceptionOn500 := False;
  // The limit is for all tries together
  RunLimited(
    procedure
    begin
      repeat
        RunStoppable(
          procedure
          begin
            BreakOff(ARequest);
          end,
          procedure
          begin
            ARequest.Execute;
          end);
      until (ARequest.Response.StatusCode < 400) or
        not WaitToRetry(ARequest.Response.StatusCode,
          function(AName: string): string
          begin
            Result := ARequest.Response.Headers.Values[AName];
          end, ARequest.Response.Content, LRetry);
    end);
end;

function TRequestRunner.Send(AHttp: THTTPClient; const ANewRequest: TFunc<IHTTPRequest>): IHTTPResponse;
var
  LRetry, LSilence: Integer;
  LRequest: IHTTPRequest;
  LResponse: IHTTPResponse;
begin
  LRetry := 0;
  LSilence := SilenceLimitMs;
  if LSilence > 0 then
    AHttp.ResponseTimeout := LSilence;
  RunLimited(
    procedure
    begin
      repeat
        LRequest := ANewRequest();
        RunStoppable(
          procedure
          begin
            BreakOff(LRequest);
          end,
          procedure
          begin
            LResponse := AHttp.Execute(LRequest);
          end);
      until (LResponse.StatusCode < 400) or
        not WaitToRetry(LResponse.StatusCode,
          function(AName: string): string
          begin
            Result := LResponse.HeaderValue[AName];
          end, LResponse.ContentAsString, LRetry);
    end);
  Result := LResponse;
end;

{ TAIService }

constructor TAIService.Create;
begin
  inherited;
  FRequests := TRequestRunner.Create;
end;

destructor TAIService.Destroy;
begin
  FreeAndNil(FRequests);
  inherited;
end;

procedure TAIService.RunLimited(const AWork: TProc);
begin
  FRequests.RunLimited(AWork);
end;

function TAIService.GetMaxRetries: Integer;
begin
  Result := FRequests.MaxRetries;
end;

procedure TAIService.SetMaxRetries(AValue: Integer);
begin
  FRequests.MaxRetries := AValue;
end;

function TAIService.GetTimeLimit: Integer;
begin
  Result := FRequests.TimeLimit;
end;

procedure TAIService.SetTimeLimit(AValue: Integer);
begin
  FRequests.TimeLimit := AValue;
end;

function TAIService.GetOnLog: TOnLog;
begin
  Result := FRequests.OnLog;
end;

procedure TAIService.SetOnLog(const AValue: TOnLog);
begin
  FRequests.OnLog := AValue;
end;

{$IFDEF LINUX}
initialization
  if Assigned(curl_easy_perform) then
  begin
    CurlPerform := curl_easy_perform;
    curl_easy_perform := StoppableCurlPerform;
  end;
{$ENDIF}

end.
