unit MCP.Client.Process;

// Runs an MCP server as a program on this computer and talks to it through its
// standard input and output. Windows only so far.

interface

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  System.Generics.Collections,
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  MCP.Client;

type
  TMCPProcessTransport = class(TMCPTransport)
  private
    FCommand: string;
    FArguments: TArray<string>;
    FEnvironment: TArray<string>;
    FFolder: string;
    {$IFDEF MSWINDOWS}
    FProcess, FJob: THandle;
    FInput, FOutput, FErrors: THandle; // our ends of the pipes
    FReader, FErrorReader, FWriter: TThread;
    FLock: TCriticalSection; // for FQueue, FFinishing and FLastErrors
    FQueue: TQueue<string>;
    FQueued: TEvent;
    FFinishing: Boolean;
    FClosing: Boolean;
    FLastErrors: string;
    procedure StartProgram;
    procedure ReadOutput;
    procedure ReadErrors;
    procedure WriteInput;
    procedure Ended;
    {$ENDIF}
  public
    // ACommand is a program: a full path, or a name that is looked up in PATH,
    // such as npx or uvx. AEnvironment has lines like NAME=value. The server
    // gets those and the usual ones, but not all of ours, as there may be
    // secrets among them. An empty AFolder is that of this program.
    constructor Create(const ACommand: string; const AArguments: TArray<string> = nil;
      const AEnvironment: TArray<string> = nil; const AFolder: string = '');
    destructor Destroy; override;
    procedure Open; override;
    procedure Close; override;
    procedure Send(const AMessage: string); override;
  end;

{$IFDEF MSWINDOWS}
// The command line that gives a program these arguments
function BuildCommandLine(const AProgram: string; const AArguments: TArray<string>): string;
// The full name of a program in PATH; raises EMCPError when it is not there
function FindProgram(const ACommand: string): string;
{$ENDIF}

implementation

uses
  System.IOUtils,
  System.Math,
  System.StrUtils;

{$IFDEF MSWINDOWS}

const
  // What the server is given to finish by itself
  FINISH_MILLISECONDS = 2000;
  KEEP_ERRORS = 2000; // characters

  PASSED_ON: array[0..19] of string = ('APPDATA', 'COMSPEC', 'HOMEDRIVE', 'HOMEPATH', 'LOCALAPPDATA',
    'NUMBER_OF_PROCESSORS', 'OS', 'PATH', 'PATHEXT', 'PROCESSOR_ARCHITECTURE', 'PROGRAMDATA',
    'PROGRAMFILES', 'PROGRAMFILES(X86)', 'SYSTEMDRIVE', 'SYSTEMROOT', 'TEMP', 'TMP', 'USERNAME',
    'USERPROFILE', 'WINDIR');

var
  // A program inherits every handle that can be inherited at that moment, so
  // two must not be started at once: one would keep the other's pipes open
  StartLock: TCriticalSection;

function IsBatchFile(const AProgram: string): Boolean;
begin
  Result := MatchText(ExtractFileExt(AProgram), ['.cmd', '.bat']);
end;

function FindProgram(const ACommand: string): string;
var
  LFolder, LExtension: string;
  LExtensions: TArray<string>;
begin
  if ACommand.Trim = '' then
    raise EMCPError.Create('There is no command to start the MCP server');
  if ExtractFileExt(ACommand) <> '' then
    LExtensions := ['', '.exe', '.cmd', '.bat']
  else
    LExtensions := ['.exe', '.cmd', '.bat'];

  if (ExtractFilePath(ACommand) <> '') then
  begin
    for LExtension in LExtensions do
      if FileExists(ACommand + LExtension) then
        Exit(ExpandFileName(ACommand + LExtension));
  end
  else
    // Not in the current folder, where somebody may have put another program
    for LFolder in GetEnvironmentVariable('PATH').Split([';']) do
      if LFolder.Trim <> '' then
        for LExtension in LExtensions do
        begin
          Result := IncludeTrailingPathDelimiter(LFolder.Trim.DeQuotedString('"')) + ACommand + LExtension;
          if FileExists(Result) then
            Exit;
        end;
  raise EMCPError.CreateFmt('The program for the MCP server was not found: %s', [ACommand]);
end;

function QuoteArgument(const AArgument: string): string;
var
  LChar: Char;
  LSlashes: Integer;
begin
  if (AArgument <> '') and (AArgument.IndexOfAny([' ', #9, '"', '&', '|', '<', '>', '^', '(', ')', ',', ';', '=']) < 0) then
    Exit(AArgument);
  // Backslashes count double only in front of a quote
  Result := '"';
  LSlashes := 0;
  for LChar in AArgument do
  begin
    if LChar = '\' then
      Inc(LSlashes)
    else
    begin
      if LChar = '"' then
        Result := Result + StringOfChar('\', LSlashes + 1);
      LSlashes := 0;
    end;
    Result := Result + LChar;
  end;
  Result := Result + StringOfChar('\', LSlashes) + '"';
end;

function BuildCommandLine(const AProgram: string; const AArguments: TArray<string>): string;
var
  LArgument: string;
begin
  Result := '"' + AProgram + '"';
  for LArgument in AArguments do
  begin
    // Windows hands these to cmd.exe, which would act on them even in quotes
    if IsBatchFile(AProgram) and (LArgument.IndexOfAny(['"', '%', #13, #10]) >= 0) then
      raise EMCPError.CreateFmt('An argument of a batch file cannot have quotes, %% or line breaks: %s', [LArgument]);
    Result := Result + ' ' + QuoteArgument(LArgument);
  end;
end;

function EnvironmentBlock(const AOwn: TArray<string>): string;
var
  LList: TStringList;
  LName, LLine: string;
begin
  LList := TStringList.Create;
  try
    for LName in PASSED_ON do
      if GetEnvironmentVariable(LName) <> '' then
        LList.Values[LName] := GetEnvironmentVariable(LName);
    for LLine in AOwn do
      if LLine.IndexOf('=') > 0 then
        LList.Values[LLine.Substring(0, LLine.IndexOf('='))] := LLine.Substring(LLine.IndexOf('=') + 1);
    LList.Sort; // Windows wants that
    Result := '';
    for LLine in LList do
      Result := Result + LLine + #0;
    Result := Result + #0;
  finally
    LList.Free;
  end;
end;

procedure CloseAndClear(var AHandle: THandle);
begin
  if AHandle <> 0 then
    CloseHandle(AHandle);
  AHandle := 0;
end;

{$ENDIF}

{ TMCPProcessTransport }

constructor TMCPProcessTransport.Create(const ACommand: string; const AArguments,
  AEnvironment: TArray<string>; const AFolder: string);
begin
  inherited Create;
  FCommand := ACommand;
  FArguments := AArguments;
  FEnvironment := AEnvironment;
  FFolder := AFolder;
  {$IFDEF MSWINDOWS}
  FLock := TCriticalSection.Create;
  FQueue := TQueue<string>.Create;
  FQueued := TEvent.Create(nil, False, False, '');
  {$ENDIF}
end;

destructor TMCPProcessTransport.Destroy;
begin
  {$IFDEF MSWINDOWS}
  if Assigned(FQueued) then
    Close;
  FQueued.Free;
  FQueue.Free;
  FLock.Free;
  {$ENDIF}
  inherited;
end;

{$IFNDEF MSWINDOWS}

procedure TMCPProcessTransport.Open;
begin
  raise EMCPError.Create('Starting an MCP server is supported on Windows only so far');
end;

procedure TMCPProcessTransport.Close;
begin
end;

procedure TMCPProcessTransport.Send(const AMessage: string);
begin
end;

{$ELSE}

procedure TMCPProcessTransport.StartProgram;
var
  LProgram, LCommandLine, LEnvironment: string;
  LSecurity: TSecurityAttributes;
  LStartup: TStartupInfo;
  LInfo: TProcessInformation;
  LInput, LOutput, LErrors: THandle; // the ends of the server
  LLimits: TJobObjectExtendedLimitInformation;
  LFolder: PChar;

  procedure Check(AOK: BOOL);
  begin
    if not AOK then
      raise EMCPError.CreateFmt('The MCP server could not be started: %s (%s)',
        [SysErrorMessage(GetLastError).Trim, LProgram]);
  end;

begin
  LProgram := FindProgram(FCommand);
  LCommandLine := BuildCommandLine(LProgram, FArguments);
  UniqueString(LCommandLine); // Windows may write in it
  LEnvironment := EnvironmentBlock(FEnvironment);
  LFolder := nil;
  if FFolder <> '' then
    LFolder := PChar(FFolder);

  LInput := 0;
  LOutput := 0;
  LErrors := 0;
  LSecurity := Default(TSecurityAttributes);
  LSecurity.nLength := SizeOf(LSecurity);
  LSecurity.bInheritHandle := True;
  StartLock.Enter;
  try
    try
      Check(CreatePipe(LInput, FInput, @LSecurity, 0));
      Check(CreatePipe(FOutput, LOutput, @LSecurity, 0));
      Check(CreatePipe(FErrors, LErrors, @LSecurity, 0));
      Check(SetHandleInformation(FInput, HANDLE_FLAG_INHERIT, 0));
      Check(SetHandleInformation(FOutput, HANDLE_FLAG_INHERIT, 0));
      Check(SetHandleInformation(FErrors, HANDLE_FLAG_INHERIT, 0));

      LStartup := Default(TStartupInfo);
      LStartup.cb := SizeOf(LStartup);
      LStartup.dwFlags := STARTF_USESTDHANDLES;
      LStartup.hStdInput := LInput;
      LStartup.hStdOutput := LOutput;
      LStartup.hStdError := LErrors;
      // Suspended, so that it cannot start others before it is in the job
      Check(CreateProcess(nil, PChar(LCommandLine), nil, nil, True,
        CREATE_NO_WINDOW or CREATE_UNICODE_ENVIRONMENT or CREATE_SUSPENDED,
        PChar(LEnvironment), LFolder, LStartup, LInfo));
    finally
      CloseAndClear(LInput);
      CloseAndClear(LOutput);
      CloseAndClear(LErrors);
    end;
  finally
    StartLock.Leave;
  end;
  FProcess := LInfo.hProcess;

  // The server and all it starts end with us, however we end
  FJob := CreateJobObject(nil, nil);
  if FJob <> 0 then
  begin
    LLimits := Default(TJobObjectExtendedLimitInformation);
    LLimits.BasicLimitInformation.LimitFlags := JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    SetInformationJobObject(FJob, JobObjectExtendedLimitInformation, @LLimits, SizeOf(LLimits));
    AssignProcessToJobObject(FJob, FProcess);
  end;
  ResumeThread(LInfo.hThread);
  CloseHandle(LInfo.hThread);
end;

procedure TMCPProcessTransport.Open;

  function NewThread(const AWork: TProc): TThread;
  begin
    Result := TThread.CreateAnonymousThread(AWork);
    Result.FreeOnTerminate := False;
    Result.Start;
  end;

begin
  Close;
  FClosing := False;
  FFinishing := False;
  FLastErrors := '';
  try
    StartProgram;
  except
    Close;
    raise;
  end;
  FErrorReader := NewThread(ReadErrors);
  FReader := NewThread(ReadOutput);
  FWriter := NewThread(WriteInput);
end;

procedure TMCPProcessTransport.Close;

  procedure Finish(var AThread: TThread);
  begin
    if Assigned(AThread) then
      AThread.WaitFor;
    FreeAndNil(AThread);
  end;

begin
  FClosing := True;
  FLock.Enter;
  try
    FFinishing := True;
  finally
    FLock.Leave;
  end;
  FQueued.SetEvent;
  if FProcess <> 0 then
  begin
    // The end of its input tells the server to finish
    if WaitForSingleObject(FProcess, FINISH_MILLISECONDS) <> WAIT_OBJECT_0 then
      TerminateProcess(FProcess, 1);
    if FJob <> 0 then
      TerminateJobObject(FJob, 1); // what it has started, which may hold the pipes
  end;
  Finish(FWriter);
  Finish(FReader);
  Finish(FErrorReader);
  CloseAndClear(FInput);
  CloseAndClear(FOutput);
  CloseAndClear(FErrors);
  CloseAndClear(FProcess);
  CloseAndClear(FJob);
  FQueue.Clear;
  FQueued.ResetEvent;
end;

// Queued, as the pipe may be full and the server busy or stuck
procedure TMCPProcessTransport.Send(const AMessage: string);
begin
  FLock.Enter;
  try
    if FFinishing then
      Exit;
    FQueue.Enqueue(AMessage);
  finally
    FLock.Leave;
  end;
  FQueued.SetEvent;
end;

procedure TMCPProcessTransport.WriteInput;
var
  LBytes: TBytes;
  LDone, LPosition: Cardinal;
  LHas, LFinish: Boolean;
  LMessage: string;
begin
  repeat
    FLock.Enter;
    try
      LHas := FQueue.Count > 0;
      if LHas then
        LMessage := FQueue.Dequeue;
      LFinish := FFinishing and not LHas;
    finally
      FLock.Leave;
    end;
    if LHas then
    begin
      LBytes := TEncoding.UTF8.GetBytes(LMessage + #10);
      LPosition := 0;
      while LPosition < Cardinal(Length(LBytes)) do
      begin
        if not WriteFile(FInput, LBytes[LPosition], Cardinal(Length(LBytes)) - LPosition, LDone, nil) then
        begin
          LFinish := True; // the reader reports that it has ended
          Break;
        end;
        Inc(LPosition, LDone);
      end;
    end
    else if not LFinish then
      FQueued.WaitFor(INFINITE);
  until LFinish;
  CloseAndClear(FInput);
end;

procedure TMCPProcessTransport.ReadOutput;
var
  LBuffer, LLine: TBytes;
  LCount: Cardinal;
  LUsed, LStart, I, LPart: Integer;
  LText: string;
begin
  SetLength(LBuffer, 65536);
  LUsed := 0; // of LLine: a message that is not complete yet
  while ReadFile(FOutput, LBuffer[0], Length(LBuffer), LCount, nil) and (LCount > 0) do
  begin
    LStart := 0;
    for I := 0 to Integer(LCount) do
      if (I = Integer(LCount)) or (LBuffer[I] = 10) then
      begin
        LPart := I - LStart;
        if LUsed + LPart > Length(LLine) then
          SetLength(LLine, Max(LUsed + LPart, Length(LLine) * 2));
        if LPart > 0 then
          Move(LBuffer[LStart], LLine[LUsed], LPart);
        Inc(LUsed, LPart);
        LStart := I + 1;
        if I < Integer(LCount) then
        begin
          try
            LText := TEncoding.UTF8.GetString(LLine, 0, LUsed).Trim;
          except
            on EEncodingError do
              LText := '';
          end;
          LUsed := 0;
          if (LText <> '') and not FClosing then
            DoMessage(LText);
        end;
      end;
  end;
  if not FClosing then
    Ended;
end;

// Servers write their log here. When nobody reads it, they get stuck.
procedure TMCPProcessTransport.ReadErrors;
var
  LBuffer: TBytes;
  LCount: Cardinal;
  LText: string;
begin
  SetLength(LBuffer, 4096);
  while ReadFile(FErrors, LBuffer[0], Length(LBuffer), LCount, nil) and (LCount > 0) do
  begin
    try
      LText := TEncoding.UTF8.GetString(LBuffer, 0, LCount);
    except
      on EEncodingError do
        LText := TEncoding.ANSI.GetString(LBuffer, 0, LCount);
    end;
    FLock.Enter;
    try
      FLastErrors := FLastErrors + LText;
      if FLastErrors.Length > KEEP_ERRORS then
        FLastErrors := FLastErrors.Substring(FLastErrors.Length - KEEP_ERRORS);
    finally
      FLock.Leave;
    end;
    if not FClosing and (LText.Trim <> '') then
      DoLog(LText.TrimRight);
  end;
end;

procedure TMCPProcessTransport.Ended;
var
  LCode: Cardinal;
  LReason: string;
begin
  LReason := 'The MCP server has ended';
  WaitForSingleObject(FProcess, 1000);
  if GetExitCodeProcess(FProcess, LCode) and (LCode <> STILL_ACTIVE) then
    LReason := LReason + Format(' with code %d', [Integer(LCode)]);
  WaitForSingleObject(FErrorReader.Handle, 500); // its last words
  FLock.Enter;
  try
    if FLastErrors.Trim <> '' then
      LReason := LReason + ': ' + FLastErrors.Trim;
  finally
    FLock.Leave;
  end;
  DoClosed(LReason);
end;

initialization
  StartLock := TCriticalSection.Create;

finalization
  StartLock.Free;

{$ENDIF}

end.
