unit uAgent.Tools;

interface

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.JSON,
  System.RegularExpressions,
  System.Masks,
  System.Generics.Collections,
  uAttributes;

type
  TAgentApproveProc = reference to function(const ATool, ADetail: string): Boolean;
  TAgentLogProc = reference to procedure(const ATool, ADetail: string);
  TAgentPlanReviewProc = reference to function(const APlan: string; out AFeedback: string): Boolean;
  TAgentSpawnProc = reference to function(const ATask: string): string;
  TAgentScheduleProc = reference to procedure(const ATask: string; ADelaySeconds: Integer);

  TAgentTools = class
  private
    FRoot: string;
    FOnApprove: TAgentApproveProc;
    FOnLog: TAgentLogProc;
    FOnPlanReview: TAgentPlanReviewProc;
    FPlanMode: Boolean;
    FOnSpawnAgent: TAgentSpawnProc;
    FOnScheduleTask: TAgentScheduleProc;
    FTasks: TStringList;
    FTaskDone: TList<Boolean>;
    function ResolveSafe(const APath: string; out AAbs: string; out AError: string): Boolean;
    function RequestApproval(const ATool, ADetail: string): Boolean;
    procedure LogActivity(const ATool, ADetail: string);
  public
    constructor Create(const ARoot: string);
    destructor Destroy; override;
    property Root: string read FRoot;
    property PlanMode: Boolean read FPlanMode;
    property OnApprove: TAgentApproveProc read FOnApprove write FOnApprove;
    property OnLog: TAgentLogProc read FOnLog write FOnLog;
    property OnPlanReview: TAgentPlanReviewProc read FOnPlanReview write FOnPlanReview;
    property OnSpawnAgent: TAgentSpawnProc read FOnSpawnAgent write FOnSpawnAgent;
    property OnScheduleTask: TAgentScheduleProc read FOnScheduleTask write FOnScheduleTask;

    [FunctionDescription('Read the contents of a file at a relative path. Returns the full text or an error string starting with ERROR:.')]
    function read_file([ParamDescription('Relative path of the file to read')] const path: string): string;

    [FunctionDescription('List files and directories at the given relative path. Directories end with a trailing slash. Pass "." for the current directory. Returns a JSON array as a string.')]
    function list_files([ParamDescription('Relative path. Use "." for the current directory.')] const path: string): string;

    [FunctionDescription('Replace old_str with new_str in the file at path. If the file does not exist and old_str is empty, the file is created with new_str as its content. Returns OK on success or an error string starting with ERROR:.')]
    function edit_file(
      [ParamDescription('Relative path of the file to edit')] const path: string;
      [ParamDescription('Exact text to find. Empty means create a new file.')] const old_str: string;
      [ParamDescription('Replacement text')] const new_str: string): string;

    [FunctionDescription('Run a shell command in the sandbox root and return its combined stdout/stderr along with the exit code. Requires interactive approval from the human user before execution. Use sparingly and prefer the file tools when they suffice.')]
    function run_bash([ParamDescription('Shell command line to execute, e.g. "dir" or "git status"')] const command: string): string;

    [FunctionDescription('Search file contents for a pattern across the project. Returns matching lines as "file:line: content", capped at 200 matches. Use this instead of reading files one-by-one to locate code.')]
    function grep_files(
      [ParamDescription('Search pattern (literal text or regex)')] const pattern: string;
      [ParamDescription('Relative directory to search. Use "." for the entire project.')] const path: string;
      [ParamDescription('Optional file mask filter, e.g. "*.pas" or "*.json". Empty means all files.')] const include: string): string;

    [FunctionDescription('Find files by name pattern, searching recursively. Returns a JSON array of matching relative paths, capped at 500 entries. Supports wildcards: *.pas, *.dfm, Test*.pas, etc.')]
    function glob_files(
      [ParamDescription('File name pattern with wildcards, e.g. "*.pas", "*.dfm", "Test*.pas"')] const pattern: string;
      [ParamDescription('Relative directory to search from. Use "." for the entire project.')] const path: string): string;

    [FunctionDescription('Spawn a sub-agent to handle an independent subtask. The sub-agent has access to read_file, list_files, grep_files, and glob_files (read-only tools). Returns the sub-agent''s final text response. Use this to parallelize research or delegate focused subtasks.')]
    function spawn_agent(
      [ParamDescription('A clear, self-contained task description for the sub-agent.')] const task: string): string;

    [FunctionDescription('Fetch the content of a URL. Returns the response body as text. Use this to look up documentation, API references, or error messages online.')]
    function web_fetch(
      [ParamDescription('The full URL to fetch, e.g. "https://example.com/docs"')] const url: string): string;

    [FunctionDescription('Manage a task list for the current session. Actions: "add <description>" to create a task, "done <number>" to mark complete, "list" to show all tasks. Use this to break complex work into trackable steps.')]
    function manage_tasks(
      [ParamDescription('Action string: "add Fix the login bug", "done 1", or "list"')] const action: string): string;

    [FunctionDescription('Schedule a background task to run after a delay. The task runs as a sub-agent with read-only tools. Returns immediately with a confirmation. Use this for deferred checks like "verify the build in 5 minutes".')]
    function schedule_task(
      [ParamDescription('Task description for the background agent.')] const task: string;
      [ParamDescription('Delay in seconds before the task runs (e.g. 60, 300).')] const delay_seconds: Integer): string;

    [FunctionDescription('Enter plan mode. Call this BEFORE doing any research for a non-trivial task. While plan mode is active, edit_file and run_bash are disabled and will return errors. Use read_file and list_files to investigate, then call submit_plan to present your plan to the user.')]
    function enter_plan_mode: string;

    [FunctionDescription('Submit a written plan to the user for approval. Only call this while in plan mode. The user will see the plan, then approve it (plan mode exits and you may use edit_file and run_bash) or reject it with feedback (you stay in plan mode and should refine).')]
    function submit_plan(
      [ParamDescription('The full plan as markdown text. Be specific about which files will change and how.')] const plan: string): string;
  end;

implementation

uses
{$IFDEF MSWINDOWS}
  Winapi.Windows,
{$ENDIF}
  System.Net.HttpClient,
  System.Net.URLClient;

constructor TAgentTools.Create(const ARoot: string);
begin
  inherited Create;
  if ARoot = '' then
    FRoot := TPath.GetFullPath(GetCurrentDir)
  else
    FRoot := TPath.GetFullPath(ARoot);
  FRoot := IncludeTrailingPathDelimiter(FRoot);
  FTasks := TStringList.Create;
  FTaskDone := TList<Boolean>.Create;
end;

destructor TAgentTools.Destroy;
begin
  FTasks.Free;
  FTaskDone.Free;
  inherited;
end;

function TAgentTools.ResolveSafe(const APath: string; out AAbs: string; out AError: string): Boolean;
var
  LCandidate: string;
  LRootNoSlash: string;
begin
  AError := '';
  AAbs := '';
  if (APath = '') or (APath = '.') then
  begin
    AAbs := ExcludeTrailingPathDelimiter(FRoot);
    Exit(True);
  end;

  if TPath.IsPathRooted(APath) then
    LCandidate := APath
  else
    LCandidate := TPath.Combine(FRoot, APath);

  try
    AAbs := TPath.GetFullPath(LCandidate);
  except
    on E: Exception do
    begin
      AError := 'ERROR: invalid path: ' + E.Message;
      Exit(False);
    end;
  end;

  LRootNoSlash := ExcludeTrailingPathDelimiter(FRoot);
  if not (SameText(AAbs, LRootNoSlash) or
          AAbs.StartsWith(FRoot, True)) then
  begin
    AError := 'ERROR: path is outside the sandbox root';
    Exit(False);
  end;
  Result := True;
end;

function TAgentTools.read_file(const path: string): string;
var
  LAbs, LErr: string;
begin
  LogActivity('read_file', path);
  if not ResolveSafe(path, LAbs, LErr) then Exit(LErr);
  if not TFile.Exists(LAbs) then Exit('ERROR: file not found');
  try
    Result := TFile.ReadAllText(LAbs, TEncoding.UTF8);
  except
    on E: Exception do
      Result := 'ERROR: ' + E.Message;
  end;
end;

function TAgentTools.list_files(const path: string): string;
var
  LAbs, LErr: string;
  LArr: TJSONArray;
  LEntries: TArray<string>;
  LEntry, LRel: string;
  LRootForRel: string;
begin
  LogActivity('list_files', path);
  if not ResolveSafe(path, LAbs, LErr) then Exit(LErr);
  if not TDirectory.Exists(LAbs) then Exit('ERROR: directory not found');

  LRootForRel := IncludeTrailingPathDelimiter(LAbs);
  LArr := TJSONArray.Create;
  try
    try
      LEntries := TDirectory.GetFileSystemEntries(LAbs);
    except
      on E: Exception do
      begin
        LArr.Free;
        Exit('ERROR: ' + E.Message);
      end;
    end;

    for LEntry in LEntries do
    begin
      LRel := LEntry;
      if LRel.StartsWith(LRootForRel, True) then
        LRel := LRel.Substring(LRootForRel.Length);
      if TDirectory.Exists(LEntry) then
        LRel := LRel + '/';
      LArr.Add(LRel);
    end;
    Result := LArr.ToJSON;
  finally
    LArr.Free;
  end;
end;

function TAgentTools.RequestApproval(const ATool, ADetail: string): Boolean;
begin
  if Assigned(FOnApprove) then
    Result := FOnApprove(ATool, ADetail)
  else
    Result := False;
end;

procedure TAgentTools.LogActivity(const ATool, ADetail: string);
begin
  if Assigned(FOnLog) then
    FOnLog(ATool, ADetail);
end;

function TAgentTools.grep_files(const pattern, path, include: string): string;
const
  MAX_MATCHES = 200;
var
  LAbs, LErr: string;
  LFiles: TArray<string>;
  LFile, LLine, LRelFile: string;
  LReader: TStreamReader;
  LLineNum: Integer;
  LMatchCount: Integer;
  LSb: TStringBuilder;
  LRegex: TRegEx;
  LRegexOk: Boolean;
begin
  LogActivity('grep_files', pattern);
  if Trim(pattern) = '' then
    Exit('ERROR: pattern must be non-empty');
  if not ResolveSafe(path, LAbs, LErr) then Exit(LErr);
  if not TDirectory.Exists(LAbs) then Exit('ERROR: directory not found');

  // Try to compile as regex; fall back to literal match if invalid.
  LRegexOk := True;
  try
    LRegex := TRegEx.Create(pattern, [roIgnoreCase]);
  except
    LRegexOk := False;
  end;

  if include <> '' then
    LFiles := TDirectory.GetFiles(LAbs, include, TSearchOption.soAllDirectories)
  else
    LFiles := TDirectory.GetFiles(LAbs, '*', TSearchOption.soAllDirectories);

  LMatchCount := 0;
  LSb := TStringBuilder.Create;
  try
    for LFile in LFiles do
    begin
      if LMatchCount >= MAX_MATCHES then
        Break;
      // Skip binary-looking files by extension.
      var LExt := LowerCase(ExtractFileExt(LFile));
      if (LExt = '.exe') or (LExt = '.dll') or (LExt = '.obj') or
         (LExt = '.dcu') or (LExt = '.bpl') or (LExt = '.zip') or
         (LExt = '.png') or (LExt = '.jpg') or (LExt = '.gif') or
         (LExt = '.bmp') or (LExt = '.ico') or (LExt = '.pdf') or
         (LExt = '.db') or (LExt = '.sqlite') then
        Continue;

      LRelFile := LFile;
      if LRelFile.StartsWith(FRoot, True) then
        LRelFile := LRelFile.Substring(Length(FRoot));
      LRelFile := StringReplace(LRelFile, '\', '/', [rfReplaceAll]);

      try
        LReader := TStreamReader.Create(LFile, TEncoding.UTF8, True);
        try
          LLineNum := 0;
          while not LReader.EndOfStream do
          begin
            LLine := LReader.ReadLine;
            Inc(LLineNum);
            var LMatch: Boolean;
            if LRegexOk then
              LMatch := LRegex.IsMatch(LLine)
            else
              LMatch := LLine.Contains(pattern);
            if LMatch then
            begin
              LSb.Append(LRelFile).Append(':').Append(LLineNum).Append(': ').AppendLine(LLine);
              Inc(LMatchCount);
              if LMatchCount >= MAX_MATCHES then
                Break;
            end;
          end;
        finally
          LReader.Free;
        end;
      except
        // Skip files that cannot be read (binary, locked, etc.)
      end;
    end;

    if LMatchCount = 0 then
      Result := '(no matches found)'
    else
    begin
      if LMatchCount >= MAX_MATCHES then
        LSb.AppendLine('... (results capped at ' + IntToStr(MAX_MATCHES) + ' matches)');
      Result := LSb.ToString;
    end;
  finally
    LSb.Free;
  end;
end;

function TAgentTools.glob_files(const pattern, path: string): string;
const
  MAX_RESULTS = 500;
var
  LAbs, LErr: string;
  LAllFiles: TArray<string>;
  LFile, LRelFile: string;
  LArr: TJSONArray;
  LCount: Integer;
begin
  LogActivity('glob_files', pattern);
  if Trim(pattern) = '' then
    Exit('ERROR: pattern must be non-empty');
  if not ResolveSafe(path, LAbs, LErr) then Exit(LErr);
  if not TDirectory.Exists(LAbs) then Exit('ERROR: directory not found');

  LAllFiles := TDirectory.GetFiles(LAbs, '*', TSearchOption.soAllDirectories);
  LArr := TJSONArray.Create;
  try
    LCount := 0;
    for LFile in LAllFiles do
    begin
      if LCount >= MAX_RESULTS then
        Break;
      // Match just the filename against the pattern.
      if not MatchesMask(ExtractFileName(LFile), pattern) then
        Continue;
      LRelFile := LFile;
      if LRelFile.StartsWith(FRoot, True) then
        LRelFile := LRelFile.Substring(Length(FRoot));
      LRelFile := StringReplace(LRelFile, '\', '/', [rfReplaceAll]);
      LArr.Add(LRelFile);
      Inc(LCount);
    end;
    if LCount >= MAX_RESULTS then
      LArr.Add('... (results capped at ' + IntToStr(MAX_RESULTS) + ' entries)');
    Result := LArr.ToJSON;
  finally
    LArr.Free;
  end;
end;

function TAgentTools.spawn_agent(const task: string): string;
begin
  LogActivity('spawn_agent', task);
  if Trim(task) = '' then
    Exit('ERROR: task must be non-empty');
  if not Assigned(FOnSpawnAgent) then
    Exit('ERROR: sub-agent execution is not available in this environment');
  try
    Result := FOnSpawnAgent(task);
  except
    on E: Exception do
      Result := 'ERROR: sub-agent failed: ' + E.Message;
  end;
end;

function TAgentTools.web_fetch(const url: string): string;
const
  MAX_RESPONSE_SIZE = 100000; // ~100KB text cap
var
  LHttp: THTTPClient;
  LResp: IHTTPResponse;
begin
  LogActivity('web_fetch', url);
  if Trim(url) = '' then
    Exit('ERROR: url must be non-empty');
  if not (url.StartsWith('http://', True) or url.StartsWith('https://', True)) then
    Exit('ERROR: url must start with http:// or https://');

  LHttp := THTTPClient.Create;
  try
    LHttp.ConnectionTimeout := 15000;
    LHttp.ResponseTimeout := 30000;
    LHttp.UserAgent := 'GPTSmith/1.0';
    try
      LResp := LHttp.Get(url);
      if (LResp.StatusCode >= 200) and (LResp.StatusCode < 300) then
      begin
        Result := LResp.ContentAsString;
        if Length(Result) > MAX_RESPONSE_SIZE then
          Result := Copy(Result, 1, MAX_RESPONSE_SIZE) +
            #10 + '... (truncated at ' + IntToStr(MAX_RESPONSE_SIZE) + ' chars)';
      end
      else
        Result := Format('ERROR: HTTP %d %s', [LResp.StatusCode, LResp.StatusText]);
    except
      on E: Exception do
        Result := 'ERROR: ' + E.Message;
    end;
  finally
    LHttp.Free;
  end;
end;

function TAgentTools.manage_tasks(const action: string): string;
var
  Cmd, Arg: string;
  Idx, i: Integer;
  Sb: TStringBuilder;
  SpacePos: Integer;
begin
  LogActivity('manage_tasks', action);
  if Trim(action) = '' then
    Exit('ERROR: action must be non-empty. Use "add <desc>", "done <number>", or "list".');

  SpacePos := Pos(' ', action);
  if SpacePos > 0 then
  begin
    Cmd := LowerCase(Copy(action, 1, SpacePos - 1));
    Arg := Trim(Copy(action, SpacePos + 1, MaxInt));
  end
  else
  begin
    Cmd := LowerCase(Trim(action));
    Arg := '';
  end;

  if Cmd = 'add' then
  begin
    if Arg = '' then
      Exit('ERROR: provide a task description, e.g. "add Fix the login bug"');
    FTasks.Add(Arg);
    FTaskDone.Add(False);
    Result := Format('Task %d added: %s', [FTasks.Count, Arg]);
  end
  else if Cmd = 'done' then
  begin
    Idx := StrToIntDef(Arg, 0);
    if (Idx < 1) or (Idx > FTasks.Count) then
      Exit(Format('ERROR: invalid task number %s. Use "list" to see tasks.', [Arg]));
    FTaskDone[Idx - 1] := True;
    Result := Format('Task %d marked done: %s', [Idx, FTasks[Idx - 1]]);
  end
  else if Cmd = 'list' then
  begin
    if FTasks.Count = 0 then
      Exit('No tasks. Use "add <description>" to create one.');
    Sb := TStringBuilder.Create;
    try
      for i := 0 to FTasks.Count - 1 do
      begin
        if FTaskDone[i] then
          Sb.Append('[x] ')
        else
          Sb.Append('[ ] ');
        Sb.Append(IntToStr(i + 1)).Append('. ').AppendLine(FTasks[i]);
      end;
      Result := Sb.ToString;
    finally
      Sb.Free;
    end;
  end
  else
    Result := 'ERROR: unknown action "' + Cmd + '". Use "add <desc>", "done <number>", or "list".';
end;

function TAgentTools.schedule_task(const task: string; const delay_seconds: Integer): string;
begin
  LogActivity('schedule_task', Format('%ds: %s', [delay_seconds, task]));
  if Trim(task) = '' then
    Exit('ERROR: task must be non-empty');
  if delay_seconds < 1 then
    Exit('ERROR: delay_seconds must be at least 1');
  if not Assigned(FOnScheduleTask) then
    Exit('ERROR: scheduled tasks are not available in this environment');
  try
    FOnScheduleTask(task, delay_seconds);
    Result := Format('Scheduled: "%s" will run in %d seconds.', [task, delay_seconds]);
  except
    on E: Exception do
      Result := 'ERROR: ' + E.Message;
  end;
end;

function TAgentTools.enter_plan_mode: string;
begin
  LogActivity('enter_plan_mode', '');
  if FPlanMode then
    Exit('Already in plan mode. Use read_file and list_files to investigate, then call submit_plan.');
  FPlanMode := True;
  Result := 'Plan mode active. edit_file and run_bash are disabled until your plan is approved. ' +
            'Use read_file and list_files to investigate, then call submit_plan with your plan.';
end;

function TAgentTools.submit_plan(const plan: string): string;
var
  LFeedback: string;
  LApproved: Boolean;
begin
  LogActivity('submit_plan', '(' + IntToStr(Length(plan)) + ' chars)');
  if not FPlanMode then
    Exit('ERROR: not in plan mode. Call enter_plan_mode first if you want to propose a plan.');
  if Trim(plan) = '' then
    Exit('ERROR: plan must be non-empty');

  if not Assigned(FOnPlanReview) then
  begin
    // No reviewer wired — auto-approve and exit plan mode so the agent isn't stuck.
    FPlanMode := False;
    Exit('Plan auto-approved (no reviewer wired). You may now use edit_file and run_bash.');
  end;

  LFeedback := '';
  LApproved := FOnPlanReview(plan, LFeedback);
  if LApproved then
  begin
    FPlanMode := False;
    Result := 'Plan approved by user. You may now use edit_file and run_bash to execute it.';
  end
  else
  begin
    if LFeedback = '' then
      LFeedback := '(no feedback given)';
    Result := 'Plan rejected by user. Feedback: ' + LFeedback +
              '. You are still in plan mode — refine the plan and call submit_plan again, ' +
              'or ask the user a clarifying question.';
  end;
end;

function TAgentTools.run_bash(const command: string): string;
{$IFDEF MSWINDOWS}
var
  LSI: TStartupInfo;
  LPI: TProcessInformation;
  LCmdLine: string;
  LTempFile: string;
  LExitCode: DWORD;
  LOutput: string;
  LWorkDir: string;
  LCmdBuffer: array of Char;
begin
  LogActivity('run_bash', command);

  if FPlanMode then
    Exit('ERROR: in plan mode — run_bash is disabled until your plan is approved. Call submit_plan first.');

  if Trim(command) = '' then
    Exit('ERROR: empty command');

  if not RequestApproval('run_bash', command) then
    Exit('ERROR: user denied execution of this command');

  LTempFile := TPath.Combine(TPath.GetTempPath,
    'agent_' + TGUID.NewGuid.ToString.Replace('{', '').Replace('}', '').Replace('-', '') + '.out');
  LCmdLine := Format('cmd.exe /c %s > "%s" 2>&1', [command, LTempFile]);
  LWorkDir := ExcludeTrailingPathDelimiter(FRoot);

  // CreateProcessW requires a writable buffer for the command line.
  SetLength(LCmdBuffer, Length(LCmdLine) + 1);
  Move(PChar(LCmdLine)^, LCmdBuffer[0], (Length(LCmdLine) + 1) * SizeOf(Char));

  FillChar(LSI, SizeOf(LSI), 0);
  LSI.cb := SizeOf(LSI);
  LSI.dwFlags := STARTF_USESHOWWINDOW;
  LSI.wShowWindow := SW_HIDE;
  FillChar(LPI, SizeOf(LPI), 0);

  if not CreateProcess(nil, PChar(@LCmdBuffer[0]), nil, nil, False,
    CREATE_NO_WINDOW, nil, PChar(LWorkDir), LSI, LPI) then
  begin
    if TFile.Exists(LTempFile) then TFile.Delete(LTempFile);
    Exit('ERROR: CreateProcess failed: ' + SysErrorMessage(GetLastError));
  end;

  try
    WaitForSingleObject(LPI.hProcess, INFINITE);
    GetExitCodeProcess(LPI.hProcess, LExitCode);
  finally
    CloseHandle(LPI.hProcess);
    CloseHandle(LPI.hThread);
  end;

  LOutput := '';
  if TFile.Exists(LTempFile) then
  try
    try
      LOutput := TFile.ReadAllText(LTempFile);
    except
      on E: Exception do
        LOutput := '(failed to read process output: ' + E.Message + ')';
    end;
  finally
    try TFile.Delete(LTempFile); except end;
  end;

  Result := Format('exit code: %d'#10'%s', [LExitCode, LOutput]);
end;
{$ELSE}
begin
  Result := 'ERROR: run_bash is only implemented on Windows';
end;
{$ENDIF}

function TAgentTools.edit_file(const path, old_str, new_str: string): string;
var
  LAbs, LErr, LContent, LUpdated: string;
  LExists: Boolean;
begin
  if FPlanMode then
    Exit('ERROR: in plan mode — edit_file is disabled until your plan is approved. Call submit_plan first.');
  if not ResolveSafe(path, LAbs, LErr) then Exit(LErr);

  LExists := TFile.Exists(LAbs);

  if (not LExists) and (old_str = '') then
  begin
    try
      TDirectory.CreateDirectory(TPath.GetDirectoryName(LAbs));
      TFile.WriteAllText(LAbs, new_str, TEncoding.UTF8);
      LogActivity('edit_file', 'created ' + LAbs);
      Exit('OK (created)');
    except
      on E: Exception do
        Exit('ERROR: ' + E.Message);
    end;
  end;

  if not LExists then
    Exit('ERROR: file not found and old_str was not empty');

  try
    LContent := TFile.ReadAllText(LAbs, TEncoding.UTF8);
  except
    on E: Exception do
      Exit('ERROR: read failed: ' + E.Message);
  end;

  if old_str = '' then
    Exit('ERROR: old_str must be non-empty when editing an existing file');

  if Pos(old_str, LContent) = 0 then
    Exit('ERROR: old_str not found in file');

  LUpdated := StringReplace(LContent, old_str, new_str, [rfReplaceAll]);

  try
    TFile.WriteAllText(LAbs, LUpdated, TEncoding.UTF8);
    LogActivity('edit_file', 'edited ' + LAbs);
    Result := 'OK';
  except
    on E: Exception do
      Result := 'ERROR: write failed: ' + E.Message;
  end;
end;

end.
