program Agent;

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  System.IOUtils,
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  uAttributes in '..\Libs\LLM\uAttributes.pas',
  uLLM in '..\Libs\LLM\uLLM.pas',
  uAIRequest in '..\Libs\LLM\uAIRequest.pas',
  uLLM.Functions in '..\Libs\LLM\uLLM.Functions.pas',
  uLLM.OpenAI.Responses.Types in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.pas',
  uAgent.Tools in 'uAgent.Tools.pas';

const
  DEFAULT_MODEL = 'gpt-6.2-sol';
  SYSTEM_INSTRUCTIONS =
    'You are a code-editing agent operating directly on files in the user''s sandbox ' +
    'directory. You have these tools: read_file, list_files, grep_files, glob_files, ' +
    'edit_file, run_bash, web_fetch, manage_tasks, enter_plan_mode, submit_plan.' + #10 +
    #10 +
    'CRITICAL RULES:' + #10 +
    '1. ACT, DO NOT ANNOUNCE. Never say "I will do X" or "I''ll proceed now" or ' +
    '   "I''ll edit the file next". When you decide to take an action, emit the ' +
    '   tool call immediately in the same turn. Prose without an accompanying ' +
    '   tool call is wasted.' + #10 +
    '2. Once the user has given you a goal, keep calling tools until the goal is ' +
    '   complete or genuinely blocked. Do not stop and ask "shall I proceed?" — ' +
    '   the user already said yes by giving you the task.' + #10 +
    '3. read_file, list_files, and edit_file run with NO approval prompt and ' +
    '   take effect immediately. Use them freely. Only run_bash asks the user ' +
    '   for approval (the harness handles that for you).' + #10 +
    '4. After completing a task, give a brief one-or-two-sentence summary of ' +
    '   what you actually changed. Do not pad with plans or apologies.' + #10 +
    '5. If a previous turn of yours said "I will do X next", that means do X ' +
    '   NOW with a tool call before any further prose.' + #10 +
    #10 +
    'PLAN MODE:' + #10 +
    'For NON-TRIVIAL tasks (multi-file refactors, anything you can''t describe in ' +
    'one sentence, anything that touches code you have not yet read), you MUST ' +
    'use plan mode:' + #10 +
    '  a) Call enter_plan_mode FIRST.' + #10 +
    '  b) Use read_file and list_files to investigate. edit_file and run_bash ' +
    '     are disabled while in plan mode — do not bother trying them.' + #10 +
    '  c) Call submit_plan with a concrete written plan that lists which files ' +
    '     you will change and how. The user will approve or reject.' + #10 +
    '  d) On approval, plan mode exits and you may use edit_file and run_bash ' +
    '     to execute exactly what you proposed.' + #10 +
    '  e) On rejection, you remain in plan mode — refine the plan based on the ' +
    '     feedback and call submit_plan again.' + #10 +
    'For TRIVIAL tasks (read one file, fix one obvious typo, run one command), ' +
    'skip plan mode and just do it.' + #10 +
    #10 +
    'Prefer small, surgical edit_file calls over rewriting whole files. ' +
    'When run_bash is denied, do not retry the same command — adapt or ask the user.';

procedure ParseArgs(out AModel, ARoot: string);
var
  i: Integer;
  LArg: string;
begin
  AModel := DEFAULT_MODEL;
  ARoot := '';
  i := 1;
  while i <= ParamCount do
  begin
    LArg := ParamStr(i);
    if (LArg = '--model') and (i < ParamCount) then
    begin
      AModel := ParamStr(i + 1);
      Inc(i, 2);
    end
    else if (LArg = '--root') and (i < ParamCount) then
    begin
      ARoot := ParamStr(i + 1);
      Inc(i, 2);
    end
    else if (LArg = '--help') or (LArg = '-h') then
    begin
      Writeln('Usage: Agent [--model <name>] [--root <dir>]');
      Writeln('  --model    OpenAI Responses-API model (default: ', DEFAULT_MODEL, ')');
      Writeln('  --root     Sandbox directory (default: current working directory)');
      Halt(0);
    end
    else
      Inc(i);
  end;
end;

function ResolveAPIKey: string;
begin
  Result := TApiKeyStore.GetInstance.LoadApiKey('chatgpt_apikey');
  if Result = '' then
    Result := GetEnvironmentVariable('OPENAI_API_KEY');
end;

procedure RunRepl(const AModel, ARoot, AKey: string);
var
  LSvc: TOpenAIResponses;
  LTools: TAgentTools;
  LParams: TResponseCreateParams;
  LResp: TResponseObject;
  LLine, LLastID: string;
  LTurn: Integer;
begin
  LSvc := TOpenAIResponses.Create(AKey);
  LTools := TAgentTools.Create(ARoot);
  LParams := TResponseCreateParams.Create;
  try
    LSvc.Functions.RegisterFunction(@TAgentTools.read_file, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.list_files, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.grep_files, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.glob_files, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.edit_file, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.run_bash, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.web_fetch, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.manage_tasks, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.enter_plan_mode, LTools);
    LSvc.Functions.RegisterFunction(@TAgentTools.submit_plan, LTools);
    // spawn_agent and schedule_task stay unregistered until their
    // OnSpawnAgent/OnScheduleTask backends are wired up.

    LTools.OnLog :=
      procedure(const ATool, ADetail: string)
      begin
        Writeln('  [', ATool, '] ', ADetail);
      end;

    LTools.OnApprove :=
      function(const ATool, ADetail: string): Boolean
      var
        LAns: string;
      begin
        Writeln;
        Writeln('  >>> The agent wants to run a ', ATool, ':');
        Writeln('  >>>   ', ADetail);
        Write  ('  >>> Approve? [y/N]: ');
        Readln(LAns);
        Result := SameText(Trim(LAns), 'y') or SameText(Trim(LAns), 'yes');
        if Result then
          Writeln('  >>> approved')
        else
          Writeln('  >>> denied');
        Writeln;
      end;

    LTools.OnPlanReview :=
      function(const APlan: string; out AFeedback: string): Boolean
      var
        LAns: string;
      begin
        AFeedback := '';
        Writeln;
        Writeln('  ============== PROPOSED PLAN ==============');
        Writeln(APlan);
        Writeln('  ===========================================');
        Write  ('  Approve plan? [y/N]: ');
        Readln(LAns);
        Result := SameText(Trim(LAns), 'y') or SameText(Trim(LAns), 'yes');
        if Result then
          Writeln('  >>> plan approved')
        else
        begin
          Writeln('  >>> plan rejected');
          Write  ('  Feedback (one line, optional): ');
          Readln(AFeedback);
        end;
        Writeln;
      end;

    LParams.Model := AModel;
    LParams.Instructions := SYSTEM_INSTRUCTIONS;
    LParams.Store := True;
    LParams.HasStore := True;

    Writeln('Delphi code-editing agent');
    Writeln('  model: ', AModel);
    Writeln('  root:  ', LTools.Root);
    Writeln('  (blank line or Ctrl-C to quit)');
    Writeln;

    LLastID := '';
    LTurn := 0;
    while True do
    begin
      Write('You: ');
      if Eof then Break;
      Readln(LLine);
      LLine := Trim(LLine);
      if LLine = '' then Break;
      Inc(LTurn);

      LParams.ClearInput;
      LParams.PreviousResponseID := LLastID;
      LParams.AddInputMessage('user', LLine);

      try
        LResp := LSvc.RunWithTools(LParams);
      except
        on E: Exception do
        begin
          Writeln('[error] ', E.ClassName, ': ', E.Message);
          Continue;
        end;
      end;
      try
        Writeln('Agent: ', LResp.OutputText);
        Writeln('  [turn ', LTurn, ' tokens in=', LResp.Usage.InputTokens,
          ' out=', LResp.Usage.OutputTokens, ']');
        Writeln;
        LLastID := LResp.ID;
      finally
        LResp.Free;
      end;
    end;
  finally
    LParams.Free;
    LTools.Free;
    LSvc.Free;
  end;
end;

var
  GModel, GRoot, GKey: string;
begin
  try
    ParseArgs(GModel, GRoot);
    GKey := ResolveAPIKey;
    if GKey = '' then
    begin
      Writeln('No OpenAI key found in ApiKeyStore (chatgpt_apikey) or OPENAI_API_KEY env var.');
      Halt(1);
    end;
    RunRepl(GModel, GRoot, GKey);
  except
    on E: Exception do
    begin
      Writeln(E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
