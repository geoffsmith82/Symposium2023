unit MCP.Client.Process;

// Runs an MCP server as a program on this computer and talks to it through its
// standard input and output. Works on Windows, macOS and Linux, with the
// VSoft.Process package from DPM.

interface

{$IF defined(MSWINDOWS) or defined(LINUX) or (defined(MACOS) and not defined(IOS))}
  {$DEFINE CAN_START} // the systems of a phone do not let a program do this
{$ENDIF}

uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  {$IFDEF CAN_START}
  VSoft.Process,
  {$ENDIF}
  MCP.Client;

type
  TMCPProcessTransport = class(TMCPTransport)
  private
    FCommand: string;
    FArguments: TArray<string>;
    FEnvironment: TArray<string>;
    FFolder: string;
    {$IFDEF CAN_START}
    FProcess: IProcess;
    FInput: IInteractivePipeSource;
    FEnded: IInterface; // a TSignal
    FClosing: Boolean;
    FLine: TBytes;  // a message that is not complete yet
    FUsed: Integer; // of FLine
    FLastErrors: string;
    procedure StartProgram;
    // These come from threads of the process, one at a time
    procedure TakeOutput(const AData: TBytes; ALength: NativeUInt);
    procedure TakeErrors(const AData: TBytes; ALength: NativeUInt);
    procedure ProgramEnded(const AProcess: IProcess; AExitCode: Cardinal);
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

// The full name of a program in PATH; raises EMCPError when it is not there
function FindProgram(const ACommand: string): string;

implementation

uses
  System.IOUtils,
  System.Math,
  System.StrUtils;

const
  {$IFDEF MSWINDOWS}
  PASSED_ON: array[0..19] of string = ('APPDATA', 'COMSPEC', 'HOMEDRIVE', 'HOMEPATH', 'LOCALAPPDATA',
    'NUMBER_OF_PROCESSORS', 'OS', 'PATH', 'PATHEXT', 'PROCESSOR_ARCHITECTURE', 'PROGRAMDATA',
    'PROGRAMFILES', 'PROGRAMFILES(X86)', 'SYSTEMDRIVE', 'SYSTEMROOT', 'TEMP', 'TMP', 'USERNAME',
    'USERPROFILE', 'WINDIR');
  {$ELSE}
  PASSED_ON: array[0..10] of string = ('HOME', 'LANG', 'LC_ALL', 'LC_CTYPE', 'LOGNAME', 'PATH', 'SHELL',
    'TERM', 'TMPDIR', 'TZ', 'USER');
  {$ENDIF}

// The folders where programs are, as in PATH
function ProgramFolders: string;
{$IFNDEF MSWINDOWS}
var
  LFolder: string;
{$ENDIF}
begin
  Result := GetEnvironmentVariable('PATH');
  {$IFNDEF MSWINDOWS}
  // A program that is not started from a terminal gets a PATH without the
  // folders where npx and uvx are
  for LFolder in ['/usr/local/bin', '/opt/homebrew/bin', TPath.Combine(TPath.GetHomePath, '.local/bin'),
    '/usr/bin', '/bin'] do
    if not (':' + Result + ':').Contains(':' + LFolder + ':') and TDirectory.Exists(LFolder) then
      Result := Result + IfThen(Result <> '', ':') + LFolder;
  {$ENDIF}
end;

function FindProgram(const ACommand: string): string;
var
  LFolder, LExtension: string;
  LExtensions: TArray<string>;
begin
  if ACommand.Trim = '' then
    raise EMCPError.Create('There is no command to start the MCP server');
  {$IFDEF MSWINDOWS}
  LExtensions := ['.exe', '.cmd', '.bat']; // npx is an npx.cmd
  if ExtractFileExt(ACommand) <> '' then
    LExtensions := [''] + LExtensions;
  {$ELSE}
  LExtensions := [''];
  {$ENDIF}

  if (ExtractFilePath(ACommand) <> '') then
  begin
    for LExtension in LExtensions do
      if FileExists(ACommand + LExtension) then
        Exit(ExpandFileName(ACommand + LExtension));
  end
  else
    // Not in the current folder, where somebody may have put another program
    for LFolder in ProgramFolders.Split([PathSep]) do
      if LFolder.Trim <> '' then
        for LExtension in LExtensions do
        begin
          Result := IncludeTrailingPathDelimiter(LFolder.Trim.DeQuotedString('"')) + ACommand + LExtension;
          if FileExists(Result) then
            Exit;
        end;
  raise EMCPError.CreateFmt('The program for the MCP server was not found: %s', [ACommand]);
end;

{$IFDEF CAN_START}

const
  // What the server is given to finish by itself
  FINISH_MILLISECONDS = 2000;
  KEEP_ERRORS = 2000; // characters

type
  // Outlives the transport for as long as the thread that sets it needs it
  TSignal = class(TInterfacedObject)
  private
    FEvent: TEvent;
  public
    constructor Create;
    destructor Destroy; override;
  end;

constructor TSignal.Create;
begin
  inherited;
  FEvent := TEvent.Create(nil, True, False, '');
end;

destructor TSignal.Destroy;
begin
  FEvent.Free;
  inherited;
end;

// Messages have to be UTF-8, but not every server keeps to that, and a message
// that is thrown away leaves its request waiting until the time limit
function ToText(const AData: TBytes; ACount: Integer): string;
{$IFNDEF MSWINDOWS}
var
  I: Integer;
{$ENDIF}
begin
  try
    Result := TEncoding.UTF8.GetString(AData, 0, ACount);
  except
    on EEncodingError do
    begin
      {$IFDEF MSWINDOWS}
      Result := TEncoding.ANSI.GetString(AData, 0, ACount);
      {$ELSE}
      Result := StringOfChar('?', ACount);
      for I := 0 to ACount - 1 do
        if AData[I] < 128 then
          Result[I + 1] := Char(AData[I]);
      {$ENDIF}
    end;
  end;
end;

{$IFDEF MSWINDOWS}
// The process library would take the quotes off an argument like "a"
function QuoteArgument(const AArgument: string): string;
var
  LChar: Char;
  LSlashes: Integer;
begin
  if (AArgument <> '') and (AArgument.IndexOfAny([' ', #9, '"']) < 0) then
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
{$ENDIF}

procedure AddArguments(const ALine: ICommandLineBuilder; const AProgram: string; const AArguments: TArray<string>);
var
  LArgument: string;
begin
  for LArgument in AArguments do
    {$IFDEF MSWINDOWS}
    // Windows hands these to cmd.exe. The library quotes them for that, and
    // refuses what cmd.exe would act on even in quotes.
    if MatchText(ExtractFileExt(AProgram), ['.cmd', '.bat']) then
      ALine.Add(LArgument)
    else
      ALine.Add(QuoteArgument(LArgument), TQuoted.qtNone);
    {$ELSE}
    ALine.Add(LArgument, TQuoted.qtNone); // there is no command line to quote it for
    {$ENDIF}
end;

procedure FillEnvironment(const ABuilder: IEnvironmentBuilder; const AOwn: TArray<string>);
var
  LName, LLine: string;
begin
  ABuilder.Clear;
  for LName in PASSED_ON do
    if GetEnvironmentVariable(LName) <> '' then
      ABuilder.AddOrSet(LName, GetEnvironmentVariable(LName));
  ABuilder.AddOrSet('PATH', ProgramFolders); // npx looks for node there
  for LLine in AOwn do
    if LLine.IndexOf('=') > 0 then
      ABuilder.AddOrSet(LLine.Substring(0, LLine.IndexOf('=')), LLine.Substring(LLine.IndexOf('=') + 1));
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
end;

destructor TMCPProcessTransport.Destroy;
begin
  Close;
  inherited;
end;

{$IFNDEF CAN_START}

procedure TMCPProcessTransport.Open;
begin
  raise EMCPError.Create('An MCP server cannot be started on this system');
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
  LProgram, LReason: string;
begin
  LProgram := FindProgram(FCommand);
  FProcess := TProcess.Create;
  FProcess.StartInfo.Executable := LProgram;
  FProcess.StartInfo.WorkingDirectory := FFolder;
  FProcess.StartInfo.HideWindow := True;
  AddArguments(FProcess.CommandLine, LProgram, FArguments);
  FillEnvironment(FProcess.Environment, FEnvironment);
  FInput := TPipeSource.Interactive;
  FProcess.WithStdInPipe(FInput);
  FProcess.WithStdOutPipe(TPipeTarget.ToMethod(TakeOutput));
  FProcess.WithStdErrPipe(TPipeTarget.ToMethod(TakeErrors));
  FProcess.OnExit := ProgramEnded;
  FEnded := TSignal.Create;
  LReason := '';
  try
    if FProcess.ExecuteAsync then
      Exit;
    LReason := FProcess.Errors.Text.Trim;
  except
    on E: Exception do
      LReason := E.Message;
  end;
  FEnded := nil; // nothing is running that could set it
  raise EMCPError.CreateFmt('The MCP server could not be started: %s (%s)', [LReason, LProgram]);
end;

procedure TMCPProcessTransport.Open;
begin
  Close;
  FClosing := False;
  FLastErrors := '';
  FUsed := 0;
  try
    StartProgram;
  except
    Close;
    raise;
  end;
end;

procedure TMCPProcessTransport.Close;
var
  LEnded: TEvent;
begin
  FClosing := True;
  if Assigned(FInput) then
    FInput.Close; // tells the server to finish
  if Assigned(FEnded) then
  begin
    LEnded := (FEnded as TSignal).FEvent;
    if LEnded.WaitFor(FINISH_MILLISECONDS) <> wrSignaled then
    begin
      FProcess.Terminate(0);
      LEnded.WaitFor(INFINITE); // after that, none of our methods is called
    end;
  end;
  FEnded := nil;
  FProcess := nil; // on Windows, this also ends what the server has left running
  FInput := nil;
  FLine := nil;
end;

// Queued by FInput, as the pipe may be full and the server busy or stuck
procedure TMCPProcessTransport.Send(const AMessage: string);
begin
  if Assigned(FInput) then
    FInput.Write(AMessage + #10, TEncoding.UTF8);
end;

// The line targets of the library cut a line after 1 MB, and messages can be larger
procedure TMCPProcessTransport.TakeOutput(const AData: TBytes; ALength: NativeUInt);
var
  LCount, LStart, LPart, I: Integer;
  LText: string;
begin
  LCount := Integer(ALength);
  LStart := 0;
  for I := 0 to LCount do
    if (I = LCount) or (AData[I] = 10) then
    begin
      LPart := I - LStart;
      if FUsed + LPart > Length(FLine) then
        SetLength(FLine, Max(FUsed + LPart, Length(FLine) * 2));
      if LPart > 0 then
        Move(AData[LStart], FLine[FUsed], LPart);
      Inc(FUsed, LPart);
      LStart := I + 1;
      if I < LCount then
      begin
        LText := ToText(FLine, FUsed).Trim;
        FUsed := 0;
        if (LText <> '') and not FClosing then
          DoMessage(LText);
      end;
    end;
end;

// Servers write their log here
procedure TMCPProcessTransport.TakeErrors(const AData: TBytes; ALength: NativeUInt);
var
  LText: string;
begin
  LText := ToText(AData, Integer(ALength));
  FLastErrors := FLastErrors + LText;
  if FLastErrors.Length > KEEP_ERRORS then
    FLastErrors := FLastErrors.Substring(FLastErrors.Length - KEEP_ERRORS);
  if not FClosing and (LText.Trim <> '') then
    DoLog(LText.TrimRight);
end;

// After the last of its output
procedure TMCPProcessTransport.ProgramEnded(const AProcess: IProcess; AExitCode: Cardinal);
var
  LSignal: IInterface;
  LReason: string;
begin
  LSignal := FEnded;
  try
    if not FClosing then
    begin
      LReason := Format('The MCP server has ended with code %d', [Integer(AExitCode)]);
      if FLastErrors.Trim <> '' then
        LReason := LReason + ': ' + FLastErrors.Trim;
      DoClosed(LReason);
    end;
  finally
    (LSignal as TSignal).FEvent.SetEvent;
  end;
end;

{$ENDIF}

end.
