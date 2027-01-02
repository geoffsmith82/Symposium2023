unit RunProgram;

interface

uses
  System.Classes;

// Runs a program in AFolder, waits for it to end and adds the lines that it
// writes to AOutput. Each argument arrives as it is, whatever is in it. Raises
// an exception when the program cannot be started.
procedure RunAndWait(const AProgram: string; const AArguments: TArray<string>; const AFolder: string;
  AOutput: TStrings; AHideWindow: Boolean = True);

implementation

uses
  System.SysUtils,
  VSoft.Process;

procedure RunAndWait(const AProgram: string; const AArguments: TArray<string>; const AFolder: string;
  AOutput: TStrings; AHideWindow: Boolean);
var
  LProcess: IProcess;
  LArgument: string;
  LLines: IPipeTarget;
begin
  LProcess := TProcess.Create;
  LProcess.StartInfo.Executable := AProgram;
  LProcess.StartInfo.WorkingDirectory := AFolder;
  LProcess.StartInfo.HideWindow := AHideWindow;
  for LArgument in AArguments do
    LProcess.CommandLine.Add(LArgument);
  // Lines of both streams come one at a time
  LLines := TPipeTarget.ToLineDelegate(
    procedure(const ALine: string)
    begin
      AOutput.Add(ALine);
    end);
  LProcess.WithStdOutPipe(LLines);
  LProcess.WithStdErrPipe(LLines);
  if not LProcess.Execute then
    raise Exception.CreateFmt('%s could not be started: %s', [AProgram, LProcess.Errors.Text.Trim]);
end;

end.
