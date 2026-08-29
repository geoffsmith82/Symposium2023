program CalculatorTests;

{$APPTYPE CONSOLE}

uses
  DUnitX.Loggers.Console,
  DUnitX.Loggers.XML.NUnit,
  DUnitX.TestFramework,
  uCalculatorLogicTests in 'uCalculatorLogicTests.pas';

var
  Runner: ITestRunner;
  Results: IRunResults;
  Logger: ITestLogger;
begin
  TDUnitX.CheckCommandLine;
  Runner := TDUnitX.CreateRunner;
  Runner.UseRTTI := True;

  Logger := TDUnitXConsoleLogger.Create(True);
  Runner.AddLogger(Logger);
  Runner.AddLogger(TDUnitXXMLNUnitFileLogger.Create);

  Results := Runner.Execute;

  if not Results.AllPassed then
    ExitCode := 1
  else
    ExitCode := 0;
end.