program Calculator;

uses
  System.StartUpCopy,
  FMX.Forms,
  uMain in 'uMain.pas' {frmCalculator};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TfrmCalculator, frmCalculator);
  Application.Run;
end.
