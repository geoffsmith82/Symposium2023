unit udmFixInsight;

interface

uses
  System.SysUtils,
  System.Classes,
  Vcl.Forms;

type
  TdmFixInsight = class(TDataModule)
    procedure DataModuleDestroy(Sender: TObject);
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
    OutputLines : TStringList;
    procedure RunFixInsight(projectDir, projectFile: string);
  end;

implementation

{%CLASSGROUP 'System.Classes.TPersistent'}

{$R *.dfm}

uses
  RunProgram;

procedure TdmFixInsight.DataModuleDestroy(Sender: TObject);
begin
  FreeAndNil(OutputLines);
end;

procedure TdmFixInsight.DataModuleCreate(Sender: TObject);
begin
  OutputLines := TStringList.Create;
end;

procedure TdmFixInsight.RunFixInsight(projectDir, projectFile: string);
begin
  RunAndWait('C:\Program Files (x86)\FixInsight\FixInsightCL.exe', ['--xml', '--project=' + projectFile],
    projectDir, OutputLines);
  OutputLines.Add('Finished Checking project for problems');
end;

end.
