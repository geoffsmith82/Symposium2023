unit udmCompiler;

interface

uses
  System.SysUtils,
  System.Classes,
  Vcl.Forms;

type
  TdmCompiler = class(TDataModule)
    procedure DataModuleDestroy(Sender: TObject);
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
    OutputLines : TStringList;
    procedure CompileProject(projectDir: string; projectFile:string);
  end;

implementation

{%CLASSGROUP 'System.Classes.TPersistent'}

{$R *.dfm}

uses
  RunProgram;

procedure TdmCompiler.DataModuleDestroy(Sender: TObject);
begin
  FreeAndNil(OutputLines);
end;

procedure TdmCompiler.CompileProject(projectDir, projectFile: string);
begin
  RunAndWait('dcc32', ['-B', '-NSVcl;System;Winapi', projectFile], projectDir, OutputLines);
  OutputLines.Add('Finished Running');
end;

procedure TdmCompiler.DataModuleCreate(Sender: TObject);
begin
  OutputLines := TStringList.Create;
end;

end.
