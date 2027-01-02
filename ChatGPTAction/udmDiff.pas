unit udmDiff;

interface

uses
  System.SysUtils,
  System.Classes,
  Vcl.Forms;

type
  TdmDiff = class(TDataModule)
    procedure DataModuleDestroy(Sender: TObject);
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
    OutputLines : TStringList;
    procedure MergeDiff(projectdir: string; originalFilename, diffFilename: string);
  end;

implementation

{%CLASSGROUP 'System.Classes.TPersistent'}

{$R *.dfm}

uses
  RunProgram;

procedure TdmDiff.DataModuleDestroy(Sender: TObject);
begin
  FreeAndNil(OutputLines);
end;

procedure TdmDiff.DataModuleCreate(Sender: TObject);
begin
  OutputLines := TStringList.Create;
end;

{ TdmDiff }

procedure TdmDiff.MergeDiff(projectDir: string; originalFilename, diffFilename: string);
begin
  RunAndWait('C:\Program Files\TortoiseSVN\bin\TortoiseMerge.exe',
    ['/base:' + originalFilename, '/theirs:' + diffFilename], projectDir, OutputLines, False);
end;


end.
