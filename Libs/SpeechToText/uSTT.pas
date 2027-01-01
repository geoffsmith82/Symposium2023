unit uSTT;

interface

uses
  System.IOUtils,
  System.SysUtils,
  uAIRequest
  ;

type
  TBaseSpeechToText = class(TAIService)
  protected
    FResourceKey : string;
    // Host name or URL of the service, for services that have one per region
    FHost : string;
    // Raises for a reply other than 2xx
    procedure CheckStatus(AStatusCode: Integer; const AStatusText, ABody: string);
  public
    function TranscribeAudio(const FilePath, ModelName: string): string; virtual; abstract;
    function SupportedFormats(): TArray<string>; virtual; abstract;
    function IsFileSupported(const FilePath: string): Boolean;
    constructor Create(const AResourceKey: string; const AApplicationName: string; const AHost: string);
  end;

implementation

{ TBaseSpeechToText }

constructor TBaseSpeechToText.Create(const AResourceKey, AApplicationName, AHost: string);
begin
  inherited Create;
  FResourceKey := AResourceKey;
  FHost := AHost;
end;

procedure TBaseSpeechToText.CheckStatus(AStatusCode: Integer; const AStatusText, ABody: string);
begin
  if (AStatusCode < 200) or (AStatusCode > 299) then
    raise Exception.CreateFmt('%s: %d %s %s', [ClassName, AStatusCode, AStatusText, ABody]);
end;

function TBaseSpeechToText.IsFileSupported(const FilePath: string): Boolean;
var
  i : Integer;
  LFormats : TArray<string>;
  LExt : string;
begin
  Result := False;
  LFormats := SupportedFormats();
  LExt := TPath.GetExtension(FilePath).ToLower;
  for i := 0 to High(LFormats) do
  begin
    if ('.' + SupportedFormats[i].ToLower = LExt) then
      Exit(True);
  end;
end;

end.
