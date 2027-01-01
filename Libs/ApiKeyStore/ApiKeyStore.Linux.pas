unit ApiKeyStore.Linux;

interface

{$IFDEF LINUX}

uses
  System.SysUtils,
  ApiKeyStore;

type
  // Linux has no key store that is there on every machine: a server or a
  // container has none. So the keys are in a file that only the user may read,
  // as with ssh and the AWS command line. They are NOT encrypted in it: a key
  // for that would have to lie next to it, and protect nothing.
  TLinuxApiKeyStore = class(TJSONFileKeyStore)
  protected
    function StoreFileName: string; override;
    procedure WriteStore(const AText: string); override;
    function EncryptKey(const AKey: string): string; override;
    function DecryptKey(const AStored: string): string; override;
  end;

{$ENDIF}

implementation

{$IFDEF LINUX}

uses
  System.IOUtils,
  Posix.SysStat;

const
  ONLY_USER_FILE = S_IRUSR or S_IWUSR;
  ONLY_USER_FOLDER = ONLY_USER_FILE or S_IXUSR;

{ TLinuxApiKeyStore }

function TLinuxApiKeyStore.StoreFileName: string;
begin
  Result := GetEnvironmentVariable('XDG_CONFIG_HOME');
  if Result.IsEmpty then
    Result := TPath.Combine(TPath.GetHomePath, '.config');
  Result := TPath.Combine(TPath.Combine(Result, 'DelphiApiKeyStore'), 'ApiKeys.json');
end;

procedure TLinuxApiKeyStore.WriteStore(const AText: string);
var
  LFolder, LNewFile: string;
  LHandle: THandle;
  LBytes: TBytes;
begin
  LFolder := TPath.GetDirectoryName(StoreFileName);
  if not TDirectory.Exists(LFolder) then
  begin
    ForceDirectories(LFolder);
    chmod(PAnsiChar(UTF8String(LFolder)), ONLY_USER_FOLDER);
  end;
  // Nobody else can read it at any moment, and the old file is there until the
  // new one is complete
  LNewFile := StoreFileName + '.new';
  if TFile.Exists(LNewFile) then
    TFile.Delete(LNewFile);
  LHandle := FileCreate(LNewFile, ONLY_USER_FILE);
  if LHandle = THandle(INVALID_HANDLE_VALUE) then
    RaiseLastOSError;
  try
    LBytes := TEncoding.UTF8.GetBytes(AText);
    if FileWrite(LHandle, LBytes, 0, Length(LBytes)) <> Length(LBytes) then
      RaiseLastOSError;
  finally
    FileClose(LHandle);
  end;
  if not RenameFile(LNewFile, StoreFileName) then
    RaiseLastOSError;
end;

function TLinuxApiKeyStore.EncryptKey(const AKey: string): string;
begin
  Result := AKey;
end;

function TLinuxApiKeyStore.DecryptKey(const AStored: string): string;
begin
  Result := AStored;
end;

{$ENDIF}

end.
