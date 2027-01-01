unit ApiKeyStore.Windows;

interface
{$IFDEF MSWINDOWS}
uses
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  ApiKeyStore,
  Winapi.Windows;

type
  // The keys are encrypted by Windows (DPAPI) for the user, on this computer.
  // Until January 2027 that was for every user of the computer. Keys from then
  // are encrypted again, all at once, when the first key is read.
  TWindowsApiKeyStore = class(TJSONFileKeyStore)
  private
    FLock: TMutex; // other programs use the same file
    FConverted: Boolean;
    procedure ConvertOldKeys;
    function ProtectData(const Data: TBytes): TBytes;
    function UnprotectData(const ProtectedData: TBytes): TBytes;
  protected
    function StoreFileName: string; override;
    procedure WriteStore(const AText: string); override;
    function EncryptKey(const AKey: string): string; override;
    function DecryptKey(const AStored: string): string; override;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure SaveApiKey(const Name, ApiKey: string); override;
    function LoadApiKey(const Name: string): string; override;
    procedure SaveSetting(const Name, Value: string); override;
    function LoadSetting(const Name: string): string; override;
  end;

{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
  System.IOUtils,
  System.JSON,
  System.NetEncoding;

type
  DATA_BLOB = record
    cbData: DWORD;   // Length of the data in bytes
    pbData: PByte;   // Pointer to the data buffer
  end;

const
  CRYPTPROTECT_UI_FORBIDDEN = $1;          // Prevents any user interface prompts
  CRYPTPROTECT_LOCAL_MACHINE = $4;         // Any user on the machine can decrypt it: how keys were saved before
  // How every value encrypted by DPAPI starts, in Base64
  DPAPI_START = 'AQAAANCMnd8BFdERjHoA';
  // Where such a value has the flags it was encrypted with. Windows does not
  // document this. If it ever changes, old keys are still read, only not converted
  DPAPI_FLAGS_OFFSET = 40;

function CryptProtectData(pDataIn: PDATA_BLOB; szDataDescr: LPCWSTR;
  pOptionalEntropy: PDATA_BLOB; pvReserved: Pointer;
  pPromptStruct: Pointer; dwFlags: DWORD;
  pDataOut: PDATA_BLOB): BOOL; stdcall; external 'Crypt32.dll';

function CryptUnprotectData(pDataIn: PDATA_BLOB; ppszDataDescr: PLPWSTR;
  pOptionalEntropy: PDATA_BLOB; pvReserved: Pointer;
  pPromptStruct: Pointer; dwFlags: DWORD;
  pDataOut: PDATA_BLOB): BOOL; stdcall; external 'Crypt32.dll';

function IsForWholeMachine(const AStored: string): Boolean;
var
  LData: TBytes;
begin
  if not AStored.StartsWith(DPAPI_START) then
    Exit(False);
  LData := TNetEncoding.Base64String.DecodeStringToBytes(AStored);
  Result := (Length(LData) >= DPAPI_FLAGS_OFFSET + SizeOf(DWORD)) and
    (PDWORD(@LData[DPAPI_FLAGS_OFFSET])^ and CRYPTPROTECT_LOCAL_MACHINE <> 0);
end;

{ TWindowsApiKeyStore }

constructor TWindowsApiKeyStore.Create;
begin
  inherited Create;
  FLock := TMutex.Create(nil, False, 'Local\DelphiApiKeyStore');
end;

destructor TWindowsApiKeyStore.Destroy;
begin
  FLock.Free;
  inherited;
end;

// The old file is there until the new one is complete, and who may open it
// stays as it was
procedure TWindowsApiKeyStore.WriteStore(const AText: string);
var
  LNewFile: string;
begin
  if not TFile.Exists(StoreFileName) then
  begin
    inherited;
    Exit;
  end;
  LNewFile := StoreFileName + '.new';
  TFile.WriteAllText(LNewFile, AText);
  if not ReplaceFile(PChar(StoreFileName), PChar(LNewFile), nil, 0, nil, nil) then
  begin
    try
      RaiseLastOSError;
    finally
      DeleteFile(PChar(LNewFile));
    end;
  end;
end;

procedure TWindowsApiKeyStore.ConvertOldKeys;
var
  LStore: TJSONObject;
  LPair: TJSONPair;
  LOld, LNew, LKey: string;
  LChanged: Boolean;
begin
  if FConverted or not TFile.Exists(StoreFileName) then
    Exit;
  FConverted := True; // once, also when it fails: reading works without
  try
    LStore := OpenJSONStore(StoreFileName);
    try
      LChanged := False;
      for LPair in LStore do
      begin
        LOld := LPair.JsonValue.Value;
        if not IsForWholeMachine(LOld) then
          Continue;
        try
          LKey := DecryptKey(LOld);
          LNew := EncryptKey(LKey);
          if DecryptKey(LNew) <> LKey then
            Continue;
        except
          Continue; // from another computer: leave it as it is
        end;
        LPair.JsonValue := TJSONString.Create(LNew);
        LChanged := True;
      end;
      if LChanged then
        WriteStore(LStore.ToJSON);
    finally
      LStore.Free;
    end;
  except
    // The old keys are still in the file and can be read
  end;
end;

procedure TWindowsApiKeyStore.SaveApiKey(const Name, ApiKey: string);
begin
  FLock.Acquire;
  try
    inherited;
  finally
    FLock.Release;
  end;
end;

function TWindowsApiKeyStore.LoadApiKey(const Name: string): string;
begin
  FLock.Acquire;
  try
    ConvertOldKeys;
    Result := inherited LoadApiKey(Name);
  finally
    FLock.Release;
  end;
end;

procedure TWindowsApiKeyStore.SaveSetting(const Name, Value: string);
begin
  FLock.Acquire;
  try
    inherited;
  finally
    FLock.Release;
  end;
end;

function TWindowsApiKeyStore.LoadSetting(const Name: string): string;
begin
  FLock.Acquire;
  try
    Result := inherited LoadSetting(Name);
  finally
    FLock.Release;
  end;
end;



function TWindowsApiKeyStore.ProtectData(const Data: TBytes): TBytes;
var
  DataIn, DataOut: DATA_BLOB;
begin
  DataIn.cbData := Length(Data);
  DataIn.pbData := @Data[0];

  if CryptProtectData(@DataIn, nil, nil, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, @DataOut) then
  try
    SetLength(Result, DataOut.cbData);
    Move(DataOut.pbData^, Result[0], DataOut.cbData);
  finally
    LocalFree(HLOCAL(DataOut.pbData));
  end
  else
    raise Exception.Create('Failed to encrypt data using DPAPI');
end;

function TWindowsApiKeyStore.UnprotectData(const ProtectedData: TBytes): TBytes;
var
  DataIn, DataOut: DATA_BLOB;
begin
  DataIn.cbData := Length(ProtectedData);
  DataIn.pbData := @ProtectedData[0];

  if CryptUnprotectData(@DataIn, nil, nil, nil, nil, 0, @DataOut) then
  try
    SetLength(Result, DataOut.cbData);
    Move(DataOut.pbData^, Result[0], DataOut.cbData);
  finally
    LocalFree(HLOCAL(DataOut.pbData));
  end
  else
    raise Exception.Create('Failed to decrypt data using DPAPI');
end;

function TWindowsApiKeyStore.StoreFileName: string;
begin
  Result := TPath.Combine(TPath.GetDocumentsPath, 'ApiKeys.json');
end;

function TWindowsApiKeyStore.EncryptKey(const AKey: string): string;
begin
  Result := TNetEncoding.Base64String.EncodeBytesToString(ProtectData(TEncoding.UTF8.GetBytes(AKey)));
end;

function TWindowsApiKeyStore.DecryptKey(const AStored: string): string;
begin
  Result := TEncoding.UTF8.GetString(UnprotectData(TNetEncoding.Base64String.DecodeStringToBytes(AStored)));
end;

{$ENDIF}

end.

