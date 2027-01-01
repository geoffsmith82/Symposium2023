unit ApiKeyStore.Windows;

interface
{$IFDEF MSWINDOWS}
uses
  System.SysUtils,
  System.Classes,
  ApiKeyStore,
  Winapi.Windows;

type
  TWindowsApiKeyStore = class(TJSONFileKeyStore)
  private
    function ProtectData(const Data: TBytes): TBytes;
    function UnprotectData(const ProtectedData: TBytes): TBytes;
  protected
    function StoreFileName: string; override;
    function EncryptKey(const AKey: string): string; override;
    function DecryptKey(const AStored: string): string; override;
  end;

{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
  System.IOUtils,
  System.NetEncoding;

type
  DATA_BLOB = record
    cbData: DWORD;   // Length of the data in bytes
    pbData: PByte;   // Pointer to the data buffer
  end;

const
  CRYPTPROTECT_UI_FORBIDDEN = $1;          // Prevents any user interface prompts
  CRYPTPROTECT_LOCAL_MACHINE = $4;         // Data is encrypted for the local machine context (any user on the machine)

function CryptProtectData(pDataIn: PDATA_BLOB; szDataDescr: LPCWSTR;
  pOptionalEntropy: PDATA_BLOB; pvReserved: Pointer;
  pPromptStruct: Pointer; dwFlags: DWORD;
  pDataOut: PDATA_BLOB): BOOL; stdcall; external 'Crypt32.dll';

function CryptUnprotectData(pDataIn: PDATA_BLOB; ppszDataDescr: PLPWSTR;
  pOptionalEntropy: PDATA_BLOB; pvReserved: Pointer;
  pPromptStruct: Pointer; dwFlags: DWORD;
  pDataOut: PDATA_BLOB): BOOL; stdcall; external 'Crypt32.dll';

{ TWindowsApiKeyStore }



function TWindowsApiKeyStore.ProtectData(const Data: TBytes): TBytes;
var
  DataIn, DataOut: DATA_BLOB;
begin
  DataIn.cbData := Length(Data);
  DataIn.pbData := @Data[0];

  if CryptProtectData(@DataIn, nil, nil, nil, nil, CRYPTPROTECT_LOCAL_MACHINE, @DataOut) then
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

