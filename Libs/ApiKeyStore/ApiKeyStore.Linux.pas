unit ApiKeyStore.Linux;

interface

{$IFDEF LINUX}

uses
  System.SysUtils,
  ApiKeyStore;

type
  EApiKeyStoreException = class(Exception);

  // The keys are in a file that only the user may read, each encrypted with
  // AES-256-GCM. The secret for that comes from the first of these there is:
  //
  // 1. This computer: systemd 256 or later locks it to the computer AND the
  //    user. It asks nothing, and works for services too.
  // 2. The keyring of the desktop (GNOME Keyring, KWallet), through libsecret.
  // 3. A passphrase, from the environment variable APIKEYSTORE_PASSPHRASE or
  //    the Passphrase property. For servers and containers.
  //
  // With none of them, the keys are NOT encrypted, as with ssh and the AWS command
  // line: EncryptsKeys is then False, so that a program can warn about it. Keys
  // saved that way are encrypted when they are read and a secret is there.
  //
  // libsecret and OpenSSL are loaded when needed, so a program starts without.
  TLinuxApiKeyStore = class(TJSONFileKeyStore)
  private
    class var FPassphrase: string;
    class var FShared: Boolean;
  private
    FLockDepth: Integer;
    FLockFile: THandle;
    FMachineSecret: TBytes;
    FMachineFailed: Boolean;
    FKeyringSecret: TBytes;
    FKeyringFailed: Boolean;
    FDerivedKey, FDerivedSalt: TBytes;
    FDerivedFrom: string;
    class function GetPassphrase: string; static;
    function FindEntry(const APrefix: string): string;
    procedure EnsureFolder;
    procedure Lock;
    procedure Unlock;
    function MachineSecret(ACanCreate: Boolean): TBytes;
    function KeyringSecret(ACanCreate: Boolean): TBytes;
    function PassphraseKey(const ASalt: TBytes): TBytes;
  protected
    function StoreFileName: string; override;
    procedure WriteStore(const AText: string); override;
    function EncryptKey(const AKey: string): string; override;
    function DecryptKey(const AStored: string): string; override;
  public
    procedure SaveApiKey(const Name, ApiKey: string); override;
    function LoadApiKey(const Name: string): string; override;
    procedure SaveSetting(const Name, Value: string); override;
    function LoadSetting(const Name: string): string; override;
    function EncryptsKeys: Boolean; override;
    // For a program that asks the user for it. Set it before the first key is read.
    class property Passphrase: string read GetPassphrase write FPassphrase;
    // True for a file that has to work on more than one computer: new keys are
    // then not locked to this one. Set it before the first key is used.
    class property SharedBetweenComputers: Boolean read FShared write FShared;
  end;

{$ENDIF}

implementation

{$IFDEF LINUX}

uses
  System.IOUtils,
  System.JSON,
  System.NetEncoding,
  Posix.Base,
  Posix.Fcntl,
  Posix.SysSocket,
  Posix.SysStat,
  Posix.SysTime,
  Posix.SysUn,
  Posix.Unistd;

const
  ONLY_USER_FILE = S_IRUSR or S_IWUSR;
  ONLY_USER_FOLDER = ONLY_USER_FILE or S_IXUSR;
  PASSPHRASE_VARIABLE = 'APIKEYSTORE_PASSPHRASE';
  // In front of an encrypted key in the file: where its secret is
  BY_MACHINE = 'enc:machine:';
  BY_KEYRING = 'enc:keyring:';
  BY_PASSPHRASE = 'enc:passphrase:';
  // The entry in the file with the secret for BY_MACHINE, itself encrypted by systemd
  MACHINE_ENTRY = '(secret locked to this computer)';
  KEY_SIZE = 32;
  IV_SIZE = 12;
  TAG_SIZE = 16;
  SALT_SIZE = 16;
  PBKDF2_ROUNDS = 600000;

resourcestring
  NOT_THIS_MACHINE = 'The API keys in "%s" are locked to another computer or user, or systemd on this ' +
    'computer cannot unlock them. To use this computer, rename the file and enter the keys again.';

function Encode(const ABytes: TBytes): string;
begin
  Result := TNetEncoding.Base64String.EncodeBytesToString(ABytes);
end;

function Decode(const AText: string): TBytes;
begin
  Result := TNetEncoding.Base64String.DecodeStringToBytes(AText);
end;

{ OpenSSL }

const
  EVP_CTRL_GCM_GET_TAG = $10;
  EVP_CTRL_GCM_SET_TAG = $11;

type
  TOpenSSL = record
  private
    class var FHandle: HMODULE;
    class var RAND_bytes: function(ABuffer: PByte; ACount: Integer): Integer; cdecl;
    class var PKCS5_PBKDF2_HMAC: function(APass: PByte; APassLen: Integer; ASalt: PByte; ASaltLen, AIter: Integer;
      ADigest: Pointer; AKeyLen: Integer; AKey: PByte): Integer; cdecl;
    class var EVP_sha256: function: Pointer; cdecl;
    class var EVP_aes_256_gcm: function: Pointer; cdecl;
    class var EVP_CIPHER_CTX_new: function: Pointer; cdecl;
    class var EVP_CIPHER_CTX_free: procedure(ACtx: Pointer); cdecl;
    class var EVP_CIPHER_CTX_ctrl: function(ACtx: Pointer; AType, AArg: Integer; APtr: Pointer): Integer; cdecl;
    class var EVP_CipherInit_ex: function(ACtx, ACipher, AEngine: Pointer; AKey, AIV: PByte; AEncrypt: Integer): Integer; cdecl;
    class var EVP_CipherUpdate: function(ACtx: Pointer; AOut: PByte; var AOutLen: Integer; AIn: PByte; AInLen: Integer): Integer; cdecl;
    class var EVP_CipherFinal_ex: function(ACtx: Pointer; AOut: PByte; var AOutLen: Integer): Integer; cdecl;
    class procedure Check(AResult: Integer); static;
  public
    class function Load: Boolean; static;
    class function Random(ACount: Integer): TBytes; static;
    class function Derive(const APassphrase: string; const ASalt: TBytes): TBytes; static;
    // IV, encrypted text and tag, one after the other
    class function Encrypt(const AKey, AText: TBytes): TBytes; static;
    // False when the key is not the right one, or the data was changed
    class function Decrypt(const AKey, AData: TBytes; out AText: TBytes): Boolean; static;
  end;

class function TOpenSSL.Load: Boolean;
const
  NAMES: array[0..1] of string = ('libcrypto.so.3', 'libcrypto.so.1.1');
var
  LName: string;
  LHandle: HMODULE;
begin
  if FHandle <> 0 then
    Exit(True);
  for LName in NAMES do
  begin
    LHandle := SafeLoadLibrary(LName);
    if LHandle = 0 then
      Continue;
    @RAND_bytes := GetProcAddress(LHandle, 'RAND_bytes');
    @PKCS5_PBKDF2_HMAC := GetProcAddress(LHandle, 'PKCS5_PBKDF2_HMAC');
    @EVP_sha256 := GetProcAddress(LHandle, 'EVP_sha256');
    @EVP_aes_256_gcm := GetProcAddress(LHandle, 'EVP_aes_256_gcm');
    @EVP_CIPHER_CTX_new := GetProcAddress(LHandle, 'EVP_CIPHER_CTX_new');
    @EVP_CIPHER_CTX_free := GetProcAddress(LHandle, 'EVP_CIPHER_CTX_free');
    @EVP_CIPHER_CTX_ctrl := GetProcAddress(LHandle, 'EVP_CIPHER_CTX_ctrl');
    @EVP_CipherInit_ex := GetProcAddress(LHandle, 'EVP_CipherInit_ex');
    @EVP_CipherUpdate := GetProcAddress(LHandle, 'EVP_CipherUpdate');
    @EVP_CipherFinal_ex := GetProcAddress(LHandle, 'EVP_CipherFinal_ex');
    if Assigned(RAND_bytes) and Assigned(PKCS5_PBKDF2_HMAC) and Assigned(EVP_sha256) and
      Assigned(EVP_aes_256_gcm) and Assigned(EVP_CIPHER_CTX_new) and Assigned(EVP_CIPHER_CTX_free) and
      Assigned(EVP_CIPHER_CTX_ctrl) and Assigned(EVP_CipherInit_ex) and Assigned(EVP_CipherUpdate) and
      Assigned(EVP_CipherFinal_ex) then
    begin
      FHandle := LHandle;
      Exit(True);
    end;
    FreeLibrary(LHandle);
  end;
  Result := False;
end;

class procedure TOpenSSL.Check(AResult: Integer);
begin
  if AResult <> 1 then
    raise EApiKeyStoreException.Create('OpenSSL could not encrypt or decrypt an API key');
end;

class function TOpenSSL.Random(ACount: Integer): TBytes;
begin
  SetLength(Result, ACount);
  Check(RAND_bytes(PByte(Result), ACount));
end;

class function TOpenSSL.Derive(const APassphrase: string; const ASalt: TBytes): TBytes;
var
  LPass: TBytes;
begin
  LPass := TEncoding.UTF8.GetBytes(APassphrase);
  SetLength(Result, KEY_SIZE);
  Check(PKCS5_PBKDF2_HMAC(PByte(LPass), Length(LPass), PByte(ASalt), Length(ASalt), PBKDF2_ROUNDS,
    EVP_sha256(), KEY_SIZE, PByte(Result)));
end;

class function TOpenSSL.Encrypt(const AKey, AText: TBytes): TBytes;
var
  LCtx: Pointer;
  LIV, LTag: TBytes;
  LCount, LRest: Integer;
begin
  LIV := Random(IV_SIZE);
  SetLength(LTag, TAG_SIZE);
  SetLength(Result, Length(AText) + TAG_SIZE);
  LCtx := EVP_CIPHER_CTX_new();
  try
    Check(EVP_CipherInit_ex(LCtx, EVP_aes_256_gcm(), nil, PByte(AKey), PByte(LIV), 1));
    Check(EVP_CipherUpdate(LCtx, PByte(Result), LCount, PByte(AText), Length(AText)));
    Check(EVP_CipherFinal_ex(LCtx, PByte(Result) + LCount, LRest));
    Check(EVP_CIPHER_CTX_ctrl(LCtx, EVP_CTRL_GCM_GET_TAG, TAG_SIZE, PByte(LTag)));
  finally
    EVP_CIPHER_CTX_free(LCtx);
  end;
  SetLength(Result, LCount + LRest);
  Result := LIV + Result + LTag;
end;

class function TOpenSSL.Decrypt(const AKey, AData: TBytes; out AText: TBytes): Boolean;
var
  LCtx: Pointer;
  LIV, LText, LTag: TBytes;
  LCount, LRest: Integer;
begin
  AText := nil;
  if Length(AData) <= IV_SIZE + TAG_SIZE then
    Exit(False);
  LIV := Copy(AData, 0, IV_SIZE);
  LText := Copy(AData, IV_SIZE, Length(AData) - IV_SIZE - TAG_SIZE);
  LTag := Copy(AData, Length(AData) - TAG_SIZE, TAG_SIZE);
  SetLength(AText, Length(LText) + TAG_SIZE);
  LCtx := EVP_CIPHER_CTX_new();
  try
    Check(EVP_CipherInit_ex(LCtx, EVP_aes_256_gcm(), nil, PByte(AKey), PByte(LIV), 0));
    Check(EVP_CipherUpdate(LCtx, PByte(AText), LCount, PByte(LText), Length(LText)));
    Check(EVP_CIPHER_CTX_ctrl(LCtx, EVP_CTRL_GCM_SET_TAG, TAG_SIZE, PByte(LTag)));
    LRest := 0;
    Result := EVP_CipherFinal_ex(LCtx, PByte(AText) + LCount, LRest) = 1;
  finally
    EVP_CIPHER_CTX_free(LCtx);
  end;
  if Result then
    SetLength(AText, LCount + LRest)
  else
    AText := nil;
end;

{ systemd }

function flock(AFile, AOperation: Integer): Integer; cdecl; external libc name _PU + 'flock';

type
  // The service of systemd that encrypts with a key only root can read, and with
  // the TPM chip if there is one. In the scope of a user, the result can only be
  // decrypted by that user, on that computer.
  TMachineLock = record
  private
    // The value AResult of the answer, or '' when there is no such service or it refused
    class function Call(const AMethod, AParam, AValue, AResult: string): string; static;
  public
    class function Encrypt(const ASecret: TBytes): string; static;
    class function Decrypt(const ABlob: string): TBytes; static;
  end;

class function TMachineLock.Call(const AMethod, AParam, AValue, AResult: string): string;
const
  SERVICE: UTF8String = '/run/systemd/io.systemd.Credentials';
  NO_SIGNAL = $4000; // MSG_NOSIGNAL: an error, not the end of the program
  MAX_ANSWER = 1024 * 1024;
var
  LSocket, LCount, LSent: Integer;
  LAddress: sockaddr_un;
  LTimeout: timeval;
  LRequest, LParams: TJSONObject;
  LData, LAnswer: TBytes;
  LBuffer: array[0..4095] of Byte;
  LValue: TJSONValue;
begin
  Result := '';
  LSocket := socket(AF_UNIX, SOCK_STREAM, 0);
  if LSocket < 0 then
    Exit;
  try
    LTimeout := Default(timeval);
    LTimeout.tv_sec := 15; // a TPM chip can take a second or two
    setsockopt(LSocket, SOL_SOCKET, SO_RCVTIMEO, LTimeout, SizeOf(LTimeout));
    setsockopt(LSocket, SOL_SOCKET, SO_SNDTIMEO, LTimeout, SizeOf(LTimeout));
    LAddress := Default(sockaddr_un);
    LAddress.sun_family := AF_UNIX;
    Move(SERVICE[1], LAddress.sun_path, Length(SERVICE));
    if connect(LSocket, Psockaddr(@LAddress)^, SizeOf(LAddress)) <> 0 then
      Exit;

    // Varlink: a JSON object with a zero byte after it
    LRequest := TJSONObject.Create;
    try
      LRequest.AddPair('method', 'io.systemd.Credentials.' + AMethod);
      LParams := TJSONObject.Create;
      LRequest.AddPair('parameters', LParams);
      LParams.AddPair('name', 'DelphiApiKeyStore');
      LParams.AddPair(AParam, AValue);
      LParams.AddPair('scope', 'user');
      LData := TEncoding.UTF8.GetBytes(LRequest.ToJSON + #0);
    finally
      LRequest.Free;
    end;
    LSent := 0;
    while LSent < Length(LData) do
    begin
      LCount := send(LSocket, LData[LSent], Length(LData) - LSent, NO_SIGNAL);
      if LCount <= 0 then
        Exit;
      Inc(LSent, LCount);
    end;
    repeat
      LCount := recv(LSocket, LBuffer, SizeOf(LBuffer), 0);
      if (LCount <= 0) or (Length(LAnswer) > MAX_ANSWER) then
        Exit;
      SetLength(LAnswer, Length(LAnswer) + LCount);
      Move(LBuffer, LAnswer[Length(LAnswer) - LCount], LCount);
    until LAnswer[High(LAnswer)] = 0;
  finally
    __close(LSocket);
  end;
  SetLength(LAnswer, Length(LAnswer) - 1);
  LValue := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString(LAnswer));
  try
    if (LValue = nil) or (LValue.FindValue('error') <> nil) or
      not LValue.TryGetValue<string>('parameters.' + AResult, Result) then
      Result := '';
  finally
    LValue.Free;
  end;
end;

class function TMachineLock.Encrypt(const ASecret: TBytes): string;
begin
  Result := Call('Encrypt', 'data', Encode(ASecret), 'blob');
end;

class function TMachineLock.Decrypt(const ABlob: string): TBytes;
begin
  Result := Decode(Call('Decrypt', 'blob', ABlob, 'data'));
end;

{ libsecret }

type
  TSecretSchemaAttribute = record
    Name: PAnsiChar;
    AttrType: Integer; // 0: string
  end;

  TSecretSchema = record
    Name: PAnsiChar;
    Flags: Integer;
    Attributes: array[0..31] of TSecretSchemaAttribute;
    Reserved: Integer;
    Reserved1: array[1..7] of Pointer;
  end;

  // One secret in the keyring of the desktop
  TKeyring = record
  private
    class var FHandle: HMODULE;
    class var FSchema: TSecretSchema;
    class var g_hash_table_new: function(AHash, AEqual: Pointer): Pointer; cdecl;
    class var g_hash_table_insert: function(ATable, AKey, AValue: Pointer): Integer; cdecl;
    class var g_hash_table_unref: procedure(ATable: Pointer); cdecl;
    class var g_error_free: procedure(AError: Pointer); cdecl;
    class var g_str_hash: Pointer;
    class var g_str_equal: Pointer;
    class var secret_password_lookupv_sync: function(ASchema, AAttributes, ACancel: Pointer;
      var AError: Pointer): PAnsiChar; cdecl;
    class var secret_password_storev_sync: function(ASchema, AAttributes: Pointer;
      ACollection, ALabel, APassword: PAnsiChar; ACancel: Pointer; var AError: Pointer): Integer; cdecl;
    class var secret_password_free: procedure(APassword: PAnsiChar); cdecl;
    class function Load: Boolean; static;
    class function NewAttributes: Pointer; static;
  public
    // False when there is no keyring, or it may not be used. An AValue of ''
    // means that the secret is not in it.
    class function Read(out AValue: string): Boolean; static;
    class function Write(const AValue: string): Boolean; static;
  end;

class function TKeyring.Load: Boolean;
var
  LHandle, LGLib: HMODULE;
begin
  if FHandle <> 0 then
    Exit(True);
  LHandle := SafeLoadLibrary('libsecret-1.so.0');
  if LHandle = 0 then
    Exit(False);
  // libsecret brings GLib along, but GetProcAddress only finds what is in the
  // library itself
  LGLib := SafeLoadLibrary('libglib-2.0.so.0');
  @g_hash_table_new := GetProcAddress(LGLib, 'g_hash_table_new');
  @g_hash_table_insert := GetProcAddress(LGLib, 'g_hash_table_insert');
  @g_hash_table_unref := GetProcAddress(LGLib, 'g_hash_table_unref');
  @g_error_free := GetProcAddress(LGLib, 'g_error_free');
  g_str_hash := GetProcAddress(LGLib, 'g_str_hash');
  g_str_equal := GetProcAddress(LGLib, 'g_str_equal');
  @secret_password_lookupv_sync := GetProcAddress(LHandle, 'secret_password_lookupv_sync');
  @secret_password_storev_sync := GetProcAddress(LHandle, 'secret_password_storev_sync');
  @secret_password_free := GetProcAddress(LHandle, 'secret_password_free');
  Result := Assigned(g_hash_table_new) and Assigned(g_hash_table_insert) and Assigned(g_hash_table_unref) and
    Assigned(g_error_free) and Assigned(g_str_hash) and Assigned(g_str_equal) and
    Assigned(secret_password_lookupv_sync) and Assigned(secret_password_storev_sync) and
    Assigned(secret_password_free);
  if not Result then
  begin
    FreeLibrary(LHandle);
    if LGLib <> 0 then
      FreeLibrary(LGLib);
    Exit;
  end;
  FSchema := Default(TSecretSchema);
  FSchema.Name := 'org.delphi.ApiKeyStore';
  FSchema.Attributes[0].Name := 'use';
  FHandle := LHandle;
end;

class function TKeyring.NewAttributes: Pointer;
begin
  Result := g_hash_table_new(g_str_hash, g_str_equal);
  g_hash_table_insert(Result, PAnsiChar('use'), PAnsiChar('ApiKeys.json'));
end;

class function TKeyring.Read(out AValue: string): Boolean;
var
  LAttributes, LError: Pointer;
  LValue: PAnsiChar;
begin
  AValue := '';
  if not Load then
    Exit(False);
  LError := nil;
  LAttributes := NewAttributes;
  try
    LValue := secret_password_lookupv_sync(@FSchema, LAttributes, nil, LError);
  finally
    g_hash_table_unref(LAttributes);
  end;
  Result := LError = nil;
  if not Result then
    g_error_free(LError);
  if LValue <> nil then
  begin
    AValue := UTF8ToString(LValue);
    secret_password_free(LValue);
  end;
end;

class function TKeyring.Write(const AValue: string): Boolean;
var
  LAttributes, LError: Pointer;
begin
  if not Load then
    Exit(False);
  LError := nil;
  LAttributes := NewAttributes;
  try
    Result := secret_password_storev_sync(@FSchema, LAttributes, 'default', 'API keys of Delphi programs',
      PAnsiChar(UTF8String(AValue)), nil, LError) <> 0;
  finally
    g_hash_table_unref(LAttributes);
  end;
  if LError <> nil then
  begin
    g_error_free(LError);
    Result := False;
  end;
end;

{ TLinuxApiKeyStore }

class function TLinuxApiKeyStore.GetPassphrase: string;
begin
  Result := FPassphrase;
  if Result.IsEmpty then
    Result := GetEnvironmentVariable(PASSPHRASE_VARIABLE);
end;

function TLinuxApiKeyStore.StoreFileName: string;
begin
  Result := GetEnvironmentVariable('XDG_CONFIG_HOME');
  if Result.IsEmpty then
    Result := TPath.Combine(TPath.GetHomePath, '.config');
  Result := TPath.Combine(TPath.Combine(Result, 'DelphiApiKeyStore'), 'ApiKeys.json');
end;

procedure TLinuxApiKeyStore.EnsureFolder;
var
  LFolder: string;
begin
  LFolder := TPath.GetDirectoryName(StoreFileName);
  if not TDirectory.Exists(LFolder) then
  begin
    ForceDirectories(LFolder);
    chmod(PAnsiChar(UTF8String(LFolder)), ONLY_USER_FOLDER);
  end;
end;

// Against other threads, and other programs that use the same file
procedure TLinuxApiKeyStore.Lock;
const
  LOCK_EX = 2;
  CLOSE_ON_EXEC = $80000; // O_CLOEXEC: a program started by this one must not keep the lock
begin
  TMonitor.Enter(Self);
  Inc(FLockDepth);
  if FLockDepth > 1 then
    Exit;
  // Without the folder there is nothing to read, and the lock is not needed
  FLockFile := THandle(__open(PAnsiChar(UTF8String(StoreFileName + '.lock')),
    O_CREAT or O_RDWR or CLOSE_ON_EXEC, ONLY_USER_FILE));
  if Integer(FLockFile) >= 0 then
    flock(FLockFile, LOCK_EX);
end;

procedure TLinuxApiKeyStore.Unlock;
begin
  Dec(FLockDepth);
  if (FLockDepth = 0) and (Integer(FLockFile) >= 0) then
    __close(FLockFile); // unlocks it
  TMonitor.Exit(Self);
end;

procedure TLinuxApiKeyStore.WriteStore(const AText: string);
var
  LNewFile: string;
  LHandle: THandle;
  LBytes: TBytes;
begin
  EnsureFolder;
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

// The first key in the file that was encrypted in this way, or ''
function TLinuxApiKeyStore.FindEntry(const APrefix: string): string;
var
  LStore: TJSONObject;
  LPair: TJSONPair;
begin
  Result := '';
  LStore := OpenJSONStore(StoreFileName);
  try
    for LPair in LStore do
      if LPair.JsonValue.Value.StartsWith(APrefix) then
        Exit(LPair.JsonValue.Value);
  finally
    LStore.Free;
  end;
end;

// Empty when systemd cannot do it, or the file is from another computer or user.
// The secret in the file is never replaced: the keys need it.
function TLinuxApiKeyStore.MachineSecret(ACanCreate: Boolean): TBytes;
var
  LBlob: string;
begin
  if (FMachineSecret <> nil) or FMachineFailed then
    Exit(FMachineSecret);
  Result := nil;
  if not TOpenSSL.Load then
    Exit;
  LBlob := inherited LoadSetting(MACHINE_ENTRY);
  if LBlob.IsEmpty then
  begin
    if not ACanCreate then
      Exit;
    LBlob := TMachineLock.Encrypt(TOpenSSL.Random(KEY_SIZE));
    // Saved only when it can be decrypted
    if not LBlob.IsEmpty and (Length(TMachineLock.Decrypt(LBlob)) = KEY_SIZE) then
      inherited SaveSetting(MACHINE_ENTRY, LBlob)
    else
      LBlob := '';
  end;
  if not LBlob.IsEmpty then
    Result := TMachineLock.Decrypt(LBlob);
  if Length(Result) <> KEY_SIZE then
    Result := nil;
  FMachineSecret := Result;
  FMachineFailed := Result = nil;
end;

// Empty when there is no keyring to use. A new secret is only made when
// ACanCreate: it replaces the old one, and the keys that need that are lost.
function TLinuxApiKeyStore.KeyringSecret(ACanCreate: Boolean): TBytes;
var
  LValue: string;
begin
  if (FKeyringSecret <> nil) or FKeyringFailed then
    Exit(FKeyringSecret);
  FKeyringFailed := True; // do not ask the user again for every key
  if not TOpenSSL.Load or not TKeyring.Read(LValue) then
    Exit(nil);
  if LValue.IsEmpty then
  begin
    if not ACanCreate then
    begin
      FKeyringFailed := False;
      Exit(nil);
    end;
    // Read back: what counts is what the keyring has
    if not TKeyring.Write(Encode(TOpenSSL.Random(KEY_SIZE))) or not TKeyring.Read(LValue) then
      Exit(nil);
  end;
  Result := Decode(LValue);
  if Length(Result) <> KEY_SIZE then
    Exit(nil);
  FKeyringSecret := Result;
  FKeyringFailed := False;
end;

// Slow on purpose, so the last one is kept
function TLinuxApiKeyStore.PassphraseKey(const ASalt: TBytes): TBytes;
begin
  if Passphrase.IsEmpty then
    raise EApiKeyStoreException.CreateFmt('The API keys are encrypted with a passphrase. ' +
      'Set the environment variable %s to it.', [PASSPHRASE_VARIABLE]);
  if not TOpenSSL.Load then
    raise EApiKeyStoreException.Create('OpenSSL (libcrypto.so.3 or libcrypto.so.1.1) is needed ' +
      'for API keys with a passphrase, and was not found.');
  if (FDerivedKey = nil) or (FDerivedFrom <> Passphrase) or (Encode(FDerivedSalt) <> Encode(ASalt)) then
  begin
    FDerivedKey := TOpenSSL.Derive(Passphrase, ASalt);
    FDerivedSalt := ASalt;
    FDerivedFrom := Passphrase;
  end;
  Result := FDerivedKey;
end;

function TLinuxApiKeyStore.EncryptKey(const AKey: string): string;
var
  LSecret, LSalt: TBytes;
  LOther: string;
begin
  if not SharedBetweenComputers then
  begin
    LSecret := MachineSecret(True);
    if LSecret <> nil then
      Exit(BY_MACHINE + Encode(TOpenSSL.Encrypt(LSecret, TEncoding.UTF8.GetBytes(AKey))));
  end;
  LSecret := KeyringSecret(FindEntry(BY_KEYRING).IsEmpty);
  if LSecret <> nil then
    Exit(BY_KEYRING + Encode(TOpenSSL.Encrypt(LSecret, TEncoding.UTF8.GetBytes(AKey))));

  LOther := FindEntry(BY_PASSPHRASE);
  if not Passphrase.IsEmpty then
  begin
    if LOther.IsEmpty then
    begin
      if TOpenSSL.Load then // if not, PassphraseKey says so
        LSalt := TOpenSSL.Random(SALT_SIZE);
    end
    else
    begin
      DecryptKey(LOther); // raises when this is not the passphrase of the others
      LSalt := Copy(Decode(LOther.Substring(Length(BY_PASSPHRASE))), 0, SALT_SIZE);
    end;
    LSecret := PassphraseKey(LSalt);
    Exit(BY_PASSPHRASE + Encode(LSalt + TOpenSSL.Encrypt(LSecret, TEncoding.UTF8.GetBytes(AKey))));
  end;

  // Never a readable key next to encrypted ones: nobody would expect that
  if not LOther.IsEmpty then
    PassphraseKey(nil); // raises
  if not FindEntry(BY_MACHINE).IsEmpty then
    raise EApiKeyStoreException.CreateFmt(NOT_THIS_MACHINE, [StoreFileName]);
  if not FindEntry(BY_KEYRING).IsEmpty then
    raise EApiKeyStoreException.Create('The other API keys are encrypted with the keyring of the desktop, ' +
      'which cannot be used now, so nothing was saved.');
  Result := AKey;
end;

function TLinuxApiKeyStore.DecryptKey(const AStored: string): string;
var
  LData, LSecret, LText: TBytes;
begin
  if AStored.StartsWith(BY_MACHINE) then
  begin
    LSecret := MachineSecret(False);
    if (LSecret = nil) or
      not TOpenSSL.Decrypt(LSecret, Decode(AStored.Substring(Length(BY_MACHINE))), LText) then
      raise EApiKeyStoreException.CreateFmt(NOT_THIS_MACHINE, [StoreFileName]);
    Result := TEncoding.UTF8.GetString(LText);
  end
  else if AStored.StartsWith(BY_KEYRING) then
  begin
    LSecret := KeyringSecret(False);
    if LSecret = nil then
      raise EApiKeyStoreException.Create('The API keys are encrypted with the keyring of the desktop, ' +
        'which cannot be used now. Log in to the desktop and unlock it.');
    if not TOpenSSL.Decrypt(LSecret, Decode(AStored.Substring(Length(BY_KEYRING))), LText) then
      raise EApiKeyStoreException.Create('The secret in the keyring is not the one that the API key ' +
        'was encrypted with. Enter the key again.');
    Result := TEncoding.UTF8.GetString(LText);
  end
  else if AStored.StartsWith(BY_PASSPHRASE) then
  begin
    LData := Decode(AStored.Substring(Length(BY_PASSPHRASE)));
    LSecret := PassphraseKey(Copy(LData, 0, SALT_SIZE));
    if not TOpenSSL.Decrypt(LSecret, Copy(LData, SALT_SIZE, Length(LData)), LText) then
      raise EApiKeyStoreException.CreateFmt('The API keys were encrypted with another passphrase than the one in %s.',
        [PASSPHRASE_VARIABLE]);
    Result := TEncoding.UTF8.GetString(LText);
  end
  else
    Result := AStored;
end;

procedure TLinuxApiKeyStore.SaveApiKey(const Name, ApiKey: string);
begin
  EnsureFolder;
  Lock;
  try
    FMachineFailed := False;
    FKeyringFailed := False; // a save is a deliberate act: worth asking again
    inherited;
  finally
    Unlock;
  end;
end;

function TLinuxApiKeyStore.LoadApiKey(const Name: string): string;
begin
  Lock;
  try
    Result := inherited LoadApiKey(Name);
    // Saved when there was nothing to encrypt it with, and now there is
    if not Result.IsEmpty and (LoadSetting(Name) = Result) and EncryptsKeys then
      try
        inherited SaveApiKey(Name, Result);
      except
        // The key was read, and that is what was asked
      end;
  finally
    Unlock;
  end;
end;

procedure TLinuxApiKeyStore.SaveSetting(const Name, Value: string);
begin
  EnsureFolder;
  Lock;
  try
    inherited;
  finally
    Unlock;
  end;
end;

function TLinuxApiKeyStore.LoadSetting(const Name: string): string;
begin
  Lock;
  try
    Result := inherited LoadSetting(Name);
  finally
    Unlock;
  end;
end;

function TLinuxApiKeyStore.EncryptsKeys: Boolean;
begin
  EnsureFolder;
  Lock;
  try
    Result := (not SharedBetweenComputers and (MachineSecret(True) <> nil)) or
      (KeyringSecret(FindEntry(BY_KEYRING).IsEmpty) <> nil) or
      (not Passphrase.IsEmpty and TOpenSSL.Load);
  finally
    Unlock;
  end;
end;

{$ENDIF}

end.
