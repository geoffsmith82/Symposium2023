unit MCP.Server.Crypto;

// What signing in to our MCP servers needs of cryptography. The system does all
// of it: CNG on Windows, Security and CommonCrypto on macOS, OpenSSL on Linux.
// The last is loaded when it is needed, so a program starts without it.

interface

uses
  System.SysUtils;

type
  EMCPCryptoError = class(Exception);

// That nobody can guess
function RandomBytes(ACount: Integer): TBytes;

// PBKDF2 with HMAC-SHA256, 32 bytes. Slow on purpose.
function PasswordHash(const APassword: string; const ASalt: TBytes; ARounds: Integer): TBytes;

// Takes as long for bytes that are almost the same as for any others
function SameBytes(const AOne, ATwo: TBytes): Boolean;

// Signatures of a token (RFC 7518). The numbers are big-endian, as in a JSON Web
// Key. Any that is not valid gives False.
function VerifyRS256(const AModulus, AExponent, AData, ASignature: TBytes): Boolean;
function VerifyES256(const AX, AY, AData, ASignature: TBytes): Boolean;

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  {$IF Defined(OSX)}
  Macapi.CoreFoundation,
  {$ENDIF}
  System.Classes,
  System.Hash;

const
  HASH_SIZE = 32;
  P256_SIZE = 32;
  MIN_RSA_BYTES = 256; // 2048 bits
  MAX_RSA_BYTES = 1024;

function SameBytes(const AOne, ATwo: TBytes): Boolean;
var
  I, LDifference: Integer;
begin
  if Length(AOne) <> Length(ATwo) then
    Exit(False);
  LDifference := 0;
  for I := 0 to High(AOne) do
    LDifference := LDifference or (AOne[I] xor ATwo[I]);
  Result := LDifference = 0;
end;

// Without zeros in front
function Trimmed(const ANumber: TBytes): TBytes;
var
  I: Integer;
begin
  I := 0;
  while (I < High(ANumber)) and (ANumber[I] = 0) do
    Inc(I);
  Result := Copy(ANumber, I, Length(ANumber) - I);
end;

{$IFNDEF MSWINDOWS}
{ DER, in which the others want keys and signatures }

function Der(ATag: Byte; const AContent: TBytes): TBytes;
var
  LLength: Integer;
begin
  LLength := Length(AContent);
  if LLength < 128 then
    Result := [ATag, Byte(LLength)]
  else if LLength < 256 then
    Result := [ATag, $81, Byte(LLength)]
  else
    Result := [ATag, $82, Byte(LLength shr 8), Byte(LLength)];
  Result := Result + AContent;
end;

function DerNumber(const ANumber: TBytes): TBytes;
var
  LNumber: TBytes;
begin
  LNumber := Trimmed(ANumber);
  if LNumber[0] >= $80 then // or it would be negative
    LNumber := [0] + LNumber;
  Result := Der($02, LNumber);
end;

function DerSignature(const ASignature: TBytes): TBytes;
begin
  Result := Der($30, DerNumber(Copy(ASignature, 0, P256_SIZE)) + DerNumber(Copy(ASignature, P256_SIZE, P256_SIZE)));
end;

function RandomBytes(ACount: Integer): TBytes;
var
  LFile: TFileStream;
begin
  SetLength(Result, ACount);
  LFile := TFileStream.Create('/dev/urandom', fmOpenRead or fmShareDenyNone);
  try
    LFile.ReadBuffer(Result, ACount);
  finally
    LFile.Free;
  end;
end;

// The address of a function or constant
function Find(ALibrary: HMODULE; const AName: string): Pointer;
begin
  Result := GetProcAddress(ALibrary, PChar(AName));
  if Result = nil then
    raise EMCPCryptoError.CreateFmt('The system has no %s', [AName]);
end;
{$ENDIF}

{$IF Defined(MSWINDOWS)}

const
  BCRYPT = 'bcrypt.dll';
  BCRYPT_ALG_HANDLE_HMAC_FLAG = 8;
  BCRYPT_USE_SYSTEM_PREFERRED_RNG = 2;
  BCRYPT_PAD_PKCS1 = 2;
  RSA_MAGIC = $31415352;
  P256_MAGIC = $31534345;

type
  TPadding = record
    Algorithm: PWideChar;
  end;

function BCryptGenRandom(AAlgorithm: THandle; ABuffer: PByte; ACount, AFlags: ULONG): Integer; stdcall; external BCRYPT;
function BCryptOpenAlgorithmProvider(out AAlgorithm: THandle; AName, AImplementation: PWideChar; AFlags: ULONG): Integer; stdcall; external BCRYPT;
function BCryptCloseAlgorithmProvider(AAlgorithm: THandle; AFlags: ULONG): Integer; stdcall; external BCRYPT;
function BCryptDeriveKeyPBKDF2(AAlgorithm: THandle; APassword: PByte; APasswordSize: ULONG; ASalt: PByte; ASaltSize: ULONG;
  ARounds: UInt64; AKey: PByte; AKeySize, AFlags: ULONG): Integer; stdcall; external BCRYPT;
function BCryptImportKeyPair(AAlgorithm, AImportKey: THandle; AType: PWideChar; out AKey: THandle; AInput: PByte;
  AInputSize, AFlags: ULONG): Integer; stdcall; external BCRYPT;
function BCryptDestroyKey(AKey: THandle): Integer; stdcall; external BCRYPT;
function BCryptVerifySignature(AKey: THandle; APadding: Pointer; AHash: PByte; AHashSize: ULONG; ASignature: PByte;
  ASignatureSize, AFlags: ULONG): Integer; stdcall; external BCRYPT;

procedure Check(AStatus: Integer);
begin
  if AStatus <> 0 then
    raise EMCPCryptoError.CreateFmt('The cryptography of Windows failed (%.8x)', [AStatus]);
end;

function RandomBytes(ACount: Integer): TBytes;
begin
  SetLength(Result, ACount);
  Check(BCryptGenRandom(0, PByte(Result), ACount, BCRYPT_USE_SYSTEM_PREFERRED_RNG));
end;

function DoPasswordHash(const APassword, ASalt: TBytes; ARounds: Integer): TBytes;
var
  LAlgorithm: THandle;
begin
  SetLength(Result, HASH_SIZE);
  Check(BCryptOpenAlgorithmProvider(LAlgorithm, 'SHA256', nil, BCRYPT_ALG_HANDLE_HMAC_FLAG));
  try
    Check(BCryptDeriveKeyPBKDF2(LAlgorithm, PByte(APassword), Length(APassword), PByte(ASalt), Length(ASalt), ARounds,
      PByte(Result), HASH_SIZE, 0));
  finally
    BCryptCloseAlgorithmProvider(LAlgorithm, 0);
  end;
end;

function Bytes(const AValues: array of Cardinal): TBytes;
begin
  SetLength(Result, Length(AValues) * SizeOf(Cardinal));
  Move(AValues[0], Result[0], Length(Result));
end;

function Verify(const AAlgorithm, AType: string; const AKey, AData, ASignature: TBytes; APadding: Pointer; AFlags: ULONG): Boolean;
var
  LAlgorithm, LKey: THandle;
  LHash: TBytes;
  LSha: THashSHA2;
begin
  LSha := THashSHA2.Create;
  LSha.Update(AData);
  LHash := LSha.HashAsBytes;
  Check(BCryptOpenAlgorithmProvider(LAlgorithm, PWideChar(AAlgorithm), nil, 0));
  try
    if BCryptImportKeyPair(LAlgorithm, 0, PWideChar(AType), LKey, PByte(AKey), Length(AKey), 0) <> 0 then
      Exit(False);
    try
      Result := BCryptVerifySignature(LKey, APadding, PByte(LHash), Length(LHash), PByte(ASignature),
        Length(ASignature), AFlags) = 0;
    finally
      BCryptDestroyKey(LKey);
    end;
  finally
    BCryptCloseAlgorithmProvider(LAlgorithm, 0);
  end;
end;

function DoVerifyRSA(const AModulus, AExponent, AData, ASignature: TBytes): Boolean;
var
  LPadding: TPadding;
begin
  LPadding.Algorithm := 'SHA256';
  Result := Verify('RSA', 'RSAPUBLICBLOB', Bytes([RSA_MAGIC, Cardinal(Length(AModulus)) * 8, Cardinal(Length(AExponent)),
    Cardinal(Length(AModulus)), 0, 0]) + AExponent + AModulus, AData, ASignature, @LPadding, BCRYPT_PAD_PKCS1);
end;

function DoVerifyP256(const AX, AY, AData, ASignature: TBytes): Boolean;
begin
  Result := Verify('ECDSA_P256', 'ECCPUBLICBLOB', Bytes([P256_MAGIC, P256_SIZE]) + AX + AY, AData, ASignature, nil, 0);
end;

{$ELSEIF Defined(OSX)}

var
  Security, CommonCrypto, CoreFoundation: HMODULE;

procedure Load;
begin
  if CommonCrypto = 0 then
    CommonCrypto := LoadLibrary('/usr/lib/libSystem.dylib');
  if Security = 0 then
    Security := LoadLibrary('/System/Library/Frameworks/Security.framework/Security');
  if CoreFoundation = 0 then
    CoreFoundation := LoadLibrary('/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation');
  if (CommonCrypto = 0) or (Security = 0) or (CoreFoundation = 0) then
    raise EMCPCryptoError.Create('The cryptography of macOS could not be loaded');
end;

function DoPasswordHash(const APassword, ASalt: TBytes; ARounds: Integer): TBytes;
const
  PBKDF2 = 2;
  HMAC_SHA256 = 3;
var
  CCKeyDerivationPBKDF: function(AAlgorithm: Cardinal; APassword: PByte; APasswordSize: NativeUInt; ASalt: PByte;
    ASaltSize: NativeUInt; AHash, ARounds: Cardinal; AKey: PByte; AKeySize: NativeUInt): Integer; cdecl;
begin
  Load;
  @CCKeyDerivationPBKDF := Find(CommonCrypto, 'CCKeyDerivationPBKDF');
  SetLength(Result, HASH_SIZE);
  if CCKeyDerivationPBKDF(PBKDF2, PByte(APassword), Length(APassword), PByte(ASalt), Length(ASalt), HMAC_SHA256, ARounds,
    PByte(Result), HASH_SIZE) <> 0 then
    raise EMCPCryptoError.Create('The password could not be hashed');
end;

function SecurityConstant(const AName: string): Pointer;
begin
  Result := PPointer(Find(Security, AName))^;
end;

function Verify(const AType, AAlgorithm: string; const AKey, AData, ASignature: TBytes): Boolean;
var
  SecKeyCreateWithData: function(AData: CFDataRef; AAttributes: CFDictionaryRef; AError: Pointer): Pointer; cdecl;
  SecKeyVerifySignature: function(AKey, AAlgorithm: Pointer; AData, ASignature: CFDataRef; AError: Pointer): Boolean; cdecl;
  LAttributes: CFMutableDictionaryRef;
  LKeyData, LData, LSignature: CFDataRef;
  LKey: Pointer;
begin
  Load;
  @SecKeyCreateWithData := Find(Security, 'SecKeyCreateWithData');
  @SecKeyVerifySignature := Find(Security, 'SecKeyVerifySignature');
  LAttributes := CFDictionaryCreateMutable(nil, 0, Find(CoreFoundation, 'kCFTypeDictionaryKeyCallBacks'),
    Find(CoreFoundation, 'kCFTypeDictionaryValueCallBacks'));
  LKeyData := CFDataCreate(nil, PByte(AKey), Length(AKey));
  LData := CFDataCreate(nil, PByte(AData), Length(AData));
  LSignature := CFDataCreate(nil, PByte(ASignature), Length(ASignature));
  try
    CFDictionarySetValue(LAttributes, SecurityConstant('kSecAttrKeyType'), SecurityConstant(AType));
    CFDictionarySetValue(LAttributes, SecurityConstant('kSecAttrKeyClass'), SecurityConstant('kSecAttrKeyClassPublic'));
    LKey := SecKeyCreateWithData(LKeyData, CFDictionaryRef(LAttributes), nil);
    if LKey = nil then
      Exit(False);
    try
      Result := SecKeyVerifySignature(LKey, SecurityConstant(AAlgorithm), LData, LSignature, nil);
    finally
      CFRelease(LKey);
    end;
  finally
    CFRelease(LSignature);
    CFRelease(LData);
    CFRelease(LKeyData);
    CFRelease(LAttributes);
  end;
end;

function DoVerifyRSA(const AModulus, AExponent, AData, ASignature: TBytes): Boolean;
begin
  Result := Verify('kSecAttrKeyTypeRSA', 'kSecKeyAlgorithmRSASignatureMessagePKCS1v15SHA256',
    Der($30, DerNumber(AModulus) + DerNumber(AExponent)), AData, ASignature);
end;

function DoVerifyP256(const AX, AY, AData, ASignature: TBytes): Boolean;
var
  LPoint: TBytes;
begin
  LPoint := [4];
  Result := Verify('kSecAttrKeyTypeECSECPrimeRandom', 'kSecKeyAlgorithmECDSASignatureMessageX962SHA256',
    LPoint + AX + AY, AData, DerSignature(ASignature));
end;

{$ELSEIF Defined(LINUX)}

var
  OpenSSL: HMODULE;

procedure Load;
begin
  if OpenSSL = 0 then
    OpenSSL := SafeLoadLibrary('libcrypto.so.3');
  if OpenSSL = 0 then
    OpenSSL := SafeLoadLibrary('libcrypto.so.1.1');
  if OpenSSL = 0 then
    raise EMCPCryptoError.Create('Signing in needs OpenSSL (libcrypto.so.3), which this computer does not have');
end;

function Sha256: Pointer;
var
  EVP_sha256: function: Pointer; cdecl;
begin
  @EVP_sha256 := Find(OpenSSL, 'EVP_sha256');
  Result := EVP_sha256();
end;

function DoPasswordHash(const APassword, ASalt: TBytes; ARounds: Integer): TBytes;
var
  PKCS5_PBKDF2_HMAC: function(APass: PByte; APassLen: Integer; ASalt: PByte; ASaltLen, AIter: Integer; ADigest: Pointer;
    AKeyLen: Integer; AKey: PByte): Integer; cdecl;
begin
  Load;
  @PKCS5_PBKDF2_HMAC := Find(OpenSSL, 'PKCS5_PBKDF2_HMAC');
  SetLength(Result, HASH_SIZE);
  if PKCS5_PBKDF2_HMAC(PByte(APassword), Length(APassword), PByte(ASalt), Length(ASalt), ARounds, Sha256, HASH_SIZE,
    PByte(Result)) <> 1 then
    raise EMCPCryptoError.Create('The password could not be hashed');
end;

// AKey is a SubjectPublicKeyInfo
function Verify(const AKey, AData, ASignature: TBytes): Boolean;
var
  d2i_PUBKEY: function(AResult: Pointer; var AInput: PByte; ALength: NativeInt): Pointer; cdecl;
  EVP_PKEY_free: procedure(AKey: Pointer); cdecl;
  EVP_MD_CTX_new: function: Pointer; cdecl;
  EVP_MD_CTX_free: procedure(AContext: Pointer); cdecl;
  EVP_DigestVerifyInit: function(AContext, AKeyContext, ADigest, AEngine, AKey: Pointer): Integer; cdecl;
  EVP_DigestVerify: function(AContext: Pointer; ASignature: PByte; ASignatureSize: NativeUInt; AData: PByte;
    ADataSize: NativeUInt): Integer; cdecl;
  ERR_clear_error: procedure; cdecl;
  LKey, LContext: Pointer;
  LInput: PByte;
begin
  Load;
  @d2i_PUBKEY := Find(OpenSSL, 'd2i_PUBKEY');
  @EVP_PKEY_free := Find(OpenSSL, 'EVP_PKEY_free');
  @EVP_MD_CTX_new := Find(OpenSSL, 'EVP_MD_CTX_new');
  @EVP_MD_CTX_free := Find(OpenSSL, 'EVP_MD_CTX_free');
  @EVP_DigestVerifyInit := Find(OpenSSL, 'EVP_DigestVerifyInit');
  @EVP_DigestVerify := Find(OpenSSL, 'EVP_DigestVerify');
  @ERR_clear_error := Find(OpenSSL, 'ERR_clear_error');
  Result := False;
  LInput := PByte(AKey);
  LKey := d2i_PUBKEY(nil, LInput, Length(AKey));
  if LKey <> nil then
  try
    LContext := EVP_MD_CTX_new();
    try
      Result := (EVP_DigestVerifyInit(LContext, nil, Sha256, nil, LKey) = 1) and
        (EVP_DigestVerify(LContext, PByte(ASignature), Length(ASignature), PByte(AData), Length(AData)) = 1);
    finally
      EVP_MD_CTX_free(LContext);
    end;
  finally
    EVP_PKEY_free(LKey);
  end;
  ERR_clear_error(); // or others in this thread take it for theirs
end;

function DoVerifyRSA(const AModulus, AExponent, AData, ASignature: TBytes): Boolean;
const
  RSA_ID: array[0..14] of Byte = ($30, $0D, $06, $09, $2A, $86, $48, $86, $F7, $0D, $01, $01, $01, $05, $00);
var
  LId, LZero: TBytes;
begin
  SetLength(LId, Length(RSA_ID));
  Move(RSA_ID, LId[0], Length(RSA_ID));
  LZero := [0];
  Result := Verify(Der($30, LId + Der($03, LZero + Der($30, DerNumber(AModulus) + DerNumber(AExponent)))), AData, ASignature);
end;

function DoVerifyP256(const AX, AY, AData, ASignature: TBytes): Boolean;
const
  P256_ID: array[0..20] of Byte = ($30, $13, $06, $07, $2A, $86, $48, $CE, $3D, $02, $01, $06, $08, $2A, $86, $48, $CE,
    $3D, $03, $01, $07);
var
  LId, LPoint: TBytes;
begin
  SetLength(LId, Length(P256_ID));
  Move(P256_ID, LId[0], Length(P256_ID));
  LPoint := [0, 4];
  Result := Verify(Der($30, LId + Der($03, LPoint + AX + AY)), AData, DerSignature(ASignature));
end;

{$ELSE}

function DoPasswordHash(const APassword, ASalt: TBytes; ARounds: Integer): TBytes;
begin
  raise EMCPCryptoError.Create('Signing in to an MCP server of our own works on Windows, macOS and Linux');
end;

function DoVerifyRSA(const AModulus, AExponent, AData, ASignature: TBytes): Boolean;
begin
  Result := False;
end;

function DoVerifyP256(const AX, AY, AData, ASignature: TBytes): Boolean;
begin
  Result := False;
end;

{$ENDIF}

function PasswordHash(const APassword: string; const ASalt: TBytes; ARounds: Integer): TBytes;
begin
  if (APassword = '') or (ASalt = nil) or (ARounds < 1) then
    raise EMCPCryptoError.Create('There is no password');
  Result := DoPasswordHash(TEncoding.UTF8.GetBytes(APassword), ASalt, ARounds);
end;

function VerifyRS256(const AModulus, AExponent, AData, ASignature: TBytes): Boolean;
var
  LModulus, LExponent: TBytes;
begin
  if (AModulus = nil) or (AExponent = nil) or (AData = nil) then
    Exit(False);
  LModulus := Trimmed(AModulus);
  LExponent := Trimmed(AExponent);
  if (Length(LModulus) < MIN_RSA_BYTES) or (Length(LModulus) > MAX_RSA_BYTES) or (Length(LExponent) > 8) or
    (Length(ASignature) <> Length(LModulus)) then
    Exit(False);
  Result := DoVerifyRSA(LModulus, LExponent, AData, ASignature);
end;

function VerifyES256(const AX, AY, AData, ASignature: TBytes): Boolean;
begin
  Result := (Length(AX) = P256_SIZE) and (Length(AY) = P256_SIZE) and (AData <> nil) and
    (Length(ASignature) = 2 * P256_SIZE) and DoVerifyP256(AX, AY, AData, ASignature);
end;

end.
