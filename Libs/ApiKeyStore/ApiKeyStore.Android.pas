unit ApiKeyStore.Android;

interface

{$IFDEF ANDROID}

uses
  Androidapi.JNIBridge,
  Androidapi.JNI.JavaTypes,
  Androidapi.JNI.Java.Security,
  ApiKeyStore;

// The Java classes that Delphi has no declarations for. They are here, not in
// the implementation, because Delphi looks some of them up by name when it runs.
type
  JSecretKey = interface;
  JKeyGenerator = interface;
  JCipher = interface;
  JGCMParameterSpec = interface;
  JKeyGenParameterSpec = interface;
  JKeyGenParameterSpec_Builder = interface;

  [JavaSignature('javax/crypto/SecretKey')]
  JSecretKey = interface(JKey)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C01}']
  end;

  JKeyGeneratorClass = interface(JObjectClass)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C02}']
    {class} function getInstance(algorithm: JString; provider: JString): JKeyGenerator; cdecl;
  end;
  [JavaSignature('javax/crypto/KeyGenerator')]
  JKeyGenerator = interface(JObject)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C03}']
    procedure init(params: JAlgorithmParameterSpec); cdecl;
    function generateKey: JSecretKey; cdecl;
  end;
  TJKeyGenerator = class(TJavaGenericImport<JKeyGeneratorClass, JKeyGenerator>) end;

  JCipherClass = interface(JObjectClass)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C04}']
    {class} function getInstance(transformation: JString): JCipher; cdecl;
  end;
  [JavaSignature('javax/crypto/Cipher')]
  JCipher = interface(JObject)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C05}']
    procedure init(opmode: Integer; key: JKey); cdecl; overload;
    procedure init(opmode: Integer; key: JKey; params: JAlgorithmParameterSpec); cdecl; overload;
    function getIV: TJavaArray<Byte>; cdecl;
    function doFinal(input: TJavaArray<Byte>): TJavaArray<Byte>; cdecl;
  end;
  TJCipher = class(TJavaGenericImport<JCipherClass, JCipher>) end;

  JGCMParameterSpecClass = interface(JObjectClass)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C06}']
    {class} function init(tLen: Integer; iv: TJavaArray<Byte>): JGCMParameterSpec; cdecl;
  end;
  [JavaSignature('javax/crypto/spec/GCMParameterSpec')]
  JGCMParameterSpec = interface(JObject)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C07}']
    function getIV: TJavaArray<Byte>; cdecl;
  end;
  TJGCMParameterSpec = class(TJavaGenericImport<JGCMParameterSpecClass, JGCMParameterSpec>) end;

  [JavaSignature('android/security/keystore/KeyGenParameterSpec')]
  JKeyGenParameterSpec = interface(JObject)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C08}']
  end;

  JKeyGenParameterSpec_BuilderClass = interface(JObjectClass)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C09}']
    {class} function init(keystoreAlias: JString; purposes: Integer): JKeyGenParameterSpec_Builder; cdecl;
  end;
  [JavaSignature('android/security/keystore/KeyGenParameterSpec$Builder')]
  JKeyGenParameterSpec_Builder = interface(JObject)
    ['{4B6D4C8B-2C39-4C2B-9B0E-0F5A4D1E7C0A}']
    function setBlockModes(blockModes: TJavaObjectArray<JString>): JKeyGenParameterSpec_Builder; cdecl;
    function setEncryptionPaddings(paddings: TJavaObjectArray<JString>): JKeyGenParameterSpec_Builder; cdecl;
    function build: JKeyGenParameterSpec; cdecl;
  end;
  TJKeyGenParameterSpec_Builder = class(TJavaGenericImport<JKeyGenParameterSpec_BuilderClass,
    JKeyGenParameterSpec_Builder>) end;

  // To pass a Java object as the interface that it implements
  TJAlgorithmParameterSpecEx = class(TJavaGenericImport<JAlgorithmParameterSpecClass, JAlgorithmParameterSpec>) end;

type
  // The keys are encrypted with a key that is in the Android Keystore and never
  // leaves it. It is lost when the app is removed or moved to another phone;
  // the API keys then read as empty and have to be entered again.
  TAndroidApiKeyStore = class(TJSONFileKeyStore)
  protected
    function StoreFileName: string; override;
    function EncryptKey(const AKey: string): string; override;
    function DecryptKey(const AStored: string): string; override;
  end;

{$ENDIF}

implementation

{$IFDEF ANDROID}

uses
  System.SysUtils,
  System.IOUtils,
  System.NetEncoding,
  Androidapi.Helpers;

const
  KEYSTORE = 'AndroidKeyStore';
  AES_KEY_ALIAS = 'ApiKeyStoreKey';
  AES_MODE = 'AES/GCM/NoPadding';
  PURPOSE_ENCRYPT = 1; // of android.security.keystore.KeyProperties
  PURPOSE_DECRYPT = 2;
  ENCRYPT_MODE = 1; // of javax.crypto.Cipher
  DECRYPT_MODE = 2;
  TAG_BITS = 128;
  IV_SEPARATOR = ':'; // separates IV and encrypted data

function AsSpec(const AObject: JObject): JAlgorithmParameterSpec;
begin
  Result := TJAlgorithmParameterSpecEx.Wrap(AObject);
end;

// The list of one that the varargs of Java take
function ListOf(const AText: string): TJavaObjectArray<JString>;
begin
  Result := TJavaObjectArray<JString>.Create(1);
  Result.Items[0] := StringToJString(AText);
end;

function SecretKey: JKey;
var
  LStore: JKeyStore;
  LBuilder: JKeyGenParameterSpec_Builder;
  LGenerator: JKeyGenerator;
  LModes, LPaddings: TJavaObjectArray<JString>;
begin
  LStore := TJKeyStore.JavaClass.getInstance(StringToJString(KEYSTORE));
  LStore.load(nil);
  if not LStore.containsAlias(StringToJString(AES_KEY_ALIAS)) then
  begin
    LModes := ListOf('GCM');
    LPaddings := ListOf('NoPadding');
    try
      LBuilder := TJKeyGenParameterSpec_Builder.JavaClass.init(StringToJString(AES_KEY_ALIAS),
        PURPOSE_ENCRYPT or PURPOSE_DECRYPT);
      LBuilder.setBlockModes(LModes);
      LBuilder.setEncryptionPaddings(LPaddings);
      LGenerator := TJKeyGenerator.JavaClass.getInstance(StringToJString('AES'), StringToJString(KEYSTORE));
      LGenerator.init(AsSpec(LBuilder.build));
      LGenerator.generateKey;
    finally
      LModes.Free;
      LPaddings.Free;
    end;
  end;
  Result := LStore.getKey(StringToJString(AES_KEY_ALIAS), nil);
end;

// Runs the cipher over AInput, and frees the Java arrays
function Finish(const ACipher: JCipher; const AInput: TBytes): TBytes;
var
  LInput, LOutput: TJavaArray<Byte>;
begin
  LOutput := nil;
  LInput := TBytesToTJavaArray(AInput);
  try
    LOutput := ACipher.doFinal(LInput);
    Result := TJavaArrayToTBytes(LOutput);
  finally
    LOutput.Free;
    LInput.Free;
  end;
end;

{ TAndroidApiKeyStore }

function TAndroidApiKeyStore.StoreFileName: string;
begin
  Result := TPath.Combine(TPath.GetDocumentsPath, 'ApiKeys.json');
end;

function TAndroidApiKeyStore.EncryptKey(const AKey: string): string;
var
  LCipher: JCipher;
  LIV: TJavaArray<Byte>;
begin
  LCipher := TJCipher.JavaClass.getInstance(StringToJString(AES_MODE));
  LCipher.init(ENCRYPT_MODE, SecretKey);
  LIV := LCipher.getIV;
  try
    Result := TNetEncoding.Base64String.EncodeBytesToString(TJavaArrayToTBytes(LIV)) + IV_SEPARATOR +
      TNetEncoding.Base64String.EncodeBytesToString(Finish(LCipher, TEncoding.UTF8.GetBytes(AKey)));
  finally
    LIV.Free;
  end;
end;

function TAndroidApiKeyStore.DecryptKey(const AStored: string): string;
var
  LCipher: JCipher;
  LIV: TJavaArray<Byte>;
  LSplit: Integer;
begin
  Result := '';
  LSplit := AStored.IndexOf(IV_SEPARATOR);
  if LSplit < 1 then
    Exit;
  try
    LIV := TBytesToTJavaArray(TNetEncoding.Base64String.DecodeStringToBytes(AStored.Substring(0, LSplit)));
    try
      LCipher := TJCipher.JavaClass.getInstance(StringToJString(AES_MODE));
      LCipher.init(DECRYPT_MODE, SecretKey, AsSpec(TJGCMParameterSpec.JavaClass.init(TAG_BITS, LIV)));
      Result := TEncoding.UTF8.GetString(Finish(LCipher,
        TNetEncoding.Base64String.DecodeStringToBytes(AStored.Substring(LSplit + 1))));
    finally
      LIV.Free;
    end;
  except
    on EJNIException do
      Result := ''; // encrypted on another phone, or before the app was removed
  end;
end;

{$ENDIF}

end.
