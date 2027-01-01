unit ApiKeyStore.OSX;

interface

{$IFDEF MACOS}

uses
  // For macOS and iOS
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.JSON,
  System.Generics.Collections,
  ApiKeyStore;

type
  // Exception raised on file errors
  EApiKeyStoreException = class(Exception);

  TApiKeyStoreOSX = class(TApiKeyStore)
  private
    function GetConfigFilePath: string;
    function LoadConfigFile: TJSONObject;
    procedure SaveConfigFile(const Config: TJSONObject);
    procedure SaveValue(const Name, Value: string);
    function LoadValue(const Name: string): string;
    // All API keys live in ONE keychain item, read once per process - see
    // the note above the implementation.
    procedure ReadKeys;
    procedure EnsureKeysLoaded;
    procedure WriteKeys;
    procedure ChangeKey(const Name, ApiKey: string; AOnlyWhenMissing: Boolean);
  public
    // API key methods
    procedure SaveApiKey(const Name, ApiKey: string); override;
    function LoadApiKey(const Name: string): string; override;
    // Settings methods
    procedure SaveSetting(const Name, Value: string); override;
    function LoadSetting(const Name: string): string; override;
  end;

{$ENDIF}

implementation


{$IFDEF MACOS}
uses
  DW.Keychain.Mac
  ;

// Keychain access on macOS is gated per ITEM: each generic-password item
// carries an ACL naming the application allowed to read it, matched by code
// signature. Storing one item per key therefore costs one authorisation
// prompt per key - with a dozen providers configured that is a dozen dialogs
// every run.
//
// So every key lives in a SINGLE item holding a JSON object, read once per
// process and cached in memory. That is one prompt instead of N, and none at
// all after the user answers "Always Allow" - provided the app keeps a STABLE
// code signature, since the ACL matches on it. An ad-hoc signature changes
// with every rebuild and will re-prompt each time.
//
// Keys written by the older one-item-per-name scheme are still readable: a
// miss in the blob falls back to the legacy item and folds it into the blob.
// Nothing is ever deleted, so an older build keeps working.
//
// Other programs use the same item. So a save never writes the cache: it reads
// the item again, changes the one key, and writes that.
const
  KEYCHAIN_ACCOUNT = 'apikeys';
  KEYCHAIN_SERVICE = 'AIapikeys';
  NO_ENTITLEMENT = -34018; // errSecMissingEntitlement: seen on iOS

resourcestring
  SNoEntitlement = 'The app is not allowed to use the keychain (-34018). ' +
    'Sign it with a provisioning profile or the application-identifier entitlement.';
  SUnreadable = 'The API keys in the keychain could not be read (status %d). ' +
    'Restart the program and allow access to "AIapikeys".';
  SDamaged = 'The item "AIapikeys" in the keychain is damaged, so the API keys could not be read.';
  SNotWritten = 'Could not write the key store to the keychain (status %d)';

var
  GKeys: TDictionary<string, string>;
  GKeysLoaded: Boolean = False;
  // Why the keys could not be read: access was denied, or the contents are not
  // JSON. Remembered, so that macOS does not ask again for every key.
  GReadError: string;

{ TApiKeyStoreOSX }

function KeychainError(const AMessage: string): string;
begin
  if TKeychain.LastStatus = NO_ENTITLEMENT then
    Result := SNoEntitlement
  else
    Result := Format(AMessage, [TKeychain.LastStatus]);
end;

// What is in the keychain now, in place of what was in memory. Raises when that
// cannot be read. No item at all is an empty store.
procedure TApiKeyStoreOSX.ReadKeys;
var
  LBlob: string;
  LJSON: TJSONValue;
  LPair: TJSONPair;
begin
  if GKeys = nil then
    GKeys := TDictionary<string, string>.Create;
  GKeys.Clear;
  GKeysLoaded := True; // even on failure: do not re-prompt every call
  GReadError := '';
  if not TKeychain.GetGenericPassword(KEYCHAIN_ACCOUNT, LBlob, KEYCHAIN_SERVICE) then
  begin
    if TKeychain.LastStatus <> errSecItemNotFound then
      GReadError := KeychainError(SUnreadable);
  end
  else
  begin
    LJSON := TJSONObject.ParseJSONValue(LBlob);
    try
      if LJSON is TJSONObject then
      begin
        for LPair in TJSONObject(LJSON) do
          GKeys.AddOrSetValue(LPair.JsonString.Value, LPair.JsonValue.Value);
      end
      else
        GReadError := SDamaged;
    finally
      LJSON.Free;
    end;
  end;
  if not GReadError.IsEmpty then
    raise EApiKeyStoreException.Create(GReadError);
end;

procedure TApiKeyStoreOSX.EnsureKeysLoaded;
begin
  if not GKeysLoaded then
    ReadKeys
  else if not GReadError.IsEmpty then
    raise EApiKeyStoreException.Create(GReadError);
end;

procedure TApiKeyStoreOSX.WriteKeys;
var
  LObj: TJSONObject;
  LEntry: TPair<string, string>;
begin
  LObj := TJSONObject.Create;
  try
    for LEntry in GKeys do
      LObj.AddPair(LEntry.Key, LEntry.Value);
    if not TKeychain.SetGenericPassword(KEYCHAIN_ACCOUNT, LObj.ToJSON, KEYCHAIN_SERVICE) then
      raise EApiKeyStoreException.Create(KeychainError(SNotWritten));
  finally
    LObj.Free;
  end;
end;

// Changes this one key in what the keychain has now, whatever other programs
// have saved since it was read.
procedure TApiKeyStoreOSX.ChangeKey(const Name, ApiKey: string; AOnlyWhenMissing: Boolean);
begin
  ReadKeys;
  if AOnlyWhenMissing and GKeys.ContainsKey(Name) then
    Exit;
  GKeys.AddOrSetValue(Name, ApiKey);
  try
    WriteKeys;
  except
    // Not saved, so it must not look saved either: read the item again next time
    GKeys.Clear;
    GKeysLoaded := False;
    raise;
  end;
end;

function TApiKeyStoreOSX.GetConfigFilePath: string;
var
  DocumentsPath: string;
begin
  DocumentsPath := TPath.GetDocumentsPath;
  Result := TPath.Combine(DocumentsPath, 'app_config.json');
end;

function TApiKeyStoreOSX.LoadConfigFile: TJSONObject;
begin
  Result := OpenJSONStore(GetConfigFilePath);
end;

procedure TApiKeyStoreOSX.SaveConfigFile(const Config: TJSONObject);
var
  ConfigPath: string;
  JSONText: string;
  DocumentsPath: string;
begin
  ConfigPath := GetConfigFilePath;
  DocumentsPath := TPath.GetDirectoryName(ConfigPath);

  // Ensure documents directory exists
  if not TDirectory.Exists(DocumentsPath) then
    TDirectory.CreateDirectory(DocumentsPath);

  try
    JSONText := Config.Format;
    TFile.WriteAllText(ConfigPath, JSONText, TEncoding.UTF8);
  except
    on E: Exception do
      raise EApiKeyStoreException.CreateFmt('Failed to save config file: %s', [E.Message]);
  end;
end;

procedure TApiKeyStoreOSX.SaveValue(const Name, Value: string);
var
  Config: TJSONObject;
begin
  if Name = '' then
    raise EApiKeyStoreException.Create('Name cannot be empty');

  Config := LoadConfigFile;
  try
    Config.RemovePair(Name).Free; // Remove existing value if present
    Config.AddPair(Name, Value);
    SaveConfigFile(Config);
  finally
    Config.Free;
  end;
end;

function TApiKeyStoreOSX.LoadValue(const Name: string): string;
var
  Config: TJSONObject;
  JSONValue: TJSONValue;
begin
  Result := '';

  if Name = '' then
    Exit;

  Config := LoadConfigFile;
  try
    JSONValue := Config.GetValue(Name);
    if Assigned(JSONValue) then
      Result := JSONValue.Value;
  finally
    Config.Free;
  end;
end;

procedure TApiKeyStoreOSX.SaveApiKey(const Name, ApiKey: string);
begin
  TMonitor.Enter(Self);
  try
    try
      ChangeKey(Name, ApiKey, False);
    except
      on E: Exception do
        raise EApiKeyStoreException.CreateFmt('Failed to save API key "%s": %s', [Name, E.Message]);
    end;
  finally
    TMonitor.Exit(Self);
  end;
end;

// '' when there is no such key. Raises when the keychain could not be read.
function TApiKeyStoreOSX.LoadApiKey(const Name: string): string;
begin
  TMonitor.Enter(Self);
  try
    EnsureKeysLoaded;
    if GKeys.TryGetValue(Name, Result) then
      Exit;
    // Not in the blob: fall back to an item written by the older
    // one-key-per-item scheme and fold it in, so it is only ever read once.
    if not TKeychain.GetGenericPassword('apikey_' + Name, Result, 'AIapikey_' + Name) then
    begin
      if TKeychain.LastStatus <> errSecItemNotFound then
        raise EApiKeyStoreException.Create(KeychainError(SUnreadable.Replace('AIapikeys', 'AIapikey_' + Name)));
      Exit('');
    end;
    try
      ChangeKey(Name, Result, True);
      // Another program may have saved a newer one since
      Result := GKeys[Name];
    except
      // Migration is best-effort; the value was still read successfully
    end;
  finally
    TMonitor.Exit(Self);
  end;
end;

procedure TApiKeyStoreOSX.SaveSetting(const Name, Value: string);
begin
  try
    SaveValue('setting_' + Name, Value);
  except
    on E: Exception do
      raise EApiKeyStoreException.CreateFmt('Failed to save setting "%s": %s', [Name, E.Message]);
  end;
end;

function TApiKeyStoreOSX.LoadSetting(const Name: string): string;
begin
  try
    Result := LoadValue('setting_' + Name);
  except
    on E: Exception do
    begin
      // Return empty string on error instead of raising
      Result := '';
    end;
  end;
end;

initialization

finalization
  FreeAndNil(GKeys);
{$ENDIF}

end.
