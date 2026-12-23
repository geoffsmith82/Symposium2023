unit ApiKeyStore.OSX;

interface

{$IFDEF MACOS}

uses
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
    procedure EnsureKeysLoaded;
    procedure FlushKeys;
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
const
  KEYCHAIN_ACCOUNT = 'apikeys';
  KEYCHAIN_SERVICE = 'AIapikeys';

var
  GKeys: TDictionary<string, string>;
  GKeysLoaded: Boolean = False;
  // The item exists but its contents could not be read: access was denied, or
  // the contents are not JSON. GKeys is then incomplete, and writing it back
  // would replace every stored key with whatever is in memory.
  GStoreUnreadable: Boolean = False;

{ TApiKeyStoreOSX }

procedure TApiKeyStoreOSX.EnsureKeysLoaded;
var
  LBlob: string;
  LJSON: TJSONValue;
  LPair: TJSONPair;
begin
  if GKeysLoaded then
    Exit;
  if GKeys = nil then
    GKeys := TDictionary<string, string>.Create;
  GKeysLoaded := True; // even on failure: do not re-prompt every call
  if not TKeychain.GetGenericPassword(KEYCHAIN_ACCOUNT, LBlob, KEYCHAIN_SERVICE) then
  begin
    GStoreUnreadable := TKeychain.HasGenericPassword(KEYCHAIN_ACCOUNT, KEYCHAIN_SERVICE);
    Exit;
  end;
  LJSON := TJSONObject.ParseJSONValue(LBlob);
  if not (LJSON is TJSONObject) then
  begin
    LJSON.Free;
    GStoreUnreadable := True;
    Exit;
  end;
  GStoreUnreadable := False;
  try
    for LPair in TJSONObject(LJSON) do
      GKeys.AddOrSetValue(LPair.JsonString.Value, LPair.JsonValue.Value);
  finally
    LJSON.Free;
  end;
end;

procedure TApiKeyStoreOSX.FlushKeys;
var
  LObj: TJSONObject;
  LEntry: TPair<string, string>;
begin
  if GStoreUnreadable then
    raise EApiKeyStoreException.Create('The existing keychain item could not be ' +
      'read, so nothing was saved. Allow access to it and try again.');
  LObj := TJSONObject.Create;
  try
    for LEntry in GKeys do
      LObj.AddPair(LEntry.Key, LEntry.Value);
    if not TKeychain.SetGenericPassword(KEYCHAIN_ACCOUNT, LObj.ToJSON, KEYCHAIN_SERVICE) then
      raise EApiKeyStoreException.Create('Could not write the key store to the keychain');
  finally
    LObj.Free;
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
var
  ConfigPath: string;
  JSONText: string;
begin
  ConfigPath := GetConfigFilePath;

  if TFile.Exists(ConfigPath) then
  begin
    try
      JSONText := TFile.ReadAllText(ConfigPath, TEncoding.UTF8);
      Result := TJSONObject.ParseJSONValue(JSONText) as TJSONObject;
      if Result = nil then
      begin
        // Invalid JSON, create new empty object
        Result := TJSONObject.Create;
      end;
    except
      on E: Exception do
      begin
        // If we can't parse the file, create a new empty object
        Result := TJSONObject.Create;
      end;
    end;
  end
  else
  begin
    // File doesn't exist, create new empty object
    Result := TJSONObject.Create;
  end;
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
    Config.RemovePair(Name); // Remove existing value if present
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
  try
    // A save is a deliberate act, so it is worth asking for access again.
    if GStoreUnreadable then
      GKeysLoaded := False;
    EnsureKeysLoaded;
    GKeys.AddOrSetValue(Name, ApiKey);
    FlushKeys;
  except
    on E: Exception do
      raise EApiKeyStoreException.CreateFmt('Failed to save API key "%s": %s', [Name, E.Message]);
  end;
end;

function TApiKeyStoreOSX.LoadApiKey(const Name: string): string;
begin
  Result := '';
  try
    EnsureKeysLoaded;
    if GKeys.TryGetValue(Name, Result) then
      Exit;
    // Not in the blob: fall back to an item written by the older
    // one-key-per-item scheme and fold it in, so it is only ever read once.
    if TKeychain.GetGenericPassword('apikey_' + Name, Result, 'AIapikey_' + Name) then
    begin
      GKeys.AddOrSetValue(Name, Result);
      try
        FlushKeys;
      except
        // Migration is best-effort; the value was still read successfully
      end;
    end
    else
      Result := '';
  except
    on E: Exception do
      // Return empty string on error instead of raising
      Result := '';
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
