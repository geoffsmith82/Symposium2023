unit ApiKeyStore;

interface

uses
  System.SysUtils, System.Classes, System.JSON;

type
  TApiKeyStore = class
  private
    class var FInstance: TApiKeyStore;
  protected
    constructor Create; virtual;
    destructor Destroy; override;
    class destructor Destroy;
  public


    // Saves an API key with a specified name
    procedure SaveApiKey(const Name, ApiKey: string); virtual; abstract;

    // Loads an API key by name
    function LoadApiKey(const Name: string): string; virtual; abstract;

    // Saves an Setting with a specified name
    procedure SaveSetting(const Name, Value: string); virtual; abstract;

    // Loads an Setting by name
    function LoadSetting(const Name: string): string; virtual; abstract;

    // False when keys are saved as readable text. Only on Linux, when there is
    // neither a keyring nor a passphrase: see ApiKeyStore.Linux
    function EncryptsKeys: Boolean; virtual;

    // Singleton instance access
    class function GetInstance: TApiKeyStore;
  end;

  // Keys and settings together in one JSON file, for the platforms that have
  // no better place. The descendant says where it is and how to encrypt keys.
  TJSONFileKeyStore = class(TApiKeyStore)
  private
    procedure SaveValue(const Name, Value: string);
    function LoadValue(const Name: string): string;
  protected
    function StoreFileName: string; virtual; abstract;
    procedure WriteStore(const AText: string); virtual;
    function EncryptKey(const AKey: string): string; virtual; abstract;
    function DecryptKey(const AStored: string): string; virtual; abstract;
  public
    procedure SaveApiKey(const Name, ApiKey: string); override;
    function LoadApiKey(const Name: string): string; override;
    procedure SaveSetting(const Name, Value: string); override;
    function LoadSetting(const Name: string): string; override;
  end;

// The contents of AFileName, ready to modify and write back. A missing or empty
// file is a new store. Anything else that is not a JSON object raises: the
// file may still hold recoverable keys, and saving over it would destroy them.
function OpenJSONStore(const AFileName: string): TJSONObject;

implementation

uses
  {$IF Defined(MSWINDOWS)}
  ApiKeyStore.Windows,
  {$ELSEIF Defined(ANDROID)}
  ApiKeyStore.Android,
  {$ELSEIF Defined(MACOS)} // iOS too
  ApiKeyStore.OSX,
  {$ELSEIF Defined(LINUX)}
  ApiKeyStore.Linux,
  {$ELSE}
    {$MESSAGE ERROR 'ApiKeyStore has no store for this platform'}
  {$ENDIF}
  System.IOUtils;

constructor TApiKeyStore.Create;
begin
  inherited Create;
end;

destructor TApiKeyStore.Destroy;
begin
  inherited Destroy;
end;

class destructor TApiKeyStore.Destroy;
begin
  FreeAndNil(FInstance);
end;

class function TApiKeyStore.GetInstance: TApiKeyStore;
begin
  if not Assigned(FInstance) then
  begin
    {$IFDEF MSWINDOWS}
    FInstance := TWindowsApiKeyStore.Create;
    {$ENDIF}
    {$IFDEF ANDROID}
    FInstance := TAndroidApiKeyStore.Create;
    {$ENDIF}
    {$IFDEF MACOS}
    FInstance := TApiKeyStoreOSX.Create;
    {$ENDIF}
    {$IFDEF LINUX}
    FInstance := TLinuxApiKeyStore.Create;
    {$ENDIF}
  end;
  Result := FInstance;
end;

function OpenJSONStore(const AFileName: string): TJSONObject;
var
  LText: string;
  LValue: TJSONValue;
begin
  if not TFile.Exists(AFileName) then
    Exit(TJSONObject.Create);
  LText := TFile.ReadAllText(AFileName);
  if LText.Trim.IsEmpty then
    Exit(TJSONObject.Create);
  LValue := TJSONObject.ParseJSONValue(LText);
  if not (LValue is TJSONObject) then
  begin
    LValue.Free;
    raise Exception.CreateFmt('"%s" is not valid JSON, so nothing was saved. ' +
      'Repair or rename the file, then try again.', [AFileName]);
  end;
  Result := TJSONObject(LValue);
end;

function TApiKeyStore.EncryptsKeys: Boolean;
begin
  Result := True;
end;

{ TJSONFileKeyStore }

procedure TJSONFileKeyStore.WriteStore(const AText: string);
begin
  TFile.WriteAllText(StoreFileName, AText);
end;

// An empty value removes it
procedure TJSONFileKeyStore.SaveValue(const Name, Value: string);
var
  LStore: TJSONObject;
begin
  LStore := OpenJSONStore(StoreFileName);
  try
    LStore.RemovePair(Name).Free;
    if not Value.IsEmpty then
      LStore.AddPair(Name, Value);
    WriteStore(LStore.ToJSON);
  finally
    LStore.Free;
  end;
end;

function TJSONFileKeyStore.LoadValue(const Name: string): string;
var
  LStore: TJSONValue;
  LValue: TJSONValue;
begin
  Result := '';
  if not TFile.Exists(StoreFileName) then
    Exit;
  LStore := TJSONObject.ParseJSONValue(TFile.ReadAllText(StoreFileName));
  try
    if LStore is TJSONObject then
    begin
      LValue := TJSONObject(LStore).GetValue(Name); // not a path: names may have dots
      if Assigned(LValue) then
        Result := LValue.Value;
    end;
  finally
    LStore.Free;
  end;
end;

procedure TJSONFileKeyStore.SaveApiKey(const Name, ApiKey: string);
begin
  if ApiKey.IsEmpty then
    SaveValue(Name, '')
  else
    SaveValue(Name, EncryptKey(ApiKey));
end;

function TJSONFileKeyStore.LoadApiKey(const Name: string): string;
begin
  Result := LoadValue(Name);
  if not Result.IsEmpty then
    Result := DecryptKey(Result);
end;

procedure TJSONFileKeyStore.SaveSetting(const Name, Value: string);
begin
  SaveValue(Name, Value);
end;

function TJSONFileKeyStore.LoadSetting(const Name: string): string;
begin
  Result := LoadValue(Name);
end;

end.

