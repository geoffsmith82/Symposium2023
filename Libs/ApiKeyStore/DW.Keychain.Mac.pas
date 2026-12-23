unit DW.Keychain.Mac;

{*******************************************************}
{                                                       }
{                      Kastri                           }
{                                                       }
{         Delphi Worlds Cross-Platform Library          }
{                                                       }
{  Copyright 2020-2025 Dave Nottage under MIT license   }
{  which is located in the root folder of this library  }
{                                                       }
{*******************************************************}

interface

uses
  {$IF Defined(IOS)}
  iOSapi.Foundation;
  {$ELSEIF Defined(MACOS)}
  Macapi.Foundation;
  {$ENDIF}

type
  TKeychain = record
  private
    class function GetValueQuery(const AUserName, AServiceName: string; const AValueClass: NSString): NSMutableDictionary; static;
  public
    class function GetGenericPassword(const AUserName: string; out AValue: string; const AServiceName: string = ''): Boolean; static;
    // Not part of Kastri: True when the item is present, even if this process
    // is not (yet) allowed to read its value. Asks for attributes only, which
    // needs no authorisation, so it never prompts.
    class function HasGenericPassword(const AUserName, AServiceName: string): Boolean; static;
    class function RemoveGenericPassword(const AUserName: string; const AServiceName: string = ''): Boolean; static;
    class function SetGenericPassword(const AUserName, AValue: string; const AServiceName: string = ''): Boolean; static;
  end;

implementation

uses
  Macapi.Helpers,  Macapi.CoreFoundation,
  {$IF Defined(IOS)}
  iOSapi.Security,
  {$ELSE}
  Macapi.Security,
  {$ENDIF}
  DW.Macapi.Helpers, DW.OSDevice;

function kSecValueData: NSString;
begin
  Result := CocoaNSStringConst(libSecurity, 'kSecValueData');
end;

function XID(const AValue: NSObject): Pointer;
begin
  Result := NSObjectToID(AValue);
end;

{ TKeychain }

class function TKeychain.GetValueQuery(const AUserName, AServiceName: string; const AValueClass: NSString): NSMutableDictionary;
var
  LKeys, LObjects: NSArray;
begin
  LKeys := TNSArrayHelper.FromNSObjects([kSecClass, kSecAttrService, kSecAttrLabel, kSecAttrAccount]);
  LObjects := TNSArrayHelper.FromNSObjects([AValueClass, StrToNSStr(AServiceName), StrToNSStr(AServiceName), StrToNSStr(AUserName)]);
  Result := TNSMutableDictionary.Wrap(TNSMutableDictionary.OCClass.dictionaryWithObjects(LObjects, LKeys));
end;

class function TKeychain.GetGenericPassword(const AUserName: string; out AValue: string; const AServiceName: string = ''): Boolean;
var
  LStatus: OSStatus;
  LServiceName: string;
  LQuery, LAttributeQuery, LPasswordQuery: NSMutableDictionary;
  LAttrResult, LDataResult: Pointer;
  LPassword: NSString;
begin
  Result := False;
  AValue := '';
  if AServiceName = '' then
    LServiceName := TOSDevice.GetPackageName
  else
    LServiceName := AServiceName;
  LQuery := GetValueQuery(AUserName, LServiceName, kSecClassGenericPassword);
  LAttributeQuery := TNSMutableDictionary.Wrap(TNSMutableDictionary.OCClass.dictionaryWithDictionary(LQuery));
  LAttributeQuery.setObject(kCFBooleanTrue, XID(kSecReturnAttributes));
  LAttrResult := nil;
  LStatus := SecItemCopyMatching(XID(LAttributeQuery), @LAttrResult);
  if LStatus = errSecSuccess then
  begin
    LPasswordQuery := TNSMutableDictionary.Wrap(TNSMutableDictionary.OCClass.dictionaryWithDictionary(LQuery));
    LPasswordQuery.setObject(kCFBooleanTrue, XID(kSecReturnData));
    LDataResult := nil;
    LStatus := SecItemCopyMatching(XID(LPasswordQuery), @LDataResult);
    if LStatus = errSecSuccess then
    begin
      LPassword := TNSString.Alloc;
      AValue := NSStrToStr(TNSString.Wrap(LPassword.initWithData(TNSData.Wrap(LDataResult), NSUTF8StringEncoding)));
      Result := True;
    end;
  end;
end;

class function TKeychain.HasGenericPassword(const AUserName, AServiceName: string): Boolean;
var
  LQuery: NSMutableDictionary;
  LResult: Pointer;
begin
  LQuery := GetValueQuery(AUserName, AServiceName, kSecClassGenericPassword);
  LQuery.setObject(kCFBooleanTrue, XID(kSecReturnAttributes));
  LResult := nil;
  Result := SecItemCopyMatching(XID(LQuery), @LResult) = errSecSuccess;
end;

class function TKeychain.RemoveGenericPassword(const AUserName, AServiceName: string): Boolean;
var
  LQuery: NSMutableDictionary;
  LServiceName: string;
  LStatus: OSStatus;
begin
  if AServiceName = '' then
    LServiceName := TOSDevice.GetPackageName
  else
    LServiceName := AServiceName;
  LQuery := GetValueQuery(AUserName, LServiceName, kSecClassGenericPassword);
  LStatus := SecItemDelete(XID(LQuery));
  Result := LStatus = errSecSuccess;
end;

class function TKeychain.SetGenericPassword(const AUserName, AValue: string; const AServiceName: string = ''): Boolean;
var
  LStatus: OSStatus;
  LServiceName, LPassword: string;
  LValueData: NSData;
  LQuery: NSMutableDictionary;
  LAttributes: NSDictionary;
begin
  if AServiceName = '' then
    LServiceName := TOSDevice.GetPackageName
  else
    LServiceName := AServiceName;
  LValueData := StrToNSStr(AValue).dataUsingEncoding(NSUTF8StringEncoding);
  if GetGenericPassword(AUserName, LPassword, LServiceName) then
  begin
    LQuery := GetValueQuery(AUserName, LServiceName, kSecClassGenericPassword);
    LAttributes := TNSDictionary.Wrap(TNSDictionary.OCClass.dictionaryWithObject(XID(LValueData), XID(kSecValueData)));
    LStatus := SecItemUpdate(XID(LQuery), XID(LAttributes));
  end
  else
  begin
    LQuery := GetValueQuery(AUserName, LServiceName, kSecClassGenericPassword);
    LQuery.setObject(XID(LValueData), XID(kSecValueData));
    LStatus := SecItemAdd(XID(LQuery), nil);
  end;
  Result := LStatus = errSecSuccess;
end;

end.
