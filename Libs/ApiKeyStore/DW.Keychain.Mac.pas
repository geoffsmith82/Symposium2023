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

// Changed here: it needs no other units of Kastri, and the service name has to
// be given. For macOS and iOS.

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
    class var FLastStatus: Integer;
    class function GetValueQuery(const AUserName, AServiceName: string): NSMutableDictionary; static;
  public
    class function GetGenericPassword(const AUserName: string; out AValue: string; const AServiceName: string): Boolean; static;
    // Not part of Kastri: True when the item is present, even if this process
    // is not (yet) allowed to read its value. Asks for attributes only, which
    // needs no authorisation, so it never prompts.
    class function HasGenericPassword(const AUserName, AServiceName: string): Boolean; static;
    class function RemoveGenericPassword(const AUserName: string; const AServiceName: string): Boolean; static;
    class function SetGenericPassword(const AUserName, AValue: string; const AServiceName: string): Boolean; static;
    // Not part of Kastri: what the keychain answered to the last write, for the
    // error message.
    class property LastStatus: Integer read FLastStatus;
  end;

implementation

uses
  Macapi.Helpers, Macapi.ObjectiveC, Macapi.CoreFoundation,
  {$IF Defined(IOS)}
  iOSapi.Security;
  {$ELSE}
  Macapi.Security;
  {$ENDIF}

function kSecValueData: NSString;
begin
  Result := CocoaNSStringConst(libSecurity, 'kSecValueData');
end;

function XID(const AValue: NSObject): Pointer; overload;
begin
  Result := NSObjectToID(AValue);
end;

// The constants for iOS are of this type from Delphi 13 on
function XID(const AValue: CFStringRef): Pointer; overload;
begin
  Result := AValue;
end;

{ TKeychain }

class function TKeychain.GetValueQuery(const AUserName, AServiceName: string): NSMutableDictionary;
begin
  Result := TNSMutableDictionary.Create;
  Result.setObject(XID(kSecClassGenericPassword), XID(kSecClass));
  Result.setObject(XID(StrToNSStr(AServiceName)), XID(kSecAttrService));
  Result.setObject(XID(StrToNSStr(AServiceName)), XID(kSecAttrLabel));
  Result.setObject(XID(StrToNSStr(AUserName)), XID(kSecAttrAccount));
end;

class function TKeychain.GetGenericPassword(const AUserName: string; out AValue: string; const AServiceName: string): Boolean;
var
  LStatus: OSStatus;
  LQuery, LAttributeQuery, LPasswordQuery: NSMutableDictionary;
  LAttrResult, LDataResult: Pointer;
  LPassword: NSString;
begin
  Result := False;
  AValue := '';
  LQuery := GetValueQuery(AUserName, AServiceName);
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
  LQuery := GetValueQuery(AUserName, AServiceName);
  LQuery.setObject(kCFBooleanTrue, XID(kSecReturnAttributes));
  LResult := nil;
  Result := SecItemCopyMatching(XID(LQuery), @LResult) = errSecSuccess;
end;

class function TKeychain.RemoveGenericPassword(const AUserName, AServiceName: string): Boolean;
var
  LQuery: NSMutableDictionary;
  LStatus: OSStatus;
begin
  LQuery := GetValueQuery(AUserName, AServiceName);
  LStatus := SecItemDelete(XID(LQuery));
  Result := LStatus = errSecSuccess;
end;

class function TKeychain.SetGenericPassword(const AUserName, AValue: string; const AServiceName: string): Boolean;
var
  LStatus: OSStatus;
  LPassword: string;
  LValueData: NSData;
  LQuery: NSMutableDictionary;
  LAttributes: NSDictionary;
begin
  LValueData := StrToNSStr(AValue).dataUsingEncoding(NSUTF8StringEncoding);
  if GetGenericPassword(AUserName, LPassword, AServiceName) then
  begin
    LQuery := GetValueQuery(AUserName, AServiceName);
    LAttributes := TNSDictionary.Wrap(TNSDictionary.OCClass.dictionaryWithObject(XID(LValueData), XID(kSecValueData)));
    LStatus := SecItemUpdate(XID(LQuery), XID(LAttributes));
  end
  else
  begin
    LQuery := GetValueQuery(AUserName, AServiceName);
    LQuery.setObject(XID(LValueData), XID(kSecValueData));
    LStatus := SecItemAdd(XID(LQuery), nil);
  end;
  FLastStatus := LStatus;
  Result := LStatus = errSecSuccess;
end;

end.
