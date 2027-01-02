unit MCP.Server.Tokens;

// Users of an MCP server of our own sign in at an existing service, such as
// Keycloak, Auth0 or Microsoft Entra:
//
//   Server.SignIn := TMCPExternalSignIn.Create('https://login.example.com/realms/work');
//
// The service has to give JSON Web Tokens that are signed with RS256 or ES256,
// and meant for this server (Audience). The server has to be registered there.
// It gets the public keys of the service to check the signatures, and knows no
// secrets at all.

interface

uses
  System.SysUtils,
  System.JSON,
  System.SyncObjs,
  System.Generics.Collections,
  MCP.Server.SignIn;

type
  TMCPExternalSignIn = class(TMCPServerSignIn)
  private type
    TKey = record
      Id, Algorithm: string;
      A, B: TBytes; // modulus and exponent, or x and y
    end;
  private
    FIssuer, FAudience, FRequiredScope, FUserClaim: string;
    FOnAllow: TFunc<string, TJSONObject, Boolean>;
    FLock: TCriticalSection;     // for the keys, never for long
    FReadLock: TCriticalSection; // for reading them from the service
    FKeys: TList<TKey>;
    FKeysFrom: string;
    FReadAt, FTriedAt: Int64; // Unix time
    FGotKeys: Boolean;
    procedure ReadKeys;
    procedure RefreshKeys(AAnyway: Boolean);
    function KeysAreOld: Boolean;
    function FindKeysAddress: string;
    function IsSigned(const AToken, AAlgorithm, AKeyId: string; const ASignature: TBytes): Boolean;
    function HasSignature(const AToken, AAlgorithm, AKeyId: string; const ASignature: TBytes; out AKnown: Boolean): Boolean;
    function CheckClaims(AClaims: TJSONObject; out AUser: string): TMCPTokenResult;
  protected
    function Issuer: string; override;
    function Scope: string; override;
    // What is at an address of the service, or ''
    function Fetch(const AURL: string): string; virtual;
    function UnixNow: Int64; virtual;
  public
    // AIssuer is the address of the service, written just as in its tokens
    // (iss). AAudience is how the tokens name this server (aud): its address
    // when empty. Microsoft Entra puts the id of the registration there.
    constructor Create(const AIssuer: string; const AAudience: string = '');
    destructor Destroy; override;
    function CheckToken(const AToken: string; out AUser: string): TMCPTokenResult; override;
    // What a token has to permit, separated by spaces. Programs are told to ask
    // for it. Empty: any token for this server will do. Set it when AAudience is
    // the id of a program that users sign in to, as it can be with Entra.
    property RequiredScope: string read FRequiredScope write FRequiredScope;
    // What UserName of a service says: sub, which never changes, or for example
    // email. Only sub is certain to be unique.
    property UserClaim: string read FUserClaim write FUserClaim;
    // For more rules, such as a group a user has to be in. Gets the name and
    // all that the token says. Without it, all users of the service that get a
    // token for this server may use it. May be called in several threads at once.
    property OnAllow: TFunc<string, TJSONObject, Boolean> read FOnAllow write FOnAllow;
  end;

implementation

uses
  System.Classes,
  System.DateUtils,
  System.Net.URLClient,
  MCP.OAuth.Common,
  MCP.Server.Crypto;

const
  MAX_TOKEN = 16 * 1024;
  MAX_DOCUMENT = 1024 * 1024;
  CLOCKS_DIFFER = 60;  // seconds
  KEYS_LAST = 3600;    // until they are read again
  KEYS_MOST = 24 * 3600; // when they cannot be read
  TRY_AGAIN = 30;

constructor TMCPExternalSignIn.Create(const AIssuer, AAudience: string);
var
  LURI: TURI;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FReadLock := TCriticalSection.Create;
  FKeys := TList<TKey>.Create;
  LURI := TURI.Create(AIssuer);
  if not SameText(LURI.Scheme, 'https') and not (SameText(LURI.Scheme, 'http') and IsLocalHost(LURI.Host)) then
    raise EMCPSignInError.CreateFmt('The sign-in service at %s has to use https', [AIssuer]);
  FIssuer := AIssuer;
  FAudience := AAudience;
  FUserClaim := 'sub';
end;

destructor TMCPExternalSignIn.Destroy;
begin
  FKeys.Free;
  FReadLock.Free;
  FLock.Free;
  inherited;
end;

function TMCPExternalSignIn.Issuer: string;
begin
  Result := FIssuer;
end;

function TMCPExternalSignIn.Scope: string;
begin
  Result := FRequiredScope.Trim;
end;

function TMCPExternalSignIn.UnixNow: Int64;
begin
  Result := DateTimeToUnix(TDateTime.NowUTC, True);
end;

function TMCPExternalSignIn.Fetch(const AURL: string): string;
begin
  Result := FetchText(AURL, MAX_DOCUMENT);
end;

{ --- Keys --- }

function TMCPExternalSignIn.FindKeysAddress: string;
var
  LURI: TURI;
  LPlace, LPath: string;
  LPlaces: TArray<string>;
  LValue: TJSONValue;
begin
  LURI := TURI.Create(FIssuer);
  LPath := PathOf(LURI);
  LPlaces := [OriginOf(LURI) + '/.well-known/oauth-authorization-server' + LPath,
    OriginOf(LURI) + '/.well-known/openid-configuration' + LPath];
  if LPath <> '' then
    LPlaces := LPlaces + [OriginOf(LURI) + LPath + '/.well-known/openid-configuration'];
  for LPlace in LPlaces do
  begin
    LValue := TJSONObject.ParseJSONValue(Fetch(LPlace));
    try
      // Another issuer would have other keys
      if (LValue is TJSONObject) and (TextOf(TJSONObject(LValue), 'issuer') = FIssuer) then
      begin
        Result := TextOf(TJSONObject(LValue), 'jwks_uri');
        if Result <> '' then
          Exit;
      end;
    finally
      LValue.Free;
    end;
  end;
  raise EMCPSignInError.CreateFmt('The sign-in service at %s does not describe itself', [FIssuer]);
end;

// Under FReadLock
procedure TMCPExternalSignIn.ReadKeys;
var
  LValue, LItems, LItem: TJSONValue;
  LObject: TJSONObject;
  LKey: TKey;
  LKeys: TList<TKey>;
  LUse: string;
begin
  LKeys := nil;
  LValue := nil;
  try
    if FKeysFrom = '' then
      FKeysFrom := FindKeysAddress;
    LValue := TJSONObject.ParseJSONValue(Fetch(FKeysFrom));
    LItems := nil;
    if LValue is TJSONObject then
      LItems := TJSONObject(LValue).GetValue('keys');
    if not (LItems is TJSONArray) then
    begin
      LUse := FKeysFrom;
      FKeysFrom := ''; // it may have moved
      raise EMCPSignInError.CreateFmt('There are no keys at %s', [LUse]);
    end;
    LKeys := TList<TKey>.Create;
    for LItem in TJSONArray(LItems) do
    begin
      if not (LItem is TJSONObject) then
        Continue;
      LObject := TJSONObject(LItem);
      LUse := TextOf(LObject, 'use');
      if (LUse <> '') and (LUse <> 'sig') then
        Continue;
      LKey := Default(TKey);
      LKey.Id := TextOf(LObject, 'kid');
      if TextOf(LObject, 'kty') = 'RSA' then
      begin
        LKey.Algorithm := 'RS256';
        if not FromBase64URL(TextOf(LObject, 'n'), LKey.A) or not FromBase64URL(TextOf(LObject, 'e'), LKey.B) then
          Continue;
      end
      else if (TextOf(LObject, 'kty') = 'EC') and (TextOf(LObject, 'crv') = 'P-256') then
      begin
        LKey.Algorithm := 'ES256';
        if not FromBase64URL(TextOf(LObject, 'x'), LKey.A) or not FromBase64URL(TextOf(LObject, 'y'), LKey.B) then
          Continue;
      end
      else
        Continue;
      if (TextOf(LObject, 'alg') <> '') and (TextOf(LObject, 'alg') <> LKey.Algorithm) then
        Continue;
      LKeys.Add(LKey);
    end;
    FLock.Enter;
    try
      FKeys.Clear;
      FKeys.AddRange(LKeys);
      FReadAt := UnixNow;
      FGotKeys := True;
    finally
      FLock.Leave;
    end;
  finally
    LKeys.Free;
    LValue.Free;
  end;
end;

// AKnown: there is such a key. Under FLock.
function TMCPExternalSignIn.HasSignature(const AToken, AAlgorithm, AKeyId: string; const ASignature: TBytes;
  out AKnown: Boolean): Boolean;
var
  LKey: TKey;
  LData: TBytes;
begin
  Result := False;
  AKnown := False;
  LData := TEncoding.ASCII.GetBytes(AToken.Substring(0, AToken.LastIndexOf('.')));
  for LKey in FKeys do
  begin
    // A token has to say which key it is, unless there is no choice. The kind
    // of key decides what the signature has to be, not the token.
    if (LKey.Algorithm <> AAlgorithm) or ((AKeyId <> '') and (LKey.Id <> AKeyId)) then
      Continue;
    AKnown := True;
    if AAlgorithm = 'RS256' then
      Result := VerifyRS256(LKey.A, LKey.B, LData, ASignature)
    else
      Result := VerifyES256(LKey.A, LKey.B, LData, ASignature);
    if Result then
      Exit;
  end;
end;

function TMCPExternalSignIn.KeysAreOld: Boolean;
begin
  FLock.Enter;
  try
    Result := not FGotKeys or (UnixNow - FReadAt > KEYS_LAST);
  finally
    FLock.Leave;
  end;
end;

// Not too often, or strangers could keep us busy. While one thread does it, the
// others go on with the keys that there are.
procedure TMCPExternalSignIn.RefreshKeys(AAnyway: Boolean);
var
  LGotKeys: Boolean;
begin
  FLock.Enter;
  LGotKeys := FGotKeys;
  FLock.Leave;
  if not LGotKeys then
    FReadLock.Enter
  else if not FReadLock.TryEnter then
    Exit;
  try
    if (UnixNow - FTriedAt < TRY_AGAIN) or not (AAnyway or KeysAreOld) then
      Exit;
    try
      try
        ReadKeys;
      finally
        FTriedAt := UnixNow;
      end;
    except
      on E: Exception do
        Log('The keys of the sign-in service could not be read: ' + Short(E.Message));
    end;
  finally
    FReadLock.Leave;
  end;
end;

function TMCPExternalSignIn.IsSigned(const AToken, AAlgorithm, AKeyId: string; const ASignature: TBytes): Boolean;

  function Check(out AKnown: Boolean): Boolean;
  begin
    FLock.Enter;
    try
      if not FGotKeys or (UnixNow - FReadAt > KEYS_MOST) then
        raise EMCPSignInError.Create('There are no keys of the sign-in service to check tokens with');
      Result := HasSignature(AToken, AAlgorithm, AKeyId, ASignature, AKnown);
    finally
      FLock.Leave;
    end;
  end;

var
  LKnown: Boolean;
begin
  if KeysAreOld then
    RefreshKeys(False);
  Result := Check(LKnown);
  if Result or LKnown then
    Exit;
  RefreshKeys(True); // the service may have a new one
  Result := Check(LKnown);
end;

{ --- Tokens --- }

function ReadPart(const APart: string): TJSONObject;
var
  LBytes: TBytes;
  LValue: TJSONValue;
begin
  Result := nil;
  if not FromBase64URL(APart, LBytes) then
    Exit;
  try
    LValue := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString(LBytes));
  except
    on EEncodingError do
      Exit;
  end;
  if LValue is TJSONObject then
    Result := TJSONObject(LValue)
  else
    LValue.Free;
end;

// False when it is there and is not a time
function TimeOf(AClaims: TJSONObject; const AName: string; out ATime: Double): Boolean;
var
  LValue: TJSONValue;
begin
  ATime := 0;
  LValue := AClaims.GetValue(AName);
  Result := not Assigned(LValue) or (LValue is TJSONNumber);
  if LValue is TJSONNumber then
    ATime := TJSONNumber(LValue).AsDouble;
end;

function TMCPExternalSignIn.CheckClaims(AClaims: TJSONObject; out AUser: string): TMCPTokenResult;
var
  LAudiences: TArray<string>;
  LExpected, LScopes, LWord: string;
  LEnd, LStart: Double;
begin
  Result := tokenWrong;
  AUser := '';
  if TextOf(AClaims, 'iss') <> FIssuer then
    Exit;
  LAudiences := StringsOf(AClaims, 'aud');
  if TextOf(AClaims, 'aud') <> '' then
    LAudiences := [TextOf(AClaims, 'aud')];
  LExpected := FAudience;
  if LExpected = '' then
    LExpected := Resource;
  if (LExpected = '') or not Contains(LAudiences, LExpected) then
  begin
    Log('A token of the sign-in service is for another server: ' + Short(string.Join(', ', LAudiences)));
    Exit;
  end;
  if not TimeOf(AClaims, 'exp', LEnd) or not TimeOf(AClaims, 'nbf', LStart) or (LEnd + CLOCKS_DIFFER <= UnixNow) or
    (LStart - CLOCKS_DIFFER > UnixNow) then
    Exit;
  // What tells a program who the user is (an ID token) is not a permission
  if Assigned(AClaims.GetValue('nonce')) or Assigned(AClaims.GetValue('at_hash')) or Assigned(AClaims.GetValue('c_hash')) then
    Exit;
  AUser := TextOf(AClaims, FUserClaim);
  if AUser = '' then
  begin
    Log(Format('A token of the sign-in service does not say who the user is (%s)', [FUserClaim]));
    Exit;
  end;

  LScopes := TextOf(AClaims, 'scope') + ' ' + TextOf(AClaims, 'scp') + ' ' + string.Join(' ', StringsOf(AClaims, 'scope')) +
    ' ' + string.Join(' ', StringsOf(AClaims, 'scp'));
  for LWord in Scope.Split([' ']) do
    if (LWord <> '') and not HasWord(LScopes, LWord) then
      Exit(tokenLacksScope);
  if Assigned(FOnAllow) and not FOnAllow(AUser, AClaims) then
    Exit(tokenLacksScope);
  Result := tokenGood;
end;

function TMCPExternalSignIn.CheckToken(const AToken: string; out AUser: string): TMCPTokenResult;
var
  LParts: TArray<string>;
  LHeader, LClaims: TJSONObject;
  LSignature: TBytes;
  LAlgorithm: string;
begin
  Result := tokenWrong;
  AUser := '';
  if AToken.Length > MAX_TOKEN then
    Exit;
  LParts := AToken.Split(['.']);
  if (Length(LParts) <> 3) or not FromBase64URL(LParts[2], LSignature) then
    Exit;
  LClaims := nil;
  LHeader := ReadPart(LParts[0]);
  try
    if not Assigned(LHeader) or Assigned(LHeader.GetValue('crit')) then // what it may not ignore
      Exit;
    LAlgorithm := TextOf(LHeader, 'alg');
    if (LAlgorithm <> 'RS256') and (LAlgorithm <> 'ES256') then
      Exit;
    if not IsSigned(AToken, LAlgorithm, TextOf(LHeader, 'kid'), LSignature) then
      Exit;
    LClaims := ReadPart(LParts[1]);
    if Assigned(LClaims) then
      Result := CheckClaims(LClaims, AUser);
    if Result <> tokenGood then
      AUser := '';
  finally
    LClaims.Free;
    LHeader.Free;
  end;
end;

end.
