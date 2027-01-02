unit MCP.OAuth.Common;

// Small things for signing in that the client (MCP.Client.OAuth) and the
// server (MCP.Server.SignIn) both need

interface

uses
  System.SysUtils,
  System.JSON,
  System.Net.URLClient;

// True for an address on this computer
function IsLocalHost(const AHost: string): Boolean;

{ Query strings and forms }
function Encoded(const AValue: string): string;
function Decoded(const AValue: string): string;
// Of name, value, name, value... without those that are empty
function FormOf(const AFields: TArray<string>): string;

function Base64URL(const ABytes: TBytes): string;
// False when it is not valid
function FromBase64URL(const AText: string; out ABytes: TBytes): Boolean;

// Whether AWord is one of the words of AText, which spaces separate
function HasWord(const AText, AWord: string): Boolean;
function Contains(const AList: TArray<string>; const AValue: string): Boolean;
// For a message: on one line and not too long
function Short(const AText: string): string;

{ Values of JSON, '' or nil when they are not there or of another kind }
function TextOf(AObject: TJSONObject; const AName: string): string;
function StringsOf(AObject: TJSONObject; const AName: string): TArray<string>;

// https://host:port, without a port that goes without saying
function OriginOf(const AURI: TURI): string;
function PathOf(const AURI: TURI): string;

implementation

uses
  System.NetEncoding;

function IsLocalHost(const AHost: string): Boolean;
var
  LChar: Char;
begin
  if SameText(AHost, 'localhost') or (AHost = '[::1]') or (AHost = '::1') then
    Exit(True);
  if not AHost.StartsWith('127.') then
    Exit(False);
  for LChar in AHost do // 127.example.com is somewhere else
    if not CharInSet(LChar, ['0'..'9', '.']) then
      Exit(False);
  Result := True;
end;

function Encoded(const AValue: string): string;
var
  LByte: Byte;
begin
  Result := '';
  for LByte in TEncoding.UTF8.GetBytes(AValue) do
    if AnsiChar(LByte) in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'] then
      Result := Result + Char(LByte)
    else
      Result := Result + '%' + IntToHex(LByte, 2);
end;

function Decoded(const AValue: string): string;
var
  LIn, LOut: TBytes;
  I, LCount, LCode: Integer;
begin
  LIn := TEncoding.UTF8.GetBytes(AValue.Replace('+', ' '));
  SetLength(LOut, Length(LIn));
  LCount := 0;
  I := 0;
  while I < Length(LIn) do
  begin
    LOut[LCount] := LIn[I];
    if (LIn[I] = Ord('%')) and (I + 2 < Length(LIn)) and
      TryStrToInt('$' + Char(LIn[I + 1]) + Char(LIn[I + 2]), LCode) then
    begin
      LOut[LCount] := Byte(LCode);
      Inc(I, 2);
    end;
    Inc(LCount);
    Inc(I);
  end;
  try
    Result := TEncoding.UTF8.GetString(LOut, 0, LCount);
  except
    Result := ''; // nothing that we have asked for
  end;
end;

function FormOf(const AFields: TArray<string>): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Length(AFields) div 2 - 1 do
    if AFields[2 * I + 1] <> '' then
    begin
      if Result <> '' then
        Result := Result + '&';
      Result := Result + AFields[2 * I] + '=' + Encoded(AFields[2 * I + 1]);
    end;
end;

function Base64URL(const ABytes: TBytes): string;
var
  LBase64: TBase64Encoding;
begin
  LBase64 := TBase64Encoding.Create(0);
  try
    Result := LBase64.EncodeBytesToString(ABytes).Replace('+', '-').Replace('/', '_').TrimRight(['=']);
  finally
    LBase64.Free;
  end;
end;

function FromBase64URL(const AText: string; out ABytes: TBytes): Boolean;
var
  LChar: Char;
  LText: string;
begin
  ABytes := nil;
  for LChar in AText do
    if not CharInSet(LChar, ['A'..'Z', 'a'..'z', '0'..'9', '-', '_']) then
      Exit(False);
  if (AText = '') or (AText.Length mod 4 = 1) then
    Exit(False);
  LText := AText.Replace('-', '+').Replace('_', '/') + StringOfChar('=', (4 - AText.Length mod 4) mod 4);
  ABytes := TNetEncoding.Base64String.DecodeStringToBytes(LText);
  Result := True;
end;

function HasWord(const AText, AWord: string): Boolean;
begin
  Result := (' ' + AText + ' ').Contains(' ' + AWord + ' ');
end;

function Contains(const AList: TArray<string>; const AValue: string): Boolean;
var
  LItem: string;
begin
  Result := False;
  for LItem in AList do
    Result := Result or (LItem = AValue);
end;

function Short(const AText: string): string;
var
  I: Integer;
begin
  Result := AText.Trim;
  for I := 1 to Result.Length do
    if Result[I] < ' ' then
      Result[I] := ' ';
  if Result.Length > 300 then
    Result := Result.Substring(0, 300) + '...';
end;

function TextOf(AObject: TJSONObject; const AName: string): string;
var
  LValue: TJSONValue;
begin
  LValue := AObject.GetValue(AName);
  if LValue is TJSONString then
    Result := LValue.Value
  else
    Result := '';
end;

function StringsOf(AObject: TJSONObject; const AName: string): TArray<string>;
var
  LValue, LItem: TJSONValue;
begin
  Result := nil;
  LValue := AObject.GetValue(AName);
  if LValue is TJSONArray then
    for LItem in TJSONArray(LValue) do
      if LItem is TJSONString then
        Result := Result + [LItem.Value];
end;

function OriginOf(const AURI: TURI): string;
begin
  Result := AURI.Scheme.ToLower + '://' + AURI.Host.ToLower;
  if not ((SameText(AURI.Scheme, 'https') and (AURI.Port = 443)) or
     (SameText(AURI.Scheme, 'http') and (AURI.Port = 80))) and (AURI.Port > 0) then
    Result := Result + ':' + AURI.Port.ToString;
end;

function PathOf(const AURI: TURI): string;
begin
  Result := AURI.Path.TrimRight(['/']);
end;

end.
