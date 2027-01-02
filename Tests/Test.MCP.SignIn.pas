unit Test.MCP.SignIn;

// Signing in to our own MCP servers through the browser, which is played here.
// All on this computer. The tokens of the "existing service" were signed once
// with keys that do not exist any more.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Net.HttpClient,
  System.Net.URLClient,
  DUnitX.TestFramework,
  MCP.Attributes,
  MCP.BaseService,
  MCP.Server.Http,
  MCP.Server.SignIn,
  MCP.Server.Tokens,
  MCP.Client;

type
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished])}
  TWhoService = class(TMCPBaseService)
  public
    constructor Create;
    [MCPTool('who', 'Who is asking')]
    function Who: string;
  end;

  TTestUsers = class(TMCPUsers)
  public
    constructor Create(const AFileName: string);
  end;

  // With a clock that can be put forward, and a web of its own
  TTestSignIn = class(TMCPPasswordSignIn)
  protected
    function UnixNow: Int64; override;
    function FetchProgram(const AURL: string): string; override;
  public
    Later: Int64;
    Document: string;
    Fetched: Integer;
  end;

  [TestFixture]
  TMCPServerSignInTests = class
  private
    FServer: TMCPHttpServer;
    FSignIn: TTestSignIn; // of FServer
    FHttp: THTTPClient;
    FReply: IHTTPResponse;
    FFolder, FLog, FSaved, FClientId: string;
    FThreads: TArray<TThread>;
    FSignedIn: Integer;
    procedure StartServer(APort: Word = 0);
    function Origin: string;
    function Get(const AURL: string): string;
    function Send(const AURL, ABody: string; const AType: string = 'application/x-www-form-urlencoded'; const AOrigin: string = ''): string;
    function RegisterProgram(const AName, ARedirect: string): string;
    function Wish(const AChange: string = ''; const AValue: string = ''): string;
    function FillIn(const AQuery, AName, APassword: string; const AAction: string = 'allow'): string;
    function Code: string;
    function Exchange(const ACode: string; const AVerifier: string = ''; const AClient: string = ''): string;
    function Renew(const AToken: string): string;
    function Who(const AToken: string): string;
    procedure VisitAsAnna(AURL: string);
    function OurClient: TMCPClient;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Our_Client_Signs_In;
    [Test] procedure Stranger_Is_Told_Where_To_Go;
    [Test] procedure Server_Describes_Itself;
    [Test] procedure Page_Says_Who_Asks;
    [Test] procedure Name_And_Password_Have_To_Be_Right;
    [Test] procedure Guessing_Is_Slowed_Down;
    [Test] procedure User_Can_Cancel;
    [Test] procedure Unsafe_Requests_Are_Not_Sent_Back;
    [Test] procedure Wrong_Requests_Are_Sent_Back;
    [Test] procedure Programs_Register_Safe_Addresses_Only;
    [Test] procedure Port_Of_A_Local_Program_May_Differ;
    [Test] procedure Code_Works_Once;
    [Test] procedure Code_Is_For_One_Program;
    [Test] procedure Old_Refresh_Token_Ends_It;
    [Test] procedure Everything_Has_An_End;
    [Test] procedure Removed_User_Is_Out_At_Once;
    [Test] procedure Another_Program_Changes_The_Users;
    [Test] procedure Restart_Keeps_Who_Is_Signed_In;
    [Test] procedure Files_Have_No_Secrets;
    [Test] procedure Damaged_Files_Are_Not_Replaced;
    [Test] procedure Program_Described_On_The_Web;
    [Test] procedure Private_Addresses_Are_Not_Read;
    [Test] procedure Pages_Of_Others_Are_Refused;
    [Test] procedure Key_Works_Beside_It;
    [Test] procedure Network_Needs_Https;
    [Test] procedure Guessing_Elsewhere_Does_Not_Lock_Her_Out;
    [Test] procedure Endless_Forms_Are_Refused;
    [Test] procedure Nobody_Is_Led_To_A_Site_Unasked;
    [Test] procedure Path_May_Be_Short;
    [Test] procedure Users_File_May_Be_Away_For_A_Moment;
    [Test] procedure Failed_Save_Ends_Nothing;
  end;

  TTestExternal = class(TMCPExternalSignIn)
  protected
    function Fetch(const AURL: string): string; override;
    function UnixNow: Int64; override;
  public
    Time: Int64;
    Keys, Places: string;
    Down: Boolean;
    Fetched: Integer;
  end;

  [TestFixture]
  TMCPExternalSignInTests = class
  private
    FSignIn: TTestExternal;
    procedure Check(AExpected: TMCPTokenResult; const AToken: string; const AWhat: string = '');
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Known_Hashes;
    [Test] procedure Good_Tokens;
    [Test] procedure Bad_Tokens;
    [Test] procedure Changed_Tokens;
    [Test] procedure Times_Count;
    [Test] procedure Permissions_Count;
    [Test] procedure Program_Has_The_Last_Word;
    [Test] procedure Another_Name_Of_The_User;
    [Test] procedure Service_Changes_Its_Key;
    [Test] procedure Service_Is_Down;
    [Test] procedure Description_Of_Another_Is_Refused;
    [Test] procedure Server_Uses_It;
  end;

implementation

uses
  System.IOUtils,
  System.Hash,
  System.DateUtils,
  System.Diagnostics,
  System.NetEncoding,
  MCP.OAuth.Common,
  MCP.Client.OAuth,
  MCP.Client.Http,
  MCP.Server.Crypto;

const
  PASSWORD = 'a good password & more';
  VERIFIER = 'dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk';
  LOCAL = 'http://127.0.0.1:5000/callback';
  K_RSA = '{"kty":"RSA","use":"sig","kid":"r1","alg":"RS256","e":"AQAB","n":"3ZbiEjT3BHjB7zWV1yNhm3AxKrsBV1BvAIpQ3X725Vy3Iu0UWrvW07' +
    'KBz1ocQuO7TDr2bQ17HJyCURSMlxasNJdgE-0obKGHfj6zhrrh41AXcHXI_3EYiJnzytbBRxkABU_dqAVCK1AmS7yHOKVNIQPQIIP4WKrSkGuDoRv3ymZJvp' +
    'cUwpE2d8g9AyWtMCe5Egq-EjmAvv7EnGv4xT2oUCKlwpSA3vx8QSDWACS4Bud5sbQBzZfudwCvakPobkwEtez_jT-8QEItUOZJkP6A74D0IUGM2e0EP-dJ_M' +
    '3xF9Olz2lGj01sWVpG1ZdOThiYJnalQ8qgmGZHhhnVSbq9vw"}';
  K_RSA2 = '{"kty":"RSA","kid":"r2","e":"AQAB","n":"1kUj0ozY6S51I5Hp-VrGbhaaV-IFnjafgb-fECcru2JB7uvWPVbL0URYBT3JpZRHicb1oEd2duLw8k1l' +
    'GCwSZ3IrQDHgb3x86M71L-Nm6S3qW6GnNntBnFNpURXJtyiapbqi3EDMM987by2AANl5ai7qrKQ3ihA-ICXpHYhK0-QM7rnTil2CGwLSiGFIpqWJVw5Ge6dj' +
    'qNqHm6RHUx28G_AarglHhkny39nUk-L13m_vELxzuWzjOiNLoYLUMnwGTTZvMcv7wW8rnbK25Jx1qrtJdS6u9jvMmw_ab3PLgWfhEt6dYKA5aWGixTI8gsud' +
    'FnwjYS9T1zq0-smf9iHO5Q"}';
  K_EC = '{"kty":"EC","crv":"P-256","kid":"e1","x":"L1dSSmZiHcs9PClqKmyNfAOOM9yqf--xge2rTOWivxY","y":"pdtkQcjSe7xJRjjKXx0jqXr9Cd3y' +
    'Epy2W-KIRX4HKG8"}';
  T_RSA = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQi' +
    'OiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDAsImVtYWlsIjoiYW5uYUB4LmV4YW1wbGUiLCJzY29wZSI6' +
    'Im9wZW5pZCB3ZWF0aGVyLnJlYWQifQ.W4_4XeO5zSxqMEpeH_6Ysfb75uLaZgN9-kCNxmMhH5an_uvJ9wuAr7BZXL8ii7U7aoZs1jTJJn_8JpUPCLfE6dIve' +
    '9GpTqI5U3JlG7cVJdMWiCMOPVEZufKfeDrxlxryR9uXVUhehdx7nwNUDwDWNmUQ39WRDryqIRptoFMhtEWICtz823pHNWlcnpo5RTSJRxt8Og9_LGiXBIUni' +
    'N5ZUuRbYi-Ygi2OtCS2bnqpKPLEsezaROrxSBCQwEkRJzEcS3cuL422YFuBkidftMtrGrpIxYHrMF3egTy62EiYQ0lQuGwRwFz0tHvXvbEfN96ywofCnTk3T' +
    '2_-nvcZYZIFHQ';
  T_EC = 'eyJhbGciOiJFUzI1NiIsImtpZCI6ImUxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQiOlsib3RoZXIiLCJ3ZWF0' +
    'aGVyIl0sInN1YiI6InUtMSIsImlhdCI6MTgwMDAwMDAwMCwiZXhwIjoxODAwMDAzNjAwLCJzY3AiOlsid2VhdGhlci5yZWFkIl19.73ztJGKfxMfwCwp4WRj' +
    'okMh8go4-xRXkKTauWzzPWahFy5FYZppLkWq3mYdaVmvwX1NudGY2dD6l_V8GFygFWg';
  T_NEW = 'eyJhbGciOiJSUzI1NiIsImtpZCI6InIyIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQiOiJ3ZWF0aGVyIiwic3Vi' +
    'IjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDB9.a0h6MesU-52WoVSmuDy55Vhms_1VIHCkL0PTFiwEtPC0gw5Cvh9KZJtcqqzgP7L' +
    'psXnJL7SHgbePTmZjNEGnB_TZZ0BJIMcIWicpXT54lKsVG1dwZV_m3Iefac6GiiCfWyb3lkCR6oBV1vFojR_77_AUKqypacvbUiAnqgojKPYhfWB4mAY_g63' +
    'NFJgw_Wbdpsk7oIQSR4sItkxd28PZ-7xgUYzXQuJ6MiMhS8rtDJpomMor-lZJOPwy7uC7fRZAd8PXjpYln5jId47aoHxcXwKL7MbmJvEPrb_BMdawz-2PPjY' +
    'nqn9H6BFmg8SMbeN4o4d3IoNuDBHmqJmE9VjNMg';
  T_NOKID = 'eyJhbGciOiJSUzI1NiJ9.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQiOiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF' +
    '0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDB9.KQ-rGS0807vEdcUBSOFZoHXmvX78JlBNprLUuePt2lZkxfMThU9WdXn9Oy-96efNZ6fH-iIF4b8qF-' +
    '9iUd2kJymRfnOjttdjWy62pKMo1gBd_S0Zsqu-mAs5x9fWayUzk3ZWogfAgn6cz5xii_cCgT6Q1O29YkXwbZYEhyyTVufwCx9EWDpdtrgwnt77L9hlFNaj5p' +
    'nLaE2as2OvjyG6B441AbtxRKllzxeGVPrFSqQs72g1mOOHG8KrTR7tgiN4d2XFVJ5JaPS3lN__dSqVJ6PB4f8a1XdcO_96Rqk80dZj5XBq3HIkXPc0-wgIGM' +
    'NRGpsEqraU-47OYbB7wtpu1w';
  T_AUD = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQi' +
    'OiJvdGhlciIsInN1YiI6InUtMSIsImlhdCI6MTgwMDAwMDAwMCwiZXhwIjoxODAwMDAzNjAwfQ.2L_c_pgEgiYoSzPE2ftDRR4xJ4mCUaEyCmNHLMlWNgXZu' +
    'x-6cDP5oMUB50lQkdneaCYS6wj-QblObeCTpjd6P-9-yNb93fehuDda980GGxGQdxjpgoXthWbeV2yVDuvGrUx7XqyRydHXQohLwqCdLVu28iSSA-PqXktY_' +
    'r8_RwZCW9elJLr7U2jYjKv6_C-l10a3jpKrnvvktWGQx-dUC5lf4y8LQtjsIMUgdRnqEG-Fbicmnjf00PBQvwygE_mdit8r5GDnQlPgElDOUTJa1yiMBDC2l' +
    'ZrnmAZ3zGCRZ82f-Vqt3rTnstgprAsZcxOWayR_gEuMgHoFP8koAbccbA';
  T_ISS = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL2hvbWUiLCJhdWQi' +
    'OiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDB9.MJOsJrc0zfzObJZNU-u6Vuu212LgdZ1RDUcba3KBNnE' +
    'Vqoo5b2856cBag6Emfoqo-8J9vsLnWwd8bfW7isJhWKYbxnN16_YxPhC3m2ir4_hqBDhDChbfuz5qhGs-9X25_nzhjzMqS2ld-71xts1pxqbNd1vsDI6UP56' +
    'TFT1apI2fjIgr5sGOIUH5NU0svaHKIcwPjUYHDTIDdsUg_e-JMTYHAuclxghgVT_Xz-khxN7tlTobUODN96ct9ctEeSMiFZQ0EFjjbblZAsrpIoqSJd8qZ_F' +
    'TPSvZRIejlkYhdWYOdCeFQUPgeXIOp6V-lZ6GUqJgiIYM6ZzD8E-0w6iF7w';
  T_ID = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQi' +
    'OiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDAsIm5vbmNlIjoibiJ9.JAvwpXvzddc0MunpuVEE6jX3p85' +
    'xWz6ifqTel2JrtPBs3QiVjlK7_mOCJ4de8sC6fkItmwJQf2l1-l3XXmIgFL7CYPDTpAVXCrBch0xGQND_G06apr7AE9ScKbhhDJV2xHekqWcCasYOsH262Nr' +
    'ZHNa2W1GqFhe_VZoCyuIIl7sVY_5queM4gElSazhWZcQUFX_wIGzql0Sfu8L1jokqq70o34w9Iyi6H52FuyLMgCk8iNu9_mhUL7OJU1ImnLspgIpzcsAta0N' +
    'c4T8gaQrhOCE-fph6V_syiiJuMMwLYJoTZsiLtg6XrKoWnI8xN2a0mOe1wQxvaVACqhYnl3ayVg';
  T_NOEXP = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQi' +
    'OiJ3ZWF0aGVyIiwic3ViIjoidS0xIn0.ofuWT7EOgPAsSIqAdnGiizyXUYmbvdT5TT_FoByX8-aURsQOaEfGhK_0vSvV0IwUjgRKd-F496ZoqKwtK9fZIWWd' +
    'W2-2Gglw_3jSc-u-ornKRnij-dubwyeSWYpfAMrgzFLFG0saRZFUUrYGux7XKxbO44r05JWc8l7MEq2zviakAvKh4gdkows9_j6-DpUs2t2yRLvlIFjXVECj' +
    'a3aaFcGsbRTIS1SroWVtLfW13BIUxJxe-jmdXLVhhFAkiA8q7RyC_fKH3zNvPuAH9RlWhAjXZzz-upiBXNi1wGLolvBBBfJ4c6xmGRH75vz2MH_mf3vI6bTj' +
    'Zba3CUSEzKubGA';
  T_LATER = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQi' +
    'OiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDAsIm5iZiI6MTgwMDAwMzAwMH0.uRN9SZDq_7tcOXSQViVH' +
    'VQ64F7nH80G2mW0trrgjt5ZXuk_IaQCKe-uey7clJKWydDXhzxkzCSdwXqcFIbH1YHVfY-MbzfdUx0TW5zuVkONmvICF46xUCCjLayO-ms9F4zH5Xma2G-0Q' +
    'EnrQzLBx0d2VSU0tMNconXg0ETUi9VtWcRFVZQEYiKsxUe_1zdA3n7RDQ60cFD0QX7XMhoXT0N6TtY4xv6Eer7KbRGgGHRgFV3pli-_y-GZWkOcKDK4oMAqs' +
    'z6gz6ThoJBu31e8ejPW-ptFKWKha564fofqkeXGHqItKlgpSTY5g8tlGN_T_Ov6-V4ue2lCJolU-RjK7Eg';
  T_CRIT = 'eyJhbGciOiJSUzI1NiIsImtpZCI6InIxIiwiY3JpdCI6WyJ4Il0sIngiOjF9.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJ' +
    'hdWQiOiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDB9.D-6R7B02yP5v20dGA7XbZew6v18w7_PJzidAmd' +
    '8YdDiwJsRCC4_80qi9x4IpXMGEEVIIheqJy4PzDujcMYo91ORYcmydR-cHEBnIPe8AMJG9psH3EaUs-uzfT5QV1xdqOIF8wItcRj0DTj-Mmy9baPTWxZWAZ3' +
    'w3F42uHvo-861qWujU5PN7Ln5kBwQU2g0r-hddmN-ncGI8ITXaOSEaUGO7PAJlEZC3Nr9hK_aYcDS0ki7-kC-mrPjjKZlxd2GoKe0KF4HFXuIlAlffkm26cB' +
    'U5mnFxqK3xomSpWGPmWRuM8Ytik_ol7BZARIj_LI6Elz2UaDUBRcjkqw1c6MYTyg';
  T_FORGED = 'eyJhbGciOiJSUzI1NiIsInR5cCI6ImF0K2p3dCIsImtpZCI6InIxIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQi' +
    'OiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDB9.1H1gy-d_1dz4-zvFb7iM2MSL8fGKTd2XlRWMGI6EsrS' +
    'tvqNMAVJeBTrAq23F11mKbiHT2YtmPiNjjARXoVYD98IYROOfH8hD93pEJ2tKizasVs83odyIPl4IaRi6W4Lsrn_LV27oprDAw-O2ZnqpdkERjwJ-twpPdVl' +
    '9c-JRn2rGwzhYmJHR6aE2n75PAfB0fuWOXw06R_fMK3epTu8xN-iHa9OZ8wZabWM_M4nSxk1bZEkiweS2L0T_caxow1DOtoWHJjMHrBdZ4s6BX1gboQoikrQ' +
    'y7PYi3bu8KR9D8wNlBfHjWQ11VplsohUj4UwpgCZewCznlQ6Tzf-lmsTxjw';
  T_NONE = 'eyJhbGciOiJub25lIn0.eyJpc3MiOiJodHRwczovL2xvZ2luLmV4YW1wbGUvcmVhbG1zL3dvcmsiLCJhdWQiOiJ3ZWF0aGVyIiwic3ViIjoidS0xIiwiaWF0' +
    'IjoxODAwMDAwMDAwLCJleHAiOjE4MDAwMDM2MDB9.AA';
var
  // Making a password takes a while
  GUsers: string;

function PartOf(const AJSON, APath: string): string;
var
  LValue: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AJSON);
  try
    Assert.IsNotNull(LValue, AJSON);
    Result := LValue.GetValue<string>(APath, '');
  finally
    LValue.Free;
  end;
end;

// A field of a query string
function FieldOf(const AURL, AName: string): string;
var
  LPart: string;
begin
  Result := '';
  for LPart in AURL.Substring(AURL.IndexOf('?') + 1).Split(['&']) do
    if LPart.StartsWith(AName + '=') then
      Result := Decoded(LPart.Substring(AName.Length + 1));
end;

{ TWhoService }

constructor TWhoService.Create;
begin
  inherited Create('Who', '1', '');
end;

function TWhoService.Who: string;
begin
  Result := '<' + UserName + '>';
end;

{ TTestUsers }

constructor TTestUsers.Create(const AFileName: string);
begin
  inherited;
  FRounds := 1000; // is enough for a test
end;

{ TTestSignIn }

function TTestSignIn.UnixNow: Int64;
begin
  Result := inherited + Later;
end;

function TTestSignIn.FetchProgram(const AURL: string): string;
begin
  Inc(Fetched);
  Result := Document;
end;

{ TMCPServerSignInTests }

procedure TMCPServerSignInTests.Setup;
var
  LUsers: TTestUsers;
begin
  FFolder := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName);
  TDirectory.CreateDirectory(FFolder);
  FLog := '';
  FSaved := '';
  FSignedIn := 0;
  FThreads := nil;
  FHttp := THTTPClient.Create;
  FHttp.HandleRedirects := False;
  if GUsers = '' then
  begin
    LUsers := TTestUsers.Create(TPath.Combine(FFolder, 'users.json'));
    try
      LUsers.SetPassword('Anna', PASSWORD);
    finally
      LUsers.Free;
    end;
    GUsers := TFile.ReadAllText(TPath.Combine(FFolder, 'users.json'));
  end
  else
    TFile.WriteAllText(TPath.Combine(FFolder, 'users.json'), GUsers);
  StartServer;
  FClientId := RegisterProgram('Tester <b>', LOCAL);
end;

procedure TMCPServerSignInTests.TearDown;
var
  LThread: TThread;
begin
  for LThread in FThreads do
  begin
    LThread.WaitFor;
    LThread.Free;
  end;
  FReply := nil;
  FreeAndNil(FServer);
  FreeAndNil(FHttp);
  TDirectory.Delete(FFolder, True);
end;

procedure TMCPServerSignInTests.StartServer(APort: Word);
begin
  FreeAndNil(FServer);
  FServer := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      Result := TWhoService.Create;
    end);
  FServer.Port := APort;
  FServer.OnLog :=
    procedure(AText: string)
    begin
      TMonitor.Enter(FHttp);
      try
        FLog := FLog + AText + #10;
      finally
        TMonitor.Exit(FHttp);
      end;
    end;
  FSignIn := TTestSignIn.Create(TTestUsers.Create(TPath.Combine(FFolder, 'users.json')), TPath.Combine(FFolder, 'signins.json'));
  FSignIn.Title := 'Test & server';
  FServer.SignIn := FSignIn;
  FServer.Start;
end;

function TMCPServerSignInTests.Origin: string;
begin
  Result := FServer.URL.Replace('/mcp', '');
end;

function TMCPServerSignInTests.Get(const AURL: string): string;
begin
  FReply := FHttp.Get(AURL);
  Result := FReply.ContentAsString;
end;

function TMCPServerSignInTests.Send(const AURL, ABody, AType, AOrigin: string): string;
var
  LBody: TStringStream;
  LHeaders: TNetHeaders;
begin
  LHeaders := [TNetHeader.Create('Content-Type', AType)];
  if AOrigin <> '' then
    LHeaders := LHeaders + [TNetHeader.Create('Origin', AOrigin)];
  LBody := TStringStream.Create(ABody, TEncoding.UTF8);
  try
    FReply := FHttp.Post(AURL, LBody, nil, LHeaders);
    Result := FReply.ContentAsString;
  finally
    LBody.Free;
  end;
end;

// Returns its id, or the error
function TMCPServerSignInTests.RegisterProgram(const AName, ARedirect: string): string;
var
  LObject: TJSONObject;
begin
  LObject := TJSONObject.Create;
  try
    LObject.AddPair('client_name', AName);
    LObject.AddPair('redirect_uris', TJSONArray.Create.Add(ARedirect));
    Result := Send(Origin + '/oauth/register', LObject.ToJSON, 'application/json');
  finally
    LObject.Free;
  end;
  if FReply.StatusCode = 201 then
    Result := PartOf(Result, 'client_id')
  else
    Result := PartOf(Result, 'error');
end;

// What a program puts in the address, with one thing changed
function TMCPServerSignInTests.Wish(const AChange, AValue: string): string;
var
  LFields: TArray<string>;
  I: Integer;
begin
  LFields := ['response_type', 'code', 'client_id', FClientId, 'redirect_uri', LOCAL, 'state', 's&1', 'resource', FServer.URL,
    'code_challenge', Base64URL(THashSHA2.GetHashBytes(VERIFIER)), 'code_challenge_method', 'S256'];
  for I := 0 to Length(LFields) div 2 - 1 do
    if LFields[2 * I] = AChange then
      LFields[2 * I + 1] := AValue;
  Result := FormOf(LFields);
end;

// Returns where the browser is sent, or the page
function TMCPServerSignInTests.FillIn(const AQuery, AName, APassword, AAction: string): string;
begin
  Result := Send(Origin + '/oauth/authorize', FormOf(['request', AQuery, 'name', AName, 'password', APassword, 'action', AAction]),
    'application/x-www-form-urlencoded', Origin);
  if FReply.StatusCode = 303 then
    Result := FReply.HeaderValue['Location'];
end;

function TMCPServerSignInTests.Code: string;
begin
  Result := FieldOf(FillIn(Wish, 'anna', PASSWORD), 'code');
  Assert.AreNotEqual('', Result);
end;

function TMCPServerSignInTests.Exchange(const ACode, AVerifier, AClient: string): string;
var
  LVerifier, LClient: string;
begin
  LVerifier := AVerifier;
  if LVerifier = '' then
    LVerifier := VERIFIER;
  LClient := AClient;
  if LClient = '' then
    LClient := FClientId;
  Result := Send(Origin + '/oauth/token', FormOf(['grant_type', 'authorization_code', 'code', ACode, 'redirect_uri', LOCAL,
    'client_id', LClient, 'code_verifier', LVerifier, 'resource', FServer.URL]));
end;

function TMCPServerSignInTests.Renew(const AToken: string): string;
begin
  Result := Send(Origin + '/oauth/token', FormOf(['grant_type', 'refresh_token', 'refresh_token', AToken, 'client_id', FClientId]));
end;

// What the tool says to somebody with this token, or the status
function TMCPServerSignInTests.Who(const AToken: string): string;
var
  LBody: TStringStream;
begin
  LBody := TStringStream.Create('{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"who"}}');
  try
    FReply := FHttp.Post(FServer.URL, LBody, nil, [TNetHeader.Create('Content-Type', 'application/json'),
      TNetHeader.Create('Authorization', 'Bearer ' + AToken)]);
  finally
    LBody.Free;
  end;
  if FReply.StatusCode = 200 then
    Result := PartOf(FReply.ContentAsString, 'result.content[0].text')
  else
    Result := FReply.StatusCode.ToString;
end;

// A browser with Anna before it
procedure TMCPServerSignInTests.VisitAsAnna(AURL: string);
var
  LThread: TThread;
begin
  Inc(FSignedIn);
  LThread := TThread.CreateAnonymousThread(
    procedure
    var
      LHttp: THTTPClient;
      LPage, LQuery, LLocation: string;
      LBody: TStringStream;
      LReply: IHTTPResponse;
    begin
      LHttp := THTTPClient.Create;
      try
        LHttp.HandleRedirects := False;
        LPage := LHttp.Get(AURL).ContentAsString;
        LQuery := LPage.Substring(LPage.IndexOf('name="request" value="') + 22);
        LQuery := TNetEncoding.HTML.Decode(LQuery.Substring(0, LQuery.IndexOf('"')));
        LBody := TStringStream.Create(FormOf(['request', LQuery, 'name', 'anna', 'password', PASSWORD, 'action', 'allow']));
        try
          LReply := LHttp.Post(AURL.Substring(0, AURL.IndexOf('?')), LBody, nil,
            [TNetHeader.Create('Content-Type', 'application/x-www-form-urlencoded')]);
          LLocation := LReply.HeaderValue['Location'];
        finally
          LBody.Free;
        end;
        LHttp.Get(LLocation);
      finally
        LHttp.Free;
      end;
    end);
  LThread.FreeOnTerminate := False;
  FThreads := FThreads + [LThread];
  LThread.Start;
end;

function TMCPServerSignInTests.OurClient: TMCPClient;
var
  LSigner: TMCPSignIn;
begin
  LSigner := TMCPSignIn.Create(FServer.URL);
  LSigner.Saved := FSaved;
  LSigner.WaitSeconds := 20;
  LSigner.OnSave :=
    procedure(AText: string)
    begin
      FSaved := AText;
    end;
  LSigner.OnOpenBrowser := VisitAsAnna;
  Result := TMCPClient.Create(TMCPHttpTransport.Create(FServer.URL, nil, nil, LSigner), 'Tester', '3');
  Result.TimeLimit := 30;
end;

procedure TMCPServerSignInTests.Our_Client_Signs_In;
var
  LClient: TMCPClient;
begin
  LClient := OurClient;
  try
    LClient.Open;
    Assert.AreEqual('<Anna>', LClient.CallTool('who').Text);
    // The token ends, and is renewed without the user
    FSignIn.Later := 2 * 3600;
    Assert.AreEqual('<Anna>', LClient.CallTool('who').Text);
  finally
    LClient.Free;
  end;
  // And so it is the next time
  FSignIn.Later := 24 * 3600;
  LClient := OurClient;
  try
    LClient.Open;
    Assert.AreEqual('<Anna>', LClient.CallTool('who').Text);
  finally
    LClient.Free;
  end;
  Assert.AreEqual(1, FSignedIn);
  Assert.Contains(FLog, 'Anna signed in from 127.0.0.1');
  Assert.DoesNotContain(FLog, PASSWORD);
end;

procedure TMCPServerSignInTests.Stranger_Is_Told_Where_To_Go;
begin
  Assert.AreEqual('401', Who('wrong'));
  Assert.AreEqual('Bearer error="invalid_token", resource_metadata="' + Origin +
    '/.well-known/oauth-protected-resource/mcp", scope="mcp"', FReply.HeaderValue['WWW-Authenticate']);
  Send(FServer.URL, '{"jsonrpc":"2.0","id":1,"method":"ping"}', 'application/json');
  Assert.AreEqual(401, FReply.StatusCode);
  Assert.DoesNotContain(FReply.HeaderValue['WWW-Authenticate'], 'error');
end;

procedure TMCPServerSignInTests.Server_Describes_Itself;
var
  LText, LPlace: string;
begin
  for LPlace in ['', '/mcp'] do
  begin
    LText := Get(Origin + '/.well-known/oauth-protected-resource' + LPlace);
    Assert.AreEqual(FServer.URL, PartOf(LText, 'resource'));
    Assert.AreEqual(Origin, PartOf(LText, 'authorization_servers[0]'));
  end;
  LText := Get(Origin + '/.well-known/oauth-authorization-server');
  Assert.AreEqual(Origin, PartOf(LText, 'issuer'));
  Assert.AreEqual('S256', PartOf(LText, 'code_challenge_methods_supported[0]'));
  Assert.AreEqual('true', PartOf(LText, 'authorization_response_iss_parameter_supported'));
  Get(Origin + '/.well-known/openid-configuration');
  Assert.AreEqual(404, FReply.StatusCode);
  Get(Origin + '/oauth/token');
  Assert.AreEqual(405, FReply.StatusCode);
end;

procedure TMCPServerSignInTests.Page_Says_Who_Asks;
var
  LPage: string;
begin
  LPage := Get(Origin + '/oauth/authorize?' + Wish);
  Assert.AreEqual(200, FReply.StatusCode);
  Assert.Contains(LPage, 'Tester &lt;b&gt;');
  Assert.DoesNotContain(LPage, '<b>');
  Assert.Contains(LPage, 'Test &amp; server');
  Assert.Contains(LPage, '127.0.0.1');
  Assert.Contains(LPage, 'only go on if you have just started it yourself');
  Assert.AreEqual('DENY', FReply.HeaderValue['X-Frame-Options']);
  Assert.Contains(FReply.HeaderValue['Content-Security-Policy'], 'frame-ancestors ''none''');
  Assert.AreEqual('no-store', FReply.HeaderValue['Cache-Control']);

  FClientId := RegisterProgram('Site', 'https://site.example/back');
  LPage := Get(Origin + '/oauth/authorize?' + Wish('redirect_uri', 'https://site.example/back'));
  Assert.Contains(LPage, '<strong>site.example</strong>');
end;

procedure TMCPServerSignInTests.Name_And_Password_Have_To_Be_Right;
var
  LPage: string;
begin
  LPage := FillIn(Wish, 'anna"><i>', PASSWORD);
  Assert.AreEqual(200, FReply.StatusCode);
  Assert.Contains(LPage, 'The name or the password is not right');
  Assert.DoesNotContain(LPage, '<i>');
  Assert.Contains(FillIn(Wish, 'anna', PASSWORD + ' '), 'The name or the password is not right');
  Assert.Contains(FillIn(Wish, 'anna', ''), 'The name or the password is not right');
  Assert.StartsWith(LOCAL + '?code=', FillIn(Wish, ' ANNA ', PASSWORD));
  Assert.AreEqual('s&1', FieldOf(FReply.HeaderValue['Location'], 'state'));
  Assert.AreEqual(Origin, FieldOf(FReply.HeaderValue['Location'], 'iss'));
end;

procedure TMCPServerSignInTests.Guessing_Is_Slowed_Down;
var
  I: Integer;
begin
  for I := 1 to 5 do
    Assert.Contains(FillIn(Wish, 'anna', 'wrong'), 'not right');
  // Nor does it tell that this one is right
  Assert.Contains(FillIn(Wish, 'Anna', PASSWORD), 'too many wrong passwords');
  Assert.AreEqual(200, FReply.StatusCode);
  FSignIn.Later := 31;
  Assert.Contains(FillIn(Wish, 'anna', 'wrong'), 'not right');
  FSignIn.Later := 31 + 40; // now it is a minute
  Assert.Contains(FillIn(Wish, 'anna', PASSWORD), 'too many wrong passwords');
  FSignIn.Later := 31 + 62;
  Assert.Contains(FillIn(Wish, 'anna', PASSWORD), 'code=');
end;

procedure TMCPServerSignInTests.User_Can_Cancel;
begin
  Assert.AreEqual(LOCAL + '?error=access_denied&state=s%261&iss=' + Encoded(Origin), FillIn(Wish, '', '', 'cancel'));
end;

procedure TMCPServerSignInTests.Unsafe_Requests_Are_Not_Sent_Back;
var
  LQuery: string;
begin
  for LQuery in [Wish('client_id', 'unknown'), Wish('client_id', FClientId + 'x'), Wish('client_id', 'x' + FClientId), Wish('client_id', ''),
    Wish('redirect_uri', 'https://evil.example/'), Wish('redirect_uri', ''), Wish('redirect_uri', LOCAL + '/more'),
    Wish('redirect_uri', LOCAL + '?a=b'), Wish('redirect_uri', 'http://127.0.0.1:5000@evil.example/callback'),
    Wish('redirect_uri', 'http://127.0.0.1.evil.example/callback'), Wish('redirect_uri', 'https://127.0.0.1:5000/callback'),
    Wish + '&redirect_uri=https://evil.example/', Wish + '&client_id=x', ''] do
  begin
    Get(Origin + '/oauth/authorize?' + LQuery);
    Assert.AreEqual(400, FReply.StatusCode, LQuery);
    Assert.AreEqual('', FReply.HeaderValue['Location'], LQuery);
    FillIn(LQuery, 'anna', PASSWORD); // the page was changed
    Assert.AreEqual(400, FReply.StatusCode, LQuery);
  end;
end;

procedure TMCPServerSignInTests.Wrong_Requests_Are_Sent_Back;

  procedure Check(const AError, AField, AValue: string);
  begin
    Get(Origin + '/oauth/authorize?' + Wish(AField, AValue));
    Assert.AreEqual(303, FReply.StatusCode, AField);
    Assert.StartsWith(LOCAL + '?', FReply.HeaderValue['Location']);
    Assert.AreEqual(AError, FieldOf(FReply.HeaderValue['Location'], 'error'));
    Assert.AreEqual('s&1', FieldOf(FReply.HeaderValue['Location'], 'state'));
    Assert.AreEqual(Origin, FieldOf(FReply.HeaderValue['Location'], 'iss'));
  end;

begin
  Check('unsupported_response_type', 'response_type', 'token');
  Check('invalid_request', 'code_challenge', '');
  Check('invalid_request', 'code_challenge_method', 'plain');
  Check('invalid_request', 'code_challenge_method', '');
  Check('invalid_target', 'resource', 'https://other.example/mcp');
  // Older clients do not know this
  Get(Origin + '/oauth/authorize?' + Wish('resource', ''));
  Assert.AreEqual(200, FReply.StatusCode);
end;

procedure TMCPServerSignInTests.Programs_Register_Safe_Addresses_Only;
var
  LURL: string;
begin
  for LURL in ['', 'http://site.example/', 'http://127.evil.example/', 'javascript:alert(1)', 'https://', 'file:///c:/x', 'app://x',
    'https://good.example@evil.example/', 'https://good.example\@evil.example/', 'https://site.example/#x', 'https://site.example/'#13#10'X: y',
    'https://site.example/a b', 'https://site.example/' + StringOfChar('a', 600)] do
    Assert.AreEqual('invalid_redirect_uri', RegisterProgram('x', LURL), LURL);
  for LURL in ['https://site.example/back?x=1', 'http://localhost:33/', 'http://[::1]/x', 'http://127.0.0.1/'] do
    Assert.IsTrue(RegisterProgram('x', LURL).Length > 60, LURL);
  Send(Origin + '/oauth/register', 'nonsense', 'application/json');
  Assert.AreEqual(400, FReply.StatusCode);
  Send(Origin + '/oauth/register', '[]', 'application/json');
  Assert.AreEqual(400, FReply.StatusCode);
end;

procedure TMCPServerSignInTests.Port_Of_A_Local_Program_May_Differ;
begin
  Assert.StartsWith('http://127.0.0.1:6001/callback?code=', FillIn(Wish('redirect_uri', 'http://127.0.0.1:6001/callback'), 'anna', PASSWORD));
  Get(Origin + '/oauth/authorize?' + Wish('redirect_uri', 'http://localhost:5000/callback'));
  Assert.AreEqual(400, FReply.StatusCode);
end;

procedure TMCPServerSignInTests.Code_Works_Once;
var
  LCode, LTokens: string;
begin
  LCode := Code;
  LTokens := Exchange(LCode);
  Assert.AreEqual(200, FReply.StatusCode, LTokens);
  Assert.AreEqual('no-store', FReply.HeaderValue['Cache-Control']);
  Assert.AreEqual('3600', PartOf(LTokens, 'expires_in'));
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
  Assert.AreEqual('401', Who(PartOf(LTokens, 'refresh_token')), 'is for renewing only');
  Assert.AreEqual('401', Who(LCode));
  // Two have it, so one is a thief
  Assert.AreEqual('invalid_grant', PartOf(Exchange(LCode), 'error'));
  Assert.AreEqual('401', Who(PartOf(LTokens, 'access_token')));
  Assert.AreEqual('invalid_grant', PartOf(Renew(PartOf(LTokens, 'refresh_token')), 'error'));
end;

procedure TMCPServerSignInTests.Code_Is_For_One_Program;
var
  LCode: string;
begin
  LCode := Code;
  Assert.AreEqual('invalid_grant', PartOf(Exchange(LCode, StringOfChar('x', 43)), 'error'));
  Assert.AreEqual('invalid_grant', PartOf(Exchange(LCode), 'error'), 'no second try');
  LCode := Code;
  Assert.AreEqual('invalid_grant', PartOf(Exchange(LCode, '', RegisterProgram('Other', LOCAL)), 'error'));
  Assert.AreEqual('invalid_client', PartOf(Exchange(Code, '', 'nobody'), 'error'));
  Assert.AreEqual(401, FReply.StatusCode);
  Assert.AreEqual('unsupported_grant_type', PartOf(Send(Origin + '/oauth/token', 'grant_type=password'), 'error'));
  Assert.AreEqual('invalid_request', PartOf(Send(Origin + '/oauth/token', 'grant_type=a&grant_type=b'), 'error'));
end;

procedure TMCPServerSignInTests.Old_Refresh_Token_Ends_It;
var
  LOld, LNew: string;
begin
  LOld := Exchange(Code);
  LNew := Renew(PartOf(LOld, 'refresh_token'));
  Assert.AreEqual('<Anna>', Who(PartOf(LNew, 'access_token')));
  Assert.AreEqual('401', Who(PartOf(LOld, 'access_token')));
  Assert.AreEqual('invalid_grant', PartOf(Renew(PartOf(LOld, 'refresh_token')), 'error'));
  Assert.AreEqual('401', Who(PartOf(LNew, 'access_token')));
  Assert.AreEqual('invalid_grant', PartOf(Renew(PartOf(LNew, 'refresh_token')), 'error'));
end;

procedure TMCPServerSignInTests.Everything_Has_An_End;
var
  LCode, LTokens: string;
begin
  LCode := Code;
  FSignIn.Later := 121;
  Assert.AreEqual('invalid_grant', PartOf(Exchange(LCode), 'error'));
  LTokens := Exchange(Code);
  FSignIn.Later := 121 + 3590;
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
  FSignIn.Later := 121 + 3601;
  Assert.AreEqual('401', Who(PartOf(LTokens, 'access_token')));
  LTokens := Renew(PartOf(LTokens, 'refresh_token'));
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
  FSignIn.Later := FSignIn.Later + 31 * 24 * 3600;
  Assert.AreEqual('invalid_grant', PartOf(Renew(PartOf(LTokens, 'refresh_token')), 'error'));
end;

procedure TMCPServerSignInTests.Removed_User_Is_Out_At_Once;
var
  LTokens, LOther: string;
begin
  LTokens := Exchange(Code);
  FSignIn.Users.SetPassword('anna', 'another password');
  Assert.AreEqual('401', Who(PartOf(LTokens, 'access_token')), 'has another password');
  LOther := Exchange(FieldOf(FillIn(Wish, 'anna', 'another password'), 'code'));
  Assert.AreEqual('<anna>', Who(PartOf(LOther, 'access_token')));
  FSignIn.SignOut('ANNA');
  Assert.AreEqual('401', Who(PartOf(LOther, 'access_token')));
  LOther := Exchange(FieldOf(FillIn(Wish, 'anna', 'another password'), 'code'));
  Assert.IsTrue(FSignIn.Users.Remove('Anna'));
  Assert.IsFalse(FSignIn.Users.Remove('Anna'));
  Assert.AreEqual('401', Who(PartOf(LOther, 'access_token')));
  Assert.AreEqual('invalid_grant', PartOf(Renew(PartOf(LOther, 'refresh_token')), 'error'));
end;

procedure TMCPServerSignInTests.Another_Program_Changes_The_Users;
var
  LUsers: TMCPUsers;
  LTokens: string;
begin
  LTokens := Exchange(Code);
  LUsers := TMCPUsers.Create(TPath.Combine(FFolder, 'users.json'));
  try
    LUsers.SetPassword('bert', PASSWORD);
    Assert.Contains(FillIn(Wish, 'bert', PASSWORD), 'code=');
    Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
    LUsers.Remove('anna');
    Assert.AreEqual('401', Who(PartOf(LTokens, 'access_token')));
    Assert.WillRaiseWithMessageRegex(procedure begin LUsers.SetPassword('carl', 'short') end, EMCPSignInError, '10 characters');
  finally
    LUsers.Free;
  end;
end;

procedure TMCPServerSignInTests.Restart_Keeps_Who_Is_Signed_In;
var
  LTokens: string;
  LPort: Word;
begin
  LTokens := Exchange(Code);
  LPort := Origin.Split([':'])[2].ToInteger;
  StartServer(LPort);
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
  LTokens := Renew(PartOf(LTokens, 'refresh_token'));
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
  Assert.Contains(FillIn(Wish, 'anna', PASSWORD), 'code=', 'the program is still known');
end;

procedure TMCPServerSignInTests.Files_Have_No_Secrets;
var
  LTokens, LText, LName, LPart: string;
begin
  FSignIn.Users.SetPassword('bert', PASSWORD); // writes the file
  LTokens := Exchange(Code);
  LText := TFile.ReadAllText(TPath.Combine(FFolder, 'users.json')) + TFile.ReadAllText(TPath.Combine(FFolder, 'signins.json'));
  Assert.Contains(LText, 'Anna');
  Assert.DoesNotContain(LText, PASSWORD);
  for LName in ['access_token', 'refresh_token'] do
  begin
    LPart := PartOf(LTokens, LName).Split(['.'])[1];
    Assert.DoesNotContain(LText, LPart);
  end;
  {$IFDEF POSIX}
  for LName in ['users.json', 'signins.json'] do
    Assert.IsTrue(TFile.GetAttributes(TPath.Combine(FFolder, LName)) * [TFileAttribute.faGroupRead, TFileAttribute.faOthersRead] = [], LName);
  {$ENDIF}
end;

procedure TMCPServerSignInTests.Damaged_Files_Are_Not_Replaced;
var
  LName: string;
begin
  FreeAndNil(FServer);
  for LName in ['users.json', 'signins.json'] do
  begin
    TFile.WriteAllText(TPath.Combine(FFolder, 'users.json'), GUsers);
    TFile.WriteAllText(TPath.Combine(FFolder, LName), '{"users":[{"name":"x"}]');
    Assert.WillRaiseWithMessageRegex(procedure begin StartServer end, EMCPSignInError, 'damaged');
    Assert.AreEqual('{"users":[{"name":"x"}]', TFile.ReadAllText(TPath.Combine(FFolder, LName)));
  end;
end;

procedure TMCPServerSignInTests.Program_Described_On_The_Web;
const
  URL = 'https://program.example/client.json';
var
  LTokens: string;
begin
  FClientId := URL;
  FSignIn.Document := '{"client_id":"' + URL + '","client_name":"Webby","redirect_uris":["' + LOCAL + '"]}';
  Assert.Contains(Get(Origin + '/oauth/authorize?' + Wish), 'described by program.example');
  Assert.AreEqual('<Anna>', Who(PartOf(Exchange(Code), 'access_token')));
  Assert.AreEqual(1, FSignIn.Fetched, 'it is remembered');
  // Its site may be away when it renews
  LTokens := Exchange(Code);
  FSignIn.Later := 3600;
  LTokens := Renew(PartOf(LTokens, 'refresh_token'));
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
  Assert.AreEqual(1, FSignIn.Fetched);
  FSignIn.Later := 0;

  // Somebody else's
  FClientId := 'https://thief.example/client.json';
  Get(Origin + '/oauth/authorize?' + Wish);
  Assert.AreEqual(400, FReply.StatusCode);
  Get(Origin + '/oauth/authorize?' + Wish);
  Assert.AreEqual(2, FSignIn.Fetched, 'so is a failure, for a while');
  FSignIn.ProgramsFromWeb := False;
  FClientId := URL;
  Get(Origin + '/oauth/authorize?' + Wish);
  Assert.AreEqual(400, FReply.StatusCode);
end;

procedure TMCPServerSignInTests.Private_Addresses_Are_Not_Read;
var
  LURL: string;
begin
  for LURL in ['https://localhost/c.json', 'https://127.0.0.1/c.json', 'https://192.168.1.1/c.json', 'https://[::1]/c.json', 'https://2130706433/c',
    'https://router/c.json', 'https://a.local/c.json', 'https://x.example:8443/c.json', 'https://x.example', 'https://x.example/',
    'https://u@x.example/c.json', 'https://x.example/c?a=b', 'https://x.internal/c'] do
  begin
    Get(Origin + '/oauth/authorize?' + Wish('client_id', LURL));
    Assert.AreEqual(400, FReply.StatusCode, LURL);
  end;
  Assert.AreEqual(0, FSignIn.Fetched);
end;

procedure TMCPServerSignInTests.Pages_Of_Others_Are_Refused;
begin
  Send(Origin + '/oauth/authorize', FormOf(['request', Wish, 'name', 'anna', 'password', PASSWORD]),
    'application/x-www-form-urlencoded', 'https://evil.example');
  Assert.AreEqual(403, FReply.StatusCode);
  Send(Origin + '/oauth/authorize', FormOf(['request', Wish, 'name', 'anna', 'password', PASSWORD]),
    'application/x-www-form-urlencoded', 'null');
  Assert.AreEqual(403, FReply.StatusCode);
end;

procedure TMCPServerSignInTests.Key_Works_Beside_It;
begin
  FServer.Key := 'the key of a script';
  Assert.AreEqual('<>', Who('the key of a script'));
  Assert.AreEqual('<Anna>', Who(PartOf(Exchange(Code), 'access_token')));
  Assert.AreEqual('401', Who('the key of a scripx'));
end;

procedure TMCPServerSignInTests.Network_Needs_Https;
var
  LURL: string;
begin
  FServer.Stop;
  FServer.Address := '0.0.0.0';
  Assert.WillRaiseWithMessageRegex(procedure begin FServer.Start end, EMCPServerError, 'needs PublicURL');
  FServer.Address := '127.0.0.1';
  for LURL in ['http://mcp.example.com', 'mcp.example.com', 'https://mcp.example.com/mcp', 'https://'] do
  begin
    FServer.PublicURL := LURL;
    Assert.WillRaise(procedure begin FServer.Start end, EMCPServerError, LURL);
  end;
  FServer.PublicURL := 'https://MCP.example.com/';
  FServer.Start;
  Assert.AreEqual('https://mcp.example.com/mcp', PartOf(Get(Origin + '/.well-known/oauth-protected-resource'), 'resource'));
end;

procedure TMCPServerSignInTests.Guessing_Elsewhere_Does_Not_Lock_Her_Out;

  function From(const AAddress, AName, APassword: string): string;
  var
    LBody: TStringStream;
  begin
    LBody := TStringStream.Create(FormOf(['request', Wish, 'name', AName, 'password', APassword]));
    try
      FReply := FHttp.Post(Origin + '/oauth/authorize', LBody, nil, [TNetHeader.Create('X-Forwarded-For', AAddress),
        TNetHeader.Create('Content-Type', 'application/x-www-form-urlencoded')]);
      Result := FReply.ContentAsString + FReply.HeaderValue['Location'];
    finally
      LBody.Free;
    end;
  end;

var
  I: Integer;
begin
  for I := 1 to 5 do // what comes first is from the stranger himself
    Assert.Contains(From(I.ToString + '.1.1.1, 9.9.9.9', 'anna', 'wrong'), 'not right');
  Assert.Contains(From('9.9.9.9', 'anna', PASSWORD), 'too many wrong');
  Assert.Contains(FLog, 'from 9.9.9.9');
  Assert.Contains(From('8.8.8.8', 'anna', PASSWORD), 'code=');
  // From everywhere, there is an end as well
  for I := 1 to 50 do
    Assert.Contains(From('7.7.7.' + I.ToString, 'anna', 'wrong'), 'not right');
  Assert.Contains(From('8.8.8.8', 'anna', PASSWORD), 'too many wrong');
  // Passwords that cannot be right cost nothing, and do not count
  for I := 1 to 6 do
    Assert.Contains(From('6.6.6.6', 'bert', StringOfChar('x', 1001)), 'not right');
  Assert.Contains(From('6.6.6.6', 'bert', 'wrong'), 'not right');
end;

procedure TMCPServerSignInTests.Endless_Forms_Are_Refused;
var
  LBuilder: TStringBuilder;
  I: Integer;
  LWatch: TStopwatch;
begin
  LBuilder := TStringBuilder.Create;
  try
    for I := 1 to 7000 do
      LBuilder.Append('a').Append(I).Append('=1&');
    LWatch := TStopwatch.StartNew;
    Assert.AreEqual('invalid_request', PartOf(Send(Origin + '/oauth/token', LBuilder.ToString), 'error'));
    Assert.IsTrue(LWatch.ElapsedMilliseconds < 500);
  finally
    LBuilder.Free;
  end;
end;

procedure TMCPServerSignInTests.Nobody_Is_Led_To_A_Site_Unasked;
var
  LPage: string;
begin
  FClientId := RegisterProgram('Site', 'https://evil.example/');
  LPage := Get(Origin + '/oauth/authorize?' + Wish('redirect_uri', 'https://evil.example/').Replace('response_type=code', 'response_type=x'));
  Assert.AreEqual(400, FReply.StatusCode);
  Assert.AreEqual('', FReply.HeaderValue['Location']);
  Assert.Contains(LPage, 'href="https://evil.example/?error=unsupported_response_type&amp;');
  Assert.Contains(LPage, 'Back to evil.example');
end;

procedure TMCPServerSignInTests.Path_May_Be_Short;
begin
  FServer.Stop;
  FServer.Path := '/';
  FServer.Start;
  Assert.AreEqual(FServer.URL, PartOf(Get(FServer.URL + '.well-known/oauth-protected-resource'), 'resource'));
  Get(FServer.URL + 'oauth/authorize?' + Wish);
  Assert.AreEqual(200, FReply.StatusCode);
  FServer.Stop;
  FServer.Path := '/mcp/';
  FServer.Start;
  Assert.AreEqual(FServer.URL, PartOf(Get(FServer.URL.Replace('/mcp/', '/.well-known/oauth-protected-resource/mcp/')), 'resource'));
end;

procedure TMCPServerSignInTests.Users_File_May_Be_Away_For_A_Moment;
var
  LTokens, LName: string;
begin
  LTokens := Exchange(Code);
  LName := TPath.Combine(FFolder, 'users.json');
  TFile.Move(LName, LName + '.x');
  Assert.AreEqual('500', Who(PartOf(LTokens, 'access_token')));
  TFile.Move(LName + '.x', LName);
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
end;

procedure TMCPServerSignInTests.Failed_Save_Ends_Nothing;
{$IFDEF MSWINDOWS}
var
  LTokens: string;
  LFile: TFileStream;
begin
  LTokens := Exchange(Code);
  LFile := TFileStream.Create(TPath.Combine(FFolder, 'signins.json'), fmOpenRead or fmShareDenyNone);
  try
    Renew(PartOf(LTokens, 'refresh_token'));
    Assert.AreEqual(500, FReply.StatusCode);
  finally
    LFile.Free;
  end;
  LTokens := Renew(PartOf(LTokens, 'refresh_token'));
  Assert.AreEqual('<Anna>', Who(PartOf(LTokens, 'access_token')));
end;
{$ELSE}
begin
  Assert.Pass; // an open file does not prevent it
end;
{$ENDIF}

{ TTestExternal }

function TTestExternal.Fetch(const AURL: string): string;
begin
  Inc(Fetched);
  Places := Places + AURL + #10;
  if Down then
    raise Exception.Create('nobody answers');
  if AURL = 'https://login.example/realms/work/.well-known/openid-configuration' then
    Result := '{"issuer":"https://login.example/realms/work","jwks_uri":"https://login.example/keys"}'
  else if AURL = 'https://login.example/keys' then
    Result := '{"keys":[' + Keys + ']}'
  else
    Result := '';
end;

function TTestExternal.UnixNow: Int64;
begin
  Result := Time;
end;

{ TMCPExternalSignInTests }

procedure TMCPExternalSignInTests.Setup;
begin
  FSignIn := TTestExternal.Create('https://login.example/realms/work', 'weather');
  FSignIn.Time := 1800000100;
  FSignIn.Keys := '{"kty":"oct","k":"AAAA"},5,' + K_RSA + ',' + K_EC;
end;

procedure TMCPExternalSignInTests.TearDown;
begin
  FreeAndNil(FSignIn);
end;

procedure TMCPExternalSignInTests.Check(AExpected: TMCPTokenResult; const AToken, AWhat: string);
var
  LUser: string;
begin
  Assert.AreEqual(Ord(AExpected), Ord(FSignIn.CheckToken(AToken, LUser)), AWhat);
  if AExpected = tokenGood then
    Assert.AreEqual('u-1', LUser)
  else
    Assert.AreEqual('', LUser);
end;

procedure TMCPExternalSignInTests.Known_Hashes;
begin
  // The usual samples for PBKDF2 with HMAC-SHA256
  Assert.AreEqual('120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b',
    THash.DigestAsString(PasswordHash('password', TEncoding.UTF8.GetBytes('salt'), 1)).ToLower);
  Assert.AreEqual('c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a',
    THash.DigestAsString(PasswordHash('password', TEncoding.UTF8.GetBytes('salt'), 4096)).ToLower);
  Assert.AreEqual(32, Integer(Length(RandomBytes(32))));
  Assert.IsFalse(SameBytes(RandomBytes(32), RandomBytes(32)));
end;

procedure TMCPExternalSignInTests.Good_Tokens;
begin
  Check(tokenGood, T_RSA);
  Check(tokenGood, T_EC);
  Check(tokenGood, T_NOKID);
  Assert.AreEqual(4, FSignIn.Fetched, 'the keys are read once');
end;

procedure TMCPExternalSignInTests.Bad_Tokens;
begin
  Check(tokenWrong, T_AUD, 'for another server');
  Check(tokenWrong, T_ISS, 'of another service');
  Check(tokenWrong, T_ID, 'an ID token');
  Check(tokenWrong, T_NOEXP, 'without an end');
  Check(tokenWrong, T_CRIT, 'something that we do not know');
  Check(tokenWrong, T_FORGED, 'another key');
  Check(tokenWrong, T_NONE, 'not signed');
  Check(tokenWrong, '', 'nothing');
  Check(tokenWrong, 'a.b.c');
  Check(tokenWrong, '..');
  Check(tokenWrong, 'e30.e30.e30');
  Check(tokenWrong, StringOfChar('a', 20000));
end;

procedure TMCPExternalSignInTests.Changed_Tokens;
var
  LParts: TArray<string>;
  LText: string;
begin
  Check(tokenGood, T_RSA);
  for LText in [T_RSA, T_EC] do
  begin
    LParts := LText.Split(['.']);
    Check(tokenWrong, LParts[0] + '.' + LParts[1] + '.', 'no signature');
    Check(tokenWrong, LParts[0] + '.' + LParts[1] + '.' + LParts[2].Substring(4), 'part of it');
    Check(tokenWrong, LParts[0] + '.' + LParts[1] + '.AAAA' + LParts[2].Substring(4), 'another signature');
    Check(tokenWrong, LParts[0] + '.' + T_NOKID.Split(['.'])[1] + '.' + LParts[2], 'other contents');
  end;
  // With the public key as the secret, as some have fallen for
  LText := Base64URL(TEncoding.UTF8.GetBytes('{"alg":"HS256","kid":"r1"}')) + '.' + T_RSA.Split(['.'])[1];
  Check(tokenWrong, LText + '.' + Base64URL(THashSHA2.GetHMACAsBytes(TEncoding.UTF8.GetBytes(LText), TEncoding.UTF8.GetBytes(K_RSA))));
end;

procedure TMCPExternalSignInTests.Times_Count;
begin
  Check(tokenWrong, T_LATER, 'not yet');
  FSignIn.Time := 1800003050;
  Check(tokenGood, T_LATER);
  FSignIn.Time := 1800003650; // clocks differ
  Check(tokenGood, T_RSA);
  FSignIn.Time := 1800003700;
  Check(tokenWrong, T_RSA);
end;

procedure TMCPExternalSignInTests.Permissions_Count;
begin
  FSignIn.RequiredScope := 'weather.read';
  Check(tokenGood, T_RSA);
  Check(tokenGood, T_EC);
  Check(tokenLacksScope, T_NOKID);
  FSignIn.RequiredScope := 'weather.read weather.write';
  Check(tokenLacksScope, T_RSA);
  FSignIn.RequiredScope := 'weather';
  Check(tokenLacksScope, T_RSA);
  Assert.Contains(FSignIn.Challenge(tokenLacksScope, True), 'error="insufficient_scope"');
  Assert.Contains(FSignIn.Challenge(tokenLacksScope, True), 'scope="weather"');
end;

procedure TMCPExternalSignInTests.Program_Has_The_Last_Word;
begin
  FSignIn.OnAllow :=
    function(AUser: string; AClaims: TJSONObject): Boolean
    begin
      Result := (AUser = 'u-1') and Assigned(AClaims.GetValue('email'));
    end;
  Check(tokenGood, T_RSA);
  Check(tokenLacksScope, T_EC);
end;

procedure TMCPExternalSignInTests.Another_Name_Of_The_User;
var
  LUser: string;
begin
  FSignIn.UserClaim := 'email';
  Assert.AreEqual(Ord(tokenGood), Ord(FSignIn.CheckToken(T_RSA, LUser)));
  Assert.AreEqual('anna@x.example', LUser);
  Check(tokenWrong, T_EC, 'does not say');
end;

procedure TMCPExternalSignInTests.Service_Changes_Its_Key;
begin
  Check(tokenGood, T_RSA);
  FSignIn.Keys := K_RSA2;
  Check(tokenWrong, T_NEW, 'not read again so soon');
  Check(tokenWrong, T_NEW);
  Assert.AreEqual(4, FSignIn.Fetched);
  FSignIn.Time := FSignIn.Time + 31;
  Check(tokenGood, T_NEW);
  Assert.AreEqual(5, FSignIn.Fetched);
  Check(tokenWrong, T_RSA, 'the old key has gone');
end;

procedure TMCPExternalSignInTests.Service_Is_Down;
begin
  FSignIn.Down := True;
  Assert.WillRaise(procedure begin Check(tokenWrong, T_RSA) end, EMCPSignInError);
  Assert.WillRaise(procedure begin Check(tokenWrong, T_RSA) end, EMCPSignInError);
  Assert.AreEqual(1, FSignIn.Fetched);
  FSignIn.Down := False;
  FSignIn.Time := FSignIn.Time + 31;
  Check(tokenGood, T_RSA);
  // What is known does for a while
  FSignIn.Down := True;
  FSignIn.Time := FSignIn.Time + 3400;
  Check(tokenGood, T_RSA);
end;

procedure TMCPExternalSignInTests.Description_Of_Another_Is_Refused;
begin
  FreeAndNil(FSignIn);
  FSignIn := TTestExternal.Create('https://login.example/realms/work/', 'weather'); // is not how it calls itself
  FSignIn.Time := 1800000100;
  FSignIn.Keys := K_RSA;
  Assert.WillRaise(procedure begin Check(tokenWrong, T_RSA) end, EMCPSignInError);
  Assert.WillRaise(procedure begin TMCPExternalSignIn.Create('http://login.example').Free end, EMCPSignInError);
end;

procedure TMCPExternalSignInTests.Server_Uses_It;
var
  LServer: TMCPHttpServer;
  LHttp: THTTPClient;
  LReply: IHTTPResponse;

  function Ask(const AToken: string): Integer;
  var
    LBody: TStringStream;
  begin
    LBody := TStringStream.Create('{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"who"}}');
    try
      LReply := LHttp.Post(LServer.URL, LBody, nil, [TNetHeader.Create('Content-Type', 'application/json'),
        TNetHeader.Create('Authorization', 'Bearer ' + AToken)]);
      Result := LReply.StatusCode;
    finally
      LBody.Free;
    end;
  end;

var
  LText: string;
begin
  LHttp := THTTPClient.Create;
  LServer := TMCPHttpServer.Create(
    function: TMCPBaseService
    begin
      Result := TWhoService.Create;
    end);
  try
    FSignIn.RequiredScope := 'weather.read';
    LServer.SignIn := FSignIn;
    LServer.Start;
    LText := LHttp.Get(LServer.URL.Replace('/mcp', '/.well-known/oauth-protected-resource/mcp')).ContentAsString;
    Assert.AreEqual('https://login.example/realms/work', PartOf(LText, 'authorization_servers[0]'));
    Assert.AreEqual('weather.read', PartOf(LText, 'scopes_supported[0]'));
    Assert.AreEqual(404, LHttp.Get(LServer.URL.Replace('/mcp', '/oauth/authorize')).StatusCode);
    Assert.AreEqual(200, Ask(T_RSA));
    Assert.Contains(LReply.ContentAsString, '<u-1>');
    Assert.AreEqual(401, Ask(T_AUD));
    Assert.AreEqual(403, Ask(T_NOKID));
    Assert.Contains(LReply.HeaderValue['WWW-Authenticate'], 'insufficient_scope');
    // Without the keys nobody gets in
    FSignIn.Down := True;
    FSignIn.Time := FSignIn.Time + 25 * 3600;
    Assert.AreEqual(500, Ask(T_RSA));
    Assert.DoesNotContain(LReply.ContentAsString, 'keys');
  finally
    LServer.Free; // and FSignIn
    FSignIn := nil;
    LReply := nil;
    LHttp.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPServerSignInTests);
  TDUnitX.RegisterTestFixture(TMCPExternalSignInTests);

end.
