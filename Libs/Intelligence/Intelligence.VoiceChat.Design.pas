unit Intelligence.VoiceChat.Design;

// Design-time registration for TIntelligenceVoiceChat and
// TIntelligenceLiveSpeechToText. Lives only in the
// dclIntelligenceVoiceChat design package - never link into applications.

interface

uses
  System.Classes,
  DesignIntf,
  DesignEditors;

type
  // Lists what can be chosen; anything else can still be typed. No network or
  // key-store access at design time.
  TVoiceChatListProperty = class(TStringProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

  // The same for TIntelligenceLiveSpeechToText
  TLiveSpeechListProperty = class(TStringProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

  // Adds the units that a form with the component needs: the types of its
  // events, and the providers for its connection
  TVoiceChatSelectionEditor = class(TSelectionEditor)
  public
    procedure RequiresUnits(Proc: TGetStrProc); override;
  end;

  TLiveSpeechSelectionEditor = class(TSelectionEditor)
  public
    procedure RequiresUnits(Proc: TGetStrProc); override;
  end;

procedure Register;

implementation

uses
  Intelligence.LiveSpeechToText,
  Intelligence.VoiceChat;

{ TVoiceChatListProperty }

function TVoiceChatListProperty.GetAttributes: TPropertyAttributes;
begin
  Result := [paValueList, paMultiSelect];
end;

procedure TVoiceChatListProperty.GetValues(Proc: TGetStrProc);
var
  LChat: TIntelligenceVoiceChat;
  LSupported: Boolean;
  LList: TStringList;
  LItem: string;
begin
  LChat := GetComponent(0) as TIntelligenceVoiceChat;
  LList := TStringList.Create;
  try
    LSupported := LChat.SupportsVoiceChat;
    if GetName = 'Microphone' then
      TIntelligenceVoiceChat.GetMicrophones(LList)
    else if LSupported and (GetName = 'Model') then
      LChat.GetModels(LList)
    else if LSupported and (GetName = 'Voice') then
      LChat.GetVoices(LList);
    for LItem in LList do
      Proc(LItem);
  finally
    LList.Free;
  end;
end;

{ TLiveSpeechListProperty }

function TLiveSpeechListProperty.GetAttributes: TPropertyAttributes;
begin
  Result := [paValueList, paMultiSelect];
end;

procedure TLiveSpeechListProperty.GetValues(Proc: TGetStrProc);
var
  LSpeech: TIntelligenceLiveSpeechToText;
  LList: TStringList;
  LItem: string;
begin
  LSpeech := GetComponent(0) as TIntelligenceLiveSpeechToText;
  LList := TStringList.Create;
  try
    if GetName = 'Microphone' then
      TIntelligenceLiveSpeechToText.GetMicrophones(LList)
    else if LSpeech.SupportsLiveSpeech then
      LSpeech.GetModels(LList);
    for LItem in LList do
      Proc(LItem);
  finally
    LList.Free;
  end;
end;

{ TLiveSpeechSelectionEditor }

procedure TLiveSpeechSelectionEditor.RequiresUnits(Proc: TGetStrProc);
begin
  inherited;
  Proc('Intelligence.Connection');
  Proc('Intelligence.Providers.Builtin');
end;

{ TVoiceChatSelectionEditor }

procedure TVoiceChatSelectionEditor.RequiresUnits(Proc: TGetStrProc);
begin
  inherited;
  Proc('uVoiceChat');
  Proc('Intelligence.Connection');
  Proc('Intelligence.Providers.Builtin');
end;

procedure Register;
begin
  RegisterComponents('Intelligence', [TIntelligenceVoiceChat]);
  RegisterPropertyEditor(TypeInfo(string), TIntelligenceVoiceChat, 'Model', TVoiceChatListProperty);
  RegisterPropertyEditor(TypeInfo(string), TIntelligenceVoiceChat, 'Voice', TVoiceChatListProperty);
  RegisterPropertyEditor(TypeInfo(string), TIntelligenceVoiceChat, 'Microphone', TVoiceChatListProperty);
  RegisterSelectionEditor(TIntelligenceVoiceChat, TVoiceChatSelectionEditor);

  RegisterComponents('Intelligence', [TIntelligenceLiveSpeechToText]);
  RegisterPropertyEditor(TypeInfo(string), TIntelligenceLiveSpeechToText, 'Model', TLiveSpeechListProperty);
  RegisterPropertyEditor(TypeInfo(string), TIntelligenceLiveSpeechToText, 'Microphone', TLiveSpeechListProperty);
  RegisterSelectionEditor(TIntelligenceLiveSpeechToText, TLiveSpeechSelectionEditor);
end;

end.
