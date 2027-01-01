unit Intelligence.Design;

// Design-time registration for the Intelligence components: palette page,
// component icons (IntelligenceComponents.dcr) and a dropdown property editor
// for TIntelligenceConnection.Provider. Lives only in the
// dclIntelligenceComponents design package - never link into applications.

interface

uses
  System.Classes,
  DesignIntf,
  DesignEditors;

type
  // Dropdown of registered provider names, like TFDConnection.DriverName.
  // Purely in-memory - no network or key-store access at design time.
  TIntelligenceProviderProperty = class(TStringProperty)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

procedure Register;

implementation

uses
  Intelligence.Providers,
  Intelligence.Providers.Builtin,
  Intelligence.Connection,
  Intelligence.Chat,
  Intelligence.Embeddings,
  Intelligence.Images,
  Intelligence.Speech,
  Intelligence.MCP;

{ TIntelligenceProviderProperty }

function TIntelligenceProviderProperty.GetAttributes: TPropertyAttributes;
begin
  Result := [paValueList, paSortList];
end;

procedure TIntelligenceProviderProperty.GetValues(Proc: TGetStrProc);
var
  LName: string;
begin
  for LName in TIntelligenceProviders.ProviderNames do
    Proc(LName);
end;

procedure Register;
begin
  // With runtime packages a unit's initialization only runs if the unit is
  // referenced - nothing in the IDE uses Intelligence.Providers.Builtin, so
  // register the shipped providers explicitly (idempotent) or the Provider
  // dropdown would be empty.
  RegisterBuiltInProviders;
  RegisterComponents('Intelligence',
    [TIntelligenceConnection, TIntelligenceChat, TIntelligenceEmbeddings,
     TIntelligenceImageGen, TIntelligenceTextToSpeech, TIntelligenceSpeechToText,
     TIntelligenceMCPServer]);
  RegisterPropertyEditor(TypeInfo(string), TIntelligenceConnection, 'Provider',
    TIntelligenceProviderProperty);
end;

end.
