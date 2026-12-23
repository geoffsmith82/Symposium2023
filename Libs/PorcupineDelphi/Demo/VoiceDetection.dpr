program VoiceDetection;

uses
  Vcl.Forms,
  frmVoiceDetection in 'frmVoiceDetection.pas' {VoiceDetectionForm},
  Picovoice in '..\Picovoice.pas',
  Pv_Porcupine in '..\Pv_Porcupine.pas',
  Pv_Recorder in '..\Pv_Recorder.pas',
  ApiKeyStore in '..\..\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\..\ApiKeyStore\ApiKeyStore.Windows.pas',
  uAPIKeyNameList in '..\..\ApiKeyStore\uAPIKeyNameList.pas',
  frmApiKeyStore in '..\..\ApiKeyStore\frmApiKeyStore.pas' {frmApiKeyStores};

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TVoiceDetectionForm, VoiceDetectionForm);
  Application.Run;
end.
