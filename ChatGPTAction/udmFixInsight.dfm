object dmFixInsight: TdmFixInsight
  OnCreate = DataModuleCreate
  OnDestroy = DataModuleDestroy
  Height = 1200
  Width = 1600
  PixelsPerInch = 240
  object DosCommand: TDosCommand
    CommandLine = 'dcc32 -B  -NS"Vcl;System;Winapi" AITest3.dpr'
    CurrentDir = 'D:\Programming\ChatGPTAction\Projects\AITest3'
    InputToOutput = False
    MaxTimeAfterBeginning = 0
    MaxTimeAfterLastOutput = 0
    Left = 200
    Top = 120
  end
end
