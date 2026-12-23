object dmCompiler: TdmCompiler
  OnCreate = DataModuleCreate
  OnDestroy = DataModuleDestroy
  Height = 643
  Width = 893
  PixelsPerInch = 240
  object DosCommand: TDosCommand
    CommandLine = 'dcc32 -B  -NS"Vcl;System;Winapi" AITest3.dpr'
    CurrentDir = 'D:\Programming\ChatGPTAction\Projects\AITest3'
    InputToOutput = False
    MaxTimeAfterBeginning = 0
    MaxTimeAfterLastOutput = 0
    OnNewLine = DosCommandNewLine
    Left = 200
    Top = 120
  end
end
