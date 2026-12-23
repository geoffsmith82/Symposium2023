object frmTestApiWindow: TfrmTestApiWindow
  Left = 0
  Top = 0
  Caption = 'AI API Tester'
  ClientHeight = 379
  ClientWidth = 737
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Menu = MainMenu
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  TextHeight = 15
  object Memo1: TMemo
    Left = 0
    Top = 0
    Width = 737
    Height = 379
    Align = alClient
    Lines.Strings = (
      'Memo1')
    TabOrder = 0
  end
  object MainMenu: TMainMenu
    Left = 456
    Top = 264
    object File1: TMenuItem
      Caption = '&File'
      object Exit1: TMenuItem
        Caption = 'E&xit'
        OnClick = Exit1Click
      end
    end
    object TestMenuItem: TMenuItem
      Caption = 'Tests'
    end
    object miSettings: TMenuItem
      Caption = 'Settings'
      object miAPIKeys: TMenuItem
        Caption = 'API Keys...'
        OnClick = miAPIKeysClick
      end
      object miGoogleAuthenticate: TMenuItem
        Caption = 'Google Authenticate...'
        OnClick = miGoogleAuthenticateClick
      end
    end
  end
end
