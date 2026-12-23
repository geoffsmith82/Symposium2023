object frmMainTranslationWindow: TfrmMainTranslationWindow
  Left = 0
  Top = 0
  Margins.Left = 8
  Margins.Top = 8
  Margins.Right = 8
  Margins.Bottom = 8
  Caption = 'Translate Language'
  ClientHeight = 1178
  ClientWidth = 1968
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -30
  Font.Name = 'Segoe UI'
  Font.Style = []
  Menu = MainMenu
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  PixelsPerInch = 240
  TextHeight = 41
  object mmoSourceText: TMemo
    Left = 60
    Top = 20
    Width = 1363
    Height = 443
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Lines.Strings = (
      'mmoSourceText')
    TabOrder = 0
  end
  object mmoTranslatedText: TMemo
    Left = 60
    Top = 520
    Width = 1363
    Height = 443
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Lines.Strings = (
      'Memo1')
    TabOrder = 1
  end
  object btnTranslate: TButton
    Left = 1500
    Top = 60
    Width = 188
    Height = 63
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Caption = 'Translate'
    TabOrder = 2
    OnClick = btnTranslateClick
  end
  object Button1: TButton
    Left = 1500
    Top = 220
    Width = 188
    Height = 63
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Caption = 'Button1'
    TabOrder = 3
    OnClick = Button1Click
  end
  object Button2: TButton
    Left = 1500
    Top = 360
    Width = 188
    Height = 63
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Caption = 'Button2'
    TabOrder = 4
    OnClick = Button2Click
  end
  object MainMenu: TMainMenu
    Left = 84
    Top = 56
    object miFile: TMenuItem
      Caption = '&File'
      object New1: TMenuItem
        Caption = '&New'
      end
      object Open1: TMenuItem
        Caption = '&Open...'
      end
      object Save1: TMenuItem
        Caption = '&Save'
      end
      object SaveAs1: TMenuItem
        Caption = 'Save &As...'
      end
      object N2: TMenuItem
        Caption = '-'
      end
      object Print1: TMenuItem
        Caption = '&Print...'
      end
      object PrintSetup1: TMenuItem
        Caption = 'P&rint Setup...'
      end
      object N1: TMenuItem
        Caption = '-'
      end
      object miExit: TMenuItem
        Caption = 'E&xit'
        OnClick = miExitClick
      end
    end
    object miTranslationEngine: TMenuItem
      Caption = 'Translation Engine'
      object miMicrosoft: TMenuItem
        Caption = 'Microsoft Translate'
        GroupIndex = 10
        RadioItem = True
        OnClick = miSelectEngineClick
      end
      object miGoogle: TMenuItem
        Caption = 'Google Translate'
        GroupIndex = 10
        RadioItem = True
        OnClick = miSelectEngineClick
      end
      object miAmazonTranslate: TMenuItem
        Caption = 'Amazon Translate'
        GroupIndex = 10
        RadioItem = True
        OnClick = miSelectEngineClick
      end
    end
    object miFromLanguage: TMenuItem
      Caption = 'From Language'
    end
    object miToLanguage: TMenuItem
      Caption = 'To Language'
    end
    object miGoogleMenu: TMenuItem
      Caption = 'Google'
      object miGoogleAuthenticate: TMenuItem
        Caption = 'Google Authenticate'
        OnClick = miGoogleAuthenticateClick
      end
      object Logout1: TMenuItem
        Caption = 'Logout'
      end
    end
    object miSettings: TMenuItem
      Caption = 'Settings'
      object miAPIKeys: TMenuItem
        Caption = 'API Keys...'
        OnClick = miAPIKeysClick
      end
    end
  end
end
