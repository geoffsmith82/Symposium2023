object VoiceRecognitionForm: TVoiceRecognitionForm
  Left = 0
  Top = 0
  Margins.Left = 8
  Margins.Top = 8
  Margins.Right = 8
  Margins.Bottom = 8
  Caption = 'Transcribe Audio'
  ClientHeight = 1063
  ClientWidth = 1560
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -30
  Font.Name = 'Segoe UI'
  Font.Style = []
  Menu = mmMainMenu
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  PixelsPerInch = 240
  TextHeight = 41
  object Label1: TLabel
    Left = 100
    Top = 35
    Width = 132
    Height = 41
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Caption = 'Audio File'
  end
  object edtFilename: TEdit
    Left = 60
    Top = 88
    Width = 883
    Height = 49
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    TabOrder = 0
  end
  object btnBrowse: TButton
    Left = 958
    Top = 83
    Width = 187
    Height = 62
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Caption = 'Browse...'
    TabOrder = 1
    OnClick = btnBrowseClick
  end
  object ComboBox1: TComboBox
    Left = 580
    Top = 160
    Width = 363
    Height = 49
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    TabOrder = 2
    Text = 'ComboBox1'
    Visible = False
  end
  object btnRecognizeSpeech: TButton
    Left = 1180
    Top = 83
    Width = 283
    Height = 62
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    Caption = 'Recognize Speech'
    TabOrder = 3
    OnClick = btnRecognizeSpeechClick
  end
  object Memo1: TMemo
    Left = 60
    Top = 240
    Width = 1383
    Height = 763
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    TabOrder = 4
  end
  object OpenDialog: TOpenDialog
    Left = 432
    Top = 88
  end
  object mmMainMenu: TMainMenu
    Left = 352
    Top = 208
    object File1: TMenuItem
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
    object miEngine: TMenuItem
      Caption = 'Recognition Engine'
      object miMicrosoft: TMenuItem
        AutoCheck = True
        Caption = 'Microsoft'
        GroupIndex = 1
        RadioItem = True
        OnClick = miEngineSelectedClick
      end
      object miGoogle: TMenuItem
        AutoCheck = True
        Caption = 'Google'
        GroupIndex = 1
        RadioItem = True
        OnClick = miEngineSelectedClick
      end
      object miAmazon: TMenuItem
        AutoCheck = True
        Caption = 'Amazon'
        GroupIndex = 1
        RadioItem = True
        OnClick = miEngineSelectedClick
      end
      object miOpenAIWhisper: TMenuItem
        AutoCheck = True
        Caption = 'Open AI Whisper'
        GroupIndex = 1
        RadioItem = True
        OnClick = miEngineSelectedClick
      end
      object miOpenAIWhisperLocal: TMenuItem
        AutoCheck = True
        Caption = 'Open AI Whisper (Local)'
        GroupIndex = 1
        RadioItem = True
        OnClick = miEngineSelectedClick
      end
    end
    object miGoogleMenu: TMenuItem
      Caption = 'Google'
      object GoogleAuthenticate1: TMenuItem
        Caption = 'Google Authenticate'
        OnClick = GoogleAuthenticate1Click
      end
    end
    object Settings1: TMenuItem
      Caption = 'Settings'
      object miAPIKeys: TMenuItem
        Caption = 'API Keys...'
        OnClick = miAPIKeysClick
      end
    end
  end
end
