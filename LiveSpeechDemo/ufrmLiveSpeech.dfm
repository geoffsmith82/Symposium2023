object frmLiveSpeech: TfrmLiveSpeech
  Left = 0
  Top = 0
  Caption = 'Live Speech to Text'
  ClientHeight = 500
  ClientWidth = 760
  Color = clBtnFace
  Constraints.MinHeight = 360
  Constraints.MinWidth = 776
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  TextHeight = 17
  object pnlSettings: TPanel
    Left = 0
    Top = 0
    Width = 760
    Height = 124
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lblProvider: TLabel
      Left = 16
      Top = 12
      Width = 60
      Height = 17
      Caption = 'Provider'
    end
    object lblModel: TLabel
      Left = 152
      Top = 12
      Width = 60
      Height = 17
      Caption = 'Model'
    end
    object lblLanguage: TLabel
      Left = 408
      Top = 12
      Width = 60
      Height = 17
      Caption = 'Language'
    end
    object lblMicrophone: TLabel
      Left = 512
      Top = 12
      Width = 60
      Height = 17
      Caption = 'Microphone'
    end
    object lblStatus: TLabel
      Left = 264
      Top = 84
      Width = 480
      Height = 34
      AutoSize = False
      Caption = 'Press Start listening, and talk.'
      WordWrap = True
    end
    object cbProvider: TComboBox
      Left = 16
      Top = 34
      Width = 120
      Height = 25
      Style = csDropDownList
      TabOrder = 0
      OnChange = cbProviderChange
    end
    object cbModel: TComboBox
      Left = 152
      Top = 34
      Width = 240
      Height = 25
      TabOrder = 1
    end
    object cbLanguage: TComboBox
      Left = 408
      Top = 34
      Width = 88
      Height = 25
      TabOrder = 2
      TextHint = 'default'
      Items.Strings = (
        'en'
        'es'
        'fr'
        'de'
        'it'
        'pt'
        'ja'
        'ko'
        'zh')
    end
    object cbMicrophone: TComboBox
      Left = 512
      Top = 34
      Width = 232
      Height = 25
      Style = csDropDownList
      TabOrder = 3
    end
    object pbLevel: TProgressBar
      Left = 512
      Top = 64
      Width = 232
      Height = 8
      Max = 40
      TabOrder = 6
    end
    object btnListen: TButton
      Left = 16
      Top = 76
      Width = 145
      Height = 34
      Caption = 'Start listening'
      Default = True
      TabOrder = 4
      OnClick = btnListenClick
    end
    object chkMute: TCheckBox
      Left = 176
      Top = 84
      Width = 73
      Height = 17
      Caption = 'Mute'
      TabOrder = 5
      OnClick = chkMuteClick
    end
  end
  object mmoText: TMemo
    AlignWithMargins = True
    Left = 16
    Top = 124
    Width = 728
    Height = 300
    Margins.Left = 16
    Margins.Top = 0
    Margins.Right = 16
    Margins.Bottom = 0
    Align = alClient
    ScrollBars = ssVertical
    TabOrder = 1
  end
  object lblPartial: TLabel
    AlignWithMargins = True
    Left = 16
    Top = 432
    Width = 728
    Height = 60
    Margins.Left = 16
    Margins.Top = 8
    Margins.Right = 16
    Margins.Bottom = 8
    Align = alBottom
    AutoSize = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clGrayText
    Font.Height = -13
    Font.Name = 'Segoe UI'
    Font.Style = [fsItalic]
    ParentFont = False
    ShowAccelChar = False
    WordWrap = True
  end
  object tmrLevel: TTimer
    Interval = 100
    OnTimer = tmrLevelTimer
    Left = 560
    Top = 200
  end
  object IntelligenceConnection1: TIntelligenceConnection
    Provider = 'Deepgram'
    Left = 560
    Top = 264
  end
  object IntelligenceLiveSpeechToText1: TIntelligenceLiveSpeechToText
    Connection = IntelligenceConnection1
    OnStarted = IntelligenceLiveSpeechToText1Started
    OnStopped = IntelligenceLiveSpeechToText1Stopped
    OnPartialText = IntelligenceLiveSpeechToText1PartialText
    OnText = IntelligenceLiveSpeechToText1Text
    OnError = IntelligenceLiveSpeechToText1Error
    Left = 560
    Top = 328
  end
end
