object frmVoiceChat: TfrmVoiceChat
  Left = 0
  Top = 0
  Caption = 'Voice Chat'
  ClientHeight = 560
  ClientWidth = 760
  Color = clBtnFace
  Constraints.MinHeight = 420
  Constraints.MinWidth = 776
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  TextHeight = 17
  object pnlSettings: TPanel
    Left = 0
    Top = 0
    Width = 760
    Height = 128
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lblProvider: TLabel
      Left = 16
      Top = 12
      Width = 49
      Height = 17
      Caption = 'Provider'
    end
    object lblModel: TLabel
      Left = 176
      Top = 12
      Width = 38
      Height = 17
      Caption = 'Model'
    end
    object lblVoice: TLabel
      Left = 376
      Top = 12
      Width = 32
      Height = 17
      Caption = 'Voice'
    end
    object lblMicrophone: TLabel
      Left = 512
      Top = 12
      Width = 70
      Height = 17
      Caption = 'Microphone'
    end
    object lblHint: TLabel
      Left = 424
      Top = 84
      Width = 320
      Height = 17
      Caption = 'Use headphones, or the assistant will hear itself.'
      Visible = False
    end
    object cbProvider: TComboBox
      Left = 16
      Top = 34
      Width = 145
      Height = 25
      Style = csDropDownList
      TabOrder = 0
      OnChange = cbProviderChange
    end
    object cbModel: TComboBox
      Left = 176
      Top = 34
      Width = 185
      Height = 25
      TabOrder = 1
    end
    object cbVoice: TComboBox
      Left = 376
      Top = 34
      Width = 121
      Height = 25
      TabOrder = 2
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
    object btnTalk: TButton
      Left = 16
      Top = 76
      Width = 145
      Height = 34
      Caption = 'Start talking'
      Default = True
      TabOrder = 4
      OnClick = btnTalkClick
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
    object btnMCP: TButton
      Left = 264
      Top = 76
      Width = 145
      Height = 34
      Caption = 'MCP server...'
      TabOrder = 7
      OnClick = btnMCPClick
    end
  end
  object mmoConversation: TMemo
    AlignWithMargins = True
    Left = 16
    Top = 128
    Width = 728
    Height = 348
    Margins.Left = 16
    Margins.Top = 0
    Margins.Right = 16
    Margins.Bottom = 0
    Align = alClient
    Color = clWindow
    ReadOnly = True
    ScrollBars = ssVertical
    TabOrder = 1
  end
  object pnlMessage: TPanel
    Left = 0
    Top = 476
    Width = 760
    Height = 84
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 2
    DesignSize = (
      760
      84)
    object lblStatus: TLabel
      Left = 16
      Top = 54
      Width = 728
      Height = 17
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = 'Choose a provider, then press Start talking.'
      EllipsisPosition = epEndEllipsis
      ShowAccelChar = False
    end
    object edtMessage: TEdit
      Left = 16
      Top = 14
      Width = 617
      Height = 25
      Anchors = [akLeft, akTop, akRight]
      TabOrder = 0
      TextHint = 'Or type a message'
      OnChange = edtMessageChange
    end
    object btnSend: TButton
      Left = 648
      Top = 12
      Width = 96
      Height = 29
      Anchors = [akTop, akRight]
      Caption = 'Send'
      TabOrder = 1
      OnClick = btnSendClick
    end
  end
  object tmrLevel: TTimer
    Interval = 100
    OnTimer = tmrLevelTimer
    Left = 48
    Top = 160
  end
  object IntelligenceConnection1: TIntelligenceConnection
    Provider = 'OpenAI'
    Left = 144
    Top = 160
  end
  object IntelligenceMCPServer1: TIntelligenceMCPServer
    OnApproveCall = IntelligenceMCPServer1ApproveCall
    OnOpenBrowser = IntelligenceMCPServer1OpenBrowser
    OnOpened = IntelligenceMCPServer1Opened
    OnError = IntelligenceMCPServer1Error
    Left = 416
    Top = 160
  end
  object pmMCPServer: TPopupMenu
    Left = 536
    Top = 160
    object miMCPProgram: TMenuItem
      Caption = 'A program on this computer...'
      OnClick = miMCPProgramClick
    end
    object miMCPWeb: TMenuItem
      Caption = 'A server on the web...'
      OnClick = miMCPWebClick
    end
  end
  object dlgMCPServer: TOpenDialog
    Filter = 'Programs|*.exe;*.cmd;*.bat'
    Options = [ofHideReadOnly, ofFileMustExist, ofEnableSizing]
    Title = 'Which MCP server?'
    Left = 632
    Top = 160
  end
  object IntelligenceVoiceChat1: TIntelligenceVoiceChat
    Connection = IntelligenceConnection1
    Instructions.Strings = (
      'You are a friendly assistant in a spoken conversation. '
      'Keep answers short and natural. '
      'Use the current_time function when the date or time matters.')
    OnStarted = IntelligenceVoiceChat1Started
    OnStopped = IntelligenceVoiceChat1Stopped
    OnTranscript = IntelligenceVoiceChat1Transcript
    OnUserSpeaking = IntelligenceVoiceChat1UserSpeaking
    OnFunctionCall = IntelligenceVoiceChat1FunctionCall
    OnError = IntelligenceVoiceChat1Error
    Left = 280
    Top = 160
  end
end
