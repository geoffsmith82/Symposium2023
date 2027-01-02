object frmIntelligenceDemo: TfrmIntelligenceDemo
  Left = 0
  Top = 0
  Caption = 'Intelligence Demo (VCL)'
  ClientHeight = 520
  ClientWidth = 720
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  TextHeight = 15
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 720
    Height = 41
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lblProvider: TLabel
      Left = 12
      Top = 12
      Width = 46
      Height = 15
      Caption = 'Provider:'
    end
    object cboProvider: TComboBox
      Left = 68
      Top = 8
      Width = 160
      Height = 23
      Style = csDropDownList
      TabOrder = 0
      OnChange = cboProviderChange
    end
    object chkStreaming: TCheckBox
      Left = 244
      Top = 10
      Width = 90
      Height = 17
      Caption = 'Streaming'
      Checked = True
      State = cbChecked
      TabOrder = 1
      OnClick = chkStreamingClick
    end
    object btnMCP: TButton
      Left = 424
      Top = 7
      Width = 108
      Height = 25
      Caption = 'MCP server...'
      TabOrder = 4
      OnClick = btnMCPClick
    end
    object btnClear: TButton
      Left = 540
      Top = 7
      Width = 80
      Height = 25
      Caption = 'Clear'
      TabOrder = 2
      OnClick = btnClearClick
    end
    object btnKeys: TButton
      Left = 628
      Top = 7
      Width = 80
      Height = 25
      Caption = 'Keys...'
      TabOrder = 3
      OnClick = btnKeysClick
    end
  end
  object mmoChat: TMemo
    Left = 0
    Top = 41
    Width = 720
    Height = 419
    Align = alClient
    ReadOnly = True
    ScrollBars = ssVertical
    TabOrder = 1
  end
  object pnlBottom: TPanel
    Left = 0
    Top = 460
    Width = 720
    Height = 41
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 2
    object edtPrompt: TEdit
      Left = 12
      Top = 8
      Width = 604
      Height = 23
      TabOrder = 0
    end
    object btnSend: TButton
      Left = 628
      Top = 7
      Width = 80
      Height = 25
      Caption = 'Send'
      Default = True
      TabOrder = 1
      OnClick = btnSendClick
    end
  end
  object statBar: TStatusBar
    Left = 0
    Top = 501
    Width = 720
    Height = 19
    Panels = <>
    SimplePanel = True
  end
  object IntelligenceConnection1: TIntelligenceConnection
    Provider = 'OpenAI'
    Left = 48
    Top = 96
  end
  object IntelligenceMCPServer1: TIntelligenceMCPServer
    OnApproveCall = IntelligenceMCPServer1ApproveCall
    OnOpened = IntelligenceMCPServer1Opened
    OnError = IntelligenceMCPServer1Error
    Left = 240
    Top = 96
  end
  object pmMCPServer: TPopupMenu
    Left = 432
    Top = 96
    object miMCPProgram: TMenuItem
      Caption = 'A program on this computer...'
      OnClick = miMCPProgramClick
    end
    object miMCPWeb: TMenuItem
      Caption = 'A server on the web...'
      OnClick = miMCPWebClick
    end
    object miMCPSignOut: TMenuItem
      Caption = 'Sign out of the server on the web'
      OnClick = miMCPSignOutClick
    end
  end
  object pmMCPOpen: TPopupMenu
    AutoHotkeys = maManual
    Left = 528
    Top = 96
    object miMCPResources: TMenuItem
      Caption = 'Attach a resource'
    end
    object miMCPPrompts: TMenuItem
      Caption = 'Use a prompt'
    end
    object miMCPClose: TMenuItem
      Caption = 'Close the server'
      OnClick = miMCPCloseClick
    end
  end
  object dlgMCPServer: TOpenDialog
    Filter = 'Programs|*.exe;*.cmd;*.bat'
    Options = [ofHideReadOnly, ofFileMustExist, ofEnableSizing]
    Title = 'Which MCP server?'
    Left = 336
    Top = 96
  end
  object IntelligenceChat1: TIntelligenceChat
    Connection = IntelligenceConnection1
    Streaming = True
    OnResponse = IntelligenceChat1Response
    OnChunk = IntelligenceChat1Chunk
    OnError = IntelligenceChat1Error
    OnBusyChanged = IntelligenceChat1BusyChanged
    Left = 144
    Top = 96
  end
end
