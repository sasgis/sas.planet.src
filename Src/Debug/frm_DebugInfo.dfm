object frmDebugInfo: TfrmDebugInfo
  Left = 0
  Top = 0
  AlphaBlendValue = 150
  Caption = 'Debug info'
  ClientHeight = 566
  ClientWidth = 792
  Color = clBtnFace
  ParentFont = True
  OldCreateOrder = False
  Position = poMainFormCenter
  OnHide = FormHide
  OnShow = FormShow
  PixelsPerInch = 96
  TextHeight = 13
  object pctlMain: TPageControl
    Left = 0
    Top = 0
    Width = 792
    Height = 537
    ActivePage = tsPerformance
    Align = alClient
    TabOrder = 0
    OnChange = pctlMainChange
    object tsPerformance: TTabSheet
      Caption = 'Performance'
    end
    object tsConnections: TTabSheet
      Caption = 'Connections'
    end
  end
  object pnlBottom: TPanel
    Left = 0
    Top = 537
    Width = 792
    Height = 29
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 1
    object chkAlphaBlend: TCheckBox
      AlignWithMargins = True
      Left = 9
      Top = 3
      Width = 110
      Height = 23
      Margins.Left = 9
      Align = alLeft
      Caption = 'Alpha Blend'
      TabOrder = 0
      OnClick = chkAlphaBlendClick
    end
    object chkStopCountingOnClose: TCheckBox
      AlignWithMargins = True
      Left = 125
      Top = 3
      Width = 157
      Height = 23
      Align = alLeft
      Caption = 'Stop Counting on Close'
      Checked = True
      State = cbChecked
      TabOrder = 1
    end
    object chkAutoRefresh: TCheckBox
      AlignWithMargins = True
      Left = 288
      Top = 3
      Width = 97
      Height = 23
      Align = alLeft
      Caption = 'Auto Refresh'
      Checked = True
      State = cbChecked
      TabOrder = 2
      OnClick = chkAutoRefreshClick
    end
    object btnRefresh: TButton
      AlignWithMargins = True
      Left = 390
      Top = 2
      Width = 75
      Height = 25
      Margins.Left = 2
      Margins.Top = 2
      Margins.Right = 2
      Margins.Bottom = 2
      Align = alLeft
      Caption = 'Refresh'
      TabOrder = 3
      OnClick = btnRefreshClick
    end
  end
end
