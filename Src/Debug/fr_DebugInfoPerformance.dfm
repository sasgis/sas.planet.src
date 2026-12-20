object frDebugInfoPerformance: TfrDebugInfoPerformance
  Left = 0
  Top = 0
  Width = 784
  Height = 505
  Align = alClient
  TabOrder = 0
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 784
    Height = 29
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object chkFilterByClass: TCheckBox
      Left = 5
      Top = 5
      Width = 95
      Height = 17
      Caption = 'Filter by Class:'
      TabOrder = 0
      OnClick = chkFilterByClassClick
    end
    object edtFilter: TEdit
      Left = 106
      Top = 2
      Width = 676
      Height = 21
      Align = alCustom
      Anchors = [akLeft, akTop, akRight]
      TabOrder = 1
      OnChange = edtFilterChange
    end
  end
  object sgrdDebugInfo: TStringGrid
    Left = 0
    Top = 29
    Width = 784
    Height = 447
    Align = alClient
    ColCount = 10
    DefaultColWidth = 80
    DefaultRowHeight = 20
    FixedColor = clWindow
    FixedCols = 0
    RowCount = 2
    Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect, goDrawFocusSelected, goColSizing, goRowSelect]
    PopupMenu = pmFiltering
    TabOrder = 1
    ColWidths = (
      338
      80
      80
      80
      80
      80
      80
      80
      80
      80)
  end
  object pnlBottom: TPanel
    Left = 0
    Top = 476
    Width = 784
    Height = 29
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 2
    object lblFiltering: TLabel
      AlignWithMargins = True
      Left = 193
      Top = 3
      Width = 346
      Height = 23
      Hint = 'Filtering'
      Align = alClient
      Caption = 'Filtering'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clRed
      Font.Height = -11
      Font.Name = 'Tahoma'
      Font.Style = []
      ParentFont = False
      Layout = tlCenter
    end
    object btnReset: TButton
      AlignWithMargins = True
      Left = 2
      Top = 2
      Width = 75
      Height = 25
      Margins.Left = 2
      Margins.Top = 2
      Margins.Right = 2
      Margins.Bottom = 2
      Align = alLeft
      Caption = 'Reset'
      TabOrder = 0
      OnClick = btnResetClick
    end
    object chkHideEmtyRows: TCheckBox
      AlignWithMargins = True
      Left = 82
      Top = 3
      Width = 105
      Height = 23
      Align = alLeft
      Caption = 'Hide emty rows'
      Checked = True
      State = cbChecked
      TabOrder = 1
    end
    object btnCopyToClipboard: TButton
      AlignWithMargins = True
      Left = 544
      Top = 2
      Width = 131
      Height = 25
      Margins.Left = 2
      Margins.Top = 2
      Margins.Right = 2
      Margins.Bottom = 2
      Align = alRight
      Caption = 'Copy to clipboard'
      TabOrder = 2
      OnClick = btnCopyToClipboardClick
    end
    object btnSaveToFile: TButton
      AlignWithMargins = True
      Left = 679
      Top = 2
      Width = 103
      Height = 25
      Margins.Left = 2
      Margins.Top = 2
      Margins.Right = 2
      Margins.Bottom = 2
      Align = alRight
      Caption = 'Save to file ...'
      TabOrder = 3
      OnClick = btnSaveToFileClick
    end
  end
  object tmrRefresh: TTimer
    Enabled = False
    OnTimer = tmrRefreshTimer
    Left = 200
    Top = 400
  end
  object pmFiltering: TPopupMenu
    OnPopup = pmFilteringPopup
    Left = 200
    Top = 400
    object pmiCountIsGreaterOrEqual: TMenuItem
      Caption = 'Filter by Count'
      OnClick = pmiCountIsGreaterOrEqualClick
    end
    object pmiCountReset: TMenuItem
      Caption = 'Reset'
      Hint = 'Reset'
      OnClick = pmiCountResetClick
    end
    object pmiSep1: TMenuItem
      Caption = '-'
    end
    object pmiTotalIsGreaterOrEqual: TMenuItem
      Caption = 'Filter by Total'
      OnClick = pmiTotalIsGreaterOrEqualClick
    end
    object pmiTotalReset: TMenuItem
      Caption = 'Reset'
      Hint = 'Reset'
      OnClick = pmiTotalResetClick
    end
    object pmiSep2: TMenuItem
      Caption = '-'
    end
    object pmiSortBy: TMenuItem
      Caption = 'Sort by'
      object pmiSortByName: TMenuItem
        AutoCheck = True
        Caption = 'Name'
        Checked = True
        RadioItem = True
        OnClick = SortByClick
      end
      object pmiSortByTotalCount: TMenuItem
        Tag = 1
        AutoCheck = True
        Caption = 'Total Count'
        RadioItem = True
        OnClick = SortByClick
      end
      object pmiSortByTotalAvg: TMenuItem
        Tag = 2
        AutoCheck = True
        Caption = 'Total Average time'
        RadioItem = True
        OnClick = SortByClick
      end
      object pmiSortByTotalTime: TMenuItem
        Tag = 3
        AutoCheck = True
        Caption = 'Total Time'
        RadioItem = True
        OnClick = SortByClick
      end
      object pmiSortByUICount: TMenuItem
        Tag = 4
        AutoCheck = True
        Caption = 'UI Count'
        RadioItem = True
        OnClick = SortByClick
      end
      object pmiSortByUiAvg: TMenuItem
        Tag = 5
        AutoCheck = True
        Caption = 'UI Average time'
        RadioItem = True
        OnClick = SortByClick
      end
      object pmiSortByUiTime: TMenuItem
        Tag = 6
        AutoCheck = True
        Caption = 'UI Time'
        RadioItem = True
        OnClick = SortByClick
      end
    end
  end
end
