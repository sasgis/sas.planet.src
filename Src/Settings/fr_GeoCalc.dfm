object frGeoCalc: TfrGeoCalc
  Left = 0
  Top = 0
  Width = 497
  Height = 317
  Align = alTop
  TabOrder = 0
  object chkFixSelfIntersections: TCheckBox
    AlignWithMargins = True
    Left = 3
    Top = 131
    Width = 491
    Height = 17
    Align = alTop
    Caption = 'Resolve polygon self-intersections before area calculation'
    TabOrder = 0
  end
  object chkUseCache: TCheckBox
    AlignWithMargins = True
    Left = 3
    Top = 154
    Width = 491
    Height = 17
    Align = alTop
    Caption = 'Cache area and perimeter calculation results'
    TabOrder = 1
    OnClick = chkUseCacheClick
  end
  object rgDatum: TRadioGroup
    AlignWithMargins = True
    Left = 3
    Top = 3
    Width = 491
    Height = 62
    Align = alTop
    Caption = 'Datum'
    Items.Strings = (
      'WGS84 (default)'
      'Use datum of the current map')
    TabOrder = 2
  end
  object flwpnlCacheSize: TFlowPanel
    AlignWithMargins = True
    Left = 3
    Top = 177
    Width = 491
    Height = 25
    Align = alTop
    AutoSize = True
    BevelOuter = bvNone
    TabOrder = 3
    object lblCacheMaxEntries: TLabel
      AlignWithMargins = True
      Left = 17
      Top = 3
      Width = 99
      Height = 13
      Margins.Left = 17
      Caption = 'Cache size (entries):'
    end
    object seCacheMaxEntries: TSpinEdit
      AlignWithMargins = True
      Left = 122
      Top = 0
      Width = 95
      Height = 22
      Margins.Top = 0
      MaxValue = 10000
      MinValue = 1
      TabOrder = 0
      Value = 256
    end
  end
  object flwpnlDistAlg: TFlowPanel
    AlignWithMargins = True
    Left = 3
    Top = 71
    Width = 491
    Height = 24
    Align = alTop
    AutoSize = True
    BevelOuter = bvNone
    TabOrder = 4
    object lblDistanceAlg: TLabel
      AlignWithMargins = True
      Left = 3
      Top = 3
      Width = 145
      Height = 13
      Caption = 'Distance calculation algorithm:'
    end
    object cbbDistanceAlg: TComboBox
      AlignWithMargins = True
      Left = 154
      Top = 0
      Width = 225
      Height = 21
      Margins.Top = 0
      Style = csDropDownList
      TabOrder = 0
    end
  end
  object flwpnlAreaAlg: TFlowPanel
    AlignWithMargins = True
    Left = 3
    Top = 101
    Width = 491
    Height = 24
    Align = alTop
    AutoSize = True
    BevelOuter = bvNone
    TabOrder = 5
    object lblAreaAlg: TLabel
      AlignWithMargins = True
      Left = 3
      Top = 3
      Width = 127
      Height = 13
      Caption = 'Area calculation algorithm:'
    end
    object cbbAreaAlg: TComboBox
      AlignWithMargins = True
      Left = 136
      Top = 0
      Width = 225
      Height = 21
      Margins.Top = 0
      Style = csDropDownList
      TabOrder = 0
    end
  end
end
