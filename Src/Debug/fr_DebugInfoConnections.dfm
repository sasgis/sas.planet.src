object frDebugInfoConnections: TfrDebugInfoConnections
  Left = 0
  Top = 0
  Width = 784
  Height = 505
  Align = alClient
  TabOrder = 0
  object sgrdConnections: TStringGrid
    Left = 0
    Top = 0
    Width = 784
    Height = 505
    Align = alClient
    ColCount = 9
    DefaultColWidth = 90
    DefaultRowHeight = 20
    FixedColor = clWindow
    FixedCols = 0
    RowCount = 2
    Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goColSizing, goRowSelect]
    TabOrder = 0
    OnDrawCell = sgrdConnectionsDrawCell
  end
  object tmrRefresh: TTimer
    Enabled = False
    OnTimer = tmrRefreshTimer
    Left = 200
    Top = 240
  end
end
