{******************************************************************************}
{* This file is part of SAS.Planet project.                                   *}
{*                                                                            *}
{* Copyright (C) 2007-Present, SAS.Planet development team.                   *}
{*                                                                            *}
{* SAS.Planet is free software: you can redistribute it and/or modify         *}
{* it under the terms of the GNU General Public License as published by       *}
{* the Free Software Foundation, either version 3 of the License, or          *}
{* (at your option) any later version.                                        *}
{*                                                                            *}
{* SAS.Planet is distributed in the hope that it will be useful,              *}
{* but WITHOUT ANY WARRANTY; without even the implied warranty of             *}
{* MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the               *}
{* GNU General Public License for more details.                               *}
{*                                                                            *}
{* You should have received a copy of the GNU General Public License          *}
{* along with SAS.Planet. If not, see <http://www.gnu.org/licenses/>.         *}
{*                                                                            *}
{* https://github.com/sasgis/sas.planet.src                                   *}
{******************************************************************************}

unit fr_DebugInfoConnections;

interface

uses
  Windows,
  SysUtils,
  Classes,
  IniFiles,
  Controls,
  Forms,
  ExtCtrls,
  Grids,
  Generics.Defaults,
  Generics.Collections,
  i_InternalPerformanceCounter,
  u_NetworkConnectionsInfo,
  u_DebugInfoIniFunc;

type
  TConnectionStats = record
    FirstSeenTick: DWORD;
    PrevTotalBytes: UInt64;
    LastActivityTick: DWORD;
  end;

  TConnectionRow = record
    Connection: TNetworkConnectionInfo;
    Key: TNetworkConnectionKey;
    Stats: TConnectionStats;
  end;

  TConnectionRowArray = array of TConnectionRow;
  PConnectionRow = ^TConnectionRow;

  TConnectionRowIndex = TDictionary<TNetworkConnectionKey, Integer>;

  TfrDebugInfoConnections = class(TFrame)
    sgrdConnections: TStringGrid;
    tmrRefresh: TTimer;
    procedure tmrRefreshTimer(Sender: TObject);
    procedure sgrdConnectionsDrawCell(
      Sender: TObject;
      ACol, ARow: Integer;
      Rect: TRect;
      State: TGridDrawState
    );
  private
    FConnectionRows: TConnectionRowArray;
    FRowIndex: TConnectionRowIndex;
    FKeyComparer: IEqualityComparer<TNetworkConnectionKey>;
    FLastRefreshTick: DWORD;
    FIsRefreshedOnce: Boolean;
    FCountersStatus: TNetworkByteCountersStatus;
    FUpdateGridCounter: IInternalPerformanceCounter;
    FIsActive: Boolean;
    FIsAutoRefresh: Boolean;
  private
    procedure UpdateTimerEnabled;
    procedure UpdateGrid;
    procedure DoUpdateGrid;
    procedure PrepareConnectionsGridHeader;
    function GetCellText(const ACol, ARow: Integer): string;
    function GetNoCountersText(const AConnection: TNetworkConnectionInfo): string;
    function IsConnectionRowHighlighted(const ARow: Integer): Boolean;
    procedure CopySelectedRowToClipboard;
    procedure sgrdConnectionsKeyDown(
      Sender: TObject;
      var Key: Word;
      Shift: TShiftState
    );
  public
    constructor Create(
      AOwner: TComponent;
      const APerfList: IInternalPerformanceCounterList
    ); reintroduce;
    destructor Destroy; override;

    procedure Activate;
    procedure Deactivate;

    procedure Refresh;
    procedure SetAutoRefresh(const AEnabled: Boolean);

    procedure LoadSettings(const AIniFile: TIniFile);
    procedure SaveSettings(const AIniFile: TIniFile);

    procedure UpdateDoubleBuffered(const AIsAlphaBlend: Boolean);
  end;

implementation

{$R *.dfm}

uses
  Messages,
  Math,
  Graphics,
  Clipbrd;

const
  cConnectionsHighlightDurationMSec = 3000;
  cConnectionsHighlightColor = $00CCFFCC;

  cCellTextPadding = 2;

  cCountersAccessDeniedText = 'Admin required';
  cCountersNotSupportedText = 'N/A';
  cNoValueText = '-';

function ConnectionProtocolToStr(const AProtocol: TNetworkConnectionProtocol;
  const AIsIPv6: Boolean): string; inline;
const
  cProtocolNames: array [TNetworkConnectionProtocol] of string = ('TCP', 'UDP');
begin
  Result := cProtocolNames[AProtocol];
  if AIsIPv6 then begin
    Result := Result + 'v6';
  end;
end;

function TickDiff(const ANow, AThen: DWORD): DWORD; inline;
begin
  Result := DWORD((Int64(ANow) - Int64(AThen)) and $FFFFFFFF);
end;

{ TfrDebugInfoConnections }

constructor TfrDebugInfoConnections.Create(
  AOwner: TComponent;
  const APerfList: IInternalPerformanceCounterList
);
begin
  inherited Create(AOwner);

  FUpdateGridCounter := APerfList.CreateAndAddNewCounter('UpdateGrid');

  FKeyComparer :=
    TEqualityComparer<TNetworkConnectionKey>.Construct(
      IsSameNetworkConnectionKey,
      GetNetworkConnectionKeyHash
    );

  FRowIndex := TConnectionRowIndex.Create(FKeyComparer);
  FCountersStatus := nbcUnknown;

  sgrdConnections.DoubleBuffered := True;
  sgrdConnections.OnKeyDown := sgrdConnectionsKeyDown;

  sgrdConnections.ColWidths[0] := 80;  // Protocol
  sgrdConnections.ColWidths[1] := 100; // State
  sgrdConnections.ColWidths[2] := 120; // Local Address
  sgrdConnections.ColWidths[3] := 70;  // Local Port
  sgrdConnections.ColWidths[4] := 120; // Remote Address
  sgrdConnections.ColWidths[5] := 70;  // Remote Port
  sgrdConnections.ColWidths[6] := 110; // Bytes Sent
  sgrdConnections.ColWidths[7] := 110; // Bytes Received
  sgrdConnections.ColWidths[8] := 90;  // Idle, seconds
  sgrdConnections.RowCount := 2;
  sgrdConnections.FixedRows := 1;

  PrepareConnectionsGridHeader;
end;

destructor TfrDebugInfoConnections.Destroy;
begin
  tmrRefresh.Enabled := False;
  FreeAndNil(FRowIndex);
  inherited;
end;

procedure TfrDebugInfoConnections.UpdateTimerEnabled;
begin
  tmrRefresh.Enabled := FIsActive and FIsAutoRefresh;
end;

procedure TfrDebugInfoConnections.Activate;
begin
  FIsActive := True;
  UpdateTimerEnabled;
end;

procedure TfrDebugInfoConnections.Deactivate;
begin
  FIsActive := False;
  UpdateTimerEnabled;
end;

procedure TfrDebugInfoConnections.SetAutoRefresh(const AEnabled: Boolean);
begin
  FIsAutoRefresh := AEnabled;
  UpdateTimerEnabled;
end;

procedure TfrDebugInfoConnections.tmrRefreshTimer(Sender: TObject);
begin
  try
    Refresh;
  except
    tmrRefresh.Enabled := False;
    Application.HandleException(Self);
  end;
end;

procedure TfrDebugInfoConnections.Refresh;
begin
  UpdateGrid;
end;

procedure TfrDebugInfoConnections.LoadSettings(const AIniFile: TIniFile);
begin
  LoadGridColumnWidths(AIniFile, sgrdConnections, 'ConnectionsColumnWidths');
end;

procedure TfrDebugInfoConnections.UpdateDoubleBuffered(const AIsAlphaBlend: Boolean);
begin
  sgrdConnections.DoubleBuffered := not AIsAlphaBlend;
end;

procedure TfrDebugInfoConnections.SaveSettings(const AIniFile: TIniFile);
begin
  SaveGridColumnWidths(AIniFile, sgrdConnections, 'ConnectionsColumnWidths');
end;

procedure TfrDebugInfoConnections.PrepareConnectionsGridHeader;
begin
  sgrdConnections.Cells[0, 0] := 'Protocol';
  sgrdConnections.Cells[1, 0] := 'State';
  sgrdConnections.Cells[2, 0] := 'Local Address';
  sgrdConnections.Cells[3, 0] := 'Local Port';
  sgrdConnections.Cells[4, 0] := 'Remote Address';
  sgrdConnections.Cells[5, 0] := 'Remote Port';
  sgrdConnections.Cells[6, 0] := 'Bytes Sent';
  sgrdConnections.Cells[7, 0] := 'Bytes Received';
  sgrdConnections.Cells[8, 0] := 'Idle, seconds';
end;

function TfrDebugInfoConnections.GetNoCountersText(
  const AConnection: TNetworkConnectionInfo
): string;
begin
  Result := cNoValueText;
  if (AConnection.Protocol = ncpTcp) and not AConnection.IsListening then begin
    case FCountersStatus of
      nbcAccessDenied: Result := cCountersAccessDeniedText;
      nbcNotSupported: Result := cCountersNotSupportedText;
    end;
  end;
end;

function TfrDebugInfoConnections.GetCellText(const ACol, ARow: Integer): string;
var
  VIndex: Integer;
  VRow: PConnectionRow;
begin
  Result := '';
  if ARow < sgrdConnections.FixedRows then begin
    Result := sgrdConnections.Cells[ACol, ARow];
    Exit;
  end;
  VIndex := ARow - sgrdConnections.FixedRows;
  if (VIndex < 0) or (VIndex > High(FConnectionRows)) then begin
    // the empty placeholder row that the grid keeps when there are no connections
    Exit;
  end;
  VRow := @FConnectionRows[VIndex];
  case ACol of
    0: Result := ConnectionProtocolToStr(VRow.Connection.Protocol, VRow.Connection.IsIPv6);
    1: Result := VRow.Connection.StateText;
    2: Result := VRow.Connection.LocalAddress;
    3: Result := IntToStr(VRow.Connection.LocalPort);
    4: Result := VRow.Connection.RemoteAddress;
    5: Result := IntToStr(VRow.Connection.RemotePort);
    6, 7, 8: begin
      // HasByteCounters is set by the enumeration itself: it is False for UDP,
      // for listening sockets and when the extended statistics are unavailable
      if VRow.Connection.HasByteCounters then begin
        case ACol of
          6: Result := FormatFloat('#,##0', VRow.Connection.BytesSent);
          7: Result := FormatFloat('#,##0', VRow.Connection.BytesReceived);
        else
          Result := FormatFloat('#,##0', TickDiff(FLastRefreshTick, VRow.Stats.LastActivityTick) div 1000);
        end;
      end else if ACol = 8 then begin
        Result := cNoValueText;
      end else begin
        Result := GetNoCountersText(VRow.Connection);
      end;
    end;
  end;
end;

function TfrDebugInfoConnections.IsConnectionRowHighlighted(const ARow: Integer): Boolean;
var
  VIndex: Integer;
begin
  VIndex := ARow - sgrdConnections.FixedRows;
  if (VIndex >= 0) and (VIndex <= High(FConnectionRows)) then begin
    // the age is counted up to the last refresh (like the idle time), so it is
    // not requested from the system for every painted cell
    Result :=
      TickDiff(FLastRefreshTick, FConnectionRows[VIndex].Stats.FirstSeenTick) <
      cConnectionsHighlightDurationMSec;
  end else begin
    Result := False;
  end;
end;

procedure TfrDebugInfoConnections.CopySelectedRowToClipboard;
var
  VIndex: Integer;
  VCol: Integer;
  VText: string;
begin
  VIndex := sgrdConnections.Row - sgrdConnections.FixedRows;
  if (VIndex < 0) or (VIndex > High(FConnectionRows)) then begin
    Exit;
  end;
  VText := '';
  for VCol := 0 to sgrdConnections.ColCount - 1 do begin
    if VCol > 0 then begin
      VText := VText + #9;
    end;
    VText := VText + GetCellText(VCol, sgrdConnections.Row);
  end;
  Clipboard.AsText := VText;
end;

procedure TfrDebugInfoConnections.sgrdConnectionsKeyDown(
  Sender: TObject;
  var Key: Word;
  Shift: TShiftState
);
begin
  if (Shift = [ssCtrl]) and ((Key = Ord('C')) or (Key = VK_INSERT)) then begin
    CopySelectedRowToClipboard;
    Key := 0;
  end;
end;

procedure TfrDebugInfoConnections.sgrdConnectionsDrawCell(
  Sender: TObject;
  ACol, ARow: Integer;
  Rect: TRect;
  State: TGridDrawState
);
var
  VText: string;
  VCanvas: TCanvas;
  VTextRect: TRect;
  VPadding: Integer;
  VFormat: UINT;
begin
  if ARow < sgrdConnections.FixedRows then begin
    Exit;
  end;

  VText := GetCellText(ACol, ARow);
  VCanvas := sgrdConnections.Canvas;

  if (gdSelected in State) or (gdFocused in State) then begin
    // the selection background and its text color are already painted by the grid
  end else if IsConnectionRowHighlighted(ARow) then begin
    // a newly appeared connection; wins over the plain background, but not over
    // the selection (checked above)
    VCanvas.Brush.Style := bsSolid;
    VCanvas.Brush.Color := cConnectionsHighlightColor;
    VCanvas.FillRect(Rect);
  end;

  // the text is drawn over the background, so the brush must not paint behind
  // the glyphs; a too long text ends with an ellipsis instead of a hard cut
  VCanvas.Brush.Style := bsClear;
  VPadding := MulDiv(cCellTextPadding, sgrdConnections.Font.PixelsPerInch, 96);
  VTextRect := Rect;
  Inc(VTextRect.Left, VPadding);
  Dec(VTextRect.Right, VPadding);

  VFormat := DT_SINGLELINE or DT_VCENTER or DT_END_ELLIPSIS or DT_NOPREFIX;
  case ACol of
    // counters and idle time are aligned to the right
    6, 7, 8: VFormat := VFormat or DT_RIGHT;
  else
    VFormat := VFormat or DT_LEFT;
  end;

  DrawText(
    VCanvas.Handle,
    PChar(VText),
    Length(VText),
    VTextRect,
    VFormat
  );
end;

procedure TfrDebugInfoConnections.UpdateGrid;
var
  VCounterContext: TInternalPerformanceCounterContext;
begin
  VCounterContext := FUpdateGridCounter.StartOperation;
  try
    DoUpdateGrid;
  finally
    FUpdateGridCounter.FinishOperation(VCounterContext);
  end;
end;

procedure TfrDebugInfoConnections.DoUpdateGrid;
var
  VConnections: TNetworkConnectionInfoArray;
  VNewRows: TConnectionRowArray;
  VNewIndex: TConnectionRowIndex;
  VNow: DWORD;
  VTotalBytes: UInt64;
  VKey, VSelectedKey, VTopKey: TNetworkConnectionKey;
  VHasSelectedKey, VHasTopKey, VKeepAtTop: Boolean;
  VIndex, VOldIndex, VTargetRow, VGridRowCount: Integer;
  I: Integer;
begin
  VNow := GetTickCount;

  FillChar(VSelectedKey, SizeOf(VSelectedKey), 0);
  FillChar(VTopKey, SizeOf(VTopKey), 0);

  // Remember the selected connection by its key: the rows are rebuilt in the
  // table order, so a row number would point to another connection
  VHasSelectedKey := False;
  VIndex := sgrdConnections.Row - sgrdConnections.FixedRows;
  if (VIndex >= 0) and (VIndex <= High(FConnectionRows)) then begin
    VSelectedKey := FConnectionRows[VIndex].Key;
    VHasSelectedKey := True;
  end;

  // Remember the scroll position the same way: when scrolled, the first visible
  // connection is the anchor, or the new rows above would push the content away
  VKeepAtTop := sgrdConnections.TopRow <= sgrdConnections.FixedRows;
  VHasTopKey := False;
  if not VKeepAtTop then begin
    VIndex := sgrdConnections.TopRow - sgrdConnections.FixedRows;
    if VIndex <= High(FConnectionRows) then begin
      VTopKey := FConnectionRows[VIndex].Key;
      VHasTopKey := True;
    end;
  end;

  VConnections := GetNetworkConnectionsInfo;
  // the status is refined by the enumeration that has just been done
  FCountersStatus := GetNetworkByteCountersStatus;

  SetLength(VNewRows, Length(VConnections));
  // The old rows and the old index must stay readable while the new ones are
  // merged: they carry the statistics of the known connections
  VNewIndex := TConnectionRowIndex.Create(Length(VConnections), FKeyComparer);
  try
    for I := 0 to High(VConnections) do begin
      // The connections with an equal 5-tuple get the successive numbers in the
      // Duplicate slot; the stable enumeration order keeps the numbers stable
      VKey := VConnections[I].Key;
      while not VNewIndex.TryAdd(VKey, I) do begin
        Inc(VKey.Duplicate);
      end;

      if VConnections[I].HasByteCounters then begin
        VTotalBytes := VConnections[I].BytesSent + VConnections[I].BytesReceived;
      end else begin
        VTotalBytes := 0;
      end;

      if FRowIndex.TryGetValue(VKey, VOldIndex) then begin
        // keep only the statistics of the known connection (the record itself
        // always comes from the current enumeration); active = counters grown
        VNewRows[I].Stats := FConnectionRows[VOldIndex].Stats;
        if VConnections[I].HasByteCounters and (VTotalBytes <> VNewRows[I].Stats.PrevTotalBytes) then begin
          VNewRows[I].Stats.PrevTotalBytes := VTotalBytes;
          VNewRows[I].Stats.LastActivityTick := VNow;
        end;
      end else begin
        // the connection is observed for the first time; the byte counters
        // start accumulating on our side, so there is nothing to compare yet
        if FIsRefreshedOnce then begin
          VNewRows[I].Stats.FirstSeenTick := VNow;
        end else begin
          // the connections found by the very first refresh are not new: make
          // them as old as the highlight duration
          VNewRows[I].Stats.FirstSeenTick := TickDiff(VNow, cConnectionsHighlightDurationMSec);
        end;
        VNewRows[I].Stats.PrevTotalBytes := VTotalBytes;
        VNewRows[I].Stats.LastActivityTick := VNow;
      end;
      VNewRows[I].Connection := VConnections[I];
      VNewRows[I].Key := VKey;
    end;
  except
    VNewIndex.Free;
    raise;
  end;

  // the new rows and the new index replace the old ones only after the merge
  // loop is done (nothing can fail from here to the end of the swap)
  FConnectionRows := VNewRows;
  FRowIndex.Free;
  FRowIndex := VNewIndex;

  FLastRefreshTick := VNow;
  FIsRefreshedOnce := True;

  sgrdConnections.Perform(WM_SETREDRAW, 0, 0);
  try
    // the grid needs at least one row below the header: when there are no
    // connections, the placeholder row stays empty (see GetCellText)
    VGridRowCount := Length(FConnectionRows);
    if VGridRowCount = 0 then begin
      VGridRowCount := 1;
    end;
    Inc(VGridRowCount, sgrdConnections.FixedRows);
    if sgrdConnections.RowCount <> VGridRowCount then begin
      sgrdConnections.RowCount := VGridRowCount;
    end;

    // Restore the selection by the connection identity, not the row number;
    // a gone connection keeps the selection at the same row number
    if VHasSelectedKey and FRowIndex.TryGetValue(VSelectedKey, VIndex) then begin
      VTargetRow := VIndex + sgrdConnections.FixedRows;
      if sgrdConnections.Row <> VTargetRow then begin
        sgrdConnections.Row := VTargetRow;
      end;
    end;

    // Restore the list position after the selection: assigning the row may
    // scroll the grid to make the selected row visible
    if VKeepAtTop then begin
      if sgrdConnections.TopRow <> sgrdConnections.FixedRows then begin
        sgrdConnections.TopRow := sgrdConnections.FixedRows;
      end;
    end else if VHasTopKey and FRowIndex.TryGetValue(VTopKey, VIndex) then begin
      VTargetRow := VIndex + sgrdConnections.FixedRows;
      // the grid does not clamp TopRow on assignment: with the connections above
      // closed, the anchor may sit beyond the last scrollable position
      VTargetRow :=
        Max(
          sgrdConnections.FixedRows,
          Min(VTargetRow, sgrdConnections.RowCount - sgrdConnections.VisibleRowCount)
        );
      if sgrdConnections.TopRow <> VTargetRow then begin
        sgrdConnections.TopRow := VTargetRow;
      end;
    end;
  finally
    sgrdConnections.Perform(WM_SETREDRAW, 1, 0);
    sgrdConnections.Invalidate;
  end;
end;

end.
