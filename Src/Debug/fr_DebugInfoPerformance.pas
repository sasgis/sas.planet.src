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

unit fr_DebugInfoPerformance;

interface

uses
  Windows,
  SysUtils,
  Classes,
  IniFiles,
  Controls,
  Forms,
  StdCtrls,
  ExtCtrls,
  Grids,
  Menus,
  i_IDList,
  i_InterfaceListStatic,
  i_InterfaceListSimple,
  i_InternalPerformanceCounter,
  i_DebugInfoSubSystem,
  u_DebugInfoIniFunc;

type
  TfrDebugInfoPerformance = class(TFrame)
    sgrdDebugInfo: TStringGrid;
    pnlTop: TPanel;
    chkFilterByClass: TCheckBox;
    edtFilter: TEdit;
    pnlBottom: TPanel;
    btnReset: TButton;
    chkHideEmtyRows: TCheckBox;
    lblFiltering: TLabel;
    btnCopyToClipboard: TButton;
    btnSaveToFile: TButton;
    tmrRefresh: TTimer;
    pmFiltering: TPopupMenu;
    pmiCountIsGreaterOrEqual: TMenuItem;
    pmiCountReset: TMenuItem;
    pmiSep1: TMenuItem;
    pmiTotalIsGreaterOrEqual: TMenuItem;
    pmiTotalReset: TMenuItem;
    pmiSortBy: TMenuItem;
    pmiSortByTotalTime: TMenuItem;
    pmiSortByTotalAvg: TMenuItem;
    pmiSortByTotalCount: TMenuItem;
    pmiSortByUiTime: TMenuItem;
    pmiSortByUICount: TMenuItem;
    pmiSortByUiAvg: TMenuItem;
    pmiSortByName: TMenuItem;
    pmiSep2: TMenuItem;
    procedure btnResetClick(Sender: TObject);
    procedure btnCopyToClipboardClick(Sender: TObject);
    procedure btnSaveToFileClick(Sender: TObject);
    procedure tmrRefreshTimer(Sender: TObject);
    procedure chkFilterByClassClick(Sender: TObject);
    procedure edtFilterChange(Sender: TObject);
    procedure pmFilteringPopup(Sender: TObject);
    procedure pmiCountResetClick(Sender: TObject);
    procedure pmiTotalResetClick(Sender: TObject);
    procedure pmiCountIsGreaterOrEqualClick(Sender: TObject);
    procedure pmiTotalIsGreaterOrEqualClick(Sender: TObject);
    procedure SortByClick(Sender: TObject);
  private
    FDebugInfoSubSystem: IDebugInfoSubSystem;
    FUpdateGridCounter: IInternalPerformanceCounter;
    FPrevStateList: IIDInterfaceList;
    FCurrStateList: IInterfaceListSimple;
    FIsActive: Boolean;
    FIsAutoRefresh: Boolean;
  private
    FSortIndex: Integer;
    FMenuFiltering_MinimumCount: Integer;
    FMenuFiltering_EnabledCount: Boolean;
    FMenuFiltering_MinimumTotal: Double;
    FMenuFiltering_EnabledTotal: Boolean;
    FGridFilteringList: TStringList;
  private
    procedure UpdateTimerEnabled;
    procedure UpdateMenuFiltering;
    procedure UpdateGrid;
    procedure DoUpdateGrid;
    function UpdateGridRow(
      const ARow: Integer;
      const AName: string;
      const APrevData: IInternalPerformanceCounterStaticData;
      const ACurrData: IInternalPerformanceCounterStaticData
    ): Boolean;
    function GetPopupRow: Integer;
    procedure SortDataForGrid;

    procedure PrepareGridHeader;
    function GetLinesText(const ATop, ABottom: Integer): string;
  public
    constructor Create(
      AOwner: TComponent;
      const ADebugInfoSubSystem: IDebugInfoSubSystem;
      const APerfList: IInternalPerformanceCounterList
    ); reintroduce;
    destructor Destroy; override;

    procedure Refresh;
    procedure Activate;
    procedure Deactivate;

    procedure SetAutoRefresh(const AEnabled: Boolean);
    procedure Reset;

    procedure CopyToClipboard;
    procedure SaveToFile;

    procedure LoadSettings(const AIniFile: TIniFile);
    procedure SaveSettings(const AIniFile: TIniFile);

    procedure UpdateDoubleBuffered(const AIsAlphaBlend: Boolean);
  end;

implementation

uses
  Dialogs,
  u_ClipboardFunc,
  u_IDInterfaceList,
  u_InterfaceListSimple,
  u_SortFunc,
  u_GeoToStrFunc;

{$R *.dfm}

function _DoubleToStr(const AValue: Double): string; inline;
begin
  Result := FloatToStrF(AValue, ffFixed, 15, 8);
end;

function _TimeToStr(const ATime: TDateTime): string; inline;
begin
  Result := FormatDateTime('nn:ss.zzz', ATime);
end;

function CompareDataNames(const Item1, Item2: IInterface): Integer;
begin
  Result :=
    CompareStr(
      IInternalPerformanceCounterStaticData(Item1).Name,
      IInternalPerformanceCounterStaticData(Item2).Name
    );
end;

{ TfrDebugInfoPerformance }

constructor TfrDebugInfoPerformance.Create(
  AOwner: TComponent;
  const ADebugInfoSubSystem: IDebugInfoSubSystem;
  const APerfList: IInternalPerformanceCounterList
);
begin
  inherited Create(AOwner);

  FDebugInfoSubSystem := ADebugInfoSubSystem;

  FUpdateGridCounter := APerfList.CreateAndAddNewCounter('UpdateGrid');

  FMenuFiltering_EnabledCount := False;
  FMenuFiltering_EnabledTotal := False;

  FPrevStateList := TIDInterfaceList.Create(False);
  FCurrStateList := TInterfaceListSimple.Create;
  FSortIndex := 0;

  FGridFilteringList := TStringList.Create;

  sgrdDebugInfo.ColWidths[0] := 360;
  sgrdDebugInfo.RowCount := 2;
  sgrdDebugInfo.FixedRows := 1;

  sgrdDebugInfo.DoubleBuffered := True;

  UpdateMenuFiltering;
end;

destructor TfrDebugInfoPerformance.Destroy;
begin
  FreeAndNil(FGridFilteringList);
  inherited;
end;

function TfrDebugInfoPerformance.GetLinesText(const ATop, ABottom: Integer): string;

  procedure _AddLine(const AIndex: Integer);
  var
    VStr: string;
  begin
    if Length(Result) > 0 then begin
      Result := Result + #13#10;
    end;

    VStr := sgrdDebugInfo.Rows[AIndex].Text;
    VStr := StringReplace(VStr, #13, Chr(VK_TAB), [rfReplaceAll]);
    VStr := StringReplace(VStr, #10, Chr(VK_TAB), [rfReplaceAll]);
    Result := Result + VStr;
  end;

var
  I: Integer;
  VAddCurrent: Boolean;
begin
  VAddCurrent := True;
  Result := '';

  for I := ATop to ABottom do begin
    if I = sgrdDebugInfo.Row then begin
      VAddCurrent := False;
    end;

    _AddLine(I);
  end;

  if VAddCurrent then begin
    _AddLine(sgrdDebugInfo.Row);
  end;
end;

procedure TfrDebugInfoPerformance.CopyToClipboard;
begin
  CopyStringToClipboard(
    Handle,
    GetLinesText(sgrdDebugInfo.Selection.Top, sgrdDebugInfo.Selection.Bottom)
  );
end;

procedure TfrDebugInfoPerformance.SaveToFile;
var
  VText, VFileName: string;
  VList: TStringList;
begin
  VFileName := '';
  VText := GetLinesText(0, sgrdDebugInfo.RowCount - 1);

  with TSaveDialog.Create(Self) do begin
    try
      if Execute(Handle) then begin
        VFileName := FileName;
      end;
    finally
      Free;
    end;
  end;

  if Length(VFileName) > 0 then begin
    VList := TStringList.Create;
    try
      VList.Text := VText;
      VList.SaveToFile(VFileName, TEncoding.UTF8);
    finally
      VList.Free;
    end;
  end;
end;

procedure TfrDebugInfoPerformance.btnResetClick(Sender: TObject);
begin
  Reset;
end;

procedure TfrDebugInfoPerformance.btnCopyToClipboardClick(Sender: TObject);
begin
  CopyToClipboard;
end;

procedure TfrDebugInfoPerformance.btnSaveToFileClick(Sender: TObject);
begin
  SaveToFile;
end;

procedure TfrDebugInfoPerformance.tmrRefreshTimer(Sender: TObject);
begin
  Refresh;
end;

procedure TfrDebugInfoPerformance.Refresh;
begin
  UpdateGrid;
end;

procedure TfrDebugInfoPerformance.UpdateTimerEnabled;
begin
  tmrRefresh.Enabled := FIsActive and FIsAutoRefresh;
end;

procedure TfrDebugInfoPerformance.Activate;
begin
  FIsActive := True;
  UpdateTimerEnabled;
end;

procedure TfrDebugInfoPerformance.Deactivate;
begin
  FIsActive := False;
  UpdateTimerEnabled;
end;

procedure TfrDebugInfoPerformance.SetAutoRefresh(const AEnabled: Boolean);
begin
  FIsAutoRefresh := AEnabled;
  UpdateTimerEnabled;
end;

procedure TfrDebugInfoPerformance.Reset;
var
  I: Integer;
  VList: IInterfaceListStatic;
  VItem: IInternalPerformanceCounterStaticData;
begin
  sgrdDebugInfo.RowCount := 2;
  sgrdDebugInfo.FixedRows := 1;
  VList := FDebugInfoSubSystem.GetStaticDataList;
  FPrevStateList.Clear;
  if Assigned(VList) then begin
    for I := 0 to VList.Count - 1 do begin
      VItem := IInternalPerformanceCounterStaticData(VList[I]);
      FPrevStateList.Add(VItem.Id, VItem);
    end;
  end;
  UpdateGrid;
end;

procedure TfrDebugInfoPerformance.LoadSettings(const AIniFile: TIniFile);
begin
  edtFilter.Text := AIniFile.ReadString(cIniFileSection, 'FilterText', '');
  chkFilterByClass.Checked := AIniFile.ReadBool(cIniFileSection, 'FilterByClass', False);
  chkHideEmtyRows.Checked := AIniFile.ReadBool(cIniFileSection, 'HideEmptyRows', True);
  LoadGridColumnWidths(AIniFile, sgrdDebugInfo, 'PerformanceColumnWidths');
end;

procedure TfrDebugInfoPerformance.SaveSettings(const AIniFile: TIniFile);
begin
  AIniFile.WriteString(cIniFileSection, 'FilterText', edtFilter.Text);
  AIniFile.WriteBool(cIniFileSection, 'FilterByClass', chkFilterByClass.Checked);
  AIniFile.WriteBool(cIniFileSection, 'HideEmptyRows', chkHideEmtyRows.Checked);
  SaveGridColumnWidths(AIniFile, sgrdDebugInfo, 'PerformanceColumnWidths');
end;

procedure TfrDebugInfoPerformance.UpdateDoubleBuffered(const AIsAlphaBlend: Boolean);
begin
  sgrdDebugInfo.DoubleBuffered := not AIsAlphaBlend;
end;

procedure TfrDebugInfoPerformance.edtFilterChange(Sender: TObject);
begin
  chkFilterByClass.Checked := edtFilter.Text <> '';
  chkFilterByClassClick(nil);
end;

procedure TfrDebugInfoPerformance.chkFilterByClassClick(Sender: TObject);
begin
  if chkFilterByClass.Checked then begin
    FGridFilteringList.Clear;
    FGridFilteringList.Delimiter := ';';
    FGridFilteringList.StrictDelimiter := True;
    FGridFilteringList.DelimitedText := edtFilter.Text;
  end;
end;

procedure TfrDebugInfoPerformance.pmFilteringPopup(Sender: TObject);
begin
  pmiCountReset.Visible := FMenuFiltering_EnabledCount;
  if FMenuFiltering_EnabledCount then begin
    pmiCountReset.Caption := pmiCountReset.Hint + ' (>=' + IntToStr(FMenuFiltering_MinimumCount) + ')';
  end;

  pmiTotalReset.Visible := FMenuFiltering_EnabledTotal;
  if FMenuFiltering_EnabledTotal then begin
    pmiTotalReset.Caption := pmiTotalReset.Hint + ' (>=' + _TimeToStr(FMenuFiltering_MinimumTotal) + ')';
  end;
end;

procedure TfrDebugInfoPerformance.pmiCountIsGreaterOrEqualClick(Sender: TObject);
var
  VRow: Integer;
  VText: string;
begin
  VRow := GetPopupRow;
  if VRow >= 0 then begin
    try
      VText := sgrdDebugInfo.Cells[1, VRow];
      if TryStrToInt(VText, VRow) then begin
        FMenuFiltering_MinimumCount := VRow;
        FMenuFiltering_EnabledCount := True;
        UpdateMenuFiltering;
      end;
    except
      //
    end;
  end;

  if FMenuFiltering_EnabledCount then begin
    UpdateGrid;
  end;
end;

procedure TfrDebugInfoPerformance.pmiCountResetClick(Sender: TObject);
begin
  FMenuFiltering_EnabledCount := False;
  UpdateMenuFiltering;
  UpdateGrid;
end;

procedure TfrDebugInfoPerformance.pmiTotalIsGreaterOrEqualClick(Sender: TObject);
var
  VRow, VInt: Integer;
  VText: string;
  VValue: Double;
begin
  VRow := GetPopupRow;
  if VRow >= 0 then begin
    try
      VText := sgrdDebugInfo.Cells[5, VRow];
      VRow := Pos(':', VText);
      if (VRow > 0) then begin
        VInt := StrToInt(Copy(VText, 1, VRow - 1));
        Delete(VText, 1, VRow);
      end else begin
        VInt := 0;
      end;

      if TryStrPointToFloat(VText, VValue) then begin
        FMenuFiltering_MinimumTotal := (VValue + VInt) / (24 * 60 * 60);
        FMenuFiltering_EnabledTotal := True;
        UpdateMenuFiltering;
      end;
    except
      //
    end;
  end;

  if FMenuFiltering_EnabledTotal then begin
    UpdateGrid;
  end;
end;

procedure TfrDebugInfoPerformance.pmiTotalResetClick(Sender: TObject);
begin
  FMenuFiltering_EnabledTotal := False;
  UpdateMenuFiltering;
  UpdateGrid;
end;

procedure TfrDebugInfoPerformance.SortByClick(Sender: TObject);
var
  VSortIndex: Integer;
begin
  VSortIndex := FSortIndex;
  if Assigned(Sender) and (Sender is TComponent) then begin
    VSortIndex := TComponent(Sender).Tag;
    if (VSortIndex < 0) or (VSortIndex > 6) then begin
      VSortIndex := FSortIndex;
    end;
  end;
  if FSortIndex <> VSortIndex then begin
    FSortIndex := VSortIndex;
    UpdateGrid;
  end;
end;

procedure TfrDebugInfoPerformance.PrepareGridHeader;
begin
  sgrdDebugInfo.Cells[0, 0] := 'Class';
  sgrdDebugInfo.Cells[1, 0] := 'Count';
  sgrdDebugInfo.Cells[2, 0] := 'Time avg, s';
  sgrdDebugInfo.Cells[3, 0] := 'Time total';
  sgrdDebugInfo.Cells[4, 0] := 'UI Count';
  sgrdDebugInfo.Cells[5, 0] := 'UI Time avg, s';
  sgrdDebugInfo.Cells[6, 0] := 'UI Time total';
  sgrdDebugInfo.Cells[7, 0] := 'Time max, s';
  sgrdDebugInfo.Cells[8, 0] := 'Time min, s';
  sgrdDebugInfo.Cells[9, 0] := 'Time last, s';
end;

procedure TfrDebugInfoPerformance.SortDataForGrid;
var
  VSortMeasureInteger: array of Integer;
  VSortMeasureDouble: array of Double;
  I: Integer;
  VPrevData, VCurrData: IInternalPerformanceCounterStaticData;
  VId: NativeInt;
  VValueInteger: Integer;
  VValueDouble: Double;
begin
  if FSortIndex = 0 then begin
    SortInterfaceListByCompareFunction(FCurrStateList, CompareDataNames);
  end else begin
    if FSortIndex in [1, 4] then begin
      SetLength(VSortMeasureInteger, FCurrStateList.Count);
    end else begin
      SetLength(VSortMeasureDouble, FCurrStateList.Count);
    end;
    for I := 0 to FCurrStateList.Count - 1 do begin
      VCurrData := IInternalPerformanceCounterStaticData(FCurrStateList.Items[I]);
      VId := VCurrData.Id;
      VPrevData := IInternalPerformanceCounterStaticData(FPrevStateList.GetByID(VId));
      if FSortIndex in [1, 2, 3] then begin
        VValueInteger := VCurrData.Counter;
        VValueDouble := VCurrData.TotalTime;
      end else begin
        VValueInteger := VCurrData.CounterInMain;
        VValueDouble := VCurrData.TotalTimeInMain;
      end;
      if Assigned(VPrevData) then begin
        if FSortIndex in [2, 3] then begin
          VValueInteger := VValueInteger - Integer(VPrevData.Counter);
          VValueDouble := VValueDouble - VPrevData.TotalTime;
        end else begin
          VValueInteger := VValueInteger - Integer(VPrevData.CounterInMain);
          VValueDouble := VValueDouble - VPrevData.TotalTimeInMain;
        end;
      end;
      if FSortIndex in [1, 4] then begin
        VSortMeasureInteger[I] := -VValueInteger;
      end else
      if FSortIndex in [2, 5] then begin
        if VValueInteger <> 0 then begin
          VSortMeasureDouble[I] := -VValueDouble / VValueInteger;
        end else begin
          VSortMeasureDouble[I] := 0;
        end;
      end else begin
        VSortMeasureDouble[I] := -VValueDouble;
      end;
    end;
    if FSortIndex in [1, 4] then begin
      SortInterfaceListByIntegerMeasure(FCurrStateList, VSortMeasureInteger);
    end else begin
      SortInterfaceListByDoubleMeasure(FCurrStateList, VSortMeasureDouble);
    end;
  end;
end;

procedure TfrDebugInfoPerformance.UpdateGrid;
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

procedure TfrDebugInfoPerformance.DoUpdateGrid;
var
  I: Integer;
  VLastRow: Integer;
  VId: NativeInt;
  VName: string;
  VCurrStaticData: IInterfaceListStatic;
  VPrevData, VCurrData: IInternalPerformanceCounterStaticData;
begin
  sgrdDebugInfo.BeginUpdate;
  try
    PrepareGridHeader;
    if FDebugInfoSubSystem = nil then begin
      Exit;
    end;

    // the snapshot is taken inside the counted operation, so the own row of
    // the counter is always one refresh behind
    VCurrStaticData := FDebugInfoSubSystem.GetStaticDataList;

    FCurrStateList.Clear;
    FCurrStateList.AddListStatic(VCurrStaticData);
    SortDataForGrid;

    VLastRow := sgrdDebugInfo.FixedRows;
    for I := 0 to FCurrStateList.Count - 1 do begin
      VCurrData := IInternalPerformanceCounterStaticData(FCurrStateList.Items[I]);
      VName := VCurrData.Name;
      VId := VCurrData.Id;
      VPrevData := IInternalPerformanceCounterStaticData(FPrevStateList.GetByID(VId));
      if UpdateGridRow(VLastRow, VName, VPrevData, VCurrData) then begin
        Inc(VLastRow);
      end;
    end;
    if VLastRow < sgrdDebugInfo.RowCount then begin
      if VLastRow = sgrdDebugInfo.FixedRows then begin
        sgrdDebugInfo.RowCount := VLastRow + 1;
        sgrdDebugInfo.Rows[VLastRow].Clear;
      end else begin
        sgrdDebugInfo.RowCount := VLastRow;
      end;
    end;
  finally
    sgrdDebugInfo.EndUpdate;
  end;
end;

function TfrDebugInfoPerformance.UpdateGridRow(
  const ARow: Integer;
  const AName: string;
  const APrevData: IInternalPerformanceCounterStaticData;
  const ACurrData: IInternalPerformanceCounterStaticData
): Boolean;
var
  I: Integer;
  VIgnoreItem: Boolean;
  VCount: Cardinal;
  VTime: TDateTime;
  VCountInMain: Cardinal;
  VTimeInMain: TDateTime;
  VMax: TDateTime;
  VMin: TDateTime;
  VLast: TDateTime;
  VAvgTime: Extended;
begin
  Result := False;

  if chkFilterByClass.Checked and (FGridFilteringList.Count > 0) then begin
    VIgnoreItem := True;
    for I := 0 to FGridFilteringList.Count - 1 do begin
      if Pos(FGridFilteringList.Strings[I], AName) > 0 then begin
        VIgnoreItem := False;
        Break;
      end;
    end;
    if VIgnoreItem then begin
      Exit;
    end;
  end;

  if ACurrData <> nil then begin
    VCount := ACurrData.Counter;
    VTime := ACurrData.TotalTime;
    VCountInMain := ACurrData.CounterInMain;
    VTimeInMain := ACurrData.TotalTimeInMain;
    VMax := ACurrData.MaxTime;
    VMin := ACurrData.MinTime;
    VLast := ACurrData.LastTime;
  end else begin
    VCount := 0;
    VTime := 0;
    VCountInMain := 0;
    VTimeInMain := 0;
    VMax := 0;
    VMin := 0;
    VLast := 0;
  end;

  if APrevData <> nil then begin
    VCount := VCount - APrevData.Counter;
    VTime := VTime - APrevData.TotalTime;
    VCountInMain := VCountInMain - APrevData.CounterInMain;
    VTimeInMain := VTimeInMain - APrevData.TotalTimeInMain;
  end;

  if not chkHideEmtyRows.Checked or (VCount > 0) then begin
    if (not FMenuFiltering_EnabledCount) or (Integer(VCount) >= FMenuFiltering_MinimumCount) then begin
      if (not FMenuFiltering_EnabledTotal) or (VTime >= FMenuFiltering_MinimumTotal) then begin
        if sgrdDebugInfo.RowCount <= ARow then begin
          if ARow < 256 then begin
            sgrdDebugInfo.RowCount := ARow + 64;
          end else begin
            sgrdDebugInfo.RowCount := ARow * 2;
          end;
        end;
        sgrdDebugInfo.Cells[0, ARow] := AName;
        if VCount > 0 then begin
          sgrdDebugInfo.Cells[1, ARow] := IntToStr(VCount);
          VAvgTime := VTime / VCount * 24 * 60 * 60;
          sgrdDebugInfo.Cells[2, ARow] := _DoubleToStr(VAvgTime);
          sgrdDebugInfo.Cells[3, ARow] := _TimeToStr(VTime);
          if VCountInMain > 0 then begin
            sgrdDebugInfo.Cells[4, ARow] := IntToStr(VCountInMain);
            VAvgTime := VTimeInMain / VCountInMain * 24 * 60 * 60;
            sgrdDebugInfo.Cells[5, ARow] := _DoubleToStr(VAvgTime);
            sgrdDebugInfo.Cells[6, ARow] := _TimeToStr(VTimeInMain);
          end else begin
            sgrdDebugInfo.Cells[4, ARow] := '';
            sgrdDebugInfo.Cells[5, ARow] := '';
            sgrdDebugInfo.Cells[6, ARow] := '';
          end;
          sgrdDebugInfo.Cells[7, ARow] := _DoubleToStr(VMax * 24 * 60 * 60);
          sgrdDebugInfo.Cells[8, ARow] := _DoubleToStr(VMin * 24 * 60 * 60);
          sgrdDebugInfo.Cells[9, ARow] := _DoubleToStr(VLast * 24 * 60 * 60);
        end else begin
          sgrdDebugInfo.Cells[1, ARow] := '';
          sgrdDebugInfo.Cells[2, ARow] := '';
          sgrdDebugInfo.Cells[3, ARow] := '';
          sgrdDebugInfo.Cells[4, ARow] := '';
          sgrdDebugInfo.Cells[5, ARow] := '';
          sgrdDebugInfo.Cells[6, ARow] := '';
          sgrdDebugInfo.Cells[7, ARow] := '';
          sgrdDebugInfo.Cells[8, ARow] := '';
          sgrdDebugInfo.Cells[9, ARow] := '';
        end;
        Result := True;
      end;
    end;
  end;
end;

procedure TfrDebugInfoPerformance.UpdateMenuFiltering;
begin
  if FMenuFiltering_EnabledCount or FMenuFiltering_EnabledTotal then begin
    lblFiltering.Caption := lblFiltering.Hint;
  end else begin
    lblFiltering.Caption := '';
  end;
end;

function TfrDebugInfoPerformance.GetPopupRow: Integer;
var
  VPoint: TPoint;
  VCol: Integer;
begin
  VPoint := pmFiltering.PopupPoint;
  VPoint := sgrdDebugInfo.ScreenToClient(VPoint);
  sgrdDebugInfo.MouseToCell(VPoint.X, VPoint.Y, VCol, Result);
end;

end.
