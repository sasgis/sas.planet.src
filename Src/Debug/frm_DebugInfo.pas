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

unit frm_DebugInfo;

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
  ComCtrls,
  i_DebugInfoSubSystem,
  u_DebugInfoIniFunc,
  fr_DebugInfoPerformance,
  fr_DebugInfoConnections;

type
  TfrmDebugInfo = class(TForm)
    pctlMain: TPageControl;
    tsPerformance: TTabSheet;
    tsConnections: TTabSheet;
    pnlBottom: TPanel;
    chkAlphaBlend: TCheckBox;
    chkStopCountingOnClose: TCheckBox;
    chkAutoRefresh: TCheckBox;
    btnRefresh: TButton;
    procedure FormShow(Sender: TObject);
    procedure pctlMainChange(Sender: TObject);
    procedure chkAlphaBlendClick(Sender: TObject);
    procedure FormHide(Sender: TObject);
    procedure chkAutoRefreshClick(Sender: TObject);
    procedure btnRefreshClick(Sender: TObject);
  private
    FSettingsLoaded: Boolean;
    FPerformanceFrame: TfrDebugInfoPerformance;
    FConnectionsFrame: TfrDebugInfoConnections;
  private
    procedure RefreshActiveFrame;
    procedure RefreshAllFrames;

    procedure ActivateAllFrames;
    procedure DeactivateAllFrames;

    procedure SetAutoRefreshForAllFrames(const AEnabled: Boolean);

    procedure LoadSettingsFromIni;
    procedure SaveSettingsToIni;
  public
    constructor Create(
      AOwner: TComponent;
      const ADebugInfoSubSystem: IDebugInfoSubSystem
    ); reintroduce;
  end;

implementation

{$R *.dfm}

uses
  Math,
  i_InternalPerformanceCounter;

constructor TfrmDebugInfo.Create(
  AOwner: TComponent;
  const ADebugInfoSubSystem: IDebugInfoSubSystem
);
var
  VPerfList: IInternalPerformanceCounterList;
begin
  Assert(ADebugInfoSubSystem <> nil);

  inherited Create(AOwner);

  VPerfList := ADebugInfoSubSystem.RootCounterList.CreateAndAddNewSubList('DebugInfo');

  FPerformanceFrame :=
    TfrDebugInfoPerformance.Create(
      Self,
      ADebugInfoSubSystem,
      VPerfList.CreateAndAddNewSubList('Performance')
    );

  FPerformanceFrame.Parent := tsPerformance;
  FPerformanceFrame.Align := alClient;

  FConnectionsFrame :=
    TfrDebugInfoConnections.Create(
      Self,
      VPerfList.CreateAndAddNewSubList('Connections')
    );

  FConnectionsFrame.Parent := tsConnections;
  FConnectionsFrame.Align := alClient;

  FSettingsLoaded := False;
end;

procedure TfrmDebugInfo.pctlMainChange(Sender: TObject);
begin
  RefreshActiveFrame;
end;

procedure TfrmDebugInfo.ActivateAllFrames;
begin
  FConnectionsFrame.Activate;
  FPerformanceFrame.Activate;
end;

procedure TfrmDebugInfo.DeactivateAllFrames;
begin
  FConnectionsFrame.Deactivate;
  FPerformanceFrame.Deactivate;
end;

procedure TfrmDebugInfo.FormHide(Sender: TObject);
begin
  if chkStopCountingOnClose.Checked then begin
    DeactivateAllFrames;
  end;
  SaveSettingsToIni;
end;

procedure TfrmDebugInfo.FormShow(Sender: TObject);
begin
  if not FSettingsLoaded then begin
    FSettingsLoaded := True;
    LoadSettingsFromIni;
  end;
  ActivateAllFrames;
  RefreshActiveFrame;
end;

procedure TfrmDebugInfo.RefreshActiveFrame;
begin
  if pctlMain.ActivePage = tsConnections then begin
    FConnectionsFrame.Refresh;
  end else begin
    FPerformanceFrame.Refresh;
  end;
end;

procedure TfrmDebugInfo.RefreshAllFrames;
begin
  FConnectionsFrame.Refresh;
  FPerformanceFrame.Refresh;
end;

procedure TfrmDebugInfo.SetAutoRefreshForAllFrames(const AEnabled: Boolean);
begin
  FConnectionsFrame.SetAutoRefresh(AEnabled);
  FPerformanceFrame.SetAutoRefresh(AEnabled);
end;

procedure TfrmDebugInfo.chkAutoRefreshClick(Sender: TObject);
begin
  SetAutoRefreshForAllFrames(chkAutoRefresh.Checked);
end;

procedure TfrmDebugInfo.btnRefreshClick(Sender: TObject);
begin
  RefreshAllFrames;
end;

procedure TfrmDebugInfo.LoadSettingsFromIni;
var
  VIniFile: TIniFile;
  VAlphaBlend: Boolean;
  VActiveTabIndex: Integer;
begin
  VIniFile := TIniFile.Create(ExtractFilePath(ParamStr(0)) + cIniFileName);
  try
    Self.Width := VIniFile.ReadInteger(cIniFileSection, 'FormWidth', Self.Width);
    Self.Height := VIniFile.ReadInteger(cIniFileSection, 'FormHeight', Self.Height);
    VAlphaBlend := VIniFile.ReadBool(cIniFileSection, 'AlphaBlend', False);

    chkAlphaBlend.Checked := VAlphaBlend;
    Self.AlphaBlend := VAlphaBlend;

    FConnectionsFrame.UpdateDoubleBuffered(VAlphaBlend);
    FPerformanceFrame.UpdateDoubleBuffered(VAlphaBlend);

    chkStopCountingOnClose.Checked := VIniFile.ReadBool(cIniFileSection, 'StopCountingOnClose', True);
    chkAutoRefresh.Checked := VIniFile.ReadBool(cIniFileSection, 'AutoRefresh', True);

    pctlMain.OnChange := nil;
    try
      VActiveTabIndex := VIniFile.ReadInteger(cIniFileSection, 'ActiveTabIndex', 0);
      pctlMain.ActivePageIndex := Max(0, Min(pctlMain.PageCount - 1, VActiveTabIndex));
    finally
      pctlMain.OnChange := Self.pctlMainChange;
    end;

    FPerformanceFrame.LoadSettings(VIniFile);
    FConnectionsFrame.LoadSettings(VIniFile);

    SetAutoRefreshForAllFrames(chkAutoRefresh.Checked);
  finally
    VIniFile.Free;
  end;
end;

procedure TfrmDebugInfo.SaveSettingsToIni;
var
  VIniFile: TIniFile;
begin
  if not FSettingsLoaded then begin
    Exit;
  end;

  VIniFile := TIniFile.Create(ExtractFilePath(ParamStr(0)) + cIniFileName);
  try
    VIniFile.WriteInteger(cIniFileSection, 'FormWidth', Self.Width);
    VIniFile.WriteInteger(cIniFileSection, 'FormHeight', Self.Height);
    VIniFile.WriteInteger(cIniFileSection, 'ActiveTabIndex', pctlMain.ActivePageIndex);
    VIniFile.WriteBool(cIniFileSection, 'AlphaBlend', chkAlphaBlend.Checked);
    VIniFile.WriteBool(cIniFileSection, 'StopCountingOnClose', chkStopCountingOnClose.Checked);
    VIniFile.WriteBool(cIniFileSection, 'AutoRefresh', chkAutoRefresh.Checked);

    FPerformanceFrame.SaveSettings(VIniFile);
    FConnectionsFrame.SaveSettings(VIniFile);
  finally
    VIniFile.Free;
  end;
end;

procedure TfrmDebugInfo.chkAlphaBlendClick(Sender: TObject);
begin
  Self.AlphaBlend := chkAlphaBlend.Checked;
  FConnectionsFrame.UpdateDoubleBuffered(Self.AlphaBlend);
  FPerformanceFrame.UpdateDoubleBuffered(Self.AlphaBlend);
end;

end.
