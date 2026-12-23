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

unit fr_GeoCalc;

interface

uses
  Windows,
  Messages,
  SysUtils,
  Variants,
  Classes,
  Graphics,
  Controls,
  Forms,
  Dialogs,
  StdCtrls,
  ExtCtrls,
  Spin,
  i_LanguageManager,
  i_GeoCalcConfig,
  u_CommonFormAndFrameParents;

type
  TfrGeoCalc = class(TFrame)
    lblDistanceAlg: TLabel;
    cbbDistanceAlg: TComboBox;
    lblAreaAlg: TLabel;
    cbbAreaAlg: TComboBox;
    chkFixSelfIntersections: TCheckBox;
    chkUseCache: TCheckBox;
    lblCacheMaxEntries: TLabel;
    seCacheMaxEntries: TSpinEdit;
    rgDatum: TRadioGroup;
    flwpnlCacheSize: TFlowPanel;
    flwpnlDistAlg: TFlowPanel;
    flwpnlAreaAlg: TFlowPanel;
    procedure chkUseCacheClick(Sender: TObject);
  private
    FGeoCalcConfig: IGeoCalcConfig;
    procedure FillDistanceAlgItems;
    procedure FillAreaAlgItems;
    procedure UpdateControlsEnabled;
  public
    constructor Create(
      const ALanguageManager: ILanguageManager;
      const AGeoCalcConfig: IGeoCalcConfig
    ); reintroduce;
  public
    procedure Init;
    procedure CancelChanges;
    procedure ApplyChanges;
  end;

implementation

{$R *.dfm}

{ TfrGeoCalc }

constructor TfrGeoCalc.Create(
  const ALanguageManager: ILanguageManager;
  const AGeoCalcConfig: IGeoCalcConfig
);
begin
  Assert(Assigned(AGeoCalcConfig));

  inherited Create(ALanguageManager);

  FGeoCalcConfig := AGeoCalcConfig;

  FillDistanceAlgItems;
  FillAreaAlgItems;

  FPropertyState := CreateComponentPropertyState(
    Self, [], [], True, False, True, True
  );
end;

procedure TfrGeoCalc.FillDistanceAlgItems;
begin
  cbbDistanceAlg.Items.Clear;
  cbbDistanceAlg.Items.Add('Vincenty');
  cbbDistanceAlg.Items.Add('Karney (GeographicLib)');
  cbbDistanceAlg.DropDownCount := cbbDistanceAlg.Items.Count;
end;

procedure TfrGeoCalc.FillAreaAlgItems;
begin
  cbbAreaAlg.Items.Clear;
  cbbAreaAlg.Items.Add('GRASS / QGIS');
  cbbAreaAlg.Items.Add('Karney (GeographicLib)');
  cbbAreaAlg.DropDownCount := cbbAreaAlg.Items.Count;
end;

procedure TfrGeoCalc.Init;
begin
  cbbDistanceAlg.ItemIndex := Ord(FGeoCalcConfig.DistanceAlg);
  cbbAreaAlg.ItemIndex := Ord(FGeoCalcConfig.AreaAlg);
  rgDatum.ItemIndex := Ord(FGeoCalcConfig.DatumSource);
  chkFixSelfIntersections.Checked := FGeoCalcConfig.FixSelfIntersections;
  chkUseCache.Checked := FGeoCalcConfig.UseCache;
  seCacheMaxEntries.Value := FGeoCalcConfig.CacheMaxEntries;

  UpdateControlsEnabled;
end;

procedure TfrGeoCalc.CancelChanges;
begin
  // nothing to rollback
end;

procedure TfrGeoCalc.ApplyChanges;
var
  VCacheMaxEntries: Integer;
begin
  if cbbDistanceAlg.ItemIndex >= 0 then begin
    FGeoCalcConfig.DistanceAlg := TGeoCalcDistanceAlg(cbbDistanceAlg.ItemIndex);
  end;

  if cbbAreaAlg.ItemIndex >= 0 then begin
    FGeoCalcConfig.AreaAlg := TGeoCalcAreaAlg(cbbAreaAlg.ItemIndex);
  end;

  if rgDatum.ItemIndex >= 0 then begin
    FGeoCalcConfig.DatumSource := TGeoCalcDatumSource(rgDatum.ItemIndex);
  end;

  FGeoCalcConfig.FixSelfIntersections := chkFixSelfIntersections.Checked;
  FGeoCalcConfig.UseCache := chkUseCache.Checked;

  VCacheMaxEntries := seCacheMaxEntries.Value;
  if VCacheMaxEntries < 1 then begin
    VCacheMaxEntries := 1;
  end;
  if VCacheMaxEntries > CGeoCalcCacheMaxEntriesLimit then begin
    VCacheMaxEntries := CGeoCalcCacheMaxEntriesLimit;
  end;
  FGeoCalcConfig.CacheMaxEntries := VCacheMaxEntries;
end;

procedure TfrGeoCalc.chkUseCacheClick(Sender: TObject);
begin
  UpdateControlsEnabled;
end;

procedure TfrGeoCalc.UpdateControlsEnabled;
begin
  lblCacheMaxEntries.Enabled := chkUseCache.Checked;
  seCacheMaxEntries.Enabled := chkUseCache.Checked;
end;

end.
