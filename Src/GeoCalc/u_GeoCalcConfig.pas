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

unit u_GeoCalcConfig;

interface

uses
  i_GeoCalcConfig,
  i_ConfigDataProvider,
  i_ConfigDataWriteProvider,
  u_ConfigDataElementBase;

type
  TGeoCalcConfig = class(TConfigDataElementWithStaticBase, IGeoCalcConfig)
  private
    FDatumSource: TGeoCalcDatumSource;
    FDistanceAlg: TGeoCalcDistanceAlg;
    FAreaAlg: TGeoCalcAreaAlg;
    FFixSelfIntersections: Boolean;
    FUseCache: Boolean;
    FCacheMaxEntries: Integer;
  private
    { IGeoCalcConfig }
    function GetDatumSource: TGeoCalcDatumSource;
    procedure SetDatumSource(const AValue: TGeoCalcDatumSource);

    function GetDistanceAlg: TGeoCalcDistanceAlg;
    procedure SetDistanceAlg(const AValue: TGeoCalcDistanceAlg);

    function GetAreaAlg: TGeoCalcAreaAlg;
    procedure SetAreaAlg(const AValue: TGeoCalcAreaAlg);

    function GetFixSelfIntersections: Boolean;
    procedure SetFixSelfIntersections(const AValue: Boolean);

    function GetUseCache: Boolean;
    procedure SetUseCache(const AValue: Boolean);

    function GetCacheMaxEntries: Integer;
    procedure SetCacheMaxEntries(const AValue: Integer);

    function GetStatic: IGeoCalcConfigStatic;
  protected
    function CreateStatic: IInterface; override;
    procedure DoReadConfig(const AConfigData: IConfigDataProvider); override;
    procedure DoWriteConfig(const AConfigData: IConfigDataWriteProvider); override;
  public
    constructor Create;
  end;

implementation

uses
  u_BaseInterfacedObject;

type
  TGeoCalcConfigStatic = class(TBaseInterfacedObject, IGeoCalcConfigStatic)
  private
    FDatumSource: TGeoCalcDatumSource;
    FDistanceAlg: TGeoCalcDistanceAlg;
    FAreaAlg: TGeoCalcAreaAlg;
    FFixSelfIntersections: Boolean;
    FUseCache: Boolean;
    FCacheMaxEntries: Integer;
  private
    { IGeoCalcConfigStatic }
    function GetDatumSource: TGeoCalcDatumSource;
    function GetDistanceAlg: TGeoCalcDistanceAlg;
    function GetAreaAlg: TGeoCalcAreaAlg;
    function GetFixSelfIntersections: Boolean;
    function GetUseCache: Boolean;
    function GetCacheMaxEntries: Integer;
  public
    constructor Create(
      const ADatumSource: TGeoCalcDatumSource;
      const ADistanceAlg: TGeoCalcDistanceAlg;
      const AAreaAlg: TGeoCalcAreaAlg;
      const AFixSelfIntersections: Boolean;
      const AUseCache: Boolean;
      const ACacheMaxEntries: Integer
    );
  end;

{ TGeoCalcConfigStatic }

constructor TGeoCalcConfigStatic.Create(
  const ADatumSource: TGeoCalcDatumSource;
  const ADistanceAlg: TGeoCalcDistanceAlg;
  const AAreaAlg: TGeoCalcAreaAlg;
  const AFixSelfIntersections: Boolean;
  const AUseCache: Boolean;
  const ACacheMaxEntries: Integer
);
begin
  inherited Create;
  FDatumSource := ADatumSource;
  FDistanceAlg := ADistanceAlg;
  FAreaAlg := AAreaAlg;
  FFixSelfIntersections := AFixSelfIntersections;
  FUseCache := AUseCache;
  FCacheMaxEntries := ACacheMaxEntries;
end;

function TGeoCalcConfigStatic.GetDatumSource: TGeoCalcDatumSource;
begin
  Result := FDatumSource;
end;

function TGeoCalcConfigStatic.GetDistanceAlg: TGeoCalcDistanceAlg;
begin
  Result := FDistanceAlg;
end;

function TGeoCalcConfigStatic.GetAreaAlg: TGeoCalcAreaAlg;
begin
  Result := FAreaAlg;
end;

function TGeoCalcConfigStatic.GetFixSelfIntersections: Boolean;
begin
  Result := FFixSelfIntersections;
end;

function TGeoCalcConfigStatic.GetUseCache: Boolean;
begin
  Result := FUseCache;
end;

function TGeoCalcConfigStatic.GetCacheMaxEntries: Integer;
begin
  Result := FCacheMaxEntries;
end;

{ TGeoCalcConfig }

constructor TGeoCalcConfig.Create;
begin
  inherited Create;
  FDatumSource := dsWGS84;
  FDistanceAlg := daVincenty;
  FAreaAlg := aaQGIS;
  FFixSelfIntersections := False;
  FUseCache := True;
  FCacheMaxEntries := CGeoCalcCacheMaxEntriesDefault;
end;

procedure TGeoCalcConfig.DoReadConfig(const AConfigData: IConfigDataProvider);
var
  VDistanceAlg: TGeoCalcDistanceAlg;
  VAreaAlg: TGeoCalcAreaAlg;
  VCacheMaxEntries: Integer;
begin
  inherited;

  if not Assigned(AConfigData) then begin
    Exit;
  end;

  LockWrite;
  try
    FDatumSource := TGeoCalcDatumSource(AConfigData.ReadInteger('DatumSource', Integer(FDatumSource)));
    if not (FDatumSource in [dsWGS84, dsZMP]) then begin
      FDatumSource := dsWGS84;
    end;

    VDistanceAlg := TGeoCalcDistanceAlg(AConfigData.ReadInteger('DistanceAlg', Integer(FDistanceAlg)));
    if not (VDistanceAlg in [daVincenty, daGeographicLib]) then begin
      VDistanceAlg := daGeographicLib;
    end;
    FDistanceAlg := VDistanceAlg;

    VAreaAlg := TGeoCalcAreaAlg(AConfigData.ReadInteger('AreaAlg', Integer(FAreaAlg)));
    if not (VAreaAlg in [aaQGIS, aaGeographicLib]) then begin
      VAreaAlg := aaQGIS;
    end;
    FAreaAlg := VAreaAlg;

    FFixSelfIntersections := AConfigData.ReadBool('FixSelfIntersections', FFixSelfIntersections);
    FUseCache := AConfigData.ReadBool('UseCache', FUseCache);

    VCacheMaxEntries := AConfigData.ReadInteger('CacheMaxEntries', FCacheMaxEntries);
    if (VCacheMaxEntries < 1) or (VCacheMaxEntries > CGeoCalcCacheMaxEntriesLimit) then begin
      VCacheMaxEntries := CGeoCalcCacheMaxEntriesDefault;
    end;
    FCacheMaxEntries := VCacheMaxEntries;

    SetChanged;
  finally
    UnlockWrite;
  end;
end;

procedure TGeoCalcConfig.DoWriteConfig(const AConfigData: IConfigDataWriteProvider);
begin
  inherited;

  LockRead;
  try
    AConfigData.WriteInteger('DatumSource', Integer(FDatumSource));
    AConfigData.WriteInteger('DistanceAlg', Integer(FDistanceAlg));
    AConfigData.WriteInteger('AreaAlg', Integer(FAreaAlg));
    AConfigData.WriteBool('FixSelfIntersections', FFixSelfIntersections);
    AConfigData.WriteBool('UseCache', FUseCache);
    AConfigData.WriteInteger('CacheMaxEntries', FCacheMaxEntries);
  finally
    UnlockRead;
  end;
end;

function TGeoCalcConfig.GetDatumSource: TGeoCalcDatumSource;
begin
  LockRead;
  try
    Result := FDatumSource;
  finally
    UnlockRead;
  end;
end;

procedure TGeoCalcConfig.SetDatumSource(const AValue: TGeoCalcDatumSource);
begin
  LockWrite;
  try
    if AValue <> FDatumSource then begin
      FDatumSource := AValue;
      SetChanged;
    end;
  finally
    UnlockWrite;
  end;
end;

function TGeoCalcConfig.GetDistanceAlg: TGeoCalcDistanceAlg;
begin
  LockRead;
  try
    Result := FDistanceAlg;
  finally
    UnlockRead;
  end;
end;

procedure TGeoCalcConfig.SetDistanceAlg(const AValue: TGeoCalcDistanceAlg);
begin
  LockWrite;
  try
    if AValue <> FDistanceAlg then begin
      FDistanceAlg := AValue;
      SetChanged;
    end;
  finally
    UnlockWrite;
  end;
end;

function TGeoCalcConfig.GetAreaAlg: TGeoCalcAreaAlg;
begin
  LockRead;
  try
    Result := FAreaAlg;
  finally
    UnlockRead;
  end;
end;

procedure TGeoCalcConfig.SetAreaAlg(const AValue: TGeoCalcAreaAlg);
begin
  LockWrite;
  try
    if AValue <> FAreaAlg then begin
      FAreaAlg := AValue;
      SetChanged;
    end;
  finally
    UnlockWrite;
  end;
end;

function TGeoCalcConfig.GetFixSelfIntersections: Boolean;
begin
  LockRead;
  try
    Result := FFixSelfIntersections;
  finally
    UnlockRead;
  end;
end;

procedure TGeoCalcConfig.SetFixSelfIntersections(const AValue: Boolean);
begin
  LockWrite;
  try
    if AValue <> FFixSelfIntersections then begin
      FFixSelfIntersections := AValue;
      SetChanged;
    end;
  finally
    UnlockWrite;
  end;
end;

function TGeoCalcConfig.GetUseCache: Boolean;
begin
  LockRead;
  try
    Result := FUseCache;
  finally
    UnlockRead;
  end;
end;

procedure TGeoCalcConfig.SetUseCache(const AValue: Boolean);
begin
  LockWrite;
  try
    if AValue <> FUseCache then begin
      FUseCache := AValue;
      SetChanged;
    end;
  finally
    UnlockWrite;
  end;
end;

function TGeoCalcConfig.GetCacheMaxEntries: Integer;
begin
  LockRead;
  try
    Result := FCacheMaxEntries;
  finally
    UnlockRead;
  end;
end;

procedure TGeoCalcConfig.SetCacheMaxEntries(const AValue: Integer);
begin
  LockWrite;
  try
    if AValue <> FCacheMaxEntries then begin
      Assert((AValue >= 1) and (AValue <= CGeoCalcCacheMaxEntriesLimit));
      FCacheMaxEntries := AValue;
      SetChanged;
    end;
  finally
    UnlockWrite;
  end;
end;

function TGeoCalcConfig.CreateStatic: IInterface;
begin
  Result :=
    TGeoCalcConfigStatic.Create(
      FDatumSource,
      FDistanceAlg,
      FAreaAlg,
      FFixSelfIntersections,
      FUseCache,
      FCacheMaxEntries
    ) as IGeoCalcConfigStatic;
end;

function TGeoCalcConfig.GetStatic: IGeoCalcConfigStatic;
begin
  Result := IGeoCalcConfigStatic(GetStaticInternal);
end;

end.
