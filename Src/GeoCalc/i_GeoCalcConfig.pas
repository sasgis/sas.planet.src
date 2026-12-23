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

unit i_GeoCalcConfig;

interface

uses
  i_ConfigDataElement;

const
  CGeoCalcCacheMaxEntriesLimit = 10000;
  CGeoCalcCacheMaxEntriesDefault = 256;

type
  TGeoCalcDatumSource = (dsWGS84, dsZMP);
  TGeoCalcDistanceAlg = (daVincenty, daGeographicLib);
  TGeoCalcAreaAlg = (aaQGIS, aaGeographicLib);

  IGeoCalcConfigStatic = interface
    ['{52D94228-C2DB-4A0E-B0EF-9AF2B234DBBA}']
    function GetDatumSource: TGeoCalcDatumSource;
    property DatumSource: TGeoCalcDatumSource read GetDatumSource;

    function GetDistanceAlg: TGeoCalcDistanceAlg;
    property DistanceAlg: TGeoCalcDistanceAlg read GetDistanceAlg;

    function GetAreaAlg: TGeoCalcAreaAlg;
    property AreaAlg: TGeoCalcAreaAlg read GetAreaAlg;

    function GetFixSelfIntersections: Boolean;
    property FixSelfIntersections: Boolean read GetFixSelfIntersections;

    function GetUseCache: Boolean;
    property UseCache: Boolean read GetUseCache;

    function GetCacheMaxEntries: Integer;
    property CacheMaxEntries: Integer read GetCacheMaxEntries;
  end;

  IGeoCalcConfig = interface(IConfigDataElement)
    ['{F93FDC62-7F06-4AE6-AB5A-010B5748E17C}']
    function GetDatumSource: TGeoCalcDatumSource;
    procedure SetDatumSource(const AValue: TGeoCalcDatumSource);
    property DatumSource: TGeoCalcDatumSource read GetDatumSource write SetDatumSource;

    function GetDistanceAlg: TGeoCalcDistanceAlg;
    procedure SetDistanceAlg(const AValue: TGeoCalcDistanceAlg);
    property DistanceAlg: TGeoCalcDistanceAlg read GetDistanceAlg write SetDistanceAlg;

    function GetAreaAlg: TGeoCalcAreaAlg;
    procedure SetAreaAlg(const AValue: TGeoCalcAreaAlg);
    property AreaAlg: TGeoCalcAreaAlg read GetAreaAlg write SetAreaAlg;

    function GetFixSelfIntersections: Boolean;
    procedure SetFixSelfIntersections(const AValue: Boolean);
    property FixSelfIntersections: Boolean read GetFixSelfIntersections write SetFixSelfIntersections;

    function GetUseCache: Boolean;
    procedure SetUseCache(const AValue: Boolean);
    property UseCache: Boolean read GetUseCache write SetUseCache;

    function GetCacheMaxEntries: Integer;
    procedure SetCacheMaxEntries(const AValue: Integer);
    property CacheMaxEntries: Integer read GetCacheMaxEntries write SetCacheMaxEntries;

    function GetStatic: IGeoCalcConfigStatic;
  end;

implementation

end.
