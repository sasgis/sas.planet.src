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

unit i_GeoCalcPerformanceCounters;

interface

uses
  i_InternalPerformanceCounter;

type
  IGeoCalcPerformanceCounters = interface
    ['{1FE0672C-BB0F-4B7E-A819-89AD88DCFBB2}']
    function GetDistanceGeographicLibInverse: IInternalPerformanceCounter;
    property DistanceGeographicLibInverse: IInternalPerformanceCounter read GetDistanceGeographicLibInverse;

    function GetDistanceGeographicLibDirect: IInternalPerformanceCounter;
    property DistanceGeographicLibDirect: IInternalPerformanceCounter read GetDistanceGeographicLibDirect;

    function GetDistanceVincentyInverse: IInternalPerformanceCounter;
    property DistanceVincentyInverse: IInternalPerformanceCounter read GetDistanceVincentyInverse;

    function GetDistanceVincentyDirect: IInternalPerformanceCounter;
    property DistanceVincentyDirect: IInternalPerformanceCounter read GetDistanceVincentyDirect;

    function GetAreaQgis: IInternalPerformanceCounter;
    property AreaQgis: IInternalPerformanceCounter read GetAreaQgis;

    function GetAreaGeographicLib: IInternalPerformanceCounter;
    property AreaGeographicLib: IInternalPerformanceCounter read GetAreaGeographicLib;

    function GetAreaFixClipper: IInternalPerformanceCounter;
    property AreaFixClipper: IInternalPerformanceCounter read GetAreaFixClipper;

    function GetCacheHash: IInternalPerformanceCounter;
    property CacheHash: IInternalPerformanceCounter read GetCacheHash;

    function GetCacheAreaHit: IInternalPerformanceCounter;
    property CacheAreaHit: IInternalPerformanceCounter read GetCacheAreaHit;

    function GetCacheAreaMiss: IInternalPerformanceCounter;
    property CacheAreaMiss: IInternalPerformanceCounter read GetCacheAreaMiss;

    function GetCachePerimeterHit: IInternalPerformanceCounter;
    property CachePerimeterHit: IInternalPerformanceCounter read GetCachePerimeterHit;

    function GetCachePerimeterMiss: IInternalPerformanceCounter;
    property CachePerimeterMiss: IInternalPerformanceCounter read GetCachePerimeterMiss;
  end;

implementation

end.
