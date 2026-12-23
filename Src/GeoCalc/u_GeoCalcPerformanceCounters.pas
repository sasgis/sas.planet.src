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

unit u_GeoCalcPerformanceCounters;

interface

uses
  i_InternalPerformanceCounter,
  i_GeoCalcPerformanceCounters,
  u_BaseInterfacedObject;

type
  TGeoCalcPerformanceCounters = class(TBaseInterfacedObject, IGeoCalcPerformanceCounters)
  private
    FDistanceGeographicLibInverse: IInternalPerformanceCounter;
    FDistanceGeographicLibDirect: IInternalPerformanceCounter;
    FDistanceVincentyInverse: IInternalPerformanceCounter;
    FDistanceVincentyDirect: IInternalPerformanceCounter;
    FAreaQgis: IInternalPerformanceCounter;
    FAreaGeographicLib: IInternalPerformanceCounter;
    FAreaFixClipper: IInternalPerformanceCounter;
    FCacheHash: IInternalPerformanceCounter;
    FCacheAreaHit: IInternalPerformanceCounter;
    FCacheAreaMiss: IInternalPerformanceCounter;
    FCachePerimeterHit: IInternalPerformanceCounter;
    FCachePerimeterMiss: IInternalPerformanceCounter;
  private
    { IGeoCalcPerformanceCounters }
    function GetDistanceGeographicLibInverse: IInternalPerformanceCounter;
    function GetDistanceGeographicLibDirect: IInternalPerformanceCounter;
    function GetDistanceVincentyInverse: IInternalPerformanceCounter;
    function GetDistanceVincentyDirect: IInternalPerformanceCounter;
    function GetAreaQgis: IInternalPerformanceCounter;
    function GetAreaGeographicLib: IInternalPerformanceCounter;
    function GetAreaFixClipper: IInternalPerformanceCounter;
    function GetCacheHash: IInternalPerformanceCounter;
    function GetCacheAreaHit: IInternalPerformanceCounter;
    function GetCacheAreaMiss: IInternalPerformanceCounter;
    function GetCachePerimeterHit: IInternalPerformanceCounter;
    function GetCachePerimeterMiss: IInternalPerformanceCounter;
  public
    constructor Create(const AList: IInternalPerformanceCounterList);
  end;

  TGeoCalcPerformanceCountersFake = class(TBaseInterfacedObject, IGeoCalcPerformanceCounters)
  private
    FCounter: IInternalPerformanceCounter;
  private
    { IGeoCalcPerformanceCounters }
    function GetDistanceGeographicLibInverse: IInternalPerformanceCounter;
    function GetDistanceGeographicLibDirect: IInternalPerformanceCounter;
    function GetDistanceVincentyInverse: IInternalPerformanceCounter;
    function GetDistanceVincentyDirect: IInternalPerformanceCounter;
    function GetAreaQgis: IInternalPerformanceCounter;
    function GetAreaGeographicLib: IInternalPerformanceCounter;
    function GetAreaFixClipper: IInternalPerformanceCounter;
    function GetCacheHash: IInternalPerformanceCounter;
    function GetCacheAreaHit: IInternalPerformanceCounter;
    function GetCacheAreaMiss: IInternalPerformanceCounter;
    function GetCachePerimeterHit: IInternalPerformanceCounter;
    function GetCachePerimeterMiss: IInternalPerformanceCounter;
  public
    constructor Create;
  end;

implementation

uses
  SysUtils,
  u_InternalPerformanceCounterFake;

{ TGeoCalcPerformanceCounters }

constructor TGeoCalcPerformanceCounters.Create(
  const AList: IInternalPerformanceCounterList
);
begin
  Assert(Assigned(AList));

  inherited Create;

  var VDistanceList := AList.CreateAndAddNewSubList('Distance');

  var VGeographicLibList := VDistanceList.CreateAndAddNewSubList('GeographicLib');
  FDistanceGeographicLibInverse := VGeographicLibList.CreateAndAddNewCounter('Inverse');
  FDistanceGeographicLibDirect := VGeographicLibList.CreateAndAddNewCounter('Direct');

  var VVincentyList := VDistanceList.CreateAndAddNewSubList('Vincenty');
  FDistanceVincentyInverse := VVincentyList.CreateAndAddNewCounter('Inverse');
  FDistanceVincentyDirect := VVincentyList.CreateAndAddNewCounter('Direct');

  var VAreaList := AList.CreateAndAddNewSubList('Area');
  FAreaQgis := VAreaList.CreateAndAddNewCounter('QGIS');
  FAreaGeographicLib := VAreaList.CreateAndAddNewCounter('GeographicLib');

  var VFixList := VAreaList.CreateAndAddNewSubList('SelfIntersectionsFix');
  FAreaFixClipper := VFixList.CreateAndAddNewCounter('Clipper');

  var VCacheList := AList.CreateAndAddNewSubList('Cache');
  FCacheHash := VCacheList.CreateAndAddNewCounter('Hash');

  var VCacheAreaList := VCacheList.CreateAndAddNewSubList('Area');
  FCacheAreaHit := VCacheAreaList.CreateAndAddNewCounter('Hit');
  FCacheAreaMiss := VCacheAreaList.CreateAndAddNewCounter('Miss');

  var VCachePerimeterList := VCacheList.CreateAndAddNewSubList('Perimeter');
  FCachePerimeterHit := VCachePerimeterList.CreateAndAddNewCounter('Hit');
  FCachePerimeterMiss := VCachePerimeterList.CreateAndAddNewCounter('Miss');
end;

function TGeoCalcPerformanceCounters.GetDistanceGeographicLibDirect: IInternalPerformanceCounter;
begin
  Result := FDistanceGeographicLibDirect;
end;

function TGeoCalcPerformanceCounters.GetDistanceGeographicLibInverse: IInternalPerformanceCounter;
begin
  Result := FDistanceGeographicLibInverse;
end;

function TGeoCalcPerformanceCounters.GetDistanceVincentyDirect: IInternalPerformanceCounter;
begin
  Result := FDistanceVincentyDirect;
end;

function TGeoCalcPerformanceCounters.GetDistanceVincentyInverse: IInternalPerformanceCounter;
begin
  Result := FDistanceVincentyInverse;
end;

function TGeoCalcPerformanceCounters.GetCacheHash: IInternalPerformanceCounter;
begin
  Result := FCacheHash;
end;

function TGeoCalcPerformanceCounters.GetCacheAreaHit: IInternalPerformanceCounter;
begin
  Result := FCacheAreaHit;
end;

function TGeoCalcPerformanceCounters.GetCacheAreaMiss: IInternalPerformanceCounter;
begin
  Result := FCacheAreaMiss;
end;

function TGeoCalcPerformanceCounters.GetCachePerimeterHit: IInternalPerformanceCounter;
begin
  Result := FCachePerimeterHit;
end;

function TGeoCalcPerformanceCounters.GetCachePerimeterMiss: IInternalPerformanceCounter;
begin
  Result := FCachePerimeterMiss;
end;

function TGeoCalcPerformanceCounters.GetAreaFixClipper: IInternalPerformanceCounter;
begin
  Result := FAreaFixClipper;
end;

function TGeoCalcPerformanceCounters.GetAreaGeographicLib: IInternalPerformanceCounter;
begin
  Result := FAreaGeographicLib;
end;

function TGeoCalcPerformanceCounters.GetAreaQgis: IInternalPerformanceCounter;
begin
  Result := FAreaQgis;
end;

{ TGeoCalcPerformanceCountersFake }

constructor TGeoCalcPerformanceCountersFake.Create;
begin
  inherited Create;
  FCounter := TInternalPerformanceCounterFake.Create;
end;

function TGeoCalcPerformanceCountersFake.GetDistanceGeographicLibInverse: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetDistanceGeographicLibDirect: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetDistanceVincentyInverse: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetDistanceVincentyDirect: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetAreaQgis: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetAreaGeographicLib: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetAreaFixClipper: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetCacheHash: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetCacheAreaHit: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetCacheAreaMiss: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetCachePerimeterHit: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

function TGeoCalcPerformanceCountersFake.GetCachePerimeterMiss: IInternalPerformanceCounter;
begin
  Result := FCounter;
end;

end.
