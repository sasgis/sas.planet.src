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

unit u_PolygonAreaCalculatorByGeographicLib;

interface

{.$DEFINE ENABLE_COORD_RANGE_CHECK}

uses
  GeographicLib,
  t_GeoTypes,
  i_NotifierOperation,
  i_GeoCalcPerformanceCounters,
  i_InternalPerformanceCounter,
  i_PolygonAreaCalculator,
  u_BaseInterfacedObject;

type
  TPolygonAreaCalculatorByGeographicLib = class(TBaseInterfacedObject, IPolygonAreaCalculator)
  private
    FGeod: geod_geodesic;
    FComputeCounter: IInternalPerformanceCounter;
  private
    { IPolygonAreaCalculator }
    function ComputePolygonArea(
      const APoints: PDoublePointArray;
      const ACount: Integer;
      const ANotifier: INotifierOperation = nil;
      const AOperationID: Integer = 0
    ): Double;
  public
    constructor Create(
      const ARadiusA: Double;
      const ARadiusB: Double;
      const APerformanceCounters: IGeoCalcPerformanceCounters
    );
  end;

implementation

uses
  Math,
  SysUtils,
  u_GlobalDllName;

{ TPolygonAreaCalculatorByGeographicLib }

constructor TPolygonAreaCalculatorByGeographicLib.Create(
  const ARadiusA: Double;
  const ARadiusB: Double;
  const APerformanceCounters: IGeoCalcPerformanceCounters
);
begin
  inherited Create;

  if IsNan(ARadiusA) or IsInfinite(ARadiusA) or (ARadiusA <= 0) then begin
    raise EArgumentOutOfRangeException.Create('Major radius must be positive and finite');
  end;

  if IsNan(ARadiusB) or IsInfinite(ARadiusB) or (ARadiusB <= 0) then begin
    raise EArgumentOutOfRangeException.Create('Minor radius must be positive and finite');
  end;

  FComputeCounter := APerformanceCounters.AreaGeographicLib;

  if init_geodesic_dll(GDllName.Geodesic) then begin
    geod_init(@FGeod, ARadiusA, ((ARadiusA - ARadiusB) / ARadiusA));
  end;
end;

function TPolygonAreaCalculatorByGeographicLib.ComputePolygonArea(
  const APoints: PDoublePointArray;
  const ACount: Integer;
  const ANotifier: INotifierOperation;
  const AOperationID: Integer
): Double;
var
  I: Integer;
  VPoly: geod_polygon;
  VArea: Double;
  VPerimeter: Double;
  VLon, VLat: Double;
begin
  {$IFDEF DEBUG}
  var VCounterContext := FComputeCounter.StartOperation;
  try
  {$ENDIF}

    if ACount = 0 then begin
      Result := 0;
      Exit;
    end;

    geod_polygon_init(@VPoly, 0);

    for I := 0 to ACount - 1 do begin
      VLon := APoints[I].X;
      VLat := APoints[I].Y;

      {$IFDEF ENABLE_COORD_RANGE_CHECK}
      if IsNan(VLon) or IsNan(VLat) or IsInfinite(VLon) or IsInfinite(VLat) then begin
        Result := NaN;
        Exit;
      end;
      VLat := EnsureRange(VLat, -90, 90);
      {$ENDIF}

      geod_polygon_addpoint(@FGeod, @VPoly, VLat, VLon);

      if Assigned(ANotifier) and (I mod 1024 = 1023) then begin
        if ANotifier.IsOperationCanceled(AOperationID) then begin
          Result := NaN;
          Exit;
        end;
      end;
    end;

    VArea := 0;
    VPerimeter := 0;

    if geod_polygon_compute(@FGeod, @VPoly, 0, 1, VArea, VPerimeter) < 3 then begin
      Result := 0;
      Exit;
    end;

    Result := Abs(VArea);

  {$IFDEF DEBUG}
  finally
    FComputeCounter.FinishOperation(VCounterContext);
  end;
  {$ENDIF}
end;

end.
