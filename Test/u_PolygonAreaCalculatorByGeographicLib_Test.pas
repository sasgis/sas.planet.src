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

unit u_PolygonAreaCalculatorByGeographicLib_Test;

interface

uses
  TestFramework,
  t_GeoTypes,
  i_PolygonAreaCalculator;

type
  TestTPolygonAreaCalculatorByGeographicLib = class(TTestCase)
  published
    procedure TestPlanimeter15;
    procedure TestPlanimeter15Clockwise;
    procedure TestPoleCirclingLinearAccumulation;
    procedure TestDegeneratePoints;
    procedure TestCanceled;
    procedure TestCrossAgreementWithQgisAlgo;
  end;

implementation

uses
  Math,
  i_NotifierOperation,
  u_GeoFunc,
  u_NotifierOperation,
  u_GeoCalcPerformanceCounters,
  u_PolygonAreaCalculator,
  u_PolygonAreaCalculatorByGeographicLib;

const
  CWGS84RadiusA: Double = 6378137;
  CWGS84InvF: Double = 298.257223563;

{ Helpers }

function CreateGeographicLibCalc: IPolygonAreaCalculator;
begin
  Result := TPolygonAreaCalculatorByGeographicLib.Create(
    CWGS84RadiusA,
    CWGS84RadiusA * (1 - 1 / CWGS84InvF),
    TGeoCalcPerformanceCountersFake.Create
  );
end;

function CreateQgisCalc: IPolygonAreaCalculator;
begin
  Result := TPolygonAreaCalculator.Create(
    CWGS84RadiusA,
    CWGS84RadiusA * (1 - 1 / CWGS84InvF),
    TGeoCalcPerformanceCountersFake.Create
  );
end;

// Simple closed "circle" polygon in lon/lat degree space (no self-intersections,
// no antimeridian crossing)
function MakeDegreeCircle(
  const ACenterLon, ACenterLat, ALonRadius, ALatRadius: Double;
  const APointsCount: Integer
): TDoublePointDynArray;
var
  I: Integer;
  VAngle: Double;
begin
  SetLength(Result, APointsCount);
  for I := 0 to APointsCount - 1 do begin
    VAngle := 2 * Pi * I / APointsCount;
    Result[I] := DoublePoint(
      ACenterLon + ALonRadius * cos(VAngle),
      ACenterLat + ALatRadius * sin(VAngle)
    );
  end;
end;

{ TestTPolygonAreaCalculatorByGeographicLib }

procedure TestTPolygonAreaCalculatorByGeographicLib.TestPlanimeter15;
var
  VCalc: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
begin
  // Planimeter15 from the GeographicLib test suite (tests/polygontest.cpp):
  // lat[] = {2, 1, 3}, lon[] = {1, 2, 3}; area r = 18454562325.45119 m2
  VCalc := CreateGeographicLibCalc;
  SetLength(VPoints, 3);
  VPoints[0] := DoublePoint(1, 2);
  VPoints[1] := DoublePoint(2, 1);
  VPoints[2] := DoublePoint(3, 3);
  CheckEquals(
    VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints)),
    18454562325.45119,
    0.5,
    'Planimeter15 area mismatch'
  );
end;

procedure TestTPolygonAreaCalculatorByGeographicLib.TestPlanimeter15Clockwise;
var
  VCalc: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
begin
  // The same polygon traversed clockwise: the signed area is negated but the
  // absolute value must stay the same
  VCalc := CreateGeographicLibCalc;
  SetLength(VPoints, 3);
  VPoints[0] := DoublePoint(3, 3);
  VPoints[1] := DoublePoint(2, 1);
  VPoints[2] := DoublePoint(1, 2);
  CheckEquals(
    VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints)),
    18454562325.45119,
    0.5,
    'Planimeter15 clockwise area mismatch'
  );
end;

procedure TestTPolygonAreaCalculatorByGeographicLib.TestPoleCirclingLinearAccumulation;
var
  I, J: Integer;
  VCalc: IPolygonAreaCalculator;
  VSingleCircuit: TDoublePointDynArray;
  VPoints: TDoublePointDynArray;
  VAreaOneCircuit: Double;
  VAreaThreeCircuits: Double;
  VLons: array [0..5] of Double;
begin
  // A polygon circling the north pole along the 45th parallel; the vertices
  // are kept away from +/-180 (see Planimeter21 in the upstream test suite)
  VCalc := CreateGeographicLibCalc;
  VLons[0] := 30;   VLons[1] := 90;    VLons[2] := 150;
  VLons[3] := -150; VLons[4] := -90;   VLons[5] := -30;

  SetLength(VSingleCircuit, Length(VLons));
  for I := 0 to High(VLons) do begin
    VSingleCircuit[I] := DoublePoint(VLons[I], 45);
  end;
  VAreaOneCircuit := VCalc.ComputePolygonArea(@VSingleCircuit[0], Length(VSingleCircuit));
  Check(VAreaOneCircuit > 0, 'One circuit must enclose a positive area');

  SetLength(VPoints, 3 * Length(VLons));
  for J := 0 to 2 do begin
    for I := 0 to High(VLons) do begin
      VPoints[J * Length(VLons) + I] := VSingleCircuit[I];
    end;
  end;
  VAreaThreeCircuits := VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints));
  CheckEquals(
    VAreaThreeCircuits,
    3 * VAreaOneCircuit,
    Abs(VAreaOneCircuit) * 1e-6,
    'Three circuits must accumulate three single circuit areas'
  );
end;

procedure TestTPolygonAreaCalculatorByGeographicLib.TestDegeneratePoints;
var
  VCalc: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
begin
  VCalc := CreateGeographicLibCalc;

  CheckEquals(VCalc.ComputePolygonArea(nil, 0), 0, 0, 'Empty array must give zero area');

  SetLength(VPoints, 1);
  VPoints[0] := DoublePoint(10, 10);
  CheckEquals(VCalc.ComputePolygonArea(@VPoints[0], 1), 0, 0, 'Single point must give zero area');

  SetLength(VPoints, 2);
  VPoints[1] := DoublePoint(20, 20);
  CheckEquals(VCalc.ComputePolygonArea(@VPoints[0], 2), 0, 0, 'Two points must give zero area');

  SetLength(VPoints, 3);
  VPoints[2] := VPoints[0];
  CheckEquals(VCalc.ComputePolygonArea(@VPoints[0], 3), 0, 0, 'Degenerate loop must give zero area');
end;

procedure TestTPolygonAreaCalculatorByGeographicLib.TestCanceled;
var
  VCalc: IPolygonAreaCalculator;
  VNotifier: INotifierOperation;
  VPoints: TDoublePointDynArray;
begin
  // The cancellation is checked every 1024 points, so a polygon with more
  // than 1024 points is required to reach the check
  VPoints := MakeDegreeCircle(45, 45, 5, 5, 2000);
  VNotifier := TNotifierOperationFake.Create(True);

  VCalc := CreateGeographicLibCalc;
  Check(
    IsNan(VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints), VNotifier)),
    'Canceled operation must return NaN'
  );

  VCalc := CreateQgisCalc;
  Check(
    IsNan(VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints), VNotifier)),
    'Canceled operation (qgis algo) must return NaN'
  );

  // A working notifier must not disturb the calculation
  VNotifier := TNotifierOperationFake.Create(False);

  VCalc := CreateGeographicLibCalc;
  Check(
    not IsNan(VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints), VNotifier)),
    'Working notifier must not produce NaN'
  );

  VCalc := CreateQgisCalc;
  Check(
    not IsNan(VCalc.ComputePolygonArea(@VPoints[0], Length(VPoints), VNotifier)),
    'Working notifier must not produce NaN (qgis algo)'
  );
end;

procedure TestTPolygonAreaCalculatorByGeographicLib.TestCrossAgreementWithQgisAlgo;
var
  VGeolibCalc: IPolygonAreaCalculator;
  VQgisCalc: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
  VGeolibArea: Double;
  VQgisArea: Double;

  procedure CheckAgreement(const AMsg: string; const ARelTolerance: Double);
  begin
    VGeolibArea := VGeolibCalc.ComputePolygonArea(@VPoints[0], Length(VPoints));
    VQgisArea := VQgisCalc.ComputePolygonArea(@VPoints[0], Length(VPoints));
    CheckEquals(
      VGeolibArea,
      VQgisArea,
      Abs(VGeolibArea) * ARelTolerance,
      AMsg
    );
  end;

begin
  VGeolibCalc := CreateGeographicLibCalc;
  VQgisCalc := CreateQgisCalc;

  // small square 1x1 degree near the equator
  SetLength(VPoints, 4);
  VPoints[0] := DoublePoint(10, 0);
  VPoints[1] := DoublePoint(11, 0);
  VPoints[2] := DoublePoint(11, 1);
  VPoints[3] := DoublePoint(10, 1);
  CheckAgreement('Small square disagreement', 1e-4);

  // larger square 10x10 degrees at latitude 50; for long edges the edge shape
  // dominates (QGIS straight edges vs geodesics, ~0.25% for 10 degrees edges)
  SetLength(VPoints, 4);
  VPoints[0] := DoublePoint(30, 50);
  VPoints[1] := DoublePoint(40, 50);
  VPoints[2] := DoublePoint(40, 60);
  VPoints[3] := DoublePoint(30, 60);
  CheckAgreement('Large square disagreement', 5e-3);

  // square crossing the antimeridian (the geodesic sag of the 10 degrees
  // meridian edges gives a ~1e-4 relative difference for the QGIS algo)
  SetLength(VPoints, 4);
  VPoints[0] := DoublePoint(179, -5);
  VPoints[1] := DoublePoint(-179, -5);
  VPoints[2] := DoublePoint(-179, 5);
  VPoints[3] := DoublePoint(179, 5);
  CheckAgreement('Antimeridian square disagreement', 1e-3);

  // smooth circle polygon
  VPoints := MakeDegreeCircle(45, 45, 5, 5, 360);
  CheckAgreement('Circle polygon disagreement', 1e-4);
end;

initialization
  RegisterTest(TestTPolygonAreaCalculatorByGeographicLib.Suite);

end.
