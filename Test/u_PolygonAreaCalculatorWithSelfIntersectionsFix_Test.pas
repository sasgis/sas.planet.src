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

unit u_PolygonAreaCalculatorWithSelfIntersectionsFix_Test;

interface

uses
  TestFramework,
  t_GeoTypes,
  i_PolygonAreaCalculator;

type
  TestTPolygonAreaCalculatorWithSelfIntersectionsFix = class(TTestCase)
  published
    procedure TestSimplePolygonUnchanged;
    procedure TestTwoIdenticalSquares;
    procedure TestBowtie;
    procedure TestFigure8SharedVertex;
    procedure TestAntimeridianSquare;
    procedure TestPoleRingFallback;
    procedure TestWideSpanRingFallback;
  end;

implementation

uses
  Math,
  i_NotifierOperation,
  u_GeoFunc,
  u_NotifierOperation,
  u_GeoCalcPerformanceCounters,
  u_PolygonAreaCalculator,
  u_PolygonAreaCalculatorByGeographicLib,
  u_PolygonAreaCalculatorWithSelfIntersectionsFix;

const
  CWGS84RadiusA: Double = 6378137;
  CWGS84InvF: Double = 298.257223563;

{ Helpers }

function CreateQgisCalc: IPolygonAreaCalculator;
begin
  Result := TPolygonAreaCalculator.Create(
    CWGS84RadiusA,
    CWGS84RadiusA * (1 - 1 / CWGS84InvF),
    TGeoCalcPerformanceCountersFake.Create
  );
end;

function CreateGeolibCalc: IPolygonAreaCalculator;
begin
  Result := TPolygonAreaCalculatorByGeographicLib.Create(
    CWGS84RadiusA,
    CWGS84RadiusA * (1 - 1 / CWGS84InvF),
    TGeoCalcPerformanceCountersFake.Create
  );
end;

// Axis-aligned square in lon/lat degrees, traversed counter-clockwise
function MakeSquare(
  const ALonMin, ALonMax, ALatMin, ALatMax: Double
): TDoublePointDynArray;
begin
  SetLength(Result, 4);
  Result[0] := DoublePoint(ALonMin, ALatMin);
  Result[1] := DoublePoint(ALonMax, ALatMin);
  Result[2] := DoublePoint(ALonMax, ALatMax);
  Result[3] := DoublePoint(ALonMin, ALatMax);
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

function ComputeFixed(
  const AInnerCalc: IPolygonAreaCalculator;
  const APoints: TDoublePointDynArray
): Double;
var
  VFixedCalc: IPolygonAreaCalculator;
begin
  VFixedCalc := TPolygonAreaCalculatorWithSelfIntersectionsFix.Create(AInnerCalc, TGeoCalcPerformanceCountersFake.Create);
  Result := VFixedCalc.ComputePolygonArea(@APoints[0], Length(APoints));
end;

{ TestTPolygonAreaCalculatorWithSelfIntersectionsFix }

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestSimplePolygonUnchanged;
var
  VInner: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
  VRaw: Double;
  VFixed: Double;
begin
  // For a polygon without self-intersections the fix must not change the result
  VPoints := MakeDegreeCircle(45, 45, 5, 5, 360);

  VInner := CreateQgisCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VFixed, VRaw, Abs(VRaw) * 1e-6, 'Simple polygon (qgis algo) must keep its area');

  VInner := CreateGeolibCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VFixed, VRaw, Abs(VRaw) * 1e-6, 'Simple polygon (geographiclib algo) must keep its area');
end;

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestTwoIdenticalSquares;
var
  VInner: IPolygonAreaCalculator;
  VSquare: TDoublePointDynArray;
  VPoints: TDoublePointDynArray;
  VArea: Double;
  VRaw: Double;
  VFixed: Double;
begin
  // The same counter-clockwise square traversed twice: the raw algebraic
  // calculation double counts it, the fixed one must return a single square area
  VSquare := MakeSquare(0, 10, 0, 10);
  SetLength(VPoints, 8);
  VPoints[0] := VSquare[0];
  VPoints[1] := VSquare[1];
  VPoints[2] := VSquare[2];
  VPoints[3] := VSquare[3];
  VPoints[4] := VSquare[0];
  VPoints[5] := VSquare[1];
  VPoints[6] := VSquare[2];
  VPoints[7] := VSquare[3];

  VInner := CreateQgisCalc;
  VArea := VInner.ComputePolygonArea(@VSquare[0], 4);
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VRaw, 2 * VArea, Abs(VArea) * 1e-6, 'Raw area (qgis algo) must be doubled');
  CheckEquals(VFixed, VArea, Abs(VArea) * 1e-6, 'Fixed area (qgis algo) must be a single square');

  VInner := CreateGeolibCalc;
  VArea := VInner.ComputePolygonArea(@VSquare[0], 4);
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VRaw, 2 * VArea, Abs(VArea) * 1e-6, 'Raw area (geographiclib algo) must be doubled');
  CheckEquals(VFixed, VArea, Abs(VArea) * 1e-6, 'Fixed area (geographiclib algo) must be a single square');
end;

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestBowtie;
var
  VInner: IPolygonAreaCalculator;
  VTriangle: TDoublePointDynArray;
  VPoints: TDoublePointDynArray;
  VAreaTriangle: Double;
  VRaw: Double;
  VFixed: Double;
begin
  // A bowtie: the raw algebraic area cancels to zero, the fixed one is the sum
  // of both triangles (equal by the rotational symmetry of the ellipsoid)
  SetLength(VTriangle, 3);
  VTriangle[0] := DoublePoint(0, 0);
  VTriangle[1] := DoublePoint(0, 10);
  VTriangle[2] := DoublePoint(5, 5);

  SetLength(VPoints, 4);
  VPoints[0] := DoublePoint(0, 0);
  VPoints[1] := DoublePoint(0, 10);
  VPoints[2] := DoublePoint(10, 0);
  VPoints[3] := DoublePoint(10, 10);

  VInner := CreateQgisCalc;
  VAreaTriangle := VInner.ComputePolygonArea(@VTriangle[0], 3);
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VRaw, 0, Abs(VAreaTriangle) * 1e-6, 'Raw bowtie area (qgis algo) must cancel to zero');
  CheckEquals(VFixed, 2 * VAreaTriangle, Abs(VAreaTriangle) * 1e-6,
    'Fixed bowtie area (qgis algo) must be the sum of both loops');

  VInner := CreateGeolibCalc;
  VAreaTriangle := VInner.ComputePolygonArea(@VTriangle[0], 3);
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VRaw, 0, Abs(VAreaTriangle) * 1e-6, 'Raw bowtie area (geographiclib algo) must cancel to zero');
  CheckEquals(VFixed, 2 * VAreaTriangle, Abs(VAreaTriangle) * 1e-6,
    'Fixed bowtie area (geographiclib algo) must be the sum of both loops');
end;

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestFigure8SharedVertex;
var
  VInner: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
  VArea: Double;
  VRaw: Double;
  VFixed: Double;
begin
  // Figure-8: two same-size squares with opposite orientations; the raw area
  // cancels to zero, the fixed one is the area of the merged rectangle
  SetLength(VPoints, 8);
  VPoints[0] := DoublePoint(10, 0); // shared vertex
  VPoints[1] := DoublePoint(10, 10); // square [0..10]x[0..10] CCW: up the shared edge...
  VPoints[2] := DoublePoint(0, 10);
  VPoints[3] := DoublePoint(0, 0);
  VPoints[4] := DoublePoint(10, 0); // ...and back to the shared vertex
  VPoints[5] := DoublePoint(10, 10); // square [10..20]x[0..10] CW: up the shared edge again...
  VPoints[6] := DoublePoint(20, 10);
  VPoints[7] := DoublePoint(20, 0); // ...and back to the shared vertex

  VInner := CreateQgisCalc;
  VArea := VInner.ComputePolygonArea(@MakeSquare(0, 10, 0, 10)[0], 4);
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VRaw, 0, Abs(VArea) * 1e-6, 'Raw figure-8 area (qgis algo) must cancel to zero');
  CheckEquals(VFixed, 2 * VArea, Abs(VArea) * 1e-6, 'Fixed figure-8 area (qgis algo) must be the sum of both loops');

  VInner := CreateGeolibCalc;
  VArea := VInner.ComputePolygonArea(@MakeSquare(0, 10, 0, 10)[0], 4);
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VRaw, 0, Abs(VArea) * 1e-6, 'Raw figure-8 area (geographiclib algo) must cancel to zero');
  CheckEquals(VFixed, 2 * VArea, Abs(VArea) * 1e-6,
    'Fixed figure-8 area (geographiclib algo) must be the sum of both loops');
end;

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestAntimeridianSquare;
var
  VInner: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
  VRaw: Double;
  VFixed: Double;
begin
  // A simple square crossing the antimeridian: the fix must not change the
  // result (the longitude unwrapping must not break anything)
  SetLength(VPoints, 4);
  VPoints[0] := DoublePoint(175, -5);
  VPoints[1] := DoublePoint(-175, -5);
  VPoints[2] := DoublePoint(-175, 5);
  VPoints[3] := DoublePoint(175, 5);

  VInner := CreateQgisCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VFixed, VRaw, Abs(VRaw) * 1e-6, 'Antimeridian square (qgis algo) must keep its area');
  Check(VRaw > 1.0e12, 'Antimeridian square (qgis algo) sanity check');

  VInner := CreateGeolibCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VFixed, VRaw, Abs(VRaw) * 1e-6, 'Antimeridian square (geographiclib algo) must keep its area');
  Check(VRaw > 1.0e12, 'Antimeridian square (geographiclib algo) sanity check');
end;

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestPoleRingFallback;
var
  VInner: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
  VRaw: Double;
  VFixed: Double;
begin
  // A polygon enclosing the pole has no correct planar representation: the fix
  // must fall back to the raw calculation (the Clipper union alone would give 0)
  SetLength(VPoints, 5);
  VPoints[0] := DoublePoint(0, 80);
  VPoints[1] := DoublePoint(90, 85);
  VPoints[2] := DoublePoint(180, 80);
  VPoints[3] := DoublePoint(-90, 85);
  VPoints[4] := DoublePoint(0, 80);

  VInner := CreateGeolibCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  Check(VRaw > 0, 'Pole ring raw area must be positive');
  CheckEquals(VFixed, VRaw, 0, 'Pole ring must fall back to the raw calculation');

  VInner := CreateQgisCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  Check(VRaw > 0, 'Pole ring raw area must be positive (qgis algo)');
  CheckEquals(VFixed, VRaw, 0, 'Pole ring must fall back to the raw calculation (qgis algo)');
end;

procedure TestTPolygonAreaCalculatorWithSelfIntersectionsFix.TestWideSpanRingFallback;
var
  VInner: IPolygonAreaCalculator;
  VPoints: TDoublePointDynArray;
  VRaw: Double;
  VFixed: Double;
begin
  // A ring whose longitudes span more than 180 degrees has no reliable planar
  // representation either, so the fix must fall back to the raw calculation
  SetLength(VPoints, 3);
  VPoints[0] := DoublePoint(0, 0);
  VPoints[1] := DoublePoint(150, 50);
  VPoints[2] := DoublePoint(-150, 50);

  VInner := CreateGeolibCalc;
  VRaw := VInner.ComputePolygonArea(@VPoints[0], Length(VPoints));
  VFixed := ComputeFixed(VInner, VPoints);
  CheckEquals(VFixed, VRaw, 0, 'Wide span ring must fall back to the raw calculation');
end;

initialization
  RegisterTest(TestTPolygonAreaCalculatorWithSelfIntersectionsFix.Suite);

end.
