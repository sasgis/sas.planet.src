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

unit u_PolygonAreaCalculator;

interface

{.$DEFINE ENABLE_COORD_RANGE_CHECK}

uses
  t_GeoTypes,
  i_NotifierOperation,
  i_GeoCalcPerformanceCounters,
  i_InternalPerformanceCounter,
  i_PolygonAreaCalculator,
  u_BaseInterfacedObject;

type
  TPolygonAreaCalculator = class(TBaseInterfacedObject, IPolygonAreaCalculator)
  private
    m_QA, m_QB, m_QC: Double;
    m_QbarA, m_QbarB, m_QbarC, m_QbarD: Double;
    m_TwoPI, m_AE, m_Qp, m_E: Double;
    mSemiMajor: Double;
    mSemiMinor: Double;
    FIsEllipsoid: Boolean;
    FComputeCounter: IInternalPerformanceCounter;

    function GetQ(const X: Double): Double; inline;
    function GetQbar(const X: Double): Double; inline;
    procedure ComputeAreaInit;
    function ComputePolygonFlatArea(
      const APoints: PDoublePointArray;
      const ACount: Integer;
      const ANotifier: INotifierOperation = nil;
      const AOperationID: Integer = 0
    ): Double;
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
      const APerformanceCounters: IGeoCalcPerformanceCounters
    ); overload;
    constructor Create(
      const ARadiusA: Double;
      const ARadiusB: Double;
      const APerformanceCounters: IGeoCalcPerformanceCounters
    ); overload;
  end;

implementation

// The algorithm taken from the QGIS project:
// https://github.com/qgis/QGIS/blob/release-3_18/src/core/qgsdistancearea.cpp#L944-L1130

uses
  Math;

{ TPolygonAreaCalculator }

constructor TPolygonAreaCalculator.Create(
  const APerformanceCounters: IGeoCalcPerformanceCounters
);
begin
  inherited Create;
  FIsEllipsoid := False;
  mSemiMajor := 0;
  mSemiMinor := 0;
  FComputeCounter := APerformanceCounters.AreaQgis;
end;

constructor TPolygonAreaCalculator.Create(
  const ARadiusA: Double;
  const ARadiusB: Double;
  const APerformanceCounters: IGeoCalcPerformanceCounters
);
begin
  inherited Create;
  FIsEllipsoid := True;
  mSemiMajor := ARadiusA;
  mSemiMinor := ARadiusB;
  FComputeCounter := APerformanceCounters.AreaQgis;
  ComputeAreaInit;
end;

// stuff for measuring areas - copied from GRASS
// see G_begin_ellipsoid_polygon_area() in area_poly1.c

function TPolygonAreaCalculator.GetQ(const X: Double): Double;
var
  sinx, sinx2: Double;
begin
  sinx := sin(x);
  sinx2 := sinx * sinx;
  Result := sinx * (1 + sinx2 * (m_QA + sinx2 * (m_QB + sinx2 * m_QC)));
end;

function TPolygonAreaCalculator.GetQbar(const X: Double): Double;
var
  cosx, cosx2: Double;
begin
  cosx := cos(x);
  cosx2 := cosx * cosx;
  Result := cosx * (m_QbarA + cosx2 * (m_QbarB + cosx2 * (m_QbarC + cosx2 * m_QbarD)));
end;

procedure TPolygonAreaCalculator.ComputeAreaInit;
var
  a2, e2, e4, e6: Double;
begin
  a2 := mSemiMajor * mSemiMajor;
  e2 := 1 - ( (mSemiMinor * mSemiMinor) / a2);

  m_TwoPI := Pi + Pi;

  e4 := e2 * e2;
  e6 := e4 * e2;

  m_AE := a2 * (1 - e2);

  m_QA := (2.0 / 3.0) * e2;
  m_QB := (3.0 / 5.0) * e4;
  m_QC := (4.0 / 7.0) * e6;

  m_QbarA := -1.0 - (2.0 / 3.0) * e2 - (3.0 / 5.0) * e4 - (4.0 / 7.0) * e6;
  m_QbarB := (2.0 / 9.0) * e2 + (2.0 / 5.0) * e4 + (4.0 / 7.0) * e6;
  m_QbarC := -(3.0 / 25.0) * e4 - (12.0 / 35.0) * e6;
  m_QbarD := (4.0 / 49.0) * e6;

  m_Qp := GetQ(Pi / 2);

  m_E := 4 * Pi * m_Qp * m_AE;
  if m_E < 0 then begin
    m_E := -m_E;
  end;
end;

function TPolygonAreaCalculator.ComputePolygonArea(
  const APoints: PDoublePointArray;
  const ACount: Integer;
  const ANotifier: INotifierOperation;
  const AOperationID: Integer
): Double;
const
  // GRASS comment: threshold for dy, should be between 1e-4 and 1e-7
  // See relevant discussion at https://trac.osgeo.org/grass/ticket/3369
  cThresh: Double = 1e-6;
var
  x1, y1, x2, y2, dx, dy: Double;
  Qbar1, Qbar2: Double;
  area: Double;
  n, i: Integer;
begin
  {$IFDEF DEBUG}
  var VCounterContext := FComputeCounter.StartOperation;
  try
  {$ENDIF}

    if ACount = 0 then begin
      Result := 0;
      Exit;
    end;

    {$IFDEF ENABLE_COORD_RANGE_CHECK}
    for i := 0 to ACount - 1 do begin
      if IsNan(APoints[i].x) or IsNan(APoints[i].y) or
         IsInfinite(APoints[i].x) or IsInfinite(APoints[i].y)
      then begin
        Result := NaN;
        Exit;
      end;
    end;
    {$ENDIF}

    if not FIsEllipsoid then begin
      Result := ComputePolygonFlatArea(APoints, ACount, ANotifier, AOperationID);
      Exit;
    end;

    n := ACount;

    x2 := DegToRad(APoints[n - 1].x);

    {$IFDEF ENABLE_COORD_RANGE_CHECK}
    y2 := DegToRad(EnsureRange(APoints[n - 1].y, -90, 90));
    {$ELSE}
    y2 := DegToRad(APoints[n - 1].y);
    {$ENDIF}

    Qbar2 := GetQbar(y2);

    area := 0;

    for i := 0 to n - 1 do begin
      x1 := x2;
      y1 := y2;
      Qbar1 := Qbar2;

      x2 := DegToRad(APoints[i].x);

      {$IFDEF ENABLE_COORD_RANGE_CHECK}
      y2 := DegToRad(EnsureRange(APoints[i].y, -90, 90));
      {$ELSE}
      y2 := DegToRad(APoints[i].y);
      {$ENDIF}

      Qbar2 := GetQbar(y2);

      if x1 > x2 then begin
        while x1 - x2 > Pi do begin
          x2 := x2 + m_TwoPI;
        end;
      end else if x2 > x1 then begin
        while x2 - x1 > Pi do begin
          x1 := x1 + m_TwoPI;
        end;
      end;

      dx := x2 - x1;
      dy := y2 - y1;

      if Abs(dy) > cThresh then begin
        // account for different latitudes y1, y2
        area := area + dx * ( m_Qp - ( Qbar2 - Qbar1 ) / dy );
      end else begin
        // latitudes y1, y2 are (nearly) identical
        area := area + dx * ( m_Qp - GetQ( ( y1 + y2 ) / 2.0 ) );
      end;

      if Assigned(ANotifier) and (i mod 1024 = 1023) then begin
        if ANotifier.IsOperationCanceled(AOperationID) then begin
          Result := NaN;
          Exit;
        end;
      end;
    end;

    area := area * m_AE;
    if area < 0 then begin
      area := -area;
    end;

    // kludge - if polygon circles the south pole the area will be computed as
    // if it circled the north pole. The correction is the difference between
    // total surface area of the earth and the "north pole" area.
    if area > m_E then begin
      area := m_E;
    end;
    if area > m_E / 2 then begin
      area := m_E - area;
    end;

    Result := area;

  {$IFDEF DEBUG}
  finally
    FComputeCounter.FinishOperation(VCounterContext);
  end;
  {$ENDIF}
end;

function TPolygonAreaCalculator.ComputePolygonFlatArea(
  const APoints: PDoublePointArray;
  const ACount: Integer;
  const ANotifier: INotifierOperation;
  const AOperationID: Integer
): Double;
var
  i: Integer;
  area: Double;
begin
  // Normal plane area calculations.
  area := 0;
  for i := 0 to ACount - 1 do begin
    // Using 'mod ACount', so that we always end with the starting point and thus close the polygon.
    area := area + APoints[i].x * APoints[(i + 1) mod ACount].y - APoints[(i + 1) mod ACount].x * APoints[i].y;

    if Assigned(ANotifier) and (i mod 1024 = 1023) then begin
      if ANotifier.IsOperationCanceled(AOperationID) then begin
        Result := NaN;
        Exit;
      end;
    end;
  end;
  area := area / 2.0;
  Result := Abs(area); // All areas are positive!
end;

end.
