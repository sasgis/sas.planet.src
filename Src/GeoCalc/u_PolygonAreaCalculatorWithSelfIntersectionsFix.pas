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

unit u_PolygonAreaCalculatorWithSelfIntersectionsFix;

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
  TPolygonAreaCalculatorWithSelfIntersectionsFix = class(TBaseInterfacedObject, IPolygonAreaCalculator)
  private
    FInnerCalc: IPolygonAreaCalculator;
    FClipperCounter: IInternalPerformanceCounter;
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
      const AInnerCalc: IPolygonAreaCalculator;
      const APerformanceCounters: IGeoCalcPerformanceCounters
    );
  end;

implementation

uses
  Math,
  SysUtils,
  Clipper.Core, // for the inlining purpose
  u_Clipper;

{ TPolygonAreaCalculatorWithSelfIntersectionsFix }

constructor TPolygonAreaCalculatorWithSelfIntersectionsFix.Create(
  const AInnerCalc: IPolygonAreaCalculator;
  const APerformanceCounters: IGeoCalcPerformanceCounters
);
begin
  Assert(Assigned(AInnerCalc));
  inherited Create;
  FInnerCalc := AInnerCalc;
  FClipperCounter := APerformanceCounters.AreaFixClipper;
end;

function TPolygonAreaCalculatorWithSelfIntersectionsFix.ComputePolygonArea(
  const APoints: PDoublePointArray;
  const ACount: Integer;
  const ANotifier: INotifierOperation;
  const AOperationID: Integer
): Double;
const
  CMaxAbsCoord = 1.0E7;
var
  I, J: Integer;
  VCount: Integer;
  VLon, VLat, VPrevLon: Double;
  VPath: TClipperPath;
  VPaths: TClipperPaths;
  VSolution: TClipperPaths;
  VOpenPaths: TClipperPaths;
  VClipper: TClipper;
  VSucceeded: Boolean;
  VRing: TDoublePointDynArray;
  VRingArea: Double;
  VArea: Double;
  VCounterContext: TInternalPerformanceCounterContext;
begin
  if ACount = 0 then begin
    Result := 0;
    Exit;
  end;

  if ACount < 3 then begin
    Result := FInnerCalc.ComputePolygonArea(APoints, ACount, ANotifier, AOperationID);
    Exit;
  end;

  SetLength(VPath, ACount);

  // Unwrap longitudes to a continuous range: the quantization and the Clipper
  // union work in a linear lon/lat space (no jumps over the antimeridian)
  VPrevLon := APoints[0].X;
  for I := 0 to ACount - 1 do begin
    VLon := APoints[I].X;
    VLat := APoints[I].Y;

    {$IFDEF ENABLE_COORD_RANGE_CHECK}
    if IsNan(VLon) or IsNan(VLat) or (Abs(VLon) > CMaxAbsCoord) or (Abs(VLat) > CMaxAbsCoord) then begin
      Result := FInnerCalc.ComputePolygonArea(APoints, ACount, ANotifier, AOperationID);
      Exit;
    end;
    VLat := EnsureRange(VLat, -90, 90);
    {$ENDIF}

    if I > 0 then begin
      VLon := VLon - 360 * Round((VLon - VPrevLon) / 360);
    end;
    VPrevLon := VLon;

    VPath[I].X := DoubleToClipperInt(VLon);
    VPath[I].Y := DoubleToClipperInt(VLat);

    if Assigned(ANotifier) and (I mod 1024 = 1023) then begin
      if ANotifier.IsOperationCanceled(AOperationID) then begin
        Result := NaN;
        Exit;
      end;
    end;
  end;

  // First and last vertices 180 degrees or more apart in the unwrapped longitude
  // (a ring around a pole): no planar representation - use the raw calculation
  if Abs(VPath[ACount - 1].X - VPath[0].X) >= DoubleToClipperInt(180) then begin
    Result := FInnerCalc.ComputePolygonArea(APoints, ACount, ANotifier, AOperationID);
    Exit;
  end;

  SetLength(VPaths, 1);
  VPaths[0] := VPath;

  VCounterContext := FClipperCounter.StartOperation;
  VClipper := TClipper.Create;
  try
    VClipper.AddSubject(VPaths);
    // the union runs in the planar lon/lat space (straight edges), while the
    // inner calculator treats edges as geodesics - fine for short edges
    VSucceeded := VClipper.Execute(TClipType.ctUnion, TFillRule.frNonZero, VSolution, VOpenPaths);
  finally
    VClipper.Free;
    FClipperCounter.FinishOperation(VCounterContext);
  end;

  if Assigned(ANotifier) and ANotifier.IsOperationCanceled(AOperationID) then begin
    Result := NaN;
    Exit;
  end;

  if not VSucceeded then begin
    Result := FInnerCalc.ComputePolygonArea(APoints, ACount, ANotifier, AOperationID);
    Exit;
  end;

  VArea := 0;
  for I := 0 to High(VSolution) do begin
    VCount := Length(VSolution[I]);
    if VCount < 3 then begin
      Continue;
    end;

    if VCount > Length(VRing) then begin
      SetLength(VRing, VCount);
    end;
    for J := 0 to VCount - 1 do begin
      VRing[J] := ClipperPointToDoublePoint(VSolution[I][J]);
    end;

    VRingArea := FInnerCalc.ComputePolygonArea(@VRing[0], VCount, ANotifier, AOperationID);
    if IsNan(VRingArea) then begin
      Result := NaN; // canceled
      Exit;
    end;

    if Clipper.Core.IsPositive(VSolution[I]) then begin
      VArea := VArea + VRingArea;
    end else begin
      VArea := VArea - VRingArea;
    end;

    if Assigned(ANotifier) and (I mod 256 = 255) then begin
      if ANotifier.IsOperationCanceled(AOperationID) then begin
        Result := NaN;
        Exit;
      end;
    end;
  end;

  Result := Abs(VArea);
end;

end.
