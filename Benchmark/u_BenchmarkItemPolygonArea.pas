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

unit u_BenchmarkItemPolygonArea;

interface

uses
  GeographicLib,
  t_GeoTypes,
  t_Hash,
  i_Datum,
  i_PolygonAreaCalculator,
  u_BenchmarkItemBase;

type
  // Measures the polygon area calculation for a given calculator and a
  // pre-built polygon fixture
  TBenchmarkItemPolygonArea = class(TBenchmarkItemBase)
  private
    FAreaCalc: IPolygonAreaCalculator;
    FPoints: PDoublePointArray;
    FPointsCount: Integer;
  protected
    function RunOneStep: Integer; override;
  public
    constructor Create(
      const AName: string;
      const AAreaCalc: IPolygonAreaCalculator;
      const APoints: PDoublePointArray;
      const APointsCount: Integer
    );
  end;

  // Measures IDatum.CalcPolygonArea - the area calculator behind the results
  // cache of the datum
  TBenchmarkItemDatumPolygonArea = class(TBenchmarkItemBase)
  private
    FDatum: IDatum;
    FPoints: PDoublePointArray;
    FPointsCount: Integer;
    FHash: THashValue;
  protected
    function RunOneStep: Integer; override;
  public
    constructor Create(
      const AName: string;
      const ADatum: IDatum;
      const APoints: PDoublePointArray;
      const APointsCount: Integer;
      const AHash: THashValue = 0 // hash of the points, 0 = unknown
    );
  end;

  // Measures the one-shot geod_polygonarea DLL call (the whole polygon is
  // passed as two separate arrays and processed inside the DLL)
  TBenchmarkItemGeographicLibPolygonAreaOneShot = class(TBenchmarkItemBase)
  private
    FGeod: geod_geodesic;
    FLats: array of Double;
    FLons: array of Double;
    FPointsCount: Integer;
  protected
    function RunOneStep: Integer; override;
  public
    constructor Create(
      const AName: string;
      const ARadiusA, ARadiusB: Double;
      const APoints: PDoublePointArray;
      const APointsCount: Integer
    );
  end;

implementation

uses
  SysUtils,
  u_GlobalDllName;

{ TBenchmarkItemPolygonArea }

constructor TBenchmarkItemPolygonArea.Create(
  const AName: string;
  const AAreaCalc: IPolygonAreaCalculator;
  const APoints: PDoublePointArray;
  const APointsCount: Integer
);
begin
  Assert(Assigned(AAreaCalc));
  Assert(Assigned(APoints));
  Assert(APointsCount > 0);
  inherited Create(True, AName, 1);
  FAreaCalc := AAreaCalc;
  FPoints := APoints;
  FPointsCount := APointsCount;
end;

function TBenchmarkItemPolygonArea.RunOneStep: Integer;
begin
  FAreaCalc.ComputePolygonArea(FPoints, FPointsCount);
  Result := 1;
end;

{ TBenchmarkItemDatumPolygonArea }

constructor TBenchmarkItemDatumPolygonArea.Create(
  const AName: string;
  const ADatum: IDatum;
  const APoints: PDoublePointArray;
  const APointsCount: Integer;
  const AHash: THashValue
);
begin
  Assert(Assigned(ADatum));
  Assert(Assigned(APoints));
  Assert(APointsCount > 0);
  inherited Create(True, AName, 1);
  FDatum := ADatum;
  FPoints := APoints;
  FPointsCount := APointsCount;
  FHash := AHash;
end;

function TBenchmarkItemDatumPolygonArea.RunOneStep: Integer;
begin
  FDatum.CalcPolygonArea(FPoints, FPointsCount, FHash);
  Result := 1;
end;

{ TBenchmarkItemGeographicLibPolygonAreaOneShot }

constructor TBenchmarkItemGeographicLibPolygonAreaOneShot.Create(
  const AName: string;
  const ARadiusA, ARadiusB: Double;
  const APoints: PDoublePointArray;
  const APointsCount: Integer
);
var
  I: Integer;
begin
  Assert(Assigned(APoints));
  Assert(APointsCount > 0);
  inherited Create(True, AName, 1);

  if init_geodesic_dll(GDllName.Geodesic, True {will rise exception on error}) then begin
    geod_init(@FGeod, ARadiusA, ((ARadiusA - ARadiusB) / ARadiusA));
  end;

  // de-interleave X=lon / Y=lat into two separate arrays
  FPointsCount := APointsCount;
  SetLength(FLats, APointsCount);
  SetLength(FLons, APointsCount);
  for I := 0 to APointsCount - 1 do begin
    FLats[I] := APoints[I].Y;
    FLons[I] := APoints[I].X;
  end;
end;

function TBenchmarkItemGeographicLibPolygonAreaOneShot.RunOneStep: Integer;
var
  VArea: Double;
  VPerimeter: Double;
begin
  geod_polygonarea(@FGeod, @FLats[0], @FLons[0], FPointsCount, VArea, VPerimeter);
  Result := 1;
end;

end.
