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

unit u_DistanceCalculatorByGeographicLib;

interface

uses
  Windows,
  GeographicLib,
  i_DistanceCalculator,
  i_GeoCalcPerformanceCounters,
  i_InternalPerformanceCounter,
  u_BaseInterfacedObject;

type
  TDistanceCalculatorByGeographicLib = class(TBaseInterfacedObject, IDistanceCalculator)
  private
    FGeod: geod_geodesic;
    FInverseCounter: IInternalPerformanceCounter;
    FDirectCounter: IInternalPerformanceCounter;
  private
    { IDistanceCalculator }
    procedure ComputeFinishPosition(
      const ALat1, ALon1: Double;
      const AInitialBearing: Double;
      const ADistance: Double;
      out ALat2, ALon2: Double
    );
    function ComputeDistance(
      const ALat1, ALon1: Double;
      const ALat2, ALon2: Double;
      out AInitialBearing: Double;
      out AFinalBearing: Double
    ): Double; overload;
    function ComputeDistance(
      const ALat1, ALon1: Double;
      const ALat2, ALon2: Double
    ): Double; overload;
  public
    constructor Create(
      const ARadiusA: Double;
      const ARadiusB: Double;
      const APerformanceCounters: IGeoCalcPerformanceCounters
    );
  end;

implementation

uses
  SysUtils,
  Math,
  u_GlobalDllName;

{ TDistanceCalculatorByGeographicLib }

constructor TDistanceCalculatorByGeographicLib.Create(
  const ARadiusA: Double;
  const ARadiusB: Double;
  const APerformanceCounters: IGeoCalcPerformanceCounters
);
begin
  inherited Create;

  FInverseCounter := APerformanceCounters.DistanceGeographicLibInverse;
  FDirectCounter := APerformanceCounters.DistanceGeographicLibDirect;

  if init_geodesic_dll(GDllName.Geodesic) then begin
    geod_init(@FGeod, ARadiusA, ((ARadiusA - ARadiusB) / ARadiusA));
  end;
end;

procedure TDistanceCalculatorByGeographicLib.ComputeFinishPosition(
  const ALat1, ALon1: Double;
  const AInitialBearing: Double;
  const ADistance: Double;
  out ALat2, ALon2: Double
);
var
  VAzi2: Double;
begin
  {$IFDEF DEBUG}
  var VCounterContext := FDirectCounter.StartOperation;
  try
  {$ENDIF}

    ALat2 := NAN; ALon2 := NAN; VAzi2 := NAN;
    geod_direct(@FGeod, ALat1, ALon1, AInitialBearing, ADistance, ALat2, ALon2, VAzi2);

  {$IFDEF DEBUG}
  finally
    FDirectCounter.FinishOperation(VCounterContext);
  end;
  {$ENDIF}
end;

function TDistanceCalculatorByGeographicLib.ComputeDistance(
  const ALat1, ALon1: Double;
  const ALat2, ALon2: Double;
  out AInitialBearing: Double;
  out AFinalBearing: Double
): Double;
begin
  {$IFDEF DEBUG}
  var VCounterContext := FInverseCounter.StartOperation;
  try
  {$ENDIF}

    geod_inverse(@FGeod, ALat1, ALon1, ALat2, ALon2, Result, AInitialBearing, AFinalBearing);

    if AInitialBearing < 0 then begin
      AInitialBearing := AInitialBearing + 360;
    end;

    AFinalBearing := AFinalBearing - 180;
    if AFinalBearing < 0 then begin
      AFinalBearing := AFinalBearing + 360;
    end;

  {$IFDEF DEBUG}
  finally
    FInverseCounter.FinishOperation(VCounterContext);
  end;
  {$ENDIF}
end;

function TDistanceCalculatorByGeographicLib.ComputeDistance(const ALat1, ALon1, ALat2, ALon2: Double): Double;
var
  VInitialBearing: Double;
  VFinalBearing: Double;
begin
  {$IFDEF DEBUG}
  var VCounterContext := FInverseCounter.StartOperation;
  try
  {$ENDIF}
    geod_inverse(@FGeod, ALat1, ALon1, ALat2, ALon2, Result, VInitialBearing, VFinalBearing);
  {$IFDEF DEBUG}
  finally
    FInverseCounter.FinishOperation(VCounterContext);
  end;
  {$ENDIF}
end;

end.
