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

unit u_GeoCalcCache;

interface

uses
  SyncObjs,
  Generics.Collections,
  t_GeoTypes,
  t_Hash,
  i_GeoCalcCache,
  i_GeoCalcPerformanceCounters,
  i_HashFunctionImpl,
  i_InternalPerformanceCounter,
  u_BaseInterfacedObject;

type
  TGeoCalcCache = class(TBaseInterfacedObject, IGeoCalcCache)
  private type
    TCachedResults = TDictionary<THashValue, Double>;
  private
    FHashFunction: IHashFunctionImpl;
    FLock: TCriticalSection;
    FAreaCache: TCachedResults;
    FPerimeterCache: TCachedResults;
    FMaxEntries: Integer;
    FHashCounter: IInternalPerformanceCounter;
    FAreaHitCounter: IInternalPerformanceCounter;
    FAreaMissCounter: IInternalPerformanceCounter;
    FPerimeterHitCounter: IInternalPerformanceCounter;
    FPerimeterMissCounter: IInternalPerformanceCounter;
  private
    function TryGet(
      const ACache: TCachedResults;
      const AHitCounter, AMissCounter: IInternalPerformanceCounter;
      const AKey: THashValue;
      out AValue: Double
    ): Boolean; {$IFNDEF DEBUG} inline; {$ENDIF}
    procedure Add(
      const ACache: TCachedResults;
      const AKey: THashValue;
      const AValue: Double
    ); {$IFNDEF DEBUG} inline; {$ENDIF}
  private
    { IGeoCalcCache }
    function CalcKey(
      const APoints: PDoublePointArray;
      const ACount: Integer;
      const AHash: THashValue
    ): THashValue;

    function TryGetArea(
      const AKey: THashValue;
      out AArea: Double
    ): Boolean;

    procedure AddArea(
      const AKey: THashValue;
      const AArea: Double
    );

    function TryGetPerimeter(
      const AKey: THashValue;
      out APerimeter: Double
    ): Boolean;

    procedure AddPerimeter(
      const AKey: THashValue;
      const APerimeter: Double
    );
  public
    constructor Create(
      const AMaxEntries: Integer; // capacity of each of the two caches, 0 disables the cache
      const APerformanceCounters: IGeoCalcPerformanceCounters
    );
    destructor Destroy; override;
  end;

implementation

uses
  Math,
  SysUtils,
  u_HashFunctionCityHash;

{ TGeoCalcCache }

constructor TGeoCalcCache.Create(
  const AMaxEntries: Integer;
  const APerformanceCounters: IGeoCalcPerformanceCounters
);
begin
  inherited Create;

  FMaxEntries := AMaxEntries;

  FHashFunction := THashFunctionCityHash.Create;
  FLock := TCriticalSection.Create;
  FAreaCache := TCachedResults.Create(AMaxEntries);
  FPerimeterCache := TCachedResults.Create(AMaxEntries);

  FHashCounter := APerformanceCounters.CacheHash;
  FAreaHitCounter := APerformanceCounters.CacheAreaHit;
  FAreaMissCounter := APerformanceCounters.CacheAreaMiss;
  FPerimeterHitCounter := APerformanceCounters.CachePerimeterHit;
  FPerimeterMissCounter := APerformanceCounters.CachePerimeterMiss;
end;

destructor TGeoCalcCache.Destroy;
begin
  FreeAndNil(FPerimeterCache);
  FreeAndNil(FAreaCache);
  FreeAndNil(FLock);
  inherited Destroy;
end;

function TGeoCalcCache.CalcKey(
  const APoints: PDoublePointArray;
  const ACount: Integer;
  const AHash: THashValue
): THashValue;
begin
  Result := AHash;

  // nothing is stored with a zero capacity, so there is nothing to hash for either
  if (Result <> 0) or (FMaxEntries <= 0) then begin
    Exit;
  end;

  var VCounterContext := FHashCounter.StartOperation;
  try
    Result := FHashFunction.CalcHash(APoints, ACount * SizeOf(TDoublePoint));
  finally
    FHashCounter.FinishOperation(VCounterContext);
  end;
end;

function TGeoCalcCache.TryGetArea(
  const AKey: THashValue;
  out AArea: Double
): Boolean;
begin
  Result := TryGet(FAreaCache, FAreaHitCounter, FAreaMissCounter, AKey, AArea);
end;

procedure TGeoCalcCache.AddArea(const AKey: THashValue; const AArea: Double);
begin
  Add(FAreaCache, AKey, AArea);
end;

function TGeoCalcCache.TryGetPerimeter(
  const AKey: THashValue;
  out APerimeter: Double
): Boolean;
begin
  Result := TryGet(FPerimeterCache, FPerimeterHitCounter, FPerimeterMissCounter, AKey, APerimeter);
end;

procedure TGeoCalcCache.AddPerimeter(
  const AKey: THashValue;
  const APerimeter: Double
);
begin
  Add(FPerimeterCache, AKey, APerimeter);
end;

function TGeoCalcCache.TryGet(
  const ACache: TCachedResults;
  const AHitCounter, AMissCounter: IInternalPerformanceCounter;
  const AKey: THashValue;
  out AValue: Double
): Boolean;
begin
  Result := False;
  AValue := 0;

  if FMaxEntries <= 0 then begin
    Exit;
  end;

  var VCounterContext := AHitCounter.StartOperation;
  FLock.Acquire;
  try
    Result := ACache.TryGetValue(AKey, AValue);
  finally
    FLock.Release;
    if Result then begin
      AHitCounter.FinishOperation(VCounterContext);
    end else begin
      AMissCounter.FinishOperation(VCounterContext);
    end;
  end;
end;

procedure TGeoCalcCache.Add(
  const ACache: TCachedResults;
  const AKey: THashValue;
  const AValue: Double
);
begin
  // a canceled operation (NaN) must not poison the cache
  if (FMaxEntries <= 0) or IsNan(AValue) then begin
    Exit;
  end;

  FLock.Acquire;
  try
    // the cache is dropped entirely when it is full
    if ACache.Count >= FMaxEntries then begin
      ACache.Clear;
      // Clear releases the storage - reserve it again
      ACache.Capacity := FMaxEntries;
    end;
    ACache.AddOrSetValue(AKey, AValue);
  finally
    FLock.Release;
  end;
end;

end.
