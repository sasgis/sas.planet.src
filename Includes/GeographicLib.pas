{*******************************************************************************
 The MIT License (MIT); this license applies to GeographicLib,
 versions 1.12 and later.

 Copyright (c) 2008-2016, Charles Karney

 Permission is hereby granted, free of charge, to any person
 obtaining a copy of this software and associated documentation
 files (the "Software"), to deal in the Software without
 restriction, including without limitation the rights to use, copy,
 modify, merge, publish, distribute, sublicense, and/or sell copies
 of the Software, and to permit persons to whom the Software is
 furnished to do so, subject to the following conditions:

 The above copyright notice and this permission notice shall be
 included in all copies or substantial portions of the Software.

 THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
 EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
 MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 NONINFRINGEMENT.  IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
 HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
 WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
 DEALINGS IN THE SOFTWARE.

 http://geographiclib.sourceforge.net/
*******************************************************************************}

unit GeographicLib;

interface

uses
  Windows,
  SysUtils;

const
  geodesic_dll = 'geodesic.dll';

type
  EGeographicLibError = class(Exception);

  geod_geodesic = record
    a: Double;
    f: Double;
    f1, e2, ep2, n, b, c2, etol2: Double;
    A3x: array [0..5] of Double;
    C3x: array [0..14] of Double;
    C4x: array [0..20] of Double;
  end;
  geod_geodesic_ptr = ^geod_geodesic;

  geod_polygon = record
    lat: Double;
    lon: Double;
    lat0: Double;
    lon0: Double;
    A: array [0..1] of Double;
    P: array [0..1] of Double;
    polyline: Integer;
    crossings: Integer;
    num: Cardinal;
  end;
  geod_polygon_ptr = ^geod_polygon;

var
  geod_init: procedure(
    const g: geod_geodesic_ptr;
    const a, f: Double
  ); cdecl;

  geod_direct: procedure(
    const g: geod_geodesic_ptr;
    const lat1, lon1, azi1, s12: Double;
    out lat2, lon2, azi2: Double
  ); cdecl;

  geod_inverse: procedure(
    const g: geod_geodesic_ptr;
    const lat1, lon1, lat2, lon2: Double;
    out s12, azi1, azi2: Double
  ); cdecl;

  geod_polygon_init: procedure(
    const p: geod_polygon_ptr;
    const polylinep: Integer
  ); cdecl;

  geod_polygon_addpoint: procedure(
    const g: geod_geodesic_ptr;
    const p: geod_polygon_ptr;
    const lat, lon: Double
  ); cdecl;

  geod_polygon_compute: function(
    const g: geod_geodesic_ptr;
    const p: geod_polygon_ptr;
    const reverse, sign: Integer;
    out pA: Double;
    out pP: Double
  ): Cardinal; cdecl;

  geod_polygonarea: procedure(
    const g: geod_geodesic_ptr;
    const lats: PDouble;
    const lons: PDouble;
    const n: Integer;
    out pA: Double;
    out pP: Double
  ); cdecl;

function init_geodesic_dll(
  const ALibName: string = geodesic_dll;
  const ARaiseExceptions: Boolean = True
): Boolean;

implementation

uses
  SyncObjs;

type
  TLibState = record
    FState: Integer;
    function GetValue: Integer; inline;
    procedure SetValue(const AValue: Integer); inline;
    property Value: Integer read GetValue write SetValue;
  end;

const
  GEOGRAPHICLIB_STATE_NONE = 0;
  GEOGRAPHICLIB_STATE_LOADED = 1;
  GEOGRAPHICLIB_STATE_LOAD_ERROR = 2;

function TLibState.GetValue: Integer;
begin
  Result := InterlockedCompareExchange(FState, 0, 0);
end;

procedure TLibState.SetValue(const AValue: Integer);
begin
  InterlockedExchange(FState, AValue);
end;

var
  GState: TLibState;
  GHandle: THandle = 0;
  GLock: TCriticalSection = nil;
  GLastError: string = '';

procedure _safe_internal_init_geodesic;
const
  wgs84_a: Double = 6378137;
  wgs84_f: Double = 1/298.257223563;
var
  VGeod: geod_geodesic;
begin
  geod_init(@VGeod, wgs84_a, wgs84_f);
end;

function init_geodesic_dll(const ALibName: string; const ARaiseExceptions: Boolean): Boolean;

  function GetProcAddr(const AProcName: string): Pointer;
  begin
    Result := GetProcAddress(GHandle, PChar(AProcName));
    if Result = nil then begin
      raise EGeographicLibError.Create('Cannot load function "' + AProcName + '" from ' + ALibName);
    end;
  end;

var
  VState: Integer;
begin
  VState := GState.Value;

  if VState = GEOGRAPHICLIB_STATE_LOADED then begin
    Result := True;
    Exit;
  end;

  GLock.Acquire;
  try
    VState := GState.Value;

    if VState = GEOGRAPHICLIB_STATE_LOADED then begin
      Result := True;
      Exit;
    end;

    if VState = GEOGRAPHICLIB_STATE_LOAD_ERROR then begin
      if ARaiseExceptions then begin
        raise EGeographicLibError.Create(GLastError);
      end;
      Result := False;
      Exit;
    end;

    GHandle := LoadLibrary(PChar(ALibName));
    try
      if GHandle = 0 then begin
        raise EGeographicLibError.Create('Cannot load ' + ALibName);
      end;

      geod_init := GetProcAddr('geod_init');
      geod_direct := GetProcAddr('geod_direct');
      geod_inverse := GetProcAddr('geod_inverse');
      geod_polygon_init := GetProcAddr('geod_polygon_init');
      geod_polygon_addpoint := GetProcAddr('geod_polygon_addpoint');
      geod_polygon_compute := GetProcAddr('geod_polygon_compute');
      geod_polygonarea := GetProcAddr('geod_polygonarea');

      _safe_internal_init_geodesic;

      GState.Value := GEOGRAPHICLIB_STATE_LOADED;
      Result := True;
    except
      on E: Exception do begin
        GState.Value := GEOGRAPHICLIB_STATE_LOAD_ERROR;
        GLastError := E.Message;

        geod_init := nil;
        geod_direct := nil;
        geod_inverse := nil;
        geod_polygon_init := nil;
        geod_polygon_addpoint := nil;
        geod_polygon_compute := nil;
        geod_polygonarea := nil;

        if GHandle <> 0 then begin
          FreeLibrary(GHandle);
          GHandle := 0;
        end;

        if ARaiseExceptions then begin
          raise;
        end else begin
          Result := False;
        end;
      end;
    end;
  finally
    GLock.Release;
  end;
end;

procedure free_geodesic_dll;
begin
  GLock.Acquire;
  try
    GState.Value := GEOGRAPHICLIB_STATE_NONE;
    GLastError := '';

    geod_init := nil;
    geod_direct := nil;
    geod_inverse := nil;
    geod_polygon_init := nil;
    geod_polygon_addpoint := nil;
    geod_polygon_compute := nil;
    geod_polygonarea := nil;

    if GHandle <> 0 then begin
      FreeLibrary(GHandle);
      GHandle := 0;
    end;
  finally
    GLock.Release;
  end;
end;

initialization
  GLock := TCriticalSection.Create;
  GState.Value := GEOGRAPHICLIB_STATE_NONE;

finalization
  free_geodesic_dll;
  FreeAndNil(GLock);

end.
