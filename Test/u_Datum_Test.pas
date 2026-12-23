unit u_Datum_Test;

interface

uses
  TestFramework,
  i_Datum,
  u_Datum,
  t_GeoTypes;

type
  TestTDatum = class(TTestCase)
  published
    procedure TestCalcDist;
    procedure TestCalcFinishPosition;
  end;

implementation

uses
  Math,
  c_CoordConverter,
  i_GeoCalcConfig,
  u_BaseInterfacedObject;

type
  TGeoCalcConfigStub = class(TBaseInterfacedObject, IGeoCalcConfigStatic)
  private
    function GetDatumSource: TGeoCalcDatumSource;
    function GetDistanceAlg: TGeoCalcDistanceAlg;
    function GetAreaAlg: TGeoCalcAreaAlg;
    function GetFixSelfIntersections: Boolean;
    function GetUseCache: Boolean;
    function GetCacheMaxEntries: Integer;
  end;

{ TGeoCalcConfigStub }

function TGeoCalcConfigStub.GetAreaAlg: TGeoCalcAreaAlg;
begin
  Result := aaQGIS;
end;

function TGeoCalcConfigStub.GetCacheMaxEntries: Integer;
begin
  Result := 0;
end;

function TGeoCalcConfigStub.GetDatumSource: TGeoCalcDatumSource;
begin
  Result := dsWGS84;
end;

function TGeoCalcConfigStub.GetDistanceAlg: TGeoCalcDistanceAlg;
begin
  Result := daVincenty;
end;

function TGeoCalcConfigStub.GetFixSelfIntersections: Boolean;
begin
  Result := False;
end;

function TGeoCalcConfigStub.GetUseCache: Boolean;
begin
  Result := False;
end;

function MakeGeoCalcConfig: IGeoCalcConfigStatic;
begin
  Result := TGeoCalcConfigStub.Create;
end;

procedure TestTDatum.TestCalcDist;
var
  ReturnValue: Double;
  AFinish: TDoublePoint;
  AStart: TDoublePoint;
  AInitialBearing: Double;
  AFinalBearing: Double;
  VDatum: IDatum;
begin
  VDatum := TDatum.Create(0, CGELonLatProjectionEPSG, 6378137.0000, 6356752.3142, MakeGeoCalcConfig());

  AStart.Y := 53.00; // Lat
  AStart.X := 30.00; // Lon

  AFinish.Y := 60.4826175;  // Lat
  AFinish.X := 39.09439537; // Lon

  ReturnValue := VDatum.CalcDist(AStart, AFinish);

  CheckEquals(Round(ReturnValue), 1000000);

  ReturnValue := VDatum.CalcDist(AStart, AFinish, AInitialBearing, AFinalBearing);

  CheckEquals(Round(ReturnValue), 1000000);
end;

procedure TestTDatum.TestCalcFinishPosition;
var
  ReturnValue: TDoublePoint;
  ADistance: Double;
  AStart: TDoublePoint;
  VDatum: IDatum;
begin
  VDatum := TDatum.Create(0, CGELonLatProjectionEPSG, 6378137.0000, 6356752.3142, MakeGeoCalcConfig());

  AStart.Y := 53.00; // Lat
  AStart.X := 30.00; // Lon
  ADistance := 1000000; // 1000 km

  ReturnValue := VDatum.CalcFinishPosition(AStart, 30, ADistance);

  CheckEquals(RoundTo(ReturnValue.Y, -7), RoundTo(60.4826175, -7));
  CheckEquals(RoundTo(ReturnValue.X, -8), RoundTo(39.09439537, -8));
end;

initialization
  RegisterTest(TestTDatum.Suite);

end.

