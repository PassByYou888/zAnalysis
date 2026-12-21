unit _190_Learn_LogisticsKDTree_Logic;

{ Logistics nearest-facility demo.

  Facilities and delivery points are synthetic points around Chengdu.  KDTree
  runs on a local equirectangular projection, which is the normal way to make a
  planar index usable for a city-scale latitude/longitude problem.  The demo
  validates every KDTree answer against brute-force Haversine distance, so a
  projection or index mistake cannot hide behind a pretty map. }

interface

uses
  LearnDemo.Canvas,
  System.SysUtils, System.Classes, System.Math, System.Diagnostics,
  Z.Core, Z.PascalStrings, Z.Learn.KM, Z.Learn.KDTree, Z.MemoryRaster;

const
  BASE_LAT = 30.67;
  BASE_LON = 104.06;
  FACILITY_COUNT = 96;
  DELIVERY_COUNT = 600;
  HUB_COUNT = 6;
  FACILITIES_PER_HUB = 16;
  DELIVERY_CLUSTERS = 8;
  DELIVERIES_PER_CLUSTER = 75;

type
  TGeoPoint = record
    Lon: Double;
    Lat: Double;
    { Unit-sphere embedding.  KDTree works in 3-D chord space, which is
      monotonic with great-circle distance and therefore avoids the near-tie
      mistakes of an equirectangular 2-D projection. }
    SX: Double;
    SY: Double;
    SZ: Double;
  end;

  TFacility = record
    Name: string;
    Geo: TGeoPoint;
  end;

  TDelivery = record
    Name: string;
    Geo: TGeoPoint;
    ProjectedIndex: Integer;
    ProjectedKm: Double;
    NearestIndex: Integer;
    NearestKm: Double;
  end;

  TLogisticsModel = record
    Facilities: array of TFacility;
    Deliveries: array of TDelivery;
    Distances: array of Double;
    MatchCount: Integer;
    MeanProjectionErrorM: Double;
    MaxProjectionErrorM: Double;
    MeanNearestKm: Double;
    P90NearestKm: Double;
    MaxNearestKm: Double;
    BuildUs: Double;
    SearchUs: Double;
    MeanQueryUs: Double;
  end;

function GenerateLogisticsNetwork(const Seed: Integer; out Model: TLogisticsModel): Boolean;
function SearchLogisticsModel(var Model: TLogisticsModel): Boolean;
function BuildLogisticsChart(const Model: TLogisticsModel; Width, Height: Integer): TLearnCanvas;
{ Generates the network, runs the KD-tree queries and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function LonKmPerDegree: Double;
begin
  Result := 111.320 * Cos(DegToRad(BASE_LAT));
end;

function HaversineKm(const Lon1, Lat1, Lon2, Lat2: Double): Double;
const
  EARTH_RADIUS_KM = 6371.0088;
var
  DLat, DLon, A, C: Double;
begin
  DLat := DegToRad(Lat2 - Lat1);
  DLon := DegToRad(Lon2 - Lon1);
  A := Sqr(Sin(DLat / 2)) +
    Cos(DegToRad(Lat1)) * Cos(DegToRad(Lat2)) * Sqr(Sin(DLon / 2));
  C := 2 * ArcTan2(Sqrt(A), Sqrt(Max(1E-12, 1 - A)));
  Result := EARTH_RADIUS_KM * C;
end;

procedure SetPointFromKm(KmX, KmY: Double; out P: TGeoPoint);
begin
  P.Lon := BASE_LON + KmX / LonKmPerDegree;
  P.Lat := BASE_LAT + KmY / 110.574;
  P.SX := Cos(DegToRad(P.Lat)) * Cos(DegToRad(P.Lon));
  P.SY := Cos(DegToRad(P.Lat)) * Sin(DegToRad(P.Lon));
  P.SZ := Sin(DegToRad(P.Lat));
end;

function GaussianRandom: Double;
var
  U1, U2: Double;
begin
  { Box-Muller with a lower bound on U1; TMT19937.Random is in [0,1). }
  U1 := Max(1E-9, TMT19937.Random);
  U2 := TMT19937.Random;
  Result := Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

function GenerateLogisticsNetwork(const Seed: Integer; out Model: TLogisticsModel): Boolean;
const
  HUB_X: array[0..HUB_COUNT - 1] of Double = (0, 12, -9, 15, -14, 6);
  HUB_Y: array[0..HUB_COUNT - 1] of Double = (0, 8, 11, -10, -6, -15);
  CLUSTER_X: array[0..DELIVERY_CLUSTERS - 1] of Double =
    (-18, 20, 2, 28, -25, 8, 30, -12);
  CLUSTER_Y: array[0..DELIVERY_CLUSTERS - 1] of Double =
    (5, -14, 22, 12, 18, -25, -2, -30);
var
  I, H, J, C: Integer;
  X, Y: Double;
begin
  Model := Default(TLogisticsModel);
  SetLength(Model.Facilities, FACILITY_COUNT);
  SetLength(Model.Deliveries, DELIVERY_COUNT);
  TMT19937.SetSeed(Seed);

  I := 0;
  for H := 0 to HUB_COUNT - 1 do
    for J := 0 to FACILITIES_PER_HUB - 1 do
      begin
        X := HUB_X[H] + GaussianRandom * 2.8;
        Y := HUB_Y[H] + GaussianRandom * 2.8;
        Model.Facilities[I].Name := Format('F%03d', [I]);
        SetPointFromKm(X, Y, Model.Facilities[I].Geo);
        Inc(I);
      end;

  I := 0;
  for C := 0 to DELIVERY_CLUSTERS - 1 do
    for J := 0 to DELIVERIES_PER_CLUSTER - 1 do
      begin
        X := CLUSTER_X[C] + GaussianRandom * 4.2;
        Y := CLUSTER_Y[C] + GaussianRandom * 4.2;
        Model.Deliveries[I].Name := Format('D%03d', [I]);
        SetPointFromKm(X, Y, Model.Deliveries[I].Geo);
        Inc(I);
      end;

  Result := (Length(Model.Facilities) = FACILITY_COUNT) and
    (Length(Model.Deliveries) = DELIVERY_COUNT);
end;

function Percentile90(const Values: array of Double): Double;
var
  Copy: array of Double;
  I, J: Integer;
  Temp: Double;
  Index: Integer;
begin
  SetLength(Copy, Length(Values));
  for I := 0 to High(Values) do
      Copy[I] := Values[I];
  for I := 1 to High(Copy) do
    begin
      Temp := Copy[I];
      J := I - 1;
      while (J >= 0) and (Copy[J] > Temp) do
        begin
          Copy[J + 1] := Copy[J];
          Dec(J);
        end;
      Copy[J + 1] := Temp;
    end;
  if Length(Copy) = 0 then
      Exit(0);
  Index := Round(0.90 * (Length(Copy) - 1));
  Result := Copy[Index];
end;

function SearchLogisticsModel(var Model: TLogisticsModel): Boolean;
var
  DL: TKDTreeDataList;
  KD: TKDTree;
  Vec: TKDTree_Vec;
  I, J, BestIdx, NodeIdx: Integer;
  D2, BestKm, D, SumError, MaxError, SumNearest, MaxNearest: Double;
  Node: PKDTree_Node;
  Watch: TStopwatch;
begin
  if (Length(Model.Facilities) <> FACILITY_COUNT) or
     (Length(Model.Deliveries) <> DELIVERY_COUNT) then
      Exit(False);

  Model.MatchCount := 0;
  Model.MeanProjectionErrorM := 0;
  Model.MaxProjectionErrorM := 0;
  Model.MeanNearestKm := 0;
  Model.MaxNearestKm := 0;
  SetLength(Model.Distances, DELIVERY_COUNT);

  DL := TKDTreeDataList.Create;
  KD := TKDTree.Create(3);
  try
    Watch := TStopwatch.StartNew;
    for I := 0 to High(Model.Facilities) do
      begin
        SetLength(Vec, 3);
        Vec[0] := Model.Facilities[I].Geo.SX;
        Vec[1] := Model.Facilities[I].Geo.SY;
        Vec[2] := Model.Facilities[I].Geo.SZ;
        DL.Add(Vec, Model.Facilities[I].Name);
      end;
    DL.Build(KD);
    Model.BuildUs := Watch.Elapsed.TotalMilliseconds * 1000;

    Watch := TStopwatch.StartNew;
    for I := 0 to High(Model.Deliveries) do
      begin
        SetLength(Vec, 3);
        Vec[0] := Model.Deliveries[I].Geo.SX;
        Vec[1] := Model.Deliveries[I].Geo.SY;
        Vec[2] := Model.Deliveries[I].Geo.SZ;
        D2 := 0;
        Node := KD.Search(Vec, D2);
        if Node = nil then
            Exit(False);
        NodeIdx := Integer(Node^.Vec.Index);
        if (NodeIdx < 0) or (NodeIdx > High(Model.Facilities)) then
            Exit(False);
        Model.Deliveries[I].ProjectedIndex := NodeIdx;
        { Convert unit-sphere chord length to great-circle kilometres. }
        Model.Deliveries[I].ProjectedKm :=
          2 * 6371.0088 * ArcSin(Min(1.0, Sqrt(Max(0, D2)) / 2));
      end;
    Model.SearchUs := Watch.Elapsed.TotalMilliseconds * 1000;
  finally
    KD.Free;
    DL.Free;
  end;

  SumError := 0;
  MaxError := 0;
  SumNearest := 0;
  MaxNearest := 0;
  for I := 0 to High(Model.Deliveries) do
    begin
      BestIdx := -1;
      BestKm := 1E30;
      for J := 0 to High(Model.Facilities) do
        begin
          D := HaversineKm(Model.Deliveries[I].Geo.Lon, Model.Deliveries[I].Geo.Lat,
            Model.Facilities[J].Geo.Lon, Model.Facilities[J].Geo.Lat);
          if D < BestKm then
            begin
              BestKm := D;
              BestIdx := J;
            end;
        end;
      if BestIdx < 0 then
          Exit(False);

      Model.Deliveries[I].NearestIndex := BestIdx;
      Model.Deliveries[I].NearestKm := BestKm;
      Model.Distances[I] := BestKm;

      D := Abs(Model.Deliveries[I].ProjectedKm - BestKm) * 1000;
      SumError := SumError + D;
      if D > MaxError then
          MaxError := D;
      SumNearest := SumNearest + BestKm;
      if BestKm > MaxNearest then
          MaxNearest := BestKm;
      if Model.Deliveries[I].ProjectedIndex = BestIdx then
          Inc(Model.MatchCount);
    end;

  Model.MeanProjectionErrorM := SumError / DELIVERY_COUNT;
  Model.MaxProjectionErrorM := MaxError;
  Model.MeanNearestKm := SumNearest / DELIVERY_COUNT;
  Model.MaxNearestKm := MaxNearest;
  Model.P90NearestKm := Percentile90(Model.Distances);
  Model.MeanQueryUs := Model.SearchUs / DELIVERY_COUNT;
  Result := True;
end;

function DistanceColor(Km: Double): TRColor;
begin
  if Km <= 2.0 then
      Result := RasterColor(72, 190, 120, 255)
  else if Km <= 5.0 then
      Result := RasterColor(255, 205, 86, 255)
  else
      Result := RasterColor(240, 96, 96, 255);
end;

function BuildLogisticsChart(const Model: TLogisticsModel; Width, Height: Integer): TLearnCanvas;
const
  MAP_X = 54;
  MAP_Y = 124;
  MAP_W = 500;
  MAP_H = 450;
  RIGHT_X = 580;
  RIGHT_Y = 124;
  RIGHT_W = 310;
  RIGHT_H = 450;
  BIN_COUNT = 12;
var
  I, PX, PY: Integer;
  LonMin, LonMax, LatMin, LatMax, RangeLon, RangeLat: Double;
  X0, X1, Y0, Y1: Double;
  P: TGeoPoint;
  Bin: array[0..BIN_COUNT - 1] of Integer;
  MaxBin, BinIdx, BarH, BarX, BaseY: Integer;
  RightX0, RightX1: Integer;
  ThresholdX: Integer;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));
  Result.DrawText('Logistics nearest-facility search', 20, 8, 18,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('facilities=%d  delivery_points=%d  match=%d/%d',
    [Length(Model.Facilities), Length(Model.Deliveries),
     Model.MatchCount, Length(Model.Deliveries)]), 20, 62, 13,
    RasterColor(180, 190, 210, 255));
  Result.DrawText(
    'KDTree on a unit-sphere embedding; every answer is checked against brute-force Haversine distance.',
    20, 84, 12, RasterColor(130, 145, 170, 255));

  Result.FillRect(MAP_X, MAP_Y, MAP_X + MAP_W, MAP_Y + MAP_H,
    RasterColor(22, 28, 40, 255));
  Result.DrawText('Facilities and delivery points', MAP_X + 12, MAP_Y + 8, 14,
    RasterColor(230, 236, 248, 255));

  LonMin := Model.Facilities[0].Geo.Lon;
  LonMax := LonMin;
  LatMin := Model.Facilities[0].Geo.Lat;
  LatMax := LatMin;
  for I := 0 to High(Model.Facilities) do
    begin
      LonMin := Min(LonMin, Model.Facilities[I].Geo.Lon);
      LonMax := Max(LonMax, Model.Facilities[I].Geo.Lon);
      LatMin := Min(LatMin, Model.Facilities[I].Geo.Lat);
      LatMax := Max(LatMax, Model.Facilities[I].Geo.Lat);
    end;
  for I := 0 to High(Model.Deliveries) do
    begin
      LonMin := Min(LonMin, Model.Deliveries[I].Geo.Lon);
      LonMax := Max(LonMax, Model.Deliveries[I].Geo.Lon);
      LatMin := Min(LatMin, Model.Deliveries[I].Geo.Lat);
      LatMax := Max(LatMax, Model.Deliveries[I].Geo.Lat);
    end;
  RangeLon := Max(1E-6, LonMax - LonMin);
  RangeLat := Max(1E-6, LatMax - LatMin);
  X0 := MAP_X + 30;
  X1 := MAP_X + MAP_W - 20;
  Y0 := MAP_Y + 42;
  Y1 := MAP_Y + MAP_H - 34;

  for I := 0 to High(Model.Deliveries) do
    begin
      P := Model.Deliveries[I].Geo;
      PX := Round(X0 + (P.Lon - LonMin) / RangeLon * (X1 - X0));
      PY := Round(Y1 - (P.Lat - LatMin) / RangeLat * (Y1 - Y0));
      Result.FillRect(PX - 2, PY - 2, PX + 2, PY + 2,
        DistanceColor(Model.Deliveries[I].NearestKm));
    end;
  for I := 0 to High(Model.Facilities) do
    begin
      P := Model.Facilities[I].Geo;
      PX := Round(X0 + (P.Lon - LonMin) / RangeLon * (X1 - X0));
      PY := Round(Y1 - (P.Lat - LatMin) / RangeLat * (Y1 - Y0));
      Result.FillRect(PX - 3, PY - 3, PX + 3, PY + 3,
        RasterColor(255, 150, 70, 255));
    end;

  Result.DrawText('green <= 2 km   yellow <= 5 km   red > 5 km   orange = facility',
    MAP_X + 12, MAP_Y + MAP_H + 8, 9, RasterColor(150, 160, 180, 255));
  Result.DrawText(Format('mean nearest = %.2f km   p90 = %.2f km   max = %.2f km',
    [Model.MeanNearestKm, Model.P90NearestKm, Model.MaxNearestKm]),
    MAP_X + 12, MAP_Y + MAP_H + 23, 9, RasterColor(150, 160, 180, 255));

  Result.FillRect(RIGHT_X, RIGHT_Y, RIGHT_X + RIGHT_W, RIGHT_Y + RIGHT_H,
    RasterColor(22, 28, 40, 255));
  Result.DrawText('Nearest-facility distance', RIGHT_X + 12, RIGHT_Y + 8, 14,
    RasterColor(230, 236, 248, 255));

  for I := 0 to BIN_COUNT - 1 do
      Bin[I] := 0;
  for I := 0 to High(Model.Distances) do
    begin
      BinIdx := Trunc(Model.Distances[I]);
      if BinIdx > BIN_COUNT - 1 then
          BinIdx := BIN_COUNT - 1;
      Inc(Bin[BinIdx]);
    end;
  MaxBin := 1;
  for I := 0 to BIN_COUNT - 1 do
      MaxBin := Max(MaxBin, Bin[I]);

  RightX0 := RIGHT_X + 26;
  RightX1 := RIGHT_X + RIGHT_W - 14;
  BaseY := RIGHT_Y + 350;
  Result.LineF(RightX0, BaseY, RightX1, BaseY, RasterColor(70, 78, 96, 255), False);
  for I := 0 to BIN_COUNT - 1 do
    begin
      BarX := RightX0 + I * (RightX1 - RightX0) div BIN_COUNT;
      BarH := Round(Bin[I] / MaxBin * 220);
      Result.FillRect(BarX + 3, BaseY - BarH, BarX + (RightX1 - RightX0) div BIN_COUNT - 3,
        BaseY, RasterColor(105, 178, 255, 255));
      if I mod 3 = 0 then
          Result.DrawText(Format('%d', [I]), BarX, BaseY + 6, 9,
            RasterColor(150, 160, 180, 255));
    end;
  ThresholdX := RightX0 + Round(5.0 / BIN_COUNT * (RightX1 - RightX0));
  Result.LineF(ThresholdX, RIGHT_Y + 70, ThresholdX, BaseY,
    RasterColor(255, 205, 86, 255), False);
  Result.DrawText('yellow = 5 km', RIGHT_X + 12, BaseY + 24, 9,
    RasterColor(150, 160, 180, 255));

  Result.DrawText(Format('match rate = %.1f%%',
    [Model.MatchCount / Max(1, Length(Model.Deliveries)) * 100]),
    RIGHT_X + 12, RIGHT_Y + 44, 10, RasterColor(72, 190, 120, 255));
  Result.DrawText(Format('mean error = %.2f m   max = %.2f m',
    [Model.MeanProjectionErrorM, Model.MaxProjectionErrorM]),
    RIGHT_X + 12, RIGHT_Y + 64, 9, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('build = %.1f us   query = %.2f us',
    [Model.BuildUs, Model.MeanQueryUs]),
    RIGHT_X + 12, BaseY + 40, 9, RasterColor(180, 190, 210, 255));

  Result.DrawText(Format('facility_count=%d   delivery_count=%d',
    [Length(Model.Facilities), Length(Model.Deliveries)]),
    20, Height - 34, 11, RasterColor(180, 190, 210, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TLogisticsModel;
  OK: Boolean;
begin
  Result := nil;
  Model := Default(TLogisticsModel);
  OK := GenerateLogisticsNetwork(20261124, Model);
  if OK then
      OK := SearchLogisticsModel(Model);
  if not OK then
      Exit;
  Result := BuildLogisticsChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Model: TLogisticsModel;
  SL: TStringList;
  OK: Boolean;
  Pass: Boolean;
begin
  Model := Default(TLogisticsModel);
  OK := GenerateLogisticsNetwork(20261124, Model);
  if OK then
      OK := SearchLogisticsModel(Model);

  { A wrong nearest facility is a business error, so match rate must be exact.
    The projection error bound is deliberately tighter than one city block. }
  Pass := OK and (Model.MatchCount = DELIVERY_COUNT) and
    (Model.MeanProjectionErrorM <= 20.0) and
    (Model.MaxProjectionErrorM <= 60.0) and
    (Model.P90NearestKm <= 20.0);

  SL := TStringList.Create;
  try
    SL.Add('LOGISTICS_KDTREE_SELFTEST');
    SL.Add(Format('facilities=%d', [Length(Model.Facilities)]));
    SL.Add(Format('deliveries=%d', [Length(Model.Deliveries)]));
    SL.Add(Format('build_us=%.4f', [Model.BuildUs]));
    SL.Add(Format('search_us=%.4f', [Model.SearchUs]));
    SL.Add(Format('mean_query_us=%.4f', [Model.MeanQueryUs]));
    SL.Add(Format('match_count=%d', [Model.MatchCount]));
    SL.Add(Format('match_rate=%.4f',
      [Model.MatchCount / Max(1, Length(Model.Deliveries))]));
    SL.Add(Format('mean_projection_error_m=%.4f', [Model.MeanProjectionErrorM]));
    SL.Add(Format('max_projection_error_m=%.4f', [Model.MaxProjectionErrorM]));
    SL.Add(Format('mean_nearest_km=%.4f', [Model.MeanNearestKm]));
    SL.Add(Format('p90_nearest_km=%.4f', [Model.P90NearestKm]));
    SL.Add(Format('max_nearest_km=%.4f', [Model.MaxNearestKm]));
    SL.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    SL.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := SL.Text;
  finally
    SL.Free;
  end;
end;

end.

