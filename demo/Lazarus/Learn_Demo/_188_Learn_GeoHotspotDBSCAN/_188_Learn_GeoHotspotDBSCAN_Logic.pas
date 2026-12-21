unit _188_Learn_GeoHotspotDBSCAN_Logic;

{$MODE DELPHI}{$H+}

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes, LearnDemo.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.Learn.DBSCAN, Z.Geometry2D,
  Z.MemoryRaster;

const
  GEO_POINTS = 560;
  GEO_HOTSPOTS = 4;
  GEO_POINTS_PER_HOTSPOT = 120;
  GEO_NOISE_POINTS = 80;
  GEO_EPS_METERS = 350.0;
  GEO_MIN_POINTS = 8;
  GEO_BASE_LAT = 30.6600;
  GEO_BASE_LON = 104.0600;

type
  TGeoPoint = record
    Lat: Double;
    Lon: Double;
    X: Double;
    Y: Double;
    TrueCluster: Integer;
    ClusterID: Integer;
  end;

  TGeoPointArray = array of TGeoPoint;

  TGeoClusterInfo = record
    ID: Integer;
    Count: Integer;
    CenterX: Double;
    CenterY: Double;
    CenterLat: Double;
    CenterLon: Double;
    TrueCounts: array[0..GEO_HOTSPOTS] of Integer;
  end;

  TGeoClusterInfoArray = array of TGeoClusterInfo;

  TGeoHotspotResult = record
    OK: Boolean;
    ClusterCount: Integer;
    NoiseCount: Integer;
    HotspotRecall: Integer;
    Purity: Double;
    NoisePrecision: Double;
    Silhouette: Double;
    ClusterMs: Int64;
    Points: TGeoPointArray;
    Clusters: TGeoClusterInfoArray;
    TrueCenterX: array[0..GEO_HOTSPOTS - 1] of Double;
    TrueCenterY: array[0..GEO_HOTSPOTS - 1] of Double;
    Summary: string;
  end;

function GenerateGeoPoints(const Seed: Integer): TGeoPointArray;
function RunGeoHotspot(const Points: TGeoPointArray;
  out Result_: TGeoHotspotResult): Boolean;
function BuildGeoChart(const Result_: TGeoHotspotResult;
  const Width, Height: Integer): TLearnCanvas;
{ Generates the sample set, clusters it and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function ProjectToLatLon(const XKm, YKm: Double; out Lat, Lon: Double): Boolean;
begin
  Lat := GEO_BASE_LAT + YKm / 110.574;
  Lon := GEO_BASE_LON + XKm / (111.320 * Cos(GEO_BASE_LAT * Pi / 180.0));
  Result := True;
end;

procedure FillTrueCenters(var Xs, Ys: array of Double);
begin
  { Four planted activity centres, in local east/north kilometres.  They are
    far enough apart that a 350 m DBSCAN radius cannot merge them. }
  Xs[0] := -5.0;
  Ys[0] := -4.0;
  Xs[1] := 6.0;
  Ys[1] := 2.0;
  Xs[2] := -2.0;
  Ys[2] := 7.0;
  Xs[3] := 7.0;
  Ys[3] := -6.0;
end;

function GenerateGeoPoints(const Seed: Integer): TGeoPointArray;
var
  I, C, Index: Integer;
  CenterX, CenterY, XKm, YKm, Sigma, Lat, Lon: Double;
  Xs, Ys: array[0..GEO_HOTSPOTS - 1] of Double;
begin
  TMT19937.SetSeed(Seed);
  FillTrueCenters(Xs, Ys);
  SetLength(Result, GEO_POINTS);
  Index := 0;

  for C := 0 to GEO_HOTSPOTS - 1 do
    begin
      { A 250 m standard deviation makes each hotspot a dense blob at the
        350 m / 8-point DBSCAN setting. }
      Sigma := 0.25 + 0.03 * C;
      for I := 0 to GEO_POINTS_PER_HOTSPOT - 1 do
        begin
          CenterX := Xs[C] + Sigma * GaussNoise;
          CenterY := Ys[C] + Sigma * GaussNoise;
          ProjectToLatLon(CenterX, CenterY, Lat, Lon);
          Result[Index].X := CenterX;
          Result[Index].Y := CenterY;
          Result[Index].Lat := Lat;
          Result[Index].Lon := Lon;
          Result[Index].TrueCluster := C;
          Result[Index].ClusterID := 0;
          Inc(Index);
        end;
    end;

  for I := 0 to GEO_NOISE_POINTS - 1 do
    begin
      { Sparse background points over a 24 x 24 km frame.  At eps=350 m their
        expected neighbour count is far below minPts, so DBSCAN should reject
        them instead of turning them into clubs. }
      XKm := -9.0 + 18.0 * TMT19937.Random;
      YKm := -9.0 + 18.0 * TMT19937.Random;
      ProjectToLatLon(XKm, YKm, Lat, Lon);
      Result[Index].X := XKm;
      Result[Index].Y := YKm;
      Result[Index].Lat := Lat;
      Result[Index].Lon := Lon;
      Result[Index].TrueCluster := -1;
      Result[Index].ClusterID := 0;
      Inc(Index);
    end;
end;

function FindClusterInfo(const Clusters: TGeoClusterInfoArray;
  const ID: Integer): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(Clusters) do
      if Clusters[I].ID = ID then
        begin
          Result := I;
          Exit;
        end;
end;

function RunGeoHotspot(const Points: TGeoPointArray;
  out Result_: TGeoHotspotResult): Boolean;
var
  Data: TLMatrix;
  Clustered: TDBSCAN_MultiPoint_Array;
  I, J, K, ID, InfoIndex, MajorityIndex, MajorityCount: Integer;
  Watch: TStopwatch;
begin
  Result := False;
  Result_ := Default(TGeoHotspotResult);
  if Length(Points) < 20 then
      Exit;
  FillTrueCenters(Result_.TrueCenterX, Result_.TrueCenterY);

  SetLength(Data, Length(Points), 2);
  for I := 0 to High(Points) do
    begin
      { DBSCAN operates in local metric coordinates, not in degrees: one degree
        of longitude is about 96 km at this latitude, so treating degrees as
        Euclidean distance would stretch clusters east-west. }
      Data[I][0] := Points[I].X * 1000.0;
      Data[I][1] := Points[I].Y * 1000.0;
    end;

  Watch := TStopwatch.StartNew;
  Clustered := DBSCAN(Data, GEO_EPS_METERS, GEO_MIN_POINTS);
  Watch.Stop;
  Result_.ClusterMs := Watch.ElapsedMilliseconds;

  SetLength(Result_.Points, Length(Points));
  for I := 0 to High(Points) do
    begin
      Result_.Points[I] := Points[I];
      Result_.Points[I].ClusterID := Clustered[I].ClusterID;
    end;

  SetLength(Result_.Clusters, 0);
  Result_.NoiseCount := 0;
  for I := 0 to High(Result_.Points) do
    begin
      ID := Result_.Points[I].ClusterID;
      if ID < 0 then
        begin
          Inc(Result_.NoiseCount);
          Continue;
        end;
      InfoIndex := FindClusterInfo(Result_.Clusters, ID);
      if InfoIndex < 0 then
        begin
          SetLength(Result_.Clusters, Length(Result_.Clusters) + 1);
          InfoIndex := High(Result_.Clusters);
          Result_.Clusters[InfoIndex] := Default(TGeoClusterInfo);
          Result_.Clusters[InfoIndex].ID := ID;
        end;
      Inc(Result_.Clusters[InfoIndex].Count);
      Result_.Clusters[InfoIndex].CenterX :=
        Result_.Clusters[InfoIndex].CenterX + Result_.Points[I].X;
      Result_.Clusters[InfoIndex].CenterY :=
        Result_.Clusters[InfoIndex].CenterY + Result_.Points[I].Y;
    end;
  Result_.ClusterCount := Length(Result_.Clusters);

  for I := 0 to High(Result_.Clusters) do
    begin
      if Result_.Clusters[I].Count > 0 then
        begin
          Result_.Clusters[I].CenterX :=
            Result_.Clusters[I].CenterX / Result_.Clusters[I].Count;
          Result_.Clusters[I].CenterY :=
            Result_.Clusters[I].CenterY / Result_.Clusters[I].Count;
        end;
      ProjectToLatLon(Result_.Clusters[I].CenterX,
        Result_.Clusters[I].CenterY, Result_.Clusters[I].CenterLat,
        Result_.Clusters[I].CenterLon);
    end;

  { Score against the planted labels.  Cluster purity counts the majority true
    label in each detected cluster; a cluster dominated by true noise is a
    failure, not a bonus. }
  Result_.Purity := 0.0;
  Result_.HotspotRecall := 0;
  for I := 0 to High(Result_.Points) do
    begin
      ID := Result_.Points[I].ClusterID;
      if ID < 0 then
        begin
          if Result_.Points[I].TrueCluster < 0 then
              Result_.Purity := Result_.Purity + 1.0;
          Continue;
        end;
      InfoIndex := FindClusterInfo(Result_.Clusters, ID);
      if InfoIndex >= 0 then
        begin
          J := Result_.Points[I].TrueCluster + 1;
          Inc(Result_.Clusters[InfoIndex].TrueCounts[J]);
        end;
    end;

  for I := 0 to High(Result_.Clusters) do
    begin
      MajorityIndex := 0;
      MajorityCount := -1;
      for J := 0 to GEO_HOTSPOTS do
          if Result_.Clusters[I].TrueCounts[J] > MajorityCount then
            begin
              MajorityCount := Result_.Clusters[I].TrueCounts[J];
              MajorityIndex := J;
            end;
      Result_.Purity := Result_.Purity + MajorityCount;
      { Index 0 is true noise; only indices 1..GEO_HOTSPOTS count as a planted
        hotspot that was recovered. }
      if MajorityIndex > 0 then
          Inc(Result_.HotspotRecall);
    end;
  Result_.Purity := Result_.Purity / Length(Result_.Points);

  if Result_.NoiseCount > 0 then
    begin
      K := 0;
      for I := 0 to High(Result_.Points) do
          if (Result_.Points[I].ClusterID < 0) and
            (Result_.Points[I].TrueCluster < 0) then
              Inc(K);
      Result_.NoisePrecision := K / Result_.NoiseCount;
    end
  else
      Result_.NoisePrecision := 1.0;

  Result_.Silhouette := CalculateSilhouetteScore(Clustered);
  Result_.OK := True;
  Result_.Summary := Format(
    'points=%d  clusters=%d  noise=%d  eps=%.0f m  minPts=%d' + sLineBreak +
    'purity=%.4f  hotspot recall=%d/%d  noise precision=%.4f  silhouette=%.4f',
    [Length(Points), Result_.ClusterCount, Result_.NoiseCount, GEO_EPS_METERS,
     GEO_MIN_POINTS, Result_.Purity, Result_.HotspotRecall, GEO_HOTSPOTS,
     Result_.NoisePrecision, Result_.Silhouette]);
  Result := True;
end;

function ClusterColor(const ID: Integer): TRasterColor;
begin
  case ID mod 6 of
    0: Result := RasterColor(255, 99, 72, 255);
    1: Result := RasterColor(64, 196, 255, 255);
    2: Result := RasterColor(255, 205, 86, 255);
    3: Result := RasterColor(99, 224, 143, 255);
    4: Result := RasterColor(196, 132, 255, 255);
  else
    Result := RasterColor(255, 148, 210, 255);
  end;
end;

function BuildGeoChart(const Result_: TGeoHotspotResult;
  const Width, Height: Integer): TLearnCanvas;
const
  MapX = 80;
  MapY = 124;
  MapW = 400;
  MapH = 400;
  MapMin = -12.0;
  MapMax = 12.0;
  RightX = 620;
  RightY = 88;
  RightW = 300;
  RightH = 470;
var
  I, C: Integer;
  X, Y: Double;
  SummaryLine: string;
  Info: TGeoClusterInfo;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));

  Result.DrawText('Geo hotspot discovery with DBSCAN', 20, 14, 20,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(
    'Projected local metric coordinates -> DBSCAN.  Planted labels are used only for scoring.',
    20, 44, 12, RasterColor(130, 145, 170, 255));
  SummaryLine := Result_.Summary;
  if Pos(sLineBreak, SummaryLine) > 0 then
      SummaryLine := Copy(SummaryLine, 1, Pos(sLineBreak, SummaryLine) - 1);
  Result.DrawText(SummaryLine, 20, 66, 12, RasterColor(180, 190, 210, 255));

  Result.FillRect(20, 88, 600, 558, RasterColor(20, 26, 38, 255));
  Result.FillRect(MapX, MapY, MapX + MapW, MapY + MapH,
    RasterColor(25, 32, 45, 255));

  { Grid every four kilometres; the axes are local east/north kilometres. }
  for I := 0 to 6 do
    begin
      X := MapX + MapW * I / 6;
      Y := MapY + MapH * I / 6;
      Result.LineF(X, MapY, X, MapY + MapH, RasterColor(48, 58, 76, 255), False);
      Result.LineF(MapX, Y, MapX + MapW, Y, RasterColor(48, 58, 76, 255), False);
    end;
  Result.LineF(MapX, MapY + MapH, MapX + MapW, MapY + MapH,
    RasterColor(160, 170, 190, 255), False);
  Result.LineF(MapX, MapY, MapX, MapY + MapH,
    RasterColor(160, 170, 190, 255), False);

  for I := 0 to High(Result_.Points) do
    begin
      X := MapX + (Result_.Points[I].X - MapMin) / (MapMax - MapMin) * MapW;
      Y := MapY + MapH - (Result_.Points[I].Y - MapMin) /
        (MapMax - MapMin) * MapH;
      if Result_.Points[I].ClusterID < 0 then
        begin
          { Noise is a small cross, visually distinct from cluster dots. }
          Result.LineF(X - 2, Y - 2, X + 2, Y + 2,
            RasterColor(120, 130, 145, 255), False);
          Result.LineF(X - 2, Y + 2, X + 2, Y - 2,
            RasterColor(120, 130, 145, 255), False);
        end
      else
          Result.FillCircle(Make2DPoint(X, Y), 2.8,
            ClusterColor(Result_.Points[I].ClusterID));
    end;

  { Hollow white rings mark the planted centres; filled dots are the detected
    clusters.  The two sets are independent, so a merged cluster is visible. }
  for C := 0 to GEO_HOTSPOTS - 1 do
    begin
      X := MapX + (Result_.TrueCenterX[C] - MapMin) / (MapMax - MapMin) * MapW;
      Y := MapY + MapH - (Result_.TrueCenterY[C] - MapMin) /
        (MapMax - MapMin) * MapH;
      Result.DrawCircle(Make2DPoint(X, Y), 8.0,
        RasterColor(235, 240, 250, 255));
    end;

  for I := 0 to High(Result_.Clusters) do
    begin
      Info := Result_.Clusters[I];
      X := MapX + (Info.CenterX - MapMin) / (MapMax - MapMin) * MapW;
      Y := MapY + MapH - (Info.CenterY - MapMin) / (MapMax - MapMin) * MapH;
      Result.FillCircle(Make2DPoint(X, Y), 7.0,
        RasterColor(235, 240, 250, 255));
      Result.FillCircle(Make2DPoint(X, Y), 5.0, ClusterColor(Info.ID));
      Result.DrawText(Format('C%d', [Info.ID]), X + 9, Y - 7, 11,
        RasterColor(235, 240, 250, 255));
    end;

  Result.DrawText('local map (east / north km)', MapX, 104, 13,
    RasterColor(210, 220, 235, 255));
  Result.DrawText('-12', MapX - 8, MapY + MapH + 8, 9,
    RasterColor(130, 145, 170, 255));
  Result.DrawText('+12', MapX + MapW - 14, MapY + MapH + 8, 9,
    RasterColor(130, 145, 170, 255));
  Result.DrawText('north', MapX - 54, MapY + MapH div 2, 10,
    RasterColor(130, 145, 170, 255));
  Result.DrawText('east', MapX + MapW div 2 - 14, MapY + MapH + 24, 10,
    RasterColor(130, 145, 170, 255));

  Result.FillRect(RightX, RightY, RightX + RightW, RightY + RightH,
    RasterColor(20, 26, 38, 255));
  Result.DrawText('Cluster quality', RightX + 16, 108, 16,
    RasterColor(210, 220, 235, 255));
  Result.DrawText(Format('clusters = %d', [Result_.ClusterCount]), RightX + 16,
    140, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('noise = %d', [Result_.NoiseCount]), RightX + 16,
    162, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('purity = %.4f', [Result_.Purity]), RightX + 16,
    184, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('hotspot recall = %d/%d',
    [Result_.HotspotRecall, GEO_HOTSPOTS]), RightX + 16, 206, 13,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('noise precision = %.4f', [Result_.NoisePrecision]),
    RightX + 16, 228, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('silhouette = %.4f', [Result_.Silhouette]),
    RightX + 16, 250, 13, RasterColor(180, 190, 210, 255));

  Result.DrawText('Detected clusters', RightX + 16, 286, 13,
    RasterColor(180, 190, 210, 255));
  for I := 0 to High(Result_.Clusters) do
    begin
      Info := Result_.Clusters[I];
      Result.FillRect(RightX + 16, 312 + I * 38, RightX + 26,
        322 + I * 38, ClusterColor(Info.ID));
      Result.DrawText(Format('C%d  n=%d', [Info.ID, Info.Count]),
        RightX + 34, 310 + I * 38, 12, RasterColor(235, 240, 250, 255));
      Result.DrawText(Format('%.4f, %.4f', [Info.CenterLat, Info.CenterLon]),
        RightX + 34, 327 + I * 38, 10, RasterColor(150, 165, 190, 255));
    end;

  Result.DrawText(
    'DBSCAN: eps = 350 m, minPts = 8.  Coordinates are projected from WGS84 to local metres.',
    20, 584, 13, RasterColor(160, 175, 200, 255));
  Result.DrawText(
    'Planted hotspots: 4 x 120 points, sigma 250-340 m.  Background: 80 sparse points.',
    20, 608, 12, RasterColor(130, 145, 170, 255));
  Result.DrawText(
    'Hollow white ring = planted centre; grey cross = rejected noise; filled dot = detected cluster point.',
    20, 630, 12, RasterColor(130, 145, 170, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Points: TGeoPointArray;
  R: TGeoHotspotResult;
begin
  Result := nil;
  Points := GenerateGeoPoints(20261124);
  if not RunGeoHotspot(Points, R) then
      Exit;
  Result := BuildGeoChart(R, Width, Height);
end;

function RunSelfTest: string;
var
  Points: TGeoPointArray;
  R: TGeoHotspotResult;
  Lines: TStringList;
  OK: Boolean;
  Pass: Boolean;
  I: Integer;
begin
  Points := GenerateGeoPoints(20261124);
  OK := RunGeoHotspot(Points, R);
  Pass := OK and (R.ClusterCount >= 3) and (R.ClusterCount <= 6) and
    (R.HotspotRecall >= 4) and (R.Purity >= 0.90) and
    (R.NoiseCount >= 60) and (R.NoiseCount <= 100);

  Lines := TStringList.Create;
  try
    Lines.Add('GEO_HOTSPOT_DBSCAN_SELFTEST');
    Lines.Add(Format('points=%d', [Length(Points)]));
    Lines.Add(Format('hotspots=%d', [GEO_HOTSPOTS]));
    Lines.Add(Format('noise_points=%d', [GEO_NOISE_POINTS]));
    Lines.Add(Format('eps_meters=%.1f', [GEO_EPS_METERS]));
    Lines.Add(Format('min_points=%d', [GEO_MIN_POINTS]));
    Lines.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        Lines.Add(Format('clusters=%d', [R.ClusterCount]));
        Lines.Add(Format('noise=%d', [R.NoiseCount]));
        Lines.Add(Format('purity=%.4f', [R.Purity]));
        Lines.Add(Format('hotspot_recall=%d', [R.HotspotRecall]));
        Lines.Add(Format('noise_precision=%.4f', [R.NoisePrecision]));
        Lines.Add(Format('silhouette=%.4f', [R.Silhouette]));
        Lines.Add(Format('cluster_ms=%d', [R.ClusterMs]));
        for I := 0 to High(R.Clusters) do
          begin
            Lines.Add(Format('cluster%d_id=%d', [I, R.Clusters[I].ID]));
            Lines.Add(Format('cluster%d_count=%d', [I, R.Clusters[I].Count]));
            Lines.Add(Format('cluster%d_lat=%.4f', [I, R.Clusters[I].CenterLat]));
            Lines.Add(Format('cluster%d_lon=%.4f', [I, R.Clusters[I].CenterLon]));
          end;
      end;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

