unit _268_SpatialClusterLabScene;

{
  Render_Demo 268 - Spatial Cluster Lab: the scene.

  Ported from S:\Render_Demo\_268_SpatialClusterLab\_268_SpatialClusterLabFrm.pas
  (TDemoSpatialClusterLab).

  One deterministic cloud - three density blobs plus a noise ring - is clustered
  with Z.Learn.DBSCAN on every frame, because eps and min points are live.  The
  three panels show the split (coloured points, grey noise), the shape of the
  result (a TV2L convex hull per cluster, centroids, then a Delaunay skeleton over
  the centroids) and the quality of the split (the silhouette score swept over
  four eps values, clusters counted at each).

  Port notes:

  1. The world-to-screen scale is derived from the arena, not fixed at 150, so
     the cloud keeps its proportions in the narrower window canvas.
  2. The metric bars are spaced from the arena width; the source assumed 485 px
     columns and 95 px bar pitch.

  Live parameters: EPS, MIN PTS.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.Learn.Type_LIB, Z.Learn.DBSCAN,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoSpatialClusterLab = class(TDemoScene)
  private
    FDrawMs: Double;
    FPoints: Integer;
    FClusters: Integer;
    FNoise: Integer;
    FSilhouette: Double;
    FEps: Double;
    FMinPts: Integer;
    procedure DrawClusterPanel(D: TDrawEngine; const R: TDERect;
      const Points: TDBSCAN_MultiPoint_Array; ClusterCount: Integer);
    procedure DrawStructurePanel(D: TDrawEngine; const R: TDERect;
      const Points: TDBSCAN_MultiPoint_Array; ClusterCount: Integer);
    procedure DrawMetricPanel(D: TDrawEngine; const R: TDERect;
      const Data: TLMatrix; ClusterCount: Integer; Eps: Double);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSpatialClusterScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  POINT_COUNT = 180;

{ Deterministic hash in [0,1): the cloud must not change between frames, so a
  fixed formula replaces the random generator. }
function LabHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 13)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

function LabClusterColor(Id: Integer): TDEColor;
var
  K: Integer;
begin
  K := Id mod 6;
  case K of
    0: Result := C(0.35, 0.78, 0.95, 1.0);
    1: Result := C(0.98, 0.66, 0.28, 1.0);
    2: Result := C(0.55, 0.90, 0.50, 1.0);
    3: Result := C(0.78, 0.55, 0.98, 1.0);
    4: Result := C(0.95, 0.52, 0.62, 1.0);
    else Result := C(0.55, 0.78, 0.95, 1.0);
  end;
end;

constructor TDemoSpatialClusterLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '44_spatial_cluster_lab';
  Meta.Title := 'Spatial Cluster Lab';
  Meta.Subtitle := 'DBSCAN density clustering, per cluster hulls, Delaunay of centroids';
  Meta.Description := 'Z.Learn.DBSCAN with Z.Geometry2D hull and triangulation, scored by silhouette.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'EPS', 0.05, 0.35, 0.13, '');
  SetLiveParamSpec(1, 'MIN PTS', 2.0, 9.0, 4.0, '');
end;

{ Three density blobs plus scattered noise: the noise is what shows whether eps
  is too generous. Points are laid out in world space, then clustered there. }
procedure LabBuildCloud(var Data: TLMatrix);
var
  I, K, Idx: Integer;
  Angle, R, Cr, Sr: Double;
begin
  SetLength(Data, POINT_COUNT);
  for I := 0 to POINT_COUNT - 1 do
    begin
      SetLength(Data[I], 2);
      if I < 135 then
        begin
          K := I div 45;
          Angle := K * 2 * Pi / 3 + 0.4;
          Cr := Cos(Angle) * 0.62;
          Sr := Sin(Angle) * 0.62;
          R := 0.26 * Sqrt(LabHash(I, 7));
          Angle := LabHash(I, 11) * 2 * Pi;
          Data[I][0] := Cr + Cos(Angle) * R;
          Data[I][1] := Sr + Sin(Angle) * R;
        end
      else
        begin
          { A loose ring of noise points, deliberately between the blobs. }
          Idx := I - 135;
          R := 0.35 + 0.55 * LabHash(Idx, 3);
          Angle := LabHash(Idx, 5) * 2 * Pi;
          Data[I][0] := Cos(Angle) * R;
          Data[I][1] := Sin(Angle) * R;
        end;
    end;
end;

procedure TDemoSpatialClusterLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Data: TLMatrix;
  Points: TDBSCAN_MultiPoint_Array;
  R: TDERect;
  ColW, Gap, X: Single;
  I: Integer;
  Watch: Double;
begin
  Watch := PerfMs;
  FEps := Ctx.LiveParam[0];
  FMinPts := Round(Ctx.LiveParam[1]);

  LabBuildCloud(Data);
  Points := DBSCAN(Data, FEps, FMinPts);
  FClusters := 0;
  FNoise := 0;
  for I := 0 to High(Points) do
    begin
      if Points[I].ClusterID > FClusters then
          FClusters := Points[I].ClusterID;
      if Points[I].ClusterID = -1 then
          Inc(FNoise);
    end;
  FPoints := Length(Points);
  FSilhouette := CalculateSilhouetteScore(Points);

  DrawHeader(D, Ctx, 'SPATIAL  /  02', 'Spatial Cluster Lab',
    'DBSCAN  /  ConvexHull per cluster  /  Delaunay of centroids  /  silhouette');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawClusterPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Points, FClusters);
  X := X + ColW + Gap;
  DrawStructurePanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Points, FClusters);
  X := X + ColW + Gap;
  DrawMetricPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Data, FClusters, FEps);

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: eps / min points  /  Z.Learn.DBSCAN + Z.Geometry2D');
end;

{ World to screen: world spans roughly -1..1 in both axes, so the scale is a
  fraction of the smaller arena side - the cloud keeps its aspect in any window. }
procedure PanelOrigin(const Arena: TDERect; out O: TDEVec; out S: Single);
var
  W, H: Single;
begin
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);
  W := Arena[1, 0] - Arena[0, 0];
  H := Arena[1, 1] - Arena[0, 1];
  S := Min(W, H) * 0.36;
end;

procedure TDemoSpatialClusterLab.DrawClusterPanel(D: TDrawEngine; const R: TDERect;
  const Points: TDBSCAN_MultiPoint_Array; ClusterCount: Integer);
var
  Arena: TDERect;
  O: TDEVec;
  S: Single;
  I, Noise: Integer;
  P: TDEVec;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  PanelOrigin(Arena, O, S);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'DENSITY CLUSTERING', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'DBSCAN(Data, eps, minPoints) on raw points', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  Noise := 0;
  for I := 0 to High(Points) do
    begin
      P := Vec2(O[0] + Points[I].Coords[0] * S, O[1] - Points[I].Coords[1] * S);
      if Points[I].ClusterID = -1 then
        begin
          Inc(Noise);
          D.FillEllipse(P, 3.0, C(0.55, 0.58, 0.64, 0.75));
        end
      else
        begin
          D.FillEllipse(P, 4.2, LabClusterColor(Points[I].ClusterID));
          D.DrawEllipse(P, 4.2, C(0.0, 0.0, 0.0, 0.35), 1);
        end;
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    Format('points = %d   clusters = %d   noise = %d',
    [Length(Points), ClusterCount, Noise]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'each colour = one ClusterID, grey = -1', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 42, W,
    'grey ring = noise DBSCAN rejects', 11, MutedColor);
end;

procedure TDemoSpatialClusterLab.DrawStructurePanel(D: TDrawEngine; const R: TDERect;
  const Points: TDBSCAN_MultiPoint_Array; ClusterCount: Integer);
var
  Arena: TDERect;
  O: TDEVec;
  S: Single;
  PL, Centroids: TV2L;
  TL: TTriangleList;
  Buff: TArrayVec2;
  I, J, Cnt, Id: Integer;
  SumX, SumY: Double;
  P: TDEVec;
  Tri: TTriangle;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  PanelOrigin(Arena, O, S);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'SHAPE OF EACH CLUSTER', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'Hull per cluster, centroid triangulation', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { Hulls first, so the centroid graph sits on top of them. }
  for Id := 1 to ClusterCount do
    begin
      PL := TV2L.Create;
      try
        for I := 0 to High(Points) do
          if Points[I].ClusterID = Id then
              PL.Add(Vec2(Points[I].Coords[0], Points[I].Coords[1]));
        if PL.Count >= 3 then
          begin
            PL.ConvexHull;
            SetLength(Buff, PL.Count);
            for I := 0 to PL.Count - 1 do
                Buff[I] := Vec2(O[0] + PL[I]^[0] * S, O[1] - PL[I]^[1] * S);
            D.FillPolygon(Buff, C(LabClusterColor(Id)[0], LabClusterColor(Id)[1],
              LabClusterColor(Id)[2], 0.12));
            D.DrawArrayLine(Buff, True, LabClusterColor(Id), 2);
          end;
      finally
        DisposeObject(PL);
      end;
    end;

  { Centroid per cluster, then one triangulation over all of them: the graph is
    the spatial skeleton of the cluster layout. }
  Centroids := TV2L.Create;
  TL := TTriangleList.Create;
  try
    for Id := 1 to ClusterCount do
      begin
        SumX := 0;
        SumY := 0;
        Cnt := 0;
        for I := 0 to High(Points) do
          if Points[I].ClusterID = Id then
            begin
              SumX := SumX + Points[I].Coords[0];
              SumY := SumY + Points[I].Coords[1];
              Inc(Cnt);
            end;
        if Cnt > 0 then
          begin
            P := Vec2(O[0] + (SumX / Cnt) * S, O[1] - (SumY / Cnt) * S);
            D.FillEllipse(P, 6, LabClusterColor(Id));
            Centroids.Add(Vec2(SumX / Cnt, SumY / Cnt));
          end;
      end;

    if Centroids.Count >= 3 then
      begin
        TL.BuildTriangle(Centroids);
        for I := 0 to TL.Count - 1 do
          begin
            Tri := TL[I]^;
            for J := 0 to 2 do
                D.DrawLine(
                  Vec2(O[0] + Tri[J, 0] * S, O[1] - Tri[J, 1] * S),
                  Vec2(O[0] + Tri[(J + 1) mod 3, 0] * S,
                  O[1] - Tri[(J + 1) mod 3, 1] * S),
                  C(0.55, 0.85, 0.95, 0.55), 1);
          end;
      end;
  finally
    DisposeObject(TL);
    DisposeObject(Centroids);
  end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    'outline = hull, dot = centroid, line = graph', 11, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'skeleton follows clusters, not the ring', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 42, W,
    'low eps splits, high eps merges', 11, MutedColor);
end;

procedure TDemoSpatialClusterLab.DrawMetricPanel(D: TDrawEngine; const R: TDERect;
  const Data: TLMatrix; ClusterCount: Integer; Eps: Double);
const
  SWEEP_EPS: array [0 .. 3] of Double = (0.06, 0.09, 0.13, 0.18);
var
  Arena: TDERect;
  I, K, Clusters: Integer;
  PtSet: TDBSCAN_MultiPoint_Array;
  Sil: array [0 .. 3] of Double;
  Cnt: array [0 .. 3] of Integer;
  BaseY, X0, BarW, BarH, BarTop, XStep: Single;
  Col: TDEColor;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'QUALITY OF THE SPLIT', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'silhouette across four eps values', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  { The sweep is the honest question: the current split looks fine, but is eps
    near a cliff edge?  Four reruns of the same DBSCAN answer that. }
  for I := 0 to 3 do
    begin
      PtSet := DBSCAN(Data, SWEEP_EPS[I], FMinPts);
      Clusters := 0;
      for K := 0 to High(PtSet) do
        if PtSet[K].ClusterID > Clusters then
            Clusters := PtSet[K].ClusterID;
      Cnt[I] := Clusters;
      Sil[I] := CalculateSilhouetteScore(PtSet);
    end;

  { Baseline two thirds down the arena; bar pitch from the arena width so four
    bars and their captions fit any column. }
  BaseY := Arena[0, 1] + (Arena[1, 1] - Arena[0, 1]) * 0.60;
  X0 := Arena[0, 0] + 30;
  XStep := (Arena[1, 0] - Arena[0, 0] - 60) / 4;
  BarW := Min(62, XStep * 0.62);
  TextAt(D, Arena[0, 0] + 24, Arena[0, 1] + 10, W - 30,
    'silhouette (0 to 1) against eps', 10, MutedColor);
  D.DrawLine(Vec2(Arena[0, 0] + 24, BaseY), Vec2(Arena[1, 0] - 24, BaseY),
    C(0.22, 0.30, 0.40, 1.0), 1);

  for I := 0 to 3 do
    begin
      BarH := Sil[I] * (Arena[1, 1] - Arena[0, 1]) * 0.46;
      if BarH < 4 then
          BarH := 4;
      BarTop := BaseY - BarH;
      if I = 2 then
          Col := C(0.40, 0.80, 0.60, 0.75)
      else
          Col := C(0.35, 0.62, 0.90, 0.55);
      D.FillBox(RectV2(X0 + I * XStep, BarTop, X0 + I * XStep + BarW, BaseY), Col);
      D.DrawBox(RectV2(X0 + I * XStep, BarTop, X0 + I * XStep + BarW, BaseY),
        C(0.30, 0.42, 0.55, 0.9), 1);
      TextAt(D, X0 + I * XStep + 2, BarTop - 24, XStep, Format('%.2f', [Sil[I]]),
        11, InkColor);
      TextAt(D, X0 + I * XStep, BaseY + 8, XStep, Format('eps %.2f', [SWEEP_EPS[I]]),
        10, MutedColor);
      TextAt(D, X0 + I * XStep, BaseY + 26, XStep, Format('%d cl', [Cnt[I]]),
        10, MutedColor);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 132, W,
    Format('eps = %.3f   min points = %d   clusters = %d', [Eps, FMinPts, ClusterCount]),
    12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 106, W,
    'bars = silhouette, labels = clusters', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 80, W,
    'a shrunken bar means eps splits a blob', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 54, W,
    'silhouette comes from the DBSCAN unit', 11, C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoSpatialClusterLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('spatialcluster: points=%d clusters=%d noise=%d silhouette=%.3f eps=%.3f queue_ms=%.2f',
    [FPoints, FClusters, FNoise, FSilhouette, FEps, FDrawMs]));
end;

function NewSpatialClusterScene: TDemoScene;
begin
  Result := TDemoSpatialClusterLab.Create;
end;

end.
