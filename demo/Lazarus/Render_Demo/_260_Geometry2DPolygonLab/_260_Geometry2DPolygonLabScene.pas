unit _260_Geometry2DPolygonLabScene;

{
  Render_Demo 260 - Polygon and Packing Lab: the scene.

  Ported from S:\Render_Demo\_260_Geometry2DPolygonLab (TDemoGeometry2DPolygonLab).

  Three panels, three Z.Geometry2D entry points, all of them doing real work:

    TV2L.ConvexHull          - the list is replaced by its hull vertices
    TTriangleList.BuildTriangle - constrained triangulation of a concave outline
    TRectPacking + Style      - six placement orders over the same sixteen boxes

  Layout: the source used three fixed panels at x = 62 / 540 / 1038 on the 1600
  page.  The port derives the column width from the live content rect, so the
  windowed build keeps the same three-up reading.

  Live parameters: POINTS (cloud size), PACK STYLE (TRectPacking_Style index).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.Geometry.Low, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Lab;

type
  TDemoPolygonLab = class(TDemoScene)
  private
    FDrawMs: Double;
    FHullCount, FTriCount, FPacked, FPoints: Integer;
    FStyleIndex: Integer;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPolygonLabScene: TDemoScene;

implementation

const
  PACK_ITEMS = 16;

constructor TDemoPolygonLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'geom2d_polygon_lab';
  Meta.Title := 'Polygon and Packing Lab';
  Meta.Subtitle := 'convex hull, constrained Delaunay, rectangle packing';
  Meta.Description := 'TV2L.ConvexHull, TTriangleList.BuildTriangle, TRectPacking.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'POINTS', 8.0, 36.0, 24.0, ' pts');
  SetLiveParamSpec(1, 'PACK STYLE', 0.0, 5.0, 5.0, '');
end;

{ Divisor helper: three panels across the content rect with 16 px gutters. }
function ColumnRect(const Ctx: TDemoContext; Index: Integer): TDERect;
var
  W, CW, X: Single;
begin
  W := Ctx.Width - 62;
  CW := (W - 62 - 32) / 3;
  X := 62 + Index * (CW + 16);
  Result := RectV2(X, 222, X + CW, Ctx.Height - 92);
end;

procedure DrawHullPanel(D: TDrawEngine; const Ctx: TDemoContext; const R: TDERect;
  out HullCount, Points: Integer);
var
  Arena: TDERect;
  O: TDEVec;
  Cloud: array of TVec2;
  PL: TV2L;
  Buff: TArrayVec2;
  N, I: Integer;
  Rad, Ang, S, Tw: Single;
  P: TDEVec;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);
  S := Min(Arena[1, 0] - Arena[0, 0], Arena[1, 1] - Arena[0, 1]) * 0.36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 420, 'CONVEX HULL', 16, InkColor);
  Tw := R[1, 0] - R[0, 0] - 36;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'ConvexHull keeps the outermost points', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  N := Round(Ctx.LiveParam[0]);
  if N < 8 then
      N := 8;
  if N > 36 then
      N := 36;
  Points := N;

  SetLength(Cloud, N);
  for I := 0 to N - 1 do
    begin
      { sqrt of the hash keeps the disc density uniform instead of crowding the
        centre, the same sampling the source uses. }
      Rad := Sqrt(LabHash(I, 1.0)) * 1.35;
      Ang := LabHash(I, 2.0) * 2 * PI;
      Cloud[I] := Vec2(Cos(Ang) * Rad, Sin(Ang) * Rad);
      P := LabToScreen(Cloud[I], O, S);
      D.FillEllipse(P, 2.6, C(0.55, 0.62, 0.72, 0.85));
    end;

  PL := TV2L.Create;
  try
    for I := 0 to N - 1 do
        PL.Add(Cloud[I]);
    { In-place overload: afterwards the list holds the hull, not the input. }
    PL.ConvexHull;
    HullCount := PL.Count;

    SetLength(Buff, PL.Count);
    for I := 0 to PL.Count - 1 do
        Buff[I] := LabToScreen(PL[I]^, O, S);
    if Length(Buff) > 2 then
      begin
        D.FillPolygon(Buff, C(1.0, 0.72, 0.25, 0.10));
        D.DrawArrayLine(Buff, True, AmberColor, 2);
        for I := 0 to High(Buff) do
            D.FillEllipse(Buff[I], 4, AmberColor);
      end;

    TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 430,
      Format('points = %d    hull = %d', [N, PL.Count]),
      12, InkColor);
  finally
    PL.Free;
  end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    'interior points are drawn but ignored', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'amber = hull   grey = interior', 11, MutedColor);
end;

procedure DrawDelaunayPanel(D: TDrawEngine; const Ctx: TDemoContext;
  const R: TDERect; out TriCount, VertCount: Integer);
var
  Arena: TDERect;
  O: TDEVec;
  PL: TV2L;
  TL: TTriangleList;
  Tris: array of TTriangle;
  Buff, Outer: TArrayVec2;
  I, J: Integer;
  S, Tw: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);
  S := Min(Arena[1, 0] - Arena[0, 0], Arena[1, 1] - Arena[0, 1]) * 0.38;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 420, 'CONSTRAINED DELAUNAY', 16, InkColor);
  Tw := R[1, 0] - R[0, 0] - 36;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'BuildTriangle respects the outline', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { A right pointing arrow: the two notches on the tail side make it strongly
    concave, so the triangulation has to respect the outline rather than fill the
    convex hull.  Five triangles come out, which stays legible. }
  PL := TV2L.Create;
  TL := TTriangleList.Create;
  try
    PL.Add(Vec2(-1.10, -0.30));
    PL.Add(Vec2(-0.30, -0.30));
    PL.Add(Vec2(-0.30, -0.80));
    PL.Add(Vec2(1.10, 0.00));
    PL.Add(Vec2(-0.30, 0.80));
    PL.Add(Vec2(-0.30, 0.30));
    PL.Add(Vec2(-1.10, 0.30));
    VertCount := PL.Count;

    { Outline first, so the translucent fills below cannot hide it. }
    SetLength(Outer, PL.Count);
    for I := 0 to PL.Count - 1 do
        Outer[I] := LabToScreen(PL[I]^, O, S);
    D.DrawArrayLine(Outer, True, C(0.62, 0.45, 1.0, 0.95), 2);

    TL.BuildTriangle(PL);
    TriCount := TL.Count;

    SetLength(Tris, TL.Count);
    for I := 0 to TL.Count - 1 do
        Tris[I] := TL[I]^;

    for I := 0 to High(Tris) do
      begin
        SetLength(Buff, 3);
        for J := 0 to 2 do
            Buff[J] := LabToScreen(Tris[I, J], O, S);
        if Odd(I) then
            D.FillPolygon(Buff, C(0.20, 0.62, 0.80, 0.16))
        else
            D.FillPolygon(Buff, C(0.20, 0.80, 0.62, 0.16));
        D.DrawArrayLine(Buff, True, C(0.55, 0.85, 0.95, 0.40), 1);
      end;

    TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 430,
      Format('vertices = %d    triangles = %d', [PL.Count, TL.Count]),
      12, InkColor);
  finally
    TL.Free;
    PL.Free;
  end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    'one TTriangle per element', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'the notches stay unfilled', 11, MutedColor);
end;

procedure DrawPackingPanel(D: TDrawEngine; const Ctx: TDemoContext;
  const R: TDERect; out ItemCount, StyleIndex: Integer);
var
  Arena: TDERect;
  O: TDEVec;
  Pack: TRectPacking;
  Items: array of TRectV2;
  Style: TRectPacking_Style;
  I, Idx: Integer;
  W, H, MinX, MinY, MaxX, MaxY, S, Pad, Tw: Single;
  Box: TDERect;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  Pad := 18;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 460, 'RECT PACKING', 16, InkColor);
  Tw := R[1, 0] - R[0, 0] - 36;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'Add(w,h), then Style + Build()', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  Idx := Round(Ctx.LiveParam[1]);
  if Idx < 0 then
      Idx := 0;
  if Idx > 5 then
      Idx := 5;
  StyleIndex := Idx;
  Style := TRectPacking_Style(Idx);

  SetLength(Items, 0);
  Pack := TRectPacking.Create;
  try
    Pack.Margins := 3;
    Pack.Style := Style;
    Pack.MaxWidth := 320;
    Pack.MaxHeight := 320;
    for I := 0 to PACK_ITEMS - 1 do
      begin
        { Fixed sizes: only the placement order changes between strategies, so
          the panels are comparable. }
        W := 16 + LabHash(I, 3.0) * 44;
        H := 16 + LabHash(I, 4.0) * 44;
        Pack.Add(nil, nil, W, H);
      end;
    Pack.Build;

    SetLength(Items, Pack.Count);
    MinX := 1E9;
    MinY := 1E9;
    MaxX := -1E9;
    MaxY := -1E9;
    for I := 0 to Pack.Count - 1 do
      begin
        Items[I] := Pack[I]^.Rect;
        MinX := Min(MinX, Items[I][0, 0]);
        MinY := Min(MinY, Items[I][0, 1]);
        MaxX := Max(MaxX, Items[I][1, 0]);
        MaxY := Max(MaxY, Items[I][1, 1]);
      end;
  finally
    Pack.Free;
  end;

  ItemCount := Length(Items);
  if Length(Items) = 0 then
      Exit;

  { Fit the packed bounding box into the arena, keeping the aspect ratio so the
    arrangement stays readable for every strategy. }
  S := Min((Arena[1, 0] - Arena[0, 0] - Pad * 2) / Max(1, MaxX - MinX),
    (Arena[1, 1] - Arena[0, 1] - Pad * 2) / Max(1, MaxY - MinY));
  O := Vec2(Arena[0, 0] + Pad - MinX * S, Arena[0, 1] + Pad - MinY * S);

  for I := 0 to High(Items) do
    begin
      Box := LabRect(Items[I], O, S, False);
      D.FillBox(Box, C(0.30, 0.55 + 0.35 * LabHash(I, 5.0), 0.85, 0.22));
      D.DrawBox(Box, C(0.45, 0.75, 1.0, 0.85), 1);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('%s  /  %d boxes', [LabStyleName(Style), Length(Items)]),
    12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('extent %.0f x %.0f model units',
    [MaxX - MinX, MaxY - MinY]), 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'sizes are fixed, order is not', 11, MutedColor);
end;

procedure TDemoPolygonLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
  HullN, TriN, VertN: Integer;
begin
  Watch := PerfMs;
  D.ResetCamera;

  DrawHeader(D, Ctx, 'GEOMETRY2D  /  02', 'Polygon and Packing Lab',
    'TV2L.ConvexHull / TTriangleList.BuildTriangle / TRectPacking');

  DrawHullPanel(D, Ctx, ColumnRect(Ctx, 0), HullN, FPoints);
  DrawDelaunayPanel(D, Ctx, ColumnRect(Ctx, 1), TriN, VertN);
  DrawPackingPanel(D, Ctx, ColumnRect(Ctx, 2), FPacked, FStyleIndex);

  FHullCount := HullN;
  FTriCount := TriN;

  DrawFooter(D, Ctx, 'LIVE: point count / packing strategy');
  FDrawMs := PerfMs - Watch;
end;

procedure TDemoPolygonLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format
    ('polygonlab: points=%d hull=%d tris=%d packed=%d style=%s queue_ms=%.2f',
    [FPoints, FHullCount, FTriCount, FPacked, LabStyleName(TRectPacking_Style(FStyleIndex)),
     FDrawMs]));
end;

function NewPolygonLabScene: TDemoScene;
begin
  Result := TDemoPolygonLab.Create;
end;

end.
