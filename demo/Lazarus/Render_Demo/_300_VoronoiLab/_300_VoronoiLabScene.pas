unit _300_VoronoiLabScene;

{ Delphi 13 / FMX demo _300_VoronoiLab, ported to Lazarus 4.8 + FPC 3.2.2.

  VORONOI FRACTURE
  ----------------
  Half plane clipping -> cell polygon -> shoelace area -> heat ramp.
  A cell starts as the whole square and loses one half plane per rival site; that
  is the entire construction.  There is no Delaunay triangulation and no neighbour
  graph, which is why the cost is quadratic in the number of cells and why the
  card that reports it is the point of the page.

  PORT NOTE 1 - THE ANGLE THE ORIGINAL FORGOT
  -------------------------------------------
  In the FMX source, DrawCells declares `Ang` among the locals and then uses it in
  `Cos(Ang) / Sin(Ang)` without ever assigning it: in Delphi that is whatever the
  stack held.  A straight port would have given the same picture a different
  rotation every frame for no reason.  The rotation is derived here instead, from
  the parameter the page already offers: SPIN times a fixed per-cell phase, plus a
  slow drift with the clock, so SPIN at zero freezes the plate and SPIN at one
  turns each shard around its own centroid.

  PORT NOTE 2 - THE CLIP IS CACHED, AND THE CACHE IS MEASURED
  -----------------------------------------------------------
  EXPLODE and SPIN are drawing parameters; the geometry does not depend on them.
  Rebuilding 8010 clips on every repaint would spend the frame on work whose answer
  cannot have changed, so the cells are rebuilt only when the cell count changes,
  and both the build and its reuse are reported.  What the page argues is the price
  of the clip, so that price is kept and quoted even on the frames that did not pay
  it again.

  PORT NOTE 3 - AREA SUM AS A CORRECTNESS PROBE
  ---------------------------------------------
  The cells partition the unit square, so their areas must sum to 1.  Every run
  checks that number and fails if it drifts: a clipping bug that loses an edge shows
  up as an area that no longer adds up, long before it is visible on screen.

  Live: CELLS (site count), EXPLODE (shard offset), SPIN (shard rotation).
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { The series registry is filled by unit initialisation: naming the series unit
    is what makes 'line' resolvable, and leaving it out is a run time error. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit;

const
  SITE_MAX = 300;
  SITE_MIN = 20;
  SITE_DEF = 90;

  EXPLODE_MIN = 0.0;
  EXPLODE_MAX = 1.0;
  EXPLODE_DEF = 0.30;
  SPIN_MIN = -1.0;
  SPIN_MAX = 1.0;
  SPIN_DEF = 0.40;

  BINS = 16;

  { How far a shard is pushed from the plate centre and how much it shrinks, at
    EXPLODE = 1.  Both stay small enough that no shard leaves the stage. }
  BLAST = 0.14;
  SHRINK = 0.22;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { One cell: the site that owns it, the polygon the clipping left, its area, and
    the rotation phase it spins with. }
  TVoronoiSite = record
    X, Y: Single;
    Poly: TArrayVec2;
    Area: Single;
    Verts: Integer;
    Phase: Single;
  end;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TVoronoiScene = class(TDemoScene)
  private
    Sites: array [0 .. SITE_MAX - 1] of TVoronoiSite;
    Live: Integer;
    FExplode: Single;
    FSpin: Single;

    { The count the current polygons were built for, -1 before the first build. }
    BuiltFor: Integer;
    Builds: Integer;
    Rebuilds: Integer;
    BuildMs: Double;
    PeakBuildMs: Double;
    AreaSum: Double;
    TotalVerts: Integer;
    FirstVerts: Integer;

    Hist: array [0 .. BINS - 1] of Single;
    AvgArea: Double;
    P95Area: Double;
    MaxArea: Double;

    PageMs: Double;
    CellPaint: Double;
    CellFlush: Double;
    ChartPaint: Double;
    ChartFlush: Double;
    CardTail: Double;
    FrameMs: Double;
    StageW: Single;
    StageH: Single;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    SampleCount: Integer;

    procedure Scatter;
    procedure BuildCells;
    procedure DrawPlate(D: TDrawEngine; const Box: TDERect);
    procedure DrawCells(D: TDrawEngine; const Box: TDERect; const ATime: Double);
    procedure DrawSignal(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewVoronoiScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ Clamp through parameters, never through a cast: in FPC `Single(1)` is a hard
  reinterpretation of the memory at that address, not a conversion, so it reads 0. }
function ClampS(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
end;

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW_: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW_ := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW_, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ The colour ramp of the page: cold small shards at one end, hot large ones at the
  other.  Six stops interpolated in bytes, so the fill of a shard and the histogram
  bin it lands in are literally the same number. }
function Heat(const T: Single): TDEColor;
const
  STOP: array [0 .. 5, 0 .. 2] of Byte = (
    (10, 16, 40), (30, 64, 120), (22, 132, 150),
    (104, 190, 138), (232, 190, 82), (255, 244, 214));
var
  V, F: Single;
  I: Integer;
  R, G, B: Single;
begin
  V := ClampS(T, 0, 1) * 5;
  I := Trunc(V);
  if I > 4 then
      I := 4;
  F := V - I;
  R := STOP[I, 0] + (STOP[I + 1, 0] - STOP[I, 0]) * F;
  G := STOP[I, 1] + (STOP[I + 1, 1] - STOP[I, 1]) * F;
  B := STOP[I, 2] + (STOP[I + 1, 2] - STOP[I, 2]) * F;
  Result := C(R / 255, G / 255, B / 255, 1);
end;

{ --------------------------------- the clip -------------------------------- }

{ Keeps the part of the polygon on the negative side of the half plane
  (p - M) * N <= 0, inserting the crossing points so the result is still a closed
  polygon.  Sutherland-Hodgman, one bisector at a time: this is the whole of the
  Voronoi construction, everything else is bookkeeping. }
function ClipKeep(const Pts: TArrayVec2; const MX, MY, NX, NY: Single): TArrayVec2;
var
  I, N, Cnt: Integer;
  AX, AY, BX, BY, DA, DB, T: Single;
begin
  Result := nil;
  N := Length(Pts);
  if N < 3 then
      Exit;

  SetLength(Result, N * 2 + 2);
  Cnt := 0;
  for I := 0 to N - 1 do
    begin
      AX := Pts[I][0];
      AY := Pts[I][1];
      BX := Pts[(I + 1) mod N][0];
      BY := Pts[(I + 1) mod N][1];
      DA := (AX - MX) * NX + (AY - MY) * NY;
      DB := (BX - MX) * NX + (BY - MY) * NY;

      if DA <= 0 then
        begin
          Result[Cnt] := Vec2(AX, AY);
          Inc(Cnt);
        end;
      if ((DA < 0) and (DB > 0)) or ((DA > 0) and (DB < 0)) then
        begin
          T := DA / (DA - DB);
          Result[Cnt] := Vec2(AX + (BX - AX) * T, AY + (BY - AY) * T);
          Inc(Cnt);
        end;
    end;
  SetLength(Result, Cnt);
end;

{ Shoelace.  Signed, then halved and taken absolute: the clip does not promise a
  winding direction, and a cell's area is a positive quantity either way. }
function PolyArea(const Pts: TArrayVec2): Single;
var
  I, N: Integer;
  S: Single;
begin
  Result := 0;
  N := Length(Pts);
  if N < 3 then
      Exit;
  S := 0;
  for I := 0 to N - 1 do
      S := S + (Pts[I][0] * Pts[(I + 1) mod N][1] -
        Pts[(I + 1) mod N][0] * Pts[I][1]);
  Result := Abs(S) * 0.5;
end;

{ A 2D lattice hash, so the same exe scatters the same sites at the same clock and
  a capture can be compared with a live frame. }
function Hash2(const IX, IY: Integer): Single;
var
  H: Cardinal;
begin
  H := Cardinal(IX) * 374761393 + Cardinal(IY) * 668265263 + 2246822519;
  H := H xor (H shr 13);
  H := H * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $FFFFFF;
end;

{ -------------------------------- the scene -------------------------------- }

constructor TVoronoiScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_300_VoronoiLab';
  Meta.Title := 'VORONOI FRACTURE';
  Meta.Subtitle :=
    'every cell is the square cut by the bisector of every other site';
  Meta.Description :=
    'scattered sites -> per site square clipped by every bisector (Sutherland-Hodgman) -> cell polygon and area -> explosive offset and spin -> heat ramp on area';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'CELLS', SITE_MIN, SITE_MAX, SITE_DEF, '');
  SetLiveParamSpec(1, 'EXPLODE', EXPLODE_MIN, EXPLODE_MAX, EXPLODE_DEF, '');
  SetLiveParamSpec(2, 'SPIN', SPIN_MIN, SPIN_MAX, SPIN_DEF, '');

  for I := 0 to SITE_MAX - 1 do
    begin
      Sites[I].X := 0.5;
      Sites[I].Y := 0.5;
      Sites[I].Poly := nil;
      Sites[I].Area := 0;
      Sites[I].Verts := 0;
      Sites[I].Phase := (Hash2(I, 3) - 0.5) * 2.4;
    end;
  BuiltFor := -1;

  { A chart is a feature, not a precondition: built under a guard so a series that
    failed to register costs this cell and not the page. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'CELL AREA HISTOGRAM';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=false;linewidth=2.2;marker=none').Name := 'cells';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  FExplode := EXPLODE_DEF;
  FSpin := SPIN_DEF;

  { Built once here, not on the first frame: the clip is the subject of the page,
    so its cost is paid before the clock that draws frames starts, and the first
    frame already shows a finished plate. }
  Live := SITE_DEF;
  BuildCells;
end;

destructor TVoronoiScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TVoronoiScene.Scatter;
var
  I: Integer;
begin
  for I := 0 to SITE_MAX - 1 do
    begin
      Sites[I].X := 0.06 + 0.88 * Hash2(I * 13 + 1, 91);
      Sites[I].Y := 0.06 + 0.88 * Hash2(I * 29 + 7, 17);
    end;
end;

{ The construction.  A cell starts as the unit square and loses one half plane per
  rival site; sites are neither sorted nor indexed, so the work is Live^2 clips and
  that is exactly the number the CLIP COST card exists to show. }
procedure TVoronoiScene.BuildCells;
var
  I, J, V: Integer;
  Poly: TArrayVec2;
  MX, MY, DX, DY, L: Single;
  Sum, MaxA, T0: Double;
begin
  if Length(Sites[0].Poly) = 0 then
      Scatter;

  T0 := PerfMs;
  Sum := 0;
  MaxA := 0.000001;
  TotalVerts := 0;

  for I := 0 to Live - 1 do
    begin
      SetLength(Poly, 4);
      Poly[0] := Vec2(0, 0);
      Poly[1] := Vec2(1, 0);
      Poly[2] := Vec2(1, 1);
      Poly[3] := Vec2(0, 1);

      for J := 0 to Live - 1 do
        begin
          if J = I then
              Continue;
          MX := (Sites[I].X + Sites[J].X) * 0.5;
          MY := (Sites[I].Y + Sites[J].Y) * 0.5;
          DX := Sites[J].X - Sites[I].X;
          DY := Sites[J].Y - Sites[I].Y;
          L := Sqrt(DX * DX + DY * DY);
          if L < 0.0001 then
              Continue;
          Poly := ClipKeep(Poly, MX, MY, DX / L, DY / L);
          if Length(Poly) < 3 then
            begin
              Poly := nil;
              Break;
            end;
        end;

      Sites[I].Poly := Poly;
      V := Length(Poly);
      Sites[I].Verts := V;
      Sites[I].Area := PolyArea(Poly);
      TotalVerts := TotalVerts + V;
      Sum := Sum + Sites[I].Area;
      if Sites[I].Area > MaxA then
          MaxA := Sites[I].Area;
    end;

  BuildMs := PerfMs - T0;
  if BuildMs > PeakBuildMs then
      PeakBuildMs := BuildMs;
  Inc(Builds);
  if BuiltFor >= 0 then
      Inc(Rebuilds);
  BuiltFor := Live;

  FirstVerts := Sites[0].Verts;
  AreaSum := Sum;
  MaxArea := MaxA;
  if Live > 0 then
      AvgArea := Sum / Live
  else
      AvgArea := 0;

  for I := 0 to BINS - 1 do
      Hist[I] := 0;
  for I := 0 to Live - 1 do
    begin
      J := Trunc(Sites[I].Area / MaxA * (BINS - 0.01));
      if J < 0 then
          J := 0;
      if J > BINS - 1 then
          J := BINS - 1;
      Hist[J] := Hist[J] + 1;
    end;
end;

{ --------------------------------- drawing -------------------------------- }

{ The plate the shards came from: a dark sheet, a faint weave and the site dots.
  The dots matter - each cell contains exactly one, and that is the shortest way to
  say "this polygon is the set of points closer to this site than to any other". }
procedure TVoronoiScene.DrawPlate(D: TDrawEngine; const Box: TDERect);
var
  I, K: Integer;
  W, H: Single;
  X, Y: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  D.FillBox(Box, C(0.016, 0.024, 0.040, 1));

  K := 0;
  X := Box[0, 0] + 24;
  while X < Box[1, 0] - 12 do
    begin
      D.DrawLine(Vec2(X, Box[0, 1]), Vec2(X, Box[1, 1]),
        C(0.11, 0.16, 0.24, 0.35), 1.0);
      X := X + 48;
      Inc(K);
    end;
  Y := Box[0, 1] + 24;
  while Y < Box[1, 1] - 12 do
    begin
      D.DrawLine(Vec2(Box[0, 0], Y), Vec2(Box[1, 0], Y),
        C(0.11, 0.16, 0.24, 0.35), 1.0);
      Y := Y + 48;
    end;

  for I := 0 to Live - 1 do
    begin
      X := Box[0, 0] + Sites[I].X * W;
      Y := Box[0, 1] + Sites[I].Y * H;
      D.FillBox(RectV2(X - 1, Y - 1, X + 1, Y + 1), C(0.75, 0.86, 0.95, 0.85));
    end;
end;

procedure TVoronoiScene.DrawCells(D: TDrawEngine; const Box: TDERect;
  const ATime: Double);
var
  I, K, N: Integer;
  W, H, CX, CY, DX, DY, CS, SN, PX, PY, Ang, Scl: Single;
  Src, Dst: TArrayVec2;
  Fill, Line: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  for I := 0 to Live - 1 do
    begin
      N := Length(Sites[I].Poly);
      if N < 3 then
          Continue;

      Src := Sites[I].Poly;
      SetLength(Dst, N);

      CX := 0;
      CY := 0;
      for K := 0 to N - 1 do
        begin
          CX := CX + Src[K][0];
          CY := CY + Src[K][1];
        end;
      CX := CX / N;
      CY := CY / N;

      { The shard is pushed away from the centre of the plate and turned about its
        own centroid.  Both are drawing only: the geometry that was measured above
        is untouched, which is why the clip does not have to run again when either
        slider moves. }
      DX := (CX - 0.5) * FExplode * BLAST;
      DY := (CY - 0.5) * FExplode * BLAST;
      Scl := 1 - FExplode * SHRINK;
      Ang := FSpin * (Sites[I].Phase + ATime * 0.12);
      CS := Cos(Ang);
      SN := Sin(Ang);

      for K := 0 to N - 1 do
        begin
          PX := Src[K][0] - CX;
          PY := Src[K][1] - CY;
          Dst[K] := Vec2(
            Box[0, 0] + (0.5 + (CX + PX * CS - PY * SN - 0.5) * Scl + DX) * W,
            Box[0, 1] + (0.5 + (CY + PX * SN + PY * CS - 0.5) * Scl + DY) * H);
        end;

      { Fill translucent and stroke nearly solid: the fill carries the reading, the
        stroke keeps the borders of the shards legible where two hot cells meet.

        The ramp is read through a square root with a small floor.  Cell areas are
        crowded around the mean - in a ninety cell tessellation most shards are
        within a factor of two of each other - so a linear map spends five sixths of
        its range on a handful of large cells and leaves the rest indistinguishable
        from the plate.  The lift is monotone, so the ordering the page claims (big
        cells hot, small cells cold) is untouched. }
      Fill := Heat(0.18 + 0.82 * Sqrt(ClampS(Sites[I].Area / MaxArea, 0, 1)));
      Fill[3] := 0.40;
      D.FillPolygon(Dst, Fill);
      Line := Heat(0.18 + 0.82 * Sqrt(ClampS(Sites[I].Area / MaxArea, 0, 1)));
      Line[3] := 0.95;
      for K := 0 to N - 1 do
          D.DrawLine(Dst[K], Dst[(K + 1) mod N], Line, 1.1);
    end;
end;

{ -------------------------------- the chart -------------------------------- }

procedure TVoronoiScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Sum, S2, Sd: Double;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  { The mean, the spread and the bins come out of one pass over the cells, so the
    shape and the numbers on the caption can never disagree. }
  Sum := 0;
  S2 := 0;
  for I := 0 to Live - 1 do
    begin
      Sum := Sum + Sites[I].Area;
      S2 := S2 + Sites[I].Area * Sites[I].Area;
    end;
  if Live > 1 then
      Sd := Sqrt(Max(0, S2 / Live - (Sum / Live) * (Sum / Live)))
  else
      Sd := 0;
  P95Area := AvgArea + 1.65 * Sd;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if FChart = nil then
    begin
      TextCenter(D, Plot, 'chart unavailable, see the run log', 12, AmberColor);
      Exit;
    end;
  if Live < 2 then
    begin
      TextCenter(D, Plot, 'scattering the sites', 12, MutedColor);
      Exit;
    end;

  for I := 0 to BINS - 1 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[I]);
    end;
  FChart.Data.RowCount := BINS;
  FChartRows := BINS;
  FChart.ClearReferences;

  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  { Two caption lines, each with a shorter fallback: the window renders this cell
    422 px wide and a sentence that fits the 1600 px page would run under the
    sidebar there, which reads as a clipped caption and is exactly what a page
    must not do. }
  Cap := Format('mean %.5f  /  p95 %.5f  /  %d cells in %d bins',
    [AvgArea, P95Area, Live, BINS]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('mean %.5f  /  p95 %.5f', [AvgArea, P95Area]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'big cells run hot, small cells run cold: the fill is this histogram';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'big cells hot, small cells cold';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ -------------------------------- the page -------------------------------- }

procedure TVoronoiScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);
  StageW := Box[1, 0] - Box[0, 0];
  StageH := Box[1, 1] - Box[0, 1];

  DrawHeader(D, Ctx, '300 CELLS', 'VORONOI FRACTURE',
    'a plate of glass modelled by nothing but bisectors between scattered sites');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'CLIPPED CELLS',
    'each polygon starts as the full square and loses one half plane per rival site',
    'one half plane per rival site');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'CELL AREA',
    'the distribution that drives the heat ramp on the shards',
    'the distribution behind the heat');

  if (StageW < 60) or (StageH < 60) then
      Exit;
end;

procedure TVoronoiScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'CELL COUNT';
  Values[0] := Format('%d', [Live]);
  Notes[0] := Format('%d clip pairs  /  quadratic on purpose', [Live * (Live - 1)]);
  Accents[0] := AccentColor;

  Labels[1] := 'MEAN AREA';
  Values[1] := Format('%.5f', [AvgArea]);
  Notes[1] := Format('largest %.5f  /  %d edges on cell 0', [MaxArea, FirstVerts]);
  Accents[1] := GreenColor;

  { The price of the construction, kept on the frames that did not pay it again:
    the geometry is cached against the cell count, and the page says so. }
  Labels[2] := 'CLIP COST';
  Values[2] := Format('%.2f ms', [BuildMs]);
  Notes[2] := Format('%d builds %d rebuilds  /  %.3f ms per cell', [Builds,
    Rebuilds, BuildMs / Max(1, Live)]);
  Accents[2] := AmberColor;

  { The note quotes the page and the shards, not the cards: the card tail is only
    known after this card has been drawn, and a number that is one frame behind is
    worse than a number that is about something else. }
  Labels[3] := 'FRAME';
  Values[3] := Format('%.2f ms', [FrameMs]);
  Notes[3] := Format('%d frames  /  %.1f ms page  /  %.1f ms shards', [SampleCount,
    PageMs, CellPaint + CellFlush]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + K * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K],
            8.5, Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

procedure TVoronoiScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud: string;
  HudW: Single;
  T0: Double;
begin
  Live := Round(ClampS(Ctx.LiveParam[0], SITE_MIN, SITE_MAX));
  FExplode := ClampS(Ctx.LiveParam[1], EXPLODE_MIN, EXPLODE_MAX);
  FSpin := ClampS(Ctx.LiveParam[2], SPIN_MIN, SPIN_MAX);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  { The geometry is keyed on the cell count: EXPLODE and SPIN move no bisector, so
    a rebuild while they slide would be work whose answer cannot change. }
  if BuiltFor <> Live then
      BuildCells;

  { The frame is flushed stage by stage, like the rest of this batch: the page, the
    shards and the chart are three very different primitive counts and "the frame is
    slow" is not a diagnosis. }
  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  Box := CellBoxOf(Lay.StageCell);
  T0 := PerfMs;
  DrawPlate(D, Box);
  DrawCells(D, Box, Ctx.Time);
  Hud := Format('%d cells  /  %d clip pairs  /  build %.2f ms', [Live,
    Live * (Live - 1), BuildMs]);
  HudW := Min(StageW - 20, D.GetTextSize(Hud, 9)[0] * 1.20 + 16);
  D.FillBox(RectV2(Box[0, 0] + 8, Box[0, 1] + 6, Box[0, 0] + 8 + HudW,
    Box[0, 1] + 26), C(0.02, 0.03, 0.05, 0.86));
  TextAt(D, Box[0, 0] + 16, Box[0, 1] + 9, HudW - 16, Hud, 9,
    C(0.62, 0.74, 0.86, 1));
  CellPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  CellFlush := PerfMs - T0;

  T0 := PerfMs;
  DrawSignal(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  { Summed before the cards are drawn, so the card and the footer quote the frame
    they are drawn on and not the one before it. }
  FrameMs := PageMs + CellPaint + CellFlush + ChartPaint + ChartFlush;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx, Format('no neighbour graph and no Delaunay: %d cells cost ' +
    '%d clips, %.2f ms, once', [Live, Live * (Live - 1), BuildMs]));
  D.Flush;
  CardTail := PerfMs - T0;

  Inc(SampleCount);
end;

procedure TVoronoiScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TVoronoiScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('voronoi:cells live=%d explode=%.2f spin=%.2f frames=%d',
    [Live, FExplode, FSpin, SampleCount]));
  ALog.Add(Format('voronoi:area mean=%.6f p95=%.6f max=%.6f', [AvgArea, P95Area,
    MaxArea]));
  ALog.Add(Format('voronoi:cover sum=%.5f (the cells partition the square)',
    [AreaSum]));
  ALog.Add(Format('voronoi:time build=%.3f peak=%.3f builds=%d rebuilds=%d',
    [BuildMs, PeakBuildMs, Builds, Rebuilds]));
  ALog.Add(Format('voronoi:geometry pairs=%d verts=%d first=%d',
    [Live * (Live - 1), TotalVerts, FirstVerts]));
  ALog.Add(Format('voronoi:stage page=%.2f paint=%.2f flush=%.2f', [PageMs,
    CellPaint, CellFlush]));
  ALog.Add(Format('voronoi:stage chart paint=%.2f flush=%.2f cards=%.2f',
    [ChartPaint, ChartFlush, CardTail]));
  ALog.Add('chart:render ok=' + BoolToStr(FChartOk, True) +
    Format(' renders=%d', [FChartRenders]));
  if FChart <> nil then
      ALog.Add(Format('chart:rows=%d series=%d', [FChartRows,
        FChart.SeriesCount]))
  else
      ALog.Add('chart:rows=0 series=0 (no chart object) err="' + FChartError + '"');

  if Live < SITE_MIN then
    begin
      ALog.Add('voronoi:fail fewer than twenty cells');
      Ok := False;
    end;
  if AvgArea <= 0 then
    begin
      ALog.Add('voronoi:fail the cells collapsed');
      Ok := False;
    end;
  { The strongest check on the page: a Voronoi tessellation of the unit square has
    an area sum of exactly 1.  Anything else means a clip lost or duplicated an
    edge, whatever the picture looks like. }
  if Abs(AreaSum - 1) > 0.02 then
    begin
      ALog.Add(Format('voronoi:fail the cells cover %.4f of the square, not 1',
        [AreaSum]));
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('voronoi:fail the clip was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('voronoi:fail the chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('voronoi:state=ok')
  else
      ALog.Add('voronoi:state=fail');
  Result := Ok;
end;

function NewVoronoiScene: TDemoScene;
begin
  Result := TVoronoiScene.Create;
end;

end.
