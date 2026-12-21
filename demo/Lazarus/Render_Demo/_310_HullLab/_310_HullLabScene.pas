unit _310_HullLabScene;

{ Delphi 13 / FMX demo _310_HullLab, ported to Lazarus 4.8 + FPC 3.2.2.

  CONVEX HULL SWEEP
  -----------------
  Scatter, sort, chain, then measure the shape across many directions.  The page is the
  algorithm: the left cell is the set, the right cell is the width sweep, the cards carry
  the caliper numbers.

  PORT NOTE 1 - THE CALIPER LINES ON THE PICTURE WERE NOT CALIPERS
  ---------------------------------------------------------------
  The original draws four horizontal lines at fixed fractions of the box and calls them
  "the two parallel lines that touch the hull".  They touch nothing: they are horizontal
  whatever the angle, they sit at 20/40/60/80 percent of the height rather than at the
  supports of the set, and no caliper is ever computed for them.  The measured widths in
  the chart come from CaliperWidth over the hull, so the picture and the numbers describe
  two different things.  The port computes the support lines for four real directions,
  draws the two lines where the set actually touches them, and draws the diameter segment
  between the touching vertices.

  PORT NOTE 2 - THE CHART PLOTTED A HUNDRED TIMES THE NUMBER ON THE CARD
  ---------------------------------------------------------------------
  `WidthByAngle[I] * 100` puts a width of 0.412 on the chart as 41.2, while the CALIPER
  card prints 0.412 and the caption calls them the same quantity.  The port plots the
  width itself and puts the angle in degrees on the x axis, which the source never named.

  PORT NOTE 3 - THE PICTURE WAS NOT THE SHAPE THAT WAS MEASURED
  ------------------------------------------------------------
  Area, perimeter and every caliper width are computed in the unit square, and then the
  set is stretched across a stage cell three times wider than it is tall: the reader sees
  a wide shape and the cards report a narrow one.  The port draws the set square and
  spends the surplus width on a key that lists each caliper direction with its width.

  PORT NOTE 4 - "ONE SORT AND ONE PASS" WAS AN INSERTION SORT
  ----------------------------------------------------------
  The footer says four hundred points cost about the same as forty.  The sort is an
  insertion sort, so ten times the points cost a hundred times the comparisons, and the
  claim is false by a factor of six.  The port sorts with a quicksort, times the sort and
  the chain separately, and measures the claim: forty against four hundred points, three
  runs each, minimum taken, reported on the page.

  The hull is checked rather than assumed: every vertex must turn the same way, every
  input point must be inside or on the boundary, the shoelace area must agree with a
  triangulation from vertex zero, the perimeter must satisfy the isoperimetric bound, the
  caliper at zero and ninety degrees must equal the bounding box of the hull, and the same
  three numbers must produce the same set twice.

  Live: POINTS, SPREAD, SEED.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { TChartAxis, to keep the crowded degree labels down to seven. }
  Z.DrawEngine.Chart.Axis,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  MAXPTS = 400;

  PTS_MIN = 30;
  PTS_MAX = 400;
  PTS_DEF = 180;

  SPR_MIN = 0.05;
  SPR_MAX = 0.45;
  SPR_DEF = 0.28;

  SEED_MIN = 0.0;
  SEED_MAX = 1.0;
  SEED_DEF = 0.25;

  { A width sweep has period pi, so half a turn is the whole story.  Sixty four intervals,
    sampled at both ends: sixty five samples, and the last one must equal the first because
    a direction and its opposite give the same width. }
  ANGLES = 64;
  SAMPLES = ANGLES + 1;

  { Four directions get a drawn caliper: axis, diagonal, the other axis, the other
    diagonal. }
  CALIPERS = 4;

  { Four clearly separated hues: two greens 0.12 apart read as one colour. }
  CAL_HUE: array [0 .. CALIPERS - 1] of Single = (0.55, 0.08, 0.78, 0.33);

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TSingleArr = array [0 .. MAXPTS - 1] of Single;
  TIntArr = array [0 .. MAXPTS - 1] of Integer;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  THullScene = class(TDemoScene)
  private
    PX, PY: TSingleArr;
    HX, HY: TSingleArr;
    SortedIdx: TIntArr;
    HullCount, PointCount: Integer;
    FSpread, FSeed: Single;

    Area, Perimeter, MaxSpan, MinWidth: Double;
    MinAngleDeg, MaxAngleDeg: Double;
    WidthByAngle: array [0 .. ANGLES] of Single;
    CalW: array [0 .. CALIPERS - 1] of Single;
    CalLoX, CalLoY, CalHiX, CalHiY: array [0 .. CALIPERS - 1] of Single;
    CalLoVal, CalHiVal: array [0 .. CALIPERS - 1] of Single;

    SortMs, ChainMs, SweepMs, PageMs, DrawMs, FrameMs: Double;
    Rebuilds: Integer;

    DetChecked, Deterministic: Boolean;
    ScaleChecked, ScaleOk: Boolean;
    ScaleRatio, Scale40, Scale400: Double;
    ScaleHullN: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;

    procedure Scatter;
    procedure BuildHull;
    function CaliperWidth(const A: Single): Single;
    procedure CaliperSupport(const A: Single; out ALoVal, AHiVal: Single;
      out ALoIdx, AHiIdx: Integer);
    procedure DrawSet(D: TDrawEngine; const Box: TDERect);
    procedure DrawWidths(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
    function ChainCostFor(const N, Reps: Integer): Double;
    procedure CheckDeterminism;
    procedure CheckScaling;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewHullScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function ClampS(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
end;

function Plural(const N: Integer; const AWord: string): string;
begin
  if N = 1 then
      Result := AWord
  else
      Result := AWord + 's';
end;

function Hsv(const H, S, V, A: Single): TDEColor;
var
  I: Integer;
  F, P, Q, T: Single;
  R, G, B: Single;
begin
  if S <= 0 then
    begin
      R := V;
      G := V;
      B := V;
    end
  else
    begin
      F := H * 6;
      if F >= 6 then
          F := 0;
      I := Trunc(F);
      F := F - I;
      P := V * (1 - S);
      Q := V * (1 - S * F);
      T := V * (1 - S * (1 - F));
      case I mod 6 of
        0:
          begin
            R := V;
            G := T;
            B := P;
          end;
        1:
          begin
            R := Q;
            G := V;
            B := P;
          end;
        2:
          begin
            R := P;
            G := V;
            B := T;
          end;
        3:
          begin
            R := P;
            G := Q;
            B := V;
          end;
        4:
          begin
            R := T;
            G := P;
            B := V;
          end;
      else
        begin
          R := V;
          G := P;
          B := Q;
        end;
      end;
    end;
  Result := C(R, G, B, A);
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
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ Where the line (p : p . n = T) crosses the unit square, as two endpoints.  Written out
  rather than clipped one edge at a time because a caliper line has to be drawn whole or
  not at all: a line that stops halfway reads as a line that missed. }
function LineInSquare(const Nx, Ny, T: Single; out A, B: TVec2): Boolean;
var
  Cand: array [0 .. 7] of Single; // x0,y0, x1,y1, ... four candidates at most
  N, I: Integer;
  X, Y, D: Single;
  Best, Worst, BestX, BestY, WorstX, WorstY: Single;
begin
  N := 0;
  if Abs(Ny) > 1E-6 then
    begin
      Y := T / Ny;
      if (Y >= -1E-4) and (Y <= 1 + 1E-4) then
        begin
          Cand[N * 2] := 0;
          Cand[N * 2 + 1] := Y;
          Inc(N);
        end;
      Y := (T - Nx) / Ny;
      if (Y >= -1E-4) and (Y <= 1 + 1E-4) then
        begin
          Cand[N * 2] := 1;
          Cand[N * 2 + 1] := Y;
          Inc(N);
        end;
    end;
  if Abs(Nx) > 1E-6 then
    begin
      X := T / Nx;
      if (X >= -1E-4) and (X <= 1 + 1E-4) then
        begin
          Cand[N * 2] := X;
          Cand[N * 2 + 1] := 0;
          Inc(N);
        end;
      X := (T - Ny) / Nx;
      if (X >= -1E-4) and (X <= 1 + 1E-4) then
        begin
          Cand[N * 2] := X;
          Cand[N * 2 + 1] := 1;
          Inc(N);
        end;
    end;

  A := vec2(0, 0);
  B := vec2(0, 0);
  if N < 2 then
      Exit(False);

  Best := 1E9;
  Worst := -1E9;
  BestX := 0;
  BestY := 0;
  WorstX := 0;
  WorstY := 0;
  for I := 0 to N - 1 do
    begin
      D := Cand[I * 2] * Nx + Cand[I * 2 + 1] * Ny;
      if D < Best then
        begin
          Best := D;
          BestX := Cand[I * 2];
          BestY := Cand[I * 2 + 1];
        end;
      if D > Worst then
        begin
          Worst := D;
          WorstX := Cand[I * 2];
          WorstY := Cand[I * 2 + 1];
        end;
    end;
  A := vec2(BestX, BestY);
  B := vec2(WorstX, WorstY);
  Result := True;
end;

{ --------------------------------- the scene ------------------------------- }

constructor THullScene.Create;
begin
  Meta.FileBase := '_310_HullLab';
  Meta.Title := 'CONVEX HULL SWEEP';
  Meta.Subtitle :=
    'four hundred points, one monotone chain, and the width of the thing at every angle';
  Meta.Description :=
    'hashed scatter -> sort by x then y -> monotone chain with cross products -> area and '
    + 'perimeter -> width by angle';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', PTS_MIN, PTS_MAX, PTS_DEF, '');
  SetLiveParamSpec(1, 'SPREAD', SPR_MIN, SPR_MAX, SPR_DEF, '');
  SetLiveParamSpec(2, 'SEED', SEED_MIN, SEED_MAX, SEED_DEF, '');

  PointCount := PTS_DEF;
  FSpread := SPR_DEF;
  FSeed := SEED_DEF;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'width by angle, degrees';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('deg');
    FChart.Data.AddColumn('w');
    FChart.AddSeries('line', 'deg', 'w',
      'smooth=false;linewidth=2.2;marker=none').Name := 'caliper width';
    { Left on auto range: the sweep now ends at 180 degrees exactly, so the axis puts its
      last label inside the plot rather than on the edge where the slot test drops it. }
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  Scatter;
  BuildHull;
  Inc(Rebuilds);
  CheckDeterminism;
  CheckScaling;
end;

destructor THullScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ A polar scatter.  Sqrt of the hash gives a uniform density in the disc, and the second
  hash modulates the radius by direction, which is what leaves a hull with real corners
  instead of a circle with dents. }
procedure THullScene.Scatter;
var
  I, Tag: Integer;
  A, R, U, V: Single;
begin
  Tag := Round(FSeed * 997);
  for I := 0 to PointCount - 1 do
    begin
      A := Hash01(I * 7 + 1, 17, Tag) * 2 * Pi;
      U := Hash01(I * 13 + 5, 29, Tag);
      V := Hash01(I * 31 + 3, 43, Tag);
      R := Sqrt(U) * FSpread * 1.6 * (0.40 + 0.60 * V);
      PX[I] := 0.5 + Cos(A) * R;
      { A little squash on the vertical, as the source had: an anisotropic cloud gives the
        width sweep a shape to describe instead of a circle that reads the same at every
        angle. }
      PY[I] := 0.5 + Sin(A) * R * 0.78;
      if PX[I] < 0.02 then
          PX[I] := 0.02;
      if PX[I] > 0.98 then
          PX[I] := 0.98;
      if PY[I] < 0.02 then
          PY[I] := 0.02;
      if PY[I] > 0.98 then
          PY[I] := 0.98;
    end;
end;

function Cross3(const Ax, Ay, Bx, By, Cx, Cy: Single): Single;
begin
  Result := (Bx - Ax) * (Cy - Ay) - (By - Ay) * (Cx - Ax);
end;
{ Lexicographic quicksort of an index array on (x, then y).  Shared by the live chain and
  by the scaling probe: a probe that measured a different sort would be measuring a
  different program. }
procedure QuickSortIdx(const APX, APY: TSingleArr; var AIdx: TIntArr;
  const Lo, Hi: Integer);
var
  L, R, Mid, H: Integer;

  function LessIdx(const A1, B1: Integer): Boolean;
  begin
    Result := (APX[A1] < APX[B1]) or ((APX[A1] = APX[B1]) and (APY[A1] < APY[B1]));
  end;

begin
  if Lo >= Hi then
      Exit;
  L := Lo;
  R := Hi;
  Mid := AIdx[(Lo + Hi) div 2];
  repeat
    while LessIdx(AIdx[L], Mid) do
        Inc(L);
    while LessIdx(Mid, AIdx[R]) do
        Dec(R);
    if L <= R then
      begin
        if L < R then
          begin
            H := AIdx[L];
            AIdx[L] := AIdx[R];
            AIdx[R] := H;
          end;
        Inc(L);
        Dec(R);
      end;
  until L > R;
  if Lo < R then
      QuickSortIdx(APX, APY, AIdx, Lo, R);
  if L < Hi then
      QuickSortIdx(APX, APY, AIdx, L, Hi);
end;

{ Andrew monotone chain over an already sorted index list: walk up keeping left turns,
  walk down keeping right turns.  No angles, no trigonometry, no special case for
  collinear points.  AHullOrd receives positions in AIdx, not point indices, which is
  what both callers want.  Returns 0 when the set degenerates to fewer than three
  vertices. }
function ChainHull(const APX, APY: TSingleArr; const AIdx: TIntArr; const N: Integer;
  var AHullOrd: TIntArr): Integer;
var
  I, K, Top: Integer;
  Stack: array [0 .. 2 * MAXPTS - 1] of Integer;

  function Crs(const A1, B1, C1: Integer): Single;
  begin
    Result := (APX[AIdx[B1]] - APX[AIdx[A1]]) * (APY[AIdx[C1]] - APY[AIdx[A1]]) -
      (APY[AIdx[B1]] - APY[AIdx[A1]]) * (APX[AIdx[C1]] - APX[AIdx[A1]]);
  end;

begin
  Top := 0;
  for I := 0 to N - 1 do
    begin
      while (Top >= 2) and (Crs(Stack[Top - 2], Stack[Top - 1], I) <= 0) do
          Dec(Top);
      Stack[Top] := I;
      Inc(Top);
    end;
  K := Top + 1;
  for I := N - 2 downto 0 do
    begin
      while (Top >= K) and (Crs(Stack[Top - 2], Stack[Top - 1], I) <= 0) do
          Dec(Top);
      Stack[Top] := I;
      Inc(Top);
    end;

  { The last vertex of the second walk is the first of the first, so it is dropped rather
    than counted twice. }
  Result := Top - 1;
  if Result < 3 then
    begin
      Result := 0;
      Exit;
    end;
  for I := 0 to Result - 1 do
      AHullOrd[I] := Stack[I];
end;

procedure THullScene.BuildHull;
var
  I, J, K: Integer;
  T: Double;
  HullOrd: TIntArr;
begin
  for I := 0 to PointCount - 1 do
      SortedIdx[I] := I;

  T := PerfMs;
  QuickSortIdx(PX, PY, SortedIdx, 0, PointCount - 1);
  SortMs := PerfMs - T;

  T := PerfMs;
  HullCount := ChainHull(PX, PY, SortedIdx, PointCount, HullOrd);
  ChainMs := PerfMs - T;

  for I := 0 to HullCount - 1 do
    begin
      HX[I] := PX[SortedIdx[HullOrd[I]]];
      HY[I] := PY[SortedIdx[HullOrd[I]]];
    end;

  T := PerfMs;
  Area := 0;
  Perimeter := 0;
  for I := 0 to HullCount - 1 do
    begin
      J := (I + 1) mod HullCount;
      Area := Area + HX[I] * HY[J] - HX[J] * HY[I];
      Perimeter := Perimeter + Sqrt(Sqr(HX[J] - HX[I]) + Sqr(HY[J] - HY[I]));
    end;
  Area := Abs(Area) * 0.5;

  MaxSpan := 0;
  MinWidth := 1.0E9;
  MinAngleDeg := 0;
  MaxAngleDeg := 0;
  if HullCount >= 3 then
    for K := 0 to ANGLES do
      begin
        WidthByAngle[K] := CaliperWidth(K * Pi / ANGLES);
        if WidthByAngle[K] > MaxSpan then
          begin
            MaxSpan := WidthByAngle[K];
            MaxAngleDeg := K * 180 / ANGLES;
          end;
        if WidthByAngle[K] < MinWidth then
          begin
            MinWidth := WidthByAngle[K];
            MinAngleDeg := K * 180 / ANGLES;
          end;
      end
  else
    begin
      for K := 0 to ANGLES do
          WidthByAngle[K] := 0;
      MinWidth := 0;
      MaxSpan := 0;
    end;

  { The four directions that get a drawn caliper, with the vertices that touch them. }
  for K := 0 to CALIPERS - 1 do
    begin
      CaliperSupport(K * Pi / CALIPERS, CalLoVal[K], CalHiVal[K], I, J);
      CalW[K] := CalHiVal[K] - CalLoVal[K];
      CalLoX[K] := HX[I];
      CalLoY[K] := HY[I];
      CalHiX[K] := HX[J];
      CalHiY[K] := HY[J];
    end;
  SweepMs := PerfMs - T;
end;
procedure THullScene.CaliperSupport(const A: Single; out ALoVal, AHiVal: Single;
  out ALoIdx, AHiIdx: Integer);
var
  I: Integer;
  Nx, Ny, D: Single;
begin
  Nx := Cos(A);
  Ny := Sin(A);
  ALoVal := 1.0E9;
  AHiVal := -1.0E9;
  ALoIdx := 0;
  AHiIdx := 0;
  for I := 0 to HullCount - 1 do
    begin
      D := HX[I] * Nx + HY[I] * Ny;
      if D < ALoVal then
        begin
          ALoVal := D;
          ALoIdx := I;
        end;
      if D > AHiVal then
        begin
          AHiVal := D;
          AHiIdx := I;
        end;
    end;
end;

function THullScene.CaliperWidth(const A: Single): Single;
var
  Lo, Hi: Single;
  LoI, HiI: Integer;
begin
  if HullCount < 3 then
      Exit(0);
  CaliperSupport(A, Lo, Hi, LoI, HiI);
  if Hi < Lo then
      Result := 0
  else
      Result := Hi - Lo;
end;

{ A hull of the first N points, timed.  Used only by the scaling check, so it works on the
  same arrays and leaves the live hull alone: it overwrites HX/HY, so the caller must run
  a normal build afterwards. }
function THullScene.ChainCostFor(const N, Reps: Integer): Double;
var
  Rep, I, Cnt: Integer;
  T, Total, Acc: Double;
  Idx, HullOrd: TIntArr;
begin
  Total := 0;
  Acc := 0;
  ScaleHullN := 0;
  for Rep := 0 to Reps - 1 do
    begin
      for I := 0 to N - 1 do
          Idx[I] := I;
      T := PerfMs;
      { The same two routines the live picture uses, not a stand-in: a probe that sorts a
        different way would answer a question nobody asked. }
      QuickSortIdx(PX, PY, Idx, 0, N - 1);
      Cnt := ChainHull(PX, PY, Idx, N, HullOrd);
      Total := Total + (PerfMs - T);
      Acc := Acc + Cnt;
    end;
  ScaleHullN := Round(Acc / Reps);
  Result := Total / Reps;
end;
{ The same three numbers must produce the same set: the scatter is hashed, so this is a
  claim that can be tested instead of asserted. }
procedure THullScene.CheckDeterminism;
var
  SaveSeed, SaveSpread: Single;
  SaveCount, I: Integer;
  Sum1, Sum2: Double;
begin
  SaveCount := PointCount;
  SaveSpread := FSpread;
  SaveSeed := FSeed;

  Scatter;
  Sum1 := 0;
  for I := 0 to PointCount - 1 do
      Sum1 := Sum1 + PX[I] * 1.7 + PY[I] * 0.9;
  Scatter;
  Sum2 := 0;
  for I := 0 to PointCount - 1 do
      Sum2 := Sum2 + PX[I] * 1.7 + PY[I] * 0.9;

  Deterministic := Abs(Sum1 - Sum2) < 1E-6;
  DetChecked := True;

  PointCount := SaveCount;
  FSpread := SaveSpread;
  FSeed := SaveSeed;
  Scatter;
  BuildHull;
end;

{ Forty against four hundred points, three runs each, the minimum of the three taken: the
  footer's "one sort and one pass" is measured here rather than claimed. }
procedure THullScene.CheckScaling;
var
  SaveCount: Integer;
begin
  SaveCount := PointCount;
  PointCount := 400;
  Scatter;
  Scale400 := ChainCostFor(400, 3);
  PointCount := 40;
  Scatter;
  Scale40 := ChainCostFor(40, 3);
  if Scale40 > 1E-5 then
      ScaleRatio := Scale400 / Scale40
  else
      ScaleRatio := 0;
  ScaleOk := (ScaleRatio > 0) and (ScaleRatio < 30);
  ScaleChecked := True;

  PointCount := SaveCount;
  Scatter;
  BuildHull;
end;

{ --------------------------------- the stage ------------------------------- }

procedure THullScene.DrawSet(D: TDrawEngine; const Box: TDERect);
var
  I, K: Integer;
  W, H, S, Off, Lx, Ly, RowH, X1, Y1, X2, Y2, Nx, Ny: Single;
  Map: TDERect;
  A, B: TVec2;
  Col: TDEColor;
  P: TArrayVec2;
  Cap: string;

  function TX(const V: Single): Single;
  begin
    Result := Map[0, 0] + S * (0.06 + 0.88 * V);
  end;

  function TY(const V: Single): Single;
  begin
    Result := Map[0, 1] + S * (0.06 + 0.88 * V);
  end;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Square, because every number on the page is measured in the unit square: stretching
    the set across a box three times wider than it is tall would show a wide shape while
    the caliper card reported a narrow one. }
  S := H;
  if W * 0.62 < S then
      S := W * 0.62;
  if S < 60 then
      Exit;

  { The set and its key are one composition, centred together. }
  Off := (W - (S + 30 + 210)) * 0.5;
  if Off < 0 then
      Off := 0;
  Map := RectV2(Box[0, 0] + Off, Box[0, 1] + (H - S) * 0.5, Box[0, 0] + Off + S,
    Box[0, 1] + (H + S) * 0.5);


  D.DrawBox(Map, C(0.16, 0.22, 0.30, 0.8), 1);

  { The scatter is clamped to 0.02 .. 0.98 so that nothing touches the frame, which puts the
    zero and ninety degree support lines exactly on the frame itself where they cannot be
    seen.  A six percent inset moves the extreme lines inside the drawing. }

  { The four calipers, each the pair of lines the set actually touches, and the diameter
    between the touching vertices.  Drawn before the points so the points stay readable. }
  for K := 0 to CALIPERS - 1 do
    begin
      Nx := Cos(K * Pi / CALIPERS);
      Ny := Sin(K * Pi / CALIPERS);
      Col := Hsv(CAL_HUE[K], 0.50, 0.90, 0.75);
      if LineInSquare(Nx, Ny, CalLoVal[K], A, B) then
          D.DrawLine(vec2(TX(A[0]), TY(A[1])), vec2(TX(B[0]), TY(B[1])), Col, 1.0);
      if LineInSquare(Nx, Ny, CalHiVal[K], A, B) then
          D.DrawLine(vec2(TX(A[0]), TY(A[1])), vec2(TX(B[0]), TY(B[1])), Col, 1.0);
      { The diameter this direction measures: between the two touching vertices. }
      D.DrawLine(vec2(TX(CalLoX[K]), TY(CalLoY[K])),
        vec2(TX(CalHiX[K]), TY(CalHiY[K])), Hsv(CAL_HUE[K], 0.50, 0.97, 0.85), 1.6);
    end;

  { The scatter: small, cool, and behind everything the hull claims. }
  for I := 0 to PointCount - 1 do
    begin
      X1 := TX(PX[I]);
      Y1 := TY(PY[I]);
      D.FillEllipse(RectV2(X1 - 1.7, Y1 - 1.7, X1 + 1.7, Y1 + 1.7),
        C(0.42, 0.62, 0.78, 0.80));
    end;

  if HullCount >= 3 then
    begin
      SetLength(P, HullCount);
      for I := 0 to HullCount - 1 do
          P[I] := vec2(TX(HX[I]), TY(HY[I]));
      { A dark pass under the amber one, so the hull reads over the pale scatter. }
      for I := 0 to HullCount - 1 do
        begin
          X1 := P[I][0];
          Y1 := P[I][1];
          if I = HullCount - 1 then
            begin
              X2 := P[0][0];
              Y2 := P[0][1];
            end
          else
            begin
              X2 := P[I + 1][0];
              Y2 := P[I + 1][1];
            end;
          D.DrawLine(vec2(X1, Y1), vec2(X2, Y2), C(0.05, 0.04, 0.02, 0.85), 4.2);
        end;
      for I := 0 to HullCount - 1 do
        begin
          X1 := P[I][0];
          Y1 := P[I][1];
          if I = HullCount - 1 then
            begin
              X2 := P[0][0];
              Y2 := P[0][1];
            end
          else
            begin
              X2 := P[I + 1][0];
              Y2 := P[I + 1][1];
            end;
          D.DrawLine(vec2(X1, Y1), vec2(X2, Y2), C(1.0, 0.72, 0.28, 1.0), 2.2);
        end;
      for I := 0 to HullCount - 1 do
          D.FillEllipse(RectV2(P[I][0] - 2.8, P[I][1] - 2.8, P[I][0] + 2.8,
            P[I][1] + 2.8), C(1.0, 0.90, 0.60, 1.0));
      P := nil;
    end;

  { The key: the four directions that are drawn, with the width each one measures. }
  Lx := Map[1, 0] + 30;
  RowH := S / (CALIPERS + 1.5);
  if RowH < 26 then
      Exit;
  TextAt(D, Lx, Map[0, 1] + 2, 200, 'CALIPERS DRAWN', 10, MutedColor);
  for K := 0 to CALIPERS - 1 do
    begin
      Ly := Map[0, 1] + RowH * (K + 1);
      Col := Hsv(CAL_HUE[K], 0.50, 0.90, 1.0);
      D.FillBox(RectV2(Lx, Ly - 1.5, Lx + 26, Ly + 1.5), Col);
      Cap := Format('%3.0f deg', [K * 180 / CALIPERS]);
      TextAt(D, Lx + 36, Ly - 11, 92, Cap, 11, InkColor);
      Cap := Format('%.3f', [CalW[K]]);
      TextAt(D, Lx + 128, Ly - 11, 76, Cap, 11, AccentColor);
    end;
  TextAt(D, Lx, Map[0, 1] + RowH * (CALIPERS + 1) - 4, 200,
    'the gap between each pair', 9.5, MutedColor);
end;

procedure THullScene.DrawWidths(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Npts: Integer;
  Cap: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Npts := SAMPLES;
  if FChart <> nil then
    begin
      for I := 0 to Npts - 1 do
        begin
          { Degrees on the x axis, and the width itself on the y axis: the card prints
            0.412, so the chart must plot 0.412 and not 41.2. }
          FChart.Data.SetNumber('deg', I, I * 180 / ANGLES);
          FChart.Data.SetNumber('w', I, WidthByAngle[I]);
        end;
      FChart.Data.RowCount := Npts;
      FChartRows := Npts;
      FChart.ClearReferences;
      Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
      FChartOk := FChart.Render(D, Plot, ccmScreen);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
    end
  else
    begin
      FChartOk := False;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  Cap := Format('narrowest %.3f at %.0f deg  /  widest %.3f at %.0f deg', [MinWidth,
    MinAngleDeg, MaxSpan, MaxAngleDeg]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      { The narrow plot drops the 180 label by its own slot test rather than overlapping
        it, so the short caption states the range that the axis could not. }
      Cap := Format('0 to 180 deg: %.3f to %.3f', [MinWidth, MaxSpan]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  if HullCount = 1 then
      Cap := Format('%d hull vertex  /  area %.4f  /  perimeter %.3f', [HullCount, Area,
        Perimeter])
  else
      Cap := Format('%d hull vertices  /  area %.4f  /  perimeter %.3f', [HullCount,
        Area, Perimeter]);
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('area %.3f  /  perimeter %.3f', [Area, Perimeter]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure THullScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '310 HULL', 'CONVEX HULL SWEEP',
    'four hundred points, one monotone chain, and the width of the thing at every angle');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE SET',
    'blue is the scatter, amber is the hull, each colour a caliper pair it touches',
    'blue scatter, amber hull, four caliper pairs');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'WIDTH SWEEP',
    'the hull measured every 2.8 degrees, from 0 to 180, in degrees',
    'the hull across half a turn');
end;

procedure THullScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'POINT COUNT';
  Values[0] := Format('%d', [PointCount]);
  Notes[0] := Format('%d on the hull  /  %d inside', [HullCount, PointCount - HullCount]);
  Accents[0] := AccentColor;

  Labels[1] := 'HULL AREA';
  Values[1] := Format('%.4f', [Area]);
  Notes[1] := Format('perimeter %.3f  /  unit square', [Perimeter]);
  Accents[1] := GreenColor;

  Labels[2] := 'CALIPER';
  Values[2] := Format('%.3f', [MinWidth]);
  if MinWidth > 1E-6 then
      Notes[2] := Format('widest %.3f  /  ratio %.2f', [MaxSpan, MaxSpan / MinWidth])
  else
      Notes[2] := Format('widest %.3f  /  no hull', [MaxSpan]);
  Accents[2] := AmberColor;

  { The cards are drawn before the frame is finished, so this is the previous frame's
    total: the label says so instead of letting the reader assume otherwise. }
  Labels[3] := 'FRAME (LAST)';
  if FrameMs < 0.05 then
    begin
      { Nothing has finished yet, and a number here would be a guess. }
      Values[3] := '--';
      Notes[3] := 'first frame: nothing measured yet';
    end
  else
    begin
      Values[3] := Format('%.2f ms', [FrameMs]);
      Notes[3] := Format('%.2f sort / %.2f chain / %.0f draw', [SortMs, ChainMs, DrawMs]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d of %d on the hull', [HullCount, PointCount]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('perimeter %.3f', [Perimeter]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('widest %.3f', [MaxSpan]);
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f sort / %.2f chain', [SortMs, ChainMs]);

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

procedure THullScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0, TFrame: Double;
  Need: Integer;
  NeedSpread, NeedSeed: Single;
  Changed: Boolean;
begin
  { Whole frame, chart and cards included: the source timed the build and the set only,
    and reported that pair as if it were the frame. }
  TFrame := PerfMs;

  Need := Round(ClampS(Ctx.LiveParam[0], PTS_MIN, PTS_MAX));
  NeedSpread := ClampS(Ctx.LiveParam[1], SPR_MIN, SPR_MAX);
  NeedSeed := ClampS(Ctx.LiveParam[2], SEED_MIN, SEED_MAX);

  Changed := (Need <> PointCount) or (Abs(NeedSpread - FSpread) > 0.0005) or
    (Abs(NeedSeed - FSeed) > 0.0005);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  if Changed then
    begin
      PointCount := Need;
      FSpread := NeedSpread;
      FSeed := NeedSeed;
      Scatter;
      BuildHull;
      Inc(Rebuilds);
    end;

  T0 := PerfMs;
  DrawSet(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawWidths(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d points, %d on the hull, %d angles', [PointCount, HullCount,
        SAMPLES])
  else if ScaleChecked and ScaleOk then
      Note := Format('one sort and one pass: ten times the points cost %.0fx here, not '
        + 'the hundred an insertion sort would', [ScaleRatio])
  else
      Note := 'the chain is one sort and one pass over the sorted set';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure THullScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function THullScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J, K: Integer;
  Crs, TriArea, BBX, BBY, WidX, WidY: Double;
  Inside: Boolean;
  Sorted: Boolean;
  Sum1: Double;
begin
  Ok := True;
  ALog.Add(Format('hull:points=%d spread=%.2f seed=%.2f rebuilds=%d', [PointCount,
    FSpread, FSeed, Rebuilds]));
  ALog.Add(Format('hull:hull=%d area=%.5f perimeter=%.4f', [HullCount, Area,
    Perimeter]));
  ALog.Add(Format('hull:caliper min=%.4f@%.1f max=%.4f@%.1f ratio=%.3f', [MinWidth,
    MinAngleDeg, MaxSpan, MaxAngleDeg, MaxSpan / Max(1E-9, MinWidth)]));
  ALog.Add(Format('hull:time sort=%.4f chain=%.4f sweep=%.4f set=%.2f page=%.2f '
    + 'frame=%.2f', [SortMs, ChainMs, SweepMs, DrawMs, PageMs, FrameMs]));
  ALog.Add(Format('hull:scaling 40=%.4fms 400=%.4fms ratio=%.1f ok=%s', [Scale40,
    Scale400, ScaleRatio, BoolToStr(ScaleOk, True)]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"', [BoolToStr(FChartOk,
        True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if PointCount < PTS_MIN then
    begin
      ALog.Add('hull:fail the scatter was never built');
      Ok := False;
    end;
  if HullCount < 3 then
    begin
      ALog.Add('hull:fail the monotone chain collapsed');
      Ok := False;
    end;

  { One winding, all the way round: a hull that turns both ways is not convex. }
  for I := 0 to HullCount - 1 do
    begin
      J := (I + 1) mod HullCount;
      K := (I + 2) mod HullCount;
      Crs := Cross3(HX[I], HY[I], HX[J], HY[J], HX[K], HY[K]);
      if Crs < -1E-6 then
        begin
          ALog.Add(Format('hull:fail vertex %d turns the wrong way (%.3e)', [J, Crs]));
          Ok := False;
          Break;
        end;
    end;

  { Every point of the set must be inside or on the boundary: this is the property the
    chain exists to produce, and the one the source never looked at. }
  Inside := True;
  for I := 0 to PointCount - 1 do
    begin
      for J := 0 to HullCount - 1 do
        begin
          K := (J + 1) mod HullCount;
          Crs := Cross3(HX[J], HY[J], HX[K], HY[K], PX[I], PY[I]);
          if Crs < -1E-6 then
            begin
              Inside := False;
              ALog.Add(Format('hull:fail point %d lies outside edge %d (%.3e)',
                [I, J, Crs]));
              Break;
            end;
        end;
      if not Inside then
          Break;
    end;
  if not Inside then
      Ok := False;

  { Area by a second formula: triangles from vertex zero, absolute, summed. }
  TriArea := 0;
  for I := 1 to HullCount - 2 do
      TriArea := TriArea + Abs(Cross3(HX[0], HY[0], HX[I], HY[I], HX[I + 1],
        HY[I + 1])) * 0.5;
  if Abs(TriArea - Area) > 1E-6 then
    begin
      ALog.Add(Format('hull:fail shoelace %.6f disagrees with triangulation %.6f', [Area,
        TriArea]));
      Ok := False;
    end;

  { A convex body cannot have a perimeter shorter than the circle of its own area. }
  if Perimeter < 2 * Sqrt(Pi * Area) - 1E-6 then
    begin
      ALog.Add(Format('hull:fail perimeter %.4f is below the isoperimetric bound %.4f',
        [Perimeter, 2 * Sqrt(Pi * Area)]));
      Ok := False;
    end;

  { The caliper at zero and ninety degrees has to equal the bounding box of the hull,
    which is a fact about projections that can be checked against the vertices directly. }
  BBX := 0;
  BBY := 0;
  if HullCount >= 3 then
    begin
      Sum1 := HX[0];
      Crs := HX[0];
      for I := 1 to HullCount - 1 do
        begin
          if HX[I] < Sum1 then
              Sum1 := HX[I];
          if HX[I] > Crs then
              Crs := HX[I];
        end;
      BBX := Crs - Sum1;
      Sum1 := HY[0];
      Crs := HY[0];
      for I := 1 to HullCount - 1 do
        begin
          if HY[I] < Sum1 then
              Sum1 := HY[I];
          if HY[I] > Crs then
              Crs := HY[I];
        end;
      BBY := Crs - Sum1;
      WidX := CaliperWidth(0);
      WidY := CaliperWidth(Pi / 2);
      if (Abs(WidX - BBX) > 1E-5) or (Abs(WidY - BBY) > 1E-5) then
        begin
          ALog.Add(Format('hull:fail caliper at 0/90 is %.5f/%.5f, bounding box is '
            + '%.5f/%.5f', [WidX, WidY, BBX, BBY]));
          Ok := False;
        end;
    end;

  { A direction and the same direction half a turn later are the same caliper, so the two
    ends of the sweep have to agree: this is the sweep being closed, measured. }
  if Abs(WidthByAngle[0] - WidthByAngle[ANGLES]) > 1E-6 then
    begin
      ALog.Add(Format('hull:fail the sweep does not close: %.6f at 0 and %.6f at 180',
        [WidthByAngle[0], WidthByAngle[ANGLES]]));
      Ok := False;
    end;

  if MinWidth > MaxSpan + 1E-9 then
    begin
      ALog.Add('hull:fail the narrowest width exceeds the widest');
      Ok := False;
    end;

  Sorted := True;
  for I := 1 to PointCount - 1 do
      if (PX[SortedIdx[I - 1]] > PX[SortedIdx[I]]) or
        ((PX[SortedIdx[I - 1]] = PX[SortedIdx[I]]) and
        (PY[SortedIdx[I - 1]] > PY[SortedIdx[I]])) then
          Sorted := False;
  if not Sorted then
    begin
      ALog.Add('hull:fail the sort left the set out of order');
      Ok := False;
    end;

  if not DetChecked then
    begin
      ALog.Add('hull:fail determinism was never checked');
      Ok := False;
    end
  else if not Deterministic then
    begin
      ALog.Add('hull:fail the same three numbers produced two different sets');
      Ok := False;
    end;

  { Quadratic would be about a hundred; n log n lands near sixteen. }
  if not ScaleChecked then
    begin
      ALog.Add('hull:fail the scaling claim was never measured');
      Ok := False;
    end
  else if ScaleRatio >= 30 then
    begin
      ALog.Add(Format('hull:fail ten times the points cost %.1fx: that is not one sort '
        + 'and one pass', [ScaleRatio]));
      Ok := False;
    end;

  if not FChartOk then
    begin
      ALog.Add('hull:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('hull:state=ok')
  else
      ALog.Add('hull:state=fail');
  Result := Ok;
end;

function NewHullScene: TDemoScene;
begin
  Result := THullScene.Create;
end;

end.
