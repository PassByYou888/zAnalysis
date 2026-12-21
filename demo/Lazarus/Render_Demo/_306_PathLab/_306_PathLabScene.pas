unit _306_PathLabScene;

{ Delphi 13 / FMX demo _306_PathLab, ported to Lazarus 4.8 + FPC 3.2.2.

  A STAR ON A GRID
  ----------------
  Hash walls, a carved corridor from start to goal, an open list scanned linearly,
  a Manhattan heuristic, and a closed set whose cost drives the heat map.

  PORT NOTE 1 - THE SEARCH NEVER RESTARTS, SO NO SLIDER DOES ANYTHING
  --------------------------------------------------------------------
  Reset is called only when `GW*GH > 47*35` or `not Started`.  The largest grid this
  demo allows is 48 x 31 = 1488, which is below that bound, and `Started` is only ever
  set to True - so the condition is true exactly once, in the constructor.  After that:
  no grid change rebuilds the maze, no wall density rebuilds it, and because the search
  loop exits on `Found` and nothing clears `Found`, the page freezes on the frame the
  goal is reached.  A live window therefore shows one search, once, and then a still
  picture that ignores all three sliders.  Here the layout follows the parameters, and a
  finished search reopens after two frames so a window is actually animated.

  PORT NOTE 2 - THE FIRST FRAME WAS EMPTY
  ---------------------------------------
  A capture renders three frames 0.9 s apart; with 180 expansions a frame the first
  frame is a start cell and a dozen frontier cells on an otherwise black grid.  The port
  spends a partial budget (about a third of a frame) before the first frame and times it
  on its own line, so the page opens on a wavefront that has already moved.

  PORT NOTE 3 - THE COST AXIS WAS THE MEAN TIMES 1.6
  --------------------------------------------------
  `Hi` is the mean g of the closed set, the bucket is `g / (Hi * 1.6) * 23.99` clamped
  at 23, and the x axis is the bucket index.  A mean is not a maximum: every closed cell
  whose cost exceeds 1.6 x the mean lands in the last bucket, so a long search piles its
  far end into one bar, and the axis says nothing about cost.  The port bins against the
  actual maximum g and puts the g value itself on the axis.

  PORT NOTE 4 - NOTHING CHECKED THE ANSWER
  -----------------------------------------
  The page claims an optimal path.  Manhattan distance is admissible on a four
  neighbour unit cost grid, so A* must return exactly the BFS distance; the port
  measures that once per maze with a breadth first search over the same walls and
  reports both numbers.  It also asserts that the path's own g equals its length minus
  one, which is the same claim from the path's side.

  Live: GRID, WALLS, EXPAND.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  GRID_MIN = 24;
  GRID_MAX = 48;
  GRID_DEF = 40;

  WALL_MIN = 0.05;
  WALL_MAX = 0.40;
  WALL_DEF = 0.24;

  EXPAND_MIN = 20;
  EXPAND_MAX = 600;
  EXPAND_DEF = 180;

  { Fraction of one frame's budget spent before the first frame is drawn. }
  WARM_FRACTION = 0.35;
  { Frames a finished search stays on screen before it reopens. }
  HOLD_FRAMES = 2;

  BUCKETS = 24;
  INF_COST = 1.0e9;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  DX: array [0 .. 3] of Integer = (1, -1, 0, 0);
  DY: array [0 .. 3] of Integer = (0, 0, 1, -1);

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TPathScene = class(TDemoScene)
  private
    GW, GH: Integer;
    Wall: array of Boolean;
    GScore, FScore: array of Single;
    Parent, State, OpenList: array of Integer;
    { Scratch for the breadth first cross-check. }
    BFSeen: array of Boolean;
    BFSQueue: array of Integer;

    OpenCount, ClosedCount, Expanded: Integer;
    Found: Boolean;
    FSpeed, FDensity: Single;
    Frames, HoldFrames: Integer;

    StartIdx, GoalIdx: Integer;
    PathLen, PathCost: Integer;

    Hist: array [0 .. BUCKETS - 1] of Integer;
    MaxG: Single;

    BfsLen: Integer;
    BfsRun: Boolean;
    OptOk: Boolean;

    PrevW, PrevH: Integer;
    PrevDensity: Single;

    StepMs, WarmMs, DrawMs, DrawFlush, ChartPaint, ChartFlush, PageMs, CardTailMs,
      FrameMs: Double;
    { Accumulated over every frame of the current maze: a finished search costs nothing
      on the frames after it, so the last frame alone would read zero. }
    TotalSearchMs: Double;
    WarmNodes: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    procedure Allocate(const AW, AH: Integer);
    procedure Reset;
    procedure StepSearch(const ABudget: Integer; var ANodes: Integer);
    function ShortestSteps: Integer;
    procedure DrawGrid(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPathScene: TDemoScene;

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

{ A cold closed cell through to a warm one: cost is the only thing the colour says. }
function HeatColor(const V: Single): TDEColor;
var
  T: Single;
begin
  T := V;
  if T < 0 then
      T := 0;
  if T > 1 then
      T := 1;
  Result := C(0.10 + 0.82 * T, 0.52 + 0.24 * T, 0.42 - 0.14 * T, 0.95);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TPathScene.Create;
begin
  Meta.FileBase := '_306_PathLab';
  Meta.Title := 'A STAR ON A GRID';
  Meta.Subtitle :=
    'a wavefront that refuses to search the half of the map it does not need';
  Meta.Description :=
    'hash walls -> carved corridor -> linear open list -> manhattan heuristic -> closed set heat -> path stroke';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'GRID', GRID_MIN, GRID_MAX, GRID_DEF, '');
  SetLiveParamSpec(1, 'WALLS', WALL_MIN, WALL_MAX, WALL_DEF, '');
  SetLiveParamSpec(2, 'EXPAND', EXPAND_MIN, EXPAND_MAX, EXPAND_DEF, '');

  FDensity := WALL_DEF;
  FSpeed := EXPAND_DEF;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    { The cell already carries the heading; a second identical title only costs plot area. }
    FChart.Title := 'counts at each cost';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('g');
    FChart.Data.AddColumn('closed');
    FChart.AddSeries('line', 'g', 'closed',
      'smooth=true;linewidth=2.2;marker=none').Name := 'closed cells by cost';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  Allocate(GRID_DEF, Round(GRID_DEF * 0.65));
  Reset;
end;

destructor TPathScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TPathScene.Allocate(const AW, AH: Integer);
var
  N: Integer;
begin
  GW := AW;
  GH := AH;
  N := GW * GH;
  SetLength(Wall, N);
  SetLength(GScore, N);
  SetLength(FScore, N);
  SetLength(Parent, N);
  SetLength(State, N);
  SetLength(OpenList, N);
  SetLength(BFSeen, N);
  SetLength(BFSQueue, N);
end;

{ The maze is random but the answer is not: a corridor is carved from the start to
  the goal first, so a path always exists and the page never shows a failed search.
  Everything else is walls at the density on the slider. }
procedure TPathScene.Reset;
var
  I, N, X, Y, CX, CY, Dir, Guard: Integer;
begin
  N := GW * GH;
  for I := 0 to N - 1 do
    begin
      Wall[I] := Hash01(I * 7 + 3, 11, 5) < FDensity;
      State[I] := 0;
      GScore[I] := INF_COST;
      FScore[I] := INF_COST;
      Parent[I] := -1;
    end;

  StartIdx := (GH div 2) * GW + 1;
  GoalIdx := (GH div 2) * GW + GW - 2;

  CX := 1;
  CY := GH div 2;
  Guard := 0;
  while ((CX < GW - 2) or (CY <> GH div 2)) and (Guard < 4000) do
    begin
      Inc(Guard);
      Wall[CY * GW + CX] := False;
      if CX < GW - 2 then
          Wall[CY * GW + CX + 1] := False;
      Dir := Trunc(Hash01(Guard * 13 + CX * 5 + CY, 7, 3) * 3);
      if CX < GW - 2 then
          Inc(CX);
      if Dir = 0 then
          CY := CY - 1
      else if Dir = 2 then
          CY := CY + 1;
      if CY < 1 then
          CY := 1;
      if CY > GH - 2 then
          CY := GH - 2;
    end;
  { The goal column stays open so the carved corridor always reaches it. }
  for Y := 0 to GH - 1 do
      Wall[Y * GW + GW - 2] := False;

  Wall[StartIdx] := False;
  Wall[GoalIdx] := False;

  OpenCount := 1;
  OpenList[0] := StartIdx;
  State[StartIdx] := 1;
  GScore[StartIdx] := 0;
  { g = 0 plus the Manhattan estimate to the goal.  The source wrote `GW - 3`, which
    happens to equal it for a start at column 1; deriving it keeps the two in step. }
  FScore[StartIdx] := Abs(GW - 2 - 1) + Abs(GH div 2 - GH div 2);
  ClosedCount := 0;
  Expanded := 0;
  Found := False;
  HoldFrames := 0;
  PathLen := 0;
  PathCost := 0;
  MaxG := 0;
  BfsLen := -1;
  BfsRun := False;
  OptOk := False;
  TotalSearchMs := 0;
  WarmMs := 0;
  WarmNodes := 0;
  StepMs := 0;
end;

procedure TPathScene.StepSearch(const ABudget: Integer; var ANodes: Integer);
var
  I, BI, Cur, NX, NY, K, Idx: Integer;
  BestF, NG: Single;
  Left: Integer;
begin
  Left := ABudget;
  while (Left > 0) and (OpenCount > 0) and (not Found) do
    begin
      { A heap would be the answer in a real engine; here the open list is small and a
        linear scan is the honest cost of the demo, so it is measured rather than
        hidden behind a structure the page would never show. }
      BI := -1;
      BestF := INF_COST;
      for I := 0 to OpenCount - 1 do
          if FScore[OpenList[I]] < BestF then
            begin
              BestF := FScore[OpenList[I]];
              BI := I;
            end;
      if BI < 0 then
          Break;

      Cur := OpenList[BI];
      OpenList[BI] := OpenList[OpenCount - 1];
      Dec(OpenCount);
      State[Cur] := 2;
      Inc(ClosedCount);
      Inc(ANodes);
      Inc(Expanded);

      if Cur = GoalIdx then
        begin
          Found := True;
          Break;
        end;

      NX := Cur mod GW;
      NY := Cur div GW;
      for K := 0 to 3 do
        begin
          Idx := (NY + DY[K]) * GW + NX + DX[K];
          { The column test has to be explicit: DX moves within a row, so a wrap at
            the row edge would otherwise index the neighbouring row. }
          if (NX + DX[K] < 0) or (NX + DX[K] > GW - 1) then
              Continue;
          if (NY + DY[K] < 0) or (NY + DY[K] > GH - 1) then
              Continue;
          if Wall[Idx] or (State[Idx] = 2) then
              Continue;
          NG := GScore[Cur] + 1;
          if NG < GScore[Idx] then
            begin
              GScore[Idx] := NG;
              Parent[Idx] := Cur;
              FScore[Idx] := NG + Abs(GW - 2 - (NX + DX[K])) + Abs(GH div 2 -
                (NY + DY[K]));
              if State[Idx] = 0 then
                begin
                  State[Idx] := 1;
                  if OpenCount < GW * GH then
                    begin
                      OpenList[OpenCount] := Idx;
                      Inc(OpenCount);
                    end;
                end;
            end;
        end;
      Dec(Left);
    end;

  if Found and (PathLen = 0) then
    begin
      Cur := GoalIdx;
      PathLen := 0;
      while Cur >= 0 do
        begin
          Inc(PathLen);
          Cur := Parent[Cur];
        end;
      PathCost := Round(GScore[GoalIdx]);
      { One cross-check per maze: with unit cost and an admissible heuristic, A* has to
        return exactly the breadth first distance.  Anything else is a broken
        relaxation, a heuristic that is not admissible, or a path that was not optimal,
        and all three would be invisible on the page. }
      if not BfsRun then
        begin
          BfsLen := ShortestSteps;
          BfsRun := True;
          OptOk := (BfsLen > 0) and (PathLen - 1 = BfsLen);
        end;
    end;
end;

{ Plain breadth first search over the same walls.  Not used for drawing: it exists so
  the A* answer can be compared with the only answer a unit cost grid can have. }
function TPathScene.ShortestSteps: Integer;
var
  Head, Tail, Cur, NX, NY, K, Idx: Integer;
  Dist: array of Integer;
begin
  SetLength(Dist, GW * GH);
  for Idx := 0 to High(Dist) do
    begin
      Dist[Idx] := -1;
      BFSeen[Idx] := False;
    end;
  Head := 0;
  Tail := 0;
  BFSQueue[0] := StartIdx;
  BFSeen[StartIdx] := True;
  Dist[StartIdx] := 0;
  Tail := 1;
  Result := -1;
  while Head < Tail do
    begin
      Cur := BFSQueue[Head];
      Inc(Head);
      if Cur = GoalIdx then
        begin
          Result := Dist[Cur];
          Break;
        end;
      NX := Cur mod GW;
      NY := Cur div GW;
      for K := 0 to 3 do
        begin
          if (NX + DX[K] < 0) or (NX + DX[K] > GW - 1) then
              Continue;
          if (NY + DY[K] < 0) or (NY + DY[K] > GH - 1) then
              Continue;
          Idx := (NY + DY[K]) * GW + NX + DX[K];
          if Wall[Idx] or BFSeen[Idx] then
              Continue;
          BFSeen[Idx] := True;
          Dist[Idx] := Dist[Cur] + 1;
          BFSQueue[Tail] := Idx;
          Inc(Tail);
        end;
    end;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TPathScene.DrawGrid(D: TDrawEngine; const Box: TDERect);
var
  X, Y, I: Integer;
  W, H, Cw, Ch, V, CXp, CYp: Single;
  Col: TDEColor;
  Cur, Ix: Integer;
  Grd: TDERect;
begin
  { One pixel inside: filling the box edge to edge buries the frame the cell draws. }
  Grd := RectV2(Box[0, 0] + 1, Box[0, 1] + 1, Box[1, 0] - 1, Box[1, 1] - 1);
  W := Grd[1, 0] - Grd[0, 0];
  H := Grd[1, 1] - Grd[0, 1];
  Cw := W / GW;
  Ch := H / GH;

  D.FillBox(Grd, C(0.03, 0.05, 0.08, 1.0));
  for Y := 0 to GH - 1 do
    for X := 0 to GW - 1 do
      begin
        I := Y * GW + X;
        if Wall[I] then
            Col := C(0.12, 0.14, 0.20, 1.0)
        else if State[I] = 2 then
          begin
            { Heat against the deepest closed cell, not against the mean: a mean
              saturates everything beyond it and the far end of a long search reads as
              one flat colour. }
            if MaxG > 0 then
                V := GScore[I] / MaxG
            else
                V := 0;
            Col := HeatColor(V);
          end
        else if State[I] = 1 then
            Col := C(1.0, 0.72, 0.22, 0.90)
        else
            Continue;
        D.FillBox(RectV2(Grd[0, 0] + X * Cw, Grd[0, 1] + Y * Ch,
          Grd[0, 0] + (X + 1) * Cw - 0.6, Grd[0, 1] + (Y + 1) * Ch - 0.6), Col);
      end;

  { The answer itself, walked back through the parent links. }
  if Found and (PathLen > 1) then
    begin
      Cur := GoalIdx;
      Ix := 0;
      while (Cur >= 0) and (Ix < GW * GH) do
        begin
          X := Cur mod GW;
          Y := Cur div GW;
          CXp := Grd[0, 0] + (X + 0.5) * Cw;
          CYp := Grd[0, 1] + (Y + 0.5) * Ch;
          if Parent[Cur] >= 0 then
            begin
              { A dark under-stroke first: the answer has to read over the pale yellow end
                of the heat ramp as well as over the cold teal near the start. }
              D.DrawLine(Vec2(Grd[0, 0] + (Parent[Cur] mod GW + 0.5) * Cw,
                Grd[0, 1] + (Parent[Cur] div GW + 0.5) * Ch), Vec2(CXp, CYp),
                C(0.02, 0.06, 0.06, 1.0), 5.2);
              D.DrawLine(Vec2(Grd[0, 0] + (Parent[Cur] mod GW + 0.5) * Cw,
                Grd[0, 1] + (Parent[Cur] div GW + 0.5) * Ch), Vec2(CXp, CYp),
                C(0.85, 1.0, 0.95, 1.0), 2.6);
            end;
          Cur := Parent[Cur];
          Inc(Ix);
        end;
    end;

  { Start and goal, one cell wide, so the corridor they sit in stays readable. }
  D.FillBox(RectV2(Grd[0, 0] + (StartIdx mod GW) * Cw + Cw * 0.18,
    Grd[0, 1] + (StartIdx div GW) * Ch + Ch * 0.18,
    Grd[0, 0] + (StartIdx mod GW + 1) * Cw - Cw * 0.18,
    Grd[0, 1] + (StartIdx div GW + 1) * Ch - Ch * 0.18), C(0.35, 0.95, 1.0, 1.0));
  D.FillBox(RectV2(Grd[0, 0] + (GoalIdx mod GW) * Cw + Cw * 0.18,
    Grd[0, 1] + (GoalIdx div GW) * Ch + Ch * 0.18,
    Grd[0, 0] + (GoalIdx mod GW + 1) * Cw - Cw * 0.18,
    Grd[0, 1] + (GoalIdx div GW + 1) * Ch - Ch * 0.18), C(1.0, 0.35, 0.65, 1.0));
end;
{ -------------------------------- the chart -------------------------------- }

procedure TPathScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B: Integer;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  { The bin span is the deepest cost the closed set reached, which for a unit cost grid
    is also the number of steps the search has taken; a mean would put every cell past
    1.6 of it into one bar. }
  MaxG := 0;
  for I := 0 to GW * GH - 1 do
      if (State[I] = 2) and (GScore[I] > MaxG) then
          MaxG := GScore[I];
  for I := 0 to BUCKETS - 1 do
      Hist[I] := 0;
  if MaxG > 0 then
    for I := 0 to GW * GH - 1 do
        if State[I] = 2 then
          begin
            B := Trunc(GScore[I] / (MaxG + 1) * BUCKETS);
            if B < 0 then
                B := 0;
            if B > BUCKETS - 1 then
                B := BUCKETS - 1;
            Inc(Hist[B]);
          end;

  Diag := '';
  if FChart <> nil then
    begin
      for I := 0 to BUCKETS - 1 do
        begin
          { The axis carries the cost itself, so a reader can see where the frontier sat
            when the search stopped. }
          FChart.Data.SetNumber('g', I, (I + 0.5) / BUCKETS * (MaxG + 1));
          FChart.Data.SetNumber('closed', I, Hist[I]);
        end;
      FChart.Data.RowCount := BUCKETS;
      FChartRows := BUCKETS;
      FChart.ClearReferences;
      Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
      FChartOk := FChart.Render(D, Plot, ccmScreen);
      Inc(FChartRenders);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
      Diag := FChart.LastDiagnostics;
    end
  else
    begin
      FChartOk := False;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  Cap := Format('closed %d  /  open %d  /  path %d  /  deepest g %.0f', [ClosedCount,
    OpenCount, PathLen, MaxG]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('closed %d  /  open %d  /  path %d', [ClosedCount, OpenCount,
        PathLen]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  if OptOk then
      Cap := Format('A* returned %d steps, breadth first %d: the heuristic is admissible',
        [PathLen - 1, BfsLen])
  else if BfsRun then
      Cap := Format('A* returned %d steps, breadth first %d: they disagree', [PathLen -
        1, BfsLen])
  else
      Cap := 'the answer is checked against a breadth first search the moment it is found';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'A* vs breadth first: checked once per maze';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TPathScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '306 A STAR', 'A STAR ON A GRID',
    'a wavefront that refuses to search the half of the map it does not need');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE SEARCH',
    'closed cells cool to warm by cost, amber is the frontier, the bright line is the answer',
    'closed by cost, amber frontier, bright answer');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'COST DISTRIBUTION',
    'how the closed set is spread over path cost, in steps',
    'closed cells per cost, in steps');

  if (Box[1, 0] - Box[0, 0] < 60) or (Box[1, 1] - Box[0, 1] < 60) then
      Exit;
  D.FillBox(Box, C(0.010, 0.016, 0.030, 1));
end;

procedure TPathScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'GRID';
  Values[0] := Format('%dx%d', [GW, GH]);
  Notes[0] := Format('%d cells  /  %.2f of them walls', [GW * GH, FDensity]);
  Accents[0] := AccentColor;

  Labels[1] := 'EXPANDED';
  Values[1] := Format('%d', [Expanded]);
  Notes[1] := Format('%.3f ms  /  %.2f us a node', [TotalSearchMs, TotalSearchMs *
    1000 / Max(1, Expanded)]);
  Accents[1] := GreenColor;

  Labels[2] := 'PATH';
  Values[2] := Format('%d', [PathLen]);
  Notes[2] := Format('closed %d  /  open %d  /  cost %d', [ClosedCount, OpenCount,
    PathCost]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.0f page  /  %.1f chart  /  %.2f grid', [PageMs, ChartPaint
    + ChartFlush, DrawMs]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d cells  /  %.2f walls', [GW * GH, FDensity]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%.3f ms  /  %.1f us a node', [TotalSearchMs,
        TotalSearchMs * 1000 / Max(1, Expanded)]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('closed %d  /  open %d', [ClosedCount, OpenCount]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.0f page / %.1f chart', [PageMs, ChartPaint +
        ChartFlush]);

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

procedure TPathScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud, Note, Cap: string;
  T0: Double;
  NewW, NewH, Nodes: Integer;
  NewDensity: Single;
begin
  NewW := Round(ClampS(Ctx.LiveParam[0], GRID_MIN, GRID_MAX));
  NewH := Round(NewW * 0.65);
  if NewH < 16 then
      NewH := 16;
  if NewH > 35 then
      NewH := 35;
  NewDensity := ClampS(Ctx.LiveParam[1], WALL_MIN, WALL_MAX);
  FSpeed := ClampS(Ctx.LiveParam[2], EXPAND_MIN, EXPAND_MAX);

  { The source only ever rebuilt once, so none of the three sliders did anything after
    the first frame.  A parameter that changes the maze now rebuilds it. }
  if (NewW <> GW) or (NewH <> GH) then
    begin
      Allocate(NewW, NewH);
      FDensity := NewDensity;
      Reset;
    end
  else if Abs(NewDensity - FDensity) > 1E-6 then
    begin
      FDensity := NewDensity;
      Reset;
    end;

  if Found then
    begin
      Inc(HoldFrames);
      if HoldFrames > HOLD_FRAMES then
          Reset;
    end;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { A partial budget before the first frame of a maze, timed on its own line: the page
    would otherwise open on a start cell in a black grid. }
  T0 := PerfMs;
  Nodes := 0;
  if (Expanded = 0) and (not Found) then
    begin
      StepSearch(Round(FSpeed * WARM_FRACTION), Nodes);
      WarmNodes := Nodes;
      WarmMs := PerfMs - T0;
    end;

  T0 := PerfMs;
  Nodes := 0;
  StepSearch(Round(FSpeed), Nodes);
  StepMs := PerfMs - T0;
  TotalSearchMs := TotalSearchMs + StepMs;

  T0 := PerfMs;
  DrawGrid(D, Box);
  DrawMs := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  DrawFlush := PerfMs - T0;

  T0 := PerfMs;
  DrawHist(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  FrameMs := PageMs + WarmMs + StepMs + DrawMs + DrawFlush + ChartPaint +
    ChartFlush;

  Hud := Format('%dx%d  /  expanded %d  /  closed %d  /  open %d  /  path %d',
    [GW, GH, Expanded, ClosedCount, OpenCount, PathLen]);
  Cap := Hud;
  if not FitsText(D, Cap, 10, Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36) then
      Cap := Format('%dx%d  /  expanded %d  /  path %d', [GW, GH, Expanded, PathLen]);
  TextAt(D, Lay.StageCell[0, 0] + 18, Lay.StageCell[1, 1] - CAPTION_H + 8,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36, Cap, 10, InkColor);
  TextAt(D, Lay.StageCell[0, 0] + 18, Lay.StageCell[1, 1] - CAPTION_H + 28,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36,
    'the corridor is carved first, so a path always exists and the page never shows a failed search',
    9.5, MutedColor);

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d expanded, %d closed, path %d steps', [Expanded, ClosedCount,
        PathLen])
  else
      Note := Format('the heuristic is manhattan and the walls are carved: %d nodes '
        + 'expanded, %d closed, a %d step answer', [Expanded, ClosedCount, PathLen]);
  DrawFooter(D, Ctx, Note);
  D.Flush;
  CardTailMs := PerfMs - T0;

  Inc(Frames);
end;

procedure TPathScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TPathScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, OpenInList: Integer;
  Bad: Integer;
begin
  Ok := True;
  ALog.Add(Format('path:grid=%dx%d walls=%.2f expand=%.0f frames=%d', [GW, GH,
    FDensity, FSpeed, Frames]));
  ALog.Add(Format('path:nodes expanded=%d closed=%d open=%d path=%d cost=%d', [Expanded,
    ClosedCount, OpenCount, PathLen, PathCost]));  ALog.Add(Format('path:bfs=%d astar=%d agree=%s', [BfsLen, Max(0, PathLen - 1),
    BoolToStr(OptOk, True)]));
  ALog.Add(Format('path:time warm=%.3f (%.0f nodes, once per maze) search=%.3f over '
    + '%d nodes (%.2f us a node) step_last=%.3f grid=%.3f flush=%.3f frame=%.1f',
    [WarmMs, WarmNodes * 1.0, TotalSearchMs, Expanded, TotalSearchMs * 1000 /
    Max(1, Expanded), StepMs, DrawMs, DrawFlush, FrameMs]));
  ALog.Add(Format('path:stage page=%.2f chart=%.2f/%.2f cards=%.2f', [PageMs,
    ChartPaint, ChartFlush, CardTailMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  { A cell may be in the open list or the closed set, never both, and the two together
    can never exceed the grid. }
  OpenInList := 0;
  Bad := 0;
  for I := 0 to GW * GH - 1 do
    begin
      if State[I] = 1 then
          Inc(OpenInList);
      if (State[I] < 0) or (State[I] > 2) then
          Inc(Bad);
    end;
  ALog.Add(Format('path:sets open=%d/%d closed=%d bad_states=%d', [OpenInList,
    OpenCount, ClosedCount, Bad]));
  if OpenInList <> OpenCount then
    begin
      ALog.Add('path:fail the open list and the open set disagree');
      Ok := False;
    end;
  if Bad > 0 then
    begin
      ALog.Add('path:fail a cell has a state outside 0..2');
      Ok := False;
    end;

  if GW < GRID_MIN then
    begin
      ALog.Add('path:fail the grid was never sized');
      Ok := False;
    end;
  if Expanded <= 0 then
    begin
      ALog.Add('path:fail the search never expanded a node');
      Ok := False;
    end;
  if PathLen <= 1 then
    begin
      ALog.Add('path:fail no path was found inside the budget');
      Ok := False;
    end;
  if not BfsRun then
    begin
      ALog.Add('path:fail the answer was never checked against breadth first');
      Ok := False;
    end
  else if not OptOk then
    begin
      ALog.Add(Format('path:fail A* returned %d steps, breadth first %d', [PathLen - 1,
        BfsLen]));
      Ok := False;
    end;
  if PathCost <> PathLen - 1 then
    begin
      ALog.Add(Format('path:fail the path cost %d is not its length minus one (%d)',
        [PathCost, PathLen - 1]));
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('path:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('path:state=ok')
  else
      ALog.Add('path:state=fail');
  Result := Ok;
end;

function NewPathScene: TDemoScene;
begin
  Result := TPathScene.Create;
end;

end.
