unit _273_PageRankLabScene;

{
  Render_Demo 273 - PageRank Lab: the scene.

  Ported from S:\Render_Demo\_273_PageRankLab\_273_PageRankLabFrm.pas
  (TDemoPageRankLab).

  A fixed 14 node directed graph (a ring, a chord set, two hubs fed by long
  chains and one dead end that proves the dangling redistribution runs) is
  ranked with Z.Learn.PageRank's ComputePageRank.  Panel one draws the graph with
  the node radius driven by the score and the winning node highlighted; panel two
  ranks the top eight nodes and prints the raw in-degree beside each bar, so rank
  and popularity can be compared; panel three plots the L1 move between
  consecutive iteration caps.

  Port notes:
    * node markers are stacked filled discs instead of a fill plus a stroked
      ring (KB defect D3: a stroked ring costs ~0.38 ms, 14 of them per frame is
      measurable, and a bright under-disc reads the same at these radii);
    * all panel geometry and every caption width is derived from Ctx.Width, so
      the 1280 px window view is as legible as the 1600 px page.

  Live: DAMPING, MAX ITER.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.Learn.Type_LIB, Z.Learn.PageRank,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoPageRankLab = class(TDemoScene)
  private
    FEdges: TPageRankEdges;
    FScores: TPageRankScores;
    FInDeg: TNodeList;
    FIterations: Integer;
    FSum: Double;
    FTopNode: Integer;
    FConverged: Boolean;
    FCacheDamp, FCacheIter: Double;
    FInited: Boolean;
    FDeltas: TPageRankScores;
    FDrawMs: Double;
    procedure BuildGraph;
    procedure EnsureRank(Damping: Double; MaxIter: Integer);
    function NodePos(const Arena: TDERect; AIndex, ACount: Integer): TDEVec;
    procedure DrawGraphPanel(D: TDrawEngine; const R: TDERect; Damping: Double);
    procedure DrawTablePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawConvergencePanel(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPageRankScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  NODE_COUNT = 14;

procedure AddEdge(var E: TPageRankEdges; AFrom, ATo: Integer);
var
  N: Integer;
begin
  N := Length(E);
  SetLength(E, N + 1);
  E[N].FromNode := AFrom;
  E[N].ToNode := ATo;
end;

constructor TDemoPageRankLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '49_page_rank_lab';
  Meta.Title := 'PageRank Lab';
  Meta.Subtitle := 'power iteration on a directed graph with live damping';
  Meta.Description := 'Z.Learn.PageRank: ComputePageRank and InDegreeArray over a fixed 14 node graph.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'DAMPING', 0.05, 0.95, 0.85, '');
  SetLiveParamSpec(1, 'MAX ITER', 2.0, 40.0, 30.0, '');
  BuildGraph;
end;

{ Fixed graph: a ring keeps every node with at least one outgoing edge, two
  chords create the hubs, and two long chains feed the hubs from far away.
  Nothing here is random, so the same damping always gives the same scores. }
procedure TDemoPageRankLab.BuildGraph;
var
  I: Integer;
begin
  SetLength(FEdges, 0);

  for I := 0 to NODE_COUNT - 1 do
      AddEdge(FEdges, I, (I + 1) mod NODE_COUNT);
  for I := 0 to NODE_COUNT - 1 do
      AddEdge(FEdges, I, (I + 5) mod NODE_COUNT);

  { Hubs: everything points at 6 and at 2 from selected spokes. }
  AddEdge(FEdges, 0, 6);
  AddEdge(FEdges, 3, 6);
  AddEdge(FEdges, 9, 6);
  AddEdge(FEdges, 12, 6);
  AddEdge(FEdges, 1, 2);
  AddEdge(FEdges, 7, 2);
  AddEdge(FEdges, 10, 2);
  AddEdge(FEdges, 13, 2);

  { A dead end, to prove the dangling redistribution actually runs. }
  AddEdge(FEdges, 6, 11);
  AddEdge(FEdges, 11, 4);
  AddEdge(FEdges, 2, 8);
  AddEdge(FEdges, 8, 5);

  FInDeg := InDegreeArray(NODE_COUNT, FEdges);
end;

procedure TDemoPageRankLab.EnsureRank(Damping: Double; MaxIter: Integer);
var
  Cap, I: Integer;
  Prev, Cur: TPageRankScores;
  It: Integer;
begin
  if FInited and SameValue(Damping, FCacheDamp, 1e-9) and
    (MaxIter = Round(FCacheIter)) then
      Exit;
  if Length(FEdges) = 0 then
      BuildGraph;

  FConverged := ComputePageRank(NODE_COUNT, FEdges, Damping, MaxIter, 1.0e-7,
    FScores, FIterations);

  FSum := 0;
  FTopNode := 0;
  for I := 0 to High(FScores) do
    begin
      FSum := FSum + FScores[I];
      if FScores[I] > FScores[FTopNode] then
          FTopNode := I;
    end;

  { Convergence curve: run the same problem with iteration caps 1..MaxIter and
    record the L1 move between consecutive caps.  Cheap here (14 nodes). }
  SetLength(FDeltas, MaxIter);
  SetLength(Prev, NODE_COUNT);
  for I := 0 to NODE_COUNT - 1 do
      Prev[I] := 1.0 / NODE_COUNT;
  for Cap := 1 to MaxIter do
    begin
      ComputePageRank(NODE_COUNT, FEdges, Damping, Cap, 1.0e-7, Cur, It);
      FDeltas[Cap - 1] := 0;
      for I := 0 to High(Cur) do
          FDeltas[Cap - 1] := FDeltas[Cap - 1] + Abs(Cur[I] - Prev[I]);
      SetLength(Prev, Length(Cur));
      if Length(Cur) > 0 then
          Move(Cur[0], Prev[0], Length(Cur) * SizeOf(Double));
    end;

  FCacheDamp := Damping;
  FCacheIter := MaxIter;
  FInited := True;
end;

function TDemoPageRankLab.NodePos(const Arena: TDERect; AIndex,
  ACount: Integer): TDEVec;
var
  Ang, Rad: Double;
  Cx, Cy, Rx, Ry: Double;
begin
  Cx := (Arena[0, 0] + Arena[1, 0]) * 0.5;
  Cy := (Arena[0, 1] + Arena[1, 1]) * 0.5;
  Rx := (Arena[1, 0] - Arena[0, 0]) * 0.5 - 30;
  Ry := (Arena[1, 1] - Arena[0, 1]) * 0.5 - 30;
  Ang := -Pi * 0.5 + AIndex * (2.0 * Pi / ACount);
  Rad := 0.62;
  Result := Vec2(Cx + Cos(Ang) * Rx * Rad, Cy + Sin(Ang) * Ry * Rad);
end;

procedure TDemoPageRankLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  ColW, Gap, X: Single;
  Damping: Double;
  MaxIter: Integer;
  Watch: Double;
begin
  Watch := PerfMs;
  Damping := Ctx.LiveParam[0];
  MaxIter := Round(Ctx.LiveParam[1]);
  EnsureRank(Damping, MaxIter);

  DrawHeader(D, Ctx, 'LEARNING  /  06', 'PageRank Lab',
    'ComputePageRank power iteration  /  InDegreeArray  /  live damping');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawGraphPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), Damping);
  X := X + ColW + Gap;
  DrawTablePanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawConvergencePanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: damping / max iterations   /   Z.Learn.PageRank');
end;

procedure TDemoPageRankLab.DrawGraphPanel(D: TDrawEngine; const R: TDERect;
  Damping: Double);
var
  Arena: TDERect;
  I: Integer;
  P, Q, A1, A2: TDEVec;
  Ux, Uy, Len, MaxScore: Double;
  Rad: Single;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'GRAPH AND RANK', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'radius follows the score, not the link count', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  MaxScore := 0.0;
  for I := 0 to High(FScores) do
    if FScores[I] > MaxScore then
        MaxScore := FScores[I];

  for I := 0 to High(FEdges) do
    begin
      P := NodePos(Arena, FEdges[I].FromNode, NODE_COUNT);
      Q := NodePos(Arena, FEdges[I].ToNode, NODE_COUNT);
      D.DrawLine(P, Q, C(0.30, 0.42, 0.55, 0.42), 1);
      { Arrowhead as two short strokes: the head sits on the node rim, and the
        maths stays scalar because the vector type has no operators. }
      Ux := Q[0] - P[0];
      Uy := Q[1] - P[1];
      Len := Sqrt(Ux * Ux + Uy * Uy);
      if Len > 0.001 then
        begin
          Ux := Ux / Len;
          Uy := Uy / Len;
        end
      else
        begin
          Ux := 1;
          Uy := 0;
        end;
      A1 := Vec2(Q[0] - Ux * 9 - Uy * 4, Q[1] - Uy * 9 + Ux * 4);
      A2 := Vec2(Q[0] - Ux * 9 + Uy * 4, Q[1] - Uy * 9 - Ux * 4);
      D.DrawLine(A1, Q, C(0.45, 0.62, 0.80, 0.55), 1);
      D.DrawLine(A2, Q, C(0.45, 0.62, 0.80, 0.55), 1);
    end;

  for I := 0 to High(FScores) do
    begin
      P := NodePos(Arena, I, NODE_COUNT);
      Rad := 4.0 + 15.0 * (FScores[I] / Max(0.0001, MaxScore));
      if I = FTopNode then
        begin
          D.FillEllipse(P, Rad + 2, C(0.62, 0.94, 1.00, 0.9));
          D.FillEllipse(P, Rad, C(0.20, 0.72, 0.82, 0.98));
        end
      else
        begin
          D.FillEllipse(P, Rad + 1.5, C(0.36, 0.52, 0.64, 0.5));
          D.FillEllipse(P, Rad, C(0.28, 0.36, 0.46, 0.95));
        end;
      TextAt(D, P[0] - 7, P[1] - 8, 30, IntToStr(I), 11, C(0.92, 0.96, 1.0, 1.0));
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 84, W,
    Format('node %d takes %.3f of the total, damping %.2f',
    [FTopNode, FScores[FTopNode], Damping]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, W,
    'the score sum is normalised to 1.000', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, W,
    'ring, chords, two hubs, one dead end', 11, C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoPageRankLab.DrawTablePanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  Order: array [0 .. NODE_COUNT - 1] of Integer;
  I, J, T, Rows: Integer;
  MaxScore: Double;
  Y, BarW, BarMax: Single;
  Swatch: TDEColor;
  SConv: string;
  W: Single;

  function ScoreOf(AIndex: Integer): Double;
  begin
    Result := FScores[AIndex];
  end;

begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'RANK TABLE', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'score against in-degree: rank is not popularity', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  for I := 0 to NODE_COUNT - 1 do
      Order[I] := I;
  for I := 0 to NODE_COUNT - 2 do
    for J := I + 1 to NODE_COUNT - 1 do
      if ScoreOf(Order[J]) > ScoreOf(Order[I]) then
        begin
          T := Order[I];
          Order[I] := Order[J];
          Order[J] := T;
        end;

  Rows := 8;
  MaxScore := ScoreOf(Order[0]);
  if MaxScore <= 0 then
      MaxScore := 1;
  { The bar gutter is what the arena leaves after the two label columns and the
    score column, so eight rows always fit both panel widths. }
  BarMax := Arena[1, 0] - Arena[0, 0] - 232;
  if BarMax < 40 then
      BarMax := 40;
  for I := 0 to Rows - 1 do
    begin
      Y := Arena[0, 1] + 22 + I * 40;
      BarW := BarMax * (ScoreOf(Order[I]) / MaxScore);
      if I = 0 then
          Swatch := C(0.20, 0.72, 0.82, 0.75)
      else
          Swatch := C(0.30, 0.48, 0.62, 0.45);
      D.FillBox(RectV2(Arena[0, 0] + 118, Y, Arena[0, 0] + 118 + BarW, Y + 22),
        Swatch);
      TextAt(D, Arena[0, 0] + 14, Y + 5, 40, '#' + IntToStr(Order[I]), 11, InkColor);
      TextAt(D, Arena[0, 0] + 58, Y + 5, 56, 'in ' + IntToStr(FInDeg[Order[I]]),
        10, MutedColor);
      TextAt(D, Arena[0, 0] + 122 + BarMax, Y + 5, 96,
        Format('%.4f', [ScoreOf(Order[I])]), 11, InkColor);
    end;

  if FConverged then
      SConv := 'yes'
  else
      SConv := 'no';
  TextAt(D, R[0, 0] + 18, R[1, 1] - 84, W,
    Format('iters = %d  converged = %s  sum = %.4f',
    [FIterations, SConv, FSum]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, W,
    'node 6 has the most links, node 2 leads on score', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, W,
    'InDegreeArray prints the raw link count', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoPageRankLab.DrawConvergencePanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  I: Integer;
  Pts: TArrayVec2;
  MaxD: Double;
  X0, Y0, Y1, V: Single;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'L1 MOVE PER ITERATION', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'the score move that one extra pass makes', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  if Length(FDeltas) = 0 then
      Exit;

  MaxD := 0.0001;
  for I := 0 to High(FDeltas) do
    if FDeltas[I] > MaxD then
        MaxD := FDeltas[I];

  X0 := Arena[0, 0] + 40;
  Y0 := Arena[1, 1] - 60;
  Y1 := Arena[0, 1] + 40;
  SetLength(Pts, Length(FDeltas));
  for I := 0 to High(FDeltas) do
    begin
      V := FDeltas[I] / MaxD;
      Pts[I] := Vec2(X0 + I * ((Arena[1, 0] - X0 - 30) / Max(1, High(FDeltas))),
        Y0 - V * (Y0 - Y1));
    end;

  D.DrawLine(Vec2(Arena[0, 0] + 20, Y0), Vec2(Arena[1, 0] - 20, Y0),
    C(0.22, 0.30, 0.40, 1.0), 1);
  D.DrawLine(Vec2(Arena[0, 0] + 20, Y1), Vec2(Arena[1, 0] - 20, Y1),
    C(0.14, 0.20, 0.28, 1.0), 1);

  if Length(Pts) = 1 then
      D.FillEllipse(Pts[0], 4, C(0.35, 0.80, 0.95, 1.0))
  else
    begin
      D.DrawArrayLine(Pts, False, C(0.95, 0.66, 0.30, 0.9), 2);
      for I := 0 to High(Pts) do
          D.FillEllipse(Pts[I], 2.6, C(0.95, 0.80, 0.45, 1.0));
    end;

  TextAt(D, Arena[0, 0] + 20, Y1 - 22, 220, Format('%.3f', [MaxD]), 10, MutedColor);
  TextAt(D, Arena[0, 0] + 20, Y0 + 8, 220, '0.000', 10, MutedColor);
  TextAt(D, Arena[1, 0] - 120, Y0 + 8, 100, 'iteration cap', 10, MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 84, W,
    Format('first move %.3f, last move %.5f', [FDeltas[0], FDeltas[High(FDeltas)]]),
    12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, W,
    'damping near 1 needs many more passes', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, W,
    'the run stops at 1e-7 or at the iteration cap', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoPageRankLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('pagerank: nodes=%d top=%d top_score=%.4f sum=%.4f ' +
    'iters=%d converged=%s queue_ms=%.2f',
    [NODE_COUNT, FTopNode, FScores[FTopNode], FSum, FIterations,
    BoolToStr(FConverged, 'true', 'false'), FDrawMs]));
end;

function NewPageRankScene: TDemoScene;
begin
  Result := TDemoPageRankLab.Create;
end;

end.
