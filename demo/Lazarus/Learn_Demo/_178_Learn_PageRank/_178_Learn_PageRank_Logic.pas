unit _178_Learn_PageRank_Logic;

{
  Learn demo 178 - PageRank.  Lazarus/FPC port of the Delphi logic unit.

  Only the unit header changed: the scene calls the same Z.Learn API and the
  same LearnDemo compatibility names as the original, so the layout and the
  wording are identical and the two screenshots can be compared directly.

  Chart: influence graph on the left, ranking bars on the right, KPI row below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes, Z.Core, Z.Learn.Type_LIB,
  Z.MemoryRaster, LearnDemo.Canvas, LearnDemo.Compat, Z.Learn.PageRank;

const
  PR_CHART_WIDTH = 940;
  PR_CHART_HEIGHT = 680;
  PR_NODE_COUNT = 16;
  PR_TOP_COUNT = 8;

type
  TPageRankModel = record
    Names: array[0..PR_NODE_COUNT - 1] of string;
    Scores: TPageRankScores;
    InDegrees: TNodeList;
    TopIdx: TNodeList;
    TopScores: TPageRankScores;
    TopIn: TNodeList;
    Edges: TPageRankEdges;
    Iterations: Integer;
    TopShare: Double;
    OK: Boolean;
    Message: string;
  end;

function BuildPageRankModel(out Model: TPageRankModel): Boolean;
function BuildPageRankChart(const Model: TPageRankModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildPageRankReport(const Model: TPageRankModel): string;
function BuildPageRankInput(const Model: TPageRankModel): string;
{ Renders the demo page with no caller-supplied state.  The host calls this
  through OnBuild, so the displayed raster and the self test always use the
  same model construction. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Runs the checks and returns the report text.  No file is written here: the
  host owns every artifact so all names carry the executable prefix. }
function RunSelfTest: string;

implementation

procedure AddEdge(var Model: TPageRankModel; const A, B: Integer);
var
  N: Integer;
begin
  N := Length(Model.Edges);
  SetLength(Model.Edges, N + 1);
  Model.Edges[N].FromNode := A;
  Model.Edges[N].ToNode := B;
end;

procedure AddNames(out Model: TPageRankModel);
begin
  Model.Names[0] := 'Ada'; Model.Names[1] := 'Ben';
  Model.Names[2] := 'Cy'; Model.Names[3] := 'Dee';
  Model.Names[4] := 'Eli'; Model.Names[5] := 'Fay';
  Model.Names[6] := 'Gus'; Model.Names[7] := 'Hana';
  Model.Names[8] := 'Ivo'; Model.Names[9] := 'Jun';
  Model.Names[10] := 'Kai'; Model.Names[11] := 'Lena';
  Model.Names[12] := 'Mia'; Model.Names[13] := 'Noa';
  Model.Names[14] := 'Oli'; Model.Names[15] := 'Pia';
end;

procedure BuildEdges(var Model: TPageRankModel);
begin
  SetLength(Model.Edges, 0);
  AddEdge(Model, 0, 1); AddEdge(Model, 0, 2); AddEdge(Model, 0, 3);
  AddEdge(Model, 1, 2); AddEdge(Model, 1, 4);
  AddEdge(Model, 2, 0); AddEdge(Model, 2, 4); AddEdge(Model, 2, 5);
  AddEdge(Model, 3, 5); AddEdge(Model, 3, 6);
  AddEdge(Model, 4, 0); AddEdge(Model, 4, 6);
  AddEdge(Model, 5, 0); AddEdge(Model, 5, 7);
  AddEdge(Model, 6, 4); AddEdge(Model, 6, 7);
  AddEdge(Model, 7, 0); AddEdge(Model, 7, 8);
  AddEdge(Model, 8, 7); AddEdge(Model, 8, 9); AddEdge(Model, 8, 15);
  AddEdge(Model, 9, 8); AddEdge(Model, 9, 10); AddEdge(Model, 9, 15);
  AddEdge(Model, 10, 9); AddEdge(Model, 10, 11); AddEdge(Model, 10, 15);
  AddEdge(Model, 11, 10); AddEdge(Model, 11, 12); AddEdge(Model, 11, 15);
  AddEdge(Model, 12, 11); AddEdge(Model, 12, 13); AddEdge(Model, 12, 15);
  AddEdge(Model, 13, 12); AddEdge(Model, 13, 14); AddEdge(Model, 13, 15);
  AddEdge(Model, 14, 13); AddEdge(Model, 14, 0); AddEdge(Model, 14, 15);
  AddEdge(Model, 0, 14);
end;

function BuildPageRankModel(out Model: TPageRankModel): Boolean;
var
  I, J, Best: Integer;
  TmpI: Integer;
  TmpD: Double;
begin
  Model := Default(TPageRankModel);
  AddNames(Model);
  BuildEdges(Model);
  if not ComputePageRank(PR_NODE_COUNT, Model.Edges, 0.85, 80, 1.0E-9,
    Model.Scores, Model.Iterations) then
    begin
      Model.Message := 'pagerank failed';
      Exit(False);
    end;
  Model.InDegrees := InDegreeArray(PR_NODE_COUNT, Model.Edges);

  SetLength(Model.TopIdx, PR_NODE_COUNT);
  SetLength(Model.TopScores, PR_NODE_COUNT);
  SetLength(Model.TopIn, PR_NODE_COUNT);
  for I := 0 to PR_NODE_COUNT - 1 do
    begin
      Model.TopIdx[I] := I;
      Model.TopScores[I] := Model.Scores[I];
      Model.TopIn[I] := Model.InDegrees[I];
    end;
  { Selection sort is fine here: 16 nodes, and it keeps the ranking order
    explicit instead of hiding it behind a comparison callback. }
  for I := 0 to PR_NODE_COUNT - 2 do
    for J := I + 1 to PR_NODE_COUNT - 1 do
      if Model.TopScores[Model.TopIdx[J]] > Model.TopScores[Model.TopIdx[I]] then
        begin
          TmpI := Model.TopIdx[I];
          Model.TopIdx[I] := Model.TopIdx[J];
          Model.TopIdx[J] := TmpI;
        end;
  SetLength(Model.TopIdx, PR_TOP_COUNT);
  SetLength(Model.TopScores, PR_TOP_COUNT);
  SetLength(Model.TopIn, PR_TOP_COUNT);
  for I := 0 to PR_TOP_COUNT - 1 do
    begin
      Model.TopScores[I] := Model.Scores[Model.TopIdx[I]];
      Model.TopIn[I] := Model.InDegrees[Model.TopIdx[I]];
    end;
  Model.TopShare := 0;
  for I := 0 to PR_TOP_COUNT - 1 do
    Model.TopShare := Model.TopShare + Model.TopScores[I];
  Model.OK := Abs(Model.TopShare - 0.55) < 0.25;
  Result := Model.OK;
end;

function NodeX(const I, N: Integer): Double;
begin
  Result := 310 + 180 * Sin(2 * Pi * I / N);
end;

function NodeY(const I, N: Integer): Double;
begin
  Result := 295 - 145 * Cos(2 * Pi * I / N);
end;

function BuildPageRankChart(const Model: TPageRankModel;
  const Width, Height: Integer): TLearnCanvas;
var
  I, J, X1, Y1, X2, Y2, R, BarW, MaxBar: Integer;
  MinV, MaxV, PX, PY: Double;
  S: string;
begin
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'PageRank - importance is borrowed from important neighbours',
    Format('top node %s  |  %s of total rank in top %d  |  %d iterations',
      [Model.Names[Model.TopIdx[0]], FmtPct(Model.TopShare, 1), PR_TOP_COUNT,
       Model.Iterations]),
    'A link is a vote; a vote from a high-rank node counts more. Damping keeps the walk from looping forever.',
    DemoAccentBlue);

  Result.FillRect(20, 100, 600, 470, DemoPanel);
  Result.DrawText('INFLUENCE GRAPH  /  node size = PageRank, grey edges = links', 34, 108, 10, DemoText);
  { Edges first, so the node squares always sit on top of the link lines. }
  for I := 0 to High(Model.Edges) do
    begin
      X1 := Round(NodeX(Model.Edges[I].FromNode, PR_NODE_COUNT));
      Y1 := Round(NodeY(Model.Edges[I].FromNode, PR_NODE_COUNT));
      X2 := Round(NodeX(Model.Edges[I].ToNode, PR_NODE_COUNT));
      Y2 := Round(NodeY(Model.Edges[I].ToNode, PR_NODE_COUNT));
      Result.LineF(X1, Y1, X2, Y2, DemoGrid, False);
      Result.FillRect(X2 - 2, Y2 - 2, X2 + 2, Y2 + 2, DemoAxis);
    end;
  for I := 0 to PR_NODE_COUNT - 1 do
    begin
      X1 := Round(NodeX(I, PR_NODE_COUNT));
      Y1 := Round(NodeY(I, PR_NODE_COUNT));
      R := 4 + Round(12 * Model.Scores[I] / Max(Model.Scores[Model.TopIdx[0]], 1.0E-9));
      Result.FillRect(X1 - R, Y1 - R, X1 + R, Y1 + R, DemoAccentBlue);
      Result.DrawText(Model.Names[I], X1 - 10, Y1 + R + 2, 8, DemoText);
    end;
  Result.FillRect(20, 480, 600, 566, DemoPanel);
  Result.DrawText('WHY PAGERANK IS NOT A FOLLOWER COUNT', 34, 488, 9, DemoAccentAmber);
  Result.DrawText(Format('top node %s: PageRank %s   in-degree %d',
    [Model.Names[Model.TopIdx[0]], FmtPct(Model.Scores[Model.TopIdx[0]], 1),
     Model.InDegrees[Model.TopIdx[0]]]), 34, 506, 8, DemoText);
  Result.DrawText(Format('Pia: PageRank %s   in-degree %d   (no outbound links)',
    [FmtPct(Model.Scores[15], 1), Model.InDegrees[15]]), 34, 522, 8, DemoText);
  Result.DrawText('Pia collects links from low-authority nodes; Ada collects links from nodes that are themselves linked.',
    34, 542, 8, DemoMuted);

  Result.FillRect(620, 100, 920, 360, DemoPanel);
  Result.DrawText('TOP 8 BY PAGERANK', 636, 108, 10, DemoText);
  Result.DrawText('bar = PageRank, number = in-degree', 636, 126, 8, DemoMuted);
  MaxBar := 1;
  for I := 0 to PR_TOP_COUNT - 1 do
    MaxBar := Max(MaxBar, Round(Model.TopScores[I] * 1000));
  for I := 0 to PR_TOP_COUNT - 1 do
    begin
      Y1 := 146 + I * 24;
      Result.DrawText(Format('%d. %s', [I + 1, Model.Names[Model.TopIdx[I]]]),
        636, Y1, 9, DemoText);
      BarW := Round(140 * Model.TopScores[I] * 1000 / MaxBar);
      Result.FillRect(706, Y1 + 2, 706 + BarW, Y1 + 10, DemoAccentBlue);
      Result.DrawText(Format('%s  in=%d', [FmtPct(Model.TopScores[I], 1),
        Model.TopIn[I]]), 706 + BarW + 4, Y1, 8, DemoMuted);
    end;

  DrawInfoPanel(Result, 620, 368, 300, 198,
    'Popularity counts links; PageRank counts links from trusted nodes.',
    'Search, social influence, citations, fraud rings.',
    'Adjacency + damping + power iteration.',
    'Cliques self-inflate; add a trust seed.', DemoAccentBlue);

  DrawKpiRow(Result, 20, 580, 880, 62,
    ['ITERATIONS', 'TOP NODE SHARE', 'NODES', 'EDGES'],
    [IntToStr(Model.Iterations), FmtPct(Model.TopScores[0], 1),
     IntToStr(PR_NODE_COUNT), IntToStr(Length(Model.Edges))],
    ['to 1e-9', 'rank mass', 'people', 'directed links'],
    DemoAccentBlue);
  DrawDemoFooter(Result,
    'PageRank  |  power iteration, damping 0.85, dangling mass redistributed.');
end;

function BuildPageRankReport(const Model: TPageRankModel): string;
var
  I: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('PAGERANK REPORT');
    Lines.Add('---------------');
    Lines.Add(Format('nodes=%d edges=%d iterations=%d top_share=%.4f',
      [PR_NODE_COUNT, Length(Model.Edges), Model.Iterations, Model.TopShare]));
    for I := 0 to PR_NODE_COUNT - 1 do
      Lines.Add(Format('%d|%s|score=%.4f|in=%d',
        [I, Model.Names[I], Model.Scores[I], Model.InDegrees[I]]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildPageRankInput(const Model: TPageRankModel): string;
begin
  Result := Format('nodes=%d edges=%d damping=0.85',
    [PR_NODE_COUNT, Length(Model.Edges)]);
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TPageRankModel;
begin
  BuildPageRankModel(Model);
  Result := BuildPageRankChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Model: TPageRankModel;
  Lines: TStringList;
  Pass: Boolean;
  Sum: Double;
  I: Integer;
begin
  Pass := True;
  Lines := TStringList.Create;
  try
    BuildPageRankModel(Model);
    Sum := 0;
    for I := 0 to High(Model.Scores) do Sum := Sum + Model.Scores[I];
    Lines.Add('PAGERANK SELFTEST');
    Lines.Add('------------------');
    Lines.Add(Format('nodes=%d edges=%d', [PR_NODE_COUNT, Length(Model.Edges)]));
    Lines.Add(Format('iterations=%d', [Model.Iterations]));
    Lines.Add(Format('sum_scores=%.6f', [Sum]));
    Lines.Add(Format('top=%s score=%.4f', [Model.Names[Model.TopIdx[0]], Model.Scores[Model.TopIdx[0]]]));
    Lines.Add(Format('top_share=%.4f', [Model.TopShare]));

    { Rank mass must stay normalised, the iteration count must stay inside the
      published budget, and the well linked node must beat the sink node. }
    if Abs(Sum - 1) > 0.001 then Pass := False;
    if Model.Iterations < 5 then Pass := False;
    if Model.Iterations > 80 then Pass := False;
    if Model.Scores[Model.TopIdx[0]] < 0.08 then Pass := False;
    if Model.Scores[Model.TopIdx[0]] <= Model.Scores[15] then Pass := False;

    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
