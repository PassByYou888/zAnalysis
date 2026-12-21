unit _211_Learn_SpectralClustering_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 211: Spectral clustering on two interleaving moons.

  A k-nearest-neighbour graph turns geometric proximity into edge weights.  The
  symmetric normalized Laplacian is then decomposed with Z.Learn's
  SMatrixEVD.  The first non-trivial eigenvectors form a new coordinate system
  in which the two moons become linearly separable, and KMeans finishes the
  labelling.

  The point of the demo is that the graph, not the raw coordinate distance,
  carries the cluster structure.  All drawing is routed through TLearnCanvas so
  the final image is a static TDrawEngine raster.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn, Z.Learn.KM,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TSpectralPoint = record
    X, Y: Double;
    TrueClass: Integer;
  end;

  TSpectralPoints = array of TSpectralPoint;

  TSpectralModel = record
    EigenValues: TLVec;
    EigenVectors: TLMatrix;
    Embedding: TLMatrix;
    Centers: TLMatrix;
    Labels: TLIVec;
    EdgeCount: Integer;
    Accuracy: Double;
    Lambda2: Double;
    Lambda3: Double;
    Stage: Integer;
    FitOK: Boolean;
  end;

function GenerateTwoMoons(const Count, Seed: Integer): TSpectralPoints;
function BuildSpectralModel(const Points: TSpectralPoints;
  out Model: TSpectralModel): Boolean;
procedure RenderSpectralClustering(const Points: TSpectralPoints;
  const Model: TSpectralModel; const C: TLearnCanvas;
  const Width, Height: Integer);
function BuildSpectralReport(const Points: TSpectralPoints;
  const Model: TSpectralModel): string;

implementation

const
  NEIGHBOUR_K = 30;
  GRAPH_SIGMA = 0.45;
  RAW_X_MIN = -1.45;
  RAW_X_MAX = 2.45;
  RAW_Y_MIN = -0.95;
  RAW_Y_MAX = 1.45;
  LEFT_PANEL_X = 20;
  LEFT_PANEL_Y = 100;
  LEFT_PANEL_W = 450;
  LEFT_PANEL_H = 430;
  RIGHT_PANEL_X = 470;
  RIGHT_PANEL_Y = 100;
  RIGHT_PANEL_W = 450;
  RIGHT_PANEL_H = 430;
  PLOT_LEFT = 52;
  { 44 px left no room for the lambda / accuracy captions, which used to be
    printed on top of the green cluster.  74 px opens a two-line caption band
    inside the panel frame; both panels move together to stay symmetric. }
  PLOT_TOP = 74;
  PLOT_RIGHT = 16;
  PLOT_BOTTOM = 42;

function GenerateTwoMoons(const Count, Seed: Integer): TSpectralPoints;
var
  I, Half: Integer;
  T, NoiseX, NoiseY: Double;
begin
  RandSeed := Seed;
  SetLength(Result, Count);
  Half := Count div 2;
  for I := 0 to Count - 1 do
    begin
      { The first moon opens upward and the second opens downward.  Their
        endpoints interleave, so a straight-line KMeans boundary cannot recover
        the two arcs. }
      if I < Half then
        begin
          T := Pi * I / Max(Half - 1, 1);
          Result[I].X := Cos(T);
          Result[I].Y := Sin(T);
          Result[I].TrueClass := 0;
        end
      else
        begin
          T := Pi * (I - Half) / Max(Count - Half - 1, 1);
          Result[I].X := 1 - Cos(T);
          Result[I].Y := 1 - Sin(T) - 0.55;
          Result[I].TrueClass := 1;
        end;
      NoiseX := 0.025 * (Random - 0.5);
      NoiseY := 0.025 * (Random - 0.5);
      Result[I].X := Result[I].X + NoiseX;
      Result[I].Y := Result[I].Y + NoiseY;
    end;
end;

procedure InsertNeighbour(const Index: Integer; const Distance: Double;
  var BestCount: Integer; var BestIndex: array of Integer;
  var BestDistance: array of Double);
var
  I, Limit: Integer;
begin
  { Keep a tiny sorted list of the K nearest neighbours.  BestCount is
    explicit because an all-1e30 array is not the same as an empty list. }
  if (BestCount >= Length(BestIndex)) and
     (Distance >= BestDistance[High(BestDistance)]) then
      Exit;
  Limit := Min(BestCount, High(BestIndex));
  I := Limit;
  while (I > 0) and (Distance < BestDistance[I - 1]) do
    begin
      if I <= High(BestIndex) then
        begin
          BestDistance[I] := BestDistance[I - 1];
          BestIndex[I] := BestIndex[I - 1];
        end;
      Dec(I);
    end;
  BestDistance[I] := Distance;
  BestIndex[I] := Index;
  if BestCount < Length(BestIndex) then
      Inc(BestCount);
end;

function BuildSpectralModel(const Points: TSpectralPoints;
  out Model: TSpectralModel): Boolean;
var
  N, I, J, EdgeSum, BestCount: Integer;
  D2, Sigma2: Double;
  W, L: TLMatrix;
  Degree, BestDistance: TLVec;
  BestIndex: array[0..NEIGHBOUR_K - 1] of Integer;
  A1, A2: Integer;
  KMSource: TKMFloat2DArray;
  KMCenters: TKMFloat2DArray;
  KMIndex: TKMIntegerArray;
begin
  Result := False;
  Model.FitOK := False;
  Model.Accuracy := 0;
  Model.Stage := 0;
  N := Length(Points);
  if N < 8 then
      Exit;

  try
  Model.Stage := 1;
  W := LMatrix(N, N);
  Degree := LVec(N);
  BestDistance := LVec(NEIGHBOUR_K);
  Sigma2 := 2 * Sqr(GRAPH_SIGMA);

  for I := 0 to N - 1 do
    begin
      Model.Stage := 100 + I;
      BestCount := 0;
      for J := 0 to NEIGHBOUR_K - 1 do
        begin
          BestIndex[J] := -1;
          BestDistance[J] := 1e30;
        end;
      for J := 0 to N - 1 do
        if J <> I then
          begin
            D2 := Sqr(Points[I].X - Points[J].X) + Sqr(Points[I].Y - Points[J].Y);
            InsertNeighbour(J, D2, BestCount, BestIndex, BestDistance);
          end;
      for J := 0 to BestCount - 1 do
        if BestIndex[J] >= 0 then
          begin
            D2 := Sqr(Points[I].X - Points[BestIndex[J]].X) +
              Sqr(Points[I].Y - Points[BestIndex[J]].Y);
            W[I, BestIndex[J]] := Exp(-D2 / Sigma2);
          end;
    end;

  { Symmetrise the directed kNN graph.  The maximum rule keeps the stronger
    edge and guarantees a real symmetric Laplacian for SMatrixEVD. }
  Model.Stage := 2;
  EdgeSum := 0;
  for I := 0 to N - 1 do
    for J := I + 1 to N - 1 do
      begin
        if W[I, J] > W[J, I] then
            W[J, I] := W[I, J]
        else
            W[I, J] := W[J, I];
        if W[I, J] > 0 then
            Inc(EdgeSum);
      end;

  for I := 0 to N - 1 do
    begin
      Degree[I] := 0;
      for J := 0 to N - 1 do
          Degree[I] := Degree[I] + W[I, J];
    end;

  Model.Stage := 3;
  L := LMatrix(N, N);
  for I := 0 to N - 1 do
    for J := 0 to N - 1 do
      if I = J then
        begin
          if Degree[I] > 0 then
              L[I, J] := 1
          else
              L[I, J] := 0;
        end
      else if Degree[I] > 0 then
          L[I, J] := -W[I, J] / Sqrt(Degree[I] * Degree[J])
      else
          L[I, J] := 0;

  Model.EigenValues := LVec(N);
  Model.EigenVectors := LMatrix(N, N);
  Model.Stage := 4;
  if not SMatrixEVD(L, N, 1, True, Model.EigenValues, Model.EigenVectors) then
      Exit;
  Model.Stage := 5;

  { The normalized Laplacian has a zero eigenvalue for every connected
    component.  The next two eigenvectors are the useful spectral coordinates. }
  Model.Lambda2 := Model.EigenValues[Min(1, N - 1)];
  Model.Lambda3 := Model.EigenValues[Min(2, N - 1)];

  Model.Embedding := LMatrix(N, 2);
  for I := 0 to N - 1 do
    begin
      Model.Embedding[I, 0] := Model.EigenVectors[I, Min(1, N - 1)];
      Model.Embedding[I, 1] := Model.EigenVectors[I, Min(2, N - 1)];
    end;

  Model.Centers := LMatrix(2, 2);
  Model.Labels := LIVec(N);
  Model.Stage := 6;
  SetLength(KMSource, N);
  for I := 0 to N - 1 do
    begin
      SetLength(KMSource[I], 1);
      KMSource[I][0] := Model.Embedding[I, 0];
    end;
  { For two clusters the Fiedler vector alone carries the bipartition.  Using
    both coordinates lets the arbitrary eigenvector scale dominate the distance
    metric and split a single moon.  KMeansCluster is the restart-aware
    Z.Learn k-means++ entry point. }
  if KMeansCluster(KMSource, 1, 2, 8, KMCenters, KMIndex) <> 1 then
      Exit;
  for I := 0 to 1 do
      Model.Centers[I, 0] := KMCenters[0][I];
  for I := 0 to N - 1 do
      Model.Labels[I] := KMIndex[I];
  { Fill the visualization-only second coordinate with the cluster mean so the
    right-hand panel can mark both centers. }
  for I := 0 to 1 do
    begin
      A1 := 0;
      D2 := 0;
      for J := 0 to N - 1 do
        if Model.Labels[J] = I then
          begin
            Inc(A1);
            D2 := D2 + Model.Embedding[J, 1];
          end;
      if A1 > 0 then
          Model.Centers[I, 1] := D2 / A1
      else
          Model.Centers[I, 1] := 0;
    end;
  Model.Stage := 7;

  A1 := 0;
  A2 := 0;
  for I := 0 to N - 1 do
    begin
      if Model.Labels[I] = Points[I].TrueClass then
          Inc(A1)
      else
          Inc(A2);
    end;
  { KMeans labels are arbitrary, so accept the better of the two mappings. }
  Model.Accuracy := Max(A1, A2) / N;
  Model.Stage := 8;
  Model.EdgeCount := EdgeSum;
  Model.FitOK := Model.Accuracy >= 0.85;
  Result := Model.FitOK;
  except
    on E: Exception do
      begin
        Model.FitOK := False;
        Result := False;
      end;
  end;
end;

function MapX(const X: Double; const Left, Width: Integer): Double;
begin
  Result := Left + (X - RAW_X_MIN) / (RAW_X_MAX - RAW_X_MIN) * Width;
end;

function MapY(const Y: Double; const Top, Height: Integer): Double;
begin
  Result := Top + (RAW_Y_MAX - Y) / (RAW_Y_MAX - RAW_Y_MIN) * Height;
end;

procedure DrawPanelFrame(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Caption: string);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.DrawText(Caption, X + 12, Y + 8, 10, VDemoText);
end;

procedure RenderSpectralClustering(const Points: TSpectralPoints;
  const Model: TSpectralModel; const C: TLearnCanvas;
  const Width, Height: Integer);
var
  I, J: Integer;
  PX, PY, QX, QY, MinU, MaxU, MinV, MaxV: Double;
  LeftPlotX, LeftPlotY, LeftPlotW, LeftPlotH: Integer;
  RightPlotX, RightPlotY, RightPlotW, RightPlotH: Integer;
  Caption: string;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Spectral clustering - the graph finds the shape',
    Format('points=%d  k=%d  edges=%d  accuracy=%.1f%%',
      [Length(Points), NEIGHBOUR_K, Model.EdgeCount, Model.Accuracy * 100]),
    'Normalized Laplacian Fiedler vector, then KMeans on the spectral embedding.',
    VDemoBlue);

  { Never index a partially built model: a failed build leaves the dynamic
    arrays empty and would otherwise raise an access violation in the GUI. }
  if (not Model.FitOK) or (Length(Model.Embedding) = 0) or
     (Length(Model.Labels) = 0) then
    begin
      DrawPanelFrame(C, LEFT_PANEL_X, LEFT_PANEL_Y + 40,
        Width - 2 * LEFT_PANEL_X, 220, 'MODEL STATUS');
      C.DrawText('Spectral model failed at stage ' + IntToStr(Model.Stage),
        LEFT_PANEL_X + 20, LEFT_PANEL_Y + 70, 12, VDemoRed);
      C.DrawText('Check the kNN graph and Laplacian diagnostics.',
        LEFT_PANEL_X + 20, LEFT_PANEL_Y + 96, 10, VDemoText);
      DrawVFooter(C, 'Spectral clustering: model build failed.');
      Exit;
    end;

  LeftPlotX := LEFT_PANEL_X + PLOT_LEFT;
  LeftPlotY := LEFT_PANEL_Y + PLOT_TOP;
  LeftPlotW := LEFT_PANEL_W - PLOT_LEFT - PLOT_RIGHT;
  LeftPlotH := LEFT_PANEL_H - PLOT_TOP - PLOT_BOTTOM;
  DrawPanelFrame(C, LEFT_PANEL_X, LEFT_PANEL_Y, LEFT_PANEL_W, LEFT_PANEL_H,
    'RAW DATA + kNN GRAPH');
  DrawVPlotGrid(C, LeftPlotX, LeftPlotY, LeftPlotW, LeftPlotH, 4, 4);
  DrawVAxisLabels(C, LeftPlotX, LeftPlotY, LeftPlotW, LeftPlotH,
    '-1.4', '2.4', '-0.9', '1.4');

  { Draw graph edges before points so circles stay readable. }
  for I := 0 to Length(Points) - 1 do
    for J := I + 1 to Length(Points) - 1 do
      if (Sqr(Points[I].X - Points[J].X) + Sqr(Points[I].Y - Points[J].Y) < 0.16) then
        begin
          PX := MapX(Points[I].X, LeftPlotX, LeftPlotW);
          PY := MapY(Points[I].Y, LeftPlotY, LeftPlotH);
          QX := MapX(Points[J].X, LeftPlotX, LeftPlotW);
          QY := MapY(Points[J].Y, LeftPlotY, LeftPlotH);
          C.LineF(PX, PY, QX, QY, RasterColor(98, 112, 138, 70));
        end;

  for I := 0 to Length(Points) - 1 do
    begin
      PX := MapX(Points[I].X, LeftPlotX, LeftPlotW);
      PY := MapY(Points[I].Y, LeftPlotY, LeftPlotH);
      if Points[I].TrueClass = 0 then
          C.FillCircle(Vec2(PX, PY), 3.2, VDemoBlue)
      else
          C.FillCircle(Vec2(PX, PY), 3.2, VDemoAmber);
    end;
  C.DrawText('blue = moon 0', LeftPlotX + 8, LeftPlotY + 8, 9, VDemoBlue);
  C.DrawText('amber = moon 1', LeftPlotX + 8, LeftPlotY + 24, 9, VDemoAmber);

  MinU := 1e30; MaxU := -1e30; MinV := 1e30; MaxV := -1e30;
  for I := 0 to Length(Points) - 1 do
    begin
      MinU := Min(MinU, Model.Embedding[I, 0]);
      MaxU := Max(MaxU, Model.Embedding[I, 0]);
      MinV := Min(MinV, Model.Embedding[I, 1]);
      MaxV := Max(MaxV, Model.Embedding[I, 1]);
    end;
  if Abs(MaxU - MinU) < 1e-9 then
      MaxU := MinU + 1;
  if Abs(MaxV - MinV) < 1e-9 then
      MaxV := MinV + 1;
  MinU := MinU - 0.08 * (MaxU - MinU);
  MaxU := MaxU + 0.08 * (MaxU - MinU);
  MinV := MinV - 0.08 * (MaxV - MinV);
  MaxV := MaxV + 0.08 * (MaxV - MinV);

  RightPlotX := RIGHT_PANEL_X + PLOT_LEFT;
  RightPlotY := RIGHT_PANEL_Y + PLOT_TOP;
  RightPlotW := RIGHT_PANEL_W - PLOT_LEFT - PLOT_RIGHT;
  RightPlotH := RIGHT_PANEL_H - PLOT_TOP - PLOT_BOTTOM;
  DrawPanelFrame(C, RIGHT_PANEL_X, RIGHT_PANEL_Y, RIGHT_PANEL_W, RIGHT_PANEL_H,
    'SPECTRAL EMBEDDING (eigenvector 2 vs 3)');
  DrawVPlotGrid(C, RightPlotX, RightPlotY, RightPlotW, RightPlotH, 4, 4);
  DrawVAxisLabels(C, RightPlotX, RightPlotY, RightPlotW, RightPlotH,
    VFmtNum(MinU, 2), VFmtNum(MaxU, 2), VFmtNum(MinV, 2), VFmtNum(MaxV, 2));

  for I := 0 to Length(Points) - 1 do
    begin
      PX := RightPlotX + (Model.Embedding[I, 0] - MinU) / (MaxU - MinU) * RightPlotW;
      PY := RightPlotY + (MaxV - Model.Embedding[I, 1]) / (MaxV - MinV) * RightPlotH;
      if Model.Labels[I] = 0 then
          C.FillCircle(Vec2(PX, PY), 3.2, VDemoGreen)
      else
          C.FillCircle(Vec2(PX, PY), 3.2, VDemoRed);
    end;

  for I := 0 to 1 do
    begin
      PX := RightPlotX + (Model.Centers[I, 0] - MinU) / (MaxU - MinU) * RightPlotW;
      PY := RightPlotY + (MaxV - Model.Centers[I, 1]) / (MaxV - MinV) * RightPlotH;
      C.DrawCircle(Vec2(PX, PY), 11, VDemoText);
      C.DrawText(Format('C%d', [I]), PX + 13, PY - 7, 9, VDemoText);
    end;

  { Both captions live in the free band between the panel title and the plot,
    so no data point or centre marker can hide them. }
  C.DrawText(Format('lambda2=%.4f   lambda3=%.4f', [Model.Lambda2, Model.Lambda3]),
    RightPlotX + 8, RightPlotY - 34, 9, VDemoMuted);
  C.DrawText(Format('cluster accuracy vs truth: %.2f%%', [Model.Accuracy * 100]),
    RightPlotX + 8, RightPlotY - 18, 9, VDemoGreen);

  Caption := Format('The graph uses %d neighbours; KMeans runs on the Fiedler vector, the plot shows the first two.',
    [NEIGHBOUR_K]);
  DrawVKpiRow(C, 20, 548, 900, 92,
    ['POINTS', 'GRAPH EDGES', 'SPECTRAL GAP', 'CLUSTER ACCURACY'],
    [VFmtInt(Length(Points)), VFmtInt(Model.EdgeCount),
     VFmtNum(Model.Lambda2, 3), VFmtPct(Model.Accuracy, 1)],
    ['two interleaving moons', 'symmetric kNN graph',
     'lambda2 vs lambda3', 'truth labels used only for scoring'], VDemoBlue);
  C.DrawText(Caption, 24, 640, 8, VDemoMuted);
  DrawVFooter(C, 'Spectral clustering: graph Laplacian -> SMatrixEVD -> KMeans.');
end;

function BuildSpectralReport(const Points: TSpectralPoints;
  const Model: TSpectralModel): string;
var
  Lines: TStringList;
  FailCount, I: Integer;
  MinEigen: Double;
begin
  Lines := TStringList.Create;
  try
    FailCount := 0;
    if Length(Points) <> 160 then
        Inc(FailCount);
    if Model.EdgeCount <= Length(Points) then
        Inc(FailCount);
    if not Model.FitOK then
        Inc(FailCount);
    if Model.Accuracy < 0.85 then
        Inc(FailCount);

    if Length(Model.EigenValues) > 0 then
      begin
        MinEigen := Model.EigenValues[0];
        for I := 1 to High(Model.EigenValues) do
          if Model.EigenValues[I] < MinEigen then
              MinEigen := Model.EigenValues[I];
        if Abs(MinEigen) > 1e-6 then
            Inc(FailCount);
      end
    else
      MinEigen := 0;

    Lines.Add('SPECTRAL_CLUSTERING_SELFTEST');
    Lines.Add(Format('stage=%d', [Model.Stage]));
    Lines.Add(Format('points=%d', [Length(Points)]));
    Lines.Add(Format('neighbours=%d', [NEIGHBOUR_K]));
    Lines.Add(Format('edges=%d', [Model.EdgeCount]));
    Lines.Add(Format('min_eigenvalue=%.9f', [MinEigen]));
    Lines.Add(Format('lambda2=%.9f', [Model.Lambda2]));
    Lines.Add(Format('lambda3=%.9f', [Model.Lambda3]));
    Lines.Add(Format('cluster_accuracy=%.4f', [Model.Accuracy]));
    Lines.Add(Format('TOTAL_FAIL=%d', [FailCount]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
