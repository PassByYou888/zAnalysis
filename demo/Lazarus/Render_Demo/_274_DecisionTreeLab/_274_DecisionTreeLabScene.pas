unit _274_DecisionTreeLabScene;

{
  Render_Demo 274 - Decision Tree Lab: the scene.

  Ported from S:\Render_Demo\_274_DecisionTreeLab\_274_DecisionTreeLabFrm.pas
  (TDemoTreeLab).

  Three overlapping blobs of 50 points per class: 40 per class train the CART
  tree, 10 per class are held out.  Six points per class are pushed twice as far
  from their centre, so the leaves really do have to mix classes.

  Panel one renders the tree's own partition of the plane: a 440 x 440 grid where
  every pixel is one PredictClass call, shaded by class and rimmed where the
  neighbour disagrees, then blitted as a single raster.  Panel two stacks the
  eight largest leaves by class count and prints feature importance from the
  model's own impurity accounting.  Panel three shows the probe point's posterior
  bars and the exact threshold path Explain returns.

  Cost note: the region raster is 193 600 predictions, so it is rebuilt only when
  depth or min-leaf changes - never per frame.  The dots are filled discs (KB
  defect D3: stroked markers cost ~0.38 ms each and there are 120 of them).

  Live: MAX DEPTH, MIN LEAF.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.Learn.DecisionTree,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoTreeLab = class(TDemoScene)
  private
    FTree: TDecisionTree;
    FRas: TMRaster;
    FTrainX: TDoubleMatrix;
    FTrainY: TIntArray;
    FTestX: TDoubleMatrix;
    FTestY: TIntArray;
    FAccTrain, FAccTest: Double;
    FProbeX, FProbeY: Double;
    FProbeProbs: TDoubleArray;
    FProbePath: TIntArray;
    FProbeClass: Integer;
    FExplain: string;
    FLeafIdx: array of Integer;
    FLeafCount: array of Integer;
    FCacheDepth, FCacheLeaf: Integer;
    FInited: Boolean;
    FBuildMs, FDrawMs: Double;
    procedure BuildData;
    procedure EnsureModel(Depth, MinLeaf: Integer);
    procedure DrawRegionPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawLeafPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawExplainPanel(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewDecisionTreeScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  TREE_CLASSES = 3;
  TREE_PER_CLASS = 50;
  GRID_SIDE = 440;

function TreeHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 2654435761) xor (Int64(B) * 40503);
  H := (H xor (H shr 15)) * 2246822519;
  H := H xor (H shr 13);
  Result := (H and $FFFFFF) / $1000000;
end;

function TreeClassColor(AClass: Integer; AAlpha: Single): TDEColor;
begin
  case AClass of
    0: Result := C(0.96, 0.62, 0.30, AAlpha);
    1: Result := C(0.30, 0.72, 0.92, AAlpha);
    else Result := C(0.38, 0.84, 0.52, AAlpha);
  end;
end;

function TreeClassName(AIndex: Integer): string;
begin
  case AIndex of
    0: Result := 'ALPHA';
    1: Result := 'BETA';
    else Result := 'GAMMA';
  end;
end;

procedure TreeClassRGB(AClass: Integer; out R, G, B: Byte);
begin
  case AClass of
    0:
      begin
        R := 245;
        G := 158;
        B := 76;
      end;
    1:
      begin
        R := 76;
        G := 184;
        B := 235;
      end;
    2:
      begin
        R := 97;
        G := 214;
        B := 133;
      end;
    else
      begin
        R := 128;
        G := 128;
        B := 128;
      end;
  end;
end;

constructor TDemoTreeLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '50_decision_tree_lab';
  Meta.Title := 'Decision Tree Lab';
  Meta.Subtitle := 'a CART tree that can explain every split it makes';
  Meta.Description := 'Z.Learn.DecisionTree: Fit, Predict with posteriors and path, Explain, Nodes, FeatureImportance.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'MAX DEPTH', 1.0, 8.0, 4.0, '');
  SetLiveParamSpec(1, 'MIN LEAF', 4.0, 40.0, 12.0, '');
end;

destructor TDemoTreeLab.Destroy;
begin
  FreeAndNil(FTree);
  FreeAndNil(FRas);
  inherited Destroy;
end;

{ Layout: three overlapping blobs in the unit square, 50 points per class.
  40 of each class are training data, 10 are held out.  Six points per class are
  pushed twice as far from their centre, so the leaves really have to mix
  classes instead of returning a perfect partition. }
procedure TDemoTreeLab.BuildData;
const
  CX: array [0 .. 2] of Double = (0.28, 0.72, 0.50);
  CY: array [0 .. 2] of Double = (0.28, 0.30, 0.76);
var
  Cls, I, TrainN, TestN: Integer;
  Ang, Rad, R1: Double;
  Px, Py: Double;
begin
  SetLength(FTrainX, TREE_CLASSES * 40);
  SetLength(FTrainY, TREE_CLASSES * 40);
  SetLength(FTestX, TREE_CLASSES * 10);
  SetLength(FTestY, TREE_CLASSES * 10);
  TrainN := 0;
  TestN := 0;
  for Cls := 0 to TREE_CLASSES - 1 do
    for I := 0 to TREE_PER_CLASS - 1 do
      begin
        Ang := 2 * Pi * TreeHash(I, 101 + Cls);
        R1 := 0.055 + 0.115 * Sqrt(TreeHash(I, 211 + Cls));
        if I mod 9 = 3 then
            R1 := R1 * 2.1;
        Px := Min(0.985, Max(0.015, CX[Cls] + Cos(Ang) * R1));
        Py := Min(0.985, Max(0.015, CY[Cls] + Sin(Ang) * R1 * 0.92));
        if I < 40 then
          begin
            SetLength(FTrainX[TrainN], 2);
            FTrainX[TrainN][0] := Px;
            FTrainX[TrainN][1] := Py;
            FTrainY[TrainN] := Cls;
            Inc(TrainN);
          end
        else
          begin
            SetLength(FTestX[TestN], 2);
            FTestX[TestN][0] := Px;
            FTestX[TestN][1] := Py;
            FTestY[TestN] := Cls;
            Inc(TestN);
          end;
      end;
  SetLength(FTrainX, TrainN);
  SetLength(FTrainY, TrainN);
  SetLength(FTestX, TestN);
  SetLength(FTestY, TestN);
end;

procedure TDemoTreeLab.EnsureModel(Depth, MinLeaf: Integer);
var
  Cfg: TDecisionTreeConfig;
  Names: array [0 .. 1] of string;
  I, Px, Py, Cls, Pred, Hits: Integer;
  R, G, B, CR, CG, CB: Byte;
  Delta: Integer;
  Row: TDoubleArray;
  Grid: array of Integer;
  N: TDecisionTreeNode;
  NodesArr: TDecisionNodeArray;
  TmpI, TmpC: Integer;
  Watch: Double;
begin
  if FInited and (Depth = FCacheDepth) and (MinLeaf = FCacheLeaf) then
      Exit;

  Watch := PerfMs;
  if Length(FTrainX) = 0 then
      BuildData;

  Names[0] := 'x1';
  Names[1] := 'x2';
  Cfg := DefaultDecisionTreeConfig;
  Cfg.MaxDepth := Depth;
  Cfg.MinSamplesLeaf := MinLeaf;
  Cfg.MinGain := 0.004;

  FreeAndNil(FTree);
  FTree := TDecisionTree.Create(Cfg, Names, TREE_CLASSES);
  FTree.Fit(FTrainX, FTrainY);

  Hits := 0;
  for I := 0 to High(FTrainX) do
    if FTree.PredictClass(FTrainX[I]) = FTrainY[I] then
        Inc(Hits);
  FAccTrain := Hits / Max(1, Length(FTrainX));

  Hits := 0;
  for I := 0 to High(FTestX) do
    if FTree.PredictClass(FTestX[I]) = FTestY[I] then
        Inc(Hits);
  FAccTest := Hits / Max(1, Length(FTestX));

  { Region raster: every pixel is one PredictClass call, so the shading is the
    model's own partition of the plane, including the cells that mix classes. }
  SetLength(Grid, GRID_SIDE * GRID_SIDE);
  SetLength(Row, 2);
  for Py := 0 to GRID_SIDE - 1 do
    for Px := 0 to GRID_SIDE - 1 do
      begin
        Row[0] := (Px + 0.5) / GRID_SIDE;
        Row[1] := 1.0 - (Py + 0.5) / GRID_SIDE;
        Grid[Py * GRID_SIDE + Px] := FTree.PredictClass(Row);
      end;

  FreeAndNil(FRas);
  FRas := TMRaster.Create;
  FRas.SetSize(GRID_SIDE, GRID_SIDE, RColor(9, 13, 19, 255));
  for Py := 0 to GRID_SIDE - 1 do
    for Px := 0 to GRID_SIDE - 1 do
      begin
        Cls := Grid[Py * GRID_SIDE + Px];
        TreeClassRGB(Cls, CR, CG, CB);
        R := Byte(Round(9 * 0.72 + CR * 0.28));
        G := Byte(Round(13 * 0.72 + CG * 0.28));
        B := Byte(Round(19 * 0.72 + CB * 0.28));
        Delta := 0;
        if Px > 0 then
          if Grid[Py * GRID_SIDE + Px - 1] <> Cls then
              Delta := 1;
        if Px < GRID_SIDE - 1 then
          if Grid[Py * GRID_SIDE + Px + 1] <> Cls then
              Delta := 1;
        if Py > 0 then
          if Grid[(Py - 1) * GRID_SIDE + Px] <> Cls then
              Delta := 1;
        if Py < GRID_SIDE - 1 then
          if Grid[(Py + 1) * GRID_SIDE + Px] <> Cls then
              Delta := 1;
        if Delta = 1 then
          begin
            R := Byte(Min(255, CR * 2 div 3 + 80));
            G := Byte(Min(255, CG * 2 div 3 + 80));
            B := Byte(Min(255, CB * 2 div 3 + 80));
          end;
        FRas.Pixel[Px, Py] := RColor(R, G, B, 255);
      end;

  { Leaves, largest first, for the mix panel. }
  SetLength(FLeafIdx, 0);
  SetLength(FLeafCount, 0);
  NodesArr := FTree.Nodes;
  for I := 0 to High(NodesArr) do
    begin
      N := NodesArr[I];
      if N.Feature < 0 then
        begin
          SetLength(FLeafIdx, Length(FLeafIdx) + 1);
          FLeafIdx[High(FLeafIdx)] := I;
          SetLength(FLeafCount, Length(FLeafCount) + 1);
          FLeafCount[High(FLeafCount)] := N.SampleCount;
        end;
    end;
  for I := 0 to High(FLeafIdx) - 1 do
    for Py := I + 1 to High(FLeafIdx) do
      if FLeafCount[Py] > FLeafCount[I] then
        begin
          TmpI := FLeafIdx[I];
          FLeafIdx[I] := FLeafIdx[Py];
          FLeafIdx[Py] := TmpI;
          TmpC := FLeafCount[I];
          FLeafCount[I] := FLeafCount[Py];
          FLeafCount[Py] := TmpC;
        end;

  { The probe sits in the overlap between class 1 and class 2, so its path is
    interesting even when the tree is shallow. }
  FProbeX := 0.46;
  FProbeY := 0.42;
  Row[0] := FProbeX;
  Row[1] := FProbeY;
  FProbeClass := FTree.Predict(Row, FProbeProbs, FProbePath);
  FExplain := FTree.Explain(Row, ['ALPHA', 'BETA', 'GAMMA']);

  FCacheDepth := Depth;
  FCacheLeaf := MinLeaf;
  FInited := True;
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoTreeLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  ColW, Gap, X: Single;
  Depth, MinLeaf: Integer;
  Watch: Double;
begin
  Watch := PerfMs;
  Depth := Round(Ctx.LiveParam[0]);
  MinLeaf := Round(Ctx.LiveParam[1]);
  EnsureModel(Depth, MinLeaf);

  DrawHeader(D, Ctx, 'LEARNING  /  07', 'Decision Tree Lab',
    'Gini gain splits  /  depth and leaf limits  /  threshold path explanation');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawRegionPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawLeafPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawExplainPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: max depth / min samples per leaf   /   Z.Learn.DecisionTree');
end;

procedure TDemoTreeLab.DrawRegionPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  PicSrc, PicDst: TDERect;
  I: Integer;
  P: TDEVec;
  M, X0, Y0: Single;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'DECISION REGIONS', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'shading is a 440 x 440 prediction grid', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  M := Min(Arena[1, 0] - Arena[0, 0] - 40, Arena[1, 1] - Arena[0, 1] - 40);
  X0 := (Arena[0, 0] + Arena[1, 0]) * 0.5 - M * 0.5;
  Y0 := (Arena[0, 1] + Arena[1, 1]) * 0.5 - M * 0.5;

  PicSrc := RectV2(0, 0, GRID_SIDE, GRID_SIDE);
  PicDst := RectV2(X0, Y0, X0 + M, Y0 + M);
  if FRas <> nil then
      D.DrawPicture(FRas, PicSrc, PicDst, 1.0);
  D.DrawBox(PicDst, C(0.28, 0.40, 0.54, 0.9), 1);

  for I := 0 to High(FTrainX) do
    begin
      P := Vec2(X0 + FTrainX[I][0] * M, Y0 + (1.0 - FTrainX[I][1]) * M);
      D.FillEllipse(P, 2.6, TreeClassColor(FTrainY[I], 0.95));
    end;

  { Probe: a four armed white cross, drawn as four thin strokes so it reads as a
    target without a stroked circle. }
  P := Vec2(X0 + FProbeX * M, Y0 + (1.0 - FProbeY) * M);
  D.FillEllipse(P, 6, C(0.05, 0.07, 0.09, 0.75));
  D.DrawLine(Vec2(P[0] - 11, P[1]), Vec2(P[0] - 4, P[1]), C(1.0, 1.0, 1.0, 0.9), 1);
  D.DrawLine(Vec2(P[0] + 4, P[1]), Vec2(P[0] + 11, P[1]), C(1.0, 1.0, 1.0, 0.9), 1);
  D.DrawLine(Vec2(P[0], P[1] - 11), Vec2(P[0], P[1] - 4), C(1.0, 1.0, 1.0, 0.9), 1);
  D.DrawLine(Vec2(P[0], P[1] + 4), Vec2(P[0], P[1] + 11), C(1.0, 1.0, 1.0, 0.9), 1);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 84, W,
    Format('train %.1f %%   held out %.1f %%   %d leaves',
    [FAccTrain * 100, FAccTest * 100, FTree.LeafCount]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, W,
    'white cross is the probe explained at right', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, W,
    'bright rims = neighbour disagreement', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTreeLab.DrawLeafPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  I, J, Cls, Total, SegW: Integer;
  N: TDecisionTreeNode;
  NodesArr: TDecisionNodeArray;
  X, Y, BarW, BarMax, Acc: Single;
  MaxLeaf: Integer;
  Imp: TDoubleArray;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'LEAF MIX', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'eight largest leaves, stacked by class count', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  MaxLeaf := 1;
  for I := 0 to High(FLeafCount) do
    if FLeafCount[I] > MaxLeaf then
        MaxLeaf := FLeafCount[I];

  { Bar gutter: arena width minus the two numeric columns on the right. }
  BarMax := Min(250.0, Arena[1, 0] - Arena[0, 0] - 190);
  if BarMax < 40 then
      BarMax := 40;

  NodesArr := FTree.Nodes;
  for I := 0 to Min(7, High(FLeafIdx)) do
    begin
      N := NodesArr[FLeafIdx[I]];
      Total := N.SampleCount;
      Y := Arena[0, 1] + 18 + I * 34;
      X := Arena[0, 0] + 22;
      BarW := BarMax * (Total / MaxLeaf);
      SegW := 0;
      for Cls := 0 to TREE_CLASSES - 1 do
        if Total > 0 then
          begin
            SegW := Round(BarW * N.Counts[Cls] / Total);
            if SegW > 0 then
                D.FillBox(RectV2(X, Y, X + SegW, Y + 20), TreeClassColor(Cls, 0.80));
            X := X + SegW;
          end;
      TextAt(D, Arena[0, 0] + 30 + BarMax, Y + 4, 70, 'n=' + IntToStr(Total), 11,
        InkColor);
      Acc := 0;
      for Cls := 0 to TREE_CLASSES - 1 do
        if (Total > 0) and (N.Counts[Cls] / Total > Acc) then
            Acc := N.Counts[Cls] / Total;
      TextAt(D, Arena[0, 0] + 104 + BarMax, Y + 4, 70, Format('%.0f%%', [Acc * 100]),
        10, MutedColor);
    end;

  { Feature importance, straight from the model's impurity accounting. }
  Imp := FTree.FeatureImportance;
  TextAt(D, Arena[0, 0] + 22, Arena[1, 1] - 112, W, 'FEATURE IMPORTANCE', 12, InkColor);
  for J := 0 to Min(1, High(Imp)) do
    begin
      Y := Arena[1, 1] - 86 + J * 30;
      if Imp[J] > 0 then
          D.FillBox(RectV2(Arena[0, 0] + 92, Y, Arena[0, 0] + 92 + BarMax * Imp[J],
            Y + 18), C(0.45, 0.62, 0.80, 0.60));
      TextAt(D, Arena[0, 0] + 22, Y + 3, 60, 'x' + IntToStr(J + 1), 11, InkColor);
      TextAt(D, Arena[0, 0] + 100 + BarMax, Y + 3, 70, Format('%.2f', [Imp[J]]), 11,
        InkColor);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, W,
    Format('nodes %d  leaves %d  depth %d  classes %d',
    [FTree.NodeCount, FTree.LeafCount, FTree.TreeDepth, FTree.ClassCount]), 12,
    InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, W,
    'min-leaf stops splits that leave a leaf too small', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTreeLab.DrawExplainPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  I, L: Integer;
  Y: Single;
  S, Line: string;
  PathLines: TStringList;
  BarW, BarMax, WrapCols: Single;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'WHY THIS POINT', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'posterior bars plus the threshold path', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  TextAt(D, Arena[0, 0] + 22, Arena[0, 1] + 16, W - 8,
    Format('probe (%.2f, %.2f) -> %s', [FProbeX, FProbeY, TreeClassName(FProbeClass)]),
    12, InkColor);

  BarMax := Min(280.0, Arena[1, 0] - Arena[0, 0] - 190);
  if BarMax < 40 then
      BarMax := 40;
  for I := 0 to TREE_CLASSES - 1 do
    begin
      Y := Arena[0, 1] + 48 + I * 30;
      if I < Length(FProbeProbs) then
          BarW := BarMax * FProbeProbs[I]
      else
          BarW := 0;
      if BarW > 0 then
          D.FillBox(RectV2(Arena[0, 0] + 92, Y, Arena[0, 0] + 92 + BarW, Y + 18),
            TreeClassColor(I, 0.80));
      TextAt(D, Arena[0, 0] + 22, Y + 3, 70, TreeClassName(I), 11, InkColor);
      TextAt(D, Arena[0, 0] + 100 + BarMax, Y + 3, 60, Format('%.2f', [FProbeProbs[I]]),
        10, InkColor);
    end;

  D.DrawLine(Vec2(Arena[0, 0] + 22, Arena[0, 1] + 150),
    Vec2(Arena[1, 0] - 22, Arena[0, 1] + 150), C(0.20, 0.28, 0.38, 1), 1);

  { Explain returns one test per line.  The wrap column follows the arena width
    instead of the source's fixed 66 characters, which overflowed the narrow
    window column. }
  WrapCols := (Arena[1, 0] - Arena[0, 0] - 44) / 5.4;
  if WrapCols > 66 then
      WrapCols := 66;
  Y := Arena[0, 1] + 166;
  { TStringList instead of string.Split: one code path for FPC 3.2.2 and Delphi,
    and it normalises CR, LF and CRLF in Explain's output the same way. }
  PathLines := TStringList.Create;
  try
    PathLines.Text := FExplain;
    L := 0;
    for I := 0 to PathLines.Count - 1 do
      begin
        if L >= 9 then
            Break;
        Line := PathLines[I].Trim;
        if Line = '' then
            Continue;
        while (Length(Line) > 0) and (L < 9) do
          begin
            if Length(Line) > Round(WrapCols) then
              begin
                S := Copy(Line, 1, Round(WrapCols));
                Line := Copy(Line, Round(WrapCols) + 1, Length(Line));
              end
            else
              begin
                S := Line;
                Line := '';
              end;
            TextAt(D, Arena[0, 0] + 22, Y, W - 8, S, 10, C(0.72, 0.82, 0.92, 1.0));
            Y := Y + 22;
            Inc(L);
          end;
      end;
  finally
    PathLines.Free;
  end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, W,
    'each line is one threshold test that fired', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, W,
    'posteriors are leaf class counts, not calibrated', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTreeLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('tree: depth=%d leaf=%d nodes=%d leaves=%d train=%.1f ' +
    'test=%.1f build_ms=%.1f queue_ms=%.2f',
    [FCacheDepth, FCacheLeaf, FTree.NodeCount, FTree.LeafCount, FAccTrain * 100,
    FAccTest * 100, FBuildMs, FDrawMs]));
end;

function NewDecisionTreeScene: TDemoScene;
begin
  Result := TDemoTreeLab.Create;
end;

end.
