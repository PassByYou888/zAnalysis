unit _205_Learn_SVMKernelLab_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 205: SVM kernel lab.

  The data are two concentric rings.  A linear SVM can only cut the plane with
  one straight line, while an RBF SVM can close a boundary around the inner
  ring.  The demo renders both decision surfaces on the same scale and reports
  training accuracy and support-vector counts.

  All model training uses Z.Learn.SVM; drawing uses the shared TLearnCanvas
  wrapper so the final image is a static DrawEngine raster.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn, Z.Learn.SVM,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TSVMPoint = record
    X, Y: Double;
    Label_: Integer;
  end;

  TSVMPoints = array of TSVMPoint;

  TSVMKernelResult = record
    Linear: TDecisionFunction;
    RBF: TDecisionFunction;
    LinearAccuracy: Double;
    RBFAccuracy: Double;
    LinearSV: Integer;
    RBFSV: Integer;
    ModelOK: Boolean;
  end;

function GenerateRingPoints(const Count, Seed: Integer): TSVMPoints;
function TrainKernelModels(const Points: TSVMPoints;
  out Model: TSVMKernelResult): Boolean;
procedure RenderSVMKernelLab(const Points: TSVMPoints;
  const Model: TSVMKernelResult; const C: TLearnCanvas;
  const Width, Height: Integer);
function BuildSVMKernelReport(const Points: TSVMPoints;
  const Model: TSVMKernelResult): string;

implementation

const
  DATA_MIN = -2.2;
  DATA_MAX = 2.2;
  GRID_SIZE = 48;
  LEFT_X = 24;
  LEFT_Y = 94;
  PANEL_W = 300;
  PANEL_H = 390;
  PLOT_OFFSET_X = 16;
  PLOT_OFFSET_Y = 34;
  PLOT_W = 268;
  PLOT_H = 326;

function GenerateRingPoints(const Count, Seed: Integer): TSVMPoints;
var
  I: Integer;
  Angle, Radius, JitterX, JitterY: Double;
begin
  RandSeed := Seed;
  SetLength(Result, Count);
  for I := 0 to Count - 1 do
    begin
      { Alternate the radius, not the angle, so the classes form two closed
        rings and cannot be separated by a single straight line. }
      Angle := 2 * Pi * I / Count;
      if Odd(I) then
          Radius := 1.55
      else
          Radius := 0.65;
      JitterX := 0.035 * (Random - 0.5);
      JitterY := 0.035 * (Random - 0.5);
      Result[I].X := Radius * Cos(Angle) + JitterX;
      Result[I].Y := Radius * Sin(Angle) + JitterY;
      if Odd(I) then
          Result[I].Label_ := -1
      else
          Result[I].Label_ := 1;
    end;
end;

function PredictLabel(const Func: TDecisionFunction;
  const X, Y: Double): Integer;
var
  Sample: TLVec;
begin
  Sample := LVec(2, 0);
  Sample[0] := X;
  Sample[1] := Y;
  if PredictSVM(Func, Sample) >= 0 then
      Result := 1
  else
      Result := -1;
end;

function TrainingAccuracy(const Points: TSVMPoints;
  const Func: TDecisionFunction): Double;
var
  I, Correct: Integer;
begin
  Correct := 0;
  for I := 0 to Length(Points) - 1 do
    if PredictLabel(Func, Points[I].X, Points[I].Y) = Points[I].Label_ then
        Inc(Correct);
  if Length(Points) = 0 then
      Result := 0
  else
      Result := Correct / Length(Points);
end;

function TrainKernelModels(const Points: TSVMPoints;
  out Model: TSVMKernelResult): Boolean;
var
  Samples: TSamples;
  Labels: TLabels;
  I: Integer;
begin
  Result := False;
  Model.LinearAccuracy := 0;
  Model.RBFAccuracy := 0;
  Model.LinearSV := 0;
  Model.RBFSV := 0;
  Model.ModelOK := False;
  if Length(Points) < 4 then
      Exit;

  SetLength(Samples, Length(Points));
  SetLength(Labels, Length(Points));
  for I := 0 to Length(Points) - 1 do
    begin
      SetLength(Samples[I], 2);
      Samples[I][0] := Points[I].X;
      Samples[I][1] := Points[I].Y;
      Labels[I] := Points[I].Label_;
    end;

  Model.Linear := TrainSVM_C(Samples, Labels, 10.0, 1.0, ktLinear);
  Model.RBF := TrainSVM_C(Samples, Labels, 10.0, 2.0, ktRBF);
  Model.LinearSV := Length(Model.Linear.BasisVectors);
  Model.RBFSV := Length(Model.RBF.BasisVectors);
  Model.LinearAccuracy := TrainingAccuracy(Points, Model.Linear);
  Model.RBFAccuracy := TrainingAccuracy(Points, Model.RBF);
  Model.ModelOK := (Model.LinearSV > 0) and (Model.RBFSV > 0) and
    (Model.LinearAccuracy >= 0.45) and (Model.RBFAccuracy >= 0.95);
  Result := Model.ModelOK;
end;

function PlotX(const Value, BaseX: Double): Double;
begin
  Result := BaseX + PLOT_OFFSET_X +
    (Value - DATA_MIN) / (DATA_MAX - DATA_MIN) * PLOT_W;
end;

function PlotY(const Value, BaseY: Double): Double;
begin
  Result := BaseY + PLOT_OFFSET_Y +
    (DATA_MAX - Value) / (DATA_MAX - DATA_MIN) * PLOT_H;
end;

function DecisionColor(const Score: Double): TRColor;
var
  T: Double;
  R, G, B: Integer;
begin
  { Tanh keeps the colour scale bounded even when the SVM decision value is
    large.  Positive values tend green, negative values tend blue. }
  T := Tanh(Score * 0.75);
  if T >= 0 then
    begin
      R := Round(30 + 25 * T);
      G := Round(58 + 130 * T);
      B := Round(92 + 52 * T);
    end
  else
    begin
      T := -T;
      R := Round(30 + 24 * T);
      G := Round(58 + 46 * T);
      B := Round(92 + 112 * T);
    end;
  Result := RColor(R, G, B);
end;

procedure DrawDecisionPanel(const Points: TSVMPoints;
  const Func: TDecisionFunction; const X, Y, W, H: Integer;
  const Title: string; const Accuracy: Double; const C: TLearnCanvas);
var
  GX, GY, I: Integer;
  Sample: TLVec;
  CellW, CellH, PX, PY, Score, Radius: Double;
begin
  { The panel background and border are queued first.  The heatmap is drawn
    as a grid of solid cells because the raster API has no gradient primitive. }
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X, Y, X + W, Y, VDemoAxis, False);
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  C.LineF(X + W, Y, X + W, Y + H, VDemoAxis, False);
  C.DrawText(Title, X + 12, Y + 10, 13, VDemoText);
  C.DrawText(Format('accuracy %.1f%%', [Accuracy * 100]), X + W - 94, Y + 11,
    10, VDemoGreen);

  CellW := PLOT_W / GRID_SIZE;
  CellH := PLOT_H / GRID_SIZE;
  Sample := LVec(2, 0);
  for GY := 0 to GRID_SIZE - 1 do
    for GX := 0 to GRID_SIZE - 1 do
      begin
        Sample[0] := DATA_MIN + (GX + 0.5) / GRID_SIZE * (DATA_MAX - DATA_MIN);
        Sample[1] := DATA_MAX - (GY + 0.5) / GRID_SIZE * (DATA_MAX - DATA_MIN);
        Score := PredictSVM(Func, Sample);
        C.FillRect(X + PLOT_OFFSET_X + GX * CellW,
          Y + PLOT_OFFSET_Y + GY * CellH,
          X + PLOT_OFFSET_X + (GX + 1) * CellW + 0.5,
          Y + PLOT_OFFSET_Y + (GY + 1) * CellH + 0.5,
          DecisionColor(Score));
      end;

  { Scatter after the heatmap so points remain legible on top of the surface. }
  for I := 0 to Length(Points) - 1 do
    begin
      PX := PlotX(Points[I].X, X);
      PY := PlotY(Points[I].Y, Y);
      if Points[I].Label_ > 0 then
          Radius := 3.2
      else
          Radius := 2.6;
      C.FillCircle(Vec2(PX, PY), Radius + 1.2, RColor(9, 13, 20));
      if Points[I].Label_ > 0 then
          C.FillCircle(Vec2(PX, PY), Radius, VDemoGreen)
      else
          C.FillCircle(Vec2(PX, PY), Radius, VDemoBlue);
    end;

  C.LineF(X + PLOT_OFFSET_X, Y + PLOT_OFFSET_Y,
    X + PLOT_OFFSET_X, Y + PLOT_OFFSET_Y + PLOT_H,
    VDemoAxis, False);
  C.LineF(X + PLOT_OFFSET_X, Y + PLOT_OFFSET_Y + PLOT_H,
    X + PLOT_OFFSET_X + PLOT_W, Y + PLOT_OFFSET_Y + PLOT_H,
    VDemoAxis, False);

  { The heatmap is qualitative; omit numeric x-axis labels so they cannot
    collide with the two-class legend at this compact panel width. }

  { Use short labels with colour dots.  The previous full sentences collided at
    this panel width and produced "CLASS +1CLASS -1" in the screenshot. }
  C.FillCircle(Vec2(X + 16, Y + H - 14), 4, VDemoGreen);
  C.DrawText('CLASS +1', X + 25, Y + H - 19, 9, VDemoGreen);
  C.FillCircle(Vec2(X + W div 2 + 8, Y + H - 14), 4, VDemoBlue);
  C.DrawText('CLASS -1', X + W div 2 + 17, Y + H - 19, 9, VDemoBlue);
end;

procedure RenderSVMKernelLab(const Points: TSVMPoints;
  const Model: TSVMKernelResult; const C: TLearnCanvas;
  const Width, Height: Integer);
var
  RightX: Integer;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'SVM kernel lab - the boundary is a choice, not a fact',
    Format('160 points, C=10.0, gamma=2.0; linear %.1f%% vs RBF %.1f%%',
    [Model.LinearAccuracy * 100, Model.RBFAccuracy * 100]),
    'Concentric rings: no straight line separates the classes.', VDemoAmber);

  RightX := LEFT_X + PANEL_W + 20;
  DrawDecisionPanel(Points, Model.Linear, LEFT_X, LEFT_Y, PANEL_W, PANEL_H,
    'LINEAR KERNEL', Model.LinearAccuracy, C);
  DrawDecisionPanel(Points, Model.RBF, RightX, LEFT_Y, PANEL_W, PANEL_H,
    'RBF KERNEL', Model.RBFAccuracy, C);

  DrawVInfoPanel(C, 664, LEFT_Y, 252, PANEL_H,
    'The kernel defines the shape of the boundary.',
    'Linear: text, sparse features, high-dimensional data that is already separable.',
    'RBF: geometry, image patches, sensor readings, non-linear class boundaries.',
    'Linear underfits the rings; RBF can overfit when gamma is too large.',
    VDemoAmber);

  DrawVKpiRow(C, 24, 500, 892, 92,
    ['LINEAR ACC', 'RBF ACC', 'LINEAR SVs', 'RBF SVs'],
    [Format('%.1f%%', [Model.LinearAccuracy * 100]),
     Format('%.1f%%', [Model.RBFAccuracy * 100]),
     IntToStr(Model.LinearSV), IntToStr(Model.RBFSV)],
    ['training', 'training', 'of 160 points', 'of 160 points'], VDemoGreen);

  DrawVFooter(C,
    'RBF closes the ring; support vectors are the only points that define the boundary.');
end;

function BuildSVMKernelReport(const Points: TSVMPoints;
  const Model: TSVMKernelResult): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('SVM_KERNEL_LAB_SELFTEST');
    Lines.Add(Format('points=%d', [Length(Points)]));
    Lines.Add(Format('linear_sv=%d', [Model.LinearSV]));
    Lines.Add(Format('rbf_sv=%d', [Model.RBFSV]));
    Lines.Add(Format('linear_acc=%.4f', [Model.LinearAccuracy]));
    Lines.Add(Format('rbf_acc=%.4f', [Model.RBFAccuracy]));
    if Model.ModelOK then
        Lines.Add('TOTAL_FAIL=0')
    else
        Lines.Add('TOTAL_FAIL=1');
    Result := Lines.Text;
  finally
      Lines.Free;
  end;
end;

end.
