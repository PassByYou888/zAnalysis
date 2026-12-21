unit _269_SvmLabScene;

{
  Render_Demo 269 - SVM Classifier Lab: the scene.

  Ported from S:\Render_Demo\_269_SvmLab\_269_SvmLabFrm.pas (TDemoSvmLab).

  Three concentric ring classes (120 training samples, four labels deliberately
  flipped, 60 unseen held out samples) are fitted with Z.Learn.SVM's multiclass
  RBF classifier.  Panel one tints a 42 x 42 grid by predicting every cell, panel
  two is the confusion matrix with precision and recall, panel three sweeps gamma
  at the current C and plots train against held out accuracy - the
  generalisation gap is the vertical distance between the two curves.

  One deliberate correction: the source drew the sample dots at a fixed 95 px per
  world unit while the decision grid used the full arena, so the dots did not sit
  on the cells that predicted them.  Here the dot scale is derived from the grid,
  so a dot's colour and the tint behind it agree - which is the whole point of
  the panel.

  Live parameters: C, GAMMA.  A retrain only happens when one of them changes.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.Learn.Type_LIB, Z.Learn.SVM,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoSvmLab = class(TDemoScene)
  private
    FSamples, FTestSamples: TLMatrix;
    FLabels, FTestLabels: TLabels;
    FClf: TMultiClassClassifier;
    FCacheC, FCacheG: Double;
    FCacheCs: Double;
    FAcc, FTestAcc: Double;
    FSweepTrain: array [0 .. 3] of Double;
    FSweepTest: array [0 .. 3] of Double;
    { Decision-map cache: 1764 predict calls per frame cost ~50 ms, but the
      answer only depends on the model, so it is computed once per retrain and
      then replayed as plain coloured cells. }
    FGrid: array [0 .. 41, 0 .. 41] of Integer;
    FInited, FSweepOk: Boolean;
    FDrawMs: Double;
    procedure BuildCloud;
    procedure EnsureModel(CValue, Gamma: Double);
    procedure DrawMapPanel(D: TDrawEngine; const R: TDERect; CValue, Gamma: Double);
    procedure DrawConfusionPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawSweepPanel(D: TDrawEngine; const R: TDERect; CValue: Double);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSvmLabScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;
  CLASS_COUNT = 3;
  PER_CLASS = 40;
  TEST_PER_CLASS = 20;
  SWEEP_GAMMA: array [0 .. 3] of Double = (0.10, 0.30, 0.60, 1.20);
  GRID = 42;
  WORLD_MIN = -1.32;
  WORLD_MAX = 1.32;

function LabHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 13)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

function LabClassColor(Id: Integer): TDEColor;
begin
  case Id mod 3 of
    0: Result := C(0.35, 0.78, 0.95, 1.0);
    1: Result := C(0.98, 0.66, 0.28, 1.0);
    else Result := C(0.55, 0.90, 0.50, 1.0);
  end;
end;

{ Three concentric rings: an inner disc, a middle band and an outer band with a
  real gap between them.  No straight line can separate them, so a small gamma
  cannot work at all and the sweep curve becomes meaningful instead of flat at
  one hundred percent. }
procedure LabRingRadius(K: Integer; var RMin, RMax: Double);
begin
  case K mod 3 of
    0:
      begin
        RMin := 0.00;
        RMax := 0.32;
      end;
    1:
      begin
        RMin := 0.45;
        RMax := 0.85;
      end;
    else
      begin
        RMin := 0.95;
        RMax := 1.25;
      end;
  end;
end;

procedure LabFillSet(var Samples: TLMatrix; var Labels: TLabels; Count,
  Salt: Integer);
var
  I, K, Idx: Integer;
  Angle, Radius, RMin, RMax, Inner: Double;
begin
  SetLength(Samples, CLASS_COUNT * Count);
  SetLength(Labels, CLASS_COUNT * Count);
  for K := 0 to CLASS_COUNT - 1 do
    for I := 0 to Count - 1 do
      begin
        Idx := K * Count + I;
        LabRingRadius(K, RMin, RMax);
        Angle := LabHash(Idx + Salt, 3 + Salt) * 2 * Pi;
        { Sqrt gives an area uniform fill inside each band, not a pile at the
          inner edge. }
        Inner := RMin * RMin;
        Radius := Sqrt(Inner + (RMax * RMax - Inner) * LabHash(Idx + Salt, 5 + Salt));
        SetLength(Samples[Idx], 2);
        Samples[Idx][0] := Cos(Angle) * Radius;
        Samples[Idx][1] := Sin(Angle) * Radius;
        Labels[Idx] := K;
      end;
end;

{ Accuracy of one model on one labelled set: a plain label comparison. }
function LabAccuracy(const Samples: TLMatrix; const Labels: TLabels;
  Clf: TMultiClassClassifier): Double;
var
  I, Hits: Integer;
begin
  Hits := 0;
  for I := 0 to High(Samples) do
    if PredictMultiClassSVM(Clf, Samples[I]) = Round(Labels[I]) then
        Inc(Hits);
  Result := Hits / Length(Samples);
end;

constructor TDemoSvmLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '45_svm_lab';
  Meta.Title := 'SVM Classifier Lab';
  Meta.Subtitle := 'three class RBF model, decision map, confusion matrix, gamma sweep';
  Meta.Description := 'Z.Learn.SVM: TrainMultiClassSVM, PredictMultiClassSVM and the effect of C and gamma.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'C', 0.2, 4.0, 1.6, '');
  SetLiveParamSpec(1, 'GAMMA', 0.05, 1.20, 0.45, '');
  BuildCloud;
end;

procedure TDemoSvmLab.BuildCloud;
const
  FLIP_AT: array [0 .. 3] of Integer = (12, 47, 81, 113);
var
  I: Integer;
begin
  LabFillSet(FSamples, FLabels, PER_CLASS, 0);
  LabFillSet(FTestSamples, FTestLabels, TEST_PER_CLASS, 900);

  { Four training labels are deliberately moved to a neighbour class.  A model
    with a wide kernel cannot fit them and pays on the training curve; a model
    with a narrow kernel memorises them and pays on the held out curve. }
  for I := 0 to High(FLIP_AT) do
      FLabels[FLIP_AT[I]] := (Round(FLabels[FLIP_AT[I]]) + 1) mod CLASS_COUNT;
end;

procedure TDemoSvmLab.EnsureModel(CValue, Gamma: Double);
var
  G, I, J: Integer;
  Sample: TLVec;
begin
  if FInited and (Abs(CValue - FCacheC) < 0.0001) and
    (Abs(Gamma - FCacheG) < 0.0001) then
      Exit;

  FClf := TrainMultiClassSVM(FSamples, FLabels, CValue, Gamma, ktRBF);
  FCacheC := CValue;
  FCacheG := Gamma;
  FAcc := LabAccuracy(FSamples, FLabels, FClf);
  FTestAcc := LabAccuracy(FTestSamples, FTestLabels, FClf);

  { One retrain per kernel width, then the same accuracy probe on train and on
    held out data: two curves make underfitting and overfitting visible at once.
    The sweep depends only on C, so dragging gamma alone reuses these four
    models instead of retraining seven of them. }
  if (not FSweepOk) or (Abs(CValue - FCacheCs) > 0.0001) then
    begin
      for G := 0 to 3 do
        begin
          FClf := TrainMultiClassSVM(FSamples, FLabels, CValue, SWEEP_GAMMA[G], ktRBF);
          FSweepTrain[G] := LabAccuracy(FSamples, FLabels, FClf);
          FSweepTest[G] := LabAccuracy(FTestSamples, FTestLabels, FClf);
        end;
      FSweepOk := True;
      FCacheCs := CValue;
    end;

  FClf := TrainMultiClassSVM(FSamples, FLabels, CValue, Gamma, ktRBF);
  FInited := True;

  { Fill the decision map once for this model.  Coordinates are world
    coordinates, independent of the pixel layout, so a window resize reuses the
    cache untouched. }
  SetLength(Sample, 2);
  for J := 0 to GRID - 1 do
    for I := 0 to GRID - 1 do
      begin
        Sample[0] := WORLD_MIN + (WORLD_MAX - WORLD_MIN) * (I + 0.5) / GRID;
        Sample[1] := WORLD_MAX - (WORLD_MAX - WORLD_MIN) * (J + 0.5) / GRID;
        FGrid[J, I] := PredictMultiClassSVM(FClf, Sample);
      end;
end;

procedure TDemoSvmLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  ColW, Gap, X, CValue, Gamma: Single;
  Watch: Double;
begin
  Watch := PerfMs;
  CValue := Ctx.LiveParam[0];
  Gamma := Ctx.LiveParam[1];
  EnsureModel(CValue, Gamma);

  DrawHeader(D, Ctx, 'LEARNING  /  03', 'SVM Classifier Lab',
    'TrainMultiClassSVM  /  PredictMultiClassSVM  /  C and gamma sensitivity');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawMapPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), CValue, Gamma);
  X := X + ColW + Gap;
  DrawConfusionPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawSweepPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92), CValue);

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: C / gamma   /   Z.Learn.SVM');
end;

procedure TDemoSvmLab.DrawMapPanel(D: TDrawEngine; const R: TDERect;
  CValue, Gamma: Double);
var
  Arena: TDERect;
  O: TDEVec;
  S, GX, GY, Cell: Single;
  I, J: Integer;
  P: TDEVec;
  Col: TDEColor;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'DECISION MAP', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'every cell is one PredictMultiClassSVM call', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  { The grid is centred inside the panel and its cell is capped at 10 px, so 42
    cells stay square-ish and the tint never spills over the border. }
  Cell := Min(Min(10, (Arena[1, 0] - Arena[0, 0] - 40) / GRID),
    (Arena[1, 1] - Arena[0, 1] - 40) / GRID);
  if Cell < 4 then
      Cell := 4;
  GX := Arena[0, 0] + (Arena[1, 0] - Arena[0, 0] - GRID * Cell) * 0.5;
  GY := Arena[0, 1] + (Arena[1, 1] - Arena[0, 1] - GRID * Cell) * 0.5;
  O := Vec2(GX + GRID * Cell * 0.5, GY + GRID * Cell * 0.5);
  { One scale for the grid and the dots: a dot and the cell it is predicted by
    have to agree, otherwise the panel lies. }
  S := GRID * Cell / (WORLD_MAX - WORLD_MIN);

  for J := 0 to GRID - 1 do
    for I := 0 to GRID - 1 do
      begin
        Col := LabClassColor(FGrid[J, I]);
        D.FillBox(RectV2(GX + I * Cell, GY + J * Cell, GX + I * Cell + Cell,
          GY + J * Cell + Cell), C(Col[0], Col[1], Col[2], 0.22));
      end;

  { Samples sit on top of the tint with their true label colour: a dot whose
    colour disagrees with the region behind it is one of the flipped labels.
    Filled discs only: a stroked ring costs 8-13 us per segment (KB D3) and 120
    rings per frame dominated the whole budget. }
  for I := 0 to High(FSamples) do
    begin
      P := Vec2(O[0] + FSamples[I][0] * S, O[1] - FSamples[I][1] * S);
      D.FillEllipse(P, 4.2, C(0.03, 0.05, 0.07, 0.9));
      D.FillEllipse(P, 3.0, LabClassColor(Round(FLabels[I])));
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    Format('C = %.2f   gamma = %.2f   train = %.1f %%', [CValue, Gamma, FAcc * 100]),
    12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    '120 samples on rings, 4 labels flipped', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 42, W,
    'small gamma = straight cuts, large = rings', 11, MutedColor);
end;

procedure TDemoSvmLab.DrawConfusionPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  Matrix: array [0 .. 2, 0 .. 2] of Integer;
  RowSum: array [0 .. 2] of Integer;
  ColSum: array [0 .. 2] of Integer;
  I, J, Pred, Hits, Total: Integer;
  CellW, CellH, X0, Y0: Single;
  MaxCell: Integer;
  A: Double;
  Col: TDEColor;
  Precision, Recall: Double;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'CONFUSION MATRIX', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'rows are truth, columns are the prediction', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  for I := 0 to 2 do
    begin
      for J := 0 to 2 do
          Matrix[I, J] := 0;
      RowSum[I] := 0;
      ColSum[I] := 0;
    end;
  Hits := 0;
  Total := 0;
  for I := 0 to High(FSamples) do
    begin
      Pred := PredictMultiClassSVM(FClf, FSamples[I]);
      if (Pred >= 0) and (Pred <= 2) then
        begin
          Inc(Matrix[Round(FLabels[I]), Pred]);
          Inc(RowSum[Round(FLabels[I])]);
          Inc(ColSum[Pred]);
        end;
      if Pred = Round(FLabels[I]) then
          Inc(Hits);
      Inc(Total);
    end;

  MaxCell := 1;
  for I := 0 to 2 do
    for J := 0 to 2 do
      if Matrix[I, J] > MaxCell then
          MaxCell := Matrix[I, J];

  { Cells and the label gutter are derived from the arena, so the 3 x 3 block
    fits a 364 px column as well as the 485 px page. }
  CellW := Min(108, (Arena[1, 0] - Arena[0, 0] - 130) / 3 - 6);
  CellH := Min(70, (Arena[1, 1] - Arena[0, 1] - 210) / 3 - 6);
  if CellW < 40 then
      CellW := 40;
  if CellH < 30 then
      CellH := 30;
  X0 := Arena[0, 0] + 96;
  Y0 := Arena[0, 1] + 52;

  for I := 0 to 2 do
    for J := 0 to 2 do
      begin
        A := Matrix[I, J] / MaxCell;
        if I = J then
            Col := C(0.30, 0.85, 0.55, 0.20 + 0.60 * A)
        else
            Col := C(0.95, 0.45, 0.40, 0.10 + 0.55 * A);
        D.FillBox(RectV2(X0 + J * (CellW + 6), Y0 + I * (CellH + 6),
          X0 + J * (CellW + 6) + CellW, Y0 + I * (CellH + 6) + CellH), Col);
        D.DrawBox(RectV2(X0 + J * (CellW + 6), Y0 + I * (CellH + 6),
          X0 + J * (CellW + 6) + CellW, Y0 + I * (CellH + 6) + CellH),
          C(0.28, 0.36, 0.46, 0.8), 1);
        TextCenter(D, RectV2(X0 + J * (CellW + 6), Y0 + I * (CellH + 6) + 12,
          X0 + J * (CellW + 6) + CellW, Y0 + I * (CellH + 6) + CellH - 6),
          Format('%d', [Matrix[I, J]]), 20, InkColor);
      end;

  for I := 0 to 2 do
    begin
      TextAt(D, Arena[0, 0] + 44, Y0 + I * (CellH + 6) + 20, 60,
        Format('class %d', [I]), 11, LabClassColor(I));
      TextAt(D, X0 + I * (CellW + 6) + 2, Y0 - 22, CellW, Format('pred %d', [I]),
        10, MutedColor);
    end;

  { Precision and recall per class, from the same matrix: the numbers a
    practitioner reads when the diagonal is not perfect. }
  for I := 0 to 2 do
    begin
      if ColSum[I] > 0 then
          Precision := Matrix[I, I] / ColSum[I]
      else
          Precision := 0;
      if RowSum[I] > 0 then
          Recall := Matrix[I, I] / RowSum[I]
      else
          Recall := 0;
      TextAt(D, Arena[0, 0] + 22, Y0 + 3 * (CellH + 6) + 20 + I * 20, W - 30,
        Format('class %d  precision %.0f %%  recall %.0f %%',
        [I, Precision * 100, Recall * 100]), 11, LabClassColor(I));
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, W,
    Format('accuracy = %d / %d = %.1f %%', [Hits, Total, FAcc * 100]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    'green diagonal = agreement, red = the error', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    '4 samples carry wrong labels, 100 % impossible', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, W,
    'recomputed from predictions, never from labels', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoSvmLab.DrawSweepPanel(D: TDrawEngine; const R: TDERect;
  CValue: Double);
var
  Arena: TDERect;
  I, BestTest: Integer;
  Train, Test: TArrayVec2;
  Y0, Y1, XStep: Single;
  Acc: Double;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'GAMMA SENSITIVITY', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'four retrains at fixed C: amber train, green held out', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  SetLength(Train, 4);
  SetLength(Test, 4);
  Y0 := Arena[1, 1] - 40;
  Y1 := Arena[0, 1] + 70;
  XStep := (Arena[1, 0] - Arena[0, 0] - 96) / 3;

  { Horizontal gridlines at 80, 90 and 100 percent.  The measured accuracies all
    live between 88 and 100 percent, so the axis starts at 70 instead of the
    source's 40: the same information fills the panel instead of hugging the top
    edge, and the generalisation gap stays readable. }
  D.DrawLine(Vec2(Arena[0, 0] + 24, Y0), Vec2(Arena[1, 0] - 24, Y0),
    C(0.22, 0.30, 0.40, 1.0), 1);
  for I := 0 to 2 do
    begin
      D.DrawLine(Vec2(Arena[0, 0] + 24, Y0 - (Y0 - Y1) * (I + 1) / 3),
        Vec2(Arena[1, 0] - 24, Y0 - (Y0 - Y1) * (I + 1) / 3),
        C(0.10, 0.14, 0.20, 1.0), 1);
      TextAt(D, Arena[0, 0] + 4, Y0 - (Y0 - Y1) * (I + 1) / 3 - 7, 24,
        Format('%d', [80 + I * 10]), 9, C(0.34, 0.42, 0.52, 1.0));
    end;

  { Both curves share one vertical scale from 70 % to 100 %: the vertical gap
    between them is the generalisation gap, readable at a glance. }
  for I := 0 to 3 do
    begin
      Acc := FSweepTrain[I];
      if Acc < 0.70 then
          Acc := 0.70;
      Train[I] := Vec2(Arena[0, 0] + 56 + I * XStep,
        Y0 - (Acc - 0.70) / 0.30 * (Y0 - Y1));
      Acc := FSweepTest[I];
      if Acc < 0.70 then
          Acc := 0.70;
      Test[I] := Vec2(Arena[0, 0] + 56 + I * XStep,
        Y0 - (Acc - 0.70) / 0.30 * (Y0 - Y1));
    end;

  D.DrawLine(Vec2(Arena[0, 0] + 24, Y0), Vec2(Arena[1, 0] - 24, Y0),
    C(0.22, 0.30, 0.40, 1.0), 1);
  D.DrawLine(Vec2(Arena[0, 0] + 24, Y1), Vec2(Arena[1, 0] - 24, Y1),
    C(0.14, 0.20, 0.28, 1.0), 1);

  D.DrawArrayLine(Train, False, C(0.98, 0.66, 0.28, 0.85), 2);
  D.DrawArrayLine(Test, False, C(0.40, 0.85, 0.55, 0.85), 2);

  BestTest := 0;
  for I := 0 to 3 do
    begin
      if FSweepTest[I] > FSweepTest[BestTest] then
          BestTest := I;
      D.FillEllipse(Train[I], 4, C(0.98, 0.66, 0.28, 1.0));
      D.FillEllipse(Test[I], 4, C(0.40, 0.85, 0.55, 1.0));
      { The two curves often share a value (one hundred percent twice, or two
        identical ninety-sevens), so the labels are split left and right of the
        marker instead of above and below: equal y no longer means overlap. }
      TextAt(D, Train[I][0] - 48, Train[I][1] - 8, 42,
        Format('%.0f', [FSweepTrain[I] * 100]), 10, InkColor);
      TextAt(D, Test[I][0] + 6, Test[I][1] - 8, 42,
        Format('%.0f', [FSweepTest[I] * 100]), 10, C(0.55, 0.90, 0.62, 1.0));
      TextAt(D, Train[I][0] - 20, Y0 + 10, 60, Format('%.2f', [SWEEP_GAMMA[I]]),
        10, MutedColor);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    Format('C = %.2f   held out accuracy = %.1f %%', [CValue, FTestAcc * 100]), 12,
    InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    Format('best gamma here = %.2f', [SWEEP_GAMMA[BestTest]]), 11, GreenColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 42, W,
    'gap between curves = generalisation gap', 11, MutedColor);
end;

procedure TDemoSvmLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('svmlab: train=%.1f test=%.1f c=%.2f gamma=%.2f queue_ms=%.2f',
    [FAcc * 100, FTestAcc * 100, FCacheC, FCacheG, FDrawMs]));
end;

function NewSvmLabScene: TDemoScene;
begin
  Result := TDemoSvmLab.Create;
end;

end.
