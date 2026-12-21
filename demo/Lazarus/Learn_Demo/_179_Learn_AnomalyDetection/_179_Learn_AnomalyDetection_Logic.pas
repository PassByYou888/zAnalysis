unit _179_Learn_AnomalyDetection_Logic;

{ ------------------------------------------------------------------------------
  One-Class SVM novelty detection on a synthetic 2-D sensor cloud.

  The training set contains only normal operating points.  A One-Class SVM
  learns a boundary around that cloud; at prediction time the demo reports
  anomaly recall, normal false-alarm rate, precision/F1 and a continuous
  score AUC.  The continuous score is reconstructed from the public
  TOneClassSVMFunc fields because PredictOneClassSVM intentionally returns
  only the hard +1/-1 label.

  Lazarus/FPC port: the body is the Delphi original; only the mode directive,
  the unit names and the two record initialisations changed (FillChar over a
  record with managed fields is replaced by Default()).
  ------------------------------------------------------------------------------ }

{$MODE DELPHI}{$H+}

interface

uses
  LearnDemo.Canvas,
  SysUtils, Classes, Math,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM, Z.MemoryRaster, Z.Geometry2D;

type
  TDoubleArray = array of Double;
  TIntArray = array of Integer;

  TAnomalyPoint = record
    X, Y: Double;
    IsAnomaly: Integer;   // ground truth: 1 = abnormal, 0 = normal
    Predicted: Integer;   // 1 = model called it abnormal
    Score: Double;        // positive = inlier; negative = outlier
  end;

  TAnomalyArray = array of TAnomalyPoint;

  TAnomalyDataset = record
    Train: TAnomalyArray;       // normal-only fitting set
    Calibration: TAnomalyArray; // held-out normal points for rho calibration
    Test: TAnomalyArray;        // normal + abnormal evaluation set
  end;

  TAnomalyModel = record
    Func: TOneClassSVMFunc;
    Nu: Double;
    Gamma: Double;
    TrainCount: Integer;
    NormalTestCount: Integer;
    AnomalyTestCount: Integer;
    TP: Integer;
    TN: Integer;
    FP: Integer;
    FN: Integer;
    DetectionRate: Double;
    FalseAlarmRate: Double;
    Precision: Double;
    Recall: Double;
    F1: Double;
    Accuracy: Double;
    AUC: Double;
    Scores: TDoubleArray; // anomaly evidence = -decision score, higher = worse
    Labels: TIntArray;    // 1 = anomaly
    RocFPR: TDoubleArray;
    RocTPR: TDoubleArray;
    Summary: string;
  end;

const
  { The normal cloud is a filled disk; anomalies are generated outside its
    support with a small deliberate overlap so the task is not trivial. }
  NORMAL_TRAIN_COUNT = 240;
  NORMAL_CALIBRATION_COUNT = 60;
  NORMAL_TEST_COUNT = 200;
  ANOMALY_TEST_COUNT = 100;
  DEFAULT_NU = 0.05;
  DEFAULT_GAMMA = 0.60;

function GenerateAnomalyDataset(const Seed: Integer;
  out Dataset: TAnomalyDataset): Boolean;
function TrainAnomalyModel(const Dataset: TAnomalyDataset;
  const Nu, Gamma: Double; out Model: TAnomalyModel): Boolean;
function CalibrateBias(var Func: TOneClassSVMFunc;
  const Calibration: TAnomalyArray; const Nu: Double): Double;
function BuildAnomalyChart(const Dataset: TAnomalyDataset;
  const Model: TAnomalyModel; const Width, Height: Integer): TLearnCanvas;
{ Builds dataset and model, then renders the page.  The host calls this from
  OnBuild so the window shows the same model the self test validates. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function ClampD(const Value, Low, High: Double): Double;
begin
  if Value < Low then
      Result := Low
  else if Value > High then
      Result := High
  else
      Result := Value;
end;

function PointToSample(const P: TAnomalyPoint): TSample;
begin
  SetLength(Result, 2);
  Result[0] := P.X;
  Result[1] := P.Y;
end;

function GenerateNormalPoint(const RadiusMax: Double): TAnomalyPoint;
var
  R, A: Double;
begin
  { Uniform area sampling: taking sqrt(U) avoids concentrating points at the
    disk centre, which would make the one-class boundary artificially easy. }
  R := RadiusMax * Sqrt(TMT19937.Random);
  A := 2 * Pi * TMT19937.Random;
  Result.X := R * Cos(A);
  Result.Y := R * Sin(A);
  Result.IsAnomaly := 0;
  Result.Predicted := 0;
  Result.Score := 0;
end;

function GenerateAnomalyPoint: TAnomalyPoint;
var
  R, A: Double;
begin
  { 80% of anomalies live outside the normal disk; the remaining 20% are
    placed just inside the boundary so the reported detection rate is not a
    perfect 1.0 on a trivially separable set. }
  if TMT19937.Random < 0.80 then
    begin
      R := 1.45 + 1.20 * TMT19937.Random;
      A := 2 * Pi * TMT19937.Random;
    end
  else
    begin
      R := 0.92 + 0.28 * TMT19937.Random;
      A := 2 * Pi * TMT19937.Random;
    end;
  Result.X := R * Cos(A);
  Result.Y := R * Sin(A);
  Result.IsAnomaly := 1;
  Result.Predicted := 0;
  Result.Score := 0;
end;

function GenerateAnomalyDataset(const Seed: Integer;
  out Dataset: TAnomalyDataset): Boolean;
var
  I: Integer;
begin
  TMT19937.SetSeed(Seed);
  SetLength(Dataset.Train, NORMAL_TRAIN_COUNT);
  for I := 0 to NORMAL_TRAIN_COUNT - 1 do
      Dataset.Train[I] := GenerateNormalPoint(1.05);

  SetLength(Dataset.Calibration, NORMAL_CALIBRATION_COUNT);
  for I := 0 to NORMAL_CALIBRATION_COUNT - 1 do
      Dataset.Calibration[I] := GenerateNormalPoint(1.05);

  SetLength(Dataset.Test, NORMAL_TEST_COUNT + ANOMALY_TEST_COUNT);
  for I := 0 to NORMAL_TEST_COUNT - 1 do
      Dataset.Test[I] := GenerateNormalPoint(1.05);
  for I := 0 to ANOMALY_TEST_COUNT - 1 do
      Dataset.Test[NORMAL_TEST_COUNT + I] := GenerateAnomalyPoint;

  Result := True;
end;

function RbfScore(const Func: TOneClassSVMFunc;
  const Sample: TSample): Double;
var
  NormSample: TSample;
  I, J, D: Integer;
  Sum, Dist, K: Double;
begin
  { Reconstruct the continuous decision value.  PredictOneClassSVM returns
    only sign(sum - bias), but AUC needs the underlying ranking score.  The
    basis vectors are already stored in normalized space by the trainer. }
  D := Length(Sample);
  SetLength(NormSample, D);
  for I := 0 to D - 1 do
    begin
      if Func.NormalizerStd[I] > 1E-12 then
          NormSample[I] := (Sample[I] - Func.NormalizerMean[I]) / Func.NormalizerStd[I]
      else
          NormSample[I] := 0;
    end;

  Sum := 0;
  for I := 0 to High(Func.BasisVectors) do
    begin
      if Func.KernelType = ktLinear then
        begin
          K := 0;
          for J := 0 to D - 1 do
              K := K + NormSample[J] * Func.BasisVectors[I][J];
        end
      else
        begin
          Dist := 0;
          for J := 0 to D - 1 do
              Dist := Dist + Sqr(NormSample[J] - Func.BasisVectors[I][J]);
          K := Exp(-Func.Gamma * Dist);
        end;
      Sum := Sum + Func.Alpha[I] * K;
    end;
  Result := Sum - Func.Bias; // > 0 = inlier, < 0 = outlier
end;

function ComputeAUC(const Scores: TDoubleArray;
  const Labels: TIntArray): Double;
var
  Pos, Neg, I, J: Integer;
  PairWins: Double;
begin
  { Mann-Whitney form with half credit for ties.  Scores here are anomaly
    evidence, so a higher score should belong to label=1. }
  Pos := 0;
  Neg := 0;
  for I := 0 to High(Labels) do
    if Labels[I] = 1 then Inc(Pos) else Inc(Neg);
  if (Pos = 0) or (Neg = 0) then
      Exit(0.5);
  PairWins := 0;
  for I := 0 to High(Scores) do
    if Labels[I] = 1 then
      for J := 0 to High(Scores) do
        if Labels[J] = 0 then
          begin
            if Scores[I] > Scores[J] then
                PairWins := PairWins + 1
            else if Scores[I] = Scores[J] then
                PairWins := PairWins + 0.5;
          end;
  Result := PairWins / (Pos * Neg);
end;

function BuildRoc(const Scores: TDoubleArray; const Labels: TIntArray;
  out FPR, TPR: TDoubleArray; out AUC: Double): Boolean;
var
  Thresholds: TDoubleArray;
  I, J, Pos, Neg, TP, FP: Integer;
  T: Double;
begin
  Result := False;
  SetLength(FPR, 0);
  SetLength(TPR, 0);
  Pos := 0;
  Neg := 0;
  for I := 0 to High(Labels) do
    if Labels[I] = 1 then Inc(Pos) else Inc(Neg);
  if (Pos = 0) or (Neg = 0) then Exit;

  AUC := ComputeAUC(Scores, Labels);
  SetLength(Thresholds, Length(Scores));
  for I := 0 to High(Scores) do
      Thresholds[I] := Scores[I];
  { A full sort is acceptable here (300 test points).  Descending thresholds
    produce the ROC from high evidence to low evidence. }
  for I := 0 to High(Thresholds) - 1 do
    for J := I + 1 to High(Thresholds) do
      if Thresholds[J] > Thresholds[I] then
        begin
          T := Thresholds[I];
          Thresholds[I] := Thresholds[J];
          Thresholds[J] := T;
        end;

  SetLength(FPR, Length(Thresholds) + 1);
  SetLength(TPR, Length(Thresholds) + 1);
  FPR[0] := 0; TPR[0] := 0;
  for I := 0 to High(Thresholds) do
    begin
      TP := 0; FP := 0;
      for J := 0 to High(Scores) do
        if Scores[J] >= Thresholds[I] then
          begin
            if Labels[J] = 1 then Inc(TP) else Inc(FP);
          end;
      TPR[I + 1] := TP / Pos;
      FPR[I + 1] := FP / Neg;
    end;
  Result := True;
end;

function CalibrateBias(var Func: TOneClassSVMFunc;
  const Calibration: TAnomalyArray; const Nu: Double): Double;
var
  Scores: TDoubleArray;
  I, J, Index: Integer;
  T, OldBias: Double;
begin
  { TrainOneClassSVM's rho is derived from in-sample decision values, which
    include the self-kernel term and are therefore optimistic for new points.
    Calibrate on a held-out normal set at the nu quantile so the false-alarm
    rate has the promised order of magnitude. }
  OldBias := Func.Bias;
  SetLength(Scores, Length(Calibration));
  for I := 0 to High(Calibration) do
      Scores[I] := RbfScore(Func, PointToSample(Calibration[I]));
  for I := 0 to High(Scores) - 1 do
    for J := I + 1 to High(Scores) do
      if Scores[J] < Scores[I] then
        begin
          T := Scores[I];
          Scores[I] := Scores[J];
          Scores[J] := T;
        end;
  Index := Round(Nu * (Length(Scores) - 1));
  if Index < 0 then Index := 0;
  if Index > High(Scores) then Index := High(Scores);
  { Scores were measured against the old rho; add it back so the returned
    value is the raw Kalpha quantile, which is what the new rho must be. }
  Result := Scores[Index] + OldBias;
end;

function TrainAnomalyModel(const Dataset: TAnomalyDataset;
  const Nu, Gamma: Double; out Model: TAnomalyModel): Boolean;
var
  TrainSamples: TSamples;
  I, NormalN, AnomalyN: Integer;
  Score: Double;
begin
  Result := False;
  Model := Default(TAnomalyModel);
  if Length(Dataset.Train) < 4 then Exit;

  SetLength(TrainSamples, Length(Dataset.Train));
  for I := 0 to High(Dataset.Train) do
      TrainSamples[I] := PointToSample(Dataset.Train[I]);

  Model.Func := TrainOneClassSVM(TrainSamples, Nu, Gamma, ktRBF);
  if Length(Dataset.Calibration) > 0 then
      Model.Func.Bias := CalibrateBias(Model.Func, Dataset.Calibration, Nu);
  Model.Nu := Nu;
  Model.Gamma := Gamma;
  Model.TrainCount := Length(Dataset.Train);

  NormalN := 0;
  AnomalyN := 0;
  SetLength(Model.Scores, Length(Dataset.Test));
  SetLength(Model.Labels, Length(Dataset.Test));
  for I := 0 to High(Dataset.Test) do
    begin
      Score := RbfScore(Model.Func, PointToSample(Dataset.Test[I]));
      Model.Scores[I] := -Score; // higher = more anomalous
      if Dataset.Test[I].IsAnomaly = 1 then
        begin
          Model.Labels[I] := 1;
          Inc(AnomalyN);
        end
      else
        begin
          Model.Labels[I] := 0;
          Inc(NormalN);
        end;
      if Score < 0 then
        begin
          if Dataset.Test[I].IsAnomaly = 1 then Inc(Model.TP) else Inc(Model.FP);
        end
      else
        begin
          if Dataset.Test[I].IsAnomaly = 1 then Inc(Model.FN) else Inc(Model.TN);
        end;
    end;

  Model.NormalTestCount := NormalN;
  Model.AnomalyTestCount := AnomalyN;
  if AnomalyN > 0 then
      Model.DetectionRate := Model.TP / AnomalyN
  else
      Model.DetectionRate := 0;
  if NormalN > 0 then
      Model.FalseAlarmRate := Model.FP / NormalN
  else
      Model.FalseAlarmRate := 0;
  if Model.TP + Model.FP > 0 then
      Model.Precision := Model.TP / (Model.TP + Model.FP)
  else
      Model.Precision := 0;
  Model.Recall := Model.DetectionRate;
  if Model.Precision + Model.Recall > 0 then
      Model.F1 := 2 * Model.Precision * Model.Recall / (Model.Precision + Model.Recall)
  else
      Model.F1 := 0;
  if Length(Dataset.Test) > 0 then
      Model.Accuracy := (Model.TP + Model.TN) / Length(Dataset.Test)
  else
      Model.Accuracy := 0;

  BuildRoc(Model.Scores, Model.Labels, Model.RocFPR, Model.RocTPR, Model.AUC);
  Model.Summary := Format(
    'normal_train=%d  normal_test=%d  anomalies=%d  nu=%.2f  gamma=%.2f  AUC=%.4f',
    [Model.TrainCount, NormalN, AnomalyN, Nu, Gamma, Model.AUC]);
  Result := True;
end;

function BuildAnomalyChart(const Dataset: TAnomalyDataset;
  const Model: TAnomalyModel; const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 54;
  LEFT_Y = 112;
  LEFT_W = 470;
  LEFT_H = 470;
  RIGHT_X = 556;
  RIGHT_Y = 112;
  RIGHT_W = 330;
  RIGHT_H = 470;
var
  I, PX, PY: Integer;
  XMin, XMax, YMin, YMax, RangeX, RangeY: Double;
  P: TAnomalyPoint;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));
  Result.DrawText('One-Class SVM anomaly detection', 20, 8, 20,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Model.Summary, 20, 52, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText('Training uses normal points only. Test points are coloured by prediction outcome.',
    20, 72, 12, RasterColor(130, 145, 170, 255));

  { Scatter panel.  The model has no explicit boundary drawing; outcome colours
    make false alarms and misses visible without inventing a contour. }
  Result.FillRect(LEFT_X, LEFT_Y, LEFT_X + LEFT_W, LEFT_Y + LEFT_H,
    RasterColor(22, 28, 40, 255));
  Result.DrawText('Test cloud (sensor x/y)', LEFT_X + 12, LEFT_Y + 8, 14,
    RasterColor(230, 236, 248, 255));
  XMin := -2.8; XMax := 2.8; YMin := -2.8; YMax := 2.8;
  RangeX := XMax - XMin;
  RangeY := YMax - YMin;
  Result.LineF(LEFT_X + 30, LEFT_Y + LEFT_H - 34,
    LEFT_X + LEFT_W - 20, LEFT_Y + LEFT_H - 34,
    RasterColor(150, 160, 180, 255), False);
  Result.LineF(LEFT_X + 30, LEFT_Y + LEFT_H - 34,
    LEFT_X + 30, LEFT_Y + 30,
    RasterColor(150, 160, 180, 255), False);

  for I := 0 to High(Dataset.Test) do
    begin
      P := Dataset.Test[I];
      PX := LEFT_X + 30 + Round((P.X - XMin) / RangeX * (LEFT_W - 50));
      PY := LEFT_Y + LEFT_H - 34 - Round((P.Y - YMin) / RangeY * (LEFT_H - 64));
      if P.IsAnomaly = 1 then
        begin
          if Model.Scores[I] > 0 then
              Result.FillRect(PX - 3, PY - 3, PX + 3, PY + 3, RasterColor(240, 96, 96, 255))
          else
              Result.FillRect(PX - 3, PY - 3, PX + 3, PY + 3, RasterColor(255, 205, 86, 255));
        end
      else
        begin
          if Model.Scores[I] > 0 then
              Result.FillRect(PX - 2, PY - 2, PX + 2, PY + 2, RasterColor(105, 178, 255, 255))
          else
              Result.FillRect(PX - 2, PY - 2, PX + 2, PY + 2, RasterColor(72, 190, 120, 255));
        end;
    end;

  Result.DrawText('green=normal hit   blue=false alarm', LEFT_X + 30,
    LEFT_Y + LEFT_H + 4, 10, RasterColor(150, 160, 180, 255));
  Result.DrawText('red=anomaly hit   yellow=miss', LEFT_X + 30,
    LEFT_Y + LEFT_H + 18, 10, RasterColor(150, 160, 180, 255));

  { Metric / ROC panel. }
  Result.FillRect(RIGHT_X, RIGHT_Y, RIGHT_X + RIGHT_W, RIGHT_Y + RIGHT_H,
    RasterColor(22, 28, 40, 255));
  Result.DrawText('ROC (score = anomaly evidence)', RIGHT_X + 12, RIGHT_Y + 8, 13,
    RasterColor(230, 236, 248, 255));
  Result.DrawText(Format('AUC = %.4f', [Model.AUC]), RIGHT_X + 12, RIGHT_Y + 38, 14,
    RasterColor(105, 178, 255, 255));
  Result.DrawText(Format('detection = %.1f%%', [Model.DetectionRate * 100]),
    RIGHT_X + 12, RIGHT_Y + 62, 12, RasterColor(240, 96, 96, 255));
  Result.DrawText(Format('false alarm = %.1f%%', [Model.FalseAlarmRate * 100]),
    RIGHT_X + 12, RIGHT_Y + 82, 12, RasterColor(255, 205, 86, 255));
  Result.DrawText(Format('precision = %.1f%%', [Model.Precision * 100]),
    RIGHT_X + 12, RIGHT_Y + 102, 12, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('recall = %.1f%%  F1 = %.1f%%', [Model.Recall * 100, Model.F1 * 100]),
    RIGHT_X + 12, RIGHT_Y + 122, 12, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('TP=%d TN=%d FP=%d FN=%d', [Model.TP, Model.TN, Model.FP, Model.FN]),
    RIGHT_X + 12, RIGHT_Y + 142, 12, RasterColor(180, 190, 210, 255));

  Result.LineF(RIGHT_X + 30, RIGHT_Y + RIGHT_H - 58,
    RIGHT_X + RIGHT_W - 20, RIGHT_Y + RIGHT_H - 58,
    RasterColor(150, 160, 180, 255), False);
  Result.LineF(RIGHT_X + 30, RIGHT_Y + RIGHT_H - 58,
    RIGHT_X + 30, RIGHT_Y + 180,
    RasterColor(150, 160, 180, 255), False);
  if Length(Model.RocFPR) > 0 then
    for I := 1 to High(Model.RocFPR) do
      begin
        Result.LineF(
          RIGHT_X + 30 + Round(Model.RocFPR[I - 1] * (RIGHT_W - 50)),
          RIGHT_Y + RIGHT_H - 58 - Round(Model.RocTPR[I - 1] * (RIGHT_H - 238)),
          RIGHT_X + 30 + Round(Model.RocFPR[I] * (RIGHT_W - 50)),
          RIGHT_Y + RIGHT_H - 58 - Round(Model.RocTPR[I] * (RIGHT_H - 238)),
          RasterColor(105, 178, 255, 255), False);
      end;

  Result.DrawText(Format('threshold = 0 (decision boundary)   nu=%.2f  gamma=%.2f',
    [Model.Nu, Model.Gamma]), 20, Height - 34, 12, RasterColor(180, 190, 210, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Dataset: TAnomalyDataset;
  Model: TAnomalyModel;
begin
  Result := nil;
  Model := Default(TAnomalyModel);
  if not GenerateAnomalyDataset(20261124, Dataset) then
      Exit;
  if not TrainAnomalyModel(Dataset, DEFAULT_NU, DEFAULT_GAMMA, Model) then
      Exit;
  Result := BuildAnomalyChart(Dataset, Model, Width, Height);
end;

function RunSelfTest: string;
var
  Dataset: TAnomalyDataset;
  Model: TAnomalyModel;
  SL: TStringList;
  OK, Pass: Boolean;
  I, CountN, CountA: Integer;
  SumN, SumA: Double;
begin
  Model := Default(TAnomalyModel);
  OK := GenerateAnomalyDataset(20261124, Dataset);
  if OK then
      OK := TrainAnomalyModel(Dataset, DEFAULT_NU, DEFAULT_GAMMA, Model);

  SumN := 0;
  SumA := 0;
  CountN := 0;
  CountA := 0;
  for I := 0 to High(Model.Scores) do
    if Model.Labels[I] = 1 then
      begin
        SumA := SumA + Model.Scores[I];
        Inc(CountA);
      end
    else
      begin
        SumN := SumN + Model.Scores[I];
        Inc(CountN);
      end;

  { A one-class model that misses more than a fifth of anomalies, or flags
    more than 15% of normal points, is not worth presenting as a detector. }
  Pass := OK and (Model.DetectionRate >= 0.80) and
    (Model.FalseAlarmRate <= 0.15) and (Model.AUC >= 0.85);

  SL := TStringList.Create;
  try
    SL.Add('ANOMALY_DETECTION_SELFTEST');
    SL.Add(Format('train_normal=%d', [Model.TrainCount]));
    SL.Add(Format('calibration_normal=%d', [Length(Dataset.Calibration)]));
    SL.Add(Format('test_normal=%d', [Model.NormalTestCount]));
    SL.Add(Format('test_anomaly=%d', [Model.AnomalyTestCount]));
    SL.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        SL.Add(Format('nu=%.4f', [Model.Nu]));
        SL.Add(Format('gamma=%.4f', [Model.Gamma]));
        SL.Add(Format('sv=%d  bias=%.4f', [Length(Model.Func.BasisVectors), Model.Func.Bias]));
        SL.Add(Format('mean_score_normal=%.4f', [SumN / Max(1, CountN)]));
        SL.Add(Format('mean_score_anomaly=%.4f', [SumA / Max(1, CountA)]));
        SL.Add(Format('tp=%d', [Model.TP]));
        SL.Add(Format('tn=%d', [Model.TN]));
        SL.Add(Format('fp=%d', [Model.FP]));
        SL.Add(Format('fn=%d', [Model.FN]));
        SL.Add(Format('detection_rate=%.4f', [Model.DetectionRate]));
        SL.Add(Format('false_alarm_rate=%.4f', [Model.FalseAlarmRate]));
        SL.Add(Format('precision=%.4f', [Model.Precision]));
        SL.Add(Format('recall=%.4f', [Model.Recall]));
        SL.Add(Format('f1=%.4f', [Model.F1]));
        SL.Add(Format('accuracy=%.4f', [Model.Accuracy]));
        SL.Add(Format('auc=%.4f', [Model.AUC]));
      end;
    SL.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    SL.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := SL.Text;
  finally
    SL.Free;
  end;
end;

end.

