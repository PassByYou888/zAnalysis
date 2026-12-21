unit _193_Learn_PredictiveMaintenance_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Predictive maintenance: vibration / temperature / load -> remaining useful
  life (RUL) regression with a random decision forest.

  The split is chronological (first 75% train, last 25% test) to avoid the
  common leakage mistake of randomly mixing machine lifetimes.
  ------------------------------------------------------------------------------ }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Classes, Math,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.MemoryRaster, Z.Geometry2D;

type
  TMachineSample = record
    Vibration: Double;   // mm/s RMS
    Temperature: Double; // Celsius
    Load: Double;        // percent
    RUL: Double;         // remaining useful life, 0..120
  end;

  TMachineArray = array of TMachineSample;

  TPrediction = record
    Actual: Double;
    Predicted: Double;
    Residual: Double;
  end;

  TPredictionArray = array of TPrediction;

  TMaintenanceResult = record
    OK: Boolean;
    TrainCount: Integer;
    TestCount: Integer;
    MAE: Double;
    RMSE: Double;
    R2: Double;
    Predictions: TPredictionArray;
    Summary: string;
  end;

function GenerateMachineData(const Count, Seed: Integer): TMachineArray;
function TrainAndEvaluate(const Samples: TMachineArray;
  out Result_: TMaintenanceResult): Boolean;
function BuildPredictionChart(const Result_: TMaintenanceResult;
  const Width, Height: Integer): TLearnCanvas;
{ Generates the machine sample set, trains the regression and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

const
  MaxRUL = 120.0;

function GaussNoise: Double;
var
  i: Integer;
begin
  Result := 0;
  for i := 1 to 6 do
      Result := Result + Random;
  Result := (Result - 3.0) / 1.5;
end;

function ClampD(const v, lo, hi: Double): Double;
begin
  if v < lo then
      Result := lo
  else if v > hi then
      Result := hi
  else
      Result := v;
end;

function GenerateMachineData(const Count, Seed: Integer): TMachineArray;
var
  i: Integer;
  health, noise: Double;
begin
  RandSeed := Seed;
  SetLength(Result, Count);
  for i := 0 to Count - 1 do
    begin
      Result[i].Vibration := 1.0 + Random * 8.5;
      Result[i].Temperature := 32.0 + Random * 58.0;
      Result[i].Load := 18.0 + Random * 78.0;

      { A physically plausible monotone degradation surface plus a small
        periodic term; noise is kept small so the demo shows model quality,
        not an impossible target. }
      health := 124.0
        - 7.0 * Result[i].Vibration
        - 0.32 * Max(Result[i].Temperature - 40.0, 0.0)
        - 0.20 * Result[i].Load
        + 4.0 * Sin(i * 0.06);
      noise := 3.2 * GaussNoise;
      Result[i].RUL := ClampD(health + noise, 0.0, MaxRUL);
    end;
end;

function TrainAndEvaluate(const Samples: TMachineArray;
  out Result_: TMaintenanceResult): Boolean;
var
  learner: TLearn;
  inVec, outVec: TLVec;
  i, trainN, testN: Integer;
  pred, sumAbs, sumSq, meanActual, ssTot: Double;
begin
  Result := False;
  Result_ := Default(TMaintenanceResult);
  if Length(Samples) < 20 then
      Exit;

  trainN := Round(Length(Samples) * 0.75);
  testN := Length(Samples) - trainN;
  if (trainN < 15) or (testN < 5) then
      Exit;

  SetLength(inVec, 3);
  SetLength(outVec, 1);

  learner := TLearn.CreateRegression(ltForest, 3, 1);
  try
    for i := 0 to trainN - 1 do
      begin
        inVec[0] := Samples[i].Vibration;
        inVec[1] := Samples[i].Temperature;
        inVec[2] := Samples[i].Load;
        outVec[0] := Samples[i].RUL;
        learner.AddMemory(inVec, outVec);
      end;

    if not learner.Training then
        Exit;

    SetLength(Result_.Predictions, testN);
    sumAbs := 0;
    sumSq := 0;
    meanActual := 0;
    for i := 0 to testN - 1 do
      begin
        inVec[0] := Samples[trainN + i].Vibration;
        inVec[1] := Samples[trainN + i].Temperature;
        inVec[2] := Samples[trainN + i].Load;
        pred := learner.ProcessFV(inVec);
        Result_.Predictions[i].Actual := Samples[trainN + i].RUL;
        Result_.Predictions[i].Predicted := pred;
        Result_.Predictions[i].Residual := pred - Samples[trainN + i].RUL;
        sumAbs := sumAbs + Abs(Result_.Predictions[i].Residual);
        sumSq := sumSq + Sqr(Result_.Predictions[i].Residual);
        meanActual := meanActual + Samples[trainN + i].RUL;
      end;
    meanActual := meanActual / testN;

    ssTot := 0;
    for i := 0 to testN - 1 do
        ssTot := ssTot + Sqr(Samples[trainN + i].RUL - meanActual);

    Result_.OK := True;
    Result_.TrainCount := trainN;
    Result_.TestCount := testN;
    Result_.MAE := sumAbs / testN;
    Result_.RMSE := Sqrt(sumSq / testN);
    if ssTot > 1E-9 then
        Result_.R2 := 1.0 - sumSq / ssTot
    else
        Result_.R2 := 1.0;

    Result_.Summary := Format(
      'train=%d  test=%d' + sLineBreak +
      'MAE=%.2f  RMSE=%.2f  R2=%.3f' + sLineBreak +
      'Chronological split: first 75%% train, last 25%% test.',
      [trainN, testN, Result_.MAE, Result_.RMSE, Result_.R2]);
    Result := True;
  finally
    DisposeObject(learner);
  end;
end;

function ResidualColor(const Residual: Double): TRasterColor;
begin
  if Abs(Residual) <= 6 then
      Result := RasterColor(105, 219, 124, 255)
  else if Abs(Residual) <= 14 then
      Result := RasterColor(255, 205, 86, 255)
  else
      Result := RasterColor(255, 99, 72, 255);
end;

function BuildPredictionChart(const Result_: TMaintenanceResult;
  const Width, Height: Integer): TLearnCanvas;
const
  LeftM = 78;
  TopM = 92;
  RightM = 30;
  BottomM = 56;
var
  i: Integer;
  plotW, plotH: Integer;
  px, py: Double;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));
  plotW := Width - LeftM - RightM;
  plotH := Height - TopM - BottomM;

  Result.FillRect(LeftM, TopM, LeftM + plotW, TopM + plotH, RasterColor(24, 30, 42, 255));
  for i := 0 to 6 do
    begin
      px := LeftM + plotW * i / 6;
      py := TopM + plotH * i / 6;
      Result.LineF(px, TopM, px, TopM + plotH, RasterColor(48, 58, 76, 255), False);
      Result.LineF(LeftM, py, LeftM + plotW, py, RasterColor(48, 58, 76, 255), False);
    end;
  Result.LineF(LeftM, TopM + plotH, LeftM + plotW, TopM + plotH,
    RasterColor(160, 170, 190, 255), False);
  Result.LineF(LeftM, TopM, LeftM, TopM + plotH,
    RasterColor(160, 170, 190, 255), False);

  { Ideal y = x line. }
  Result.LineF(LeftM, TopM + plotH, LeftM + plotW, TopM,
    RasterColor(120, 140, 180, 255), False);

  for i := 0 to High(Result_.Predictions) do
    begin
      px := LeftM + Result_.Predictions[i].Actual / MaxRUL * plotW;
      py := TopM + plotH - Result_.Predictions[i].Predicted / MaxRUL * plotH;
      Result.FillCircle(Make2DPoint(px, py), 5.0,
        ResidualColor(Result_.Predictions[i].Residual));
    end;

  Result.DrawText('Predictive maintenance - random forest RUL regression',
    20, 14, 20, RasterColor(235, 240, 250, 255));
  if Result_.OK then
      Result.DrawText(Format('train=%d  test=%d   MAE=%.2f  RMSE=%.2f  R2=%.3f',
        [Result_.TrainCount, Result_.TestCount, Result_.MAE, Result_.RMSE,
        Result_.R2]), 20, 46, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText('Actual RUL', LeftM + plotW div 2 - 40, Height - 30, 14,
    RasterColor(160, 170, 190, 255));
  Result.DrawText('Predicted', 14, TopM + plotH div 2 - 25, 14,
    RasterColor(160, 170, 190, 255));
  { Port note: the original legend used absolute-value bars ("green |res|<=6").
    A pair of ASCII pipes is the inline-style delimiter of Z.DrawEngine, so the
    bars were either swallowed or drawn as a hairline at this size; the legend
    now spells the operator out. }
  Result.DrawText('green abs(res)<=6   yellow <=14   red >14',
    20, Height - 48, 13, RasterColor(180, 190, 210, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  samples: TMachineArray;
  r: TMaintenanceResult;
begin
  Result := nil;
  samples := GenerateMachineData(320, 20261124);
  if not TrainAndEvaluate(samples, r) then
      Exit;
  Result := BuildPredictionChart(r, Width, Height);
end;

function RunSelfTest: string;
var
  samples: TMachineArray;
  r: TMaintenanceResult;
  sl: TStringList;
  ok: Boolean;
  pass: Boolean;
begin
  samples := GenerateMachineData(320, 20261124);
  ok := TrainAndEvaluate(samples, r);
  pass := ok and (r.R2 > 0.65) and (r.MAE < 12.0) and
    (Length(r.Predictions) = r.TestCount);

  sl := TStringList.Create;
  try
    sl.Add('PREDICTIVE_MAINTENANCE_SELFTEST');
    sl.Add(Format('samples=%d', [Length(samples)]));
    sl.Add(Format('model_ok=%s', [BoolToStr(ok, True)]));
    if ok then
      begin
        sl.Add(Format('train=%d', [r.TrainCount]));
        sl.Add(Format('test=%d', [r.TestCount]));
        sl.Add(Format('mae=%.4f', [r.MAE]));
        sl.Add(Format('rmse=%.4f', [r.RMSE]));
        sl.Add(Format('r2=%.4f', [r.R2]));
      end;
    sl.Add(Format('thresholds_ok=%s', [BoolToStr(pass, True)]));
    sl.Add(Format('TOTAL_FAIL=%d', [IfThen(pass, 0, 1)]));
    Result := sl.Text;
  finally
    sl.Free;
  end;
end;

end.

