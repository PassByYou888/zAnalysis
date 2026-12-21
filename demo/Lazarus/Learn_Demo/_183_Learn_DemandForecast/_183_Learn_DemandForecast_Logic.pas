unit _183_Learn_DemandForecast_Logic;

{$MODE DELPHI}{$H+}

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes, LearnDemo.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.MemoryRaster;

const
  DEMAND_DAYS = 730;
  DEMAND_TRAIN_DAYS = 540;
  DEMAND_TEST_DAYS = DEMAND_DAYS - DEMAND_TRAIN_DAYS;
  DEMAND_FEATURES = 12;

type
  TDemandDay = record
    DayIndex: Integer;
    Units: Double;
    Promo: Boolean;
    Holiday: Boolean;
    Weekend: Boolean;
    Temperature: Double;
  end;

  TDemandArray = array of TDemandDay;

  TDemandPoint = record
    Actual: Double;
    Predicted: Double;
    Residual: Double;
  end;

  TDemandForecastResult = record
    OK: Boolean;
    TrainCount: Integer;
    TestCount: Integer;
    FeatureCount: Integer;
    MAE: Double;
    RMSE: Double;
    R2: Double;
    MAPE: Double;
    Bias: Double;
    BaselineMAE: Double;
    BaselineRMSE: Double;
    TrainMs: Int64;
    Points: array of TDemandPoint;
    Summary: string;
  end;

function GenerateDemandHistory(const Seed: Integer): TDemandArray;
function TrainDemandForecast(const Data: TDemandArray;
  out Result_: TDemandForecastResult): Boolean;
function BuildDemandChart(const Result_: TDemandForecastResult;
  const Width, Height: Integer): TLearnCanvas;
{ Generates two years of history, fits the forecast and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function IsPromoDay(const DayIndex: Integer): Boolean;
begin
  Result := (DayIndex mod 42) in [0..2];
end;

function IsHolidayDay(const DayIndex: Integer): Boolean;
var
  DayOfYear: Integer;
begin
  DayOfYear := DayIndex mod 365;
  { Delphi sets only support ordinal values 0..255, so the late-December
    holiday block must be expressed with comparisons rather than an `in` set. }
  Result := (DayOfYear <= 8) or
    ((DayOfYear >= 171) and (DayOfYear <= 180)) or
    ((DayOfYear >= 355) and (DayOfYear <= 364));
end;

function IsWeekendDay(const DayIndex: Integer): Boolean;
begin
  { Day 0 is a Monday, so 5/6 are Saturday/Sunday. }
  Result := (DayIndex mod 7) in [5, 6];
end;

function SyntheticDemand(const DayIndex: Integer; const Promo, Holiday,
  Weekend: Boolean; const Temperature: Double): Double;
begin
  Result := 90.0 +
    0.045 * DayIndex +
    18.0 * Sin(2.0 * Pi * DayIndex / 365.25 + 0.50) +
    9.0 * Sin(2.0 * Pi * DayIndex / 7.0 + 0.20) +
    4.0 * Sin(2.0 * Pi * DayIndex / 30.0 + 0.35) +
    24.0 * Ord(Promo) +
    15.0 * Ord(Holiday) +
    12.0 * Ord(Weekend) +
    0.70 * Temperature +
    3.5 * GaussNoise;
end;

function GenerateDemandHistory(const Seed: Integer): TDemandArray;
var
  I: Integer;
  Promo, Holiday, Weekend: Boolean;
  Temperature: Double;
begin
  TMT19937.SetSeed(Seed);
  SetLength(Result, DEMAND_DAYS);
  for I := 0 to DEMAND_DAYS - 1 do
    begin
      Promo := IsPromoDay(I);
      Holiday := IsHolidayDay(I);
      Weekend := IsWeekendDay(I);
      Temperature := 16.0 +
        10.0 * Sin(2.0 * Pi * (I - 110) / 365.25) +
        2.0 * GaussNoise;
      Result[I].DayIndex := I;
      Result[I].Promo := Promo;
      Result[I].Holiday := Holiday;
      Result[I].Weekend := Weekend;
      Result[I].Temperature := Temperature;
      Result[I].Units := SyntheticDemand(I, Promo, Holiday, Weekend, Temperature);
    end;
end;

procedure MakeFeatureVector(const Day: TDemandDay; var Vec: TLVec);
begin
  SetLength(Vec, DEMAND_FEATURES);
  Vec[0] := Day.DayIndex / 729.0;
  Vec[1] := Sin(2.0 * Pi * Day.DayIndex / 365.25);
  Vec[2] := Cos(2.0 * Pi * Day.DayIndex / 365.25);
  Vec[3] := Sin(2.0 * Pi * Day.DayIndex / 7.0);
  Vec[4] := Cos(2.0 * Pi * Day.DayIndex / 7.0);
  Vec[5] := Ord(Day.Promo);
  Vec[6] := Ord(Day.Holiday);
  Vec[7] := Ord(Day.Weekend);
  Vec[8] := Day.Temperature / 30.0;
  Vec[9] := Sin(2.0 * Pi * Day.DayIndex / 30.0);
  Vec[10] := Cos(2.0 * Pi * Day.DayIndex / 30.0);
  { A constant column lets the linear model learn the intercept without a
    separate bias term in the engine. }
  Vec[11] := 1.0;
end;

function TrainDemandForecast(const Data: TDemandArray;
  out Result_: TDemandForecastResult): Boolean;
var
  Learner: TLearn;
  InVec, OutVec: TLVec;
  I, TestN: Integer;
  Pred, SumAbs, SumSq, MeanActual, SSTot, SumAPE, SumBias: Double;
  BaselineAbs, BaselineSq, Baseline: Double;
  Watch: TStopwatch;
begin
  Result := False;
  Result_ := Default(TDemandForecastResult);
  if Length(Data) < DEMAND_TRAIN_DAYS + 20 then
      Exit;

  TestN := Length(Data) - DEMAND_TRAIN_DAYS;
  Result_.TrainCount := DEMAND_TRAIN_DAYS;
  Result_.TestCount := TestN;
  Result_.FeatureCount := DEMAND_FEATURES;
  SetLength(Result_.Points, TestN);

  Watch := TStopwatch.StartNew;
  Learner := TLearn.CreateRegression(ltLBFGS, DEMAND_FEATURES, 1);
  try
    SetLength(OutVec, 1);
    for I := 0 to DEMAND_TRAIN_DAYS - 1 do
      begin
        MakeFeatureVector(Data[I], InVec);
        OutVec[0] := Data[I].Units;
        Learner.AddMemory(InVec, OutVec);
      end;
    if not Learner.Training then
      begin
        Result_.Summary := 'training failed: ' + string(Learner.Info);
        Exit;
      end;
    Watch.Stop;
    Result_.TrainMs := Watch.ElapsedMilliseconds;

    SumAbs := 0.0;
    SumSq := 0.0;
    SumAPE := 0.0;
    SumBias := 0.0;
    MeanActual := 0.0;
    BaselineAbs := 0.0;
    BaselineSq := 0.0;
    for I := 0 to TestN - 1 do
      begin
        MakeFeatureVector(Data[DEMAND_TRAIN_DAYS + I], InVec);
        Pred := Learner.ProcessFV(InVec);
        Result_.Points[I].Actual := Data[DEMAND_TRAIN_DAYS + I].Units;
        Result_.Points[I].Predicted := Pred;
        Result_.Points[I].Residual := Pred - Result_.Points[I].Actual;
        SumAbs := SumAbs + Abs(Result_.Points[I].Residual);
        SumSq := SumSq + Sqr(Result_.Points[I].Residual);
        SumBias := SumBias + Result_.Points[I].Residual;
        MeanActual := MeanActual + Result_.Points[I].Actual;
        if Abs(Result_.Points[I].Actual) > 1E-9 then
            SumAPE := SumAPE + Abs(Result_.Points[I].Residual) /
              Abs(Result_.Points[I].Actual);

        { The seasonal-naive baseline repeats the value from seven days ago.
          It uses only observed history, including the test period, so it is a
          fair reference for a one-week-ahead demand process. }
        Baseline := Data[DEMAND_TRAIN_DAYS + I - 7].Units;
        BaselineAbs := BaselineAbs + Abs(Baseline - Result_.Points[I].Actual);
        BaselineSq := BaselineSq + Sqr(Baseline - Result_.Points[I].Actual);
      end;
    MeanActual := MeanActual / TestN;
    SSTot := 0.0;
    for I := 0 to TestN - 1 do
        SSTot := SSTot + Sqr(Result_.Points[I].Actual - MeanActual);

    Result_.MAE := SumAbs / TestN;
    Result_.RMSE := Sqrt(SumSq / TestN);
    if SSTot > 1E-9 then
        Result_.R2 := 1.0 - SumSq / SSTot
    else
        Result_.R2 := 1.0;
    Result_.MAPE := SumAPE / TestN * 100.0;
    Result_.Bias := SumBias / TestN;
    Result_.BaselineMAE := BaselineAbs / TestN;
    Result_.BaselineRMSE := Sqrt(BaselineSq / TestN);
    Result_.OK := True;
    Result_.Summary := Format(
      'days=%d  train=%d  test=%d  features=%d  train=%d ms' + sLineBreak +
      'MAE=%.2f  RMSE=%.2f  R2=%.3f  MAPE=%.2f%%  bias=%.2f',
      [Length(Data), DEMAND_TRAIN_DAYS, TestN, DEMAND_FEATURES,
       Result_.TrainMs, Result_.MAE, Result_.RMSE, Result_.R2,
       Result_.MAPE, Result_.Bias]);
    Result := True;
  finally
    DisposeObject(Learner);
  end;
end;

function BuildDemandChart(const Result_: TDemandForecastResult;
  const Width, Height: Integer): TLearnCanvas;
const
  PlotX = 64;
  PlotY = 136;
  PlotW = 520;
  PlotH = 356;
  RightX = 620;
  RightY = 88;
  RightW = 300;
  RightH = 470;
var
  I, Bin: Integer;
  Actual, Pred, Residual: array of Double;
  MinY, MaxY, YPad, PX, PY, HistW, HistH: Double;
  X, Y, BarW, BarH, HistX, HistY, ZeroY, MaxCount: Double;
  ResMin, ResMax, ResRange: Double;
  Bins: array[0..19] of Integer;
  SummaryLine: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));

  Result.DrawText('Retail demand forecast', 20, 14, 20,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(
    'Synthetic daily units -> seasonal, promo and weather features -> LBFGS linear regression.',
    20, 44, 12, RasterColor(130, 145, 170, 255));
  SummaryLine := Result_.Summary;
  if Pos(sLineBreak, SummaryLine) > 0 then
      SummaryLine := Copy(SummaryLine, 1, Pos(sLineBreak, SummaryLine) - 1);
  Result.DrawText(SummaryLine, 20, 66, 12, RasterColor(180, 190, 210, 255));

  SetLength(Actual, Length(Result_.Points));
  SetLength(Pred, Length(Result_.Points));
  SetLength(Residual, Length(Result_.Points));
  for I := 0 to High(Result_.Points) do
    begin
      Actual[I] := Result_.Points[I].Actual;
      Pred[I] := Result_.Points[I].Predicted;
      Residual[I] := Result_.Points[I].Residual;
    end;
  if Length(Actual) = 0 then
      Exit;
  { Compute the common y-range inline; the plot must include both series so
    neither the actual curve nor the forecast is clipped. }
  MinY := Actual[0];
  MaxY := Actual[0];
  for I := 0 to High(Actual) do
    begin
      if Actual[I] < MinY then
          MinY := Actual[I];
      if Actual[I] > MaxY then
          MaxY := Actual[I];
      if Pred[I] < MinY then
          MinY := Pred[I];
      if Pred[I] > MaxY then
          MaxY := Pred[I];
    end;
  YPad := (MaxY - MinY) * 0.10;
  if YPad < 1.0 then
      YPad := 1.0;
  MinY := MinY - YPad;
  MaxY := MaxY + YPad;

  { Left panel: holdout actual versus forecast. }
  Result.FillRect(20, 88, 600, 558, RasterColor(20, 26, 38, 255));
  Result.FillRect(PlotX, PlotY, PlotX + PlotW, PlotY + PlotH,
    RasterColor(25, 32, 45, 255));
  for I := 0 to 4 do
    begin
      PX := PlotX + PlotW * I / 4;
      PY := PlotY + PlotH * I / 4;
      Result.LineF(PX, PlotY, PX, PlotY + PlotH,
        RasterColor(48, 58, 76, 255), False);
      Result.LineF(PlotX, PY, PlotX + PlotW, PY,
        RasterColor(48, 58, 76, 255), False);
    end;
  Result.LineF(PlotX, PlotY + PlotH, PlotX + PlotW, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);
  Result.LineF(PlotX, PlotY, PlotX, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);

  for I := 0 to High(Actual) - 1 do
    begin
      X := PlotX + PlotW * I / (Length(Actual) - 1);
      Y := PlotY + PlotH - (Actual[I] - MinY) / (MaxY - MinY) * PlotH;
      Result.LineF(X, Y, PlotX + PlotW * (I + 1) / (Length(Actual) - 1),
        PlotY + PlotH - (Actual[I + 1] - MinY) / (MaxY - MinY) * PlotH,
        RasterColor(110, 185, 255, 255), False);
      X := PlotX + PlotW * I / (Length(Pred) - 1);
      Y := PlotY + PlotH - (Pred[I] - MinY) / (MaxY - MinY) * PlotH;
      Result.LineF(X, Y, PlotX + PlotW * (I + 1) / (Length(Pred) - 1),
        PlotY + PlotH - (Pred[I + 1] - MinY) / (MaxY - MinY) * PlotH,
        RasterColor(255, 160, 80, 255), False);
    end;

  Result.DrawText('Holdout actual vs forecast', PlotX, 110, 14,
    RasterColor(210, 220, 235, 255));
  Result.DrawText('day', PlotX + PlotW div 2 - 12, PlotY + PlotH + 8, 12,
    RasterColor(160, 170, 190, 255));
  Result.DrawText(Format('%.0f', [MaxY]), 40, PlotY - 7, 10,
    RasterColor(150, 165, 190, 255));
  Result.DrawText(Format('%.0f', [MinY]), 40, PlotY + PlotH - 8, 10,
    RasterColor(150, 165, 190, 255));

  Result.FillRect(PlotX + 300, 104, PlotX + 312, 114,
    RasterColor(110, 185, 255, 255));
  Result.DrawText('actual', PlotX + 318, 102, 11, RasterColor(190, 205, 225, 255));
  Result.FillRect(PlotX + 380, 104, PlotX + 392, 114,
    RasterColor(255, 160, 80, 255));
  Result.DrawText('forecast', PlotX + 398, 102, 11, RasterColor(190, 205, 225, 255));

  { Right panel: residuals and metrics. }
  Result.FillRect(RightX, RightY, RightX + RightW, RightY + RightH,
    RasterColor(20, 26, 38, 255));
  Result.DrawText('Forecast quality', RightX + 16, 108, 16,
    RasterColor(210, 220, 235, 255));
  Result.DrawText(Format('MAE  = %.2f', [Result_.MAE]), RightX + 16, 140, 13,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('RMSE = %.2f', [Result_.RMSE]), RightX + 16, 162, 13,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('R2   = %.3f', [Result_.R2]), RightX + 16, 184, 13,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('MAPE = %.2f%%', [Result_.MAPE]), RightX + 16, 206, 13,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('bias = %.2f', [Result_.Bias]), RightX + 16, 228, 13,
    RasterColor(180, 190, 210, 255));

  ResMin := 0.0;
  ResMax := 0.0;
  for I := 0 to High(Residual) do
    begin
      if Residual[I] < ResMin then
          ResMin := Residual[I];
      if Residual[I] > ResMax then
          ResMax := Residual[I];
    end;
  ResRange := ResMax - ResMin;
  if ResRange < 1E-9 then
      ResRange := 1.0;
  FillChar(Bins, SizeOf(Bins), 0);
  for I := 0 to High(Residual) do
    begin
      Bin := Round((Residual[I] - ResMin) / ResRange * 19.0);
      if Bin < 0 then
          Bin := 0;
      if Bin > 19 then
          Bin := 19;
      Inc(Bins[Bin]);
    end;
  MaxCount := 1.0;
  for I := 0 to 19 do
      if Bins[I] > MaxCount then
          MaxCount := Bins[I];

  HistX := RightX + 16;
  HistY := 300;
  HistW := RightW - 32;
  HistH := 140.0;
  ZeroY := HistY + HistH;
  Result.DrawText('Residual histogram', RightX + 16, 274, 12,
    RasterColor(180, 190, 210, 255));
  Result.LineF(HistX, ZeroY, HistX + HistW, ZeroY,
    RasterColor(150, 165, 190, 255), False);
  BarW := HistW / 20.0;
  for I := 0 to 19 do
    begin
      BarH := Bins[I] / MaxCount * HistH;
      Result.FillRect(Round(HistX + I * BarW + 1),
        Round(ZeroY - BarH), Round(HistX + (I + 1) * BarW - 1),
        Round(ZeroY), RasterColor(120, 200, 170, 255));
    end;

  { Bottom strip: reference model and data provenance. }
  Result.DrawText(Format('baseline seasonal-naive MAE = %.2f   RMSE = %.2f',
    [Result_.BaselineMAE, Result_.BaselineRMSE]), 20, 584, 13,
    RasterColor(160, 175, 200, 255));
  Result.DrawText(
    'Chronological 540/190 split.  The baseline repeats the value from seven days earlier.',
    20, 608, 12, RasterColor(130, 145, 170, 255));
  Result.DrawText(
    'Features: trend, annual and weekly harmonics, monthly phase, promo, holiday, weekend, temperature.',
    20, 630, 12, RasterColor(130, 145, 170, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Data: TDemandArray;
  R: TDemandForecastResult;
begin
  Result := nil;
  Data := GenerateDemandHistory(20261124);
  if not TrainDemandForecast(Data, R) then
      Exit;
  Result := BuildDemandChart(R, Width, Height);
end;

function RunSelfTest: string;
var
  Data: TDemandArray;
  R: TDemandForecastResult;
  Lines: TStringList;
  OK, Pass: Boolean;
begin
  Data := GenerateDemandHistory(20261124);
  OK := TrainDemandForecast(Data, R);
  Pass := OK and (R.R2 >= 0.70) and (R.MAE <= 12.0) and
    (Length(R.Points) = DEMAND_TEST_DAYS);

  Lines := TStringList.Create;
  try
    Lines.Add('DEMAND_FORECAST_SELFTEST');
    Lines.Add(Format('days=%d', [Length(Data)]));
    Lines.Add(Format('train=%d', [DEMAND_TRAIN_DAYS]));
    Lines.Add(Format('test=%d', [DEMAND_TEST_DAYS]));
    Lines.Add(Format('features=%d', [DEMAND_FEATURES]));
    Lines.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        Lines.Add(Format('mae=%.4f', [R.MAE]));
        Lines.Add(Format('rmse=%.4f', [R.RMSE]));
        Lines.Add(Format('r2=%.4f', [R.R2]));
        Lines.Add(Format('mape=%.4f', [R.MAPE]));
        Lines.Add(Format('bias=%.4f', [R.Bias]));
        Lines.Add(Format('baseline_mae=%.4f', [R.BaselineMAE]));
        Lines.Add(Format('train_ms=%d', [R.TrainMs]));
        Lines.Add(Format('points=%d', [Length(R.Points)]));
      end;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

