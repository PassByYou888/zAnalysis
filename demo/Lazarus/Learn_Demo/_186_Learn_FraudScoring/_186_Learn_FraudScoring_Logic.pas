unit _186_Learn_FraudScoring_Logic;

{$MODE DELPHI}{$H+}

{ Payment-fraud demo with a cost-sensitive alert threshold.

  Fraud is rare, so accuracy is misleading.  The demo trains a logit model,
  selects the threshold on the training cost curve, then reports PR-AUC,
  recall at the alert budget and the dollar cost of missed fraud versus manual
  reviews.  Test labels and amounts are used only for evaluation. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM, Z.Learn, Z.MemoryRaster,
  LearnDemo.Compat;

const
  FRAUD_TXN_COUNT = 1400;
  FRAUD_FEATURES = 6;
  FRAUD_CHART_WIDTH = 940;
  FRAUD_CHART_HEIGHT = 680;

type
  TDoubleArray = array of Double;
  TIntArray = array of Integer;

  TFraudTxn = record
    LogAmount: Double;
    Hour: Double;
    Foreign: Double;
    NewDevice: Double;
    Velocity: Double;
    MerchantRisk: Double;
    Amount: Double;
    Fraud: Integer;
    TrueLogit: Double;
  end;

  TFraudTxns = array of TFraudTxn;

  TFraudModel = record
    OK: Boolean;
    Message: string;
    Classifier: TLearn;
    TrainCount: Integer;
    TestCount: Integer;
    TrainFraud: Integer;
    TestFraud: Integer;
    TrainAUC: Double;
    ROCAUC: Double;
    PRAUC: Double;
    BaseRate: Double;
    Threshold: Double;
    AlertCount: Integer;
    TP: Integer;
    TN: Integer;
    FP: Integer;
    FN: Integer;
    Precision: Double;
    Recall: Double;
    AvgFraudLoss: Double;
    ReviewCost: Double;
    ModelCost: Double;
    NoModelCost: Double;
    Savings: Double;
    Scores: TDoubleArray;
    Labels: TIntArray;
    PRX: TDoubleArray;
    PRY: TDoubleArray;
    CostX: TDoubleArray;
    CostY: TDoubleArray;
  end;

function GenerateFraudTransactions(const Count, Seed: Integer;
  out Txns: TFraudTxns): Boolean;
function TrainFraudModel(const Txns: TFraudTxns; const Seed: Integer;
  out Model: TFraudModel): Boolean;
procedure FreeFraudModel(var Model: TFraudModel);
function BuildFraudChart(const Model: TFraudModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildFraudText(const Txns: TFraudTxns): string;
function BuildFraudReport(const Model: TFraudModel): string;
function ExportFraudCSV(const Model: TFraudModel;
  const FileName: string): Boolean;
{ Trains the cost-sensitive model and renders the page; the classifier object is
  released here because the raster keeps no reference to it. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function NumText(const V: Double; const Digits: Integer = 4): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 12) then D := 4;
  Result := FormatFloat('0.' + StringOfChar('#', D), V);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function ClampD(const V, Lo, Hi: Double): Double;
begin
  if V < Lo then Result := Lo
  else if V > Hi then Result := Hi
  else Result := V;
end;

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function GenerateFraudTransactions(const Count, Seed: Integer;
  out Txns: TFraudTxns): Boolean;
var
  I: Integer;
  Amount, LogAmt, Hour, Foreign_, NewDevice, Velocity, Risk, Z, P: Double;
begin
  Result := False;
  SetLength(Txns, 0);
  if Count < 100 then Exit;
  TMT19937.SetSeed(Seed);
  SetLength(Txns, Count);
  for I := 0 to Count - 1 do
    begin
      Amount := ClampD(Exp(3.2 + 1.1 * GaussNoise), 8.0, 2600.0);
      LogAmt := Ln(Amount + 1.0);
      Hour := TMT19937.Random * 24.0;
      Foreign_ := 0.0;
      if TMT19937.Random < 0.13 then Foreign_ := 1.0;
      NewDevice := 0.0;
      if TMT19937.Random < 0.22 then NewDevice := 1.0;
      Velocity := ClampD(1.0 + 5.0 * Abs(GaussNoise), 0.0, 12.0);
      Risk := ClampD(0.35 + 0.20 * GaussNoise, 0.02, 0.98);

      { Fraud is deliberately rare and not linearly separable.  The intercept
        is set so the synthetic base rate stays near 8-12%, which makes PR-AUC
        and alert precision meaningful. }
      Z := -3.10
        + 1.28 * (LogAmt - 4.2)
        + 0.92 * Foreign_
        + 1.10 * NewDevice
        + 0.22 * (Velocity - 3.0)
        + 1.85 * (Risk - 0.35)
        + 0.022 * (Hour - 12.0);
      P := 1.0 / (1.0 + Exp(-Z));
      Txns[I].LogAmount := LogAmt;
      Txns[I].Hour := Hour / 24.0;
      Txns[I].Foreign := Foreign_;
      Txns[I].NewDevice := NewDevice;
      Txns[I].Velocity := Velocity;
      Txns[I].MerchantRisk := Risk;
      Txns[I].Amount := Amount;
      Txns[I].TrueLogit := Z;
      if TMT19937.Random < P then Txns[I].Fraud := 1 else Txns[I].Fraud := 0;
    end;
  Result := True;
end;

function TxnToSample(const T: TFraudTxn): TSample;
begin
  SetLength(Result, FRAUD_FEATURES);
  Result[0] := T.LogAmount;
  Result[1] := T.Hour;
  Result[2] := T.Foreign;
  Result[3] := T.NewDevice;
  Result[4] := T.Velocity;
  Result[5] := T.MerchantRisk;
end;

function ScoreSample(Classifier: TLearn; const Sample: TSample): Double;
var
  InVec, OutVec: TLVec;
  I: Integer;
begin
  SetLength(InVec, Length(Sample));
  for I := 0 to High(Sample) do InVec[I] := Sample[I];
  SetLength(OutVec, 0);
  if not Classifier.Process(@InVec, @OutVec) then
      RaiseInfo('Fraud classifier Process() failed: %s', [string(Classifier.Info)]);
  if Length(OutVec) < 2 then
      RaiseInfo('Fraud classifier returned %d probabilities', [Length(OutVec)]);
  Result := OutVec[1];
end;

function ComputeAUC(const Scores: TDoubleArray; const Labels: TIntArray): Double;
var
  I, J, PosN, NegN: Integer;
  Wins: Double;
begin
  PosN := 0;
  NegN := 0;
  for I := 0 to High(Labels) do
    if Labels[I] = 1 then Inc(PosN) else Inc(NegN);
  if (PosN = 0) or (NegN = 0) then Exit(0.5);
  Wins := 0;
  for I := 0 to High(Scores) do
    if Labels[I] = 1 then
      for J := 0 to High(Scores) do
        if Labels[J] = 0 then
          begin
            if Scores[I] > Scores[J] then Wins := Wins + 1
            else if Scores[I] = Scores[J] then Wins := Wins + 0.5;
          end;
  Result := Wins / (PosN * NegN);
end;

function AveragePrecision(const Scores: TDoubleArray; const Labels: TIntArray): Double;
var
  I, J, PosN, TP: Integer;
  TD: Double;
  TI: Integer;
begin
  PosN := 0;
  for I := 0 to High(Labels) do
    if Labels[I] = 1 then Inc(PosN);
  if PosN = 0 then Exit(0.0);
  { Sort scores descending; AP is the precision at each positive hit. }
  for I := 0 to High(Scores) - 1 do
    for J := I + 1 to High(Scores) do
      if Scores[J] > Scores[I] then
        begin
          TD := Scores[I]; Scores[I] := Scores[J]; Scores[J] := TD;
          TI := Labels[I]; Labels[I] := Labels[J]; Labels[J] := TI;
        end;
  TP := 0;
  Result := 0;
  for I := 0 to High(Scores) do
    begin
      if Labels[I] = 1 then
        begin
          Inc(TP);
          Result := Result + TP / (I + 1);
        end;
    end;
  Result := Result / PosN;
end;

function CostAt(const Scores: TDoubleArray; const Labels: TIntArray;
  const Threshold, ReviewCost, AvgFraudLoss: Double): Double;
var
  I, FP, FN: Integer;
begin
  FP := 0; FN := 0;
  for I := 0 to High(Scores) do
    if Scores[I] >= Threshold then
      begin
        if Labels[I] <> 1 then Inc(FP);
      end
    else if Labels[I] = 1 then
        Inc(FN);
  Result := FN * AvgFraudLoss + FP * ReviewCost;
end;

function FindBestCostThreshold(const Scores: TDoubleArray;
  const Labels: TIntArray; const ReviewCost, AverageLoss: Double): Double;
var
  K: Integer;
  T, C, Best: Double;
begin
  Result := 0.5;
  Best := 1.0E30;
  for K := 1 to 99 do
    begin
      T := K / 100.0;
      C := CostAt(Scores, Labels, T, ReviewCost, AverageLoss);
      if C < Best then
        begin
          Best := C;
          Result := T;
        end;
    end;
end;

function TrainFraudModel(const Txns: TFraudTxns; const Seed: Integer;
  out Model: TFraudModel): Boolean;
var
  TrainIdx, TestIdx: TIntArray;
  TrainSamples, TestSamples: TSamples;
  TrainLabels, TestLabels: TLabels;
  TrainAmounts, TestAmounts: TDoubleArray;
  TrainLabelsInt, TestLabelsInt: TIntArray;
  LabelVec, InVec: TLVec;
  TrainScores, TestScores: TDoubleArray;
  I, TrainN, TestN, PosTrain, PosTest, Alerts, TPCount, K: Integer;
  T, C, AvgLoss, ReviewCost, TestNoModelCost: Double;
begin
  Result := False;
  Model := Default(TFraudModel);
  Model.Message := '';
  if Length(Txns) < 100 then
    begin
      Model.Message := 'need at least 100 transactions';
      Exit;
    end;

  { Deterministic 70/30 interleaved split.  Fraud is generated independently
    of the index, so this preserves the rare-event mixture without relying on
    a fragile class-array shuffle. }
  SetLength(TrainIdx, 0);
  SetLength(TestIdx, 0);
  for I := 0 to High(Txns) do
    if (I mod 10) < 7 then
      begin
        SetLength(TrainIdx, Length(TrainIdx) + 1);
        TrainIdx[High(TrainIdx)] := I;
      end
    else
      begin
        SetLength(TestIdx, Length(TestIdx) + 1);
        TestIdx[High(TestIdx)] := I;
      end;
  TrainN := Length(TrainIdx);
  TestN := Length(TestIdx);
  if (TrainN < 20) or (TestN < 10) then Exit;

  SetLength(TrainSamples, TrainN);
  SetLength(TrainLabels, TrainN);
  SetLength(TrainAmounts, TrainN);
  SetLength(TestSamples, TestN);
  SetLength(TestLabels, TestN);
  SetLength(TestAmounts, TestN);
  PosTrain := 0;
  PosTest := 0;
  for I := 0 to TrainN - 1 do
    begin
      TrainSamples[I] := TxnToSample(Txns[TrainIdx[I]]);
      if Txns[TrainIdx[I]].Fraud = 1 then
        begin
          TrainLabels[I] := 1;
          Inc(PosTrain);
        end
      else TrainLabels[I] := -1;
      TrainAmounts[I] := Txns[TrainIdx[I]].Amount;
    end;
  for I := 0 to TestN - 1 do
    begin
      TestSamples[I] := TxnToSample(Txns[TestIdx[I]]);
      if Txns[TestIdx[I]].Fraud = 1 then
        begin
          TestLabels[I] := 1;
          Inc(PosTest);
        end
      else TestLabels[I] := -1;
      TestAmounts[I] := Txns[TestIdx[I]].Amount;
    end;

  Model.Classifier := TLearn.CreateClassifier(ltLogit, FRAUD_FEATURES);
  SetLength(LabelVec, 1);
  for I := 0 to TrainN - 1 do
    begin
      if TrainLabels[I] > 0 then LabelVec[0] := 1.0 else LabelVec[0] := 0.0;
      InVec := TrainSamples[I];
      Model.Classifier.AddMemory(InVec, LabelVec);
    end;
  if not Model.Classifier.Training then
    begin
      Model.Message := 'logit training failed: ' + string(Model.Classifier.Info);
      Exit;
    end;

  SetLength(TrainScores, TrainN);
  SetLength(TrainLabelsInt, TrainN);
  for I := 0 to TrainN - 1 do
    begin
      TrainScores[I] := ScoreSample(Model.Classifier, TrainSamples[I]);
      if TrainLabels[I] > 0 then TrainLabelsInt[I] := 1 else TrainLabelsInt[I] := 0;
    end;
  Model.TrainAUC := ComputeAUC(TrainScores, TrainLabelsInt);
  Model.TrainCount := TrainN;
  Model.TestCount := TestN;
  Model.TrainFraud := PosTrain;
  Model.TestFraud := PosTest;

  AvgLoss := 0;
  for I := 0 to High(TrainAmounts) do
    if TrainLabelsInt[I] = 1 then AvgLoss := AvgLoss + TrainAmounts[I];
  if PosTrain > 0 then AvgLoss := AvgLoss / PosTrain else AvgLoss := 200;
  ReviewCost := 24.0;
  Model.AvgFraudLoss := AvgLoss;
  Model.ReviewCost := ReviewCost;
  Model.Threshold := FindBestCostThreshold(TrainScores, TrainLabelsInt,
    ReviewCost, AvgLoss);

  SetLength(TestScores, TestN);
  SetLength(TestLabelsInt, TestN);
  for I := 0 to TestN - 1 do
    begin
      TestScores[I] := ScoreSample(Model.Classifier, TestSamples[I]);
      if TestLabels[I] > 0 then TestLabelsInt[I] := 1 else TestLabelsInt[I] := 0;
    end;
  Model.Scores := TestScores;
  Model.Labels := TestLabelsInt;
  Model.ROCAUC := ComputeAUC(TestScores, TestLabelsInt);
  Model.PRAUC := AveragePrecision(Copy(TestScores, 0, Length(TestScores)),
    Copy(TestLabelsInt, 0, Length(TestLabelsInt)));
  Model.BaseRate := PosTest / Max(TestN, 1);

  Model.TP := 0;
  Model.FP := 0;
  Model.FN := 0;
  Model.TN := 0;
  for I := 0 to TestN - 1 do
    if TestScores[I] >= Model.Threshold then
      begin
        if TestLabelsInt[I] = 1 then Inc(Model.TP) else Inc(Model.FP);
      end
    else if TestLabelsInt[I] = 1 then
        Inc(Model.FN)
    else
        Inc(Model.TN);
  Model.AlertCount := Model.TP + Model.FP;
  if Model.TP + Model.FP > 0 then Model.Precision := Model.TP / (Model.TP + Model.FP)
  else Model.Precision := 0;
  if Model.TP + Model.FN > 0 then Model.Recall := Model.TP / (Model.TP + Model.FN)
  else Model.Recall := 0;
  TestNoModelCost := 0;
  for I := 0 to TestN - 1 do
    if TestLabelsInt[I] = 1 then TestNoModelCost := TestNoModelCost + TestAmounts[I];
  Model.NoModelCost := TestNoModelCost;
  Model.ModelCost := Model.FN * AvgLoss + Model.FP * ReviewCost;
  Model.Savings := Model.NoModelCost - Model.ModelCost;

  SetLength(Model.PRX, 100);
  SetLength(Model.PRY, 100);
  for K := 0 to 99 do
    begin
      T := K / 99.0;
      Alerts := 0;
      TPCount := 0;
      for I := 0 to TestN - 1 do
        if TestScores[I] >= T then
          begin
            Inc(Alerts);
            if TestLabelsInt[I] = 1 then Inc(TPCount);
          end;
      Model.PRX[K] := 0;
      Model.PRY[K] := 0;
      if PosTest > 0 then Model.PRX[K] := TPCount / PosTest;
      if (Alerts > 0) and (TPCount > 0) then Model.PRY[K] := TPCount / Alerts
      else Model.PRY[K] := 1.0;
    end;
  SetLength(Model.CostX, 100);
  SetLength(Model.CostY, 100);
  for K := 0 to 99 do
    begin
      T := K / 99.0;
      C := CostAt(TestScores, TestLabelsInt, T, ReviewCost, AvgLoss);
      Model.CostX[K] := T;
      Model.CostY[K] := C;
    end;

  Model.OK := True;
  Model.Message := Format('train=%d test=%d fraud=%d ROC=%.4f PR=%.4f',
    [TrainN, TestN, PosTrain + PosTest, Model.ROCAUC, Model.PRAUC]);
  Result := True;
end;

procedure FreeFraudModel(var Model: TFraudModel);
begin
  if Model.Classifier <> nil then
      DisposeObject(Model.Classifier);
  Model.Classifier := nil;
end;

function BuildFraudText(const Txns: TFraudTxns): string;
var
  I, N: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('log_amount,hour,foreign,new_device,velocity,merchant_risk,amount,fraud');
    N := Min(Length(Txns), 100);
    for I := 0 to N - 1 do
        Lines.Add(Format('%s,%s,%s,%s,%s,%s,%s,%d', [
          NumText(Txns[I].LogAmount, 2),
          NumText(Txns[I].Hour, 2),
          NumText(Txns[I].Foreign, 0),
          NumText(Txns[I].NewDevice, 0),
          NumText(Txns[I].Velocity, 2),
          NumText(Txns[I].MerchantRisk, 2),
          NumText(Txns[I].Amount, 2),
          Txns[I].Fraud]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildFraudReport(const Model: TFraudModel): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('FRAUD / COST-SENSITIVE ALERTING');
    Lines.Add('-------------------------------');
    Lines.Add(Format('transactions   : %d', [Model.TrainCount + Model.TestCount]));
    Lines.Add(Format('train / test   : %d / %d', [Model.TrainCount, Model.TestCount]));
    Lines.Add(Format('fraud rate     : %.2f%%', [Model.BaseRate * 100]));
    Lines.Add(Format('train AUC      : %.4f', [Model.TrainAUC]));
    Lines.Add(Format('test ROC AUC   : %.4f', [Model.ROCAUC]));
    Lines.Add(Format('test PR AUC    : %.4f', [Model.PRAUC]));
    Lines.Add(Format('threshold      : %.4f', [Model.Threshold]));
    Lines.Add(Format('alert rate     : %.2f%%', [Model.AlertCount / Max(Model.TestCount, 1) * 100]));
    Lines.Add(Format('TP / FP / FN / TN: %d / %d / %d / %d',
      [Model.TP, Model.FP, Model.FN, Model.TN]));
    Lines.Add(Format('precision      : %.2f%%', [Model.Precision * 100]));
    Lines.Add(Format('recall         : %.2f%%', [Model.Recall * 100]));
    Lines.Add('');
    Lines.Add(Format('avg fraud loss : $%.2f', [Model.AvgFraudLoss]));
    Lines.Add(Format('review cost    : $%.2f', [Model.ReviewCost]));
    Lines.Add(Format('no-model loss  : $%.2f', [Model.NoModelCost]));
    Lines.Add(Format('model cost     : $%.2f', [Model.ModelCost]));
    Lines.Add(Format('savings        : $%.2f', [Model.Savings]));
    Lines.Add('');
    Lines.Add('The threshold is chosen on the training cost curve; test cost is an');
    Lines.Add('out-of-sample evaluation.  A real system must also cap the analyst');
    Lines.Add('queue, because a low threshold can turn fraud detection into noise.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildFraudChart(const Model: TFraudModel;
  const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 56;
  TOP_Y = 118;
  TOP_W = 540;
  TOP_H = 214;
  BOT_Y = 378;
  BOT_H = 150;
  PANEL_X = 620;
  PANEL_Y = 104;
  PANEL_W = 300;
  PANEL_H = 462;
var
  I: Integer;
  X1, Y1, PrevX, PrevY, MaxCost: Double;
  MarkerX, MarkerY: Double;

  function MapRecall(const R: Double): Double;
  begin
    Result := LEFT_X + R * TOP_W;
  end;

  function MapPrecision(const P: Double): Double;
  begin
    Result := TOP_Y + TOP_H - P * TOP_H;
  end;

  function MapCostX(const T: Double): Double;
  begin
    Result := LEFT_X + T * TOP_W;
  end;

  function MapCostY(const C: Double): Double;
  begin
    Result := BOT_Y + BOT_H - C / MaxCost * BOT_H;
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Fraud scoring - precision under an alert budget',
    'A model that flags half the traffic is not a model; it is a queue.',
    'Rare-event logit -> PR curve -> cost-minimizing threshold -> review savings.',
    DemoAccentRed);

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 30,
    DemoPanel);
  Result.DrawText('Precision-recall: the rare-event view', LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, 4, 5);
  DrawAxisLabels(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, '0', '1', '0', '1');
  Result.LineF(LEFT_X, MapPrecision(Model.BaseRate), LEFT_X + TOP_W,
    MapPrecision(Model.BaseRate), DemoMuted, False);
  PrevX := LEFT_X;
  PrevY := TOP_Y + TOP_H;
  for I := High(Model.PRX) downto 0 do
    begin
      X1 := MapRecall(Model.PRX[I]);
      Y1 := MapPrecision(Model.PRY[I]);
      if I = High(Model.PRX) then
          Result.LineF(X1, Y1, X1, Y1, DemoAccentRed, False)
      else
          Result.LineF(PrevX, PrevY, X1, Y1, DemoAccentRed, False);
      PrevX := X1;
      PrevY := Y1;
    end;
  MarkerX := MapRecall(Model.Recall);
  MarkerY := MapPrecision(Model.Precision);
  Result.FillRect(Round(MarkerX) - 4, Round(MarkerY) - 4, Round(MarkerX) + 5,
    Round(MarkerY) + 5, DemoAccentGreen);
  Result.DrawText('operating point', Round(MarkerX) + 6, Round(MarkerY) - 10, 9, DemoAccentGreen);
  Result.DrawText('recall', LEFT_X + TOP_W - 30, TOP_Y + TOP_H + 8, 9, DemoMuted);
  Result.DrawText('precision', LEFT_X - 38, TOP_Y + 4, 9, DemoMuted);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 30,
    DemoPanel);
  Result.DrawText('Expected cost vs alert threshold', LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, BOT_Y, TOP_W, BOT_H, 3, 5);
  MaxCost := Model.NoModelCost;
  if MaxCost < 1.0 then MaxCost := 1.0;
  PrevX := MapCostX(Model.CostX[0]);
  PrevY := MapCostY(Model.CostY[0]);
  for I := 0 to High(Model.CostX) do
    begin
      X1 := MapCostX(Model.CostX[I]);
      Y1 := MapCostY(Model.CostY[I]);
      if I = 0 then
          Result.LineF(X1, Y1, X1, Y1, DemoAccentAmber, False)
      else
          Result.LineF(PrevX, PrevY, X1, Y1, DemoAccentAmber, False);
      PrevX := X1;
      PrevY := Y1;
    end;
  MarkerX := MapCostX(Model.Threshold);
  MarkerY := MapCostY(Model.ModelCost);
  Result.FillRect(Round(MarkerX) - 4, Round(MarkerY) - 4, Round(MarkerX) + 5,
    Round(MarkerY) + 5, DemoAccentGreen);
  Result.DrawText('cost min', Round(MarkerX) + 6, Round(MarkerY) - 10, 9, DemoAccentGreen);
  Result.DrawText('threshold', LEFT_X + TOP_W - 52, BOT_Y + BOT_H + 8, 9, DemoMuted);
  Result.DrawText('cost', LEFT_X - 28, BOT_Y + 4, 9, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'At a single-digit base rate, accuracy hides the problem. The business needs ' +
    'precision at the analyst queue, not a larger confusion matrix.',
    'Card-not-present, account takeover, marketplace payouts, insurance claims.',
    'Logit -> rare-event PR-AUC -> cost threshold -> alert queue and dollar loss.',
    'Labels arrive late. Fraud adapts. A low threshold creates alert fatigue; ' +
    'a high one lets losses through. Review capacity must be explicit.',
    DemoAccentRed);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['ROC AUC', 'PR AUC', 'RECALL', 'LOSS SAVED'],
    [NumText(Model.ROCAUC, 3), NumText(Model.PRAUC, 3), FmtPct(Model.Recall, 1),
     FmtMoney(Model.Savings)],
    ['ranking', 'rare-event quality', 'fraud caught', 'vs no model'],
    DemoAccentRed);

  DrawDemoFooter(Result,
    'Synthetic transactions. Cost assumes a flat review cost and average fraud loss.');
end;

function ExportFraudCSV(const Model: TFraudModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('test_index,label,score');
    for I := 0 to High(Model.Scores) do
        Lines.Add(Format('%d,%d,%s', [I, Model.Labels[I], NumText(Model.Scores[I], 6)]));
    Lines.Add('');
    Lines.Add('rocauc,' + NumText(Model.ROCAUC, 4));
    Lines.Add('prauc,' + NumText(Model.PRAUC, 4));
    Lines.Add('threshold,' + NumText(Model.Threshold, 4));
    Lines.Add('savings,' + NumText(Model.Savings, 2));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Txns: TFraudTxns;
  Model: TFraudModel;
begin
  Result := nil;
  Model := Default(TFraudModel);
  try
    if not GenerateFraudTransactions(FRAUD_TXN_COUNT, 20261124, Txns) then
        Exit;
    if not TrainFraudModel(Txns, 20261124, Model) then
        Exit;
    Result := BuildFraudChart(Model, Width, Height);
  finally
    FreeFraudModel(Model);
  end;
end;

function RunSelfTest: string;
var
  Txns: TFraudTxns;
  Model: TFraudModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  Model := Default(TFraudModel);
  try
    Pass := GenerateFraudTransactions(FRAUD_TXN_COUNT, 20261124, Txns) and Pass;
    Pass := TrainFraudModel(Txns, 20261124, Model) and Pass;
    Lines.Add('FRAUD SCORING SELFTEST');
    Lines.Add('----------------------');
    Lines.Add(Format('transactions=%d', [Length(Txns)]));
    Lines.Add(Format('train=%d test=%d', [Model.TrainCount, Model.TestCount]));
    Lines.Add(Format('fraud_train=%d fraud_test=%d', [Model.TrainFraud, Model.TestFraud]));
    Lines.Add(Format('train_auc=%.4f', [Model.TrainAUC]));
    Lines.Add(Format('roc_auc=%.4f', [Model.ROCAUC]));
    Lines.Add(Format('pr_auc=%.4f', [Model.PRAUC]));
    Lines.Add(Format('base_rate=%.4f', [Model.BaseRate]));
    Lines.Add(Format('threshold=%.4f', [Model.Threshold]));
    Lines.Add(Format('alerts=%d', [Model.AlertCount]));
    Lines.Add(Format('tp=%d fp=%d fn=%d tn=%d', [Model.TP, Model.FP, Model.FN, Model.TN]));
    Lines.Add(Format('precision=%.4f recall=%.4f', [Model.Precision, Model.Recall]));
    Lines.Add(Format('no_model_cost=%.2f model_cost=%.2f savings=%.2f',
      [Model.NoModelCost, Model.ModelCost, Model.Savings]));
    if not Model.OK then Pass := False;
    if Model.ROCAUC < 0.72 then Pass := False;
    if Model.PRAUC < 0.40 then Pass := False;
    if Model.Recall < 0.30 then Pass := False;
    if Model.Savings <= 0 then Pass := False;
    if (Model.AlertCount / Max(Model.TestCount, 1)) > 0.25 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    FreeFraudModel(Model);
    Lines.Free;
  end;
end;

end.

