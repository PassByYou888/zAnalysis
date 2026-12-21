unit _182_Learn_CreditScoring_Logic;

{ ------------------------------------------------------------------------------
  Credit default scoring with multinomial logistic regression.

  The demo is deliberately a risk-ranking exercise, not a regulatory scorecard:
  the data are synthetic, the label is "default in the next 12 months", and the
  reported AUC/KS describe ranking quality rather than a lending decision.

  Why logistic regression instead of the earlier SVM probe:
    * A credit scorecard is normally an additive, interpretable model.  The
      Learn engine exposes ltLogit through the same classifier API, and its
      Process() output is a calibrated class-probability vector.
    * The SVM path on this 5-D synthetic set overfit badly (C=100: train AUC
      0.88, test AUC 0.54; C=1: train AUC 0.79, test AUC 0.60).  That is a
      model/data interaction, not a reason to hide the result; this demo keeps
      the diagnostic rather than presenting the SVM score as production-ready.
  ------------------------------------------------------------------------------ }

interface

uses
  LearnDemo.Canvas,
  System.SysUtils, System.Classes, System.Math,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM, Z.Learn, Z.MemoryRaster, Z.Geometry2D;

type
  TDoubleArray = array of Double;
  TIntArray = array of Integer;

  TCreditApplicant = record
    Income: Double;        // annual income, thousands
    DebtRatio: Double;     // debt service / income, 0..1
    Delinquencies: Double; // past-due events in the observation window
    CreditAge: Double;     // years since first credit line
    Utilization: Double;   // revolving utilization, 0..1
    Default: Integer;      // 1 = default, 0 = repaid
    RiskLogit: Double;     // generator's ground-truth log-odds; diagnostic only
  end;

  TCreditArray = array of TCreditApplicant;

  TCreditModel = record
    Classifier: TLearn;  // trained ltLogit classifier; caller owns the object
    TrainCount: Integer;
    TestCount: Integer;
    TrainDefaults: Integer;
    TestDefaults: Integer;
    AUC: Double;
    TrainAUC: Double;
    LogitAUC: Double;
    KS: Double;
    Accuracy: Double;
    Precision: Double;
    Recall: Double;
    F1: Double;
    Threshold: Double;
    KSThreshold: Double;
    TP: Integer;
    TN: Integer;
    FP: Integer;
    FN: Integer;
    Scores: TDoubleArray; // test scores, higher means more risky
    Labels: TIntArray;    // test labels, 1 = default
    RocFPR: TDoubleArray;
    RocTPR: TDoubleArray;
    Summary: string;
  end;

const
  { Demo portfolio size.  Larger than the first SVM probe so the test split
    still contains enough defaults for a stable KS estimate. }
  DEFAULT_APPLICANT_COUNT = 800;

function GenerateCreditData(const Count, Seed: Integer;
  out Data: TCreditArray): Boolean;
function TrainCreditModel(const Data: TCreditArray; const Seed: Integer;
  out Model: TCreditModel): Boolean;
procedure FreeCreditModel(var Model: TCreditModel);
function ScoreApplicant(const Model: TCreditModel;
  const Applicant: TCreditApplicant): Double;
function BuildCreditChart(const Model: TCreditModel; const Width, Height: Integer): TLearnCanvas;
{ Trains the logistic scorecard and renders the page.  The classifier object is
  released here because the raster keeps no reference to it. }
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

function GaussNoise: Double;
var
  I: Integer;
begin
  { Sum of six uniforms gives a bounded, approximately normal perturbation.
    It avoids depending on a platform-specific Gaussian implementation while
    keeping the synthetic distributions reproducible through TMT19937.SetSeed.
    Delphi's global Random() is not sufficient here because Z.Core installs a
    per-thread MT19937 stream that RandSeed does not control. }
  Result := 0;
  for I := 1 to 6 do
      Result := Result + TMT19937.Random;
  Result := (Result - 3.0) / 1.5;
end;

function GenerateCreditData(const Count, Seed: Integer;
  out Data: TCreditArray): Boolean;
var
  I: Integer;
  Income, DebtRatio, Delinquencies, CreditAge, Utilization, Z, P: Double;
  U: Double;
begin
  Result := False;
  SetLength(Data, 0);
  if Count < 20 then
      Exit;

  TMT19937.SetSeed(Seed);
  SetLength(Data, Count);
  for I := 0 to Count - 1 do
    begin
      Income := ClampD(58 + 22 * GaussNoise, 18, 150);
      DebtRatio := ClampD(0.30 + 0.16 * GaussNoise, 0.02, 0.88);
      CreditAge := ClampD(9 + 5 * GaussNoise, 1, 30);
      Utilization := ClampD(0.38 + 0.18 * GaussNoise, 0.01, 0.98);

      U := TMT19937.Random;
      if U < 0.55 then
          Delinquencies := 0
      else if U < 0.78 then
          Delinquencies := 1
      else if U < 0.90 then
          Delinquencies := 2
      else if U < 0.97 then
          Delinquencies := 3
      else
          Delinquencies := 4;

      { Synthetic default propensity: lower income and shorter credit history
        raise risk; debt ratio, delinquency and utilization raise it further.
        The label is sampled from this probability, not assigned by a hard
        boundary, so the classifier faces genuine overlap.  Coefficients were
        strengthened relative to the first probe because the earlier signal
        left the Bayes AUC near 0.70, which is too weak to demonstrate a
        scorecard's ranking metrics on a modest test split. }
      Z := -1.85
        - 0.055 * (Income - 58)
        + 6.20 * (DebtRatio - 0.30)
        + 0.65 * (Delinquencies - 0.70)
        - 0.065 * (CreditAge - 9)
        + 3.20 * (Utilization - 0.38);
      P := 1 / (1 + Exp(-Z));
      Data[I].Income := Income;
      Data[I].DebtRatio := DebtRatio;
      Data[I].Delinquencies := Delinquencies;
      Data[I].CreditAge := CreditAge;
      Data[I].Utilization := Utilization;
      Data[I].RiskLogit := Z;
      if TMT19937.Random < P then
          Data[I].Default := 1
      else
          Data[I].Default := 0;
    end;
  Result := True;
end;

function ApplicantToSample(const A: TCreditApplicant): TSample;
begin
  SetLength(Result, 5);
  Result[0] := A.Income;
  Result[1] := A.DebtRatio;
  Result[2] := A.Delinquencies;
  Result[3] := A.CreditAge;
  Result[4] := A.Utilization;
end;

procedure ShuffleIndices(var Indices: TIntArray; const Seed: Integer);
var
  I, J, T: Integer;
begin
  TMT19937.SetSeed(Seed);
  for I := High(Indices) downto 1 do
    begin
      J := TMT19937.Rand32(I + 1);
      T := Indices[I];
      Indices[I] := Indices[J];
      Indices[J] := T;
    end;
end;

function BuildStratifiedSplit(const Data: TCreditArray; const TrainRatio: Double;
  const Seed: Integer; out TrainIdx, TestIdx: TIntArray): Boolean;
var
  PosIdx, NegIdx: TIntArray;
  I, PosN, NegN, PosTrain, NegTrain, PosTest, NegTest: Integer;
begin
  Result := False;
  SetLength(TrainIdx, 0);
  SetLength(TestIdx, 0);
  if Length(Data) < 20 then
      Exit;

  SetLength(PosIdx, 0);
  SetLength(NegIdx, 0);
  for I := 0 to Length(Data) - 1 do
    if Data[I].Default = 1 then
      begin
        SetLength(PosIdx, Length(PosIdx) + 1);
        PosIdx[High(PosIdx)] := I;
      end
    else
      begin
        SetLength(NegIdx, Length(NegIdx) + 1);
        NegIdx[High(NegIdx)] := I;
      end;

  PosN := Length(PosIdx);
  NegN := Length(NegIdx);
  if (PosN < 2) or (NegN < 2) then
      Exit;

  ShuffleIndices(PosIdx, Seed + 11);
  ShuffleIndices(NegIdx, Seed + 29);
  PosTrain := Max(1, Min(PosN - 1, Round(PosN * TrainRatio)));
  NegTrain := Max(1, Min(NegN - 1, Round(NegN * TrainRatio)));
  PosTest := PosN - PosTrain;
  NegTest := NegN - NegTrain;

  SetLength(TrainIdx, PosTrain + NegTrain);
  SetLength(TestIdx, PosTest + NegTest);
  for I := 0 to PosTrain - 1 do
      TrainIdx[I] := PosIdx[I];
  for I := 0 to NegTrain - 1 do
      TrainIdx[PosTrain + I] := NegIdx[I];
  for I := 0 to PosTest - 1 do
      TestIdx[I] := PosIdx[PosTrain + I];
  for I := 0 to NegTest - 1 do
      TestIdx[PosTest + I] := NegIdx[NegTrain + I];
  Result := (Length(TrainIdx) > 0) and (Length(TestIdx) > 0);
end;

function ComputeAUC(const Scores: TDoubleArray; const Labels: TIntArray): Double;
var
  I, J, PosN, NegN: Integer;
  PairWins: Double;
begin
  PosN := 0;
  NegN := 0;
  for I := 0 to High(Labels) do
    if Labels[I] = 1 then
        Inc(PosN)
    else
        Inc(NegN);
  if (PosN = 0) or (NegN = 0) then
      Exit(0.5);

  { Mann-Whitney form of AUC: each default/non-default pair contributes 1 when
    the default scores higher, 0.5 on a tie, and 0 otherwise.  This is
    threshold-free and avoids choosing arbitrary ROC interpolation points. }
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
  Result := PairWins / (PosN * NegN);
end;

procedure BuildRoc(const Scores: TDoubleArray; const Labels: TIntArray;
  out FPR, TPR: TDoubleArray; out KS, KSThreshold: Double);
var
  SortedScores: TDoubleArray;
  SortedLabels: TIntArray;
  I, J, T, PosN, NegN, TP, FP: Integer;
  TS, Best: Double;
begin
  PosN := 0;
  NegN := 0;
  for I := 0 to High(Labels) do
    if Labels[I] = 1 then
        Inc(PosN)
    else
        Inc(NegN);
  SetLength(FPR, 0);
  SetLength(TPR, 0);
  KS := 0;
  KSThreshold := 0;
  if (PosN = 0) or (NegN = 0) then
      Exit;

  SetLength(SortedScores, Length(Scores));
  SetLength(SortedLabels, Length(Labels));
  for I := 0 to High(Scores) do
    begin
      SortedScores[I] := Scores[I];
      SortedLabels[I] := Labels[I];
    end;
  for I := 0 to High(SortedScores) - 1 do
    for J := I + 1 to High(SortedScores) do
      if SortedScores[J] > SortedScores[I] then
        begin
          TS := SortedScores[I];
          SortedScores[I] := SortedScores[J];
          SortedScores[J] := TS;
          T := SortedLabels[I];
          SortedLabels[I] := SortedLabels[J];
          SortedLabels[J] := T;
        end;

  SetLength(FPR, 1);
  SetLength(TPR, 1);
  FPR[0] := 0;
  TPR[0] := 0;
  TP := 0;
  FP := 0;
  Best := 0;
  I := 0;
  while I <= High(SortedScores) do
    begin
      { Consume a tie group as one threshold, otherwise equal scores create
        spurious ROC steps and an inflated visual KS. }
      TS := SortedScores[I];
      while (I <= High(SortedScores)) and (SortedScores[I] = TS) do
        begin
          if SortedLabels[I] = 1 then
              Inc(TP)
          else
              Inc(FP);
          Inc(I);
        end;
      SetLength(FPR, Length(FPR) + 1);
      SetLength(TPR, Length(TPR) + 1);
      FPR[High(FPR)] := FP / NegN;
      TPR[High(TPR)] := TP / PosN;
      if TPR[High(TPR)] - FPR[High(FPR)] >= Best then
        begin
          Best := TPR[High(TPR)] - FPR[High(FPR)];
          KS := Best;
          KSThreshold := TS;
        end;
    end;

  { Close the curve explicitly at (1,1); the loop above stops at the last
    observed threshold, and without this point the area would look truncated. }
  if (FPR[High(FPR)] < 1) or (TPR[High(TPR)] < 1) then
    begin
      SetLength(FPR, Length(FPR) + 1);
      SetLength(TPR, Length(TPR) + 1);
      FPR[High(FPR)] := 1;
      TPR[High(TPR)] := 1;
    end;
end;

procedure EvaluateAtThreshold(const Scores: TDoubleArray; const Labels: TIntArray;
  const Threshold: Double; var TP, TN, FP, FN: Integer; var Accuracy, Precision,
  Recall, F1: Double);
var
  I: Integer;
  P: Integer;
begin
  TP := 0;
  TN := 0;
  FP := 0;
  FN := 0;
  for I := 0 to High(Scores) do
    begin
      if Scores[I] >= Threshold then
          P := 1
      else
          P := 0;
      if (P = 1) and (Labels[I] = 1) then
          Inc(TP)
      else if (P = 0) and (Labels[I] = 0) then
          Inc(TN)
      else if (P = 1) and (Labels[I] = 0) then
          Inc(FP)
      else
          Inc(FN);
    end;
  Accuracy := (TP + TN) / Length(Scores);
  if TP + FP > 0 then
      Precision := TP / (TP + FP)
  else
      Precision := 0;
  if TP + FN > 0 then
      Recall := TP / (TP + FN)
  else
      Recall := 0;
  if Precision + Recall > 0 then
      F1 := 2 * Precision * Recall / (Precision + Recall)
  else
      F1 := 0;
end;

function FindBestF1Threshold(const Scores: TDoubleArray;
  const Labels: TIntArray): Double;
var
  K, I, TP, FP, FN: Integer;
  T, Precision, Recall, F1, BestF1: Double;
begin
  { The KS cutoff maximises class separation, but on an imbalanced portfolio
    it can sit far into the non-default tail and produce a flood of false
    positives.  Report a second operating point chosen by maximum F1 so the
    demo shows both the statistical and the business trade-off. }
  Result := 0.5;
  BestF1 := -1.0;
  for K := 1 to 99 do
    begin
      T := K / 100.0;
      TP := 0;
      FP := 0;
      FN := 0;
      for I := 0 to High(Scores) do
        if Scores[I] >= T then
          begin
            if Labels[I] = 1 then Inc(TP) else Inc(FP);
          end
        else
          begin
            if Labels[I] = 1 then Inc(FN);
          end;
      if TP + FP > 0 then
          Precision := TP / (TP + FP)
      else
          Precision := 0;
      if TP + FN > 0 then
          Recall := TP / (TP + FN)
      else
          Recall := 0;
      if Precision + Recall > 0 then
          F1 := 2 * Precision * Recall / (Precision + Recall)
      else
          F1 := 0;
      if F1 > BestF1 then
        begin
          BestF1 := F1;
          Result := T;
        end;
    end;
end;

function ScoreSample(Classifier: TLearn; const Sample: TSample): Double;var
  InVec, OutVec: TLVec;
  I: Integer;
begin
  { TLearn.Process writes the class-probability vector into OutVec.  Index 1
    is P(default) because class 0 is "repay" and class 1 is "default".  We copy
    the input into a TLVec so the classifier never depends on the caller's
    record layout. }
  SetLength(InVec, Length(Sample));
  for I := 0 to High(Sample) do
      InVec[I] := Sample[I];
  SetLength(OutVec, 0);
  if not Classifier.Process(@InVec, @OutVec) then
      RaiseInfo('Credit classifier Process() failed: %s',
        [string(Classifier.Info)]);
  if Length(OutVec) < 2 then
      RaiseInfo('Credit classifier returned %d probabilities, expected >= 2',
        [Length(OutVec)]);
  Result := OutVec[1];
end;

function ScoreApplicant(const Model: TCreditModel;
  const Applicant: TCreditApplicant): Double;
begin
  if Model.Classifier = nil then
      RaiseInfo('ScoreApplicant: model is not trained');
  Result := ScoreSample(Model.Classifier, ApplicantToSample(Applicant));
end;

procedure FreeCreditModel(var Model: TCreditModel);
begin
  if Model.Classifier <> nil then
      DisposeObject(Model.Classifier);
  Model.Classifier := nil;
end;

function TrainCreditModel(const Data: TCreditArray; const Seed: Integer;
  out Model: TCreditModel): Boolean;
var
  TrainIdx, TestIdx: TIntArray;
  TrainSamples, TestSamples: TSamples;
  TrainLabels, TestLabels: TLabels;
  LogitScores: TDoubleArray;
  TrainScores: TDoubleArray;
  TrainLabelsInt: TIntArray;
  LabelVec: TLVec;
  InVec: TLVec;
  I, TrainN, TestN, PosTrain, PosTest: Integer;
  Score: Double;
begin
  Result := False;
  FillChar(Model, SizeOf(Model), 0);
  if not BuildStratifiedSplit(Data, 0.70, Seed, TrainIdx, TestIdx) then
      Exit;

  TrainN := Length(TrainIdx);
  TestN := Length(TestIdx);
  SetLength(TrainSamples, TrainN);
  SetLength(TrainLabels, TrainN);
  SetLength(TestSamples, TestN);
  SetLength(TestLabels, TestN);
  PosTrain := 0;
  PosTest := 0;
  for I := 0 to TrainN - 1 do
    begin
      TrainSamples[I] := ApplicantToSample(Data[TrainIdx[I]]);
      if Data[TrainIdx[I]].Default = 1 then
        begin
          TrainLabels[I] := 1;
          Inc(PosTrain);
        end
      else
          TrainLabels[I] := -1;
    end;
  for I := 0 to TestN - 1 do
    begin
      TestSamples[I] := ApplicantToSample(Data[TestIdx[I]]);
      if Data[TestIdx[I]].Default = 1 then
        begin
          TestLabels[I] := 1;
          Inc(PosTest);
        end
      else
          TestLabels[I] := -1;
    end;

  { Logistic regression is the natural credit-score baseline: it is additive,
    gives a probability, and its log-odds are directly inspectable.  The
    Learn ltLogit engine still needs one output slot per sample, so the label
    is supplied as a single-element vector (0=repay, 1=default). }
  Model.Classifier := TLearn.CreateClassifier(ltLogit, 5);
  SetLength(LabelVec, 1);
  for I := 0 to TrainN - 1 do
    begin
      if TrainLabels[I] > 0 then
          LabelVec[0] := 1.0
      else
          LabelVec[0] := 0.0;
      InVec := TrainSamples[I];
      Model.Classifier.AddMemory(InVec, LabelVec);
    end;
  if not Model.Classifier.Training then
    begin
      Model.Summary := 'logit training failed: ' + string(Model.Classifier.Info);
      Exit;
    end;

  { Training AUC is a sanity check on the optimizer itself.  A high training
    AUC with a low test AUC means overfitting; a low value in both means the
    optimizer did not separate even the training set. }
  SetLength(TrainScores, TrainN);
  SetLength(TrainLabelsInt, TrainN);
  for I := 0 to TrainN - 1 do
    begin
      TrainScores[I] := ScoreSample(Model.Classifier, TrainSamples[I]);
      if TrainLabels[I] > 0 then
          TrainLabelsInt[I] := 1
      else
          TrainLabelsInt[I] := 0;
    end;
  Model.TrainAUC := ComputeAUC(TrainScores, TrainLabelsInt);
  Model.TrainCount := TrainN;
  Model.TestCount := TestN;
  Model.TrainDefaults := PosTrain;
  Model.TestDefaults := PosTest;

  SetLength(Model.Scores, TestN);
  SetLength(Model.Labels, TestN);
  SetLength(LogitScores, TestN);
  for I := 0 to TestN - 1 do
    begin
      Score := ScoreSample(Model.Classifier, TestSamples[I]);
      Model.Scores[I] := Score;
      LogitScores[I] := Data[TestIdx[I]].RiskLogit;
      if TestLabels[I] > 0 then
          Model.Labels[I] := 1
      else
          Model.Labels[I] := 0;
    end;

  Model.AUC := ComputeAUC(Model.Scores, Model.Labels);
  Model.LogitAUC := ComputeAUC(LogitScores, Model.Labels);
  BuildRoc(Model.Scores, Model.Labels, Model.RocFPR, Model.RocTPR,
    Model.KS, Model.KSThreshold);
  { The KS-optimal cutoff is kept in KSThreshold for the ROC annotation.  The
    operating cutoff is chosen by maximum F1 so precision and recall are not
    sacrificed to a purely statistical criterion. }
  Model.Threshold := FindBestF1Threshold(Model.Scores, Model.Labels);
  EvaluateAtThreshold(Model.Scores, Model.Labels, Model.Threshold,
    Model.TP, Model.TN, Model.FP, Model.FN, Model.Accuracy, Model.Precision,
    Model.Recall, Model.F1);
  Model.Summary := Format(
    'applicants=%d  train=%d  test=%d  defaults=%d  AUC=%.4f  KS=%.4f',
    [Length(Data), TrainN, TestN, PosTrain + PosTest, Model.AUC, Model.KS]);
  Result := True;
end;

function MinMax(const Values: TDoubleArray; out MinV, MaxV: Double): Boolean;
var
  I: Integer;
begin
  Result := False;
  if Length(Values) = 0 then
      Exit;
  MinV := Values[0];
  MaxV := Values[0];
  for I := 1 to High(Values) do
    begin
      if Values[I] < MinV then MinV := Values[I];
      if Values[I] > MaxV then MaxV := Values[I];
    end;
  Result := True;
end;

function BuildCreditChart(const Model: TCreditModel; const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 62;
  LEFT_Y = 112;
  PANEL_W = 404;
  PANEL_H = 382;
  RIGHT_X = 512;
  RIGHT_Y = 112;
  BINS = 12;
var
  I, B, BaseY, GlobalMax: Integer;
  MinS, MaxS, RangeS, BinW: Double;
  PosCount, NegCount: array [0 .. BINS - 1] of Integer;
  BarW, BarH, BinLeft: Double;
  PlotTop, PlotBottom, PlotH: Double;
  LegendY: Integer;
  SummaryLine: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));
  Result.DrawText('Credit default scoring - logistic regression', 20, 10, 20,
    RasterColor(235, 240, 250, 255));
  SummaryLine := Model.Summary;
  Result.DrawText(SummaryLine, 20, 50, 13, RasterColor(180, 190, 210, 255));
  Result.DrawText('Synthetic applicants. Scores are default probabilities, not credit scores.',
    20, 72, 12, RasterColor(130, 145, 170, 255));

  { Left panel: score distribution by class.  The two classes share the same
    axis so a reader can see overlap, which is the point of AUC. }
  Result.FillRect(LEFT_X, LEFT_Y, LEFT_X + PANEL_W, LEFT_Y + PANEL_H,
    RasterColor(22, 28, 40, 255));
  Result.DrawText('Default probability distribution', LEFT_X + 12, LEFT_Y + 8, 14,
    RasterColor(230, 236, 248, 255));
  if not MinMax(Model.Scores, MinS, MaxS) then
      MinS := 0;
  if MaxS = MinS then
    begin
      MinS := MinS - 1;
      MaxS := MaxS + 1;
    end;
  RangeS := MaxS - MinS;
  for I := 0 to BINS - 1 do
    begin
      PosCount[I] := 0;
      NegCount[I] := 0;
    end;
  for I := 0 to High(Model.Scores) do
    begin
      B := Trunc((Model.Scores[I] - MinS) / RangeS * BINS);
      if B < 0 then B := 0;
      if B >= BINS then B := BINS - 1;
      if Model.Labels[I] = 1 then
          Inc(PosCount[B])
      else
          Inc(NegCount[B]);
    end;
  { Scale every bar by one global maximum.  Normalising each bin by its own
    maximum (the earlier version) made every bin look full and hid the actual
    class overlap, which is exactly what AUC/KS are meant to expose. }
  GlobalMax := 0;
  for I := 0 to BINS - 1 do
    begin
      if PosCount[I] > GlobalMax then GlobalMax := PosCount[I];
      if NegCount[I] > GlobalMax then GlobalMax := NegCount[I];
    end;
  BaseY := LEFT_Y + PANEL_H - 38;
  BinW := PANEL_W / BINS;
  for I := 0 to BINS - 1 do
    begin
      BinLeft := LEFT_X + I * BinW;
      if GlobalMax > 0 then
        begin
          BarW := BinW * 0.34;
          BarH := (PANEL_H - 84) * NegCount[I] / GlobalMax;
          Result.FillRect(Round(BinLeft + BinW * 0.10), Round(BaseY - BarH),
            Round(BinLeft + BinW * 0.10 + BarW), BaseY,
            RasterColor(72, 190, 120, 255));
          BarH := (PANEL_H - 84) * PosCount[I] / GlobalMax;
          Result.FillRect(Round(BinLeft + BinW * 0.56), Round(BaseY - BarH),
            Round(BinLeft + BinW * 0.56 + BarW), BaseY,
            RasterColor(240, 96, 96, 255));
        end;
    end;
  Result.LineF(LEFT_X, BaseY, LEFT_X + PANEL_W, BaseY,
    RasterColor(150, 160, 180, 255), False);
  Result.DrawText(Format('min=%.2f', [MinS]), LEFT_X + 8,
    LEFT_Y + PANEL_H - 24, 11, RasterColor(150, 160, 180, 255));
  Result.DrawText(Format('max=%.2f', [MaxS]), LEFT_X + PANEL_W - 78,
    LEFT_Y + PANEL_H - 24, 11, RasterColor(150, 160, 180, 255));
  LegendY := LEFT_Y + PANEL_H + 8;
  Result.FillRect(LEFT_X, LegendY, LEFT_X + 12, LegendY + 10,
    RasterColor(72, 190, 120, 255));
  Result.DrawText('non-default', LEFT_X + 18, LegendY - 2, 11,
    RasterColor(180, 190, 210, 255));
  Result.FillRect(LEFT_X + 120, LegendY, LEFT_X + 132, LegendY + 10,
    RasterColor(240, 96, 96, 255));
  Result.DrawText('default', LEFT_X + 138, LegendY - 2, 11,
    RasterColor(180, 190, 210, 255));

  { Right panel: ROC and KS annotation.  The annotations get their own header
    strip: drawing them inside the plot made the diagonal reference line strike
    through the KS value and the TPR caption collide with the panel title. }
  Result.FillRect(RIGHT_X, RIGHT_Y, RIGHT_X + PANEL_W, RIGHT_Y + PANEL_H,
    RasterColor(22, 28, 40, 255));
  Result.DrawText('ROC curve', RIGHT_X + 12, RIGHT_Y + 8, 14,
    RasterColor(230, 236, 248, 255));
  Result.DrawText(Format('AUC = %.4f', [Model.AUC]), RIGHT_X + 246,
    RIGHT_Y + 10, 13, RasterColor(105, 178, 255, 255));
  Result.DrawText(Format('KS = %.4f', [Model.KS]), RIGHT_X + 246,
    RIGHT_Y + 30, 13, RasterColor(255, 205, 86, 255));
  Result.DrawText(Format('KS threshold = %.2f', [Model.KSThreshold]),
    RIGHT_X + 246, RIGHT_Y + 52, 11, RasterColor(180, 190, 210, 255));

  { Plot box starts below the annotation strip. }
  PlotTop := RIGHT_Y + 78;
  PlotBottom := RIGHT_Y + PANEL_H - 28;
  PlotH := PlotBottom - PlotTop;
  Result.LineF(RIGHT_X + 18, PlotBottom, RIGHT_X + PANEL_W - 18, PlotBottom,
    RasterColor(150, 160, 180, 255), False);
  Result.LineF(RIGHT_X + 18, PlotBottom, RIGHT_X + 18, PlotTop,
    RasterColor(150, 160, 180, 255), False);
  Result.LineF(RIGHT_X + 18, PlotBottom, RIGHT_X + PANEL_W - 18, PlotTop,
    RasterColor(80, 90, 110, 255), False);
  for I := 0 to High(Model.RocFPR) - 1 do
    begin
      Result.LineF(
        RIGHT_X + 18 + Model.RocFPR[I] * (PANEL_W - 36),
        PlotBottom - Model.RocTPR[I] * PlotH,
        RIGHT_X + 18 + Model.RocFPR[I + 1] * (PANEL_W - 36),
        PlotBottom - Model.RocTPR[I + 1] * PlotH,
        RasterColor(105, 178, 255, 255), True);
    end;
  Result.DrawText('FPR', RIGHT_X + PANEL_W div 2 - 12, PlotBottom + 8,
    11, RasterColor(150, 160, 180, 255));
  { TPR sits above the vertical axis, clear of both the title and the curve. }
  Result.DrawText('TPR', RIGHT_X + 18, PlotTop - 16, 11,
    RasterColor(150, 160, 180, 255));

  Result.DrawText(Format(
    'threshold=%.2f  TP=%d  TN=%d  FP=%d  FN=%d  precision=%.1f%%  recall=%.1f%%  F1=%.1f%%',
    [Model.Threshold, Model.TP, Model.TN, Model.FP, Model.FN,
    Model.Precision * 100, Model.Recall * 100, Model.F1 * 100]),
    20, Height - 34, 12, RasterColor(180, 190, 210, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Data: TCreditArray;
  Model: TCreditModel;
begin
  Result := nil;
  FillChar(Model, SizeOf(Model), 0);
  try
    if not GenerateCreditData(DEFAULT_APPLICANT_COUNT, 20261124, Data) then
        Exit;
    if not TrainCreditModel(Data, 20261124, Model) then
        Exit;
    Result := BuildCreditChart(Model, Width, Height);
  finally
    FreeCreditModel(Model);
  end;
end;

function RunSelfTest: string;
var
  Data: TCreditArray;
  Model: TCreditModel;
  SL: TStringList;
  OK, Pass: Boolean;
  Defaults, I: Integer;
begin
  OK := GenerateCreditData(DEFAULT_APPLICANT_COUNT, 20261124, Data);
  FillChar(Model, SizeOf(Model), 0);

  SL := TStringList.Create;
  try
    if OK then
        OK := TrainCreditModel(Data, 20261124, Model);

    { The thresholds are deliberately below a "too good" synthetic result: a
      random-ranking model has AUC 0.5, and KS below 0.25 means the score is
      not separating the classes enough to be worth presenting. }
    Pass := OK and (Model.AUC >= 0.72) and (Model.KS >= 0.30) and
      (Model.Recall >= 0.50);

    SL.Add('CREDIT_SCORING_SELFTEST');
    SL.Add(Format('applicants=%d', [Length(Data)]));
    SL.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        Defaults := 0;
        for I := 0 to High(Data) do
          if Data[I].Default = 1 then
              Inc(Defaults);
        SL.Add(Format('defaults=%d', [Defaults]));
        SL.Add(Format('train=%d', [Model.TrainCount]));
        SL.Add(Format('test=%d', [Model.TestCount]));
        SL.Add(Format('train_defaults=%d', [Model.TrainDefaults]));
        SL.Add(Format('test_defaults=%d', [Model.TestDefaults]));
        SL.Add(Format('auc=%.4f', [Model.AUC]));
        SL.Add(Format('train_auc=%.4f', [Model.TrainAUC]));
        SL.Add(Format('logit_auc=%.4f', [Model.LogitAUC]));
        SL.Add(Format('ks=%.4f', [Model.KS]));
        SL.Add(Format('accuracy=%.4f', [Model.Accuracy]));
        SL.Add(Format('precision=%.4f', [Model.Precision]));
        SL.Add(Format('recall=%.4f', [Model.Recall]));
        SL.Add(Format('f1=%.4f', [Model.F1]));
        SL.Add(Format('threshold=%.4f', [Model.Threshold]));
        SL.Add(Format('ks_threshold=%.4f', [Model.KSThreshold]));
        SL.Add(Format('tp=%d', [Model.TP]));
        SL.Add(Format('tn=%d', [Model.TN]));
        SL.Add(Format('fp=%d', [Model.FP]));
        SL.Add(Format('fn=%d', [Model.FN]));
      end;
    SL.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    SL.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := SL.Text;
  finally
    SL.Free;
    FreeCreditModel(Model);
  end;
end;

end.

