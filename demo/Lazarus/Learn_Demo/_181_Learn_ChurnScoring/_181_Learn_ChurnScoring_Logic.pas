unit _181_Learn_ChurnScoring_Logic;

{$MODE DELPHI}{$H+}

{ Lazarus/FPC port: Delphi mode plus unprefixed RTL unit names; chart code untouched. }

{ Subscription churn demo with a business-capacity operating point.

  Propensity is not treatment.  The model ranks who is likely to leave; the
  demo then fixes the contact budget at the top 20% of test customers and
  reports capture, precision, lift and an explicit save-value assumption. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM, Z.Learn, Z.MemoryRaster,
  LearnDemo.Compat;

const
  CHURN_CUSTOMER_COUNT = 700;
  CHURN_FEATURES = 6;
  CHURN_CHART_WIDTH = 940;
  CHURN_CHART_HEIGHT = 680;

type
  TDoubleArray = array of Double;
  TIntArray = array of Integer;

  TChurnCustomer = record
    Tenure: Double;
    MonthlySpend: Double;
    SupportTickets: Double;
    UsageScore: Double;
    Discount: Double;
    MonthToMonth: Double;
    Churn: Integer;
    TrueLogit: Double;
  end;

  TChurnCustomers = array of TChurnCustomer;

  TChurnModel = record
    OK: Boolean;
    Message: string;
    Classifier: TLearn;
    TrainCount: Integer;
    TestCount: Integer;
    TrainChurn: Integer;
    TestChurn: Integer;
    TrainAUC: Double;
    AUC: Double;
    BaseRate: Double;
    Threshold: Double;
    ContactCount: Integer;
    TP: Integer;
    TN: Integer;
    FP: Integer;
    FN: Integer;
    Precision: Double;
    Recall: Double;
    Lift: Double;
    ExpectedSave: Double;
    Scores: TDoubleArray;
    Labels: TIntArray;
    GainsX: TDoubleArray;
    GainsY: TDoubleArray;
  end;

function GenerateChurnCustomers(const Count, Seed: Integer;
  out Customers: TChurnCustomers): Boolean;
function TrainChurnModel(const Customers: TChurnCustomers;
  const Seed: Integer; out Model: TChurnModel): Boolean;
procedure FreeChurnModel(var Model: TChurnModel);
function BuildChurnChart(const Model: TChurnModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildChurnText(const Customers: TChurnCustomers): string;
function BuildChurnReport(const Model: TChurnModel): string;
function ExportChurnCSV(const Customers: TChurnCustomers;
  const Model: TChurnModel; const FileName: string): Boolean;
{ Trains the model and renders the page.  The model is released here because
  the raster does not keep a reference to it. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function NumText(const V: Double; const Digits: Integer = 4): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 12) then
      D := 4;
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

function GenerateChurnCustomers(const Count, Seed: Integer;
  out Customers: TChurnCustomers): Boolean;
var
  I: Integer;
  Tenure, Spend, Tickets, Usage, Discount, M2M, Z, P: Double;
  U: Double;
begin
  Result := False;
  SetLength(Customers, 0);
  if Count < 60 then Exit;
  TMT19937.SetSeed(Seed);
  SetLength(Customers, Count);
  for I := 0 to Count - 1 do
    begin
      Tenure := ClampD(24.0 + 13.0 * GaussNoise, 1.0, 72.0);
      Spend := ClampD(74.0 + 22.0 * GaussNoise, 18.0, 180.0);
      Usage := ClampD(0.56 + 0.20 * GaussNoise, 0.02, 1.0);
      Discount := ClampD(0.10 + 0.06 * GaussNoise, 0.0, 0.35);
      U := TMT19937.Random;
      if U < 0.62 then
          M2M := 1.0
      else
          M2M := 0.0;
      U := TMT19937.Random;
      if U < 0.55 then Tickets := 0
      else if U < 0.78 then Tickets := 1
      else if U < 0.91 then Tickets := 2
      else if U < 0.97 then Tickets := 3
      else Tickets := 4;

      { Churn propensity: short tenure, low usage, month-to-month and support
        friction raise risk; higher spend is mildly protective (more embedded). }
      Z := -1.08
        - 0.066 * (Tenure - 24.0)
        - 3.10 * (Usage - 0.56)
        + 0.28 * (Tickets - 0.8)
        - 0.006 * (Spend - 74.0)
        + 1.18 * (M2M - 0.62)
        - 0.48 * (Discount - 0.10);
      P := 1.0 / (1.0 + Exp(-Z));
      Customers[I].Tenure := Tenure;
      Customers[I].MonthlySpend := Spend;
      Customers[I].SupportTickets := Tickets;
      Customers[I].UsageScore := Usage;
      Customers[I].Discount := Discount;
      Customers[I].MonthToMonth := M2M;
      Customers[I].TrueLogit := Z;
      if TMT19937.Random < P then
          Customers[I].Churn := 1
      else
          Customers[I].Churn := 0;
    end;
  Result := True;
end;

function CustomerToSample(const C: TChurnCustomer): TSample;
begin
  SetLength(Result, CHURN_FEATURES);
  Result[0] := C.Tenure;
  Result[1] := C.MonthlySpend;
  Result[2] := C.SupportTickets;
  Result[3] := C.UsageScore;
  Result[4] := C.Discount;
  Result[5] := C.MonthToMonth;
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

function BuildStratifiedSplit(const Customers: TChurnCustomers;
  const TrainRatio: Double; const Seed: Integer;
  out TrainIdx, TestIdx: TIntArray): Boolean;
var
  I, TrainMod: Integer;
begin
  Result := False;
  SetLength(TrainIdx, 0);
  SetLength(TestIdx, 0);
  if Length(Customers) < 60 then Exit;
  TrainMod := Max(1, Min(9, Round(TrainRatio * 10.0)));
  SetLength(TrainIdx, 0);
  SetLength(TestIdx, 0);
  for I := 0 to High(Customers) do
    if (I mod 10) < TrainMod then
      begin
        SetLength(TrainIdx, Length(TrainIdx) + 1);
        TrainIdx[High(TrainIdx)] := I;
      end
    else
      begin
        SetLength(TestIdx, Length(TestIdx) + 1);
        TestIdx[High(TestIdx)] := I;
      end;
  Result := (Length(TrainIdx) > 0) and (Length(TestIdx) > 0);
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

function ScoreSample(Classifier: TLearn; const Sample: TSample): Double;
var
  InVec, OutVec: TLVec;
  I: Integer;
begin
  SetLength(InVec, Length(Sample));
  for I := 0 to High(Sample) do InVec[I] := Sample[I];
  SetLength(OutVec, 0);
  if not Classifier.Process(@InVec, @OutVec) then
      RaiseInfo('Churn classifier Process() failed: %s', [string(Classifier.Info)]);
  if Length(OutVec) < 2 then
      RaiseInfo('Churn classifier returned %d probabilities', [Length(OutVec)]);
  Result := OutVec[1];
end;

procedure SortScoresDescending(var Scores: TDoubleArray;
  var Labels: TIntArray; var SourceIndex: TIntArray);
var
  I, J, TI: Integer;
  TD: Double;
begin
  for I := 0 to High(Scores) - 1 do
    for J := I + 1 to High(Scores) do
      if Scores[J] > Scores[I] then
        begin
          TD := Scores[I]; Scores[I] := Scores[J]; Scores[J] := TD;
          TI := Labels[I]; Labels[I] := Labels[J]; Labels[J] := TI;
          TI := SourceIndex[I]; SourceIndex[I] := SourceIndex[J]; SourceIndex[J] := TI;
        end;
end;

function TrainChurnModel(const Customers: TChurnCustomers;
  const Seed: Integer; out Model: TChurnModel): Boolean;
var
  TrainIdx, TestIdx, SortedIdx: TIntArray;
  TrainSamples, TestSamples: TSamples;
  TrainLabels: TLabels;
  LabelVec, InVec: TLVec;
  TrainScores: TDoubleArray;
  TrainLabelsInt: TIntArray;
  I, TrainN, TestN, PosTrain, PosTest, ContactN, TPCount, Cut, PrevCut: Integer;
  BaseRate, Threshold: Double;
begin
  Result := False;
  Model := Default(TChurnModel);
  Model.Message := '';
  if not BuildStratifiedSplit(Customers, 0.70, Seed, TrainIdx, TestIdx) then
    begin
      Model.Message := 'stratified split failed';
      Exit;
    end;
  TrainN := Length(TrainIdx);
  TestN := Length(TestIdx);
  SetLength(TrainSamples, TrainN);
  SetLength(TrainLabels, TrainN);
  SetLength(TestSamples, TestN);
  PosTrain := 0;
  PosTest := 0;
  for I := 0 to TrainN - 1 do
    begin
      TrainSamples[I] := CustomerToSample(Customers[TrainIdx[I]]);
      if Customers[TrainIdx[I]].Churn = 1 then
        begin
          TrainLabels[I] := 1;
          Inc(PosTrain);
        end
      else
          TrainLabels[I] := -1;
    end;
  for I := 0 to TestN - 1 do
    begin
      TestSamples[I] := CustomerToSample(Customers[TestIdx[I]]);
      if Customers[TestIdx[I]].Churn = 1 then
          Inc(PosTest);
    end;

  Model.Classifier := TLearn.CreateClassifier(ltLogit, CHURN_FEATURES);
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
  Model.TrainChurn := PosTrain;
  Model.TestChurn := PosTest;

  SetLength(Model.Scores, TestN);
  SetLength(Model.Labels, TestN);
  SetLength(SortedIdx, TestN);
  for I := 0 to TestN - 1 do
    begin
      Model.Scores[I] := ScoreSample(Model.Classifier, TestSamples[I]);
      SortedIdx[I] := I;
      if Customers[TestIdx[I]].Churn = 1 then Model.Labels[I] := 1
      else Model.Labels[I] := 0;
    end;
  Model.AUC := ComputeAUC(Model.Scores, Model.Labels);
  BaseRate := PosTest / Max(TestN, 1);
  Model.BaseRate := BaseRate;

  { Capacity-based operating point: marketing can contact only the top 20%
    of the test population.  This keeps the metric honest: no threshold is
    tuned to a hypothetical unlimited budget. }
  SortScoresDescending(Model.Scores, Model.Labels, SortedIdx);
  ContactN := Max(1, Round(TestN * 0.20));
  if ContactN > TestN then ContactN := TestN;
  Threshold := Model.Scores[Min(ContactN, TestN) - 1];
  Model.Threshold := Threshold;
  Model.ContactCount := ContactN;

  Model.TP := 0;
  Model.FP := 0;
  Model.FN := 0;
  Model.TN := 0;
  for I := 0 to TestN - 1 do
    if I < ContactN then
      begin
        if Model.Labels[I] = 1 then Inc(Model.TP) else Inc(Model.FP);
      end
    else
      begin
        if Model.Labels[I] = 1 then Inc(Model.FN) else Inc(Model.TN);
      end;
  if Model.TP + Model.FP > 0 then Model.Precision := Model.TP / (Model.TP + Model.FP)
  else Model.Precision := 0;
  if Model.TP + Model.FN > 0 then Model.Recall := Model.TP / (Model.TP + Model.FN)
  else Model.Recall := 0;
  if BaseRate > 1.0E-9 then Model.Lift := Model.Precision / BaseRate else Model.Lift := 0;

  { Save value is an explicit assumption, not a claim from the classifier:
    6 months of gross margin at 30% save rate, minus a $20 contact cost. }
  Model.ExpectedSave := Model.TP * 6.0 * 74.0 * 0.30 - ContactN * 20.0;

  SetLength(Model.GainsX, 101);
  SetLength(Model.GainsY, 101);
  TPCount := 0;
  PrevCut := 0;
  for Cut := 0 to 100 do
    begin
      I := Round(TestN * Cut / 100.0);
      if I > TestN then I := TestN;
      while PrevCut < I do
        begin
          if Model.Labels[PrevCut] = 1 then Inc(TPCount);
          Inc(PrevCut);
        end;
      Model.GainsX[Cut] := I / Max(TestN, 1);
      if PosTest > 0 then Model.GainsY[Cut] := TPCount / PosTest
      else Model.GainsY[Cut] := 0;
    end;

  Model.OK := True;
  Model.Message := Format('customers=%d train=%d test=%d churn=%d AUC=%.4f',
    [Length(Customers), TrainN, TestN, PosTrain + PosTest, Model.AUC]);
  Result := True;
end;

procedure FreeChurnModel(var Model: TChurnModel);
begin
  if Model.Classifier <> nil then
      DisposeObject(Model.Classifier);
  Model.Classifier := nil;
end;

function BuildChurnText(const Customers: TChurnCustomers): string;
var
  I, N: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('tenure,monthly_spend,tickets,usage,discount,month_to_month,churn');
    N := Min(Length(Customers), 90);
    for I := 0 to N - 1 do
        Lines.Add(Format('%s,%s,%s,%s,%s,%s,%d', [
          NumText(Customers[I].Tenure, 1),
          NumText(Customers[I].MonthlySpend, 1),
          NumText(Customers[I].SupportTickets, 0),
          NumText(Customers[I].UsageScore, 2),
          NumText(Customers[I].Discount, 2),
          NumText(Customers[I].MonthToMonth, 0),
          Customers[I].Churn]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildChurnReport(const Model: TChurnModel): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('CHURN PROPENSITY / CAPACITY-LED CONTACT');
    Lines.Add('--------------------------------------');
    Lines.Add(Format('customers       : %d', [Model.TrainCount + Model.TestCount]));
    Lines.Add(Format('train / test    : %d / %d', [Model.TrainCount, Model.TestCount]));
    Lines.Add(Format('churn base rate : %.1f%%', [Model.BaseRate * 100]));
    Lines.Add(Format('train AUC       : %.4f', [Model.TrainAUC]));
    Lines.Add(Format('test AUC        : %.4f', [Model.AUC]));
    Lines.Add(Format('contact budget  : top %d (%.0f%%)',
      [Model.ContactCount, Model.ContactCount / Max(Model.TestCount, 1) * 100]));
    Lines.Add(Format('threshold       : %.4f', [Model.Threshold]));
    Lines.Add(Format('TP / FP / FN / TN: %d / %d / %d / %d',
      [Model.TP, Model.FP, Model.FN, Model.TN]));
    Lines.Add(Format('precision       : %.2f%%', [Model.Precision * 100]));
    Lines.Add(Format('capture (recall): %.2f%%', [Model.Recall * 100]));
    Lines.Add(Format('lift            : %.2fx', [Model.Lift]));
    Lines.Add(Format('expected save   : $%.0f', [Model.ExpectedSave]));
    Lines.Add('');
    Lines.Add('The save value is an assumption: 6 months of gross margin at a 30%');
    Lines.Add('save rate minus $20 per contact.  A propensity model does not prove');
    Lines.Add('that a contact causes retention; run a holdout treatment test.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildChurnChart(const Model: TChurnModel;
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
  BINS = 12;
var
  I, B, MaxCount: Integer;
  MinS, MaxS, BinW, BarH, X1, Y1: Double;
  PosH, NegH: array [0 .. BINS - 1] of Integer;
  GX, GY, PrevX, PrevY: Double;
  ThresholdX: Double;

  function MapScore(const S: Double): Double;
  begin
    Result := LEFT_X + (S - MinS) / Max(MaxS - MinS, 1.0E-9) * TOP_W;
  end;

  function MapCount(const C: Integer): Double;
  begin
    Result := TOP_Y + TOP_H - C / MaxCount * TOP_H;
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Churn propensity - rank the save list, not the whole base',
    'With a fixed contact budget, the first 20% must carry the retention call.',
    'Logit propensity -> deterministic holdout -> capacity threshold -> lift and save value.',
    DemoAccentRed);

  MinS := 0.0;
  MaxS := 1.0;
  for I := 0 to BINS - 1 do
    begin
      PosH[I] := 0;
      NegH[I] := 0;
    end;
  BinW := (MaxS - MinS) / BINS;
  for I := 0 to High(Model.Scores) do
    begin
      B := Trunc((Model.Scores[I] - MinS) / BinW);
      if B < 0 then B := 0;
      if B >= BINS then B := BINS - 1;
      if Model.Labels[I] = 1 then Inc(PosH[B]) else Inc(NegH[B]);
    end;
  MaxCount := 1;
  for B := 0 to BINS - 1 do
      MaxCount := Max(MaxCount, Max(PosH[B], NegH[B]));

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 30,
    DemoPanel);
  Result.DrawText('Score distribution: churn vs stay', LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, 4, 5);
  DrawAxisLabels(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, '0', '1', '0', IntToStr(MaxCount));
  for B := 0 to BINS - 1 do
    begin
      X1 := LEFT_X + B * TOP_W / BINS + 2;
      BarH := TOP_W / BINS - 4;
      Y1 := MapCount(NegH[B]);
      Result.FillRect(Round(X1), Round(Y1), Round(X1 + BarH / 2 - 1), TOP_Y + TOP_H,
        RasterColor(62, 108, 160, 190));
      Y1 := MapCount(PosH[B]);
      Result.FillRect(Round(X1 + BarH / 2), Round(Y1), Round(X1 + BarH - 1), TOP_Y + TOP_H,
        RasterColor(214, 84, 96, 210));
    end;
  ThresholdX := MapScore(Model.Threshold);
  Result.LineF(ThresholdX, TOP_Y, ThresholdX, TOP_Y + TOP_H, DemoAccentAmber, False);
  Result.DrawText('top 20% cut', Round(ThresholdX) + 6, TOP_Y + 8, 9, DemoAccentAmber);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 30,
    DemoPanel);
  Result.DrawText('Cumulative gains: captured churn vs contacted share',
    LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, BOT_Y, TOP_W, BOT_H, 3, 5);
  Result.LineF(LEFT_X, BOT_Y + BOT_H, LEFT_X + TOP_W, BOT_Y, DemoMuted, False);
  PrevX := LEFT_X;
  PrevY := BOT_Y + BOT_H;
  for I := 0 to High(Model.GainsX) do
    begin
      GX := LEFT_X + Model.GainsX[I] * TOP_W;
      GY := BOT_Y + BOT_H - Model.GainsY[I] * BOT_H;
      if I = 0 then
          Result.LineF(GX, GY, GX, GY, DemoAccentRed, False)
      else
          Result.LineF(PrevX, PrevY, GX, GY, DemoAccentRed, False);
      PrevX := GX;
      PrevY := GY;
    end;
  GX := LEFT_X + 0.20 * TOP_W;
  GY := BOT_Y + BOT_H - Model.Recall * BOT_H;
  Result.FillRect(Round(GX) - 4, Round(GY) - 4, Round(GX) + 5, Round(GY) + 5,
    DemoAccentGreen);
  Result.DrawText('20% contact', Round(GX) + 6, Round(GY) - 10, 9, DemoAccentGreen);
  Result.DrawText('contact share', LEFT_X + TOP_W - 72, BOT_Y + BOT_H + 8, 9, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'Retention teams cannot call everyone. The useful question is who to call ' +
    'first, and what the first 20% captures.',
    'Subscription retention, telco save desks, SaaS renewal, banking attrition.',
    'Logit -> deterministic split -> top-20% -> lift.',
    'Churn labels arrive late. Propensity is not uplift. Contact capacity and ' +
    'save rate are assumptions, not model outputs.',
    DemoAccentRed);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['TEST AUC', 'CAPTURE @20%', 'PRECISION', 'EXPECTED SAVE'],
    [NumText(Model.AUC, 3), FmtPct(Model.Recall, 1), FmtPct(Model.Precision, 1),
     FmtMoney(Model.ExpectedSave)],
    ['ranking quality', 'of all churners', 'of contacted', '6-month margin model'],
    DemoAccentRed);

  DrawDemoFooter(Result,
    'Synthetic subscribers. A save offer still needs a randomized holdout.');
end;

function ExportChurnCSV(const Customers: TChurnCustomers;
  const Model: TChurnModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('customer_index,churn,score');
    for I := 0 to High(Model.Scores) do
        Lines.Add(Format('%d,%d,%s', [I, Model.Labels[I], NumText(Model.Scores[I], 6)]));
    Lines.Add('');
    Lines.Add('customers_total,' + IntToStr(Length(Customers)));
    Lines.Add('test_auc,' + NumText(Model.AUC, 4));
    Lines.Add('capture_20,' + NumText(Model.Recall, 4));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Customers: TChurnCustomers;
  Model: TChurnModel;
begin
  Result := nil;
  Model := Default(TChurnModel);
  try
    if not GenerateChurnCustomers(CHURN_CUSTOMER_COUNT, 20261124, Customers) then
        Exit;
    if not TrainChurnModel(Customers, 20261124, Model) then
        Exit;
    Result := BuildChurnChart(Model, Width, Height);
  finally
    FreeChurnModel(Model);
  end;
end;

function RunSelfTest: string;
var
  Customers: TChurnCustomers;
  Model: TChurnModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  Model := Default(TChurnModel);
  try
    Pass := GenerateChurnCustomers(CHURN_CUSTOMER_COUNT, 20261124, Customers) and Pass;
    Pass := TrainChurnModel(Customers, 20261124, Model) and Pass;
    Lines.Add('CHURN SCORING SELFTEST');
    Lines.Add('----------------------');
    Lines.Add(Format('customers=%d', [Length(Customers)]));
    Lines.Add(Format('train=%d test=%d', [Model.TrainCount, Model.TestCount]));
    Lines.Add(Format('churn_train=%d churn_test=%d', [Model.TrainChurn, Model.TestChurn]));
    Lines.Add(Format('train_auc=%.4f', [Model.TrainAUC]));
    Lines.Add(Format('test_auc=%.4f', [Model.AUC]));
    Lines.Add(Format('base_rate=%.4f', [Model.BaseRate]));
    Lines.Add(Format('threshold=%.4f', [Model.Threshold]));
    Lines.Add(Format('contact=%d', [Model.ContactCount]));
    Lines.Add(Format('tp=%d fp=%d fn=%d tn=%d', [Model.TP, Model.FP, Model.FN, Model.TN]));
    Lines.Add(Format('precision=%.4f recall=%.4f lift=%.4f',
      [Model.Precision, Model.Recall, Model.Lift]));
    Lines.Add(Format('expected_save=%.2f', [Model.ExpectedSave]));
    if not Model.OK then Pass := False;
    if Model.AUC < 0.72 then Pass := False;
    if Model.TrainAUC < 0.72 then Pass := False;
    if Model.Recall < 0.40 then Pass := False;
    if Model.Lift < 1.4 then Pass := False;
    if Model.ExpectedSave <= 0 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    FreeChurnModel(Model);
    Lines.Free;
  end;
end;

end.

