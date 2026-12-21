unit _299_CreditScoreScene;

{
  Demo _299 - Credit scorecard: binning, WOE, logistic fit, score scale, PSI.

  FPC/LCL port of S:\Industry_Demo\_299_Industry_CreditScorecard\
  _299_CreditScoreScene.pas.  The model and every number are unchanged; what
  differs is only what the platform forced:

    * System.SysUtils / System.Math / System.StrUtils became the plain unit
      names - fpc 3.2.2 has no System.* namespace, and StrUtils was not used at
      all in this unit.
    * the bin dump is written as <exe base>_bins.txt beside the executable
      (IndustryDemo.Files) instead of into a demo data folder, because the port
      rule is "one flat, copyable folder".
    * Z.DrawEngine rasterises CJK by itself now, so nothing about text changed.

  Story: 800 applications arrive with three raw features (income, past
  delinquency count, credit-line utilisation).  Nothing is scoreable until the
  raw values become evidence weights, so the demo walks the exact order a
  credit model must follow:

    1. cut each feature into populations big enough to be stable,
    2. force the bad rate to be monotone, otherwise the card cannot be explained,
    3. replace each bin by its weight of evidence,
    4. fit a logistic model on the WOE columns,
    5. convert the probability to a score whose spacing has a business meaning
       (PDO - points to double the odds),
    6. validate by ranking metrics and by stability, not by accuracy.

  The point the demo makes: AUC alone is not a scorecard.  Gini and KS say the
  ordering works; PSI says the population it was built on still exists; the
  cutoff says what approval rate and what bad rate the business actually buys.

  Everything numeric comes from Z.Industry.CreditScore / Z.Industry.Common.
  The data is synthetic (deterministic LCG) but the statistics are exact, so the
  self-test can assert them.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check, IndustryDemo.Files,
  Z.Industry.Common, Z.Industry.CreditScore;

type
  TCreditScoreScene = class
  private
    FSeed: Int64;
    { Raw application data. }
    FIncome, FDelinq, FUtil: TIndFloatArray;
    FDefault: TIndIntArray;
    { Supervised binning per feature, in the order they enter the model. }
    FBinsIncome, FBinsDelinq, FBinsUtil: TIndBinning;
    FModel: TIndLogitModel;
    FPD, FScore: TIndFloatArray;
    FScale: TIndScoreScale;
    { Validation numbers, all computed by the library. }
    FAUC, FGini, FKS, FPSI, FIVTotal: Double;
    FAUCValid, FBinsValid, FModelConverged: Boolean;
    { Cutoff economics. }
    FCutoff, FApprovalRate, FApprovedBadRate, FBaseBadRate: Double;
    { Score histogram, split by class, for the third panel. }
    FHistGood, FHistBad: TIndIntArray;
    FHistLow, FHistHigh: Double;
    FChecks: TDemoChecks;
    FTraceFile: string;
    function NextUniform: Double;
    function NextNormal: Double;
    function RowWOE(const Index: Integer): TIndFloatArray;
    procedure ST(const Stage: string);
    procedure GenerateApplications;
    procedure BuildModel;
    procedure ComputeValidation;
    procedure RunChecks;
    { Writes the fitted binning next to the report.  A scorecard that cannot be
      read bin by bin cannot be defended, and this file is also the only way to
      see why one feature contributes almost no evidence. }
    procedure DumpBins;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { Re-draws the same sample with a new seed; the window's refit button uses
      it so the demo can be poked at, not only admired. }
    procedure Resample(const ASeed: Int64);
    function Report: string;
    { The two plots fill the rectangle they are given and draw nothing else:
      titles, numbers and the explanation are real controls in the window. }
    procedure DrawROCCurve(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawScoreBars(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    property TraceFile: string read FTraceFile write FTraceFile;

    { --- numbers the window shows as controls, never painted into a picture }
    property AUC: Double read FAUC;
    property Gini: Double read FGini;
    property KS: Double read FKS;
    property PSI: Double read FPSI;
    property TotalIV: Double read FIVTotal;
    property BaseBadRate: Double read FBaseBadRate;
    property Cutoff: Double read FCutoff;
    property ApprovalRate: Double read FApprovalRate;
    property ApprovedBadRate: Double read FApprovedBadRate;

    { --- binning, addressed by feature 0=income 1=delinquency 2=utilisation }
    function FeatureCount: Integer;
    function FeatureName(const AFeature: Integer): string;
    function FeatureIV(const AFeature: Integer): Double;
    function FeatureBinCount(const AFeature: Integer): Integer;
    function FeatureBinCaption(const AFeature, AIndex: Integer): string;
    procedure FeatureBinStats(const AFeature, AIndex: Integer;
      out ACount, ABads: Integer; out ABadRate, AWoE: Double);
  end;

implementation

const
  { 800 applications: enough for five bins per feature at 5 percent minimum
    share, small enough that the whole self-test runs inside a second. }
  SampleCount = 800;
  ScoreBands = 10;
  { Score scale fixed by policy, not by fit: 600 points at 20:1 good odds,
    50 points to double the odds.  Both are convention, and the check below
    proves the arithmetic rather than the convention. }
  ScaleBaseScore = 600.0;
  ScaleBaseOddsGood = 20.0;
  ScalePDO = 50;
  { Approval target fixed by policy, cutoff derived from it.  A free cutoff
    makes the demo arbitrary; a policy target makes it a decision trade. }
  ApprovalTarget = 0.70;

constructor TCreditScoreScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261127;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TCreditScoreScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TCreditScoreScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TCreditScoreScene.NextUniform: Double;
begin
  { 31 bit LCG, identical in spirit to the SPC demo: reproducible previews are
    regression baselines, not screenshots to be admired once. }
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

function TCreditScoreScene.NextNormal: Double;
var
  U1, U2: Double;
begin
  { Box-Muller. Guarded so a zero draw cannot produce a log of zero and a
    silent infinity two steps later. }
  U1 := NextUniform;
  if U1 < 1E-9 then
      U1 := 1E-9;
  U2 := NextUniform;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

procedure TCreditScoreScene.GenerateApplications;
var
  I: Integer;
  Z, Util, Delinq, Logit, PD: Double;
begin
  SetLength(FIncome, SampleCount);
  SetLength(FDelinq, SampleCount);
  SetLength(FUtil, SampleCount);
  SetLength(FDefault, SampleCount);

  for I := 0 to SampleCount - 1 do
    begin
      { Income in thousands per month, clipped to a plausible range. }
      Z := NextNormal;
      FIncome[I] := IndClamp(6.0 + 3.0 * Z, 1.5, 20.0);
      { Delinquency count: skewed, most applicants at zero. }
      Util := NextUniform;
      if Util < 1E-6 then
          Util := 1E-6;
      Delinq := -Ln(Util) * 0.9;
      FDelinq[I] := Round(IndClamp(Delinq, 0.0, 5.0));
      FUtil[I] := NextUniform;

      { The data generating process: a known logit, so the fitted coefficients
        and the ranking metrics can be judged against something real. }
      Logit := -1.75 - 0.100 * FIncome[I] + 0.55 * FDelinq[I] + 3.20 * FUtil[I];
      PD := 1.0 / (1.0 + Exp(-Logit));
      if NextUniform < PD then
          FDefault[I] := 1
      else
          FDefault[I] := 0;
    end;
end;

function TCreditScoreScene.RowWOE(const Index: Integer): TIndFloatArray;
begin
  SetLength(Result, 3);
  Result[0] := WOEValueOf(FBinsIncome, FIncome[Index]);
  Result[1] := WOEValueOf(FBinsDelinq, FDelinq[Index]);
  Result[2] := WOEValueOf(FBinsUtil, FUtil[Index]);
end;

procedure TCreditScoreScene.BuildModel;
var
  I: Integer;
  X: TIndMatrix;
  P: Double;
begin
  FBinsValid := BinByQuantile(FIncome, FDefault, 5, 0.05, FBinsIncome);
  FBinsValid := BinByQuantile(FDelinq, FDefault, 5, 0.05, FBinsDelinq) and FBinsValid;
  FBinsValid := BinByQuantile(FUtil, FDefault, 5, 0.05, FBinsUtil) and FBinsValid;
  FIVTotal := FBinsIncome.TotalIV + FBinsDelinq.TotalIV + FBinsUtil.TotalIV;

  { The model never sees the raw feature: it sees one WOE column per feature,
    which is what makes the coefficients readable and the card auditable. }
  SetLength(X, SampleCount);
  for I := 0 to SampleCount - 1 do
      X[I] := RowWOE(I);

  FModelConverged := FitLogistic(X, FDefault, 300, 0.01, FModel);

  FScale := MakeScoreScale(ScaleBaseScore, ScaleBaseOddsGood, ScalePDO);
  SetLength(FPD, SampleCount);
  SetLength(FScore, SampleCount);
  for I := 0 to SampleCount - 1 do
    begin
      P := PredictLogit(FModel, X[I]);
      { Guard the scale conversion: a probability outside (0,1) would make the
        log-odds infinite and the score meaningless. }
      P := IndClamp(P, 1E-6, 1.0 - 1E-6);
      FPD[I] := P;
      FScore[I] := ProbabilityToScore(FScale, P);
    end;
end;

procedure TCreditScoreScene.ComputeValidation;
var
  I, Half, Band, Bad, ApprovedBad, Approved: Integer;
  Width: Double;  Sorted: TIndFloatArray;
  ExpShare, ActShare: TIndFloatArray;
  MinScore, MaxScore: Double;
begin
  FAUC := ScoreAUC(FPD, FDefault);
  FAUCValid := (FAUC > 0) and (FAUC < 1);
  FGini := ScoreGini(FPD, FDefault);
  FKS := ScoreKS(FPD, FDefault);

  Bad := 0;
  for I := 0 to SampleCount - 1 do
      if FDefault[I] = 1 then
          Inc(Bad);
  FBaseBadRate := Bad / SampleCount;

  { Stability: the first half of the book is the development population, the
    second half the "next month".  Two halves of one synthetic distribution must
    come out stable, which is what a passing PSI looks like. }
  Sorted := IndSortedCopy(FScore);
  MinScore := Sorted[0];
  MaxScore := Sorted[Length(Sorted) - 1];
  if MaxScore - MinScore < IndEps then
      MaxScore := MinScore + 1.0;
  FHistLow := MinScore;
  FHistHigh := MaxScore;

  SetLength(ExpShare, ScoreBands);
  SetLength(ActShare, ScoreBands);
  SetLength(FHistGood, ScoreBands);
  SetLength(FHistBad, ScoreBands);
  for Band := 0 to ScoreBands - 1 do
    begin
      ExpShare[Band] := 0;
      ActShare[Band] := 0;
      FHistGood[Band] := 0;
      FHistBad[Band] := 0;
    end;

  Width := (MaxScore - MinScore) / ScoreBands;
  Half := SampleCount div 2;
  for I := 0 to SampleCount - 1 do
    begin
      Band := Trunc((FScore[I] - MinScore) / Width);
      if Band < 0 then
          Band := 0;
      if Band > ScoreBands - 1 then
          Band := ScoreBands - 1;
      if FDefault[I] = 1 then
          Inc(FHistBad[Band])
      else
          Inc(FHistGood[Band]);
      if I < Half then
          ExpShare[Band] := ExpShare[Band] + 1.0 / Half
      else
          ActShare[Band] := ActShare[Band] + 1.0 / (SampleCount - Half);
    end;
  FPSI := PopulationStabilityIndex(ExpShare, ActShare);

  { Cutoff economics.  The cutoff is not a free parameter: credit policy fixes
    a target approval rate and the scorecard has to deliver it.  Deriving the
    cutoff from the score quantile makes the demo show that trade explicitly -
    raise the target and the approved bad rate rises with it. }
  FCutoff := IndQuantile(FScore, 1.0 - ApprovalTarget);
  Approved := 0;
  ApprovedBad := 0;
  for I := 0 to SampleCount - 1 do
      if FScore[I] >= FCutoff then
        begin
          Inc(Approved);
          if FDefault[I] = 1 then
              Inc(ApprovedBad);
        end;
  if Approved > 0 then
      FApprovalRate := Approved / SampleCount
  else
      FApprovalRate := 0;
  if Approved > 0 then
      FApprovedBadRate := ApprovedBad / Approved
  else
      FApprovedBadRate := 0;
end;

procedure TCreditScoreScene.RunChecks;
var
  BinsIncome: Integer;
  FirstWOE, LastWOE, Expected, ScoreAtBase, ScoreAtDouble, EL: Double;
  Mono: Boolean;
begin
  FChecks.Check('sample-size', Length(FDefault) = SampleCount,
    Format('%d applications', [SampleCount]));
  FChecks.Check('base-bad-rate', (FBaseBadRate > 0.15) and (FBaseBadRate < 0.55),
    Format('bad rate %s', [DemoNum(FBaseBadRate, 4)]));

  BinsIncome := FBinsIncome.BinCount;
  FChecks.Check('income-bins', (BinsIncome >= 3) and (BinsIncome <= 5),
    Format('%d bins, min share 5%%', [BinsIncome]));
  FChecks.Check('binning-valid', FBinsValid and BinningValid(FBinsIncome)
    and BinningValid(FBinsDelinq) and BinningValid(FBinsUtil),
    'all three features binned');
  Mono := FBinsIncome.Monotonic and FBinsDelinq.Monotonic and FBinsUtil.Monotonic;
  FChecks.Check('woe-monotone', Mono, 'pooled adjacent violators applied');
  { Income alone is a weak predictor by construction (its coefficient is small
    relative to utilisation): the check asserts that the evidence is actually
    there, not that it is strong.  A card that needs income to carry the model
    is a card built on the wrong feature. }
  FChecks.Check('income-iv', FBinsIncome.TotalIV >= 0.05,
    Format('IV %s (0.02 weak, 0.1 medium, 0.3 strong)',
      [DemoNum(FBinsIncome.TotalIV, 4)]));

  { Direction check: income is a protective feature, so the lowest income bin
    must carry the most negative WOE. A sign flip here invalidates the card. }
  FirstWOE := FBinsIncome.Bins[0].WoE;
  LastWOE := FBinsIncome.Bins[BinsIncome - 1].WoE;
  FChecks.Check('woe-direction', (LastWOE > FirstWOE), 'low income is the risky bin');

  FChecks.Check('model-converged', FModelConverged and FModel.Converged,
    Format('%d iterations, logLik %s',
      [FModel.Iterations, DemoNum(FModel.LogLikelihood, 2)]));
  FChecks.Check('auc-range', (FAUC >= 0.65) and (FAUC <= 0.90),
    Format('AUC %s', [DemoNum(FAUC, 4)]));
  FChecks.CheckClose('gini-from-auc', FGini, 2 * FAUC - 1, 1E-9);
  FChecks.Check('ks-strength', FKS >= 0.25, Format('KS %s', [DemoNum(FKS, 4)]));

  { Score scale arithmetic, asserted rather than assumed: at the base odds the
    score must be exactly the base score, and halving the good odds must cost
    exactly PDO points. }
  Expected := 1.0 / (1.0 + ScaleBaseOddsGood);
  ScoreAtBase := ProbabilityToScore(FScale, Expected);
  FChecks.CheckClose('scale-base-score', ScoreAtBase, ScaleBaseScore, 0.5);
  ScoreAtDouble := ProbabilityToScore(FScale, 1.0 / (1.0 + ScaleBaseOddsGood / 2.0));
  FChecks.CheckClose('scale-pdo', ScoreAtBase - ScoreAtDouble, ScalePDO, 0.5);

  FChecks.Check('psi-stable', FPSI < 0.10, Format('PSI %s (<0.10 stable)',
    [DemoNum(FPSI, 4)]));
  FChecks.Check('approval-hits-target',
    Abs(FApprovalRate - ApprovalTarget) <= 0.03,
    Format('approved %s of a %s target', [DemoNum(FApprovalRate * 100, 1) + '%',
      DemoNum(ApprovalTarget * 100, 1) + '%']));
  FChecks.Check('cutoff-lifts-quality', FApprovedBadRate < FBaseBadRate,
    Format('approved bad %s vs book %s', [DemoNum(FApprovedBadRate, 4),
      DemoNum(FBaseBadRate, 4)]));

  EL := ExpectedLoss(0.02, 0.60, 1000.0);
  FChecks.CheckClose('expected-loss', EL, 12.0, 1E-9);

  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TCreditScoreScene.DumpBins;

  procedure AddFeature(const Lines: TStringList; const Name: string;
    const B: TIndBinning);
  var
    K: Integer;
  begin
    Lines.Add(Format('%s  bins=%d  IV=%.4f  monotone=%s  valid=%s', [Name,
      B.BinCount, B.TotalIV, BoolToStr(B.Monotonic, True),
      BoolToStr(B.Valid, True)]));
    for K := 0 to B.BinCount - 1 do
        Lines.Add(Format('  b%d  [%.3f, %.3f)  n=%4d  bad=%4d  badrate=%.4f  woe=%.4f',
          [K + 1, B.Bins[K].Lower, B.Bins[K].Upper, B.Bins[K].Count,
           B.Bins[K].Bads, B.Bins[K].BadRate, B.Bins[K].WoE]));
    Lines.Add('');
  end;

var
  Lines: TStringList;
  K: Integer;
begin
  Lines := TStringList.Create;
  try
    AddFeature(Lines, 'income', FBinsIncome);
    AddFeature(Lines, 'delinq', FBinsDelinq);
    AddFeature(Lines, 'util', FBinsUtil);
    Lines.Add(Format('model: iterations=%d converged=%s logLik=%.3f',
      [FModel.Iterations, BoolToStr(FModel.Converged, True),
       FModel.LogLikelihood]));
    for K := 0 to Length(FModel.Coeffs) - 1 do
        Lines.Add(Format('  coeff[%d] = %.4f', [K, FModel.Coeffs[K]]));
    { Beside the executable and named after it, like every other file of the
      port: the dossier folder stays flat and copyable. }
    Lines.SaveToFile(DemoFile('bins', '.txt'));
  finally
    Lines.Free;
  end;
end;

procedure TCreditScoreScene.Prepare;
begin
  ST('prepare.generate.begin');
  GenerateApplications;
  ST('prepare.generate.done');
  BuildModel;
  ST('prepare.model.done');
  ComputeValidation;
  ST('prepare.validation.done');
  DumpBins;
  ST('prepare.bins.dumped');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------ binning access }

function TCreditScoreScene.FeatureCount: Integer;
begin
  { Three raw features, in the order they enter the model. }
  Result := 3;
end;

function TCreditScoreScene.FeatureName(const AFeature: Integer): string;
begin
  case AFeature of
    0: Result := '收入（千元）';
    1: Result := '逾期次数';
  else
    Result := '额度使用率';
  end;
end;

function TCreditScoreScene.FeatureIV(const AFeature: Integer): Double;
begin
  case AFeature of
    0: Result := FBinsIncome.TotalIV;
    1: Result := FBinsDelinq.TotalIV;
  else
    Result := FBinsUtil.TotalIV;
  end;
end;

function TCreditScoreScene.FeatureBinCount(const AFeature: Integer): Integer;
begin
  case AFeature of
    0: Result := FBinsIncome.BinCount;
    1: Result := FBinsDelinq.BinCount;
  else
    Result := FBinsUtil.BinCount;
  end;
end;

procedure TCreditScoreScene.FeatureBinStats(const AFeature, AIndex: Integer;
  out ACount, ABads: Integer; out ABadRate, AWoE: Double);

  { The three features are handled by one routine: a copy of the record is
    cheap (its arrays are reference counted) and it keeps the case statement
    from being repeated four times. }
  procedure Read(const B: TIndBinning);
  begin
    ACount := 0;
    ABads := 0;
    ABadRate := 0;
    AWoE := 0;
    if (AIndex < 0) or (AIndex >= B.BinCount) then
        Exit;
    ACount := B.Bins[AIndex].Count;
    ABads := B.Bins[AIndex].Bads;
    ABadRate := B.Bins[AIndex].BadRate;
    AWoE := B.Bins[AIndex].WoE;
  end;

begin
  case AFeature of
    0: Read(FBinsIncome);
    1: Read(FBinsDelinq);
  else
    Read(FBinsUtil);
  end;
end;

function TCreditScoreScene.FeatureBinCaption(const AFeature,
  AIndex: Integer): string;
var
  B: TIndBinning;
  Scale: Double;
  Unit_: string;
  Lo, Hi: Double;
begin
  case AFeature of
    0:
      begin
        B := FBinsIncome;
        Scale := 1.0;
        Unit_ := 'k';
      end;
    1:
      begin
        B := FBinsDelinq;
        Scale := 1.0;
        Unit_ := ' 次';
      end;
  else
    begin
      B := FBinsUtil;
      { Utilisation is a 0..1 rate; printing it as a percentage is what an
        analyst reads, and 0.03 would look like noise. }
      Scale := 100.0;
      Unit_ := '%';
    end;
  end;

  if (AIndex < 0) or (AIndex >= B.BinCount) then
      Exit('');
  Lo := B.Bins[AIndex].Lower * Scale;
  Hi := B.Bins[AIndex].Upper * Scale;

  { The first bin keeps -MaxDouble as its lower edge and the last keeps
    +MaxDouble, so the open ends are printed as open ranges: formatting those
    raw edges would print -1.797e308 on the window. }
  if AIndex = 0 then
      Result := Format('<%.2f%s', [Hi, Unit_])
  else if AIndex = B.BinCount - 1 then
      Result := Format('≥%.2f%s', [Lo, Unit_])
  else
      Result := Format('%.2f–%.2f%s', [Lo, Hi, Unit_]);
end;

procedure TCreditScoreScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed;
  Prepare;
end;

{ ------------------------------------------------------------------- charts }

procedure TCreditScoreScene.DrawROCCurve(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, T, BadTotal, GoodTotal: Integer;
  PX, PY, PW, PH: Integer;
  Thresh, TPR, FPR, BestGap, BestTPR, BestFPR: Double;
  X1, Y1, X2, Y2: Double;
begin
  { Only the plot is painted: the card title, the AUC/Gini/KS numbers and the
    explanation are real controls in the window, so they stay selectable and
    re-flow when the window is resized. }
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 44;
  PY := Y + 18;
  PW := W - 74;
  PH := H - 64;
  if (PW < 60) or (PH < 60) then
      Exit;
  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 4);

  { Random-classifier diagonal: any curve below it means the sign of the score
    was flipped somewhere. }
  Canvas.LineF(PX, PY + PH, PX + PW, PY, VDemoGrid, False);

  BadTotal := 0;
  GoodTotal := 0;
  for I := 0 to SampleCount - 1 do
      if FDefault[I] = 1 then
          Inc(BadTotal)
      else
          Inc(GoodTotal);
  if (BadTotal = 0) or (GoodTotal = 0) then
      Exit;

  { The curve is drawn from fixed thresholds instead of a sorted sweep, which
    keeps the code short and the curve smooth enough for a preview.  The KS
    number in the window is the library value, not this approximation. }
  BestGap := -1;
  BestTPR := 0;
  BestFPR := 0;
  X1 := PX;
  Y1 := PY + PH;
  for T := 1 to 100 do
    begin
      Thresh := 1.0 - T / 100.0;
      TPR := 0;
      FPR := 0;
      for I := 0 to SampleCount - 1 do
          if FPD[I] >= Thresh then
              if FDefault[I] = 1 then
                  TPR := TPR + 1
              else
                  FPR := FPR + 1;
      TPR := TPR / BadTotal;
      FPR := FPR / GoodTotal;
      X2 := PX + PW * FPR;
      Y2 := PY + PH - PH * TPR;
      Canvas.LineF(X1, Y1, X2, Y2, VDemoBlue, False);
      X1 := X2;
      Y1 := Y2;
      if TPR - FPR > BestGap then
        begin
          BestGap := TPR - FPR;
          BestTPR := TPR;
          BestFPR := FPR;
        end;
    end;

  { KS marker: the point of maximum vertical distance from the diagonal. }
  X2 := PX + PW * BestFPR;
  Y2 := PY + PH - PH * BestTPR;
  Canvas.LineF(X2, Y2, X2, PY + PH - PH * BestFPR, VDemoAmber, False);
  Canvas.FillCircle(MakeVec2(X2, Y2), 4.0, VDemoAmber);

  Canvas.DrawText('假正率', PX + PW - 40, PY + PH + 8, 10, VDemoMuted);
  Canvas.DrawText('真正率', PX - 34, PY - 12, 10, VDemoMuted);
  Canvas.DrawText('KS 间距 ' + DemoNum(BestGap, 3), PX, PY + PH + 8, 10,
    VDemoAmber);
end;

procedure TCreditScoreScene.DrawScoreBars(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  Band, MaxCount: Integer;
  PX, PY, PW, PH, BarW, Gap: Integer;
  Left, Right, Top, Bot: Integer;
  CutX: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 26;
  PY := Y + 20;
  PW := W - 52;
  PH := H - 72;
  if (PW < 60) or (PH < 60) then
      Exit;

  MaxCount := 0;
  for Band := 0 to ScoreBands - 1 do
      if FHistGood[Band] + FHistBad[Band] > MaxCount then
          MaxCount := FHistGood[Band] + FHistBad[Band];
  if MaxCount < 1 then
      MaxCount := 1;

  BarW := PW div ScoreBands;
  Gap := 2;
  for Band := 0 to ScoreBands - 1 do
    begin
      Left := PX + BarW * Band + Gap;
      Right := PX + BarW * (Band + 1) - Gap;
      Top := PY + PH - Round(PH * FHistGood[Band] / MaxCount);
      Bot := PY + PH;
      if FHistGood[Band] > 0 then
          Canvas.FillRect(Left, Top, Right, Bot, VDemoBlue);
      { Bad mass sits on top of the good mass: the height of the whole bar is
        the population of the band, the red part is the default risk inside it. }
      if FHistBad[Band] > 0 then
        begin
          Bot := Top;
          Top := Bot - Round(PH * FHistBad[Band] / MaxCount);
          Canvas.FillRect(Left, Top, Right, Bot, VDemoRed);
        end;
    end;

  Canvas.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoGrid, False);

  CutX := PX + PW * (FCutoff - FHistLow) / (FHistHigh - FHistLow);
  if (CutX >= PX) and (CutX <= PX + PW) then
    begin
      Canvas.LineF(CutX, PY, CutX, PY + PH, VDemoAmber, False);
      Canvas.DrawText('切分 ' + DemoNum(FCutoff, 0), CutX - 26, PY - 14, 10,
        VDemoAmber);
    end;

  Canvas.DrawText('低分', PX, PY + PH + 8, 10, VDemoMuted);
  Canvas.DrawText('高分', PX + PW - 22, PY + PH + 8, 10, VDemoMuted);
  Canvas.DrawText('蓝=好人  红=坏人', PX + 40, PY + PH + 8, 10, VDemoMuted);
end;

function TCreditScoreScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
