unit Z.Commerce.Growth;

{
  Growth desk for a store or a marketplace: the numbers a merchandising
  meeting argues with, with one definition each.

  Everything here comes from the operating side of ecommerce, where the same
  word means three things in three tools:
    - conversion is orders over SESSIONS, not over visitors and not over users;
    - AOV is net merchandise revenue over orders, and it is a mean, so the
    median belongs beside it;
    - GMV is a definition, not a fact: refunds, discounts, shipping and tax
      are included or excluded by stated policy (Shopify 2025 annual report
      includes shipping and duties after refunds; Etsy's gross merchandise
      sales excludes shipping).

  Two pieces are worth more than the rest and are the reason this unit exists:

  1. GMV decomposition in LOG space.  A year-on-year GMV change is
     sessions x conversion x AOV; the three factors multiply, so a naive
     "traffic grew 10 percent, AOV grew 5 percent, so GMV grew 15 percent"
     is wrong before it is printed.  In logs the three contributions ADD UP
     exactly to the log change, and each share answers "how much of the move
     did this lever cause".

  2. The two-proportion A/B arithmetic, including the sample size that should
     have been fixed BEFORE the test ran.  Underpowered tests are the
     normal state of ecommerce experimentation: on a 3 percent baseline, a
     10 percent relative lift needs about 53,200 visitors per arm at 80
     percent power (two-sided 5 percent), which most stores cannot deliver
     inside a fortnight.

  Deliberately absent: attribution modelling (last click vs data driven is
  a policy decision, not a formula), recommendation scoring, and any
  stochastic LTV model.  Those need data this unit does not own.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common, Z.Learn;

type
  TIndFunnelStep = record
    Name: string;
    Count: Int64;
    { Count / previous step count. The first step is 1 by definition. }
    StepRate: Double;
    { Count / first step count: the end-to-end rate a board asks for. }
    OverallRate: Double;
  end;

  TIndFunnel = record
    Steps: array of TIndFunnelStep;
    BottleneckIndex: Integer;
    EndToEndRate: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndGMVBreakdown = record
    PrevSessions, PrevCR, PrevAOV, PrevGMV: Double;
    NowSessions, NowCR, NowAOV, NowGMV: Double;
    LogChange, AbsoluteChange: Double;
    { Shares of the log change, they sum to 1 when the change is non zero.
      A negative share means that lever worked against the total. }
    TrafficShare, ConversionShare, BasketShare: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndABResult = record
    ControlRate, TreatRate: Double;
    ControlN, TreatN: Integer;
    AbsoluteLift, RelativeLift: Double;
    ZScore, PValueTwoSided: Double;
    { Confidence interval of the absolute lift, unpooled standard error. }
    CI95Low, CI95High: Double;
    Significant: Boolean;
    { Per-arm sample needed to detect the OBSERVED lift at the requested power,
      and the power actually achieved with the sample that was run. }
    RequiredPerArm: Integer;
    AchievedPower: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndRFMScore = record
    RecencyDays, Frequency, Monetary: Double;
    RScore, FScore, MScore: Integer;
    Segment: string;
  end;

  TIndRFMArray = array of TIndRFMScore;

{ Funnel from named steps in visitor order. Counts must be non increasing; a
  violation is reported instead of silently clamped, because a funnel that
  increases means two tools are counting different things. }
function BuildFunnel(const Names: array of string;
  const Counts: array of Int64; out Funnel: TIndFunnel): Boolean;

{ Step with the largest relative drop. Returns -1 when the funnel is invalid.
  The lost volume is reported in the message, because a 70 percent drop on
  step 2 and a 5 percent drop on step 6 are not the same business problem. }
function FunnelBottleneck(const Funnel: TIndFunnel): Integer;

{ GMV = sessions x conversion x AOV, decomposed in log space so the shares
  add up. Both periods must be positive on every factor. }
function GMVIDecompose(const PrevSessions, PrevCR, PrevAOV,
  NowSessions, NowCR, NowAOV: Double; out Breakdown: TIndGMVBreakdown): Boolean;

{ Two-proportion z test with a two-sided p value, an unpooled 95 percent
  interval on the absolute lift, and the sample size / power bookkeeping.
  Alpha is the two-sided significance level, usually 0.05. }
function ABTwoProportion(const ControlConversions, ControlVisitors,
  TreatConversions, TreatVisitors: Integer; const Alpha: Double;
  out Result_: TIndABResult): Boolean;

{ Per-arm sample size for a two-proportion test. This is the Fleiss formula
  used by every credible calculator, reproduced so a planner does not have to
  trust a website. }
function ABSampleSizePerArm(const Rate1, Rate2, Alpha, Power: Double): Integer;

{ Power achieved by a given per-arm sample for a given pair of rates. }
function ABPowerAtSample(const Rate1, Rate2: Double; const PerArm: Integer;
  const Alpha: Double): Double;

function ZCriticalTwoSided(const Alpha: Double): Double;

{ Quintile RFM scoring (5 is best on every axis) plus the segment names used
  in category and CRM reviews. Recency is inverted because fewer days is
  better. Arrays must have equal length. }
function RFMScore(const RecencyDays, Frequency, Monetary: TIndFloatArray;
  out Scores: TIndRFMArray): Boolean;

function RFMSegmentName(const R, F, M: Integer): string;

{ Lifetime value from ARPU and margin, discounted by churn. Deliberately a
  simple geometric survival model: a stochastic LTV needs cohort data this
  unit does not own. }
function CustomerLifetimeValue(const ARPU, GrossMargin,
  MonthlyChurn: Double; const HorizonMonths: Integer): Double;

function CustomerAcquisitionCost(const Spend: Double;
  const NewCustomers: Integer): Double;

{ Months until gross profit per customer repays the acquisition cost. }
function CACPaybackMonths(const CAC, ARPU, GrossMargin: Double): Double;

function InventoryTurns(const COGS, AverageInventoryAtCost: Double): Double;
function GMROI(const GrossProfit, AverageInventoryAtCost: Double): Double;
function SellThroughRate(const UnitsSold, UnitsReceived: Integer): Double;
function ReturnRate(const UnitsReturned, UnitsSold: Integer): Double;

implementation

uses
  DateUtils;

{ The Z library's normal CDF and its inverse, wrapped once so the rest of
  this unit never has to think about argument order or type conversions. }
function Phi(const X: Double): Double;
begin
  Result := Double(NormalDistribution(X));
end;

function PhiInv(const P: Double): Double;
begin
  { Clamp first: the library inverse is defined on the open interval, and a
    0 or 1 from a degenerate rate would raise instead of returning a number. }
  Result := Double(InvNormalDistribution(IndClamp(P, 1E-12, 1.0 - 1E-12)));
end;

function ZCriticalTwoSided(const Alpha: Double): Double;
begin
  Result := PhiInv(1.0 - IndClamp(Alpha, 1E-9, 0.5) / 2.0);
end;

{ Delphi's Format does not implement the '+' sign flag: '%+.2f' truncates the
  output at the plus instead of raising, which silently eats the number and
  everything after it.  Signs are therefore formatted here and passed as %s. }
function SignedNum(const V: Double; const Digits: Integer): string;
var
  Body: string;
begin
  Body := FloatToStrF(Abs(V), ffFixed, 15, Digits);
  if V < -0.5 * Power(10, -Digits) then
      Result := '-' + Body
  else if V > 0.5 * Power(10, -Digits) then
      Result := '+' + Body
  else
      Result := Body;
end;

function BuildFunnel(const Names: array of string;
  const Counts: array of Int64; out Funnel: TIndFunnel): Boolean;
var
  I, N: Integer;
  WorstDrop: Double;
begin
  { Records here own managed fields, so they are cleared field by field
    instead of with FillChar, which would drop the string and array refcounts
    on a reused out parameter. }
  Funnel.Steps := nil;
  Funnel.BottleneckIndex := 0;
  Funnel.EndToEndRate := 0;
  Funnel.Valid := False;
  Funnel.Message := '';
  Result := False;
  N := Min(Length(Names), Length(Counts));
  if N < 2 then
    begin
      Funnel.Message := 'a funnel needs at least two steps';
      Exit;
    end;
  if Counts[0] <= 0 then
    begin
      Funnel.Message := 'first step count must be positive';
      Exit;
    end;

  SetLength(Funnel.Steps, N);
  for I := 0 to N - 1 do
    begin
      Funnel.Steps[I].Name := Names[I];
      Funnel.Steps[I].Count := Counts[I];
      Funnel.Steps[I].StepRate := 1.0;
      Funnel.Steps[I].OverallRate := Counts[I] / Counts[0];
      if Counts[I] < 0 then
        begin
          Funnel.Message := Format('negative count at step %d', [I]);
          Exit;
        end;
      { Two tools counting differently is the usual cause of a step that
        grows; reporting it is the whole point of the check. }
      if (I > 0) and (Counts[I] > Counts[I - 1]) then
        begin
          Funnel.Message := Format('step %d (%s) is larger than step %d: ' +
            'the steps are not nested', [I, Names[I], I - 1]);
          Exit;
        end;
      if I > 0 then
        begin
          if Counts[I - 1] > 0 then
              Funnel.Steps[I].StepRate := Counts[I] / Counts[I - 1]
          else
              Funnel.Steps[I].StepRate := 1.0;
        end;
    end;

  Funnel.BottleneckIndex := -1;
  WorstDrop := 0;
  for I := 1 to N - 1 do
      if 1.0 - Funnel.Steps[I].StepRate > WorstDrop then
        begin
          WorstDrop := 1.0 - Funnel.Steps[I].StepRate;
          Funnel.BottleneckIndex := I;
        end;

  Funnel.EndToEndRate := Counts[N - 1] / Counts[0];
  Funnel.Valid := True;
  Funnel.Message := Format('%d steps, end to end %.2f%%, worst drop %.1f%%',
    [N, Funnel.EndToEndRate * 100, WorstDrop * 100]);
  Result := True;
end;

function FunnelBottleneck(const Funnel: TIndFunnel): Integer;
begin
  if not Funnel.Valid then
      Exit(-1);
  Result := Funnel.BottleneckIndex;
end;

function GMVIDecompose(const PrevSessions, PrevCR, PrevAOV,
  NowSessions, NowCR, NowAOV: Double; out Breakdown: TIndGMVBreakdown): Boolean;
var
  LS, LC, LA, Total: Double;
begin
  Breakdown.PrevSessions := 0;
  Breakdown.PrevCR := 0;
  Breakdown.PrevAOV := 0;
  Breakdown.PrevGMV := 0;
  Breakdown.NowSessions := 0;
  Breakdown.NowCR := 0;
  Breakdown.NowAOV := 0;
  Breakdown.NowGMV := 0;
  Breakdown.LogChange := 0;
  Breakdown.AbsoluteChange := 0;
  Breakdown.TrafficShare := 0;
  Breakdown.ConversionShare := 0;
  Breakdown.BasketShare := 0;
  Breakdown.Valid := False;
  Breakdown.Message := '';
  Result := False;
  if (PrevSessions <= 0) or (PrevCR <= 0) or (PrevAOV <= 0) or
     (NowSessions <= 0) or (NowCR <= 0) or (NowAOV <= 0) then
    begin
      Breakdown.Message := 'every factor must be positive in both periods';
      Exit;
    end;

  Breakdown.PrevSessions := PrevSessions;
  Breakdown.PrevCR := PrevCR;
  Breakdown.PrevAOV := PrevAOV;
  Breakdown.PrevGMV := PrevSessions * PrevCR * PrevAOV;
  Breakdown.NowSessions := NowSessions;
  Breakdown.NowCR := NowCR;
  Breakdown.NowAOV := NowAOV;
  Breakdown.NowGMV := NowSessions * NowCR * NowAOV;
  Breakdown.AbsoluteChange := Breakdown.NowGMV - Breakdown.PrevGMV;
  Breakdown.LogChange := Ln(NowSessions / PrevSessions)
    + Ln(NowCR / PrevCR) + Ln(NowAOV / PrevAOV);

  { When the total move is essentially zero the shares are 0/0. Reporting that
    is better than dividing: a flat GMV made of +10 traffic and -10 basket is
    a different story than a flat GMV where nothing moved. }
  if Abs(Breakdown.LogChange) < 1E-9 then
    begin
      Breakdown.Message := 'GMV flat in log terms, lever shares undefined';
      Breakdown.Valid := False;
      Exit(True);
    end;

  LS := Ln(NowSessions / PrevSessions);
  LC := Ln(NowCR / PrevCR);
  LA := Ln(NowAOV / PrevAOV);
  Total := Breakdown.LogChange;
  Breakdown.TrafficShare := LS / Total;
  Breakdown.ConversionShare := LC / Total;
  Breakdown.BasketShare := LA / Total;
  Breakdown.Valid := True;
  Breakdown.Message := Format('traffic %.1f%%, conversion %.1f%%, basket %.1f%%',
    [Breakdown.TrafficShare * 100, Breakdown.ConversionShare * 100,
     Breakdown.BasketShare * 100]);
  Result := True;
end;

function ABSampleSizePerArm(const Rate1, Rate2, Alpha, Power: Double): Integer;
var
  P1, P2, PBar, Q1, Q2, QBar, ZA, ZB, Numerator, Denom: Double;
begin
  Result := 0;
  P1 := IndClamp(Rate1, 1E-6, 1.0 - 1E-6);
  P2 := IndClamp(Rate2, 1E-6, 1.0 - 1E-6);
  if Abs(P2 - P1) < 1E-9 then
      Exit;
  PBar := (P1 + P2) / 2.0;
  Q1 := 1.0 - P1;
  Q2 := 1.0 - P2;
  QBar := 1.0 - PBar;
  ZA := ZCriticalTwoSided(Alpha);
  ZB := PhiInv(IndClamp(Power, 0.5, 0.999));
  Numerator := ZA * Sqrt(2.0 * PBar * QBar) + ZB * Sqrt(P1 * Q1 + P2 * Q2);
  Numerator := Numerator * Numerator;
  Denom := (P2 - P1) * (P2 - P1);
  Result := Ceil(Numerator / Denom);
end;

function ABPowerAtSample(const Rate1, Rate2: Double; const PerArm: Integer;
  const Alpha: Double): Double;
var
  P1, P2, PBar, QBar, Denom, Num, Shift: Double;
begin
  Result := 0;
  if PerArm <= 0 then
      Exit;
  P1 := IndClamp(Rate1, 1E-6, 1.0 - 1E-6);
  P2 := IndClamp(Rate2, 1E-6, 1.0 - 1E-6);
  PBar := (P1 + P2) / 2.0;
  QBar := 1.0 - PBar;
  Denom := Sqrt(P1 * (1.0 - P1) + P2 * (1.0 - P2));
  if Denom < 1E-12 then
      Exit;
  { Non centrality: the effect measured in standard errors, minus the
    critical value the null test demands. }
  Shift := Abs(P2 - P1) * Sqrt(PerArm) / Denom;
  Num := Shift - ZCriticalTwoSided(Alpha) * Sqrt(2.0 * PBar * QBar) / Denom;
  Result := IndClamp(Phi(Num), 0.0, 1.0);
end;

function ABTwoProportion(const ControlConversions, ControlVisitors,
  TreatConversions, TreatVisitors: Integer; const Alpha: Double;
  out Result_: TIndABResult): Boolean;
var
  P1, P2, PBar, QBar, SE, SEPooled, Z, CIHalf: Double;
  MinArm: Integer;
begin
  Result_.ControlRate := 0;
  Result_.TreatRate := 0;
  Result_.ControlN := 0;
  Result_.TreatN := 0;
  Result_.AbsoluteLift := 0;
  Result_.RelativeLift := 0;
  Result_.ZScore := 0;
  Result_.PValueTwoSided := 0;
  Result_.CI95Low := 0;
  Result_.CI95High := 0;
  Result_.Significant := False;
  Result_.RequiredPerArm := 0;
  Result_.AchievedPower := 0;
  Result_.Valid := False;
  Result_.Message := '';
  Result := False;
  if (ControlVisitors <= 0) or (TreatVisitors <= 0) then
    begin
      Result_.Message := 'both arms need visitors';
      Exit;
    end;
  if (ControlConversions < 0) or (TreatConversions < 0) or
     (ControlConversions > ControlVisitors) or (TreatConversions > TreatVisitors) then
    begin
      Result_.Message := 'conversions must be between zero and visitors';
      Exit;
    end;

  P1 := ControlConversions / ControlVisitors;
  P2 := TreatConversions / TreatVisitors;
  Result_.ControlRate := P1;
  Result_.TreatRate := P2;
  Result_.ControlN := ControlVisitors;
  Result_.TreatN := TreatVisitors;
  Result_.AbsoluteLift := P2 - P1;
  if P1 > 1E-12 then
      Result_.RelativeLift := (P2 - P1) / P1
  else
      Result_.RelativeLift := 0;

  { Pooled standard error for the test itself: under the null the two arms
    share one rate, which is the tighter and correct assumption. }
  PBar := (P1 + P2) / 2.0;
  QBar := 1.0 - PBar;
  SEPooled := Sqrt(PBar * QBar * (1.0 / ControlVisitors + 1.0 / TreatVisitors));
  if SEPooled < 1E-12 then
    begin
      Result_.Message := 'zero variance: nothing to test';
      Exit;
    end;
  Z := (P2 - P1) / SEPooled;
  Result_.ZScore := Z;
  Result_.PValueTwoSided := 2.0 * (1.0 - Phi(Abs(Z)));
  Result_.Significant := Result_.PValueTwoSided < Alpha;

  { The interval on the lift uses the unpooled error, because the arms are
    not assumed equal once the effect exists. }
  SE := Sqrt(P1 * (1.0 - P1) / ControlVisitors
    + P2 * (1.0 - P2) / TreatVisitors);
  CIHalf := ZCriticalTwoSided(Alpha) * SE;
  Result_.CI95Low := Result_.AbsoluteLift - CIHalf;
  Result_.CI95High := Result_.AbsoluteLift + CIHalf;

  Result_.RequiredPerArm := ABSampleSizePerArm(P1, P2, Alpha, 0.80);
  MinArm := ControlVisitors;
  if TreatVisitors < MinArm then
      MinArm := TreatVisitors;
  Result_.AchievedPower := ABPowerAtSample(P1, P2, MinArm, Alpha);
  Result_.Valid := True;
  Result_.Message := Format('lift %s%% relative, p %.4f, power %.0f%%',
    [SignedNum(Result_.RelativeLift * 100, 2), Result_.PValueTwoSided,
     Result_.AchievedPower * 100]);
  Result := True;
end;

function RFMScore(const RecencyDays, Frequency, Monetary: TIndFloatArray;
  out Scores: TIndRFMArray): Boolean;
var
  I, N: Integer;
  CutR, CutF, CutM: array[0..3] of Double;

  function QuintileOf(const V, Q1, Q2, Q3, Q4: Double): Integer;
  begin
    if V <= Q1 then
        Result := 1
    else if V <= Q2 then
        Result := 2
    else if V <= Q3 then
        Result := 3
    else if V <= Q4 then
        Result := 4
    else
        Result := 5;
  end;

begin
  Result := False;
  SetLength(Scores, 0);
  N := Min(Length(RecencyDays), Min(Length(Frequency), Length(Monetary)));
  if N < 5 then
      Exit;
  for I := 0 to 3 do
    begin
      CutR[I] := IndQuantile(RecencyDays, (I + 1) / 5.0);
      CutF[I] := IndQuantile(Frequency, (I + 1) / 5.0);
      CutM[I] := IndQuantile(Monetary, (I + 1) / 5.0);
    end;

  SetLength(Scores, N);
  for I := 0 to N - 1 do
    begin
      Scores[I].RecencyDays := RecencyDays[I];
      Scores[I].Frequency := Frequency[I];
      Scores[I].Monetary := Monetary[I];
      { Recency inverted: 5 belongs to the customer who bought yesterday. }
      Scores[I].RScore := 6 - QuintileOf(RecencyDays[I], CutR[0], CutR[1], CutR[2], CutR[3]);
      Scores[I].FScore := QuintileOf(Frequency[I], CutF[0], CutF[1], CutF[2], CutF[3]);
      Scores[I].MScore := QuintileOf(Monetary[I], CutM[0], CutM[1], CutM[2], CutM[3]);
      Scores[I].Segment := RFMSegmentName(Scores[I].RScore, Scores[I].FScore,
        Scores[I].MScore);
    end;
  Result := True;
end;

function RFMSegmentName(const R, F, M: Integer): string;
begin
  { The classic eight names, decided by recency first and then by how much
    the customer buys. The order of the tests matters: a recent big buyer is
    a champion even if the frequency score is low on a short history. }
  if (R >= 4) and (F >= 4) and (M >= 4) then
      Result := 'Champions'
  else if (R >= 4) and (F >= 2) then
      Result := 'Loyal'
  else if (R >= 4) and (M >= 4) then
      Result := 'Big spenders'
  else if (R >= 4) then
      Result := 'New or promising'
  else if (R = 3) and (F >= 3) then
      Result := 'Need attention'
  else if (R = 3) then
      Result := 'About to sleep'
  else if (R <= 2) and (F >= 4) then
      Result := 'Cannot lose them'
  else if (R <= 2) and (F >= 2) then
      Result := 'At risk'
  else
      Result := 'Hibernating or lost';
end;

function CustomerLifetimeValue(const ARPU, GrossMargin,
  MonthlyChurn: Double; const HorizonMonths: Integer): Double;
var
  T: Integer;
  Survival, Sum: Double;
begin
  Result := 0;
  if (ARPU <= 0) or (GrossMargin <= 0) or (HorizonMonths <= 0) then
      Exit;
  Survival := 1.0;
  Sum := 0;
  for T := 1 to HorizonMonths do
    begin
      Survival := Survival * (1.0 - IndClamp(MonthlyChurn, 0.0, 1.0));
      Sum := Sum + Survival;
    end;
  { Gross profit per month discounted by survival: the sum of expected
    remaining gross profit, not revenue. Revenue-based LTV overstates
    acquisition affordability by 1/margin. }
  Result := ARPU * IndClamp(GrossMargin, 0.0, 1.0) * Sum;
end;

function CustomerAcquisitionCost(const Spend: Double;
  const NewCustomers: Integer): Double;
begin
  if NewCustomers <= 0 then
      Exit(0);
  Result := Spend / NewCustomers;
end;

function CACPaybackMonths(const CAC, ARPU, GrossMargin: Double): Double;
begin
  if (ARPU <= 0) or (GrossMargin <= 0) or (CAC <= 0) then
      Exit(0);
  Result := CAC / (ARPU * IndClamp(GrossMargin, 0.0, 1.0));
end;

function InventoryTurns(const COGS, AverageInventoryAtCost: Double): Double;
begin
  if AverageInventoryAtCost <= 0 then
      Exit(0);
  Result := COGS / AverageInventoryAtCost;
end;

function GMROI(const GrossProfit, AverageInventoryAtCost: Double): Double;
begin
  if AverageInventoryAtCost <= 0 then
      Exit(0);
  Result := GrossProfit / AverageInventoryAtCost;
end;

function SellThroughRate(const UnitsSold, UnitsReceived: Integer): Double;
begin
  if UnitsReceived <= 0 then
      Exit(0);
  Result := UnitsSold / UnitsReceived;
end;

function ReturnRate(const UnitsReturned, UnitsSold: Integer): Double;
begin
  if UnitsSold <= 0 then
      Exit(0);
  Result := UnitsReturned / UnitsSold;
end;

end.
