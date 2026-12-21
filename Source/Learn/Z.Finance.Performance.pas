unit Z.Finance.Performance;

{
  Performance and attribution for an asset manager, a fund desk or a
  proprietary trading book. The rules implemented here are the ones that
  decide whether a manager keeps the mandate:

    - time weighted return measures the manager, money weighted return
      measures the investor; a fund can make money while its clients lose it;
    - Sharpe charges total risk and belongs to a whole portfolio, Treynor and
      Jensen charge beta and belong to a sleeve inside a diversified book,
      the information ratio charges active risk and belongs to a benchmark
      aware mandate;
    - Brinson attribution must CLOSE: allocation plus selection plus
      interaction equals the active return. The residual is computed and
      reported, never silently absorbed, because a nonzero residual means a
      weight, a return or a benchmark total is wrong;
    - drawdown is path dependent and VaR is not: a strategy with the same
      volatility can be uninvestable because of the order of its returns.

  Not implemented on purpose: geometric (Carino/Menchero linked) multi period
  attribution, fixed income yield curve attribution and GIPS presentation
  rules. Each is a document of its own; a half version of any of them would
  be worse than none.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common, Z.Learn;

type
  TIndPerfStats = record
    Periods: Integer;
    TotalReturn, AnnualReturn, AnnualVol: Double;
    Sharpe, Sortino, Calmar: Double;
    { Negative by convention: -0.20 means a 20 percent fall from the peak. }
    MaxDrawdown: Double;
    PeakIndex, TroughIndex: Integer;
    { Positive loss magnitudes on a one period horizon. }
    VaR95, CVaR95, VaR99, CVaR99: Double;
    Skew, ExcessKurtosis: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndRelPerf = record
    Beta, Correlation: Double;
    AlphaAnnual, ActiveReturnAnnual: Double;
    TrackingErrorAnnual, InformationRatio: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndBrinsonSeg = record
    Name: string;
    Wp, Wb, Rp, Rb: Double;
    Allocation, Selection, Interaction: Double;
  end;

  TIndBrinson = record
    Segments: array of TIndBrinsonSeg;
    Allocation, Selection, Interaction: Double;
    ActiveReturn: Double;
    { Active minus (allocation + selection + interaction); must be ~0. }
    Residual: Double;
    Valid: Boolean;
    Message: string;
  end;

{ Simple period returns, annualised geometrically. RiskFreeAnnual and
  TargetAnnual are annual rates; PeriodsPerYear is 252 for daily equity data,
  12 for monthly, 4 for quarterly. }
function PerformanceStats(const Returns: TIndFloatArray;
  const RiskFreeAnnual, TargetAnnual: Double; const PeriodsPerYear: Integer;
  out Stats: TIndPerfStats): Boolean;

{ Beta, Jensen alpha, tracking error and information ratio against a
  benchmark, both series aligned by index. }
function RelativePerformance(const PortReturns, BenchReturns: TIndFloatArray;
  const RiskFreeAnnual: Double; const PeriodsPerYear: Integer;
  out Rel: TIndRelPerf): Boolean;

{ Brinson Fachler style attribution: allocation uses the segment's benchmark
  return MINUS the total benchmark return, which is the version that makes
  the three effects add up exactly. Weights are fractions, returns are
  fractions. }
function BrinsonAttribution(const Names: array of string;
  const Wp, Wb, Rp, Rb: TIndFloatArray; out Result_: TIndBrinson): Boolean;

function VaRHistorical(const Returns: TIndFloatArray;
  const Confidence: Double): Double;

function CVaRHistorical(const Returns: TIndFloatArray;
  const Confidence: Double): Double;

function MaxDrawdownOf(const Returns: TIndFloatArray;
  out PeakIndex, TroughIndex: Integer): Double;

{ Annualised downside deviation around an annual target. Upside observations
  contribute zero, which is the standard Sortino denominator. }
function DownsideDeviation(const Returns: TIndFloatArray;
  const TargetAnnual: Double; const PeriodsPerYear: Integer): Double;

implementation

function PhiInv(const P: Double): Double;
begin
  Result := Double(InvNormalDistribution(IndClamp(P, 1E-12, 1.0 - 1E-12)));
end;

{ Delphi's Format has no '+' sign flag: '%+.2f' cuts the output at the plus.
  Every signed number here is formatted by hand and inserted as %s. }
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

function WealthCurve(const Returns: TIndFloatArray): TIndFloatArray;
var
  I: Integer;
  W: Double;
begin
  SetLength(Result, Length(Returns));
  W := 1.0;
  for I := 0 to High(Returns) do
    begin
      W := W * (1.0 + Returns[I]);
      Result[I] := W;
    end;
end;

function MaxDrawdownOf(const Returns: TIndFloatArray;
  out PeakIndex, TroughIndex: Integer): Double;
var
  Curve: TIndFloatArray;
  I, BestPeak: Integer;
  Peak, DD, Worst: Double;
begin
  PeakIndex := -1;
  TroughIndex := -1;
  Result := 0;
  if Length(Returns) < 2 then
      Exit;
  Curve := WealthCurve(Returns);
  Peak := Curve[0];
  BestPeak := 0;
  Worst := 0;
  for I := 1 to High(Curve) do
    begin
      if Curve[I] > Peak then
        begin
          Peak := Curve[I];
          BestPeak := I;
          Continue;
        end;
      if Peak > 0 then
        begin
          DD := Curve[I] / Peak - 1.0;
          if DD < Worst then
            begin
              Worst := DD;
              PeakIndex := BestPeak;
              TroughIndex := I;
            end;
        end;
    end;
  Result := Worst;
end;

function VaRHistorical(const Returns: TIndFloatArray;
  const Confidence: Double): Double;
var
  Q: Double;
begin
  Result := 0;
  if Length(Returns) < 2 then
      Exit;
  { Quantile of the return distribution at 1 - confidence, then flip the
    sign: VaR is quoted as a positive loss. }
  Q := IndQuantile(Returns, 1.0 - IndClamp(Confidence, 0.5, 0.999));
  Result := -Q;
end;

function CVaRHistorical(const Returns: TIndFloatArray;
  const Confidence: Double): Double;
var
  Q, Sum: Double;
  I, N: Integer;
begin
  Result := 0;
  if Length(Returns) < 2 then
      Exit;
  Q := IndQuantile(Returns, 1.0 - IndClamp(Confidence, 0.5, 0.999));
  Sum := 0;
  N := 0;
  for I := 0 to High(Returns) do
      if Returns[I] <= Q then
        begin
          Sum := Sum + Returns[I];
          Inc(N);
        end;
  if N > 0 then
      Result := -(Sum / N);
end;

function DownsideDeviation(const Returns: TIndFloatArray;
  const TargetAnnual: Double; const PeriodsPerYear: Integer): Double;
var
  I, N: Integer;
  TargetPeriod, Sum: Double;
begin
  Result := 0;
  N := Length(Returns);
  if (N < 2) or (PeriodsPerYear <= 0) then
      Exit;
  { Convert the annual minimum acceptable return into a per period rate. }
  TargetPeriod := Power(1.0 + TargetAnnual, 1.0 / PeriodsPerYear) - 1.0;
  Sum := 0;
  for I := 0 to N - 1 do
    begin
      if Returns[I] < TargetPeriod then
          Sum := Sum + Sqr(Returns[I] - TargetPeriod);
    end;
  { Divide by the full count: the upside is not volatility the client
    complains about, but it does dilute the denominator. }
  Result := Sqrt(Sum / N) * Sqrt(PeriodsPerYear);
end;

function PerformanceStats(const Returns: TIndFloatArray;
  const RiskFreeAnnual, TargetAnnual: Double; const PeriodsPerYear: Integer;
  out Stats: TIndPerfStats): Boolean;
var
  I, N: Integer;
  Curve, Sorted: TIndFloatArray;
  Mean, SD, Total, Wealth, DownDev: Double;
  Sum2, Sum3, Sum4: Double;
begin
  Stats.Periods := 0;
  Stats.TotalReturn := 0;
  Stats.AnnualReturn := 0;
  Stats.AnnualVol := 0;
  Stats.Sharpe := 0;
  Stats.Sortino := 0;
  Stats.Calmar := 0;
  Stats.MaxDrawdown := 0;
  Stats.PeakIndex := -1;
  Stats.TroughIndex := -1;
  Stats.VaR95 := 0;
  Stats.CVaR95 := 0;
  Stats.VaR99 := 0;
  Stats.CVaR99 := 0;
  Stats.Skew := 0;
  Stats.ExcessKurtosis := 0;
  Stats.Valid := False;
  Stats.Message := '';
  Result := False;
  N := Length(Returns);
  Stats.Periods := N;
  if (N < 2) or (PeriodsPerYear <= 0) then
    begin
      Stats.Message := 'need at least two periods';
      Exit;
    end;

  Mean := IndMean(Returns);
  SD := IndStdDev(Returns);
  Curve := WealthCurve(Returns);
  Wealth := Curve[N - 1];
  if Wealth <= 0 then
    begin
      Stats.Message := 'wealth turned non positive';
      Exit;
    end;

  Total := Wealth - 1.0;
  { Geometric annualisation: the only defensible way to state a multi period
    return as a yearly number. }
  Stats.TotalReturn := Total;
  Stats.AnnualReturn := Power(Wealth, PeriodsPerYear / N) - 1.0;
  Stats.AnnualVol := SD * Sqrt(PeriodsPerYear);
  if Stats.AnnualVol > 1E-12 then
      Stats.Sharpe := (Stats.AnnualReturn - RiskFreeAnnual) / Stats.AnnualVol;

  DownDev := DownsideDeviation(Returns, TargetAnnual, PeriodsPerYear);
  if DownDev > 1E-12 then
      Stats.Sortino := (Stats.AnnualReturn - TargetAnnual) / DownDev;

  Stats.MaxDrawdown := MaxDrawdownOf(Returns, Stats.PeakIndex, Stats.TroughIndex);
  if Abs(Stats.MaxDrawdown) > 1E-12 then
      Stats.Calmar := Stats.AnnualReturn / Abs(Stats.MaxDrawdown);

  Stats.VaR95 := VaRHistorical(Returns, 0.95);
  Stats.VaR99 := VaRHistorical(Returns, 0.99);
  Stats.CVaR95 := CVaRHistorical(Returns, 0.95);
  Stats.CVaR99 := CVaRHistorical(Returns, 0.99);

  { Third and fourth standardised central moments; the excess kurtosis uses
    the 3.0 baseline so a normal series reads 0. }
  Sum2 := 0; Sum3 := 0; Sum4 := 0;
  for I := 0 to N - 1 do
    begin
      Sum2 := Sum2 + Sqr(Returns[I] - Mean);
      Sum3 := Sum3 + Power(Returns[I] - Mean, 3);
      Sum4 := Sum4 + Power(Returns[I] - Mean, 4);
    end;
  Sum2 := Sum2 / N;
  if Sum2 > 1E-18 then
    begin
      Stats.Skew := (Sum3 / N) / Power(Sum2, 1.5);
      Stats.ExcessKurtosis := (Sum4 / N) / Sqr(Sum2) - 3.0;
    end;

  Stats.Valid := True;
  Stats.Message := Format('%d periods, annual %.2f%%, vol %.2f%%, mdd %.2f%%',
    [N, Stats.AnnualReturn * 100, Stats.AnnualVol * 100,
     Stats.MaxDrawdown * 100]);
  Result := True;
end;

function RelativePerformance(const PortReturns, BenchReturns: TIndFloatArray;
  const RiskFreeAnnual: Double; const PeriodsPerYear: Integer;
  out Rel: TIndRelPerf): Boolean;
var
  I, N: Integer;
  Active: TIndFloatArray;
  Corr, SdP, SdB, Cov, VarB, Beta, MeanActive, SdActive: Double;
  AnnP, AnnB, AnnActive: Double;
  PStats, BStats: TIndPerfStats;
begin
  Rel.Beta := 0;
  Rel.Correlation := 0;
  Rel.AlphaAnnual := 0;
  Rel.ActiveReturnAnnual := 0;
  Rel.TrackingErrorAnnual := 0;
  Rel.InformationRatio := 0;
  Rel.Valid := False;
  Rel.Message := '';
  Result := False;
  N := Min(Length(PortReturns), Length(BenchReturns));
  if (N < 3) or (PeriodsPerYear <= 0) then
    begin
      Rel.Message := 'need at least three aligned periods';
      Exit;
    end;

  Corr := IndPearson(PortReturns, BenchReturns);
  SdP := IndStdDev(PortReturns);
  SdB := IndStdDev(BenchReturns);
  if SdB < 1E-12 then
    begin
      Rel.Message := 'benchmark has zero variance';
      Exit;
    end;
  Cov := Corr * SdP * SdB;
  VarB := Sqr(SdB);
  Beta := Cov / VarB;

  SetLength(Active, N);
  for I := 0 to N - 1 do
      Active[I] := PortReturns[I] - BenchReturns[I];
  MeanActive := IndMean(Active);
  SdActive := IndStdDev(Active);

  { Annualised Jensen alpha: the return above the CAPM requirement, not the
    regression intercept in period units. }
  if PerformanceStats(PortReturns, RiskFreeAnnual, 0.0, PeriodsPerYear, PStats)
    and PerformanceStats(BenchReturns, RiskFreeAnnual, 0.0, PeriodsPerYear, BStats) then
    begin
      AnnP := PStats.AnnualReturn;
      AnnB := BStats.AnnualReturn;
    end
  else
    begin
      AnnP := IndMean(PortReturns) * PeriodsPerYear;
      AnnB := IndMean(BenchReturns) * PeriodsPerYear;
    end;

  AnnActive := AnnP - AnnB;
  Rel.Beta := Beta;
  Rel.Correlation := Corr;
  Rel.AlphaAnnual := AnnP - (RiskFreeAnnual + Beta * (AnnB - RiskFreeAnnual));
  Rel.ActiveReturnAnnual := AnnActive;
  Rel.TrackingErrorAnnual := SdActive * Sqrt(PeriodsPerYear);
  if Rel.TrackingErrorAnnual > 1E-12 then
      Rel.InformationRatio := AnnActive / Rel.TrackingErrorAnnual
  else if Abs(AnnActive) < 1E-12 then
      Rel.InformationRatio := 0
  else
      { A perfectly cloned benchmark has no active risk; a ratio against zero
        would be infinite, so it is reported as undefined instead. }
      Rel.InformationRatio := 0;

  Rel.Valid := True;
  Rel.Message := Format('beta %.3f, alpha %.2f%%, TE %.2f%%, IR %.2f',
    [Beta, Rel.AlphaAnnual * 100, Rel.TrackingErrorAnnual * 100,
     Rel.InformationRatio]);
  Result := True;
end;

function BrinsonAttribution(const Names: array of string;
  const Wp, Wb, Rp, Rb: TIndFloatArray; out Result_: TIndBrinson): Boolean;
var
  I, N: Integer;
  RbTotal, SumWp, SumWb, Active: Double;
begin
  Result_.Segments := nil;
  Result_.Allocation := 0;
  Result_.Selection := 0;
  Result_.Interaction := 0;
  Result_.ActiveReturn := 0;
  Result_.Residual := 0;
  Result_.Valid := False;
  Result_.Message := '';
  Result := False;
  N := Min(Min(Length(Names), Length(Wp)),
    Min(Min(Length(Wb), Length(Rp)), Length(Rb)));
  if N < 1 then
    begin
      Result_.Message := 'no segments';
      Exit;
    end;

  SumWp := 0; SumWb := 0; RbTotal := 0;
  for I := 0 to N - 1 do
    begin
      SumWp := SumWp + Wp[I];
      SumWb := SumWb + Wb[I];
      RbTotal := RbTotal + Wb[I] * Rb[I];
    end;
  { The benchmark total is the weight average of its segments, computed from
    the inputs rather than taken on trust. }
  if (Abs(SumWp - 1.0) > 0.01) or (Abs(SumWb - 1.0) > 0.01) then
    begin
      Result_.Message := Format('weights do not sum to one (%.4f / %.4f)',
        [SumWp, SumWb]);
      Exit;
    end;

  SetLength(Result_.Segments, N);
  for I := 0 to N - 1 do
    begin
      Result_.Segments[I].Name := Names[I];
      Result_.Segments[I].Wp := Wp[I];
      Result_.Segments[I].Wb := Wb[I];
      Result_.Segments[I].Rp := Rp[I];
      Result_.Segments[I].Rb := Rb[I];
      Result_.Segments[I].Allocation := (Wp[I] - Wb[I]) * (Rb[I] - RbTotal);
      Result_.Segments[I].Selection := Wb[I] * (Rp[I] - Rb[I]);
      Result_.Segments[I].Interaction := (Wp[I] - Wb[I]) * (Rp[I] - Rb[I]);
      Result_.Allocation := Result_.Allocation + Result_.Segments[I].Allocation;
      Result_.Selection := Result_.Selection + Result_.Segments[I].Selection;
      Result_.Interaction := Result_.Interaction + Result_.Segments[I].Interaction;
    end;

  Active := 0;
  for I := 0 to N - 1 do
      Active := Active + Wp[I] * Rp[I] - Wb[I] * Rb[I];
  Result_.ActiveReturn := Active;
  Result_.Residual := Active - (Result_.Allocation + Result_.Selection
    + Result_.Interaction);

  Result_.Valid := True;
  Result_.Message := Format('allocation %s%%, selection %s%%, ' +
    'interaction %s%%, active %s%%, residual %.6f%%',
    [SignedNum(Result_.Allocation * 100, 2),
     SignedNum(Result_.Selection * 100, 2),
     SignedNum(Result_.Interaction * 100, 2),
     SignedNum(Active * 100, 2), Result_.Residual * 100]);
  Result := True;
end;

end.
