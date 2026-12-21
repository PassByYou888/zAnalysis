{ ****************************************************************************** }
{ * Z.Industry.Maintenance                                                     * }
{ *                                                                            * }
{ * Maintenance strategy economics for a repairable asset: Weibull life,       * }
{ * age-based replacement, the interval that minimises cost per unit time and  * }
{ * the availability that interval buys.                                       * }
{ *                                                                            * }
{ * Why this unit exists: "replace every N months" is usually a supplier       * }
{ * number. Replacing early wastes good life, replacing late pays for failure, * }
{ * and the trade only becomes visible when the life distribution and both     * }
{ * bills sit in one cost-per-unit-time formula. That formula, its optimum and  * }
{ * its availability are here, so a recommendation can be checked instead of   * }
{ * repeated.                                                                  * }
{ *                                                                            * }
{ * Contracts that matter:                                                     * }
{ *   - The life model is Weibull with shape above one (wear-out). At or below * }
{ *     unit shape the hazard does not rise, nothing is gained by replacing on * }
{ *     age, and the optimiser must return "no interior optimum" rather than a * }
{ *     boundary value that looks like an answer.                              * }
{ *   - The objective is cost per unit time, not cost per replacement:         * }
{ *     (Cp + Cf*F(t)) / integral of R over 0..t. Using the wrong denominator   * }
{ *     pushes the optimum towards the shortest interval.                      * }
{ *   - Availability comes from the same integrals: uptime is the integral of   * }
{ *     R, downtime is planned hours weighted by R(t) plus corrective hours    * }
{ *     weighted by F(t).                                                      * }
{ *   - The caller supplies the time unit and the currency; the unit never     * }
{ *     assumes a calendar or a working year.                                  * }
{ ****************************************************************************** }

unit Z.Industry.Maintenance;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Industry.Common;

type
  { Weibull life: Shape is the wear-out exponent (beta), Scale is the
    characteristic life (eta) in the caller's time unit. }
  TWeibull = record
    Shape: Double;
    Scale: Double;
  end;

  TMaintenancePlan = record
    Interval: Double;       { replacement interval, time units; 0 = run to failure }
    CostPerUnit: Double;    { expected cost per asset time unit }
    Availability: Double;   { uptime over cycle time }
    Replacements: Double;   { replacements per 100 time units }
    DowntimeHours: Double;  { expected downtime hours per replacement cycle }
  end;

function MakeWeibull(const Shape, Scale: Double): TWeibull;
{ Survival probability R(t). }
function WbReliability(const W: TWeibull; const T: Double): Double;
{ Cumulative failure probability F(t) = 1 - R(t). }
function WbCdf(const W: TWeibull; const T: Double): Double;
{ Instantaneous failure rate h(t) = (beta/eta)(t/eta)^(beta-1). }
function WbHazard(const W: TWeibull; const T: Double): Double;
{ Mean time to failure: eta * Gamma(1 + 1/beta). }
function WbMttf(const W: TWeibull): Double;
{ Age at which survival reaches the given level: the "90 percent life". }
function WbLifeAtReliability(const W: TWeibull; const R: Double): Double;
{ Gamma function by the Lanczos approximation, accurate to ~1e-10 for x>0. }
function MtGamma(const X: Double): Double;

{ Expected life of one replacement cycle: the integral of R from 0 to T. }
function MtExpectedLife(const W: TWeibull; const Interval: Double): Double;
{ Age-based replacement: (Cp + Cf*F(t)) / expected life. }
function MtAgeCostRate(const W: TWeibull; const Interval, PlannedCost,
  FailureCost: Double): Double;
{ The interval minimising the cost rate above, searched on a grid and refined
  by golden section. Returns 0 when no interior optimum exists (shape <= 1). }
function MtOptimalInterval(const W: TWeibull; const PlannedCost, FailureCost,
  MaxInterval: Double; out BestRate: Double): Double;
{ Run to failure: every failure costs Cf and every cycle lasts an MTTF. }
function MtFailureCostRate(const W: TWeibull; const FailureCost: Double): Double;
{ Availability of a replacement policy: uptime / (uptime + downtime).
  Time is metered in the life unit (months, say), the two repair durations are
  in hours, and HoursPerUnit converts one into the other so the ratio is
  dimensionless as it has to be. }
function MtAvailability(const W: TWeibull; const Interval, PlannedHours,
  FailureHours, HoursPerUnit: Double): Double;
{ Everything a proposal needs about one policy, in one record. Interval 0 means
  run to failure. }
function MtPlan(const W: TWeibull; const Interval, PlannedCost, FailureCost,
  PlannedHours, FailureHours, HoursPerUnit: Double): TMaintenancePlan;

implementation

function MakeWeibull(const Shape, Scale: Double): TWeibull;
begin
  Result.Shape := Shape;
  Result.Scale := Scale;
end;

function WbReliability(const W: TWeibull; const T: Double): Double;
begin
  Result := 1.0;
  if T <= 0 then Exit;
  if W.Scale <= IndEps then Exit;
  Result := Exp(-Power(T / W.Scale, W.Shape));
end;

function WbCdf(const W: TWeibull; const T: Double): Double;
begin
  Result := 1.0 - WbReliability(W, T);
end;

function WbHazard(const W: TWeibull; const T: Double): Double;
begin
  Result := 0;
  if T <= 0 then Exit;
  if W.Scale <= IndEps then Exit;
  Result := (W.Shape / W.Scale) * Power(T / W.Scale, W.Shape - 1.0);
end;

function MtGamma(const X: Double): Double;
const
  G: array[0..8] of Double = (0.99999999999980993, 676.5203681218851,
    -1259.1392167224028, 771.32342877765313, -176.61502916214059,
    12.507343278686905, -0.13857109526572012, 9.9843695780195716E-6,
    1.5056327351493116E-7);
var
  Y, T, Sum: Double;
  I: Integer;
begin
  if X < 0.5 then
    begin
      { Reflection: Gamma(x)*Gamma(1-x) = pi / sin(pi*x). }
      Result := Pi / (Sin(Pi * X) * MtGamma(1.0 - X));
      Exit;
    end;
  Y := X - 1.0;
  T := Y + 7.5;
  Sum := G[0];
  for I := 1 to 8 do
      Sum := Sum + G[I] / (Y + I);
  Result := Sqrt(2 * Pi) * Power(T, Y + 0.5) * Exp(-T) * Sum;
end;

function WbMttf(const W: TWeibull): Double;
begin
  Result := 0;
  if W.Scale <= IndEps then Exit;
  Result := W.Scale * MtGamma(1.0 + 1.0 / W.Shape);
end;

function WbLifeAtReliability(const W: TWeibull; const R: Double): Double;
var
  Level: Double;
begin
  Result := 0;
  if W.Scale <= IndEps then Exit;
  Level := R;
  if Level <= 0 then Exit;
  if Level > 1 then Level := 1;
  Result := W.Scale * Power(-Ln(Level), 1.0 / W.Shape);
end;

function MtExpectedLife(const W: TWeibull; const Interval: Double): Double;
var
  I, Steps: Integer;
  H, Sum, U: Double;
begin
  Result := 0;
  if Interval <= 0 then Exit;
  { Simpson over [0, interval]: the integrand is smooth and bounded by 1. }
  Steps := 240;
  H := Interval / Steps;
  Sum := WbReliability(W, 0) + WbReliability(W, Interval);
  for I := 1 to Steps - 1 do
    begin
      U := I * H;
      if Odd(I) then
          Sum := Sum + 4.0 * WbReliability(W, U)
      else
          Sum := Sum + 2.0 * WbReliability(W, U);
    end;
  Result := Sum * H / 3.0;
end;

function MtAgeCostRate(const W: TWeibull; const Interval, PlannedCost,
  FailureCost: Double): Double;
var
  Life: Double;
begin
  Result := 0;
  if Interval <= 0 then Exit;
  Life := MtExpectedLife(W, Interval);
  if Life <= IndEps then Exit;
  Result := (PlannedCost + FailureCost * WbCdf(W, Interval)) / Life;
end;

function MtOptimalInterval(const W: TWeibull; const PlannedCost, FailureCost,
  MaxInterval: Double; out BestRate: Double): Double;
var
  I, N, BestIdx: Integer;
  T, Rate, Lo, Hi, Mid, RLo, RMid: Double;
begin
  Result := 0;
  BestRate := MtFailureCostRate(W, FailureCost);
  { A non-increasing hazard means pre-emptive replacement only adds cost. }
  if W.Shape <= 1.0 then Exit;
  if MaxInterval <= 0 then Exit;

  N := 240;
  BestIdx := 0;
  for I := 1 to N do
    begin
      T := MaxInterval * I / N;
      Rate := MtAgeCostRate(W, T, PlannedCost, FailureCost);
      if I = 1 then
        begin
          BestRate := Rate;
          BestIdx := 1;
        end
      else if Rate < BestRate then
        begin
          BestRate := Rate;
          BestIdx := I;
        end;
    end;
  if (BestIdx <= 1) or (BestIdx >= N) then
    begin
      { A boundary answer is not an answer: report that there is none. }
      BestRate := MtFailureCostRate(W, FailureCost);
      Exit;
    end;

  { Golden-section refinement inside the bracketing grid cell. }
  Lo := MaxInterval * (BestIdx - 1) / N;
  Hi := MaxInterval * (BestIdx + 1) / N;
  for I := 1 to 48 do
    begin
      Mid := (Lo + Hi) / 2.0;
      RLo := MtAgeCostRate(W, (Lo + Mid) / 2.0, PlannedCost, FailureCost);
      RMid := MtAgeCostRate(W, (Mid + Hi) / 2.0, PlannedCost, FailureCost);
      if RLo < RMid then
          Hi := (Mid + Hi) / 2.0
      else
          Lo := (Lo + Mid) / 2.0;
    end;
  Result := (Lo + Hi) / 2.0;
  BestRate := MtAgeCostRate(W, Result, PlannedCost, FailureCost);
end;

function MtFailureCostRate(const W: TWeibull; const FailureCost: Double): Double;
var
  M: Double;
begin
  Result := 0;
  M := WbMttf(W);
  if M <= IndEps then Exit;
  Result := FailureCost / M;
end;

function MtAvailability(const W: TWeibull; const Interval, PlannedHours,
  FailureHours, HoursPerUnit: Double): Double;
var
  Up, Down, R, F: Double;
begin
  Result := 0;
  if Interval <= 0 then Exit;
  R := WbReliability(W, Interval);
  F := 1.0 - R;
  Up := MtExpectedLife(W, Interval) * HoursPerUnit;
  Down := PlannedHours * R + FailureHours * F;
  if (Up + Down) <= IndEps then Exit;
  Result := Up / (Up + Down);
end;

function MtPlan(const W: TWeibull; const Interval, PlannedCost, FailureCost,
  PlannedHours, FailureHours, HoursPerUnit: Double): TMaintenancePlan;
var
  MTtf: Double;
begin
  Result := Default(TMaintenancePlan);
  Result.Interval := Interval;
  if Interval > 0 then
    begin
      Result.CostPerUnit := MtAgeCostRate(W, Interval, PlannedCost, FailureCost);
      Result.Availability := MtAvailability(W, Interval, PlannedHours,
        FailureHours, HoursPerUnit);
      Result.Replacements := 100.0 / Interval;
      Result.DowntimeHours := PlannedHours * WbReliability(W, Interval)
        + FailureHours * WbCdf(W, Interval);
    end
  else
    begin
      MTtf := WbMttf(W);
      Result.CostPerUnit := MtFailureCostRate(W, FailureCost);
      { Run to failure: every cycle ends in corrective work. }
      if MTtf > IndEps then
        begin
          Result.Availability := (MTtf * HoursPerUnit)
            / (MTtf * HoursPerUnit + FailureHours);
          Result.Replacements := 100.0 / MTtf;
          Result.DowntimeHours := FailureHours;
        end;
    end;
end;

end.
