{
  Beta-Binomial A/B testing.

  Each arm is a Bernoulli conversion count; the conjugate Beta prior turns
  the result into a posterior distribution.  The decision uses P(B > A) and
  the expected relative uplift, not a bare point estimate.
}

unit Z.Learn.BayesAB;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core, Z.Learn.Type_LIB, Z.Learn;

type
  TBayesExperiment = record
    Name: string;
    AViews, AConv, BViews, BConv: Integer;
    AAlpha, ABeta, BAlpha, BBeta: Double;
    AMean, BMean: Double;
    ALo, AHi, BLo, BHi: Double;
    ProbBBetter: Double;
    Uplift: Double;
    UpliftLo, UpliftHi: Double;
    Decision: string;
    DecisionCode: Integer;
  end;

function BetaPdf(const A, B, X: Double): Double;
function BetaCdf(const A, B, X: Double): Double;
function ProbBBetterA(const AAlpha, ABeta, BAlpha, BBeta: Double): Double;
procedure EvaluateExperiment(var E: TBayesExperiment);
function DecisionFor(const Prob, Uplift: Double): string;

implementation

function BetaPdf(const A, B, X: Double): Double;
var
  S1, S2: TLFloat;
  LnB: Double;
begin
  if (X <= 0) or (X >= 1) or (A <= 0) or (B <= 0) then Exit(0);
  LnB := LnGamma(A, S1) + LnGamma(B, S2) - LnGamma(A + B, S1);
  Result := Exp((A - 1) * Ln(X) + (B - 1) * Ln(1 - X) - LnB);
end;

function BetaCdf(const A, B, X: Double): Double;
begin
  if X <= 0 then Exit(0);
  if X >= 1 then Exit(1);
  Result := IncompleteBeta(A, B, X);
end;

function ProbBBetterA(const AAlpha, ABeta, BAlpha, BBeta: Double): Double;
const
  STEPS = 4000;
var
  I: Integer;
  X, Sum: Double;
begin
  Sum := 0;
  for I := 1 to STEPS do
    begin
      X := (I - 0.5) / STEPS;
      Sum := Sum + BetaPdf(AAlpha, ABeta, X) * BetaCdf(BAlpha, BBeta, X);
    end;
  Result := 1 - Sum / STEPS;
  if Result < 0 then Result := 0;
  if Result > 1 then Result := 1;
end;

function DecisionFor(const Prob, Uplift: Double): string;
begin
  if (Prob >= 0.95) and (Uplift >= 0.02) then
    Result := 'SHIP B'
  else if (Prob <= 0.05) then
    Result := 'KEEP A'
  else if (Prob >= 0.80) and (Uplift >= 0.02) then
    Result := 'KEEP TESTING'
  else
    Result := 'NO CLEAR WIN';
end;

procedure EvaluateExperiment(var E: TBayesExperiment);
var
  VA, VB, DVar: Double;
begin
  E.AAlpha := 1 + E.AConv;
  E.ABeta := 1 + (E.AViews - E.AConv);
  E.BAlpha := 1 + E.BConv;
  E.BBeta := 1 + (E.BViews - E.BConv);

  E.AMean := E.AAlpha / (E.AAlpha + E.ABeta);
  E.BMean := E.BAlpha / (E.BAlpha + E.BBeta);
  E.ALo := InvIncompleteBeta(E.AAlpha, E.ABeta, 0.025);
  E.AHi := InvIncompleteBeta(E.AAlpha, E.ABeta, 0.975);
  E.BLo := InvIncompleteBeta(E.BAlpha, E.BBeta, 0.025);
  E.BHi := InvIncompleteBeta(E.BAlpha, E.BBeta, 0.975);

  E.ProbBBetter := ProbBBetterA(E.AAlpha, E.ABeta, E.BAlpha, E.BBeta);
  if E.AMean > 0 then E.Uplift := E.BMean / E.AMean - 1
  else E.Uplift := 0;

  VA := E.AAlpha * E.ABeta /
    (Sqr(E.AAlpha + E.ABeta) * (E.AAlpha + E.ABeta + 1));
  VB := E.BAlpha * E.BBeta /
    (Sqr(E.BAlpha + E.BBeta) * (E.BAlpha + E.BBeta + 1));
  DVar := Sqrt(VA + VB);
  E.UpliftLo := (E.BMean - E.AMean - 1.96 * DVar) / Max(E.AMean, 1.0E-9);
  E.UpliftHi := (E.BMean - E.AMean + 1.96 * DVar) / Max(E.AMean, 1.0E-9);

  E.Decision := DecisionFor(E.ProbBBetter, E.Uplift);
  if E.Decision = 'SHIP B' then E.DecisionCode := 2
  else if E.Decision = 'KEEP TESTING' then E.DecisionCode := 1
  else E.DecisionCode := 0;
end;

end.