unit Z.Insurance.Actuarial;

{
  Reserving and profitability for a non-life insurer, with the one number the
  regulator cares about: the IBNR reserve, computed by chain ladder.

  Chain ladder is a development triangle and a set of volume-weighted age-to-
  age factors:

      f(j) = sum over years of C(i, j+1) / sum over years of C(i, j)
      ultimate(i) = C(i, latest) * product of f(j) from latest to last
      IBNR(i) = ultimate(i) - C(i, latest)

  Volume weighting is not a detail: a simple average of the year-by-year
  ratios lets a tiny accident year swing the factor, which is how reserves get
  restated two quarters later.

  Also here: loss ratio, expense ratio, combined ratio, the deductible
  expected loss under an exponential severity model, and renewal rate.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common;

type
  { Rows are accident years, columns are development periods, cumulative paid.
    A zero (or a column beyond the row length) means "not yet observed". }
  TIndTriangle = array of TIndFloatArray;

  TIndReserve = record
    Factors: TIndFloatArray;
    Ultimates: TIndFloatArray;
    IBNR: TIndFloatArray;
    LatestPaid: TIndFloatArray;
    TotalIBNR, TotalUltimate, TotalPaid: Double;
    Valid: Boolean;
    Message: string;
  end;

function ChainLadder(const Triangle: TIndTriangle; out Reserve: TIndReserve): Boolean;

{ Paid losses over earned premium.  Both net of reinsurance, same period. }
function LossRatio(const IncurredLosses, EarnedPremium: Double): Double;
function ExpenseRatio(const UnderwritingExpenses, EarnedPremium: Double): Double;
function CombinedRatio(const IncurredLosses, UnderwritingExpenses,
  EarnedPremium: Double): Double;
function UnderwritingMargin(const IncurredLosses, UnderwritingExpenses,
  EarnedPremium: Double): Double;

{ Expected insurer payment per claim with a straight deductible, exponential
  severity with mean Theta.  E[min(X,d)] = Theta * (1 - exp(-d/Theta)). }
function DeductibleExpectedLoss(const Theta, Deductible: Double): Double;

{ Expected payment above the deductible: Theta * exp(-d/Theta). }
function ExcessExpectedLoss(const Theta, Deductible: Double): Double;

function RenewalRate(const RenewedPolicies, ExpiringPolicies: Integer): Double;

implementation

function ChainLadder(const Triangle: TIndTriangle; out Reserve: TIndReserve): Boolean;
var
  Rows, MaxDev, I, J, D, Latest: Integer;
  SumCur, SumNext, Product: Double;
begin
  Reserve.Factors := nil;
  Reserve.Ultimates := nil;
  Reserve.IBNR := nil;
  Reserve.LatestPaid := nil;
  Reserve.TotalIBNR := 0;
  Reserve.TotalUltimate := 0;
  Reserve.TotalPaid := 0;
  Reserve.Valid := False;
  Reserve.Message := '';
  Result := False;

  Rows := Length(Triangle);
  if Rows < 2 then
    begin
      Reserve.Message := 'a triangle needs at least two accident years';
      Exit;
    end;

  MaxDev := 0;
  for I := 0 to Rows - 1 do
      MaxDev := Max(MaxDev, Length(Triangle[I]));
  if MaxDev < 2 then
    begin
      Reserve.Message := 'a triangle needs at least two development periods';
      Exit;
    end;

  for I := 0 to Rows - 1 do
      for J := 0 to Length(Triangle[I]) - 1 do
          if Triangle[I][J] < 0 then
            begin
              Reserve.Message := 'negative cumulative paid loss';
              Exit;
            end;

  SetLength(Reserve.Factors, MaxDev - 1);
  for J := 0 to MaxDev - 2 do
    begin
      SumCur := 0;
      SumNext := 0;
      for I := 0 to Rows - 1 do
          if (J + 1 < Length(Triangle[I])) and (Triangle[I][J] > 0)
            and (Triangle[I][J + 1] > 0) then
            begin
              SumCur := SumCur + Triangle[I][J];
              SumNext := SumNext + Triangle[I][J + 1];
            end;
      { No pair of adjacent observations means the factor cannot be estimated;
        carrying 1.0 keeps the ultimate equal to the latest paid instead of
        inventing development. }
      if SumCur > 1E-12 then
          Reserve.Factors[J] := SumNext / SumCur
      else
          Reserve.Factors[J] := 1.0;
      if Reserve.Factors[J] < 1.0 - 1E-9 then
        begin
          { Cumulative paid losses do not fall; a factor below one means the
            triangle is incremental, not cumulative, or has recoveries baked in. }
          Reserve.Message := Format('factor %d is below one: triangle is not cumulative', [J]);
          Exit;
        end;
    end;

  SetLength(Reserve.LatestPaid, Rows);
  SetLength(Reserve.Ultimates, Rows);
  SetLength(Reserve.IBNR, Rows);
  for I := 0 to Rows - 1 do
    begin
      Latest := -1;
      for J := Length(Triangle[I]) - 1 downto 0 do
          if Triangle[I][J] > 0 then
            begin
              Latest := J;
              Break;
            end;
      if Latest < 0 then
        begin
          Reserve.Message := Format('accident year %d has no paid loss', [I]);
          Exit;
        end;

      Reserve.LatestPaid[I] := Triangle[I][Latest];
      Product := 1.0;
      for D := Latest to MaxDev - 2 do
          Product := Product * Reserve.Factors[D];
      Reserve.Ultimates[I] := Triangle[I][Latest] * Product;
      Reserve.IBNR[I] := Reserve.Ultimates[I] - Triangle[I][Latest];
      Reserve.TotalPaid := Reserve.TotalPaid + Triangle[I][Latest];
      Reserve.TotalUltimate := Reserve.TotalUltimate + Reserve.Ultimates[I];
      Reserve.TotalIBNR := Reserve.TotalIBNR + Reserve.IBNR[I];
    end;

  Reserve.Valid := True;
  Reserve.Message := Format('%d years, %d factors, IBNR %.1f on paid %.1f',
    [Rows, Length(Reserve.Factors), Reserve.TotalIBNR, Reserve.TotalPaid]);
  Result := True;
end;

function LossRatio(const IncurredLosses, EarnedPremium: Double): Double;
begin
  if EarnedPremium <= 0 then
      Exit(0);
  Result := IncurredLosses / EarnedPremium;
end;

function ExpenseRatio(const UnderwritingExpenses, EarnedPremium: Double): Double;
begin
  if EarnedPremium <= 0 then
      Exit(0);
  Result := UnderwritingExpenses / EarnedPremium;
end;

function CombinedRatio(const IncurredLosses, UnderwritingExpenses,
  EarnedPremium: Double): Double;
begin
  Result := LossRatio(IncurredLosses, EarnedPremium)
    + ExpenseRatio(UnderwritingExpenses, EarnedPremium);
end;

function UnderwritingMargin(const IncurredLosses, UnderwritingExpenses,
  EarnedPremium: Double): Double;
begin
  Result := 1.0 - CombinedRatio(IncurredLosses, UnderwritingExpenses, EarnedPremium);
end;

function DeductibleExpectedLoss(const Theta, Deductible: Double): Double;
begin
  if (Theta <= 0) or (Deductible < 0) then
      Exit(0);
  Result := Theta * (1.0 - Exp(-Deductible / Theta));
end;

function ExcessExpectedLoss(const Theta, Deductible: Double): Double;
begin
  if (Theta <= 0) or (Deductible < 0) then
      Exit(0);
  Result := Theta * Exp(-Deductible / Theta);
end;

function RenewalRate(const RenewedPolicies, ExpiringPolicies: Integer): Double;
begin
  if ExpiringPolicies <= 0 then
      Exit(0);
  Result := RenewedPolicies / ExpiringPolicies;
end;

end.
