unit Z.Industry.Pricing;

{
  Price and discount economics.

  A discount is not a sales lever, it is a purchase of volume at a price.  Two
  numbers decide whether the purchase was worth it, and both fit on one line:

    * the break-even lift - a discount of d on a gross margin of m needs the
      volume to grow by d / (m - d) before the gross profit returns to where it
      was.  Ten per cent off a thirty-five per cent margin needs thirty-five per
      cent more units, not ten.
    * the realised lift - what the market actually gives, which is the price
      elasticity at work: volume scales as (new price / old price) ^ -e.  With
      constant elasticity the profit curve in the discount has a closed-form
      maximum, so "how deep may we go" is arithmetic rather than a negotiation.

  The same arithmetic prices a cash discount: 2/10 net 30 is a loan from the
  customer at an annualised rate that most finance desks never compute.

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

type
  TPgPoints = array of Double;

  TPgCase = record
    BaseVolume: Double;
    Price: Double;
    VarCost: Double;
    FixedCost: Double;
    Elasticity: Double;
  end;

  TPgResult = record
    Discount: Double;
    Volume: Double;
    Revenue: Double;
    GrossProfit: Double;
    OperatingProfit: Double;
    UnitMargin: Double;
    BreakEvenLift: Double;
    RealisedLift: Double;
    Valid: Boolean;
    Message: string;
  end;

{ --- unit economics ----------------------------------------------------- }

function PgUnitMargin(const Price, VarCost: Double): Double;
function PgMarginRate(const Price, VarCost: Double): Double;
function PgElasticityThreshold(const MarginRate: Double): Double;

{ --- volume response ---------------------------------------------------- }

{ constant elasticity: Volume = Base * (1 - Discount) ^ -E }
function PgVolume(const BaseVolume, Discount, Elasticity: Double): Double;

{ --- the two lifts ------------------------------------------------------ }

{ how much volume a discount needs just to hold the gross profit it had }
function PgBreakEvenLift(const MarginRate, Discount: Double): Double;

{ how much volume the market actually hands over }
function PgRealisedLift(const Discount, Elasticity: Double): Double;

{ --- the case ----------------------------------------------------------- }

function PgEvaluate(const C: TPgCase; const Discount: Double): TPgResult;
function PgProfitAt(const C: TPgCase; const Discount: Double): Double;

{ Closed form: the discount that maximises (m - d) * (1 - d) ^ -e is
  d = (e*m - 1) / (e - 1), and there is no interior maximum when e*m <= 1 -
  that is the whole "discounts only work above a certain elasticity" story. }
function PgOptimalDiscount(const MarginRate, Elasticity: Double): Double;

{ The same maximum found by scanning, so the closed form has a witness. }
function PgOptimalDiscountGrid(const C: TPgCase; const Step: Double): Double;

{ --- cash discount ------------------------------------------------------ }

{ 2/10 net 30: the customer pays two per cent less for paying twenty days
  early.  Annualised, that is the rate the seller is paying for the money. }
function PgCashDiscountCost(const Pct, EarlyDays, NetDays: Double): Double;

implementation

function PgUnitMargin(const Price, VarCost: Double): Double;
begin
  Result := Price - VarCost;
end;

function PgMarginRate(const Price, VarCost: Double): Double;
begin
  if Price <= 0 then
    Result := 0
  else
    Result := (Price - VarCost) / Price;
end;

{ Below this elasticity every discount loses money, however small: the volume
  cannot grow fast enough to pay for the price it gave away. }
function PgElasticityThreshold(const MarginRate: Double): Double;
begin
  if MarginRate <= 0 then
    Result := 0
  else
    Result := 1 / MarginRate;
end;

function PgVolume(const BaseVolume, Discount, Elasticity: Double): Double;
begin
  if (Discount <= 0) then
    Result := BaseVolume
  else if (Discount >= 1) then
    Result := 0
  else
    Result := BaseVolume * Power(1 - Discount, -Elasticity);
end;

function PgBreakEvenLift(const MarginRate, Discount: Double): Double;
begin
  if MarginRate <= Discount then
    Result := 1E9            { the discount wipes the margin out entirely }
  else
    Result := Discount / (MarginRate - Discount);
end;

function PgRealisedLift(const Discount, Elasticity: Double): Double;
begin
  Result := PgVolume(1, Discount, Elasticity) - 1;
end;

function PgEvaluate(const C: TPgCase; const Discount: Double): TPgResult;
var
  M: Double;
begin
  Result.Discount := Discount;
  Result.Valid := (C.BaseVolume > 0) and (C.Price > 0) and (C.Elasticity > 0);
  Result.Message := '';
  if not Result.Valid then
  begin
    Result.Message := 'volume, price and elasticity must be positive';
    Exit;
  end;

  M := PgMarginRate(C.Price, C.VarCost);
  Result.UnitMargin := C.Price * (1 - Discount) - C.VarCost;
  Result.Volume := PgVolume(C.BaseVolume, Discount, C.Elasticity);
  Result.Revenue := Result.Volume * C.Price * (1 - Discount);
  Result.GrossProfit := Result.Volume * Result.UnitMargin;
  Result.OperatingProfit := Result.GrossProfit - C.FixedCost;
  Result.BreakEvenLift := PgBreakEvenLift(M, Discount);
  Result.RealisedLift := PgRealisedLift(Discount, C.Elasticity);
end;

function PgProfitAt(const C: TPgCase; const Discount: Double): Double;
begin
  Result := PgEvaluate(C, Discount).OperatingProfit;
end;

function PgOptimalDiscount(const MarginRate, Elasticity: Double): Double;
begin
  if (Elasticity <= 1) or (Elasticity * MarginRate <= 1) then
    Result := 0
  else
    Result := (Elasticity * MarginRate - 1) / (Elasticity - 1);
end;

function PgOptimalDiscountGrid(const C: TPgCase; const Step: Double): Double;
var
  D, Best, BestP, P: Double;
begin
  Best := PgProfitAt(C, 0);
  BestP := Best;
  D := Step;
  while D < 0.6 do
  begin
    P := PgProfitAt(C, D);
    if P > BestP then
    begin
      BestP := P;
      Best := D;
    end;
    D := D + Step;
  end;
  Result := Best;
end;

function PgCashDiscountCost(const Pct, EarlyDays, NetDays: Double): Double;
begin
  if (Pct <= 0) or (Pct >= 1) or (NetDays <= EarlyDays) then
    Exit(0);
  { the customer either pays Pct less now or the full amount NetDays later;
    the annualised cost of that trade is the classic 2/10 net 30 figure }
  Result := Pct / (1 - Pct) * 365 / (NetDays - EarlyDays);
end;

end.
