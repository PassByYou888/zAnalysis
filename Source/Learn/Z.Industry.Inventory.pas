unit Z.Industry.Inventory;

{
  Inventory replenishment economics.

  Two numbers decide a stock item: how often to order, and how much buffer to
  keep while the order is in transit.  Both look like preferences and both are
  arithmetic:

    * order quantity - the square root law.  Ordering cost falls with fewer,
      larger orders; holding cost rises with them.  The sum has a flat bottom,
      which is why a quantity somewhat off the optimum loses almost nothing -
      and why arguing about the last hundred pieces is a waste of a meeting.
    * buffer - driven by demand variability during lead time and by the service
      level someone promised.  Cycle service level (no stockout in a cycle) and
      fill rate (share of demand served from stock) are different promises at
      different prices; quoting one and delivering the other is a common lie.

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

type
  TInvDoubles = array of Double;

  TInvEcon = record
    OrdersPerYear: Double;
    OrderingCost: Double;
    CycleStock: Double;
    HoldingCost: Double;
    SafetyStock: Double;
    AverageInventory: Double;
    ShortagePerCycle: Double;
    ShortagesPerYear: Double;
    ShortageCost: Double;
    Total: Double;
    FillRate: Double;
    TurnsPerYear: Double;
    Valid: Boolean;
    Message: string;
  end;

  TInvAbcClass = (abA, abB, abC);
  TInvAbcArray = array of TInvAbcClass;

const
  InvDaysPerYear = 365.0;

{ --- normal helpers ----------------------------------------------------- }

function InvNormalCdf(const Z: Double): Double;
function InvNormalPdf(const Z: Double): Double;

{ Inverse standard normal (Acklam's rational approximation).  Needed because the
  service level is the input a manager owns and z is the input formulas want. }
function InvNormalQuantile(const P: Double): Double;

{ Standard loss function L(z) = phi(z) - z * (1 - Phi(z)). }
function InvLossZ(const Z: Double): Double;

{ --- order quantity ----------------------------------------------------- }

function InvEoq(const AnnualDemand, OrderCost, HoldingCostPerUnitYear: Double): Double;
function InvEoqCost(const AnnualDemand, Qty, OrderCost,
  HoldingCostPerUnitYear: Double): Double;
function InvOrdersPerYear(const AnnualDemand, Qty: Double): Double;
function InvHoldingCostPerUnit(const UnitCost, CarryingRate: Double): Double;

{ --- buffer ------------------------------------------------------------- }

function InvSafetyStock(const SigmaDaily, LeadDays, ZValue: Double): Double;
function InvReorderPoint(const AvgDaily, LeadDays, SafetyStock: Double): Double;
function InvCycleServiceZ(const ServiceLevel: Double): Double;
function InvFillRate(const Qty, SigmaLead, ZValue: Double): Double;
function InvShortagePerCycle(const SigmaLead, ZValue: Double): Double;

{ --- the money ---------------------------------------------------------- }

function InvInventoryEconomics(const AnnualDemand, Qty, OrderCost,
  HoldingCostPerUnitYear, SigmaDaily, LeadDays, ZValue,
  ShortagePenalty: Double): TInvEcon;

{ The service level nobody chooses explicitly: where holding the extra buffer
  costs as much as the shortage it prevents.  Scanned on z, because the cost is
  flat near the answer and a closed form is not needed to find a flat minimum. }
function InvOptimalZ(const AnnualDemand, Qty, HoldingCostPerUnitYear,
  SigmaDaily, LeadDays, ShortagePenalty: Double; out BestCost: Double): Double;

{ --- ABC ---------------------------------------------------------------- }

function InvAbcSplit(const Values: TInvDoubles; const CutA, CutB: Double;
  out Classes: TInvAbcArray; out ValueA, ValueB: Double): Boolean;

implementation

function InvNormalCdf(const Z: Double): Double;
const
  C1 = 0.0705230784; C2 = 0.0422820123; C3 = 0.0092705272;
  C4 = 0.0001520143; C5 = 0.0002765672; C6 = 0.0000430638;
var
  Sign, X, Denom, Power: Double;
begin
  Sign := 1;
  X := Z / Sqrt(2);
  if X < 0 then
    begin
      Sign := -1;
      X := -X;
    end;
  Denom := 1 + C1 * X + C2 * Sqr(X) + C3 * Sqr(X) * X + C4 * Sqr(Sqr(X))
    + C5 * Sqr(Sqr(X)) * X + C6 * Sqr(Sqr(X)) * Sqr(X);
  Power := Denom;
  Power := Sqr(Power);
  Power := Sqr(Power);
  Power := Sqr(Power);
  Power := Sqr(Power);
  if Power < 1E-12 then
    Power := 1E-12;
  Result := 0.5 * (1 + Sign * (1 - 1 / Power));
end;

function InvNormalPdf(const Z: Double): Double;
begin
  Result := Exp(-Z * Z / 2) / Sqrt(2 * Pi);
end;

function InvNormalQuantile(const P: Double): Double;
const
  A: array[0..5] of Double = (-3.969683028665376E+01, 2.209460984245205E+02,
    -2.759285104469687E+02, 1.383577518672690E+02, -3.066479806614716E+01,
    2.506628277459239E+00);
  B: array[0..4] of Double = (-5.447609879822406E+01, 1.615858368580409E+02,
    -1.556989798598866E+02, 6.680131188771972E+01, -1.328068155288572E+01);
  C: array[0..5] of Double = (-7.784894002430293E-03, -3.223964580411365E-01,
    -2.400758277161838E+00, -2.549732539343734E+00, 4.374664141464968E+00,
    2.938163982698783E+00);
  D: array[0..3] of Double = (7.784695709041462E-03, 3.224671290700398E-01,
    2.445134137142996E+00, 3.754408661907416E+00);
  PLow = 0.02425;
  PHigh = 0.97575;
var
  Q, R: Double;
begin
  if (P <= 0) or (P >= 1) then
    begin
      if P <= 0 then
        Result := -1E9
      else
        Result := 1E9;
      Exit;
    end;
  if P < PLow then
    begin
      Q := Sqrt(-2 * Ln(P));
      Result := (((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q
        + C[5]) / ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1);
    end
  else if P <= PHigh then
    begin
      Q := P - 0.5;
      R := Q * Q;
      Result := (((((A[0] * R + A[1]) * R + A[2]) * R + A[3]) * R + A[4]) * R
        + A[5]) * Q / (((((B[0] * R + B[1]) * R + B[2]) * R + B[3]) * R + B[4])
        * R + 1);
    end
  else
    begin
      Q := Sqrt(-2 * Ln(1 - P));
      Result := -(((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q
        + C[5]) / ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1);
    end;
end;

function InvLossZ(const Z: Double): Double;
begin
  Result := InvNormalPdf(Z) - Z * (1 - InvNormalCdf(Z));
end;

function InvHoldingCostPerUnit(const UnitCost, CarryingRate: Double): Double;
begin
  Result := UnitCost * CarryingRate;
end;

function InvEoq(const AnnualDemand, OrderCost, HoldingCostPerUnitYear: Double): Double;
begin
  if (AnnualDemand <= 0) or (OrderCost <= 0) or (HoldingCostPerUnitYear <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := Sqrt(2 * AnnualDemand * OrderCost / HoldingCostPerUnitYear);
end;

function InvOrdersPerYear(const AnnualDemand, Qty: Double): Double;
begin
  if Qty <= 0 then
    Result := 0
  else
    Result := AnnualDemand / Qty;
end;

function InvEoqCost(const AnnualDemand, Qty, OrderCost,
  HoldingCostPerUnitYear: Double): Double;
begin
  if Qty <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Result := AnnualDemand / Qty * OrderCost + Qty / 2 * HoldingCostPerUnitYear;
end;

function InvCycleServiceZ(const ServiceLevel: Double): Double;
begin
  Result := InvNormalQuantile(ServiceLevel);
end;

function InvSafetyStock(const SigmaDaily, LeadDays, ZValue: Double): Double;
begin
  if (SigmaDaily <= 0) or (LeadDays <= 0) then
    begin
      Result := 0;
      Exit;
    end;
  Result := ZValue * SigmaDaily * Sqrt(LeadDays);
  if Result < 0 then
    Result := 0;
end;

function InvReorderPoint(const AvgDaily, LeadDays, SafetyStock: Double): Double;
begin
  Result := AvgDaily * LeadDays + SafetyStock;
end;

function InvShortagePerCycle(const SigmaLead, ZValue: Double): Double;
begin
  if SigmaLead <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Result := SigmaLead * InvLossZ(ZValue);
end;

function InvFillRate(const Qty, SigmaLead, ZValue: Double): Double;
var
  Short: Double;
begin
  if Qty <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Short := InvShortagePerCycle(SigmaLead, ZValue);
  Result := 1 - Short / Qty;
  if Result < 0 then
    Result := 0;
  if Result > 1 then
    Result := 1;
end;

function InvInventoryEconomics(const AnnualDemand, Qty, OrderCost,
  HoldingCostPerUnitYear, SigmaDaily, LeadDays, ZValue,
  ShortagePenalty: Double): TInvEcon;
var
  SigmaLead, ShortPerCycle, Cycles: Double;
begin
  Result := Default(TInvEcon);
  if (AnnualDemand <= 0) or (Qty <= 0) then
    begin
      Result.Message := 'demand and quantity must be positive';
      Exit;
    end;

  Result.OrdersPerYear := AnnualDemand / Qty;
  Result.OrderingCost := Result.OrdersPerYear * OrderCost;
  Result.CycleStock := Qty / 2;
  Result.HoldingCost := Result.CycleStock * HoldingCostPerUnitYear;
  SigmaLead := SigmaDaily * Sqrt(LeadDays);
  Result.SafetyStock := InvSafetyStock(SigmaDaily, LeadDays, ZValue);
  Result.AverageInventory := Result.CycleStock + Result.SafetyStock;

  { Shortage is charged per unit missing and scales with the number of cycles:
    more orders per year means more chances to run dry. }
  ShortPerCycle := InvShortagePerCycle(SigmaLead, ZValue);
  Result.ShortagePerCycle := ShortPerCycle;
  Cycles := Result.OrdersPerYear;
  Result.ShortagesPerYear := ShortPerCycle * Cycles;
  Result.ShortageCost := Result.ShortagesPerYear * ShortagePenalty;

  Result.Total := Result.OrderingCost + Result.HoldingCost + Result.ShortageCost;
  Result.FillRate := InvFillRate(Qty, SigmaLead, ZValue);
  if Result.AverageInventory > 0 then
    Result.TurnsPerYear := AnnualDemand / Result.AverageInventory
  else
    Result.TurnsPerYear := 0;
  Result.Valid := True;
end;

function InvOptimalZ(const AnnualDemand, Qty, HoldingCostPerUnitYear,
  SigmaDaily, LeadDays, ShortagePenalty: Double; out BestCost: Double): Double;
const
  Steps = 3200;
  ZMax = 4.0;
var
  I: Integer;
  Z, C, BestZ: Double;
begin
  { The ordering cost does not move with z, so it is left out of the scan: only
    buffer and shortage trade here. }
  BestZ := 0;
  BestCost := 0;
  for I := 0 to Steps do
    begin
      Z := ZMax * I / Steps;
      C := InvSafetyStock(SigmaDaily, LeadDays, Z) * HoldingCostPerUnitYear
        + InvShortagePerCycle(SigmaDaily * Sqrt(LeadDays), Z)
        * (AnnualDemand / Qty) * ShortagePenalty;
      if (I = 0) or (C < BestCost) then
        begin
          BestCost := C;
          BestZ := Z;
        end;
    end;
  Result := BestZ;
end;

function InvAbcSplit(const Values: TInvDoubles; const CutA, CutB: Double;
  out Classes: TInvAbcArray; out ValueA, ValueB: Double): Boolean;
var
  I, J, N, Best, SwapIdx: Integer;
  Total, Cum, BestV, Share: Double;
  Order: array of Integer;
begin
  N := Length(Values);
  SetLength(Classes, N);
  ValueA := 0;
  ValueB := 0;
  Result := N > 0;
  if not Result then
    Exit;

  Total := 0;
  for I := 0 to N - 1 do
    Total := Total + Max(0, Values[I]);
  if Total <= 0 then
    begin
      SetLength(Classes, 0);
      Result := False;
      Exit;
    end;

  { Sort an index vector, not the values: the classes must land back on the
    caller's own items, and a value sort that forgets the index silently labels
    the wrong items. }
  SetLength(Order, N);
  for I := 0 to N - 1 do
    Order[I] := I;
  for I := 0 to N - 2 do
    begin
      Best := I;
      BestV := Max(0, Values[Order[I]]);
      for J := I + 1 to N - 1 do
        if Max(0, Values[Order[J]]) > BestV then
          begin
            Best := J;
            BestV := Max(0, Values[Order[J]]);
          end;
      if Best <> I then
        begin
          SwapIdx := Order[I];
          Order[I] := Order[Best];
          Order[Best] := SwapIdx;
        end;
    end;

  Cum := 0;
  for I := 0 to N - 1 do
    begin
      Cum := Cum + Max(0, Values[Order[I]]);
      Share := Cum / Total;
      if Share <= CutA then
        Classes[Order[I]] := abA
      else if Share <= CutB then
        Classes[Order[I]] := abB
      else
        Classes[Order[I]] := abC;
    end;

  { Report the value share each class actually holds, measured rather than
    assumed from the cut-offs. }
  for I := 0 to N - 1 do
    case Classes[I] of
      abA: ValueA := ValueA + Max(0, Values[I]);
      abB: ValueB := ValueB + Max(0, Values[I]);
    end;
  ValueA := ValueA / Total;
  ValueB := ValueB / Total;
end;

end.
