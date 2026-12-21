{ ****************************************************************************** }
{ * Z.Industry.RetailOps                                                     * }
{ *                                                                            * }
{ * Retail / commerce operations kit: intermittent demand, safety stock,      * }
{ * assortment roles, price elasticity, markdown economics, ABC control, and   * }
{ * basket affinity.                                                           * }
{ *                                                                            * }
{ * These are the numbers a category manager argues with a supplier about, so  * }
{ * the definitions are the published ones rather than house inventions:       * }
{ *   - Intermittent (slow moving) demand uses Croston's method and its        * }
{ *     Syntetos-Boylan Approximation. Treating a SKU that sells on 1 day in  * }
{ *     5 with a normal demand model overstates safety stock by a factor of    * }
{ *     roughly five and locks up cash that never moves.                       * }
{ *   - Safety stock = z * sigma_daily * sqrt(lead time). The sqrt is not      * }
{ *     cosmetic: it is the standard deviation of demand over the lead time    * }
{ *     under independent daily demand, and using the full lead time instead  * }
{ *     is the single most common overstock mistake.                           * }
{ *   - Price elasticity is the log-log slope, negative for normal goods, and * }
{ *     the profit-maximising price under constant elasticity is c*e/(1+e),    * }
{ *     which only exists for e < -1. Outside that range the model honestly    * }
{ *     reports "no interior optimum" instead of inventing a number.           * }
{ *   - ABC uses cumulative annual value (Pareto) with A = 70%, B = 90% as the * }
{ *     usual cut, but both shares are parameters because pharma and grocery   * }
{ *     do not agree on them.                                                  * }
{ ****************************************************************************** }

unit Z.Industry.RetailOps;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common, Z.Learn;

type
  TIndCharArray = array of Char;
  TIndRetailRole = (rrDestination, rrRoutine, rrSeasonal, rrConvenience);

  TIndForecast = record
    { Average demand per period from Croston's method. }
    Rate: Double;
    { Syntetos-Boylan corrected rate: better for a lumpy series because plain
      Croston is biased upward. Use this one for replenishment. }
    RateSBA: Double;
    SizeAverage: Double;
    IntervalAverage: Double;
    Occurrences: Integer;
    Periods: Integer;
    Valid: Boolean;
    Message: string;
  end;

{ Croston / SBA forecast for intermittent demand.
  Alpha is the smoothing constant for both the size and the interval, 0.1..0.2
  in practice. Demand values are per period and must be >= 0. }
function CrostonForecast(const Demand: TIndFloatArray; const Alpha: Double;
  out Forecast: TIndForecast): Boolean;

{ Seasonal index per period-of-year: mean demand in that slot divided by the
  overall mean. Returned array length equals PeriodsPerYear. }
function SeasonalIndex(const Demand: TIndFloatArray;
  const PeriodsPerYear: Integer): TIndFloatArray;

{ z * sigma * sqrt(lead time). ServiceLevel is the cycle service level, e.g.
  0.95, and is converted with the inverse normal CDF from Z.Learn. }
function SafetyStock(const AvgDemandPerDay, SigmaPerDay, LeadTimeDays,
  ServiceLevel: Double): Double;

{ Reorder point = demand during lead time + safety stock. }
function ReorderPoint(const AvgDemandPerDay, SigmaPerDay, LeadTimeDays,
  ServiceLevel: Double): Double;

{ Classic EOQ = sqrt(2 * annual demand * order cost / holding cost per unit). }
function EconomicOrderQuantity(const AnnualDemand, OrderCost,
  HoldingCostPerUnit: Double): Double;

{ Log-log elasticity: fit Ln(units) = a + e*Ln(price).
  Returns the slope e (negative for normal goods). }
function PriceElasticity(const Prices, Units: TIndFloatArray): Double;
function PriceElasticityR2(const Prices, Units: TIndFloatArray): Double;

{ Profit-maximising price for Q = k * p^e and unit cost c: p* = c*e/(1+e).
  Valid only for e < -1; otherwise Returns 0 and Valid = False, because a
  constant-elasticity model has no finite optimum there. }
function ProfitOptimalPrice(const UnitCost, Elasticity: Double;
  out OptimalPrice: Double): Boolean;

{ Assortment role from penetration and purchase frequency. The thresholds are
  the ones used in category management reviews: penetration is share of
  shoppers who bought the SKU in the period. }
function ClassifyRetailRole(const Penetration, PurchasesPerYear: Double): TIndRetailRole;

{ Pareto ABC classification on annual sales value (descending).
  Returns the class per item: 'A', 'B' or 'C'. }
function ABCClassify(const AnnualValues: TIndFloatArray;
  const AShare: Double; const BShare: Double;
  var Classes: TIndCharArray): Boolean;

{ Index-based variant so the caller keeps item identity in its own array. }
function ABCClassIndex(const AnnualValues: TIndFloatArray;
  const AShare: Double; const BShare: Double): TIndIntArray;

{ Basket affinity: lift of item B given item A, computed straight from the
  transaction list. This is the number behind "customers who bought X also
  bought Y"; lift <= 1 means the pairing is not worth shelf space. }
function BasketLift(const Transactions: TIndIntArray;
  const TransactionOfs: TIndIntArray;
  const ItemA, ItemB: Integer): Double;

implementation

function CrostonForecast(const Demand: TIndFloatArray; const Alpha: Double;
  out Forecast: TIndForecast): Boolean;
var
  I, N, Occurrences, LastIdx: Integer;
  A: Double;
  SizeAvg, IntervalAvg: Double;
begin
  FillChar(Forecast, SizeOf(Forecast), 0);
  Result := False;
  N := Length(Demand);
  if N < 2 then
    begin
      Forecast.Message := 'need at least two periods';
      Exit;
    end;
  A := IndClamp(Alpha, 0.01, 0.5);

  SizeAvg := 0;
  IntervalAvg := 0;
  Occurrences := 0;
  LastIdx := -1;
  for I := 0 to N - 1 do
    begin
      if Demand[I] <= 0 then
          Continue;
      Inc(Occurrences);
      if Occurrences = 1 then
        begin
          { Provisional seed: the demand size is known, the interval is not
            until a second demand appears. }
          SizeAvg := Demand[I];
          IntervalAvg := 1;
        end
      else if Occurrences = 2 then
        begin
          { The first measurable gap seeds both averages. Smoothing here would
            fold the seed into itself and double-count the first interval. }
          SizeAvg := Demand[I];
          IntervalAvg := I - LastIdx;
        end
      else
        begin
          SizeAvg := SizeAvg + A * (Demand[I] - SizeAvg);
          IntervalAvg := IntervalAvg + A * ((I - LastIdx) - IntervalAvg);
        end;
      LastIdx := I;
    end;

  Forecast.Occurrences := Occurrences;
  Forecast.Periods := N;
  if Occurrences = 0 then
    begin
      { A window without demand legitimately forecasts zero; it is not an
        error, so the record stays Valid and the caller decides what to do. }
      Forecast.SizeAverage := 0;
      Forecast.IntervalAverage := 0;
      Forecast.Rate := 0;
      Forecast.RateSBA := 0;
      Forecast.Valid := True;
      Forecast.Message := 'no demand in the window';
      Result := True;
      Exit;
    end;
  if Occurrences = 1 then
    begin
      { One isolated sale carries no interval information. Spreading its size
        over the whole window is the only unbiased read available. }
      IntervalAvg := N;
    end;

  Forecast.SizeAverage := SizeAvg;
  Forecast.IntervalAverage := IntervalAvg;
  Forecast.Rate := IndSafeDiv(SizeAvg, IntervalAvg);
  { SBA correction: plain Croston is biased high by a factor of about
    (1 - alpha/2); the correction is one multiplication and removes it. }
  Forecast.RateSBA := Forecast.Rate * (1 - A / 2);
  Forecast.Valid := True;
  Forecast.Message := Format('occ=%d of %d rate=%.3f sba=%.3f',
    [Occurrences, N, Forecast.Rate, Forecast.RateSBA]);
  Result := True;
end;

function SeasonalIndex(const Demand: TIndFloatArray;
  const PeriodsPerYear: Integer): TIndFloatArray;
var
  I, Slot, N: Integer;
  SlotSum: TIndFloatArray;
  SlotCount: TIndIntArray;
  OverallMean: Double;
begin
  Result := nil;
  N := Length(Demand);
  if (N < PeriodsPerYear) or (PeriodsPerYear < 2) then
      Exit;
  SetLength(SlotSum, PeriodsPerYear);
  SetLength(SlotCount, PeriodsPerYear);
  for Slot := 0 to PeriodsPerYear - 1 do
    begin
      SlotSum[Slot] := 0;
      SlotCount[Slot] := 0;
    end;
  for I := 0 to N - 1 do
    begin
      Slot := I mod PeriodsPerYear;
      SlotSum[Slot] := SlotSum[Slot] + Demand[I];
      Inc(SlotCount[Slot]);
    end;
  OverallMean := IndMean(Demand);
  if OverallMean <= IndEps then
      Exit;
  SetLength(Result, PeriodsPerYear);
  for Slot := 0 to PeriodsPerYear - 1 do
    if SlotCount[Slot] > 0 then
        Result[Slot] := IndSafeDiv(SlotSum[Slot], SlotCount[Slot]) / OverallMean
    else
        Result[Slot] := 1;
end;

function SafetyStock(const AvgDemandPerDay, SigmaPerDay, LeadTimeDays,
  ServiceLevel: Double): Double;
var
  Z: Double;
begin
  Result := 0;
  if (SigmaPerDay <= 0) or (LeadTimeDays <= 0) then
      Exit;
  Z := InvNormalDistribution(IndClamp(ServiceLevel, 0.5, 0.9999));
  Result := Z * SigmaPerDay * Sqrt(LeadTimeDays);
end;

function ReorderPoint(const AvgDemandPerDay, SigmaPerDay, LeadTimeDays,
  ServiceLevel: Double): Double;
begin
  Result := Max(0, AvgDemandPerDay) * Max(0, LeadTimeDays) +
    SafetyStock(AvgDemandPerDay, SigmaPerDay, LeadTimeDays, ServiceLevel);
end;

function EconomicOrderQuantity(const AnnualDemand, OrderCost,
  HoldingCostPerUnit: Double): Double;
begin
  Result := 0;
  if (AnnualDemand <= 0) or (OrderCost <= 0) or (HoldingCostPerUnit <= 0) then
      Exit;
  Result := Sqrt(2 * AnnualDemand * OrderCost / HoldingCostPerUnit);
end;

function PriceElasticity(const Prices, Units: TIndFloatArray): Double;
var
  LogP, LogQ: TIndFloatArray;
  I, N: Integer;
begin
  Result := 0;
  N := Min(Length(Prices), Length(Units));
  if N < 3 then
      Exit;
  SetLength(LogP, N);
  SetLength(LogQ, N);
  for I := 0 to N - 1 do
    begin
      if (Prices[I] <= 0) or (Units[I] <= 0) then
          Exit;
      LogP[I] := Ln(Prices[I]);
      LogQ[I] := Ln(Units[I]);
    end;
  Result := IndOlsSlope(LogP, LogQ);
end;

function PriceElasticityR2(const Prices, Units: TIndFloatArray): Double;
var
  LogP, LogQ: TIndFloatArray;
  I, N: Integer;
begin
  Result := 0;
  N := Min(Length(Prices), Length(Units));
  if N < 3 then
      Exit;
  SetLength(LogP, N);
  SetLength(LogQ, N);
  for I := 0 to N - 1 do
    begin
      if (Prices[I] <= 0) or (Units[I] <= 0) then
          Exit;
      LogP[I] := Ln(Prices[I]);
      LogQ[I] := Ln(Units[I]);
    end;
  Result := IndOlsR2(LogP, LogQ);
end;

function ProfitOptimalPrice(const UnitCost, Elasticity: Double;
  out OptimalPrice: Double): Boolean;
begin
  OptimalPrice := 0;
  Result := False;
  { e/(1+e) is positive only for e < -1; between -1 and 0 revenue rises with
    price and margin is unbounded in the model, so there is no honest answer. }
  if (Elasticity >= -1) or (UnitCost <= 0) then
      Exit;
  OptimalPrice := UnitCost * Elasticity / (1 + Elasticity);
  Result := OptimalPrice > 0;
end;

function ClassifyRetailRole(const Penetration, PurchasesPerYear: Double): TIndRetailRole;
begin
  if (Penetration >= 0.3) and (PurchasesPerYear >= 6) then
      Result := rrDestination
  else if (Penetration >= 0.3) and (PurchasesPerYear < 6) then
      Result := rrSeasonal
  else if (Penetration < 0.3) and (PurchasesPerYear >= 6) then
      Result := rrRoutine
  else
      Result := rrConvenience;
end;

function ABCClassIndex(const AnnualValues: TIndFloatArray;
  const AShare: Double; const BShare: Double): TIndIntArray;
var
  Order: TIndIntArray;
  I, J, N, T: Integer;
  DescValues: TIndFloatArray;
  Total, Running, Share: Double;
begin
  Result := nil;
  N := Length(AnnualValues);
  if N = 0 then
      Exit;
  SetLength(Order, N);
  for I := 0 to N - 1 do
      Order[I] := I;
  { Descending sort by value, indices kept so the caller can map back. }
  for I := 1 to N - 1 do
    begin
      T := Order[I];
      J := I - 1;
      while (J >= 0) and (AnnualValues[Order[J]] < AnnualValues[T]) do
        begin
          Order[J + 1] := Order[J];
          Dec(J);
        end;
      Order[J + 1] := T;
    end;
  Total := IndSum(AnnualValues);
  SetLength(Result, N);
  for I := 0 to N - 1 do
      Result[I] := 2; { 2 = C by default }
  if Total <= IndEps then
      Exit;
  Running := 0;
  for I := 0 to N - 1 do
    begin
      Running := Running + AnnualValues[Order[I]];
      Share := Running / Total;
      if Share <= AShare + IndEps then
          Result[Order[I]] := 0
      else if Share <= BShare + IndEps then
          Result[Order[I]] := 1;
    end;
end;

function ABCClassify(const AnnualValues: TIndFloatArray;
  const AShare: Double; const BShare: Double;
  var Classes: TIndCharArray): Boolean;
var
  Idx: TIndIntArray;
  I: Integer;
begin
  Result := False;
  Idx := ABCClassIndex(AnnualValues, AShare, BShare);
  if Length(Idx) <> Length(AnnualValues) then
      Exit;
  SetLength(Classes, Length(AnnualValues));
  for I := 0 to High(Idx) do
    case Idx[I] of
      0: Classes[I] := 'A';
      1: Classes[I] := 'B';
    else
      Classes[I] := 'C';
    end;
  Result := True;
end;

function BasketLift(const Transactions: TIndIntArray;
  const TransactionOfs: TIndIntArray;
  const ItemA, ItemB: Integer): Double;
var
  T, J, NT, CountA, CountB, CountBoth: Integer;
  HasA, HasB: Boolean;
  SupportA, SupportB, SupportBoth: Double;
begin
  Result := 0;
  { TransactionOfs is a CSR-style offset array: transaction T owns the item
    slots [Ofs[T] .. Ofs[T+1]-1]. Each transaction is scanned once and both
    flags are resolved in the same pass. }
  NT := Length(TransactionOfs) - 1;
  if NT <= 0 then
      Exit;
  CountA := 0;
  CountB := 0;
  CountBoth := 0;
  for T := 0 to NT - 1 do
    begin
      HasA := False;
      HasB := False;
      for J := TransactionOfs[T] to TransactionOfs[T + 1] - 1 do
        if Transactions[J] = ItemA then
            HasA := True
        else if Transactions[J] = ItemB then
            HasB := True;
      if HasA then
          Inc(CountA);
      if HasB then
          Inc(CountB);
      if HasA and HasB then
          Inc(CountBoth);
    end;

  { Lift = P(A and B) / (P(A) * P(B)). The transaction count cancels except
    for the normalisation, so the formula reduces to counts. }
  SupportA := CountA / NT;
  SupportB := CountB / NT;
  if (SupportA <= IndEps) or (SupportB <= IndEps) then
      Exit;
  SupportBoth := CountBoth / NT;
  Result := SupportBoth / (SupportA * SupportB);
end;

end.
