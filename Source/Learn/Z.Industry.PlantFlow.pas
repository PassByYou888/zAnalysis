unit Z.Industry.PlantFlow;

{
  One line, three books, one cash story.

  Z.Industry.Changeover answers "how big should the batch be" and prices it in
  an annual cost.  That answer is only half a decision, because the annual cost
  is not the same thing as the money the plant has to put down first:

    * a bigger batch lowers the changeover bill and raises the cycle stock;
    * the stock is cash, parked in a warehouse, and nobody signs a cheque for
      holding cost - they sign it for inventory;
    * a SMED project is a cheque as well, so it competes with the stock for the
      same wallet, and the cheaper route through the year can be the one that
      needs more money at the start.

  So this unit adds the cash columns to the changeover answer: cycle stock,
  inventory value, the cash the new plan locks up, the month it pays that back,
  and the month where the slow-start / fast-saving route overtakes the
  fast-start / slow-saving one.

  It also carries the working-capital arithmetic that decides whether inventory
  is even the right place to look for cash (turns, days of inventory, the cash
  conversion cycle, the gap that cycle must be financed).

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Changeover;

type
  TPfPlan = record
    Batch: Double;
    { the annual cost Z.Industry.Changeover already knows how to price }
    AnnualCost: Double;
    InventoryUnits: Double;
    InventoryCash: Double;
    { how much more cash the warehouse holds than the current plan does }
    InventoryCashDelta: Double;
    { the cheque written before the first month of savings: project + stock }
    StartupCash: Double;
    MonthlySaving: Double;
    { months until the cumulative cash is back to zero, PfInfinite if never }
    BreakEvenMonths: Double;
    Utilization: Double;
    { line hours still free after running and changing over }
    HeadroomHours: Double;
    Feasible: Boolean;
    Message: string;
  end;

const
  PfDaysPerYear = 365.0;

{ an "never" that still survives one multiplication, unlike Infinity }
  PfInfinite = 1.0E9;

{ --- stock and the cash it holds --------------------------------------- }

{ cycle stock: the batch divided by two, the standard sawtooth average }
function PfCycleStock(const Batch: Double): Double;

{ what that stock is worth in cash: units x the cash cost of one unit }
function PfInventoryCash(const Units, UnitCash: Double): Double;

{ the extra cheque the warehouse needs when the stock goes from A to B;
  negative when the new plan releases cash instead of locking it up }
function PfStartupCash(const Investment, CurrentInventoryCash,
  NewInventoryCash: Double): Double;

{ --- the payback of a plan --------------------------------------------- }

{ what the new plan saves per month against the current one }
function PfMonthlySaving(const CurrentAnnualCost,
  NewAnnualCost: Double): Double;

{ months until the startup cheque is earned back; a zero or negative cheque
  is paid back at once, a plan that saves nothing never is }
function PfBreakEvenMonths(const StartupCash,
  MonthlySaving: Double): Double;

{ cumulative cash after a given month, counted from the startup cheque }
function PfCumulativeCash(const StartupCash, MonthlySaving,
  Month: Double): Double;

{ the month where plan B overtakes plan A on cumulative cash; PfInfinite when
  B never saves faster than A, and 0 when B starts no later and saves no less }
function PfCrossoverMonths(const StartupCashA, SavingA, StartupCashB,
  SavingB: Double): Double;

{ --- working capital ---------------------------------------------------- }

{ how many times a year the stock turns, priced at cash cost }
function PfStockTurns(const AnnualCogs, InventoryCash: Double): Double;

{ days of inventory implied by the turns }
function PfDaysInventory(const Turns: Double): Double;

{ cash conversion cycle: inventory days + receivable days - payable days }
function PfCashCycle(const DaysInventory, DaysReceivable,
  DaysPayable: Double): Double;

{ the cash the cycle has to be financed with, at the daily cost of goods }
function PfCashGap(const AnnualCogs, CycleDays: Double): Double;

{ --- the plan ----------------------------------------------------------- }

{ line hours left once the year's running and changing over are paid for }
function PfHeadroomHours(const Demand, RatePerHour, LineHours, Batch,
  SetupHours: Double): Double;

{ the whole plan: changeover cost plus the cash columns it implies }
function PfPlan(const Demand, RatePerHour, LineHours, Batch, SetupHours,
  CrewRate, ScrapPerSetup, UnitCash, HoldingRate, OvertimeRate: Double;
  const CurrentBatch, CurrentAnnualCost, Investment: Double): TPfPlan;

implementation

function PfCycleStock(const Batch: Double): Double;
begin
  if Batch <= 0 then
    Exit(0);
  Result := Batch / 2;
end;

function PfInventoryCash(const Units, UnitCash: Double): Double;
begin
  if Units <= 0 then
    Exit(0);
  Result := Units * UnitCash;
end;

function PfStartupCash(const Investment, CurrentInventoryCash,
  NewInventoryCash: Double): Double;
begin
  { the project cheque plus the change in what the warehouse holds }
  Result := Investment + (NewInventoryCash - CurrentInventoryCash);
end;

function PfMonthlySaving(const CurrentAnnualCost,
  NewAnnualCost: Double): Double;
begin
  Result := (CurrentAnnualCost - NewAnnualCost) / 12;
end;

function PfBreakEvenMonths(const StartupCash,
  MonthlySaving: Double): Double;
begin
  if StartupCash <= 0 then
    Exit(0);
  if MonthlySaving <= 1E-9 then
    Exit(PfInfinite);
  Result := StartupCash / MonthlySaving;
end;

function PfCumulativeCash(const StartupCash, MonthlySaving,
  Month: Double): Double;
begin
  { month is counted from the cheque, so month one is the first month of saving }
  Result := MonthlySaving * Month - StartupCash;
end;

function PfCrossoverMonths(const StartupCashA, SavingA, StartupCashB,
  SavingB: Double): Double;
var
  GapStart, GapRate: Double;
begin
  GapStart := StartupCashB - StartupCashA;
  GapRate := SavingB - SavingA;
  if GapStart <= 0 then
    Exit(0);
  if GapRate <= 1E-9 then
    Exit(PfInfinite);
  Result := GapStart / GapRate;
end;

function PfStockTurns(const AnnualCogs, InventoryCash: Double): Double;
begin
  if InventoryCash <= 1E-9 then
    Exit(PfInfinite);
  Result := AnnualCogs / InventoryCash;
end;

function PfDaysInventory(const Turns: Double): Double;
begin
  if Turns <= 1E-9 then
    Exit(PfInfinite);
  Result := PfDaysPerYear / Turns;
end;

function PfCashCycle(const DaysInventory, DaysReceivable,
  DaysPayable: Double): Double;
begin
  { positive means the plant pays before it is paid }
  Result := DaysInventory + DaysReceivable - DaysPayable;
end;

function PfCashGap(const AnnualCogs, CycleDays: Double): Double;
begin
  Result := AnnualCogs / PfDaysPerYear * CycleDays;
end;

function PfHeadroomHours(const Demand, RatePerHour, LineHours, Batch,
  SetupHours: Double): Double;
begin
  if (RatePerHour <= 0) or (Batch <= 0) then
    Exit(0);
  Result := LineHours - Demand / RatePerHour - Demand / Batch * SetupHours;
end;

function PfPlan(const Demand, RatePerHour, LineHours, Batch, SetupHours,
  CrewRate, ScrapPerSetup, UnitCash, HoldingRate, OvertimeRate: Double;
  const CurrentBatch, CurrentAnnualCost, Investment: Double): TPfPlan;
var
  Cost: TCoCost;
begin
  Result := Default(TPfPlan);
  Result.Batch := Batch;

  Cost := CoEvaluate(Demand, RatePerHour, LineHours, Batch, SetupHours,
    CrewRate, ScrapPerSetup, UnitCash, HoldingRate, OvertimeRate);
  Result.AnnualCost := Cost.Total;
  Result.Feasible := Cost.Feasible;
  Result.Message := Cost.Message;
  Result.Utilization := Cost.Utilization;

  Result.InventoryUnits := PfCycleStock(Batch);
  Result.InventoryCash := PfInventoryCash(Result.InventoryUnits, UnitCash);

  Result.InventoryCashDelta := Result.InventoryCash
    - PfInventoryCash(PfCycleStock(CurrentBatch), UnitCash);

  Result.StartupCash := PfStartupCash(Investment,
    PfInventoryCash(PfCycleStock(CurrentBatch), UnitCash),
    Result.InventoryCash);
  { the plan's saving is measured against the caller's current bill, not
    against a recomputation of it: the two can differ by rounding }
  Result.MonthlySaving := PfMonthlySaving(CurrentAnnualCost,
    Result.AnnualCost);
  Result.BreakEvenMonths := PfBreakEvenMonths(Result.StartupCash,
    Result.MonthlySaving);
  Result.HeadroomHours := PfHeadroomHours(Demand, RatePerHour, LineHours,
    Batch, SetupHours);
end;

end.
