unit Z.Industry.Changeover;

{
  Batch size and changeover economics.

  A line that changes over in four hours cannot afford small batches, so the
  plant runs big ones, and the inventory that follows is called "the price of
  flexibility".  That price is arithmetic:

    * every changeover costs the crew hours plus the scrap at start-up, and it
      also eats the only resource that cannot be bought - line hours;
    * when the hours run out the plant pays overtime, and overtime is the
      expensive way of buying capacity back;
    * holding cost scales with the batch, so the annual cost curve in the batch
      has a minimum - and that minimum sits wherever the setup is expensive
      enough to justify the pile.

  Shrinking the changeover (SMED) moves the whole curve: the optimum batch
  falls towards the square-root law, the overtime disappears, and the
  investment pays back in months rather than years.  That is the one place in
  manufacturing where "do the setup faster" is not a slogan but a number.

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

type
  TCoCost = record
    Batch: Double;
    SetupsPerYear: Double;
    SetupCost: Double;
    HoldingCost: Double;
    OvertimeHours: Double;
    OvertimeCost: Double;
    Utilization: Double;
    Total: Double;
    Feasible: Boolean;
    Message: string;
  end;

  TCoPoints = array of Double;

const
  CoDaysPerYear = 365.0;

{ --- unit economics ----------------------------------------------------- }

{ cost of one changeover: crew hours plus the scrap the first pieces make }
function CoSetupCost(const SetupHours, CrewRate, ScrapPerSetup: Double): Double;

{ cycle stock is half the batch, priced at the annual holding rate }
function CoHoldingCost(const Batch, UnitCost, HoldingRate: Double): Double;

{ --- the batch ---------------------------------------------------------- }

function CoEvaluate(const Demand, RatePerHour, LineHours, Batch: Double;
  const SetupHours, CrewRate, ScrapPerSetup, UnitCost, HoldingRate,
  OvertimeRate: Double): TCoCost;

{ hours available for running, after every changeover has taken its share }
function CoRunHoursLeft(const Demand, RatePerHour, LineHours, Batch,
  SetupHours: Double): Double;

{ the smallest batch that still fits in the line hours }
function CoMinFeasibleBatch(const Demand, RatePerHour, LineHours,
  SetupHours: Double): Double;

{ square-root law for the batch when capacity is not binding }
function CoEconomicBatch(const Demand, SetupHours, CrewRate, ScrapPerSetup,
  UnitCost, HoldingRate: Double): Double;

{ the batch that minimises the annual cost, capacity included }
function CoOptimalBatch(const Demand, RatePerHour, LineHours, SetupHours,
  CrewRate, ScrapPerSetup, UnitCost, HoldingRate, OvertimeRate: Double;
  const Step: Double): Double;

{ --- the SMED project --------------------------------------------------- }

{ months to earn back an investment out of an annual saving }
function CoPaybackMonths(const Investment, AnnualSaving: Double): Double;

implementation

function CoSetupCost(const SetupHours, CrewRate, ScrapPerSetup: Double): Double;
begin
  Result := SetupHours * CrewRate + ScrapPerSetup;
end;

function CoHoldingCost(const Batch, UnitCost, HoldingRate: Double): Double;
begin
  Result := Batch / 2 * UnitCost * HoldingRate;
end;

function CoRunHoursLeft(const Demand, RatePerHour, LineHours, Batch,
  SetupHours: Double): Double;
begin
  if Batch <= 0 then
    Exit(-1);
  Result := LineHours - Demand / RatePerHour - Demand / Batch * SetupHours;
end;

function CoMinFeasibleBatch(const Demand, RatePerHour, LineHours,
  SetupHours: Double): Double;
var
  Room: Double;
begin
  Room := LineHours - Demand / RatePerHour;
  if (Room <= 0) or (SetupHours <= 0) then
    Exit(0);
  Result := Demand * SetupHours / Room;
end;

function CoEconomicBatch(const Demand, SetupHours, CrewRate, ScrapPerSetup,
  UnitCost, HoldingRate: Double): Double;
var
  S, H: Double;
begin
  S := CoSetupCost(SetupHours, CrewRate, ScrapPerSetup);
  H := UnitCost * HoldingRate;
  if (Demand <= 0) or (H <= 0) then
    Exit(0);
  Result := Sqrt(2 * Demand * S / H);
end;

function CoEvaluate(const Demand, RatePerHour, LineHours, Batch: Double;
  const SetupHours, CrewRate, ScrapPerSetup, UnitCost, HoldingRate,
  OvertimeRate: Double): TCoCost;
var
  Hours, Room: Double;
begin
  Result.Batch := Batch;
  Result.Feasible := False;
  Result.Message := '';
  if (Batch <= 0) or (Demand <= 0) or (RatePerHour <= 0) then
  begin
    Result.Message := 'batch, demand and rate must be positive';
    Exit;
  end;

  Result.SetupsPerYear := Demand / Batch;
  Result.SetupCost := Result.SetupsPerYear
    * CoSetupCost(SetupHours, CrewRate, ScrapPerSetup);
  Result.HoldingCost := CoHoldingCost(Batch, UnitCost, HoldingRate);

  Hours := Demand / RatePerHour + Result.SetupsPerYear * SetupHours;
  if LineHours > 0 then
    Result.Utilization := Hours / LineHours
  else
    Result.Utilization := 0;

  Room := LineHours - Hours;
  if Room >= 0 then
  begin
    Result.OvertimeHours := 0;
    Result.OvertimeCost := 0;
    Result.Feasible := True;
  end
  else
  begin
    { the line cannot hold the plan, so the shortfall is bought at the
      overtime rate - the most expensive capacity in the building }
    Result.OvertimeHours := -Room;
    Result.OvertimeCost := -Room * OvertimeRate;
    Result.Feasible := True;
  end;

  Result.Total := Result.SetupCost + Result.HoldingCost + Result.OvertimeCost;
end;

function CoOptimalBatch(const Demand, RatePerHour, LineHours, SetupHours,
  CrewRate, ScrapPerSetup, UnitCost, HoldingRate, OvertimeRate: Double;
  const Step: Double): Double;
var
  Q, Best, BestTotal, Total, Floor, Inc: Double;
begin
  Floor := CoMinFeasibleBatch(Demand, RatePerHour, LineHours, SetupHours);
  Inc := Step;
  if Inc <= 0 then
    Inc := 1;
  Best := 0;
  BestTotal := 1E18;
  Q := Floor;
  if Q <= 0 then
    Q := Inc;
  while Q <= Demand * 2 do
  begin
    Total := CoEvaluate(Demand, RatePerHour, LineHours, Q, SetupHours,
      CrewRate, ScrapPerSetup, UnitCost, HoldingRate, OvertimeRate).Total;
    if Total < BestTotal then
    begin
      BestTotal := Total;
      Best := Q;
    end;
    Q := Q + Inc;
  end;
  Result := Best;
end;

function CoPaybackMonths(const Investment, AnnualSaving: Double): Double;
begin
  if AnnualSaving <= 0 then
    Exit(1E6);
  Result := Investment / (AnnualSaving / 12);
end;

end.
