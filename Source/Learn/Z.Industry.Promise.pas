unit Z.Industry.Promise;

{
  What a delivery promise costs.

  Sales says "the competition ships in 48 hours", operations says "we need
  seven days".  Both are right, because the promise is not a slogan: every day
  taken off it moves three numbers at once.

    * the stock has to cover fewer days but a bigger daily volume, so the on
      hand quantity barely changes - the promise is not really an inventory
      problem;
    * the replenishment lead time does not shrink with the promise, so what
      was a comfortable truck becomes an expedite, and the freight rate per
      unit climbs in proportion to how many days were promised;
    * the demand itself grows with a shorter promise, and so does everything
      that scales with demand, including the shortfall that the service level
      leaves behind.

  So the promise has an optimum, and it is not at either end of the range.
  This unit builds that year: demand at the promise, stock, cash, carry,
  shortfall, freight, and the net that decides the question.

  Reuses Z.Industry.Inventory for the normal quantile and the safety stock.

  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Inventory;

type
  TPrSettings = record
    { annual demand the plant has at BaseDays, and the promise the market calls
      normal - the two anchors of the elasticity }
    BaseDemand: Double;
    BaseDays: Double;
    { demand elasticity in the promise: Demand = Base * (BaseDays/Days)^e }
    Elasticity: Double;
    SigmaDaily: Double;
    ServiceLevel: Double;
    LeadDays: Double;
    { cash one unit ties up, and what that cash costs per year }
    UnitCash: Double;
    CarryRate: Double;
    GrossMargin: Double;
    { what one unit of unmet demand costs: penalty, goodwill, lost repeat }
    LostMargin: Double;
    { freight per unit at BaseDays, and how it grows as the promise shortens }
    BaseFreight: Double;
    FreightExp: Double;
  end;

  TPrYear = record
    Days: Double;
    Demand: Double;
    AvgDaily: Double;
    Z: Double;
    SafetyStock: Double;
    { on hand to serve the promise window plus the buffer over it }
    WorkingStock: Double;
    { in transit against the lead time, already paid for }
    Pipeline: Double;
    TotalStock: Double;
    InventoryCash: Double;
    CarryCost: Double;
    GrossMargin: Double;
    ShortfallCost: Double;
    FreightRate: Double;
    FreightCost: Double;
    Net: Double;
    Feasible: Boolean;
    Message: string;
  end;

const
  PrMinDays = 1.0;
  PrMaxDays = 30.0;

{ the settings the demo uses: 300000 a year at a seven day promise }
function PrDefaultSettings: TPrSettings;

{ --- one term at a time ------------------------------------------------ }

{ demand the market gives the plant at a given promise }
function PrDemandAtPromise(const BaseDemand, BaseDays, Days,
  Elasticity: Double): Double;

{ on hand stock: the promise window paid for in advance, plus the buffer }
function PrWorkingStock(const AvgDaily, Days, SafetyStock: Double): Double;

{ stock already on the water against the replenishment lead time }
function PrPipelineStock(const AvgDaily, LeadDays: Double): Double;

{ freight per unit at a promise, from the rate the normal promise pays }
function PrFreightRate(const BaseFreight, BaseDays, Days,
  FreightExp: Double): Double;

{ what the service level leaves unmet, priced at the lost margin }
function PrShortfallCost(const Demand, ServiceLevel,
  LostMargin: Double): Double;

{ --- the year ----------------------------------------------------------- }

function PrEvaluate(const Settings: TPrSettings;
  const Days: Double): TPrYear;

{ the promise that maximises the net, scanned between the bounds }
function PrBestPromise(const Settings: TPrSettings;
  const Step: Double): TPrYear;

implementation

function PrDefaultSettings: TPrSettings;
begin
  Result := Default(TPrSettings);
  Result.BaseDemand := 300000;
  Result.BaseDays := 7;
  Result.Elasticity := 0.35;
  Result.SigmaDaily := 340;
  Result.ServiceLevel := 0.95;
  Result.LeadDays := 5;
  Result.UnitCash := 85;
  Result.CarryRate := 0.10;
  Result.GrossMargin := 35;
  Result.LostMargin := 30;
  Result.BaseFreight := 6;
  Result.FreightExp := 1;
end;

function PrDemandAtPromise(const BaseDemand, BaseDays, Days,
  Elasticity: Double): Double;
begin
  if Days <= 0 then
    Exit(0);
  Result := BaseDemand * Power(BaseDays / Days, Elasticity);
end;

function PrWorkingStock(const AvgDaily, Days, SafetyStock: Double): Double;
begin
  Result := AvgDaily * Days + SafetyStock;
end;

function PrPipelineStock(const AvgDaily, LeadDays: Double): Double;
begin
  Result := AvgDaily * LeadDays;
end;

function PrFreightRate(const BaseFreight, BaseDays, Days,
  FreightExp: Double): Double;
begin
  if Days <= 0 then
    Exit(BaseFreight);
  { a seven day promise rides the normal truck; a three day promise flies }
  Result := BaseFreight * Power(BaseDays / Days, FreightExp);
end;

function PrShortfallCost(const Demand, ServiceLevel,
  LostMargin: Double): Double;
begin
  { the service level is a probability per cycle; at the annual scale the same
    figure reads as a share of demand that has to be made good }
  Result := Demand * Max(0, 1 - ServiceLevel) * LostMargin;
end;

function PrEvaluate(const Settings: TPrSettings;
  const Days: Double): TPrYear;
var
  Safety: Double;
begin
  Result := Default(TPrYear);
  Result.Days := Days;

  if (Days <= 0) or (Settings.BaseDemand <= 0) or (Settings.BaseDays <= 0) then
    begin
      Result.Feasible := False;
      Result.Message := 'promise days and base demand must be positive';
      Exit;
    end;

  Result.Feasible := True;
  Result.Demand := PrDemandAtPromise(Settings.BaseDemand, Settings.BaseDays,
    Days, Settings.Elasticity);
  Result.AvgDaily := Result.Demand / 365;

  Result.Z := InvCycleServiceZ(Settings.ServiceLevel);
  Safety := InvSafetyStock(Settings.SigmaDaily, Days, Result.Z);
  Result.SafetyStock := Safety;

  Result.WorkingStock := PrWorkingStock(Result.AvgDaily, Days, Safety);
  Result.Pipeline := PrPipelineStock(Result.AvgDaily, Settings.LeadDays);
  Result.TotalStock := Result.WorkingStock + Result.Pipeline;

  Result.InventoryCash := Result.TotalStock * Settings.UnitCash;
  Result.CarryCost := Result.InventoryCash * Settings.CarryRate;

  Result.GrossMargin := Result.Demand * Settings.GrossMargin;
  Result.ShortfallCost := PrShortfallCost(Result.Demand,
    Settings.ServiceLevel, Settings.LostMargin);

  Result.FreightRate := PrFreightRate(Settings.BaseFreight,
    Settings.BaseDays, Days, Settings.FreightExp);
  Result.FreightCost := Result.Demand * Result.FreightRate;

  { the four lines of the year: what the promise earns, and the three things
    it costs - the cash of stock, the units made good, the freight that buys
    the calendar }
  Result.Net := Result.GrossMargin - Result.CarryCost
    - Result.ShortfallCost - Result.FreightCost;
end;

function PrBestPromise(const Settings: TPrSettings;
  const Step: Double): TPrYear;
var
  Days: Double;
  Candidate, Best: TPrYear;
begin
  Best := PrEvaluate(Settings, Settings.BaseDays);
  Days := PrMinDays;
  while Days <= PrMaxDays do
    begin
      Candidate := PrEvaluate(Settings, Days);
      if Candidate.Net > Best.Net then
        Best := Candidate;
      Days := Days + Step;
    end;
  Result := Best;
end;

end.
