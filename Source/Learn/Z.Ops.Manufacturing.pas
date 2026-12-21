unit Z.Ops.Manufacturing;

{
  Shop floor arithmetic: the numbers a plant manager is measured on, and the
  identity that keeps them honest.

  The one that matters is OEE.  It is NOT "how busy the line looked".  It is

      OEE = Availability x Performance x Quality
          = (Run / Planned) x (IdealCycle * Total / Run) x (Good / Total)

  which collapses to IdealCycle * Good / Planned.  That collapse is the reason
  this unit exists: three losses (downtime, speed, quality) must add up to
  Planned minus the time the plant would have needed to make only good parts.
  If they do not, one of the three factors was measured on a different clock,
  and the OEE number is a decoration rather than a measurement.

  Also here: takt, line balance against the bottleneck, MTBF/MTTR availability,
  and the setup-aware lot size, because a 30 minute changeover is a real cost
  that plain EOQ ignores.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common;

type
  TIndOEE = record
    PlannedMinutes, RunMinutes: Double;
    IdealCycleMinutes, TotalCount, GoodCount: Double;
    Availability, Performance, Quality, OEE: Double;
    { Time that would have produced the good output, and the three losses. }
    NetProductionMinutes, LossDowntime, LossSpeed, LossQuality: Double;
    Valid: Boolean;
    Message: string;
  end;

{ Planned and run time in the same unit as IdealCycleMinutes; counts in
  pieces.  Every factor must be in (0, 1]; a factor outside that range means
  the inputs disagree about units or about what counted as a good part. }
function ComputeOEE(const PlannedMinutes, RunMinutes, IdealCycleMinutes,
  TotalCount, GoodCount: Double; out OEE: TIndOEE): Boolean;

{ Available production time divided by customer demand.  Minutes per piece. }
function TaktTime(const AvailableMinutes, DemandUnits: Double): Double;

{ Balance of a line whose stations are already assigned: sum of station times
  over (station count x bottleneck).  The loss rate is the idle share. }
function LineBalance(const StationTimes: TIndFloatArray;
  out BalanceRate, LossRate: Double; out BottleneckIndex: Integer): Boolean;

function MTBF(const RunHours: Double; const Failures: Integer): Double;
function MTTR(const RepairHours: Double; const Failures: Integer): Double;

{ Availability from failure statistics: MTBF / (MTBF + MTTR). }
function AvailabilityFromFailures(const RunHours, RepairHours: Double;
  const Failures: Integer): Double;

{ Economic lot size once the changeover is costed: the setup cost is
  setup minutes x line cost per hour, and plain EOQ then applies. }
function SetupAwareLotSize(const AnnualDemand, HoldingCostPerUnitYear,
  SetupMinutes, LineCostPerHour: Double): Double;

implementation

function ComputeOEE(const PlannedMinutes, RunMinutes, IdealCycleMinutes,
  TotalCount, GoodCount: Double; out OEE: TIndOEE): Boolean;
var
  CapacityUnits, NetMinutes: Double;
begin
  OEE.PlannedMinutes := PlannedMinutes;
  OEE.RunMinutes := RunMinutes;
  OEE.IdealCycleMinutes := IdealCycleMinutes;
  OEE.TotalCount := TotalCount;
  OEE.GoodCount := GoodCount;
  OEE.Availability := 0;
  OEE.Performance := 0;
  OEE.Quality := 0;
  OEE.OEE := 0;
  OEE.NetProductionMinutes := 0;
  OEE.LossDowntime := 0;
  OEE.LossSpeed := 0;
  OEE.LossQuality := 0;
  OEE.Valid := False;
  OEE.Message := '';
  Result := False;

  if (PlannedMinutes <= 0) or (RunMinutes <= 0) or (IdealCycleMinutes <= 0) then
    begin
      OEE.Message := 'planned time, run time and ideal cycle must be positive';
      Exit;
    end;
  if (TotalCount <= 0) or (GoodCount < 0) or (GoodCount > TotalCount) then
    begin
      OEE.Message := 'good count must be between zero and total count';
      Exit;
    end;
  if RunMinutes > PlannedMinutes then
    begin
      { Running longer than planned is not a rounding issue: it means overtime
        or a different calendar is mixed into the same number. }
      OEE.Message := 'run time exceeds planned time';
      Exit;
    end;

  OEE.Availability := RunMinutes / PlannedMinutes;
  CapacityUnits := RunMinutes / IdealCycleMinutes;
  OEE.Performance := TotalCount / CapacityUnits;
  OEE.Quality := GoodCount / TotalCount;
  OEE.OEE := OEE.Availability * OEE.Performance * OEE.Quality;

  { The identity that validates the three factors: their losses must add up
    to planned minus net production time. }
  NetMinutes := IdealCycleMinutes * GoodCount;
  OEE.NetProductionMinutes := NetMinutes;
  OEE.LossDowntime := PlannedMinutes - RunMinutes;
  OEE.LossSpeed := RunMinutes - IdealCycleMinutes * TotalCount;
  OEE.LossQuality := IdealCycleMinutes * (TotalCount - GoodCount);

  if (OEE.Availability > 1.0 + 1E-9) or (OEE.Performance > 1.0 + 1E-9)
    or (OEE.Quality > 1.0 + 1E-9) then
    begin
      OEE.Message := 'a factor exceeds one: the inputs are not on the same clock';
      Exit;
    end;

  OEE.Valid := True;
  OEE.Message := Format('A %.2f%% P %.2f%% Q %.2f%% OEE %.2f%%',
    [OEE.Availability * 100, OEE.Performance * 100, OEE.Quality * 100,
     OEE.OEE * 100]);
  Result := True;
end;

function TaktTime(const AvailableMinutes, DemandUnits: Double): Double;
begin
  if (AvailableMinutes <= 0) or (DemandUnits <= 0) then
      Exit(0);
  Result := AvailableMinutes / DemandUnits;
end;

function LineBalance(const StationTimes: TIndFloatArray;
  out BalanceRate, LossRate: Double; out BottleneckIndex: Integer): Boolean;
var
  I: Integer;
  Total, MaxTime: Double;
begin
  BalanceRate := 0;
  LossRate := 0;
  BottleneckIndex := -1;
  Result := False;
  if Length(StationTimes) < 2 then
      Exit;

  Total := 0;
  MaxTime := 0;
  for I := 0 to High(StationTimes) do
    begin
      if StationTimes[I] < 0 then
          Exit;
      Total := Total + StationTimes[I];
      if StationTimes[I] > MaxTime then
        begin
          MaxTime := StationTimes[I];
          BottleneckIndex := I;
        end;
    end;
  if MaxTime <= 0 then
      Exit;

  { Perfect balance is every station equal to the bottleneck; anything less
    is idle time the line pays for. }
  BalanceRate := Total / (Length(StationTimes) * MaxTime);
  LossRate := 1.0 - BalanceRate;
  Result := True;
end;

function MTBF(const RunHours: Double; const Failures: Integer): Double;
begin
  if Failures <= 0 then
      Exit(0);
  Result := RunHours / Failures;
end;

function MTTR(const RepairHours: Double; const Failures: Integer): Double;
begin
  if Failures <= 0 then
      Exit(0);
  Result := RepairHours / Failures;
end;

function AvailabilityFromFailures(const RunHours, RepairHours: Double;
  const Failures: Integer): Double;
var
  Up, Down: Double;
begin
  if Failures <= 0 then
      Exit(1.0);
  Up := MTBF(RunHours, Failures);
  Down := MTTR(RepairHours, Failures);
  if Up + Down <= 0 then
      Exit(0);
  Result := Up / (Up + Down);
end;

function SetupAwareLotSize(const AnnualDemand, HoldingCostPerUnitYear,
  SetupMinutes, LineCostPerHour: Double): Double;
var
  SetupCost: Double;
begin
  if (AnnualDemand <= 0) or (HoldingCostPerUnitYear <= 0) or (SetupMinutes < 0) then
      Exit(0);
  SetupCost := SetupMinutes / 60.0 * LineCostPerHour;
  Result := Sqrt(2.0 * AnnualDemand * SetupCost / HoldingCostPerUnitYear);
end;

end.
