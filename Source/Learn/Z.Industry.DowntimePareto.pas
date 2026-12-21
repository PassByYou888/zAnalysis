{ 342 - a month of downtime split by cause, and why the repair budget should
  follow the bars instead of the headcount.

  Six causes, 61.8 hours, 30 failures. The average repair is 2.06 hours, which
  sounds fine until you notice one hydraulic leak ran 6.5 hours. Three causes
  carry 71.7% of the hours; the other three share the rest.
}

unit Z.Industry.DowntimePareto;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  DpCauseCount = 6;
  DpMonthHours = 720.0;          { 30 days, three shifts }
  DpStopCostPerHour = 3200.0;    { margin lost per hour of stoppage }
  DpParetoLinePct = 80.0;
  DpHydraulicFixYuan = 12000.0;
  DpElectricFixYuan = 28000.0;
  DpFixEffectPct = 60.0;         { each fix removes 60% of that cause }

type
  TDpCause = record
    Name: string;
    Failures: Integer;
    Hours: Double;
    MeanRepair: Double;
    SharePct: Double;
    CumPct: Double;
    CostYuan: Double;
  end;

  TDpResult = record
    Sorted: array[0..DpCauseCount - 1] of TDpCause;
    TotalHours: Double;
    TotalFailures: Integer;
    TotalCostYuan: Double;
    MttrHours: Double;
    MtbfHours: Double;
    AvailabilityPct: Double;
    CausesFor80: Integer;
    TopThreeCumPct: Double;
    TopOneFixSaveYuan: Double;
    TopOnePaybackMonth: Double;
    TopTwoFixSaveYuan: Double;
    TopTwoPaybackMonth: Double;
    LongestRepairHours: Double;
    Valid: Boolean;
    Message: string;
  end;

function DpAnalyze: TDpResult;
function DpCauseName(I: Integer): string;

implementation

const
  { order in the source data, not in the report: the report re-sorts by hours }
  DpNames: array[0..DpCauseCount - 1] of string =
    ('液压泄漏', '电气故障', '换模调机', '气路故障', '传动件', '其他');
  DpFail: array[0..DpCauseCount - 1] of Integer = (9, 7, 6, 4, 2, 2);
  DpDurs: array[0..DpCauseCount - 1] of Double = (18.5, 14.2, 11.6, 8.3, 5.4, 3.8);
  DpLongest: array[0..DpCauseCount - 1] of Double = (6.5, 4.8, 3.2, 2.6, 1.9, 1.4);

function DpCauseName(I: Integer): string;
begin
  if (I < 0) or (I > DpCauseCount - 1) then
    Result := ''
  else
    Result := DpNames[I];
end;

function DpAnalyze: TDpResult;
var
  I, J, K: Integer;
  Cum: Double;
  Tmp: TDpCause;
begin
  Result.Valid := True;
  Result.Message := 'ok';
  Result.TotalHours := 0;
  Result.TotalFailures := 0;
  Result.LongestRepairHours := 0;

  for I := 0 to DpCauseCount - 1 do
    begin
      Result.Sorted[I].Name := DpNames[I];
      Result.Sorted[I].Failures := DpFail[I];
      Result.Sorted[I].Hours := DpDurs[I];
      if DpFail[I] > 0 then
        Result.Sorted[I].MeanRepair := DpDurs[I] / DpFail[I]
      else
        Result.Sorted[I].MeanRepair := 0;
      Result.TotalHours := Result.TotalHours + DpDurs[I];
      Result.TotalFailures := Result.TotalFailures + DpFail[I];
      if DpLongest[I] > Result.LongestRepairHours then
        Result.LongestRepairHours := DpLongest[I];
    end;

  { descending by hours: the Pareto order }
  for I := 0 to DpCauseCount - 1 do
    for J := 0 to DpCauseCount - 2 do
      if Result.Sorted[J].Hours < Result.Sorted[J + 1].Hours then
        begin
          Tmp := Result.Sorted[J];
          Result.Sorted[J] := Result.Sorted[J + 1];
          Result.Sorted[J + 1] := Tmp;
        end;

  Cum := 0;
  for I := 0 to DpCauseCount - 1 do
    begin
      Result.Sorted[I].SharePct := Result.Sorted[I].Hours / Result.TotalHours * 100.0;
      Result.Sorted[I].CostYuan := Result.Sorted[I].Hours * DpStopCostPerHour;
      Cum := Cum + Result.Sorted[I].SharePct;
      Result.Sorted[I].CumPct := Cum;
    end;

  Result.TotalCostYuan := Result.TotalHours * DpStopCostPerHour;
  Result.MttrHours := Result.TotalHours / Result.TotalFailures;
  Result.MtbfHours := DpMonthHours / Result.TotalFailures;
  Result.AvailabilityPct := (DpMonthHours - Result.TotalHours) / DpMonthHours * 100.0;

  Result.CausesFor80 := DpCauseCount;
  for I := 0 to DpCauseCount - 1 do
    if Result.Sorted[I].CumPct >= DpParetoLinePct then
      begin
        Result.CausesFor80 := I + 1;
        Break;
      end;

  K := Result.CausesFor80;
  if K > 3 then
    Result.TopThreeCumPct := Result.Sorted[2].CumPct
  else
    Result.TopThreeCumPct := Result.Sorted[K - 1].CumPct;

  Result.TopOneFixSaveYuan := Result.Sorted[0].Hours * DpFixEffectPct / 100.0 * DpStopCostPerHour;
  if Result.TopOneFixSaveYuan > 0 then
    Result.TopOnePaybackMonth := DpHydraulicFixYuan / Result.TopOneFixSaveYuan
  else
    Result.TopOnePaybackMonth := 0;

  Result.TopTwoFixSaveYuan := (Result.Sorted[0].Hours + Result.Sorted[1].Hours)
    * DpFixEffectPct / 100.0 * DpStopCostPerHour;
  if Result.TopTwoFixSaveYuan > 0 then
    Result.TopTwoPaybackMonth := (DpHydraulicFixYuan + DpElectricFixYuan)
      / Result.TopTwoFixSaveYuan
  else
    Result.TopTwoPaybackMonth := 0;

  for I := 0 to DpCauseCount - 1 do
end;

end.

