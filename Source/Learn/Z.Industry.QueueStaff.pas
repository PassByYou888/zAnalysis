{ 341 - call centre staffing: one afternoon hour decides the whole roster.

  Eight hours of arrivals, four minutes of talk time, one 80/20 service level.
  Staffing to the daily average leaves the noon peak with an offered load
  larger than the desks, so the queue does not get long - it never clears.
  Staffing to the peak clears every hour and wastes the quiet ones.
}

unit Z.Industry.QueueStaff;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  QsHourCount = 8;
  QsHourStart = 9;              { first hour on the roster, 9:00 }
  QsAhtSec = 240.0;             { average handle time }
  QsTargetSec = 20.0;           { service level target, seconds }
  QsSlTargetPct = 80.0;
  QsAgentCostHour = 22.0;       { yuan per agent per hour }
  QsAbandonYuan = 15.0;         { goodwill lost per abandoned call }
  QsMinAgents = 1;

type
  TQsHour = record
    Hour: Integer;
    Arrivals: Integer;
    Offered: Double;            { Erlangs }
    Pw: Double;                 { probability of waiting }
    WaitSec: Double;
    SlPct: Double;
    OccPct: Double;
    AgentsNeeded: Integer;
    Overloaded: Boolean;
  end;

  TQsPlan = record
    Name: string;
    Agents: array[0..QsHourCount - 1] of Integer;
    CostYuan: Double;
    PassHours: Integer;
    OverloadHours: Integer;
    Abandoned: Double;
    AbandonYuan: Double;
    SlWorst: Double;
    SlBest: Double;
    Valid: Boolean;
    Message: string;
  end;

  TQsResult = record
    Hours: array[0..QsHourCount - 1] of TQsHour;
    PeakIdx: Integer;
    PeakArrivals: Integer;
    PeakOffered: Double;
    MeanArrivals: Double;
    MeanOffered: Double;
    PassHoursIfFlat5: Integer;
    DailyPlan: TQsPlan;
    FlatPeak: TQsPlan;
    Matched: TQsPlan;
    SaveYuan: Double;
    SavePct: Double;
    Valid: Boolean;
    Message: string;
  end;

function QsArrival(HourIdx: Integer): Integer;
function QsHourLabel(HourIdx: Integer): string;
function QsErlangB(Agents: Integer; const Offered: Double): Double;
function QsProbWait(Agents: Integer; const Offered: Double): Double;
function QsServiceLevel(Agents: Integer; const Offered: Double): Double;
function QsWaitSec(Agents: Integer; const Offered: Double): Double;
function QsAgentsNeeded(const Offered: Double): Integer;
function QsAnalyze: TQsResult;
function QsPlanWith(const Name: string; const Agents: array of Integer): TQsPlan;

implementation

const
  QsArrivals: array[0..QsHourCount - 1] of Integer =
    (30, 34, 45, 60, 90, 72, 40, 32);

function QsArrival(HourIdx: Integer): Integer;
begin
  if (HourIdx < 0) or (HourIdx > QsHourCount - 1) then
    Result := 0
  else
    Result := QsArrivals[HourIdx];
end;

function QsHourLabel(HourIdx: Integer): string;
begin
  if (HourIdx < 0) or (HourIdx > QsHourCount - 1) then
    Result := ''
  else
    Result := IntToStr(QsHourStart + HourIdx) + ':00';
end;

{ Erlang B recursion: blocking probability for a loss system. The Erlang C
  formula is then Pw = B / (1 - (A/C)(1 - B)). }
function QsErlangB(Agents: Integer; const Offered: Double): Double;
var
  K: Integer;
  B: Double;
begin
  if Agents < 1 then
    begin
      Result := 1;
      Exit;
    end;
  B := 1.0;
  for K := 1 to Agents do
    B := Offered * B / (K + Offered * B);
  Result := B;
end;

function QsProbWait(Agents: Integer; const Offered: Double): Double;
var
  B: Double;
begin
  if (Agents < 1) or (Offered >= Agents) then
    begin
      Result := 1.0;   { offered load exceeds the desks: never clears }
      Exit;
    end;
  B := QsErlangB(Agents, Offered);
  Result := B / (1.0 - (Offered / Agents) * (1.0 - B));
  if Result > 1.0 then
    Result := 1.0;
  if Result < 0.0 then
    Result := 0.0;
end;

function QsServiceLevel(Agents: Integer; const Offered: Double): Double;
var
  Pw: Double;
begin
  if (Agents < 1) or (Offered >= Agents) then
    begin
      Result := 0.0;
      Exit;
    end;
  Pw := QsProbWait(Agents, Offered);
  Result := 1.0 - Pw * Exp(-(Agents - Offered) * QsTargetSec / QsAhtSec);
  if Result < 0.0 then
    Result := 0.0;
end;

function QsWaitSec(Agents: Integer; const Offered: Double): Double;
begin
  if (Agents < 1) or (Offered >= Agents) then
    begin
      Result := -1.0;   { unbounded }
      Exit;
    end;
  Result := QsProbWait(Agents, Offered) * QsAhtSec / (Agents - Offered);
end;

function QsAgentsNeeded(const Offered: Double): Integer;
var
  C: Integer;
begin
  Result := QsMinAgents;
  for C := QsMinAgents to 40 do
    if QsServiceLevel(C, Offered) * 100.0 >= QsSlTargetPct then
      begin
        Result := C;
        Exit;
      end;
  Result := 40;
end;

function QsPlanWith(const Name: string; const Agents: array of Integer): TQsPlan;
var
  I, C: Integer;
  A, Sl: Double;
begin
  Result.Name := Name;
  Result.CostYuan := 0;
  Result.PassHours := 0;
  Result.OverloadHours := 0;
  Result.Abandoned := 0;
  Result.AbandonYuan := 0;
  Result.SlWorst := 100;
  Result.SlBest := 0;
  Result.Valid := True;
  Result.Message := 'ok';

  for I := 0 to QsHourCount - 1 do
    begin
      if I > High(Agents) then
        C := 1
      else
        C := Agents[I];
      A := QsArrival(I) * QsAhtSec / 3600.0;
      Sl := QsServiceLevel(C, A) * 100.0;
      Result.CostYuan := Result.CostYuan + C * QsAgentCostHour;

      if A >= C then
        Inc(Result.OverloadHours)
      else if Sl < QsSlTargetPct then
        Result.Abandoned := Result.Abandoned +
          QsArrival(I) * (1.0 - Sl / 100.0);

      if Sl < Result.SlWorst then
        Result.SlWorst := Sl;
      if Sl > Result.SlBest then
        Result.SlBest := Sl;
      if (Sl >= QsSlTargetPct) and (A < C) then
        Inc(Result.PassHours);
    end;

  Result.AbandonYuan := Result.Abandoned * QsAbandonYuan;
end;

function QsAnalyze: TQsResult;
var
  I, C: Integer;
  A, Sum: Double;
  Agents: array[0..QsHourCount - 1] of Integer;
  Flat: array[0..QsHourCount - 1] of Integer;
  PeakAgents: Integer;
begin
  Result.Valid := True;
  Result.Message := 'ok';
  Result.PeakIdx := 0;
  Result.PeakArrivals := 0;
  Sum := 0;
  PeakAgents := 1;

  for I := 0 to QsHourCount - 1 do
    begin
      Result.Hours[I].Hour := QsHourStart + I;
      Result.Hours[I].Arrivals := QsArrival(I);
      A := QsArrival(I) * QsAhtSec / 3600.0;
      Result.Hours[I].Offered := A;
      Result.Hours[I].AgentsNeeded := QsAgentsNeeded(A);
      Sum := Sum + QsArrival(I);
      if QsArrival(I) > Result.PeakArrivals then
        begin
          Result.PeakArrivals := QsArrival(I);
          Result.PeakIdx := I;
        end;
    end;

  Result.MeanArrivals := Sum / QsHourCount;
  Result.MeanOffered := Result.MeanArrivals * QsAhtSec / 3600.0;
  Result.PeakOffered := Result.PeakArrivals * QsAhtSec / 3600.0;

  { fill in the per-hour numbers with a five-agent roster, so the table can
    show what that flat plan does hour by hour }
  for I := 0 to QsHourCount - 1 do
    begin
      A := Result.Hours[I].Offered;
      Result.Hours[I].Pw := QsProbWait(5, A);
      Result.Hours[I].WaitSec := QsWaitSec(5, A);
      Result.Hours[I].SlPct := QsServiceLevel(5, A) * 100.0;
      Result.Hours[I].OccPct := A / 5.0 * 100.0;
      Result.Hours[I].Overloaded := A >= 5;
    end;

  Result.PassHoursIfFlat5 := 0;
  for I := 0 to QsHourCount - 1 do
    if (Result.Hours[I].SlPct >= QsSlTargetPct) and not Result.Hours[I].Overloaded then
      Inc(Result.PassHoursIfFlat5);

  { three rosters: the daily average, the peak, and the hour-by-hour match }
  for I := 0 to QsHourCount - 1 do
    begin
      Flat[I] := 5;
      Agents[I] := QsAgentsNeeded(Result.Hours[I].Offered);
    end;
  PeakAgents := QsAgentsNeeded(Result.PeakOffered);

  Result.DailyPlan := QsPlanWith('日均 5 人', Flat);
  for I := 0 to QsHourCount - 1 do
    Flat[I] := PeakAgents;
  Result.FlatPeak := QsPlanWith('全天峰值 ' + IntToStr(PeakAgents) + ' 人', Flat);
  Result.Matched := QsPlanWith('逐时匹配', Agents);

  Result.SaveYuan := Result.FlatPeak.CostYuan - Result.Matched.CostYuan;
  if Result.FlatPeak.CostYuan > 0 then
    Result.SavePct := Result.SaveYuan / Result.FlatPeak.CostYuan * 100.0
  else
    Result.SavePct := 0;
end;

end.
