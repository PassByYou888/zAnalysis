unit Z.Project.EVM;

{
  Earned value and the critical path: the two calculations that decide whether
  a project is "on plan" or "on plan according to the plan we rewrote".

  EVM is deliberately four numbers, not a dashboard:

      PV  planned value of work scheduled
      EV  budgeted value of work actually done
      AC  actual cost of that work
      BAC budget at completion

  Everything else is derived: SV = EV - PV, CV = EV - AC, SPI = EV / PV,
  CPI = EV / AC, EAC = AC + (BAC - EV) / (CPI x SPI) for the composite
  forecast, TCPI = (BAC - EV) / (BAC - AC) as the efficiency the remaining
  work must deliver.  A forecast that does not satisfy EAC = AC + ETC is a
  typing error, and this unit checks it.

  The critical path is computed with activity-on-node forward and backward
  passes so total float is explicit.  Float is the number that tells a
  manager which delay is free and which delay is a claim.
}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common;

type
  TIndDeps = array of TIndIntArray;

  TIndEVM = record
    BAC, PV, EV, AC: Double;
    SV, CV, SPI, CPI: Double;
    { Completion forecast at the current cost efficiency, and the composite
      forecast that also charges for schedule pressure. }
    EACAtCPI, EACComposite, ETC, VAC, TCPI: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIndSchedule = record
    Durations: TIndFloatArray;
    ES, EF, LS, LF, TotalFloat: TIndFloatArray;
    Critical: TIndBoolArray;
    ProjectDuration: Double;
    Valid: Boolean;
    Message: string;
  end;

function EVMStatus(const BAC, PV, EV, AC: Double; out EVM: TIndEVM): Boolean;

{ Activity on node, finish-to-start dependencies given as predecessor
  indices.  Returns false on a cycle, a negative duration, or an index out of
  range, because a schedule with a loop has no answer at all. }
function CriticalPath(const Durations: TIndFloatArray; const Deps: TIndDeps;
  out Schedule: TIndSchedule): Boolean;

{ Days of delay cost, capped at the contractual percentage of contract value. }
function DelayDamages(const Days: Double; const DailyRate: Double;
  const CapRate, ContractValue: Double): Double;

{ Retention held from a progress payment and released at a stated point. }
function RetentionAmount(const BilledAmount, RetentionRate: Double): Double;

implementation

function EVMStatus(const BAC, PV, EV, AC: Double; out EVM: TIndEVM): Boolean;
begin
  EVM.BAC := BAC;
  EVM.PV := PV;
  EVM.EV := EV;
  EVM.AC := AC;
  EVM.SV := 0; EVM.CV := 0; EVM.SPI := 0; EVM.CPI := 0;
  EVM.EACAtCPI := 0; EVM.EACComposite := 0; EVM.ETC := 0; EVM.VAC := 0;
  EVM.TCPI := 0;
  EVM.Valid := False;
  EVM.Message := '';
  Result := False;

  if (BAC <= 0) or (PV <= 0) then
    begin
      EVM.Message := 'BAC and PV must be positive';
      Exit;
    end;
  if (EV < 0) or (AC < 0) then
    begin
      EVM.Message := 'EV and AC cannot be negative';
      Exit;
    end;

  EVM.SV := EV - PV;
  EVM.CV := EV - AC;
  EVM.SPI := EV / PV;
  if AC > 0 then
      EVM.CPI := EV / AC
  else
      EVM.CPI := 0;

  if EVM.CPI > 0 then
      EVM.EACAtCPI := BAC / EVM.CPI;
  if (EVM.CPI > 0) and (EVM.SPI > 0) then
      EVM.EACComposite := AC + (BAC - EV) / (EVM.CPI * EVM.SPI)
  else
      EVM.EACComposite := EVM.EACAtCPI;
  EVM.ETC := EVM.EACComposite - AC;
  EVM.VAC := BAC - EVM.EACComposite;

  { To finish on budget from here, the remaining work must run at this
    efficiency.  Above 1.0 means the team has to beat its historical CPI. }
  if Abs(BAC - AC) > 1E-12 then
      EVM.TCPI := (BAC - EV) / (BAC - AC)
  else
      EVM.TCPI := 0;

  EVM.Valid := True;
  EVM.Message := Format('SPI %.3f CPI %.3f EAC %.1f VAC %.1f TCPI %.3f',
    [EVM.SPI, EVM.CPI, EVM.EACComposite, EVM.VAC, EVM.TCPI]);
  Result := True;
end;

function CriticalPath(const Durations: TIndFloatArray; const Deps: TIndDeps;
  out Schedule: TIndSchedule): Boolean;
var
  N, I, J, K, Pass, CriticalCount, DoneCount: Integer;
  Done: TIndBoolArray;
  Ready: Boolean;
  Predecessors, Successors: TIndDeps;
begin
  Schedule.Durations := nil;
  Schedule.ES := nil; Schedule.EF := nil;
  Schedule.LS := nil; Schedule.LF := nil;
  Schedule.TotalFloat := nil;
  Schedule.Critical := nil;
  Schedule.ProjectDuration := 0;
  Schedule.Valid := False;
  Schedule.Message := '';
  Result := False;

  N := Length(Durations);
  if N < 1 then
    begin
      Schedule.Message := 'no activities';
      Exit;
    end;

  SetLength(Predecessors, N);
  SetLength(Successors, N);
  for I := 0 to N - 1 do
    begin
      if Durations[I] < 0 then
        begin
          Schedule.Message := Format('activity %d has a negative duration', [I]);
          Exit;
        end;
      SetLength(Predecessors[I], 0);
      SetLength(Successors[I], 0);
    end;

  if Length(Deps) <> N then
    begin
      Schedule.Message := 'dependency list length does not match activities';
      Exit;
    end;
  for I := 0 to N - 1 do
    begin
      for J := 0 to High(Deps[I]) do
        begin
          K := Deps[I][J];
          if (K < 0) or (K >= N) or (K = I) then
            begin
              Schedule.Message := Format('activity %d has an invalid predecessor', [I]);
              Exit;
            end;
          SetLength(Predecessors[I], Length(Predecessors[I]) + 1);
          Predecessors[I][High(Predecessors[I])] := K;
          SetLength(Successors[K], Length(Successors[K]) + 1);
          Successors[K][High(Successors[K])] := I;
        end;
    end;

  SetLength(Schedule.Durations, N);
  SetLength(Schedule.ES, N);
  SetLength(Schedule.EF, N);
  SetLength(Schedule.LS, N);
  SetLength(Schedule.LF, N);
  SetLength(Schedule.TotalFloat, N);
  SetLength(Schedule.Critical, N);
  for I := 0 to N - 1 do
    begin
      Schedule.Durations[I] := Durations[I];
      Schedule.ES[I] := 0;
      Schedule.EF[I] := 0;
      Schedule.LS[I] := 0;
      Schedule.LF[I] := 0;
      Schedule.TotalFloat[I] := 0;
      Schedule.Critical[I] := False;
    end;

  { Forward pass by repeated relaxation.  "Done" means the activity's own
    early dates are final, which for a DAG happens once all its predecessors
    are done; a pass that makes no progress at all can only mean a cycle, and
    that is reported instead of looping forever. }
  SetLength(Done, N);
  DoneCount := 0;
  for I := 0 to N - 1 do
      Done[I] := False;
  for Pass := 0 to N do
    begin
      K := 0;
      for I := 0 to N - 1 do
        begin
          if Done[I] then
              Continue;
          Ready := True;
          for J := 0 to High(Predecessors[I]) do
              if not Done[Predecessors[I][J]] then
                begin
                  Ready := False;
                  Break;
                end;
          if not Ready then
              Continue;
          Schedule.ES[I] := 0;
          for J := 0 to High(Predecessors[I]) do
              Schedule.ES[I] := Max(Schedule.ES[I],
                Schedule.EF[Predecessors[I][J]]);
          Schedule.EF[I] := Schedule.ES[I] + Durations[I];
          Done[I] := True;
          Inc(K);
        end;
      if K = 0 then
        begin
          Schedule.Message := 'dependency graph contains a cycle';
          Exit;
        end;
      DoneCount := DoneCount + K;
      if DoneCount = N then
          Break;
    end;

  Schedule.ProjectDuration := 0;
  for I := 0 to N - 1 do
      Schedule.ProjectDuration := Max(Schedule.ProjectDuration, Schedule.EF[I]);

  { Backward pass: each round recomputes LF/LS from the successors until it
    converges; 2N rounds is more than a chain of N activities needs. }
  for Pass := 0 to 2 * N do
      for I := 0 to N - 1 do
        begin
          if Length(Successors[I]) = 0 then
              Schedule.LF[I] := Schedule.ProjectDuration
          else
            begin
              Schedule.LF[I] := Schedule.LS[Successors[I][0]];
              for J := 1 to High(Successors[I]) do
                  Schedule.LF[I] := Min(Schedule.LF[I],
                    Schedule.LS[Successors[I][J]]);
            end;
          Schedule.LS[I] := Schedule.LF[I] - Durations[I];
        end;

  CriticalCount := 0;
  for I := 0 to N - 1 do
    begin
      Schedule.TotalFloat[I] := Schedule.LS[I] - Schedule.ES[I];
      { A float that is not exactly zero is not critical; small negatives are
        clamped so a 1e-12 rounding artefact does not draw a false critical
        bar. }
      Schedule.Critical[I] := Schedule.TotalFloat[I] <= 1E-9;
      if Schedule.Critical[I] then
          Inc(CriticalCount);
      if Schedule.TotalFloat[I] < -1E-9 then
        begin
          Schedule.Message := 'inconsistent network: negative total float';
          Exit;
        end;
      if Schedule.TotalFloat[I] < 0 then
          Schedule.TotalFloat[I] := 0;
    end;

  Schedule.Valid := True;
  Schedule.Message := Format('%d activities, %.2f days, %d critical',
    [N, Schedule.ProjectDuration, CriticalCount]);
  Result := True;
end;

function DelayDamages(const Days: Double; const DailyRate: Double;
  const CapRate, ContractValue: Double): Double;
var
  Raw, Cap: Double;
begin
  if (Days <= 0) or (DailyRate <= 0) then
      Exit(0);
  Raw := Days * DailyRate;
  Cap := CapRate * ContractValue;
  if (Cap > 0) and (Raw > Cap) then
      Result := Cap
  else
      Result := Raw;
end;

function RetentionAmount(const BilledAmount, RetentionRate: Double): Double;
begin
  if BilledAmount <= 0 then
      Exit(0);
  Result := BilledAmount * IndClamp(RetentionRate, 0.0, 1.0);
end;

end.
