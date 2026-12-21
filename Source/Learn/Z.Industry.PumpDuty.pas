unit Z.Industry.PumpDuty;

{
  344 - where a pump actually runs.

  The pump curve is H = 42 - 0.001 Q^2. The design pipe is H = 4 + 0.0028 Q^2,
  so the duty point lands exactly on 100 m3/h at 32 m. When the pipe fouls
  (resistance up 50%), the same pump rides down to about 85 m3/h - less water,
  more head, and the flow shortfall is invisible on the pump nameplate.

  Three ways to reach the real demand of 80 m3/h are priced: throttle with a
  valve, run the pump slower on the fouled pipe, or clean the pipe first and
  then run it slower.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  PdShutoffM = 42.0;
  PdCurveK = 0.001;
  PdDesignQ = 100.0;
  PdStaticM = 4.0;
  PdDesignRes = 0.0028;
  PdFouledRes = 0.0042;
  PdFoulPct = 50.0;
  PdPumpEff = 0.72;
  PdHoursPerYear = 6000.0;
  PdPricePerKwh = 0.65;
  PdDemandQ = 80.0;
  PdVfdCostYuan = 8000.0;
  PdCleanCostYuan = 3500.0;

type
  TPdPoint = record
    Q: Double;
    H: Double;
    Kw: Double;
  end;

  TPdResult = record
    Design: TPdPoint;
    Fouled: TPdPoint;
    Valve: TPdPoint;
    Vfd: TPdPoint;
    CleanVfd: TPdPoint;
    FlowDeficitPct: Double;
    StaticSharePct: Double;
    IdealAffinityPct: Double;
    SaveVfdPct: Double;
    SaveCleanPct: Double;
    ValveRes: Double;
    VfdSpeed: Double;
    CleanSpeed: Double;
    YearKwhValve: Double;
    YearKwhVfd: Double;
    YearKwhClean: Double;
    YearYuanValve: Double;
    YearYuanVfd: Double;
    YearYuanClean: Double;
    PaybackYears: Double;
    Valid: Boolean;
    Message: string;
  end;

function PdPumpHead(const Q: Double): Double;
function PdSystemHead(const Q, Res: Double): Double;
function PdPowerKw(const Q, H: Double): Double;
function PdSolveDuty(const Res: Double): TPdPoint;
function PdSpeedFor(const Qtarget, Res: Double): Double;
function PdValveResFor(const Qtarget: Double): Double;
function PdAnalyze: TPdResult;

implementation

function PdPumpHead(const Q: Double): Double;
begin
  Result := PdShutoffM - PdCurveK * Q * Q;
end;

function PdSystemHead(const Q, Res: Double): Double;
begin
  Result := PdStaticM + Res * Q * Q;
end;

function PdPowerKw(const Q, H: Double): Double;
begin
  Result := 2.725 * Q * H / 1000.0 / PdPumpEff;
end;

function PdSolveDuty(const Res: Double): TPdPoint;
var
  Sum: Double;
begin
  Sum := PdCurveK + Res;
  if Sum <= 0 then
    begin
      Result.Q := 0;
      Result.H := 0;
      Result.Kw := 0;
      Exit;
    end;
  Result.Q := Sqrt((PdShutoffM - PdStaticM) / Sum);
  Result.H := PdPumpHead(Result.Q);
  Result.Kw := PdPowerKw(Result.Q, Result.H);
end;

{ affinity law: Q ~ n, H ~ n^2, so the curve at speed r is
  H = r^2 * Shutoff - CurveK * Q^2. Solving it against the pipe gives r. }
function PdSpeedFor(const Qtarget, Res: Double): Double;
var
  Needed: Double;
begin
  if Qtarget <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Needed := PdSystemHead(Qtarget, Res) + PdCurveK * Qtarget * Qtarget;
  Result := Sqrt(Needed / PdShutoffM);
end;

{ throttling keeps the pump at full speed; the valve adds resistance instead }
function PdValveResFor(const Qtarget: Double): Double;
begin
  if Qtarget <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Result := (PdPumpHead(Qtarget) - PdStaticM) / (Qtarget * Qtarget);
  if Result < 0 then
    Result := 0;
end;

function PdAnalyze: TPdResult;
begin
  Result.Design := PdSolveDuty(PdDesignRes);
  Result.Fouled := PdSolveDuty(PdFouledRes);

  { valve at demand flow: the pump stays at its own curve }
  Result.Valve.Q := PdDemandQ;
  Result.Valve.H := PdPumpHead(PdDemandQ);
  Result.Valve.Kw := PdPowerKw(Result.Valve.Q, Result.Valve.H);
  Result.ValveRes := PdValveResFor(PdDemandQ);

  { vfd at demand flow on the fouled pipe: the duty point moves along the pipe }
  Result.Vfd.Q := PdDemandQ;
  Result.Vfd.H := PdSystemHead(PdDemandQ, PdFouledRes);
  Result.Vfd.Kw := PdPowerKw(Result.Vfd.Q, Result.Vfd.H);
  Result.VfdSpeed := PdSpeedFor(PdDemandQ, PdFouledRes);

  { clean the pipe first, then slow the pump: same flow, much less head }
  Result.CleanVfd.Q := PdDemandQ;
  Result.CleanVfd.H := PdSystemHead(PdDemandQ, PdDesignRes);
  Result.CleanVfd.Kw := PdPowerKw(Result.CleanVfd.Q, Result.CleanVfd.H);
  Result.CleanSpeed := PdSpeedFor(PdDemandQ, PdDesignRes);

  if Result.Design.Q > 0 then
    Result.FlowDeficitPct := (Result.Design.Q - Result.Fouled.Q) / Result.Design.Q * 100.0
  else
    Result.FlowDeficitPct := 0;

  if Result.Vfd.H > 0 then
    Result.StaticSharePct := PdStaticM / Result.Vfd.H * 100.0
  else
    Result.StaticSharePct := 0;

  Result.IdealAffinityPct := (1.0 - Power(PdDemandQ / PdDesignQ, 3)) * 100.0;

  if Result.Valve.Kw > 0 then
    begin
      Result.SaveVfdPct := (Result.Valve.Kw - Result.Vfd.Kw) / Result.Valve.Kw * 100.0;
      Result.SaveCleanPct := (Result.Valve.Kw - Result.CleanVfd.Kw) / Result.Valve.Kw * 100.0;
    end
  else
    begin
      Result.SaveVfdPct := 0;
      Result.SaveCleanPct := 0;
    end;

  Result.YearKwhValve := Result.Valve.Kw * PdHoursPerYear;
  Result.YearKwhVfd := Result.Vfd.Kw * PdHoursPerYear;
  Result.YearKwhClean := Result.CleanVfd.Kw * PdHoursPerYear;
  Result.YearYuanValve := Result.YearKwhValve * PdPricePerKwh;
  Result.YearYuanVfd := Result.YearKwhVfd * PdPricePerKwh;
  Result.YearYuanClean := Result.YearKwhClean * PdPricePerKwh;
  if Result.YearYuanValve > Result.YearYuanClean then
    Result.PaybackYears := (PdVfdCostYuan + PdCleanCostYuan)
      / (Result.YearYuanValve - Result.YearYuanClean)
  else
    Result.PaybackYears := 0;

  Result.Valid := (Result.Design.Q > 0) and (Result.Fouled.Q > 0) and
    (Result.Design.H > 0) and (Result.Fouled.H > 0);
  if Result.Valid then
    Result.Message := 'ok'
  else
    Result.Message := 'duty point not solvable';
end;

end.
