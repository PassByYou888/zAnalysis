unit Z.Industry.PvClean;

{

  363 - PV plant module cleaning: when is it worth washing the glass?

  A 1 MW rooftop plant loses output to soiling every day.  Cleaning is not
  free: crew, water and downtime.  The site currently washes every 30 days,
  a habit inherited from a paper schedule, and nobody can say whether that
  is too often in the rainy season or too rare in the dry one.

  The plant model is deterministic:

    daily irradiance  H(t) = 4.30 + 1.55 sin(2 pi (t-105)/365) + cloud noise
    rain days         season dependent, 0..15 mm; heavy rain cleans 40% of
                      the accumulated soiling age for free
    soiling loss      min(0.12, 0.0032 * age), age = days since last wash
    output            E(t) = 1000 kW * H(t) * (1 - loss)
    tariff            0.35 CNY/kWh, flat
    wash cost         6000 CNY and 45 t of water per event

  Five routes decide the wash calendar, and every calendar is scored by the
  same simulator, so the only difference is the decision rule:

    R1  fixed 30 day period (the site habit)
    R2  irradiance trigger: age > 18 and next 3 days look sunny
    R3  measured soiling rate: OLS on normalised pre/post wash output,
        wash when the modelled loss exceeds 6%
    R4  cost model + NLOPT BOBYQA: fit the soiling rate and the wash cost
        against the observed year, then solve the best fixed period
    R5  day by day dynamic programme over (day, days-since-wash), with the
        irradiance forecast known

  This unit is pure data: no FMX, no raster, no strings for the UI.

  What the five routes actually answer (measured by pvclean_test): the rain
  events reset the soiling age often enough that a heavy wash is worth its
  water only about seven times a year, and the dynamic programme's optimum is
  to stop washing altogether - the 30 day habit spends 78000 CNY a year buying
  back less energy than the washes cost.  The numbers belong to this synthetic
  plant, but the shape of the answer is the point: the habit is the worst route
  of the five, and the gap between "we wash every month" and "we wash when it
  pays" is the demo.

}

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.BOBYQA;

const
  PvDays = 365;
  PvCapKw = 1000.0;          { installed DC capacity }
  PvPrice = 0.35;            { CNY per kWh, flat feed-in tariff }
  PvCleanCost = 6000.0;      { CNY per wash event: crew, water, logistics }
  PvWaterT = 45.0;           { tonnes of water per wash event }
  PvKd = 0.0032;             { soiling loss per day, fraction of output }
  PvLossMax = 0.12;          { soiling loss saturates here }
  PvMaxAge = 45;             { DP horizon, days since last wash }
  PvRoutes = 5;
  PvSeed = 3631;

type
  TPvDoubleArray = array of Double;
  TPvIntArray = array of Integer;
  TPvBoolArray = array of Boolean;

  TPvData = record
    N: Integer;
    H: TPvDoubleArray;        { equivalent full load hours, h/day }
    RainMm: TPvDoubleArray;   { daily rainfall, mm }
    Rain: TPvBoolArray;       { rain >= 3 mm, i.e. a free partial wash }
    AgeTrue: TPvIntArray;     { true days since last wash }
    Dust: TPvDoubleArray;     { true soiling loss fraction }
    ETrue: TPvDoubleArray;    { true daily output, kWh }
    GenTrue: Double;          { true annual output with the true calendar, kWh }
  end;

  TPvFit = record
    Ok: Boolean;
    Route: Integer;
    NetYuan: Double;          { annual net revenue, CNY }
    GenKWh: Double;           { annual output, kWh }
    LossPct: Double;          { average soiling loss over the year, % }
    Cleans: Integer;          { wash events in the year }
    WaterT: Double;           { tonnes of water used }
    Params: Integer;          { number of fitted parameters this route needed }
    RateFit: Double;          { soiling rate this route used or fitted, per day }
    PeriodFit: Integer;       { fixed period of R1/R4, trigger age of R2/R3, 0 for R5 }
    Ms: Int64;                { wall-clock time the fit took, milliseconds }
    Clean: TPvBoolArray;      { the calendar this route decided }
    Score: Double;            { ranking key, CNY x 1e-4 }
  end;

function PvHash01(const Seed: Integer): Double;
function PvGauss(const Seed: Integer): Double;
procedure PvMakeData(out D: TPvData);
function PvMakeFit(const D: TPvData; const Route: Integer): TPvFit;
function PvRouteName(const Route: Integer): string;
function PvRouteSteps(const Route: Integer): string;
function PvLossAt(const Age: Integer): Double;
function PvSimulate(const D: TPvData; const Clean: TPvBoolArray;
  out GenKWh, LossPct: Double): Double;
function PvPct(const V: Double): string;

implementation

const
  { Average daily irradiance at which a day counts as sunny in route 2.  The
    synthetic plant averages 4.30 equivalent full-load hours, so this sits
    just above the annual mean: roughly the brighter half of the year. }
  PvSunnyH = 4.35;

  { Days-since-wash trigger of route 2.  The 6% economic threshold of route 3
    works out at 19 days, so 18 asks whether a pure irradiance rule lands in
    the same place. }
  PvTriggerAge = 18;

  { Modelled soiling loss at which route 3 washes. }
  PvLossTrigger = 0.06;

  { Search box of the two parameters route 4 fits.  The rate range brackets
    PvKd by a factor of four either way; the cost range brackets PvCleanCost
    by half and double. }
  PvFitRateMin = 0.0008;
  PvFitRateMax = 0.0090;
  PvFitCostMin = 2000.0;
  PvFitCostMax = 12000.0;
  PvFitMaxEval = 120;

type
  { Context handed to the route 4 objective through the opaque NLopt pointer.
    It owns the candidate calendar and the two aggregates measured on site. }
  TPvCalibCtx = record
    D: TPvData;
    Clean: TPvBoolArray;
    Washes: Integer;
    ObsGenKWh: Double;
    ObsCost: Double;
  end;
  PPvCalibCtx = ^TPvCalibCtx;

function PvHash01(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  { Multiplication, xor and shift only: reproduce the same pseudo random stream
    on every run and on both compilers. }
  X := Cardinal(Seed) * 2654435761;
  X := X xor (X shr 15);
  X := X * 2246822519;
  X := X xor (X shr 13);
  X := X * 3266489917;
  X := X xor (X shr 16);
  Result := X / 4294967296.0;
end;

function PvGauss(const Seed: Integer): Double;
var
  U1, U2: Double;
begin
  { Box-Muller; U1 is pushed away from zero so Ln never sees 0. }
  U1 := Max(1E-9, PvHash01(Seed));
  U2 := PvHash01(Seed + 7919);
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function PvLossAt(const Age: Integer): Double;
begin
  Result := Min(PvLossMax, PvKd * Age);
end;

{ Same law as PvLossAt but with an explicit rate, so route 4 can score a
  calendar under its own fitted soiling rate instead of the true one. }
function PvLossAtRate(const Rate: Double; const Age: Integer): Double;
begin
  Result := Min(PvLossMax, Rate * Age);
end;

procedure PvMakeData(out D: TPvData);
var
  T, M: Integer;
  H, RainP, RainMm, Phase: Double;
  Age: Integer;
  Dust, Lost: Double;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := PvDays;
  SetLength(D.H, PvDays);
  SetLength(D.RainMm, PvDays);
  SetLength(D.Rain, PvDays);
  SetLength(D.AgeTrue, PvDays);
  SetLength(D.Dust, PvDays);
  SetLength(D.ETrue, PvDays);

  { True calendar: the plant washed every 30 days, which is the habit we are
    trying to improve.  The truth therefore contains that calendar, and the
    soiling state is advanced exactly the way the simulator advances it, so
    the fitted routes can be compared against the same baseline. }
  Age := 0;
  for T := 0 to PvDays - 1 do
  begin
    Phase := 2.0 * Pi * (T - 105.0) / 365.0;
    H := 4.30 + 1.55 * Sin(Phase) + 0.55 * PvGauss(T * 17 + 3);
    if H < 0.9 then
      H := 0.9;

    { Rain: wet season around day 190, probability 0.26 at peak. }
    M := T mod 365;
    RainP := 0.10 + 0.16 * (0.5 + 0.5 * Cos(2.0 * Pi * (M - 190.0) / 365.0));
    if PvHash01(T * 31 + 11) < RainP then
    begin
      RainMm := 0.6 + 14.4 * PvHash01(T * 37 + 21);
      D.Rain[T] := RainMm >= 3.0;
      if D.Rain[T] then
        H := H * 0.72;
    end
    else
      RainMm := 0.0;
    D.RainMm[T] := RainMm;
    if H < 0.7 then
      H := 0.7;
    D.H[T] := H;

    D.AgeTrue[T] := Age;
    Dust := PvLossAt(Age);
    D.Dust[T] := Dust;
    Lost := PvCapKw * H * Dust;
    D.ETrue[T] := PvCapKw * H - Lost;

    { Same rain decay and same 30 day wipe as the simulator applies. }
    if D.Rain[T] then
    begin
      Age := Round(Age * 0.60);
      if Age > 0 then
        Dec(Age);
    end;
    Inc(Age);
    if (T + 1) mod 30 = 0 then
      Age := 0;
    if Age > PvMaxAge then
      Age := PvMaxAge;
  end;

  D.GenTrue := 0;
  for T := 0 to PvDays - 1 do
    D.GenTrue := D.GenTrue + D.ETrue[T];
end;

{ One day of soiling-age evolution.  The simulator, the route builders and the
  dynamic programme all call this one function, which is what makes their
  calendars comparable: a day either starts with a wash (age 0) or carries the
  age forward, rain always takes its free 40% bite, and every day adds one. }
function PvNextAge(const D: TPvData; const T: Integer;
  const Age: Integer; const Cleaned: Boolean): Integer;
var
  A: Integer;
begin
  if Cleaned then
    A := 0
  else
    A := Age;
  if D.Rain[T] then
  begin
    A := Round(A * 0.60);
    if A > 0 then
      Dec(A);
  end;
  Inc(A);
  if A > PvMaxAge then
    A := PvMaxAge;
  Result := A;
end;

{ Revenue of one day at a given soiling age, in CNY. }
function PvRevenue(const D: TPvData; const T: Integer; const Age: Integer;
  const Rate: Double): Double;
begin
  Result := PvCapKw * D.H[T] * (1.0 - PvLossAtRate(Rate, Age)) * PvPrice;
end;

function PvSimulateParams(const D: TPvData; const Clean: TPvBoolArray;
  const Rate, Cost: Double; out GenKWh, LossPct: Double): Double;
var
  T, Age, UseAge: Integer;
  E, Lost, WashCost: Double;
begin
  GenKWh := 0;
  Lost := 0;
  WashCost := 0;
  Age := 0;
  for T := 0 to D.N - 1 do
  begin
    UseAge := Age;
    if Clean[T] then
    begin
      UseAge := 0;
      WashCost := WashCost + Cost;
    end;
    E := PvCapKw * D.H[T] * (1.0 - PvLossAtRate(Rate, UseAge));
    GenKWh := GenKWh + E;
    Lost := Lost + PvCapKw * D.H[T] * PvLossAtRate(Rate, UseAge);
    Age := PvNextAge(D, T, UseAge, Clean[T]);
  end;
  LossPct := 100.0 * Lost / Max(1E-9, GenKWh + Lost);
  Result := GenKWh * PvPrice - WashCost;
end;

function PvSimulate(const D: TPvData; const Clean: TPvBoolArray;
  out GenKWh, LossPct: Double): Double;
begin
  { The reference simulator always uses the true plant parameters, so every
    route is ranked on the same playing field. }
  Result := PvSimulateParams(D, Clean, PvKd, PvCleanCost, GenKWh, LossPct);
end;

{ ---------------------------------------------------------------------------
  Route 1: the site habit, a fixed period
  --------------------------------------------------------------------------- }

procedure PvBuildFixed(const D: TPvData; const Period: Integer;
  var Clean: TPvBoolArray);
var
  T: Integer;
begin
  SetLength(Clean, D.N);
  if Period < 1 then
    Exit;
  for T := 0 to D.N - 1 do
    Clean[T] := (T mod Period = 0);
end;

{ ---------------------------------------------------------------------------
  Route 2: irradiance trigger
  --------------------------------------------------------------------------- }

procedure PvBuildSunny(const D: TPvData; const TriggerAge: Integer;
  out Clean: TPvBoolArray);
var
  T, K, Age: Integer;
  SumH: Double;
begin
  SetLength(Clean, D.N);
  Age := 0;
  for T := 0 to D.N - 1 do
  begin
    { A three day window: washing right before the bright spell is the whole
      point, washing in front of three overcast days wastes the water. }
    SumH := 0;
    for K := 0 to 2 do
      if T + K < D.N then
        SumH := SumH + D.H[T + K];
    Clean[T] := (Age >= TriggerAge) and (SumH >= 3.0 * PvSunnyH);
    Age := PvNextAge(D, T, Age, Clean[T]);
  end;
end;

{ ---------------------------------------------------------------------------
  Route 3: measured soiling rate
  --------------------------------------------------------------------------- }

function PvFitSoilingRate(const D: TPvData): Double;
var
  T: Integer;
  Age: Double;
  Loss, Num, Den: Double;
begin
  { OLS through the origin on the pairs (days since wash, measured loss).
    The measured loss is normalised output: 1 - E / (capacity * irradiance).
    Saturated points (loss already at the 12% cap) carry no slope information
    and would only drag the line down flat. }
  Num := 0;
  Den := 0;
  for T := 0 to D.N - 1 do
  begin
    Age := D.AgeTrue[T];
    if Age < 1 then
      Continue;
    Loss := 1.0 - D.ETrue[T] / Max(1E-9, PvCapKw * D.H[T]);
    if Loss < 0 then
      Loss := 0;
    if Loss >= PvLossMax - 1E-9 then
      Continue;
    Num := Num + Age * Loss;
    Den := Den + Age * Age;
  end;
  if Den > 0 then
    Result := Num / Den
  else
    Result := PvKd;
end;

procedure PvBuildLossTrigger(const D: TPvData; const Rate: Double;
  const Trigger: Double; out Clean: TPvBoolArray; out TriggerAge: Integer);
var
  T, Age: Integer;
begin
  { The measured rate turns the economic threshold into a fixed age: wash as
    soon as the loss the plant is actually seeing reaches the threshold.  Rain
    still takes its free bite, which is why the realised interval between
    washes is longer than the trigger age. }
  TriggerAge := Integer(Ceil(Trigger / Max(1E-9, Rate)));
  if TriggerAge < 1 then
    TriggerAge := 1;
  SetLength(Clean, D.N);
  Age := 0;
  for T := 0 to D.N - 1 do
  begin
    Clean[T] := Age >= TriggerAge;
    Age := PvNextAge(D, T, Age, Clean[T]);
  end;
end;

{ ---------------------------------------------------------------------------
  Route 4: cost model fitted with BOBYQA
  --------------------------------------------------------------------------- }

function PvCalibObjective(const n: Integer; const x: PLFloat;
  const gradient: PLFloat; const func_data: Pointer): Double;
var
  Ctx: PPvCalibCtx;
  Gen, Loss, Cost: Double;
begin
  Ctx := PPvCalibCtx(func_data);
  { x[0] = soiling loss per day, x[1] = cost of one wash.  The candidate
    calendar is the site's own 30 day habit during the fit, so the residual
    compares like with like: one year of energy and one year of wash bills. }
  PvSimulateParams(Ctx^.D, Ctx^.Clean, x[0], x[1], Gen, Loss);
  Cost := x[1] * Ctx^.Washes;
  Result := Sqr((Gen - Ctx^.ObsGenKWh) / Max(1.0, Ctx^.ObsGenKWh)) +
    Sqr((Cost - Ctx^.ObsCost) / Max(1.0, Ctx^.ObsCost));
end;

function PvFitCalibration(const D: TPvData; out Rate, Cost: Double): Boolean;
var
  Opt: TNloptOpt;
  Ctx: TPvCalibCtx;
  x: TLVec;
  f: Double;
  Ret: TNloptResult;
  T: Integer;
begin
  Result := False;
  Rate := PvKd;
  Cost := PvCleanCost;

  Ctx.D := D;
  PvBuildFixed(D, 30, Ctx.Clean);
  Ctx.Washes := 0;
  Ctx.ObsGenKWh := 0;
  for T := 0 to D.N - 1 do
  begin
    if Ctx.Clean[T] then
      Inc(Ctx.Washes);
    Ctx.ObsGenKWh := Ctx.ObsGenKWh + D.ETrue[T];
  end;
  { The invoice the plant actually received: every wash at list price. }
  Ctx.ObsCost := Ctx.Washes * PvCleanCost;

  Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, 2);
  try
    Opt.Set_Lower_Bound(0, PvFitRateMin);
    Opt.Set_Upper_Bound(0, PvFitRateMax);
    Opt.Set_Lower_Bound(1, PvFitCostMin);
    Opt.Set_Upper_Bound(1, PvFitCostMax);
    Opt.Set_Min_Objective(@PvCalibObjective, @Ctx);
    Opt.Set_Maxeval(PvFitMaxEval);
    Opt.Set_Ftol_Rel(1E-12);
    Opt.Set_Ftol_Abs(1E-12);
    Opt.Set_Xtol_Rel(1E-12);

    SetLength(x, 2);
    x[0] := (PvFitRateMin + PvFitRateMax) * 0.5;
    x[1] := (PvFitCostMin + PvFitCostMax) * 0.5;
    Ret := Opt.Optimize(x, f);

    { Every positive code is a usable answer (1 converged, 2..4 tolerance,
      5 evaluation budget).  A negative code means the fit produced nothing. }
    if Ret > 0 then
    begin
      Rate := x[0];
      Cost := x[1];
      Result := True;
    end;
  finally
    DisposeObject(Opt);
  end;
end;

function PvBestFixedPeriod(const D: TPvData; const Rate, Cost: Double): Integer;
var
  Period, T, Best: Integer;
  Clean: TPvBoolArray;
  Gen, Loss, Net, BestNet: Double;
begin
  { With the fitted parameters the cost optimum of a fixed period is found by
    plain enumeration: 41 candidates, each one a 365 day simulation.  An
    optimizer here would only hide arithmetic behind noise. }
  Best := 30;
  BestNet := -1E18;
  SetLength(Clean, D.N);
  for Period := 5 to PvMaxAge do
  begin
    for T := 0 to D.N - 1 do
      Clean[T] := (T mod Period = 0);
    Net := PvSimulateParams(D, Clean, Rate, Cost, Gen, Loss);
    if Net > BestNet then
    begin
      BestNet := Net;
      Best := Period;
    end;
  end;
  Result := Best;
end;

{ ---------------------------------------------------------------------------
  Route 5: dynamic programme over (day, days since wash)
  --------------------------------------------------------------------------- }

function PvDpPlan(const D: TPvData; const Rate, Cost: Double;
  out Clean: TPvBoolArray; out Net: Double): Boolean;
var
  T, Age, States, Idx, NextA: Integer;
  Value: TPvDoubleArray;
  Choice: array of Boolean;
  NoWash, Wash: Double;
begin
  Result := False;
  States := PvMaxAge + 1;
  SetLength(Value, (D.N + 1) * States);
  SetLength(Choice, D.N * States);

  { Terminal condition: no days left, no value. }
  for Age := 0 to States - 1 do
    Value[D.N * States + Age] := 0;

  { Work backwards.  Every state knows the irradiance and the rain of the day
    because the forecast is given, so the choice is exactly: wash today or
    carry the soiling into tomorrow. }
  for T := D.N - 1 downto 0 do
    for Age := 0 to States - 1 do
    begin
      NextA := PvNextAge(D, T, Age, False);
      NoWash := PvRevenue(D, T, Age, Rate) + Value[(T + 1) * States + NextA];
      NextA := PvNextAge(D, T, 0, True);
      Wash := PvRevenue(D, T, 0, Rate) - Cost + Value[(T + 1) * States + NextA];
      Idx := T * States + Age;
      if Wash > NoWash then
      begin
        Value[Idx] := Wash;
        Choice[Idx] := True;
      end
      else
      begin
        Value[Idx] := NoWash;
        Choice[Idx] := False;
      end;
    end;

  { Replay the policy from a freshly washed module. }
  SetLength(Clean, D.N);
  Age := 0;
  for T := 0 to D.N - 1 do
  begin
    Clean[T] := Choice[T * States + Age];
    Age := PvNextAge(D, T, Age, Clean[T]);
  end;
  Net := Value[0];
  Result := True;
end;

{ ---------------------------------------------------------------------------
  Public facade
  --------------------------------------------------------------------------- }

function PvMakeFit(const D: TPvData; const Route: Integer): TPvFit;
var
  T, Cleans: Integer;
  Gen, Loss, Net, Rate, Cost: Double;
  Watch: TZStopwatch;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.Ok := False;
  Rate := PvKd;
  Cost := PvCleanCost;

  case Route of
    1:
      begin
        { The habit under audit: exactly the calendar the plant runs today. }
        PvBuildFixed(D, 30, Result.Clean);
        Result.RateFit := PvKd;
        Result.PeriodFit := 30;
      end;
    2:
      begin
        PvBuildSunny(D, PvTriggerAge, Result.Clean);
        Result.Params := 1;
        Result.RateFit := PvKd;
        Result.PeriodFit := PvTriggerAge;
      end;
    3:
      begin
        Rate := PvFitSoilingRate(D);
        Result.Params := 1;
        Result.RateFit := Rate;
        PvBuildLossTrigger(D, Rate, PvLossTrigger, Result.Clean, Result.PeriodFit);
      end;
    4:
      begin
        Watch := TZStopwatch.StartNew;
        if not PvFitCalibration(D, Rate, Cost) then
          Exit;
        Watch.Stop;
        Result.Ms := Watch.ElapsedMilliseconds;
        Result.Params := 2;
        Result.RateFit := Rate;
        Result.PeriodFit := PvBestFixedPeriod(D, Rate, Cost);
        PvBuildFixed(D, Result.PeriodFit, Result.Clean);
      end;
    5:
      begin
        if not PvDpPlan(D, Rate, Cost, Result.Clean, Net) then
          Exit;
        Result.RateFit := PvKd;
        Result.PeriodFit := 0;
      end;
  else
    Exit;
  end;

  { Score every route through the reference simulator, never through the
    parameters a route happened to fit, so the ranking compares calendars and
    not model optimism. }
  Net := PvSimulate(D, Result.Clean, Gen, Loss);
  Cleans := 0;
  for T := 0 to D.N - 1 do
    if Result.Clean[T] then
      Inc(Cleans);

  Result.GenKWh := Gen;
  Result.LossPct := Loss;
  Result.NetYuan := Net;
  Result.Cleans := Cleans;
  Result.WaterT := Cleans * PvWaterT;
  Result.Score := Net * 1E-4;
  Result.Ok := True;
end;

function PvRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 fixed 30 d';
    2: Result := 'R2 sunny trigger';
    3: Result := 'R3 measured loss';
    4: Result := 'R4 BOBYQA cost fit';
    5: Result := 'R5 dynamic programme';
  else
    Result := 'R?';
  end;
end;

function PvRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := 'wash every 30 days regardless of weather or cost';
    2: Result := 'wash when age >= 18 d and the next 3 days average >= 4.35 h';
    3: Result := 'OLS soiling rate from measured output, wash at 6% loss';
    4: Result := 'BOBYQA fits rate and wash cost, then the best fixed period';
    5: Result := 'DP over (day, age) with a known irradiance and rain forecast';
  else
    Result := '';
  end;
end;

function PvPct(const V: Double): string;
begin
  Result := Format('%.1f%%', [V]);
end;

end.
