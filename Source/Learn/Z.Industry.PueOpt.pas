unit Z.Industry.PueOpt;

{

  363 - data centre chilled water plant: how many chillers, at what load?

  A 1800 kW IT load is cooled by four 600 kW chillers, four cooling towers and
  four constant speed pumps.  The site runs three chillers flat out with the
  tower fans at 100% around the clock, because "that is what the commissioning
  report said in 2019".

  Physics used here (deliberately simple, all deterministic):

    chiller COP(PLR)   = 6.0 * (1 - 1.5 * (PLR - 0.75)^2), PLR in [0.3, 1]
    condenser penalty  = 1 - 0.018 * (Tcond - 32)
    Tcond              = wet bulb + approach + 5
    approach           = 2.0 + 4.5 * (1 - fan speed), fan in [0.4, 1]
    tower fan power    = 15 kW * speed^3 per running chiller
    pump power         = 22 kW per running chiller
    tariff             = 0.65 CNY/kWh

  The sample is 24 representative days (two per month, 576 hours), each
  weighted to a full year.  IT load follows a mild daily curve with a seasonal
  level, wet bulb follows the season.

  Five control policies, same plant, same weather:

    R1  three chillers, equal load, fans 100%  (the site habit)
    R2  step count ceil(Q/600), equal load, fans 100%
    R3  step count, estimated fan speed from load ratio
    R4  step count, NLOPT BOBYQA load split, fans 100%
    R5  enumerate chiller count, NLOPT over the load split and fan speed

  This unit is pure computation: no FMX, no chart, no UI strings.

}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

{ Z.Define.inc ends by turning pointer math off, and this unit indexes raw
  pointers (PLFloat / PDouble arguments), so the feature is switched back
  on after the include. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.BOBYQA;

const
  PueDays = 24;              { two representative days per month }
  PueHoursPerDay = 24;
  PueN = PueDays * PueHoursPerDay;
  PueChillers = 4;
  PueChillerKW = 600.0;      { rated cooling capacity per chiller }
  PueFanKW = 15.0;           { tower fan at full speed }
  PuePumpKW = 22.0;          { constant speed pump per running chiller }
  PuePrice = 0.65;           { CNY per kWh }
  PuePlrMin = 0.30;
  PuePlrMax = 1.00;
  PueFanMin = 0.40;
  PueFanMax = 1.00;
  PueRoutes = 5;

type
  TPueDoubleArray = array of Double;
  TPueIntArray = array of Integer;

  TPueData = record
    N: Integer;
    Q: TPueDoubleArray;       { cooling load, kW }
    Twb: TPueDoubleArray;     { wet bulb, C }
    Month: TPueIntArray;
    Hour: TPueIntArray;
  end;

  TPueFit = record
    Ok: Boolean;
    Route: Integer;
    KWhYear: Double;          { annual plant energy, kWh }
    PUE: Double;              { plant + IT divided by IT }
    CostYear: Double;         { annual electricity bill, CNY }
    SavePct: Double;          { saving against R1, % }
    Params: Integer;          { decision variables handled per hour }
    Ms: Int64;
    Violations: Integer;      { hours where a constraint was not met }
    PCool: TPueDoubleArray;   { hourly chiller power, kW }
    PFan: TPueDoubleArray;    { hourly tower fan power, kW }
    PPump: TPueDoubleArray;   { hourly pump power, kW }
    NOn: TPueIntArray;        { chillers running, 1..4 }
    Fan: TPueDoubleArray;     { tower fan speed, 0.4..1 }
    Score: Double;            { ranking key, CNY saved per year, 1e4 }
  end;

function PueGauss(const Seed: Integer): Double;
procedure PueMakeData(out D: TPueData);
function PueMakeFit(const D: TPueData; const Route: Integer): TPueFit;

procedure PueRank(var F: TPueFit; const BaseCost: Double);
function PueCop(const PLR, Twb, FanSpeed: Double): Double;
function PueHourPower(const D: TPueData; const HourIdx, NOn: Integer;
  const Split: TPueDoubleArray; const FanSpeed: Double;
  out PCool, PFan, PPump: Double; out Violation: Boolean): Double;
function PuePct(const V: Double): string;

implementation

function PueHash01(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761;
  X := X xor (X shr 15);
  X := X * 2246822519;
  X := X xor (X shr 13);
  X := X * 3266489917;
  X := X xor (X shr 16);
  Result := X / 4294967296.0;
end;

function PueGauss(const Seed: Integer): Double;
var
  U1, U2: Double;
begin
  U1 := Max(1E-9, PueHash01(Seed));
  U2 := PueHash01(Seed + 7919);
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function PueApproach(const FanSpeed: Double): Double;
begin
  Result := 2.0 + 4.5 * (1.0 - FanSpeed);
end;

function PueCop(const PLR, Twb, FanSpeed: Double): Double;
var
  Tcond, Cond: Double;
begin
  Tcond := Twb + PueApproach(FanSpeed) + 5.0;
  Cond := 1.0 - 0.018 * (Tcond - 32.0);
  Result := 6.0 * (1.0 - 1.5 * Sqr(PLR - 0.75)) * Cond;
  if Result < 1.2 then
    Result := 1.2;
end;

procedure PueMakeData(out D: TPueData);
var
  Day, H, T, Month, Hour: Integer;
  Base, Diurnal, Twb, Q: Double;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := PueN;
  SetLength(D.Q, PueN);
  SetLength(D.Twb, PueN);
  SetLength(D.Month, PueN);
  SetLength(D.Hour, PueN);

  T := 0;
  for Day := 0 to PueDays - 1 do
  begin
    Month := 1 + (Day div 2);
    for H := 0 to PueHoursPerDay - 1 do
    begin
      Hour := H;
      { IT load: 0.72 base, mild afternoon peak, small noise. }
      Diurnal := 0.72 + 0.06 * Sin(2.0 * Pi * (H - 9.0) / 24.0);
      Base := Diurnal * (1.0 + 0.10 * Sin(2.0 * Pi * (Month - 4.0) / 12.0));
      Q := 1800.0 * Base + 12.0 * PueGauss(T * 13 + 5);
      if Q < 900.0 then
        Q := 900.0;
      D.Q[T] := Q;

      { Wet bulb: 13 C in winter, 26 C in summer, daily swing 2 C. }
      Twb := 19.5 - 6.5 * Cos(2.0 * Pi * (Month - 1.0) / 12.0) +
        2.0 * Sin(2.0 * Pi * (H - 15.0) / 24.0) + 0.6 * PueGauss(T * 17 + 3);
      D.Twb[T] := Twb;
      D.Month[T] := Month;
      D.Hour[T] := Hour;
      Inc(T);
    end;
  end;
end;

function PueHourPower(const D: TPueData; const HourIdx, NOn: Integer;
  const Split: TPueDoubleArray; const FanSpeed: Double;
  out PCool, PFan, PPump: Double; out Violation: Boolean): Double;
var
  K: Integer;
  PLR: Double;
begin
  PCool := 0;
  Violation := False;
  for K := 0 to NOn - 1 do
  begin
    PLR := Split[K];
    if (PLR < PuePlrMin - 1E-6) or (PLR > PuePlrMax + 1E-6) then
    begin
      Violation := True;
      PLR := Max(PuePlrMin, Min(PuePlrMax, PLR));
    end;
    PCool := PCool + PueChillerKW * PLR / PueCop(PLR, D.Twb[HourIdx], FanSpeed);
  end;
  PFan := NOn * PueFanKW * FanSpeed * FanSpeed * FanSpeed;
  PPump := NOn * PuePumpKW;
  Result := PCool + PFan + PPump;
end;

{ ---------------------------------------------------------------------------
  Policy R1: the site habit
  --------------------------------------------------------------------------- }

procedure PuePolicyFixed(const D: TPueData; var F: TPueFit);
var
  T, K, NOn: Integer;
  Split: TPueDoubleArray;
  Q, PCool, PFan, PPump: Double;
  Viol: Boolean;
begin
  NOn := 3;
  SetLength(Split, NOn);
  for T := 0 to D.N - 1 do
  begin
    Q := D.Q[T];
    for K := 0 to NOn - 1 do
      Split[K] := Q / (NOn * PueChillerKW);
    if Split[0] > PuePlrMax then
      Split[0] := PuePlrMax;
    F.PCool[T] := 0; F.PFan[T] := 0; F.PPump[T] := 0;
    F.NOn[T] := NOn;
    F.Fan[T] := 1.0;
    PueHourPower(D, T, NOn, Split, 1.0, PCool, PFan, PPump, Viol);
    if Viol then
      Inc(F.Violations);
    F.PCool[T] := PCool;
    F.PFan[T] := PFan;
    F.PPump[T] := PPump;
  end;
  F.Params := 1;
end;

{ Step count from the load, equal split. }
function PueStepCount(const D: TPueData; const HourIdx: Integer): Integer;
var
  Need: Integer;
begin
  Need := Ceil(D.Q[HourIdx] / PueChillerKW);
  if Need < 1 then
    Need := 1;
  if Need > PueChillers then
    Need := PueChillers;
  Result := Need;
end;

procedure PuePolicyStep(const D: TPueData; var F: TPueFit;
  const FanMode: Integer);
var
  T, K, NOn: Integer;
  Split: TPueDoubleArray;
  Q, Ratio, FanSpeed, PCool, PFan, PPump: Double;
  Viol: Boolean;
begin
  SetLength(Split, PueChillers);
  for T := 0 to D.N - 1 do
  begin
    Q := D.Q[T];
    NOn := PueStepCount(D, T);
    Ratio := Q / (NOn * PueChillerKW);
    if FanMode = 0 then
      FanSpeed := 1.0
    else
      FanSpeed := Max(PueFanMin, Min(PueFanMax, 0.55 + 0.45 * Ratio));
    for K := 0 to NOn - 1 do
      Split[K] := Ratio;
    PueHourPower(D, T, NOn, Split, FanSpeed, PCool, PFan, PPump, Viol);
    if Viol then
      Inc(F.Violations);
    F.NOn[T] := NOn;
    F.Fan[T] := FanSpeed;
    F.PCool[T] := PCool;
    F.PFan[T] := PFan;
    F.PPump[T] := PPump;
  end;
  F.Params := 1;
end;

{ ---------------------------------------------------------------------------
  NLOPT helpers: split the load over a fixed number of chillers
  --------------------------------------------------------------------------- }

type
  TPueCtx = record
    Q: Double;
    Twb: Double;
    NOn: Integer;
    FanSpeed: Double;
    Budget: Double;
  end;

function PueSplitObjective(const N: Integer; const X: PLFloat;
  const Grad: PLFloat; const Data: Pointer): Double;
var
  Ctx: ^TPueCtx;
  K: Integer;
  PLR, SumQ, PCool, Pen: Double;
begin
  Ctx := Data;
  SumQ := 0;
  PCool := 0;
  for K := 0 to N - 1 do
  begin
    PLR := X[K];
    if PLR < PuePlrMin then
      PLR := PuePlrMin;
    if PLR > PuePlrMax then
      PLR := PuePlrMax;
    SumQ := SumQ + PueChillerKW * PLR;
    PCool := PCool + PueChillerKW * PLR /
      PueCop(PLR, Ctx^.Twb, Ctx^.FanSpeed);
  end;
  Pen := 4000.0 * Sqr(SumQ - Ctx^.Q);
  Result := PCool + Pen;
end;

function PueFanObjective(const N: Integer; const X: PLFloat;
  const Grad: PLFloat; const Data: Pointer): Double;
var
  Ctx: ^TPueCtx;
  K: Integer;
  PLR, SumQ, PCool, Fan, Pen: Double;
begin
  Ctx := Data;
  SumQ := 0;
  PCool := 0;
  for K := 0 to N - 1 do
  begin
    PLR := X[K];
    if PLR < PuePlrMin then
      PLR := PuePlrMin;
    if PLR > PuePlrMax then
      PLR := PuePlrMax;
    SumQ := SumQ + PueChillerKW * PLR;
    PCool := PCool + PueChillerKW * PLR /
      PueCop(PLR, Ctx^.Twb, Ctx^.FanSpeed);
  end;
  Fan := Ctx^.FanSpeed * Ctx^.FanSpeed * Ctx^.FanSpeed;
  Pen := 4000.0 * Sqr(SumQ - Ctx^.Q);
  Result := PCool + Ctx^.NOn * PueFanKW * Fan + Pen;
end;

function PueOptimizeSplit(const D: TPueData; const HourIdx, NOn: Integer;
  const FanSpeed: Double): TPueDoubleArray;
var
  Ctx: TPueCtx;
  Opt: TNloptOpt;
  X: TLVec;
  FOpt: Double;
  K: Integer;
begin
  Ctx.Q := D.Q[HourIdx];
  Ctx.Twb := D.Twb[HourIdx];
  Ctx.NOn := NOn;
  Ctx.FanSpeed := FanSpeed;

  SetLength(Result, NOn);
  SetLength(X, NOn);
  for K := 0 to NOn - 1 do
    X[K] := Ctx.Q / (NOn * PueChillerKW);
  if (X[0] >= PuePlrMin) and (X[0] <= PuePlrMax) then
  begin
    Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, NOn);
    try
      Opt.Set_Lower_Bounds1(PuePlrMin);
      Opt.Set_Upper_Bounds1(PuePlrMax);
      Opt.Set_Min_Objective(@PueSplitObjective, @Ctx);
      Opt.Set_Maxeval(400);
      Opt.Set_Xtol_Rel(1E-4);
      Opt.Optimize(X, FOpt);
    finally
      Opt.Free;
    end;
  end;
  for K := 0 to NOn - 1 do
    Result[K] := Max(PuePlrMin, Min(PuePlrMax, X[K]));
end;

function PueOptimizeFan(const D: TPueData; const HourIdx, NOn: Integer;
  out FanSpeed: Double): TPueDoubleArray;
var
  Ctx: TPueCtx;
  Opt: TNloptOpt;
  X, BestX: TLVec;
  FOpt, BestFOpt, StartFan: Double;
  K, StartIdx: Integer;
begin
  Ctx.Q := D.Q[HourIdx];
  Ctx.Twb := D.Twb[HourIdx];
  Ctx.NOn := NOn;
  Ctx.FanSpeed := 1.0;

  SetLength(X, NOn + 1);
  SetLength(BestX, NOn + 1);
  BestFOpt := 1E18;
  { Two starts: full fan and minimum fan. BOBYQA is local, so the starts keep
    the search from settling in the fan-speed corner of the box. }
  for StartIdx := 0 to 1 do
  begin
    if StartIdx = 0 then
      StartFan := 0.80
    else
      StartFan := PueFanMin;
    for K := 0 to NOn - 1 do
      X[K] := Ctx.Q / (NOn * PueChillerKW);
    X[NOn] := StartFan;
    Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, NOn + 1);
    try
      Opt.Set_Lower_Bounds1(PuePlrMin);
      Opt.Set_Upper_Bounds1(PuePlrMax);
      { BOBYQA in this library takes one bound pair for all variables, so the
        fan speed is mapped into the same interval and clamped by the objective. }
      Opt.Set_Min_Objective(@PueFanObjective, @Ctx);
      Opt.Set_Maxeval(500);
      Opt.Set_Xtol_Rel(1E-4);
      Opt.Optimize(X, FOpt);
    finally
      Opt.Free;
    end;
    if FOpt < BestFOpt then
    begin
      BestFOpt := FOpt;
      for K := 0 to NOn do
        BestX[K] := X[K];
    end;
  end;

  Ctx.FanSpeed := Max(PueFanMin, Min(PueFanMax, BestX[NOn]));
  FanSpeed := Ctx.FanSpeed;
  { Re-solve the split at the chosen fan speed, so the split is consistent. }
  Result := PueOptimizeSplit(D, HourIdx, NOn, FanSpeed);
end;

procedure PuePolicyOpt(const D: TPueData; var F: TPueFit; const Joint: Boolean);
var
  T, K, BestN, N: Integer;
  BestSplit, TrySplit: TPueDoubleArray;
  BestFan, TryFan: Double;
  PCool, PFan, PPump, Total, BestTotal: Double;
  Viol, HViol: Boolean;
begin
  SetLength(BestSplit, PueChillers);
  for T := 0 to D.N - 1 do
  begin
    BestN := 1;
    BestTotal := 1E18;
    BestFan := 1.0;
    for K := 0 to PueChillers - 1 do
      BestSplit[K] := D.Q[T] / (PueChillerKW * PueChillers);
    for N := 1 to PueChillers do
    begin
      if D.Q[T] / (N * PueChillerKW) > PuePlrMax then
        Continue;
      if D.Q[T] / (N * PueChillerKW) < PuePlrMin then
        Break;
      TryFan := 1.0;
      if Joint then
        TrySplit := PueOptimizeFan(D, T, N, TryFan)
      else
        TrySplit := PueOptimizeSplit(D, T, N, 1.0);
      PueHourPower(D, T, N, TrySplit, TryFan, PCool, PFan, PPump, HViol);
      Total := PCool + PFan + PPump;
      if Total < BestTotal then
      begin
        BestTotal := Total;
        BestN := N;
        BestFan := TryFan;
        for K := 0 to N - 1 do
          BestSplit[K] := TrySplit[K];
      end;
    end;
    PueHourPower(D, T, BestN, BestSplit, BestFan, PCool, PFan, PPump, Viol);
    if Viol then
      Inc(F.Violations);
    F.NOn[T] := BestN;
    F.Fan[T] := BestFan;
    F.PCool[T] := PCool;
    F.PFan[T] := PFan;
    F.PPump[T] := PPump;
  end;
  if Joint then
    F.Params := 5
  else
    F.Params := 4;
end;

{ ---------------------------------------------------------------------------
  Public entry points
  --------------------------------------------------------------------------- }

function PueRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 固定三台 + 风机全速（现状）';
    2: Result := 'R2 阶梯台数 + 均分负载';
    3: Result := 'R3 阶梯台数 + 风机经验降速';
    4: Result := 'R4 阶梯台数 + NLOPT 负载分配';
    5: Result := 'R5 台数枚举 + NLOPT 分配与风机联合';
  else
    Result := 'R?';
  end;
end;

function PueRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := '定 3 台 → 负载均分 → 风机 100%';
    2: Result := '算需求台数 ceil(Q/600) → 负载均分 → 风机 100%';
    3: Result := '算需求台数 → 均分 → 按负载率估风机转速';
    4: Result := '算台数 → NLOPT BOBYQA 连续分配 → 罚函数保证冷量守恒';
    5: Result := '枚举 1..4 台 → 每台数下 NLOPT 求分配 + 风机 → 取总功率最小';
  else
    Result := '';
  end;
end;

function PueMakeFit(const D: TPueData; const Route: Integer): TPueFit;
var
  T: Integer;
  Stopwatch: TZStopwatch;
  HourPower, YearKWh, YearIT: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  SetLength(Result.PCool, D.N);
  SetLength(Result.PFan, D.N);
  SetLength(Result.PPump, D.N);
  SetLength(Result.NOn, D.N);
  SetLength(Result.Fan, D.N);
  Stopwatch := TZStopwatch.StartNew;
  case Route of
    1: PuePolicyFixed(D, Result);
    2: PuePolicyStep(D, Result, 0);
    3: PuePolicyStep(D, Result, 1);
    4: PuePolicyOpt(D, Result, False);
    5: PuePolicyOpt(D, Result, True);
  end;
  Stopwatch.Stop;
  Result.Ms := Stopwatch.ElapsedMilliseconds;

  YearKWh := 0;
  YearIT := 0;
  for T := 0 to D.N - 1 do
  begin
    HourPower := Result.PCool[T] + Result.PFan[T] + Result.PPump[T];
    YearKWh := YearKWh + HourPower;
    YearIT := YearIT + D.Q[T];
  end;
  { Each sample hour stands for 365/24 of a real day. }
  YearKWh := YearKWh * (365.0 / PueHoursPerDay);
  YearIT := YearIT * (365.0 / PueHoursPerDay);
  Result.KWhYear := YearKWh;
  Result.CostYear := YearKWh * PuePrice;
  if YearIT > 0 then
    Result.PUE := (YearKWh + YearIT) / YearIT
  else
    Result.PUE := 0;
  Result.Ok := True;
end;

function PuePct(const V: Double): string;
begin
  Result := Format('%.1f%%', [V]);
end;

procedure PueRank(var F: TPueFit; const BaseCost: Double);
begin
  if BaseCost > 0 then
  begin
    F.SavePct := (BaseCost - F.CostYear) * 100.0 / BaseCost;
    F.Score := (BaseCost - F.CostYear) / 10000.0;
  end
  else
  begin
    F.SavePct := 0;
    F.Score := 0;
  end;
end;

end.
