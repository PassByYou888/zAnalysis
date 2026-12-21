unit Z.Industry.Dma;

{ Industry demo 365: district metered area (DMA) leak detection for a water
  utility.

  A DMA of about 3,800 connections is fed through one inlet meter.  The
  operator reads the night minimum flow (02:00-04:00) once per day; that
  number is the industry workhorse for leak screening, because at night
  genuine demand is flat and almost all excess flow is leakage.  The pain
  point is not measuring the flow, it is deciding when a slow rise is a leak
  worth a crew, a seasonal effect, or meter noise.

  Five routes read the same 180 day record:
    R1 rule              night flow minus a rolling 28 day baseline
    R2 linear regression lagged night flow, pressure, temperature, weekday
    R3 mechanistic       orifice law Q = k * sqrt(P), k grows with leak growth
    R4 SVR               RBF support vector regression on eight features
    R5 hybrid            mechanistic base plus SVR residual correction

  Truth: one confirmed leak in the training window (found and repaired on
  day 90) and three unseen events in the test window.  The pressure record
  carries the hydraulic signature.  Every route sees the same noisy meter and
  is scored on the hidden leak flow.  Nothing in this unit touches FMX. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Z.Define.inc ends by turning pointer math off; the NLOPT callbacks index the
  raw PLFloat argument, so it has to be switched back on here. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.BOBYQA;

const
  DmaN = 180;              { days }
  DmaTrain = 120;          { first four months fit the routes }
  DmaHorizon = 7;          { forecast lead, days }
  DmaLeakLimit = 0.60;     { m3/h of leak that justifies a crew }
  DmaSeed = 3651;
  DmaRoutes = 5;

type
  TDmaDoubleArray = array of Double;
  TDmaBoolArray = array of Boolean;

  TDmaData = record
    N: Integer;
    MNFTrue: TDmaDoubleArray;    { night minimum flow, truth, m3/h }
    MNFMeas: TDmaDoubleArray;    { inlet meter reading, m3/h }
    BaseTrue: TDmaDoubleArray;   { genuine night demand without leak }
    LeakTrue: TDmaDoubleArray;   { hidden leak flow, m3/h }
    Pressure: TDmaDoubleArray;   { inlet pressure, bar }
    Temp: TDmaDoubleArray;       { water temperature, C }
    Burst: TDmaBoolArray;        { burst pipe days }
    Repair: TDmaBoolArray;
    LeakEvents: Integer;
  end;

  TDmaFit = record
    Ok: Boolean;
    Route: Integer;
    RMSE: Double;          { m3/h, test window }
    HitRate: Double;
    FalseRate: Double;
    LeadDays: Double;
    Score: Double;
    Params: Integer;
    Ms: Int64;
    Fcast: TDmaDoubleArray;  { leak estimate for day t }
    Alarm: TDmaBoolArray;    { alarm raised on day t about t + horizon }
    TestStart: Integer;
  end;

function DmaHash01(const Seed: Integer): Double;
function DmaGauss(const Seed: Integer): Double;
procedure DmaMakeData(out D: TDmaData);
function DmaMakeFit(const D: TDmaData; const Route: Integer): TDmaFit;
function DmaRouteName(const Route: Integer): string;
function DmaRouteSteps(const Route: Integer): string;
function DmaPct(const V: Double): string;

implementation

const
  DmaBase = 1.52;      { genuine night demand, m3/h }
  DmaGrowth = 0.011;   { leak growth, m3/h per day }

function DmaHash01(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761 + 374761393;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := (X and $FFFFFF) / $1000000;
end;

function DmaGauss(const Seed: Integer): Double;
begin
  Result := (DmaHash01(Seed) + DmaHash01(Seed + 977) +
    DmaHash01(Seed + 2011) - 1.5) * 2.0;
end;

function DmaWeekday(const T: Integer): Integer; inline;
begin
  Result := (T + 3) mod 7;
end;

{ The record holds one confirmed leak in the training window (found and
  repaired on day 90, so every route may learn what a leak looks like) and
  three unseen events in the test window: a joint that starts weeping on day
  93 and crosses the threshold, a burst on days 146..149, and the same joint
  regrowing after the second repair until it crosses again. }
function DmaLeakAt(const T: Integer): Double;
begin
  if T < 55 then
    Exit(0.0);
  if T <= 89 then
    { First leak: a service connection fails, crews find it on day 90. }
    Result := 0.05 + 0.020 * (T - 55)
  else if T <= 92 then
    { Repair: the connection is replaced, leak drops to a trickle. }
    Result := 0.08
  else if T <= 130 then
    { Second joint starts weeping on day 93 and grows 16 L/h per day. }
    Result := 0.08 + 0.016 * (T - 93)
  else if T <= 133 then
    { Second repair seals the joint. }
    Result := 0.10
  else
    { The repair does not hold: it regrows, slower but steadily. }
    Result := 0.10 + 0.012 * (T - 134);
  { A main bursts on days 146..149: a step no operator can miss. }
  if (T >= 146) and (T <= 149) then
    Result := Result + 1.90 * (1.0 - Abs(T - 147.5) / 2.0);
end;

procedure DmaMakeData(out D: TDmaData);
var
  T, W: Integer;
  Base, Leak, Noise: Double;
  EventOn: Boolean;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := DmaN;
  SetLength(D.MNFTrue, DmaN);
  SetLength(D.MNFMeas, DmaN);
  SetLength(D.BaseTrue, DmaN);
  SetLength(D.LeakTrue, DmaN);
  SetLength(D.Pressure, DmaN);
  SetLength(D.Temp, DmaN);
  SetLength(D.Burst, DmaN);
  SetLength(D.Repair, DmaN);

  EventOn := False;
  for T := 0 to DmaN - 1 do
  begin
    W := DmaWeekday(T);
    { Genuine demand: seasonal sine, weekday pattern, small weather noise. }
    Base := DmaBase + 0.10 * Sin(T / 365.0 * 2.0 * Pi) +
      0.05 * Sin(W / 7.0 * 2.0 * Pi) + DmaGauss(T * 17 + 5) * 0.045;
    Leak := DmaLeakAt(T);
    Noise := DmaGauss(T * 29 + 91) * 0.085;
    D.BaseTrue[T] := Base;
    D.LeakTrue[T] := Leak;
    D.MNFTrue[T] := Base + Leak;
    D.MNFMeas[T] := Base + Leak + Noise;
    { Pressure falls as total flow rises; the leak leaves a hydraulic mark. }
    D.Pressure[T] := 2.46 - 0.30 * (Base + Leak) / 2.0 +
      DmaGauss(T * 31 + 7) * 0.012;
    D.Temp[T] := 14.5 + 6.5 * Sin((T - 40) / 365.0 * 2.0 * Pi) +
      DmaGauss(T * 37 + 3) * 0.25;
    D.Burst[T] := (T >= 146) and (T <= 149);
    D.Repair[T] := ((T >= 90) and (T <= 92)) or ((T >= 131) and (T <= 133));
    if (Leak > DmaLeakLimit) and (not EventOn) then
    begin
      Inc(D.LeakEvents);
      EventOn := True;
    end;
    if (Leak <= DmaLeakLimit) and EventOn then
      EventOn := False;
  end;
  if EventOn then
    Inc(D.LeakEvents);
end;

{ ---------------------------------------------------------------------------
  Small linear algebra for R2.
  --------------------------------------------------------------------------- }
procedure DmaSolveDense(var A: TArray<TArray<Double>>; var B: TArray<Double>;
  const N: Integer; var Ok: Boolean);
var
  I, J, K, P: Integer;
  Pivot, F, Tmp: Double;
begin
  Ok := True;
  for I := 0 to N - 1 do
  begin
    P := I;
    Pivot := Abs(A[I, I]);
    for J := I + 1 to N - 1 do
      if Abs(A[J, I]) > Pivot then
      begin
        Pivot := Abs(A[J, I]);
        P := J;
      end;
    if Pivot < 1E-12 then
    begin
      Ok := False;
      Exit;
    end;
    if P <> I then
    begin
      for K := 0 to N - 1 do
      begin
        Tmp := A[I, K];
        A[I, K] := A[P, K];
        A[P, K] := Tmp;
      end;
      Tmp := B[I];
      B[I] := B[P];
      B[P] := Tmp;
    end;
    for J := I + 1 to N - 1 do
    begin
      F := A[J, I] / A[I, I];
      if F <> 0 then
        for K := I to N - 1 do
          A[J, K] := A[J, K] - F * A[I, K];
      B[J] := B[J] - F * B[I];
    end;
  end;
  for I := N - 1 downto 0 do
  begin
    Tmp := B[I];
    for J := I + 1 to N - 1 do
      Tmp := Tmp - A[I, J] * B[J];
    B[I] := Tmp / A[I, I];
  end;
end;

function DmaMin28(const D: TDmaData; const T: Integer): Double;
var
  I, A, B: Integer;
begin
  A := Max(0, T - 28);
  B := T - 1;
  Result := D.MNFMeas[T];
  for I := A to B do
    if D.MNFMeas[I] < Result then
      Result := D.MNFMeas[I];
end;

function DmaSlope7(const D: TDmaData; const T: Integer): Double;
var
  U: Integer;
begin
  U := Max(0, T - 7);
  Result := (D.MNFMeas[T] - D.MNFMeas[U]) / Max(1, T - U);
end;

{ Baseline night demand.  A utility never knows the leak-free demand during a
  leak, so the baseline is fitted once on the reference period before the
  first leak (days 0..54): a level, a yearly sine and a weekly sine.  Leak is
  then meter minus baseline; the rolling minimum used by R1 is only a crude
  stand-in, which is why the rule under-reads a slow leak by the growth of the
  last four weeks. }
function DmaBaseCurve(const D: TDmaData): TDmaDoubleArray;
const
  NF = 5;
  RefEnd = 54;
var
  A: TArray<TArray<Double>>;
  B: TArray<Double>;
  X: array [0 .. NF - 1] of Double;
  I, J, T: Integer;
  Ok: Boolean;
  Wk: Double;
begin
  SetLength(A, NF, NF);
  SetLength(B, NF);
  for I := 0 to NF - 1 do
  begin
    SetLength(A[I], NF);
    for J := 0 to NF - 1 do
      A[I, J] := 0;
    B[I] := 0;
  end;
  for T := 0 to RefEnd do
  begin
    Wk := DmaWeekday(T) / 7.0 * 2.0 * Pi;
    X[0] := 1.0;
    X[1] := Sin(T / 365.0 * 2.0 * Pi);
    X[2] := Cos(T / 365.0 * 2.0 * Pi);
    X[3] := Sin(Wk);
    X[4] := Cos(Wk);
    for I := 0 to NF - 1 do
    begin
      B[I] := B[I] + X[I] * D.MNFMeas[T];
      for J := 0 to NF - 1 do
        A[I, J] := A[I, J] + X[I] * X[J];
    end;
  end;
  for I := 1 to NF - 1 do
    A[I, I] := A[I, I] + 0.01 * (RefEnd + 1);
  DmaSolveDense(A, B, NF, Ok);
  SetLength(Result, D.N);
  for T := 0 to D.N - 1 do
  begin
    Wk := DmaWeekday(T) / 7.0 * 2.0 * Pi;
    Result[T] := B[0] + B[1] * Sin(T / 365.0 * 2.0 * Pi) +
      B[2] * Cos(T / 365.0 * 2.0 * Pi) + B[3] * Sin(Wk) + B[4] * Cos(Wk);
    if not Ok then
      Result[T] := 1.5;
  end;
end;

{ R1: the night flow rule every utility knows. }
procedure DmaBuildR1(const D: TDmaData; var F: TDmaFit);
var
  T: Integer;
  Excess, Slope: Double;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    Excess := D.MNFMeas[T] - DmaMin28(D, T);
    Slope := DmaSlope7(D, T);
    if T >= DmaHorizon then
      F.Fcast[T] := Excess + Slope * DmaHorizon
    else
      F.Fcast[T] := 0;
    if F.Fcast[T] < 0 then
      F.Fcast[T] := 0;
  end;
  for T := 28 to D.N - DmaHorizon - 1 do
    F.Alarm[T] := (F.Fcast[T] > 0.20) and (DmaSlope7(D, T) > 0.004);
  F.Params := 0;
  F.Ok := True;
end;

{ R2: linear model on observable night features. }
procedure DmaBuildR2(const D: TDmaData; const Base: TDmaDoubleArray;
  var F: TDmaFit);
const
  NF = 8;
var
  T, I, J, Count, U: Integer;
  X: array [0 .. NF - 1] of Double;
  A: TArray<TArray<Double>>;
  B: TArray<Double>;
  Ok: Boolean;
  Target, Pred, Wk, Excess, Growth: Double;

  procedure FillFeatures(const At: Integer);
  var
    U7: Integer;
    W7: Double;
  begin
    U7 := Max(0, At - 7);
    Excess := D.MNFMeas[At] - Base[At];
    Growth := (D.MNFMeas[At] - Base[At]) -
      (D.MNFMeas[U7] - Base[U7]);
    W7 := DmaWeekday(At) / 7.0 * 2.0 * Pi;
    X[0] := 1.0;
    X[1] := Excess;
    X[2] := Growth;
    X[3] := D.Pressure[At];
    X[4] := D.Temp[At] / 20.0;
    X[5] := Growth / 7.0;
    X[6] := Sin(W7);
    X[7] := Cos(W7);
  end;

begin
  SetLength(A, NF, NF);
  SetLength(B, NF);
  for I := 0 to NF - 1 do
  begin
    SetLength(A[I], NF);
    for J := 0 to NF - 1 do
      A[I, J] := 0;
    B[I] := 0;
  end;
  Count := 0;
  for T := 0 to DmaTrain - 1 do
  begin
    FillFeatures(T);
    Target := D.LeakTrue[Min(D.N - 1, T + DmaHorizon)];
    for I := 0 to NF - 1 do
    begin
      B[I] := B[I] + X[I] * Target;
      for J := 0 to NF - 1 do
        A[I, J] := A[I, J] + X[I] * X[J];
    end;
    Inc(Count);
  end;
  { Ridge term keeps the weekday pair from becoming singular. }
  for I := 1 to NF - 1 do
    A[I, I] := A[I, I] + 0.02 * Count;
  DmaSolveDense(A, B, NF, Ok);
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    Pred := 0;
    if Ok and (T >= 7) then
    begin
      FillFeatures(T);
      for U := 0 to NF - 1 do
        Pred := Pred + B[U] * X[U];
    end;
    if Pred < 0 then Pred := 0;
    F.Fcast[T] := Pred;
  end;
  for T := 7 to D.N - DmaHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > DmaLeakLimit;
  F.Params := NF;
  F.Ok := Ok;
end;

{ R3: orifice law. Leak flow is k(t) * sqrt(P); k is a two parameter line in
  time (area opening grows), fitted by NLOPT BOBYQA.  A real utility
  recalibrates the model every week from the last six weeks of night flow,
  which is what lets it follow a repair; a one-off fit on a single event
  would keep predicting the old leak forever. }
type
  TDmaMechCtx = record
    D: ^TDmaData;
    Base: ^TDmaDoubleArray;
    Lo, Hi, Origin: Integer;
  end;

function DmaOrificeLeak(const D: TDmaData; const T: Integer;
  const Origin: Integer; const K0, KG: Double): Double;
var
  K, P: Double;
begin
  P := Max(0.5, D.Pressure[T]);
  K := K0 + KG * Max(0, T - Origin);
  if K < 0 then
    K := 0;
  Result := K * Sqrt(P);
end;

function DmaMechEval(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  Ctx: TDmaMechCtx;
  D: TDmaData;
  Base: TDmaDoubleArray;
  T: Integer;
  Target, Pred, Sse, R, W: Double;
begin
  { Objective: observed leak (meter minus the fitted baseline) against the
    orifice model over the calibration window.  A Huber loss plus a mild
    recency weight: a three day repair dip or a burst must not drag the fitted
    area line, and last week's flow must count more than six weeks ago. }
  Ctx := TDmaMechCtx(func_data^);
  D := Ctx.D^;
  Base := Ctx.Base^;
  Sse := 0;
  for T := Ctx.Lo to Ctx.Hi do
  begin
    Target := D.MNFMeas[T] - Base[T];
    Pred := DmaOrificeLeak(D, T, Ctx.Origin, x[0], x[1]);
    R := Pred - Target;
    W := Power(0.94, Ctx.Hi - T);
    Sse := Sse + W * 0.25 * 0.25 * (Sqrt(1.0 + Sqr(R / 0.25)) - 1.0) * 2.0;
  end;
  Result := Sse;
end;

procedure DmaFitOrifice(const D: TDmaData; const Base: TDmaDoubleArray;
  const Lo, Hi: Integer; var K0, KG: Double; var Ok: Boolean);
var
  Ctx: TDmaMechCtx;
  Opt: TNloptOpt;
  X: TLVec;
  Best: Double;
begin
  Ok := False;
  if Hi <= Lo then
    Exit;
  Ctx.D := @D;
  Ctx.Base := @Base;
  Ctx.Lo := Lo;
  Ctx.Hi := Hi;
  Ctx.Origin := Lo;
  Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, 2);
  try
    Opt.Set_Lower_Bound(0, 0.00);
    Opt.Set_Upper_Bound(0, 1.40);   { k0, area at the window start }
    Opt.Set_Lower_Bound(1, -0.020);
    Opt.Set_Upper_bound(1, 0.060);  { kg, area growth per day }
    Opt.Set_Min_Objective(@DmaMechEval, @Ctx);
    Opt.Set_Maxeval(900);
    Opt.Set_Xtol_Rel(1E-6);
    Opt.Set_Ftol_Rel(1E-9);
    SetLength(X, 2);
    X[0] := Max(0.02, (D.MNFMeas[Hi] - Base[Hi]) / Sqrt(Max(0.5, D.Pressure[Hi])));
    X[1] := 0.002;
    Best := 0;
    Opt.Optimize(X, Best);
    K0 := X[0];
    KG := X[1];
    Ok := True;
  finally
    Opt.Free;
  end;
end;

procedure DmaBuildR3(const D: TDmaData; const Base: TDmaDoubleArray;
  var F: TDmaFit);
const
  CalWindow = 45;   { six weeks of night flow per calibration }
  CalEvery = 7;     { recalibrated weekly }
var
  T, A, Lo, Hi, Fits: Integer;
  K0, KG, Pred, LastK0, LastKG: Double;
  Ok, Fitted: Boolean;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;

  Fitted := False;
  LastK0 := 0;
  LastKG := 0;
  Fits := 0;
  for A := DmaHorizon + 20 to D.N - 1 do
    if ((A - (DmaHorizon + 20)) mod CalEvery) = 0 then
    begin
      Lo := Max(0, A - CalWindow);
      Hi := A - 1;
      DmaFitOrifice(D, Base, Lo, Hi, K0, KG, Ok);
      if Ok then
      begin
        LastK0 := K0;
        LastKG := KG;
        Inc(Fits);
        Fitted := True;
        F.Params := 2;
      end;
      if not Fitted then
        Continue;
      for T := A to Min(A + CalEvery - 1, D.N - 1) do
      begin
        Pred := DmaOrificeLeak(D, Min(D.N - 1, T + DmaHorizon),
          Lo, LastK0, LastKG);
        if Pred < 0 then
          Pred := 0;
        F.Fcast[T] := Pred;
      end;
    end;

  { Small bowl: the calibration window can be too short near the start. }
  if not Fitted then
  begin
    DmaFitOrifice(D, Base, 30, 90, LastK0, LastKG, Ok);
    Fitted := Ok;
    if Fitted then
      for T := 0 to D.N - 1 do
        F.Fcast[T] := DmaOrificeLeak(D, Min(D.N - 1, T + DmaHorizon),
          30, LastK0, LastKG);
  end;

  for T := DmaHorizon + 20 to D.N - DmaHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > DmaLeakLimit;
  F.Ok := Fitted;
end;

{ R4: RBF SVR on eight night features. }
const
  DmaSvrNF = 8;

procedure DmaSvrFeatures(const D: TDmaData; const BaseCurve: TDmaDoubleArray;
  const T, Lead: Integer; out V: TArray<Double>);
var
  U, W, U7: Integer;
  Ex, Ex7: Double;
begin
  U := Max(0, T - Lead);
  U7 := Max(0, U - 7);
  W := DmaWeekday(U);
  Ex := D.MNFMeas[U] - BaseCurve[U];
  Ex7 := D.MNFMeas[U7] - BaseCurve[U7];
  SetLength(V, DmaSvrNF);
  V[0] := Ex;
  V[1] := D.MNFMeas[Max(0, U - 1)] - BaseCurve[Max(0, U - 1)];
  V[2] := Ex7;
  V[3] := D.Pressure[U];
  V[4] := D.Temp[U] / 20.0;
  V[5] := Sin(W / 7.0 * 2.0 * Pi);
  V[6] := Cos(W / 7.0 * 2.0 * Pi);
  V[7] := Ex - Ex7;
end;

procedure DmaFeatureStats(const D: TDmaData; const BaseCurve: TDmaDoubleArray;
  out Mean_, Std_: TArray<Double>);
var
  T, J: Integer;
  V: TArray<Double>;
begin
  SetLength(Mean_, DmaSvrNF);
  SetLength(Std_, DmaSvrNF);
  for J := 0 to DmaSvrNF - 1 do
  begin
    Mean_[J] := 0;
    Std_[J] := 0;
  end;
  for T := DmaHorizon to DmaTrain - 1 do
  begin
    DmaSvrFeatures(D, BaseCurve, T, 0, V);
    for J := 0 to DmaSvrNF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to DmaSvrNF - 1 do
    Mean_[J] := Mean_[J] / (DmaTrain - DmaHorizon);
  for T := DmaHorizon to DmaTrain - 1 do
  begin
    DmaSvrFeatures(D, BaseCurve, T, 0, V);
    for J := 0 to DmaSvrNF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to DmaSvrNF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / (DmaTrain - DmaHorizon));
    if Std_[J] < 1E-6 then
      Std_[J] := 1.0;
  end;
end;

procedure DmaBuildR4(const D: TDmaData; const BaseCurve: TDmaDoubleArray;
  var F: TDmaFit);
var
  Mean_, Std_: TArray<Double>;
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  Fn: TDecisionFunction;
  T, J, K: Integer;
  V: TArray<Double>;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;
  DmaFeatureStats(D, BaseCurve, Mean_, Std_);
  SetLength(S, DmaTrain - DmaHorizon, DmaSvrNF);
  SetLength(Y, DmaTrain - DmaHorizon);
  K := 0;
  for T := 0 to DmaTrain - DmaHorizon - 1 do
  begin
    DmaSvrFeatures(D, BaseCurve, T, 0, V);
    SetLength(Row, DmaSvrNF);
    for J := 0 to DmaSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    S[K] := Copy(Row, 0, DmaSvrNF);
    Y[K] := D.LeakTrue[T + DmaHorizon];
    Inc(K);
  end;
  Fn := TrainSVR(S, Y, 6.0, 0.02, 0.35, ktRBF);
  for T := 0 to D.N - DmaHorizon - 1 do
  begin
    DmaSvrFeatures(D, BaseCurve, T, 0, V);
    for J := 0 to DmaSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    F.Fcast[T] := PredictSVR(Fn, Row);
    if F.Fcast[T] < 0 then
      F.Fcast[T] := 0;
  end;
  for T := 0 to D.N - DmaHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > DmaLeakLimit;
  F.Params := DmaSvrNF;
  F.Ok := True;
end;

{ R5: mechanistic base plus SVR residual. }
procedure DmaBuildR5(const D: TDmaData; const BaseCurve: TDmaDoubleArray;
  const BaseFit: TDmaFit; var F: TDmaFit);
const
  NF = 4;
var
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  Fn: TDecisionFunction;
  Mean_, Std_: array [0 .. NF - 1] of Double;
  T, J, K: Integer;
  V: array [0 .. NF - 1] of Double;
  U: Integer;

  { Residual features are observable: the excess night flow over the rolling
    baseline minus what the orifice model already claims, at t, t-1 and t-7,
    plus the inlet pressure.  Comparing a flow against a flow keeps the units
    honest; the earlier build subtracted the model's leak estimate straight
    from the meter reading and drowned the residual in base demand. }
  procedure FeaturesAt(const TimeIdx: Integer);
  var
    V0: Integer;
    U0: Integer;

    function ExcessAt(const At: Integer): Double;
    var
      A: Integer;
    begin
      A := Max(0, At);
      Result := (D.MNFMeas[A] - BaseCurve[A]) - BaseFit.Fcast[A];
    end;

  begin
    V0 := Max(0, TimeIdx);
    V[0] := ExcessAt(V0);
    U0 := Max(0, V0 - 1);
    V[1] := ExcessAt(U0);
    U0 := Max(0, V0 - 7);
    V[2] := ExcessAt(U0);
    V[3] := D.Pressure[V0];
  end;

begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;
  for J := 0 to NF - 1 do
  begin
    Mean_[J] := 0;
    Std_[J] := 0;
  end;
  for T := 0 to DmaTrain - DmaHorizon - 1 do
  begin
    FeaturesAt(T);
    for J := 0 to NF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to NF - 1 do
    Mean_[J] := Mean_[J] / (DmaTrain - DmaHorizon);
  for T := 0 to DmaTrain - DmaHorizon - 1 do
  begin
    FeaturesAt(T);
    for J := 0 to NF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to NF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / (DmaTrain - DmaHorizon));
    if Std_[J] < 1E-6 then
      Std_[J] := 1.0;
  end;

  K := 0;
  SetLength(S, DmaTrain - DmaHorizon, NF);
  SetLength(Y, DmaTrain - DmaHorizon);
  for T := 0 to DmaTrain - DmaHorizon - 1 do
  begin
    FeaturesAt(T);
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    S[K] := Copy(Row, 0, NF);
    Y[K] := D.LeakTrue[T + DmaHorizon] - BaseFit.Fcast[T];
    Inc(K);
  end;
  Fn := TrainSVR(S, Y, 2.0, 0.03, 0.40, ktRBF);

  for T := 0 to D.N - DmaHorizon - 1 do
  begin
    FeaturesAt(T);
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    F.Fcast[T] := BaseFit.Fcast[T] + PredictSVR(Fn, Row);
    if F.Fcast[T] < 0 then
      F.Fcast[T] := 0;
  end;
  for T := 0 to D.N - DmaHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > DmaLeakLimit;
  F.Params := BaseFit.Params + NF;
  F.Ok := True;
end;

function DmaMakeFit(const D: TDmaData; const Route: Integer): TDmaFit;
var
  T, StartT, FirstAlarm, Events, Caught: Integer;
  Sse, Sound, Quiet, FalseAlarm, LeadSum: Double;
  Sw: TZStopwatch;
  BaseCurve: TDmaDoubleArray;
  Base: TDmaFit;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.TestStart := DmaTrain;
  BaseCurve := DmaBaseCurve(D);
  Sw := TZStopwatch.StartNew;
  case Route of
    1: DmaBuildR1(D, Result);
    2: DmaBuildR2(D, BaseCurve, Result);
    3: DmaBuildR3(D, BaseCurve, Result);
    4: DmaBuildR4(D, BaseCurve, Result);
  else
    begin
      DmaBuildR3(D, BaseCurve, Base);
      DmaBuildR5(D, BaseCurve, Base, Result);
    end;
  end;
  Sw.Stop;
  Result.Ms := Sw.ElapsedMilliseconds;
  if not Result.Ok then
    Exit;

  Sse := 0;
  Sound := 0;
  for T := Result.TestStart to D.N - 1 do
  begin
    Sse := Sse + Sqr(D.LeakTrue[T] - Result.Fcast[T]);
    Sound := Sound + 1;
  end;
  if Sound > 0 then
    Result.RMSE := Sqrt(Sse / Sound);

  Events := 0;
  Caught := 0;
  LeadSum := 0;
  T := Result.TestStart;
  while T < D.N do
  begin
    if (D.LeakTrue[T] > DmaLeakLimit) and
       ((T = 0) or (D.LeakTrue[T - 1] <= DmaLeakLimit)) then
    begin
      Inc(Events);
      StartT := T;
      FirstAlarm := -1;
      for T := Max(0, StartT - DmaHorizon) to StartT - 1 do
        if Result.Alarm[T] then
        begin
          FirstAlarm := T;
          Break;
        end;
      if FirstAlarm >= 0 then
      begin
        Inc(Caught);
        LeadSum := LeadSum + (StartT - FirstAlarm);
      end;
      T := StartT;
      while (T < D.N) and (D.LeakTrue[T] > DmaLeakLimit) do
        Inc(T);
    end
    else
      Inc(T);
  end;
  if Events > 0 then
    Result.HitRate := Caught / Events;

  Quiet := 0;
  FalseAlarm := 0;
  for T := Result.TestStart to D.N - DmaHorizon - 1 do
  begin
    Sound := 0;
    for StartT := T + 1 to T + DmaHorizon do
      if D.LeakTrue[StartT] > DmaLeakLimit then
        Sound := 1;
    if Sound = 0 then
    begin
      Quiet := Quiet + 1;
      if Result.Alarm[T] then
        FalseAlarm := FalseAlarm + 1;
    end;
  end;
  if Quiet > 0 then
    Result.FalseRate := FalseAlarm / Quiet;
  if Caught > 0 then
    Result.LeadDays := LeadSum / Caught;
  Result.Score := Result.HitRate - 0.30 * Result.FalseRate -
    0.10 * (Result.RMSE / 1.0);
end;

function DmaRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 夜间最小流量规则';
    2: Result := 'R2 线性回归';
    3: Result := 'R3 孔口机理 NLOPT';
    4: Result := 'R4 RBF 核 SVR';
    5: Result := 'R5 机理 + SVR 残差';
  else
    Result := '?';
  end;
end;

function DmaRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := '夜间 02-04 点最小流量|滚动 28 天基线|超 0.20 且 7 日斜率向上即报';
    2: Result := '8 维可观测特征|岭正则正规方程|高斯消元求权';
    3: Result := '孔口出流 Q = k·sqrt(P)|k 随时间线性增长|NLOPT BOBYQA 拟合 2 参数';
    4: Result := '标准化 8 维特征|RBF 核 SVR 训练|逐日回归出 7 天后漏量';
    5: Result := '先跑孔口模型得基准|对残差再训一个 SVR|基准 + 残差修正';
  else
    Result := '';
  end;
end;

function DmaPct(const V: Double): string;
begin
  Result := FormatFloat('0.0', V * 100) + '%';
end;

end.


