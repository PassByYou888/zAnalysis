unit Z.Industry.Coat;

{ Industry demo 366: lithium-ion electrode coating, areal density control.

  A coater runs a slurry onto aluminium foil at about 1 m/s and a beta gauge
  reads the dry areal density (mg/cm2) once per metre.  The spec window is
  +/-0.35 mg/cm2 around 12.60, roughly +/-2.8%.  The pain point is that the
  gauge reads the past: by the time the reading is out of spec, 30 m of
  electrode (and the matching cathode) are already scrap.  Every route is
  asked the same question - will this line leave the window in the next 30 m.

  Five routes read the same 600 m record:
    R1 rule              three point mean plus slope, the shift SPC habit
    R2 linear regression ridge regression on eight process signals
    R3 mechanistic       coat weight W = k * Q / v with a gap correction,
                         two parameters fitted by NLOPT BOBYQA
    R4 SVR               RBF support vector regression on the same signals
    R5 hybrid            mechanistic base plus SVR residual

  Truth: a pump that slows by 0.45 mg/cm2 (event A), a viscosity creep that
  pushes the coat heavy for 70 m (event B), a batch change that recovers, and
  a thin stripe from a die lip defect (event C).  One earlier pump event in
  the training window gives the learned routes real labels.

  Nothing in this unit touches FMX. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ The NLOPT callback indexes the raw PLFloat argument; Z.Define.inc leaves
  pointer math off, so switch it back on here. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.BOBYQA;

const
  CoatN = 600;            { metres of coating in the record }
  CoatTrain = 400;        { first 400 m fit the routes }
  CoatHorizon = 30;       { look-ahead, metres }
  CoatTarget = 12.60;     { mg/cm2 }
  CoatTol = 0.35;         { spec half width, mg/cm2 }
  CoatSeed = 3661;
  CoatRoutes = 5;

type
  TCoatDoubleArray = array of Double;
  TCoatBoolArray = array of Boolean;

  TCoatData = record
    N: Integer;
    ADTrue: TCoatDoubleArray;    { true dry areal density, mg/cm2 }
    ADMeas: TCoatDoubleArray;    { beta gauge reading }
    Speed: TCoatDoubleArray;     { line speed, m/s }
    Flow: TCoatDoubleArray;      { slurry flow, kg/h }
    Gap: TCoatDoubleArray;       { coating gap, mm }
    Visc: TCoatDoubleArray;      { slurry viscosity, mPa.s }
    Temp: TCoatDoubleArray;      { slurry temperature, C }
    Press: TCoatDoubleArray;     { pump pressure, bar }
    Defect: TCoatBoolArray;      { meter marked out of spec by QC }
  end;

  TCoatFit = record
    Ok: Boolean;
    Route: Integer;
    RMSE: Double;          { mg/cm2, test window }
    HitRate: Double;
    FalseRate: Double;
    LeadM: Double;         { mean lead, metres }
    Score: Double;
    Params: Integer;
    Ms: Int64;
    Fcast: TCoatDoubleArray;  { predicted |density - target| at t + horizon }
    Alarm: TCoatBoolArray;    { alarm raised at t about t + horizon }
    TestStart: Integer;
  end;

function CoatGauss(const Seed: Integer): Double;
procedure CoatMakeData(out D: TCoatData);
function CoatMakeFit(const D: TCoatData; const Route: Integer): TCoatFit;
function CoatRouteName(const Route: Integer): string;

implementation

{ --------------------------------------------------------------------------
  Truth
  -------------------------------------------------------------------------- }

function CoatGauss(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761 + 2246822519;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := ((X and $FFFFFF) / $1000000 - 0.5) * 3.4641;
end;

function CoatDev(const T: Integer): Double;
begin
  Result := 0.0;
  { Training event: pump B slows on 150..164, maintenance swaps it. }
  if (T >= 150) and (T <= 164) then
    Result := 0.50
  { Event A: the same failure mode recurs on 405..419. }
  else if (T >= 405) and (T <= 419) then
    Result := 0.45
  { Event B: viscosity creep from 430, coat runs heavy until the batch change. }
  else if (T >= 430) and (T <= 499) then
    Result := 0.0065 * (T - 430)
  { Batch change on 500..515 restores the coat. }
  else if (T >= 500) and (T <= 515) then
    Result := 0.0
  { Event C: a die lip defect lays a thin stripe on 530..533. }
  else if (T >= 530) and (T <= 533) then
    Result := -0.42 * (1.0 - Abs(T - 531.5) / 1.5);
end;

procedure CoatMakeData(out D: TCoatData);
var
  T: Integer;
  Base, Dev: Double;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := CoatN;
  SetLength(D.ADTrue, CoatN);
  SetLength(D.ADMeas, CoatN);
  SetLength(D.Speed, CoatN);
  SetLength(D.Flow, CoatN);
  SetLength(D.Gap, CoatN);
  SetLength(D.Visc, CoatN);
  SetLength(D.Temp, CoatN);
  SetLength(D.Press, CoatN);
  SetLength(D.Defect, CoatN);

  for T := 0 to CoatN - 1 do
  begin
    { Gap breathing at 95 m period, the classic coater signature. }
    Base := CoatTarget - 0.05 + 0.09 * Sin(T / 95.0 * 2.0 * Pi);
    Dev := CoatDev(T);
    D.ADTrue[T] := Base + Dev;
    D.ADMeas[T] := D.ADTrue[T] + CoatGauss(T * 13 + 7) * 0.05;

    D.Speed[T] := 1.00 + CoatGauss(T * 19 + 3) * 0.012;
    { Heavier coat means more slurry per metre; the pump pressure follows. }
    D.Flow[T] := 0.42 + Dev * 0.06 + CoatGauss(T * 23 + 11) * 0.004;
    D.Gap[T] := 0.55 + 0.010 * Sin(T / 95.0 * 2.0 * Pi) +
      CoatGauss(T * 29 + 5) * 0.0015;
    { Viscosity creeps with the same clock as event B. }
    if (T >= 430) and (T <= 499) then
      D.Visc[T] := 42.0 + 0.55 * (T - 430) + CoatGauss(T * 31 + 9) * 0.35
    else
      D.Visc[T] := 42.0 + CoatGauss(T * 31 + 9) * 0.35;
    D.Temp[T] := 38.0 + 0.6 * Sin(T / 140.0 * 2.0 * Pi) +
      CoatGauss(T * 37 + 1) * 0.15;
    D.Press[T] := 3.20 - 0.55 * Dev + CoatGauss(T * 41 + 17) * 0.02;
    D.Defect[T] := Abs(Dev) > CoatTol;
  end;
end;

{ --------------------------------------------------------------------------
  Small linear algebra (shared by R2 and the baseline)
  -------------------------------------------------------------------------- }

procedure CoatSolveDense(var A: TArray<TArray<Double>>; var B: TArray<Double>;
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

function CoatMean5(const D: TCoatData; const T: Integer): Double;
var
  I, A, B: Integer;
begin
  A := Max(0, T - 4);
  B := T;
  Result := 0;
  for I := A to B do
    Result := Result + D.ADMeas[I];
  Result := Result / (B - A + 1);
end;

{ R1: the shift habit.  Three point mean, extrapolate the local slope. }
procedure CoatBuildR1(const D: TCoatData; var F: TCoatFit);
var
  T, U: Integer;
  Dev, Slope, Pred: Double;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    U := Max(0, T - 5);
    Slope := (CoatMean5(D, T) - CoatMean5(D, U)) / Max(1, T - U);
    Pred := CoatMean5(D, T) + Slope * CoatHorizon;
    Dev := Abs(Pred - CoatTarget);
    F.Fcast[T] := Dev;
  end;
  for T := 5 to D.N - CoatHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > CoatTol;
  F.Params := 0;
  F.Ok := True;
end;

{ R2: ridge regression on eight process signals. }
procedure CoatBuildR2(const D: TCoatData; var F: TCoatFit);
const
  NF = 9;
var
  T, I, J, K, Count: Integer;
  X: array [0 .. NF - 1] of Double;
  A: TArray<TArray<Double>>;
  B: TArray<Double>;
  Ok: Boolean;
  Target, Pred: Double;

  procedure FillFeatures(const At: Integer);
  begin
    X[0] := 1.0;
    X[1] := D.ADMeas[At];
    X[2] := CoatMean5(D, At);
    X[3] := D.Flow[At];
    X[4] := D.Speed[At];
    X[5] := D.Gap[At];
    X[6] := D.Visc[At];
    X[7] := D.Temp[At];
    X[8] := D.Press[At];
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
  for T := 0 to CoatTrain - CoatHorizon - 1 do
  begin
    FillFeatures(T);
    Target := Abs(D.ADTrue[T + CoatHorizon] - CoatTarget);
    for I := 0 to NF - 1 do
    begin
      B[I] := B[I] + X[I] * Target;
      for J := 0 to NF - 1 do
        A[I, J] := A[I, J] + X[I] * X[J];
    end;
    Inc(Count);
  end;
  for I := 1 to NF - 1 do
    A[I, I] := A[I, I] + 0.02 * Count;
  CoatSolveDense(A, B, NF, Ok);

  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    Pred := 0;
    if Ok then
    begin
      FillFeatures(T);
      for K := 0 to NF - 1 do
        Pred := Pred + B[K] * X[K];
    end;
    if Pred < 0 then
      Pred := 0;
    F.Fcast[T] := Pred;
  end;
  for T := 0 to D.N - CoatHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > CoatTol;
  F.Params := NF;
  F.Ok := Ok;
end;

{ R3: mechanistic coat weight.  W = k * Q / v, corrected for the gap:
  W = k * Q / v * (1 + b * (gap - 0.55)).  Two parameters, NLOPT BOBYQA,
  recalibrated every 40 m so a pump swap or batch change is followed. }
type
  TCoatMechCtx = record
    D: ^TCoatData;
    Lo, Hi: Integer;
  end;

function CoatOrifice(const D: TCoatData; const T: Integer;
  const K, B: Double): Double;
var
  G: Double;
begin
  G := 1.0 + B * (D.Gap[T] - 0.55);
  if G < 0.2 then
    G := 0.2;
  Result := K * D.Flow[T] / Max(0.2, D.Speed[T]) * G;
end;

function CoatMechEval(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  Ctx: TCoatMechCtx;
  D: TCoatData;
  T: Integer;
  Target, Pred, R, W, Sse: Double;
begin
  Ctx := TCoatMechCtx(func_data^);
  D := Ctx.D^;
  Sse := 0;
  for T := Ctx.Lo to Ctx.Hi do
  begin
    Target := D.ADMeas[T];
    Pred := CoatOrifice(D, T, x[0], x[1]);
    R := Pred - Target;
    W := Power(0.95, Ctx.Hi - T);
    Sse := Sse + W * 0.10 * 0.10 * (Sqrt(1.0 + Sqr(R / 0.10)) - 1.0) * 2.0;
  end;
  Result := Sse;
end;

procedure CoatFitMech(const D: TCoatData; const Lo, Hi: Integer;
  var K, B: Double; var Ok: Boolean);
var
  Ctx: TCoatMechCtx;
  Opt: TNloptOpt;
  X: TLVec;
  Best: Double;
begin
  Ok := False;
  if Hi <= Lo then
    Exit;
  Ctx.D := @D;
  Ctx.Lo := Lo;
  Ctx.Hi := Hi;
  Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, 2);
  try
    Opt.Set_Lower_Bound(0, 0.0);
    Opt.Set_Upper_Bound(0, 80.0);   { k }
    Opt.Set_Lower_Bound(1, -12.0);
    Opt.Set_Upper_bound(1, 12.0);   { gap sensitivity b }
    Opt.Set_Min_Objective(@CoatMechEval, @Ctx);
    Opt.Set_Maxeval(900);
    Opt.Set_Xtol_Rel(1E-6);
    Opt.Set_Ftol_Rel(1E-9);
    SetLength(X, 2);
    X[0] := D.ADMeas[Hi] * Max(0.2, D.Speed[Hi]) / Max(1E-6, D.Flow[Hi]);
    X[1] := 0.0;
    Best := 0;
    Opt.Optimize(X, Best);
    K := X[0];
    B := X[1];
    Ok := True;
  finally
    Opt.Free;
  end;
end;

procedure CoatBuildR3(const D: TCoatData; var F: TCoatFit);
const
  CalWindow = 60;
  CalEvery = 40;
var
  T, A, Lo, Hi: Integer;
  K, B, Pred, LastK, LastB: Double;
  Ok, Fitted: Boolean;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;
  Fitted := False;
  LastK := 0;
  LastB := 0;
  for A := 50 to D.N - 1 do
    if ((A - 50) mod CalEvery) = 0 then
    begin
      Lo := Max(0, A - CalWindow);
      Hi := A - 1;
      CoatFitMech(D, Lo, Hi, K, B, Ok);
      if Ok then
      begin
        LastK := K;
        LastB := B;
        Fitted := True;
        F.Params := 2;
      end;
      if not Fitted then
        Continue;
      for T := A to Min(A + CalEvery - 1, D.N - 1) do
      begin
        Pred := CoatOrifice(D, Min(D.N - 1, T + CoatHorizon), LastK, LastB);
        F.Fcast[T] := Abs(Pred - CoatTarget);
      end;
    end;
  if not Fitted then
    Exit;
  for T := 50 to D.N - CoatHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > CoatTol;
  F.Ok := True;
end;

{ R4: RBF SVR on the same eight signals. }
const
  CoatSvrNF = 8;

procedure CoatSvrFeatures(const D: TCoatData; const T: Integer;
  out V: TArray<Double>);
begin
  SetLength(V, CoatSvrNF);
  V[0] := D.ADMeas[T];
  V[1] := CoatMean5(D, T);
  V[2] := D.Flow[T];
  V[3] := D.Speed[T];
  V[4] := D.Gap[T];
  V[5] := D.Visc[T];
  V[6] := D.Temp[T];
  V[7] := D.Press[T];
end;

procedure CoatBuildR4(const D: TCoatData; var F: TCoatFit);
var
  Mean_, Std_: TArray<Double>;
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  V: TArray<Double>;
  Fn: TDecisionFunction;
  T, J, K, Count: Integer;
  Target: Double;
begin
  Count := CoatTrain - CoatHorizon;
  SetLength(Mean_, CoatSvrNF);
  SetLength(Std_, CoatSvrNF);
  for J := 0 to CoatSvrNF - 1 do
  begin
    Mean_[J] := 0;
    Std_[J] := 0;
  end;
  for T := 0 to Count - 1 do
  begin
    CoatSvrFeatures(D, T, V);
    for J := 0 to CoatSvrNF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to CoatSvrNF - 1 do
    Mean_[J] := Mean_[J] / Count;
  for T := 0 to Count - 1 do
  begin
    CoatSvrFeatures(D, T, V);
    for J := 0 to CoatSvrNF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to CoatSvrNF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / Count);
    if Std_[J] < 1E-6 then
      Std_[J] := 1.0;
  end;

  SetLength(S, Count, CoatSvrNF);
  SetLength(Y, Count);
  for T := 0 to Count - 1 do
  begin
    CoatSvrFeatures(D, T, V);
    SetLength(Row, CoatSvrNF);
    for J := 0 to CoatSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    S[T] := Copy(Row, 0, CoatSvrNF);
    Y[T] := Abs(D.ADTrue[T + CoatHorizon] - CoatTarget);
  end;
  Fn := TrainSVR(S, Y, 8.0, 0.02, 0.30, ktRBF);

  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    CoatSvrFeatures(D, T, V);
    SetLength(Row, CoatSvrNF);
    for J := 0 to CoatSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    Target := PredictSVR(Fn, Row);
    if Target < 0 then
      Target := 0;
    F.Fcast[T] := Target;
  end;
  for T := 0 to D.N - CoatHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > CoatTol;
  F.Params := CoatSvrNF;
  F.Ok := True;
end;

{ R5: physical coat weight plus SVR on the residual. }
procedure CoatBuildR5(const D: TCoatData; const BaseFit: TCoatFit;
  var F: TCoatFit);
const
  NF = 4;
var
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  V: array [0 .. NF - 1] of Double;
  Fn: TDecisionFunction;
  Mean_, Std_: array [0 .. NF - 1] of Double;
  T, J, K, Count: Integer;
  Target: Double;

  procedure Feat(const At: Integer);
  var
    A: Integer;
  begin
    A := Max(0, At);
    V[0] := D.ADMeas[A] - CoatTarget;
    V[1] := CoatMean5(D, A) - CoatTarget;
    V[2] := D.Visc[A] / 42.0 - 1.0;
    V[3] := D.Flow[A] - 0.42;
  end;

  function BaseDev(const At: Integer): Double;
  var
    A: Integer;
  begin
    A := Max(0, At);
    Result := BaseFit.Fcast[A];
  end;

begin
  Count := CoatTrain - CoatHorizon;
  for J := 0 to NF - 1 do
  begin
    Mean_[J] := 0;
    Std_[J] := 0;
  end;
  for T := 0 to Count - 1 do
  begin
    Feat(T);
    for J := 0 to NF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to NF - 1 do
    Mean_[J] := Mean_[J] / Count;
  for T := 0 to Count - 1 do
  begin
    Feat(T);
    for J := 0 to NF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to NF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / Count);
    if Std_[J] < 1E-6 then
      Std_[J] := 1.0;
  end;

  SetLength(S, Count, NF);
  SetLength(Y, Count);
  for T := 0 to Count - 1 do
  begin
    Feat(T);
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    S[T] := Copy(Row, 0, NF);
    Y[T] := Abs(D.ADTrue[T + CoatHorizon] - CoatTarget) - BaseDev(T);
  end;
  Fn := TrainSVR(S, Y, 2.0, 0.02, 0.35, ktRBF);

  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    Feat(T);
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    Target := BaseDev(T) + PredictSVR(Fn, Row);
    if Target < 0 then
      Target := 0;
    F.Fcast[T] := Target;
  end;
  for T := 0 to D.N - CoatHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > CoatTol;
  F.Params := BaseFit.Params + NF;
  F.Ok := True;
end;

{ --------------------------------------------------------------------------
  Scoring
  -------------------------------------------------------------------------- }

function CoatMakeFit(const D: TCoatData; const Route: Integer): TCoatFit;
var
  T, StartT, Events, Caught, Quiet, FalseAlarm, FirstAlarm, K: Integer;
  Sse, LeadSum: Double;
  Sw: TZStopwatch;
  BaseFit: TCoatFit;
  Excursion: Boolean;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.TestStart := CoatTrain;
  Sw := TZStopwatch.StartNew;
  case Route of
    1: CoatBuildR1(D, Result);
    2: CoatBuildR2(D, Result);
    3: CoatBuildR3(D, Result);
    4: CoatBuildR4(D, Result);
  else
    begin
      CoatBuildR3(D, BaseFit);
      CoatBuildR5(D, BaseFit, Result);
    end;
  end;
  Sw.Stop;
  Result.Ms := Sw.ElapsedMilliseconds;
  if not Result.Ok then
    Exit;

  Sse := 0;
  K := 0;
  for T := Result.TestStart to D.N - 1 do
  begin
    Sse := Sse + Sqr(Abs(D.ADTrue[T] - CoatTarget) - Result.Fcast[T]);
    Inc(K);
  end;
  if K > 0 then
    Result.RMSE := Sqrt(Sse / K);

  { Event = first metre whose true deviation exceeds the tolerance. }
  Events := 0;
  Caught := 0;
  LeadSum := 0;
  T := Result.TestStart;
  Excursion := Abs(D.ADTrue[T] - CoatTarget) > CoatTol;
  while T < D.N do
  begin
    if (Abs(D.ADTrue[T] - CoatTarget) > CoatTol) and (not Excursion) then
    begin
      Inc(Events);
      StartT := T;
      FirstAlarm := -1;
      for K := Max(Result.TestStart, StartT - CoatHorizon) to StartT - 1 do
        if Result.Alarm[K] then
        begin
          FirstAlarm := K;
          Break;
        end;
      if FirstAlarm >= 0 then
      begin
        Inc(Caught);
        LeadSum := LeadSum + (StartT - FirstAlarm);
      end;
      while (T < D.N) and (Abs(D.ADTrue[T] - CoatTarget) > CoatTol) do
        Inc(T);
      Excursion := False;
      Continue;
    end;
    Excursion := Abs(D.ADTrue[T] - CoatTarget) > CoatTol;
    Inc(T);
  end;
  if Events > 0 then
    Result.HitRate := Caught / Events;

  { Quiet metres: no excursion anywhere in the next horizon. }
  Quiet := 0;
  FalseAlarm := 0;
  for T := Result.TestStart to D.N - CoatHorizon - 1 do
  begin
    Excursion := False;
    for K := T + 1 to T + CoatHorizon do
      if Abs(D.ADTrue[K] - CoatTarget) > CoatTol then
      begin
        Excursion := True;
        Break;
      end;
    if not Excursion then
    begin
      Inc(Quiet);
      if Result.Alarm[T] then
        Inc(FalseAlarm);
    end;
  end;
  if Quiet > 0 then
    Result.FalseRate := FalseAlarm / Quiet;
  if Caught > 0 then
    Result.LeadM := LeadSum / Caught;
  Result.Score := Result.HitRate - 0.30 * Result.FalseRate -
    0.10 * (Result.RMSE / 0.50);
end;

function CoatRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 三点均值 + 斜率';
    2: Result := 'R2 线性回归';
    3: Result := 'R3 涂布量机理 NLOPT';
    4: Result := 'R4 RBF 核 SVR';
    5: Result := 'R5 机理 + SVR 残差';
  else
    Result := '?';
  end;
end;

end.


