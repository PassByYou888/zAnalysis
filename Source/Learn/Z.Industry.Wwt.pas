unit Z.Industry.Wwt;
{ Industry demo 362: wastewater treatment, effluent ammonia forecasting.

  The plant measures effluent NH3-N once per hour and must keep it under the
  discharge limit. The forecaster has to say, six hours ahead, whether the
  limit will be broken; an alarm that arrives after the breach is worthless
  because the aeration blowers need time to react.

  Five routes read the same hourly record:
    R1 rule of thumb      threshold plus slope, the shift supervisor method
    R2 linear ARX         ridge least squares on lagged features
    R3 mechanistic        nitrification efficiency model fitted by NLOPT
    R4 SVR                RBF support vector regression on lagged features
    R5 hybrid             mechanistic base plus SVR residual correction

  The truth comes from a simulator: influent load with a diurnal wave, rain
  dilution, industrial shock loads, aeration failures and sludge washouts.
  Every route sees the same noisy analyser readings and is scored on the same
  hidden truth. Nothing in this unit touches FMX. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Z.Define.inc ends by turning pointer math off, and this unit indexes raw
  pointers (PLFloat / PDouble arguments), so the feature is switched back
  on after the include. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.BOBYQA;

const
  WwN = 1440;             { sixty days, one sample per hour }
  WwHorizon = 6;          { forecast lead time, hours }
  WwTrain = 960;          { first forty days fit the routes }
  WwLimit = 5.0;          { discharge limit, mg/L }
  WwSeed = 3621;
  WwRoutes = 5;

type
  TWwDoubleArray = array of Double;
  TWwIntArray = array of Integer;
  TWwBoolArray = array of Boolean;

  TWwData = record
    N: Integer;
    Hour: TWwIntArray;
    Lin: TWwDoubleArray;      { influent ammonia load, mg/L }
    DOx: TWwDoubleArray;      { dissolved oxygen, mg/L }
    Temp: TWwDoubleArray;     { water temperature, C }
    Q: TWwDoubleArray;        { flow, m3/h }
    Turb: TWwDoubleArray;     { turbidity proxy, NTU }
    EffTrue: TWwDoubleArray;  { hidden truth, mg/L }
    EffMeas: TWwDoubleArray;  { analyser reading, mg/L }
    Rain: TWwBoolArray;
    Shock: TWwBoolArray;
    DoFail: TWwBoolArray;
    Washout: TWwBoolArray;
    ExceedHours: Integer;
    ExceedEvents: Integer;
  end;

  TWwFit = record
    Ok: Boolean;
    Route: Integer;
    RMSE: Double;          { mg/L, test window only }
    HitRate: Double;       { share of true events warned in advance }
    FalseRate: Double;     { share of quiet hours that raised an alarm }
    LeadH: Double;         { mean lead time of the caught events }
    Score: Double;         { composite used to pick the winner }
    Params: Integer;
    Ms: Int64;
    Fcast: TWwDoubleArray; { forecast for time t, made at t - horizon }
    Alarm: TWwBoolArray;   { alarm raised at time t (about t + horizon) }
    TestStart: Integer;
  end;

function WwHash01(const Seed: Integer): Double;
function WwGauss(const Seed: Integer): Double;
procedure WwMakeData(out D: TWwData);
function WwMakeFit(const D: TWwData; const Route: Integer): TWwFit;
function WwRouteName(const Route: Integer): string;
function WwRouteSteps(const Route: Integer): string;
function WwPct(const V: Double): string;
function WwExceedRunCount(const D: TWwData; const From, To_: Integer): Integer;

implementation

const
  WwKmax = 2.40;      { maximum nitrification efficiency scale }
  WwKs = 1.20;        { half saturation on dissolved oxygen }
  WwKn = 4.0;         { half saturation on influent ammonia }
  WwRes0 = 0.40;      { non nitrifiable residual }
  WwLag = 2;          { hydraulic lag, hours }

function WwHash01(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761 + 374761393;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := (X and $FFFFFF) / $1000000;
end;

function WwGauss(const Seed: Integer): Double;
begin
  { Three uniforms give a cheap bell shape; the scale puts sigma near 1. }
  Result := (WwHash01(Seed) + WwHash01(Seed + 977) + WwHash01(Seed + 2011) - 1.5) * 2.0;
end;

function InRange(const T, A, B: Integer): Boolean; inline;
begin
  Result := (T >= A) and (T < B);
end;

{ Truth side: the plant response. Kept in one place so every route is scored
  against the same physics. }
function WwEta(const DO_, Temp_: Double): Double;
var
  TF: Double;
begin
  TF := 1.0 - 0.020 * (20.0 - Temp_);
  if TF < 0.70 then TF := 0.70;
  if TF > 1.10 then TF := 1.10;
  Result := WwKmax * (DO_ / (DO_ + WwKs)) * TF;
end;

function WwEmaxScale(const T: Integer; const D: TWwData): Double;
begin
  { Sludge washout removes biomass: the efficiency scale drops for a while. }
  if D.Washout[T] then
    Result := 0.72
  else
    Result := 1.0;
end;

function WwTrueEff(const D: TWwData; const T: Integer): Double;
var
  U: Integer;
  Eta: Double;
begin
  U := T - WwLag;
  if U < 0 then
    U := 0;
  Eta := WwEta(D.DOx[U], D.Temp[U]) * WwEmaxScale(T, D);
  Eta := Eta * (D.Lin[U] / (D.Lin[U] + WwKn));
  if Eta > 0.97 then
    Eta := 0.97;
  if Eta < 0.02 then
    Eta := 0.02;
  Result := WwRes0 + D.Lin[U] * (1.0 - Eta);
end;

function WwDoAt(const T, H: Integer): Double;
const
  RS: array[0..3] of Integer = (194, 654, 974, 1194);
  FS: array[0..3] of Integer = (200, 660, 980, 1200);
  ES: array[0..3] of Integer = (212, 674, 1000, 1216);
var
  I: Integer;
begin
  Result := 2.05 + 0.22 * Sin((H - 9.0) / 24.0 * 2.0 * Pi) +
    WwGauss(T * 13 + 41) * 0.10;
  for I := 0 to 3 do
  begin
    if InRange(T, RS[I], FS[I]) then
      Result := 2.05 - 1.50 * (T - RS[I]) / (FS[I] - RS[I])
    else if InRange(T, FS[I], ES[I]) then
      Result := 0.55
    else if InRange(T, ES[I], ES[I] + 2) then
      Result := 0.55 + 1.50 * (T - ES[I]) / 2.0;
  end;
end;
procedure WwMakeData(out D: TWwData);
var
  T, H: Integer;
  Diurnal, RainF, ShockAdd, Base, Noise: Double;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := WwN;
  SetLength(D.Hour, WwN);
  SetLength(D.Lin, WwN);
  SetLength(D.DOx, WwN);
  SetLength(D.Temp, WwN);
  SetLength(D.Q, WwN);
  SetLength(D.Turb, WwN);
  SetLength(D.EffTrue, WwN);
  SetLength(D.EffMeas, WwN);
  SetLength(D.Rain, WwN);
  SetLength(D.Shock, WwN);
  SetLength(D.DoFail, WwN);
  SetLength(D.Washout, WwN);

  for T := 0 to WwN - 1 do
  begin
    H := T mod 24;
    D.Hour[T] := H;

    { Rain: six storms dilute the influent and raise the flow. }
    D.Rain[T] := InRange(T, 300, 316) or InRange(T, 520, 536) or
      InRange(T, 700, 718) or InRange(T, 900, 912) or
      InRange(T, 1100, 1118) or InRange(T, 1300, 1312);
    { Industrial shock loads: four short peaks of ammonia. }
    D.Shock[T] := InRange(T, 180, 188) or InRange(T, 640, 652) or
      InRange(T, 1000, 1008) or InRange(T, 1240, 1252);
    if D.Rain[T] then RainF := 0.58 else RainF := 1.0;
    if D.Shock[T] then ShockAdd := 24.0 else ShockAdd := 0.0;

    Diurnal := Sin((H - 15.0) / 24.0 * 2.0 * Pi);
    Base := 24.0 + 7.0 * Diurnal;
    Noise := WwGauss(T * 7 + WwSeed) * 1.6;
    D.Lin[T] := (Base + ShockAdd) * RainF + Noise;
    if D.Lin[T] < 6.0 then D.Lin[T] := 6.0;

    D.Temp[T] := 16.0 + 3.0 * Sin((T - 300.0) / WwN * 2.0 * Pi) +
      WwGauss(T * 11 + 77) * 0.35;

    { Four aeration failures: the blower ramps down over six hours, holds low
      for six, then recovers in two. The ramp is what makes early warning
      possible at all. }
    D.DoFail[T] := InRange(T, 194, 214) or InRange(T, 654, 676) or
      InRange(T, 974, 1002) or InRange(T, 1194, 1218);
    D.DOx[T] := WwDoAt(T, H);
    if D.DOx[T] < 0.30 then D.DOx[T] := 0.30;

    { Sludge washouts: three episodes where biomass is lost. }
    D.Washout[T] := InRange(T, 420, 436) or InRange(T, 1080, 1098) or
      InRange(T, 1330, 1342);

    D.Q[T] := 1180.0 + 180.0 * Sin((H - 16.0) / 24.0 * 2.0 * Pi);
    if D.Rain[T] then D.Q[T] := D.Q[T] + 520.0;
    D.Q[T] := D.Q[T] + WwGauss(T * 17 + 9) * 45.0;

    D.Turb[T] := D.Lin[T] * 0.42 + 1.2 + WwGauss(T * 19 + 5) * 0.35;
    if D.Turb[T] < 0.4 then D.Turb[T] := 0.4;
  end;

  for T := 0 to WwN - 1 do
  begin
    D.EffTrue[T] := WwTrueEff(D, T);
    D.EffMeas[T] := D.EffTrue[T] + WwGauss(T * 23 + 3) * 0.14;
    { One drifting probe per week: the analyser reads high for a few hours. }
    if InRange(T mod 168, 120, 126) then
      D.EffMeas[T] := D.EffMeas[T] + 0.55;
    if D.EffMeas[T] < 0.15 then D.EffMeas[T] := 0.15;
  end;

  D.ExceedHours := 0;
  D.ExceedEvents := 0;
  for T := 0 to WwN - 1 do
    if D.EffTrue[T] > WwLimit then
    begin
      Inc(D.ExceedHours);
      if (T = 0) or (D.EffTrue[T - 1] <= WwLimit) then
        Inc(D.ExceedEvents);
    end;
end;

function WwExceedRunCount(const D: TWwData; const From, To_: Integer): Integer;
var
  T: Integer;
begin
  Result := 0;
  for T := Max(1, From) to Min(To_, D.N - 1) do
    if (D.EffTrue[T] > WwLimit) and (D.EffTrue[T - 1] <= WwLimit) then
      Inc(Result);
end;

{ ---------------------------------------------------------------------------
  Small linear algebra for R2: normal equations plus Gaussian elimination.
  --------------------------------------------------------------------------- }
procedure SolveDense(var A: TArray<TArray<Double>>; var B: TArray<Double>;
  const N: Integer; var Ok: Boolean);
var
  I, J, K, P: Integer;
  Pivot, F: Double;
  Tmp: Double;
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

function TodSin(const T: Integer): Double; inline;
begin
  Result := Sin((T mod 24) / 24.0 * 2.0 * Pi);
end;

function TodCos(const T: Integer): Double; inline;
begin
  Result := Cos((T mod 24) / 24.0 * 2.0 * Pi);
end;

{ R1: the shift supervisor rule. No fitted parameter, only thresholds. }
procedure WwBuildR1(const D: TWwData; var F: TWwFit);
var
  T: Integer;
  Slope, Now_: Double;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;
  for T := WwHorizon to D.N - 1 do
  begin
    Now_ := D.EffMeas[T - WwHorizon];
    Slope := (D.EffMeas[T - WwHorizon] - D.EffMeas[T - WwHorizon - 3]) / 3.0;
    if Slope < 0 then Slope := 0;
    F.Fcast[T] := Now_ + Slope * WwHorizon;
    if F.Fcast[T] > 12.0 then F.Fcast[T] := 12.0;
  end;
  for T := 3 to D.N - WwHorizon - 1 do
  begin
    Now_ := D.EffMeas[T];
    Slope := (D.EffMeas[T] - D.EffMeas[T - 3]) / 3.0;
    if Slope < 0 then Slope := 0;
    F.Alarm[T] := (Now_ >= 4.20) or ((Slope >= 0.12) and (Now_ >= 3.00)) or
      (D.DOx[T] < 1.00);
  end;
  F.Params := 0;
  F.Ok := True;
end;

{ R2: linear ARX on lagged readings, ridge least squares. }
procedure WwBuildR2(const D: TWwData; var F: TWwFit);
const
  NF = 11;
var
  T, I, J, Count: Integer;
  X: array[0 .. NF - 1] of Double;
  A: TArray<TArray<Double>>;
  B: TArray<Double>;
  W: array[0 .. NF - 1] of Double;
  Ok: Boolean;
  Target, Pred: Double;
begin
  SetLength(A, NF, NF);
  SetLength(B, NF);
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;
  for I := 0 to NF - 1 do
  begin
    SetLength(A[I], NF);
    for J := 0 to NF - 1 do
      A[I, J] := 0;
    B[I] := 0;
  end;

  Count := 0;
  for T := WwHorizon to WwTrain - 1 do
  begin
    X[0] := 1.0;
    X[1] := D.EffMeas[T - WwHorizon];
    X[2] := D.EffMeas[T - WwHorizon - 1];
    X[3] := D.EffMeas[T - WwHorizon - 3];
    X[4] := D.EffMeas[T - WwHorizon - 6];
    X[5] := D.DOx[T - WwHorizon];
    X[6] := D.DOx[T - WwHorizon - 1];
    X[7] := D.Temp[T - WwHorizon];
    X[8] := D.Q[T - WwHorizon] / 1000.0;
    X[9] := TodSin(T - WwHorizon);
    X[10] := D.Turb[T - WwHorizon] / 10.0;
    Target := D.EffTrue[T];
    for I := 0 to NF - 1 do
    begin
      for J := 0 to NF - 1 do
        A[I, J] := A[I, J] + X[I] * X[J];
      B[I] := B[I] + X[I] * Target;
    end;
    Inc(Count);
  end;
  { Ridge keeps the lagged columns from collinear blow up. }
  for I := 1 to NF - 1 do
    A[I, I] := A[I, I] + 0.02 * Count;
  SolveDense(A, B, NF, Ok);
  if not Ok then
  begin
    F.Ok := False;
    Exit;
  end;
  for I := 0 to NF - 1 do
    W[I] := B[I];

  for T := WwHorizon to D.N - 1 do
  begin
    X[0] := 1.0;
    X[1] := D.EffMeas[T - WwHorizon];
    X[2] := D.EffMeas[T - WwHorizon - 1];
    X[3] := D.EffMeas[T - WwHorizon - 3];
    X[4] := D.EffMeas[T - WwHorizon - 6];
    X[5] := D.DOx[T - WwHorizon];
    X[6] := D.DOx[T - WwHorizon - 1];
    X[7] := D.Temp[T - WwHorizon];
    X[8] := D.Q[T - WwHorizon] / 1000.0;
    X[9] := TodSin(T - WwHorizon);
    X[10] := D.Turb[T - WwHorizon] / 10.0;
    Pred := 0;
    for I := 0 to NF - 1 do
      Pred := Pred + W[I] * X[I];
    if Pred < 0.2 then Pred := 0.2;
    F.Fcast[T] := Pred;
  end;
  for T := 0 to D.N - WwHorizon - 1 do
    F.Alarm[T] := F.Fcast[T + WwHorizon] > WwLimit;
  F.Params := NF;
  F.Ok := True;
end;

{ R3: nitrification efficiency model. Params are fitted by NLOPT. }
type
  TWwMechCtx = record
    D: ^TWwData;
    N: Integer;
  end;

function WwMechEval(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  Ctx: TWwMechCtx;
  D: TWwData;
  T, U: Integer;
  A, B, Emax, Ks, Res0, LinEst, Eta, TF, DO_, Temp_, Sse: Double;
begin
  Ctx := TWwMechCtx(func_data^);
  D := Ctx.D^;
  A := x[0];
  B := x[1];
  Emax := x[2];
  Ks := x[3];
  Res0 := x[4];
  Sse := 0;
  for T := WwHorizon to WwTrain - 1 do
  begin
    U := T - WwHorizon - WwLag;
    if U < 0 then U := 0;
    LinEst := A * D.Turb[U] + B;
    if LinEst < 3.0 then LinEst := 3.0;
    Temp_ := D.Temp[U];
    TF := 1.0 - 0.020 * (20.0 - Temp_);
    if TF < 0.70 then TF := 0.70;
    if TF > 1.10 then TF := 1.10;
    DO_ := D.DOx[U];
    Eta := Emax * (DO_ / (DO_ + Ks)) * TF * (LinEst / (LinEst + WwKn));
    if Eta > 0.97 then Eta := 0.97;
    if Eta < 0.02 then Eta := 0.02;
    Sse := Sse + Sqr(Res0 + LinEst * (1.0 - Eta) - D.EffTrue[T]);
  end;
  Result := Sse / (WwTrain - WwHorizon);
end;

procedure WwBuildR3(const D: TWwData; var F: TWwFit);
var
  Ctx: TWwMechCtx;
  Opt: TNloptOpt;
  X: TLVec;
  Best: Double;
  T, U: Integer;
  LinEst, Eta, TF, Res0, A, B, Emax, Ks: Double;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;

  Ctx.D := @D;
  Ctx.N := WwTrain;
  Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, 5);
  try
    Opt.Set_Lower_Bound(0, 0.30); Opt.Set_Upper_Bound(0, 3.00);  { A }
    Opt.Set_Lower_Bound(1, 0.00); Opt.Set_Upper_Bound(1, 12.00); { B }
    Opt.Set_Lower_Bound(2, 0.60); Opt.Set_Upper_Bound(2, 3.00);  { Emax }
    Opt.Set_Lower_Bound(3, 0.30); Opt.Set_Upper_Bound(3, 3.00);  { Ks }
    Opt.Set_Lower_Bound(4, 0.00); Opt.Set_Upper_Bound(4, 2.00);  { Res0 }
    Opt.Set_Min_Objective(@WwMechEval, @Ctx);
    Opt.Set_Maxeval(2400);
    Opt.Set_Xtol_Rel(1E-6);
    Opt.Set_Ftol_Rel(1E-8);
    SetLength(X, 5);
    X[0] := 2.00; X[1] := 2.00; X[2] := 1.90; X[3] := 1.20; X[4] := 0.40;
    Best := 0;
    Opt.Optimize(X, Best);
    A := X[0]; B := X[1]; Emax := X[2]; Ks := X[3]; Res0 := X[4];
    F.Params := 5;
    F.Ok := True;
  finally
    Opt.Free;
  end;

  for T := WwHorizon to D.N - 1 do
  begin
    U := T - WwHorizon - WwLag;
    if U < 0 then U := 0;
    LinEst := A * D.Turb[U] + B;
    if LinEst < 3.0 then LinEst := 3.0;
    TF := 1.0 - 0.020 * (20.0 - D.Temp[U]);
    if TF < 0.70 then TF := 0.70;
    if TF > 1.10 then TF := 1.10;
    Eta := Emax * (D.DOx[U] / (D.DOx[U] + Ks)) * TF *
      (LinEst / (LinEst + WwKn));
    if Eta > 0.97 then Eta := 0.97;
    if Eta < 0.02 then Eta := 0.02;
    F.Fcast[T] := Res0 + LinEst * (1.0 - Eta);
  end;
  for T := 0 to D.N - WwHorizon - 1 do
    F.Alarm[T] := F.Fcast[T + WwHorizon] > WwLimit;
end;

{ R4: RBF SVR on lagged readings. }
const
  WwSvrNF = 10;

procedure WwSvrFeatures(const D: TWwData; const T, Lead: Integer;
  out V: TArray<Double>);
var
  U: Integer;
begin
  U := T - Lead;
  if U < 0 then U := 0;
  SetLength(V, WwSvrNF);
  V[0] := D.EffMeas[U];
  V[1] := D.EffMeas[Max(0, U - 1)];
  V[2] := D.EffMeas[Max(0, U - 3)];
  V[3] := D.EffMeas[Max(0, U - 6)];
  V[4] := D.DOx[U];
  V[5] := D.DOx[Max(0, U - 1)];
  V[6] := D.Temp[U];
  V[7] := D.Q[U] / 1000.0;
  V[8] := TodSin(U);
  V[9] := D.Turb[U] / 10.0;
end;

procedure WwFeatureStats(const D: TWwData; out Mean_, Std_: TArray<Double>);
var
  T, J: Integer;
  V: TArray<Double>;
begin
  SetLength(Mean_, WwSvrNF);
  SetLength(Std_, WwSvrNF);
  for J := 0 to WwSvrNF - 1 do
  begin
    Mean_[J] := 0; Std_[J] := 0;
  end;
  for T := WwHorizon to WwTrain - 1 do
  begin
    WwSvrFeatures(D, T, WwHorizon, V);
    for J := 0 to WwSvrNF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to WwSvrNF - 1 do
    Mean_[J] := Mean_[J] / (WwTrain - WwHorizon);
  for T := WwHorizon to WwTrain - 1 do
  begin
    WwSvrFeatures(D, T, WwHorizon, V);
    for J := 0 to WwSvrNF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to WwSvrNF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / (WwTrain - WwHorizon));
    if Std_[J] < 1E-6 then Std_[J] := 1.0;
  end;
end;

procedure WwBuildR4(const D: TWwData; var F: TWwFit);
var
  Mean_, Std_: TArray<Double>;
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  Fn: TDecisionFunction;
  T, J, N, I: Integer;
  V: TArray<Double>;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;
  WwFeatureStats(D, Mean_, Std_);

  { SVR cost grows cubically; every second hour keeps the fit honest and
    the build fast. Two hour spacing is still far below the six hour lead. }
  N := 0;
  for T := WwHorizon to WwTrain - 1 do
    if (T mod 3) = 0 then
      Inc(N);
  SetLength(S, N, WwSvrNF);
  SetLength(Y, N);
  I := 0;
  for T := WwHorizon to WwTrain - 1 do
    if (T mod 3) = 0 then
    begin
      WwSvrFeatures(D, T, WwHorizon, V);
      SetLength(Row, WwSvrNF);
      for J := 0 to WwSvrNF - 1 do
        Row[J] := (V[J] - Mean_[J]) / Std_[J];
      S[I] := Copy(Row, 0, WwSvrNF);
      Y[I] := D.EffTrue[T];
      Inc(I);
    end;
  Fn := TrainSVR(S, Y, 30.0, 0.03, 0.20, ktRBF);

  for T := WwHorizon to D.N - 1 do
  begin
    WwSvrFeatures(D, T, WwHorizon, V);
    for J := 0 to WwSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    F.Fcast[T] := PredictSVR(Fn, Row);
    if F.Fcast[T] < 0.2 then F.Fcast[T] := 0.2;
  end;
  for T := 0 to D.N - WwHorizon - 1 do
    F.Alarm[T] := F.Fcast[T + WwHorizon] > WwLimit;
  F.Params := WwSvrNF;
  F.Ok := True;
end;

{ R5: mechanistic base plus SVR residual correction.

  Every feature is observable at the forecast time: the measured reading
  minus the base model value at the same hour. The target is the hidden truth
  minus the base forecast for the target hour, so no future information enters
  the feature vector. }
procedure WwBuildR5(const D: TWwData; const Base: TWwFit; var F: TWwFit);
const
  NF = 5;
var
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  Fn: TDecisionFunction;
  Mean_, Std_: array[0 .. NF - 1] of Double;
  T, J, N, I: Integer;
  V: array[0 .. NF - 1] of Double;
  BaseVal: Double;

  procedure FeaturesAt(const TimeIdx: Integer);
  var
    U: Integer;
  begin
    U := TimeIdx - WwHorizon;
    if U < 0 then U := 0;
    V[0] := D.EffMeas[U] - Base.Fcast[U];
    U := TimeIdx - WwHorizon - 1;
    if U < 0 then U := 0;
    V[1] := D.EffMeas[U] - Base.Fcast[U];
    U := TimeIdx - WwHorizon - 3;
    if U < 0 then U := 0;
    V[2] := D.EffMeas[U] - Base.Fcast[U];
    U := TimeIdx - WwHorizon;
    if U < 0 then U := 0;
    V[3] := D.DOx[U];
    U := TimeIdx - WwHorizon - 1;
    if U < 0 then U := 0;
    V[4] := D.DOx[U];
  end;

begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := 0;

  { Statistics use the whole training window; only the SVR fit is subsampled,
    because its cost grows cubically in the sample count. }
  for J := 0 to NF - 1 do
  begin
    Mean_[J] := 0; Std_[J] := 0;
  end;
  for T := WwHorizon to WwTrain - 1 do
  begin
    FeaturesAt(T);
    for J := 0 to NF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to NF - 1 do
    Mean_[J] := Mean_[J] / (WwTrain - WwHorizon);
  for T := WwHorizon to WwTrain - 1 do
  begin
    FeaturesAt(T);
    for J := 0 to NF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to NF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / (WwTrain - WwHorizon));
    if Std_[J] < 1E-6 then Std_[J] := 1.0;
  end;

  N := 0;
  for T := WwHorizon to WwTrain - 1 do
    if (T mod 3) = 0 then
      Inc(N);
  SetLength(S, N, NF);
  SetLength(Y, N);
  I := 0;
  for T := WwHorizon to WwTrain - 1 do
    if (T mod 3) = 0 then
    begin
      FeaturesAt(T);
      SetLength(Row, NF);
      for J := 0 to NF - 1 do
        Row[J] := (V[J] - Mean_[J]) / Std_[J];
      S[I] := Copy(Row, 0, NF);
      Y[I] := D.EffTrue[T] - Base.Fcast[T];
      Inc(I);
    end;
  Fn := TrainSVR(S, Y, 4.0, 0.05, 0.30, ktRBF);

  for I := WwHorizon to D.N - 1 do
  begin
    FeaturesAt(I);
    BaseVal := Base.Fcast[I];
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    F.Fcast[I] := BaseVal + PredictSVR(Fn, Row);
    if F.Fcast[I] < 0.2 then
      F.Fcast[I] := 0.2;
  end;
  for T := 0 to D.N - WwHorizon - 1 do
    F.Alarm[T] := F.Fcast[T + WwHorizon] > WwLimit;
  F.Params := Base.Params + NF;
  F.Ok := True;
end;

function WwMakeFit(const D: TWwData; const Route: Integer): TWwFit;
var
  T: Integer;
  Sse, Hit, Quiet, FalseAlarm: Double;
  Events, Caught, Sound: Integer;
  StartT, FirstAlarm: Integer;
  LeadSum: Double;
  Sw: TZStopwatch;
  Base: TWwFit;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.TestStart := WwTrain;
  Sw := TZStopwatch.StartNew;
  case Route of
    1: WwBuildR1(D, Result);
    2: WwBuildR2(D, Result);
    3: WwBuildR3(D, Result);
    4: WwBuildR4(D, Result);
    5:
      begin
        WwBuildR3(D, Base);
        WwBuildR5(D, Base, Result);
      end;
  end;
  Sw.Stop;
  Result.Ms := Sw.ElapsedMilliseconds;
  if not Result.Ok then
    Exit;

  Sse := 0; Sound := 0;
  for T := Result.TestStart to D.N - 1 do
    if Result.Fcast[T] > 0 then
    begin
      Sse := Sse + Sqr(D.EffTrue[T] - Result.Fcast[T]);
      Inc(Sound);
    end;
  if Sound > 0 then
    Result.RMSE := Sqrt(Sse / Sound)
  else
    Result.RMSE := 0;

  { Event level: an event counts as caught when an alarm lands inside the six
    hours before its first exceeding hour. }
  Hit := 0; LeadSum := 0;
  Events := 0; Caught := 0;
  T := Result.TestStart;
  while T < D.N do
  begin
    if (D.EffTrue[T] > WwLimit) and ((T = 0) or (D.EffTrue[T - 1] <= WwLimit)) then
    begin
      Inc(Events);
      StartT := T;
      FirstAlarm := -1;
      for T := Max(0, StartT - WwHorizon) to StartT - 1 do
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
      while (T < D.N) and (D.EffTrue[T] > WwLimit) do
        Inc(T);
    end
    else
      Inc(T);
  end;
  if Events > 0 then
    Hit := Caught / Events;

  { Quiet hours: no exceedance in the next six hours, so any alarm is false. }
  Quiet := 0; FalseAlarm := 0;
  for T := Result.TestStart to D.N - WwHorizon - 1 do
  begin
    Sound := 0;
    for StartT := T + 1 to T + WwHorizon do
      if D.EffTrue[StartT] > WwLimit then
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
    Result.LeadH := LeadSum / Caught;
  Result.HitRate := Hit;
  Result.Score := Result.HitRate - 0.30 * Result.FalseRate -
    0.10 * (Result.RMSE / WwLimit);
end;

function WwRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 阈值+斜率规则';
    2: Result := 'R2 线性 ARX';
    3: Result := 'R3 机理模型 NLOPT';
    4: Result := 'R4 RBF 核 SVR';
    5: Result := 'R5 机理 + SVR 残差';
  else
    Result := '?';
  end;
end;

function WwRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := '读当前浓度与前 3 小时斜率|阈值/斜率/DO 三条并列判据|触线即报警';
    2: Result := '滞后特征 11 维|岭正则正规方程|高斯消元求权';
    3: Result := '浊度反推进水氨氮|硝化效率 Monod 形式|NLOPT BOBYQA 拟合 5 参数';
    4: Result := '标准化 10 维特征|RBF 核 SVR 训练|逐点回归出 6 小时值';
    5: Result := '先跑机理模型得基准|对残差再训一个 SVR|基准 + 残差修正';
  else
    Result := '';
  end;
end;

function WwPct(const V: Double): string;
begin
  Result := FormatFloat('0.0', V * 100) + '%';
end;

end.