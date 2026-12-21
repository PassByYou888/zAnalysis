unit Z.Industry.Cold;

{ Industry demo 367: cold-chain medicine, temperature excursion early warning.

  A pharmacy cold cabinet holds 2..8 C biopharma stock and logs one reading a
  minute.  The recorder only tells the story afterwards: a door left ajar at
  loading, or a compressor that quietly stopped, shows up as a 9 C spike that
  already cost a batch.  The pain point is the same as on the coater - what
  happens in the next 30 minutes decides whether someone walks over now or
  files a deviation report tomorrow.

  Five routes read the same 1440 minute record:
    R1 rule              ten minute slope times the horizon, the shift habit
    R2 linear regression ridge regression on nine process signals
    R3 mechanistic       thermal balance dT/dt = a(Tamb - T) - b Comp
                         + c Door (Tamb - T) + d Load, three parameters
                         fitted by NLOPT BOBYQA every 60 minutes
    R4 SVR               RBF support vector regression on the same signals
    R5 hybrid            mechanistic base plus SVR residual

  Truth: one door event in the training window, then a loading door left ajar,
  a compressor that fails while the room heats up, and a second ajar door, plus
  one short door opening that stays inside spec so false alarms have weight.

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
  ColdN = 1440;          { minutes in the record, one day }
  ColdTrain = 960;       { first 960 minutes fit the routes }
  ColdHorizon = 30;      { look-ahead, minutes }
  ColdSet = 4.80;        { cabinet set point, C }
  ColdHigh = 8.00;       { upper limit, C }
  ColdLow = 2.00;        { lower limit, C }
  ColdSeed = 3671;
  ColdRoutes = 5;

type
  TColdDoubleArray = array of Double;
  TColdBoolArray = array of Boolean;

  TColdData = record
    N: Integer;
    TempTrue: TColdDoubleArray;    { true cabinet air temperature, C }
    TempMeas: TColdDoubleArray;    { logged sensor reading, one minute lag }
    Ambient: TColdDoubleArray;     { room temperature, C }
    Comp: TColdDoubleArray;        { compressor running, 0 or 1 }
    Door: TColdDoubleArray;        { door open during this minute, 0 or 1 }
    Load: TColdDoubleArray;        { warm product inside, 0..1 }
    SetPoint: TColdDoubleArray;    { controller set point, C }
  end;

  TColdFit = record
    Ok: Boolean;
    Route: Integer;
    RMSE: Double;          { C, test window }
    HitRate: Double;
    FalseRate: Double;
    LeadMin: Double;       { mean lead, minutes }
    Score: Double;
    Params: Integer;
    Ms: Int64;
    Fcast: TColdDoubleArray;  { predicted peak temperature in t+1..t+horizon }
    Alarm: TColdBoolArray;    { alarm raised at t about the next horizon }
    TestStart: Integer;
  end;

function ColdGauss(const Seed: Integer): Double;
procedure ColdMakeData(out D: TColdData);
function ColdTruePeak(const D: TColdData; const T: Integer;
  const Span: Integer): Double;
function ColdMakeFit(const D: TColdData; const Route: Integer): TColdFit;
function ColdRouteName(const Route: Integer): string;

implementation

{ --------------------------------------------------------------------------
  Truth
  -------------------------------------------------------------------------- }

function ColdGauss(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761 + 2246822519;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := ((X and $FFFFFF) / $1000000 - 0.5) * 3.4641;
end;

function ColdDoorWant(const T: Integer): Double;
begin
  Result := 0.0;
  { Training event: a door left ajar while the night shift restocks. }
  if (T >= 250) and (T <= 261) then
    Result := 1.0
  { Short door opening well inside spec, the classic nuisance. }
  else if (T >= 1200) and (T <= 1206) then
    Result := 1.0
  { Event A: loading, door held open with warm product inside. }
  else if (T >= 1080) and (T <= 1095) then
    Result := 1.0
  { Event C: a second ajar door late in the shift. }
  else if (T >= 1395) and (T <= 1416) then
    Result := 1.0;
end;

function ColdCompWant(const T: Integer): Double;
begin
  { Event B: the compressor stops on 1250..1302 and nobody notices. }
  if (T >= 1250) and (T <= 1302) then
    Result := 0.0
  else
    Result := -1.0;   { -1 means let the thermostat decide }
end;

function ColdLoadWant(const T: Integer): Double;
begin
  Result := 0.0;
  { Warm product enters with the training restock and with event A. }
  if (T >= 250) and (T <= 250 + 40) then
    Result := Exp(-(T - 250) / 14.0)
  else if (T >= 1080) and (T <= 1080 + 40) then
    Result := 0.85 * Exp(-(T - 1080) / 14.0);
end;

procedure ColdMakeData(out D: TColdData);
const
  A = 0.0030;       { cabinet leak, 1/min }
  B = 0.120;        { compressor pull down, C/min }
  C = 0.0120;       { door gain, 1/min }
  DGain = 0.0300;   { warm product gain, C/min }
var
  T: Integer;
  TT, Tamb, Comp, Door, Load, M: Double;
  On_: Boolean;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := ColdN;
  SetLength(D.TempTrue, ColdN);
  SetLength(D.TempMeas, ColdN);
  SetLength(D.Ambient, ColdN);
  SetLength(D.Comp, ColdN);
  SetLength(D.Door, ColdN);
  SetLength(D.Load, ColdN);
  SetLength(D.SetPoint, ColdN);

  TT := ColdSet;
  M := ColdSet;
  On_ := False;
  for T := 0 to ColdN - 1 do
  begin
    { Room temperature: a warm afternoon, hottest around event B. }
    Tamb := 31.0 + 3.0 * Sin((T - 300) / 1440.0 * 2.0 * Pi) +
      ColdGauss(T * 17 + 5) * 0.15;
    if T > 1200 then
      Tamb := Tamb + 0.4;
    Door := ColdDoorWant(T);
    Load := ColdLoadWant(T);
    Comp := ColdCompWant(T);

    if Comp < 0 then
    begin
      { Thermostat with hysteresis, 0.4 C band around the set point. }
      if On_ and (TT < ColdSet - 0.35) then
        On_ := False
      else if (not On_) and (TT > ColdSet + 0.35) then
        On_ := True;
      if On_ then
        Comp := 1.0
      else
        Comp := 0.0;
    end
    else
      On_ := Comp > 0.5;

    D.Ambient[T] := Tamb;
    D.Comp[T] := Comp;
    D.Door[T] := Door;
    D.Load[T] := Load;
    D.SetPoint[T] := ColdSet;
    D.TempTrue[T] := TT;

    TT := TT + A * (Tamb - TT) - B * Comp + C * Door * (Tamb - TT) +
      DGain * Load;
    { The probe sits in the airstream: first order lag plus noise. }
    M := M + 0.30 * (TT - M) + ColdGauss(T * 13 + 7) * 0.10;
    D.TempMeas[T] := M;
  end;
end;

{ --------------------------------------------------------------------------
  Small linear algebra (shared by R2 and the baseline)
  -------------------------------------------------------------------------- }

procedure ColdSolveDense(var A: TArray<TArray<Double>>; var B: TArray<Double>;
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

function ColdMean5(const D: TColdData; const T: Integer): Double;
var
  I, A_, B_: Integer;
begin
  A_ := Max(0, T - 4);
  B_ := T;
  Result := 0;
  for I := A_ to B_ do
    Result := Result + D.TempMeas[I];
  Result := Result / (B_ - A_ + 1);
end;

function ColdTruePeak(const D: TColdData; const T: Integer;
  const Span: Integer): Double;
var
  K: Integer;
begin
  Result := D.TempTrue[T];
  for K := T + 1 to Min(D.N - 1, T + Span) do
    if D.TempTrue[K] > Result then
      Result := D.TempTrue[K];
end;

{ R1: the shift habit.  Ten minute slope carried over the horizon. }
procedure ColdBuildR1(const D: TColdData; var F: TColdFit);
var
  T, U, I, A_: Integer;
  Slope, Pred, S: Double;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    U := Max(0, T - 10);
    S := 0;
    for I := U to T do
      S := S + D.TempMeas[I];
    S := S / (T - U + 1);
    Slope := (ColdMean5(D, T) - ColdMean5(D, U)) / Max(1, T - U);
    Pred := S + Slope * ColdHorizon;
    if Pred < D.TempMeas[T] then
      Pred := D.TempMeas[T];
    F.Fcast[T] := Pred;
  end;
  for T := 10 to D.N - ColdHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > ColdHigh;
  F.Params := 1;
  F.Ok := True;
end;

{ R2: ridge regression on nine process signals. }
procedure ColdBuildR2(const D: TColdData; var F: TColdFit);
const
  NF = 9;
var
  T, I, J, K, Count: Integer;
  X: array [0 .. NF - 1] of Double;
  A_: TArray<TArray<Double>>;
  B_: TArray<Double>;
  Ok: Boolean;
  Target, Pred: Double;

  procedure FillFeatures(const At: Integer);
  var
    P, DoorMin: Integer;
  begin
    DoorMin := 0;
    for P := Max(0, At - 9) to At do
      if D.Door[P] > 0.5 then
        Inc(DoorMin);
    X[0] := 1.0;
    X[1] := D.TempMeas[At];
    X[2] := ColdMean5(D, At);
    X[3] := (ColdMean5(D, At) - ColdMean5(D, Max(0, At - 10))) / 10.0;
    X[4] := D.Ambient[At];
    X[5] := D.Comp[At];
    X[6] := DoorMin;
    X[7] := D.Load[At];
    X[8] := D.TempMeas[At] - D.Ambient[At];
  end;

begin
  SetLength(A_, NF, NF);
  SetLength(B_, NF);
  for I := 0 to NF - 1 do
  begin
    SetLength(A_[I], NF);
    for J := 0 to NF - 1 do
      A_[I, J] := 0;
    B_[I] := 0;
  end;
  Count := 0;
  for T := 10 to ColdTrain - ColdHorizon - 1 do
  begin
    FillFeatures(T);
    Target := ColdTruePeak(D, T, ColdHorizon);
    for I := 0 to NF - 1 do
    begin
      B_[I] := B_[I] + X[I] * Target;
      for J := 0 to NF - 1 do
        A_[I, J] := A_[I, J] + X[I] * X[J];
    end;
    Inc(Count);
  end;
  for I := 1 to NF - 1 do
    A_[I, I] := A_[I, I] + 0.02 * Count;
  ColdSolveDense(A_, B_, NF, Ok);

  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
  begin
    Pred := 0;
    if Ok then
    begin
      FillFeatures(T);
      for K := 0 to NF - 1 do
        Pred := Pred + B_[K] * X[K];
    end;
    if Pred < D.TempMeas[T] then
      Pred := D.TempMeas[T];
    F.Fcast[T] := Pred;
  end;
  for T := 0 to D.N - ColdHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > ColdHigh;
  F.Params := NF;
  F.Ok := Ok;
end;

{ R3: thermal balance.  dT/dt = a(Tamb - T) - b Comp + c Door (Tamb - T)
  + d Load.  Three parameters (a, b, c), NLOPT BOBYQA, recalibrated every
  60 minutes by integrating the whole window, so a failing compressor shows
  up as a smaller b rather than as a lie about the product. }
type
  TColdMechCtx = record
    D: ^TColdData;
    Lo, Hi: Integer;
  end;

function ColdStep(const Tamb, TT, Comp, Door, Load: Double;
  const P1, P2, P3: Double): Double;
begin
  Result := TT + P1 * (Tamb - TT) - P2 * Comp + P3 * Door * (Tamb - TT) +
    0.03 * Load;
end;

function ColdSimMax(const D: TColdData; const T: Integer;
  const P1, P2, P3: Double): Double;
var
  K, Last: Integer;
  TT: Double;
begin
  TT := D.TempMeas[T];
  Result := TT;
  Last := Min(D.N - 1, T + ColdHorizon);
  for K := T + 1 to Last do
  begin
    TT := ColdStep(D.Ambient[K], TT, D.Comp[T], D.Door[T], D.Load[T],
      P1, P2, P3);
    if TT > Result then
      Result := TT;
  end;
end;

function ColdMechEval(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  Ctx: TColdMechCtx;
  D: TColdData;
  T, K: Integer;
  TT, Pred, R, W, Sse: Double;
begin
  Ctx := TColdMechCtx(func_data^);
  D := Ctx.D^;
  Sse := 0;
  TT := D.TempMeas[Ctx.Lo];
  for T := Ctx.Lo + 1 to Ctx.Hi do
  begin
    TT := ColdStep(D.Ambient[T], TT, D.Comp[T], D.Door[T], D.Load[T],
      x[0], x[1], x[2]);
    Pred := TT;
    R := Pred - D.TempMeas[T];
    W := Power(0.96, Ctx.Hi - T);
    Sse := Sse + W * 0.15 * 0.15 * (Sqrt(1.0 + Sqr(R / 0.15)) - 1.0) * 2.0;
  end;
end;

procedure ColdFitMech(const D: TColdData; const Lo, Hi: Integer;
  var P1, P2, P3: Double; var Ok: Boolean);
var
  Ctx: TColdMechCtx;
  Opt: TNloptOpt;
  X: TLVec;
  Best: Double;
begin
  Ok := False;
  if Hi <= Lo + 20 then
    Exit;
  Ctx.D := @D;
  Ctx.Lo := Lo;
  Ctx.Hi := Hi;
  Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, 3);
  try
    Opt.Set_Lower_Bound(0, 0.0002);   { a, leak }
    Opt.Set_Upper_Bound(0, 0.0100);
    Opt.Set_Lower_Bound(1, 0.0200);    { b, compressor }
    Opt.Set_Upper_bound(1, 0.4000);
    Opt.Set_Lower_Bound(2, 0.0010);    { c, door gain }
    Opt.Set_Upper_Bound(2, 0.0400);
    Opt.Set_Min_Objective(@ColdMechEval, @Ctx);
    Opt.Set_Maxeval(1200);
    Opt.Set_Xtol_Rel(1E-6);
    Opt.Set_Ftol_Rel(1E-9);
    SetLength(X, 3);
    X[0] := 0.0012;
    X[1] := 0.120;
    X[2] := 0.0100;
    Best := 0;
    Opt.Optimize(X, Best);
    P1 := X[0];
    P2 := X[1];
    P3 := X[2];
    Ok := True;
  finally
    Opt.Free;
  end;
end;

procedure ColdBuildR3(const D: TColdData; var F: TColdFit);
const
  CalWindow = 90;
  CalEvery = 60;
var
  T, A_, Lo, Hi: Integer;
  P1, P2, P3, Last1, Last2, Last3: Double;
  Ok, Fitted: Boolean;
begin
  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 0 to D.N - 1 do
    F.Fcast[T] := D.TempMeas[T];
  Fitted := False;
  Last1 := 0; Last2 := 0; Last3 := 0;
  for A_ := CalWindow + 1 to D.N - 1 do
    if ((A_ - CalWindow - 1) mod CalEvery) = 0 then
    begin
      Lo := Max(0, A_ - CalWindow);
      Hi := A_ - 1;
      ColdFitMech(D, Lo, Hi, P1, P2, P3, Ok);
      if Ok then
      begin
        Last1 := P1;
        Last2 := P2;
        Last3 := P3;
        Fitted := True;
        F.Params := 3;
      end;
      if not Fitted then
        Continue;
      for T := A_ to Min(A_ + CalEvery - 1, D.N - 1) do
      begin
        if T < D.N - 1 then
          F.Fcast[T] := ColdSimMax(D, T, Last1, Last2, Last3);
      end;
    end;
  if not Fitted then
    Exit;
  for T := CalWindow + 1 to D.N - ColdHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > ColdHigh;
  F.Ok := True;
end;

{ R4: RBF SVR on the same nine signals. }
const
  ColdSvrNF = 8;

procedure ColdSvrFeatures(const D: TColdData; const T: Integer;
  out V: TArray<Double>);
var
  P, DoorMin: Integer;
begin
  DoorMin := 0;
  for P := Max(0, T - 9) to T do
    if D.Door[P] > 0.5 then
      Inc(DoorMin);
  SetLength(V, ColdSvrNF);
  V[0] := D.TempMeas[T];
  V[1] := ColdMean5(D, T);
  V[2] := ColdMean5(D, T) - ColdMean5(D, Max(0, T - 10));
  V[3] := D.Ambient[T];
  V[4] := D.Comp[T];
  V[5] := DoorMin;
  V[6] := D.Load[T];
  V[7] := D.TempMeas[T] - D.Ambient[T];
end;

procedure ColdBuildR4(const D: TColdData; var F: TColdFit);
const
  { One training row every three minutes: the logger writes 60 rows an hour
    and the cabinet moves slowly, so the extra rows only cost kernel time. }
  Stride = 3;
var
  Mean_, Std_: TArray<Double>;
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  V: TArray<Double>;
  Fn: TDecisionFunction;
  I, J, T, Count: Integer;
  Target: Double;

  function RowT(const Index: Integer): Integer;
  begin
    Result := 10 + Index * Stride;
  end;

begin
  Count := (ColdTrain - ColdHorizon - 10) div Stride;
  SetLength(Mean_, ColdSvrNF);
  SetLength(Std_, ColdSvrNF);
  for J := 0 to ColdSvrNF - 1 do
  begin
    Mean_[J] := 0;
    Std_[J] := 0;
  end;
  for I := 0 to Count - 1 do
  begin
    ColdSvrFeatures(D, RowT(I), V);
    for J := 0 to ColdSvrNF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to ColdSvrNF - 1 do
    Mean_[J] := Mean_[J] / Count;
  for I := 0 to Count - 1 do
  begin
    ColdSvrFeatures(D, RowT(I), V);
    for J := 0 to ColdSvrNF - 1 do
      Std_[J] := Std_[J] + Sqr(V[J] - Mean_[J]);
  end;
  for J := 0 to ColdSvrNF - 1 do
  begin
    Std_[J] := Sqrt(Std_[J] / Count);
    if Std_[J] < 1E-6 then
      Std_[J] := 1.0;
  end;

  SetLength(S, Count, ColdSvrNF);
  SetLength(Y, Count);
  for I := 0 to Count - 1 do
  begin
    ColdSvrFeatures(D, RowT(I), V);
    SetLength(Row, ColdSvrNF);
    for J := 0 to ColdSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    S[I] := Copy(Row, 0, ColdSvrNF);
    Y[I] := ColdTruePeak(D, RowT(I), ColdHorizon);
  end;
  Fn := TrainSVR(S, Y, 6.0, 0.02, 0.30, ktRBF);

  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 10 to D.N - 1 do
  begin
    ColdSvrFeatures(D, T, V);
    SetLength(Row, ColdSvrNF);
    for J := 0 to ColdSvrNF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    Target := PredictSVR(Fn, Row);
    F.Fcast[T] := Target;
  end;
  for T := 0 to 9 do
    F.Fcast[T] := D.TempMeas[T];
  for T := 0 to D.N - ColdHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > ColdHigh;
  F.Params := ColdSvrNF;
  F.Ok := True;
end;
{ R5: thermal base plus SVR on the residual. }
procedure ColdBuildR5(const D: TColdData; const BaseFit: TColdFit;
  var F: TColdFit);
const
  NF = 4;
  { Same stride as R4: dense minute rows buy nothing but kernel time. }
  Stride = 3;
var
  S: TSamples;
  Y: TLabels;
  Row: TSample;
  V: array [0 .. NF - 1] of Double;
  Fn: TDecisionFunction;
  Mean_, Std_: array [0 .. NF - 1] of Double;
  I, J, T, Count: Integer;
  Target: Double;

  function RowT(const Index: Integer): Integer;
  begin
    Result := 10 + Index * Stride;
  end;

  procedure Feat(const At: Integer);
  var
    A_, P, DoorMin: Integer;
  begin
    A_ := Max(10, At);
    DoorMin := 0;
    for P := Max(0, A_ - 9) to A_ do
      if D.Door[P] > 0.5 then
        Inc(DoorMin);
    V[0] := D.TempMeas[A_] - BaseFit.Fcast[A_];
    V[1] := ColdMean5(D, A_) - ColdMean5(D, Max(0, A_ - 10));
    V[2] := DoorMin;
    V[3] := D.Comp[A_];
  end;

begin
  Count := (ColdTrain - ColdHorizon - 10) div Stride;
  for J := 0 to NF - 1 do
  begin
    Mean_[J] := 0;
    Std_[J] := 0;
  end;
  for I := 0 to Count - 1 do
  begin
    Feat(RowT(I));
    for J := 0 to NF - 1 do
      Mean_[J] := Mean_[J] + V[J];
  end;
  for J := 0 to NF - 1 do
    Mean_[J] := Mean_[J] / Count;
  for I := 0 to Count - 1 do
  begin
    Feat(RowT(I));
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
  for I := 0 to Count - 1 do
  begin
    Feat(RowT(I));
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    S[I] := Copy(Row, 0, NF);
    Y[I] := ColdTruePeak(D, RowT(I), ColdHorizon) - BaseFit.Fcast[RowT(I)];
  end;
  Fn := TrainSVR(S, Y, 2.0, 0.02, 0.30, ktRBF);

  SetLength(F.Fcast, D.N);
  SetLength(F.Alarm, D.N);
  for T := 10 to D.N - 1 do
  begin
    Feat(T);
    SetLength(Row, NF);
    for J := 0 to NF - 1 do
      Row[J] := (V[J] - Mean_[J]) / Std_[J];
    Target := BaseFit.Fcast[T] + PredictSVR(Fn, Row);
    F.Fcast[T] := Target;
  end;
  for T := 0 to 9 do
    F.Fcast[T] := D.TempMeas[T];
  for T := 0 to D.N - ColdHorizon - 1 do
    F.Alarm[T] := F.Fcast[T] > ColdHigh;
  F.Params := BaseFit.Params + NF;
  F.Ok := True;
end;
{ --------------------------------------------------------------------------
  Scoring
  -------------------------------------------------------------------------- }

function ColdMakeFit(const D: TColdData; const Route: Integer): TColdFit;
var
  T, StartT, Events, Caught, Quiet, FalseAlarm, FirstAlarm, K: Integer;
  Sse, LeadSum: Double;
  Sw: TZStopwatch;
  BaseFit: TColdFit;
  Hot: Boolean;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.TestStart := ColdTrain;
  Sw := TZStopwatch.StartNew;
  case Route of
    1: ColdBuildR1(D, Result);
    2: ColdBuildR2(D, Result);
    3: ColdBuildR3(D, Result);
    4: ColdBuildR4(D, Result);
  else
    begin
      ColdBuildR3(D, BaseFit);
      ColdBuildR5(D, BaseFit, Result);
    end;
  end;
  Sw.Stop;
  Result.Ms := Sw.ElapsedMilliseconds;
  if not Result.Ok then
    Exit;

  { Compare the prediction with the peak it was actually aiming at, over the
    whole test window: an alarm is a yes/no decision of its own, and folding it
    into the error hides which routes are merely mute. }
  Sse := 0;
  K := 0;
  for T := Result.TestStart to D.N - ColdHorizon - 1 do
  begin
    Sse := Sse + Sqr(ColdTruePeak(D, T, ColdHorizon) - Result.Fcast[T]);
    Inc(K);
  end;
  if K > 0 then
    Result.RMSE := Sqrt(Sse / K);

  { Event = first minute the true temperature crosses the upper limit. }
  Events := 0;
  Caught := 0;
  LeadSum := 0;
  Hot := D.TempTrue[Result.TestStart] > ColdHigh;
  T := Result.TestStart;
  while T < D.N do
  begin
    if (D.TempTrue[T] > ColdHigh) and (not Hot) then
    begin
      Inc(Events);
      StartT := T;
      FirstAlarm := -1;
      for K := Max(Result.TestStart, StartT - ColdHorizon) to StartT - 1 do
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
      while (T < D.N) and (D.TempTrue[T] > ColdHigh) do
        Inc(T);
      Hot := False;
      Continue;
    end;
    Hot := D.TempTrue[T] > ColdHigh;
    Inc(T);
  end;
  if Events > 0 then
    Result.HitRate := Caught / Events;

  { Quiet minutes: no excursion anywhere in the next horizon. }
  Quiet := 0;
  FalseAlarm := 0;
  for T := Result.TestStart to D.N - ColdHorizon - 1 do
  begin
    Hot := False;
    for K := T + 1 to T + ColdHorizon do
      if D.TempTrue[K] > ColdHigh then
      begin
        Hot := True;
        Break;
      end;
    if not Hot then
    begin
      Inc(Quiet);
      if Result.Alarm[T] then
        Inc(FalseAlarm);
    end;
  end;
  if Quiet > 0 then
    Result.FalseRate := FalseAlarm / Quiet;
  if Caught > 0 then
    Result.LeadMin := LeadSum / Caught;
  { Error is scaled by one degree: the sensor and the compressor band already
    live inside +-0.4 C, so 0.5 would charge every route twice for noise. }
  Result.Score := Result.HitRate - 0.30 * Result.FalseRate -
    0.10 * (Result.RMSE / 1.00);
end;

function ColdRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 十分钟斜率';
    2: Result := 'R2 线性回归';
    3: Result := 'R3 热平衡机理 NLOPT';
    4: Result := 'R4 RBF 核 SVR';
    5: Result := 'R5 机理 + SVR 残差';
  else
    Result := '?';
  end;
end;

end.




