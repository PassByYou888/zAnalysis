unit Z.Industry.DyeMatch;

{

  364 - dyehouse recipe matching: from a customer colour to three dye weights.

  A package dyehouse receives a colour standard (a reflectance curve measured
  on a spectrophotometer) and has to find the concentrations of three reactive
  dyes - cyan, magenta, yellow - that reproduce it on the substrate.  Every
  new shade costs a lab dip: 40 minutes, dye, water, energy, and a rerun when
  it misses.  The site averages 2.6 dips per shade because the recipe is still
  found by an experienced colourist plus a library of past recipes.

  Physics used here (deterministic):

    Kubelka-Munk mixing   KS_mix(l) = sum_i s_i(l)
    dye strength          s_i(l) = k_i(l) * c_i / (1 + b_i * c_i)
    reflectance           R = 1 + KS - sqrt(KS^2 + 2 KS)
    k_i(l)                = base + amp_i * exp(-((l - peak_i)/w_i)^2)
    Lab                   = CIE L*a*b* under a fitted D65 observer
    colour difference     = CIE76, dE = sqrt(dL^2 + da^2 + db^2)

  The (1 + b*c) term is the part the linear algebra route cannot see: it is
  dye saturation on the fibre.  It makes the K/S mixture non-linear at heavy
  shades, which is exactly where the lab burns its reruns.

  Five routes, same 360 work orders:

    R1  nearest neighbour in a library of 24 historical recipes
    R2  linear least squares in K/S space, saturation ignored
    R3  Kubelka-Munk model solved with NLOPT BOBYQA (pure dE)
    R4  RBF-SVR inverse map, Lab -> three concentrations
    R5  Kubelka-Munk with a dye-cost penalty on top of dE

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
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.BOBYQA;

const
  DyeWL = 31;                  { 400..700 nm, 10 nm steps }
  DyeWl0 = 400;
  DyeWlStep = 10;
  DyePig = 3;                  { cyan, magenta, yellow }
  DyeTargets = 360;            { 360 work orders, one per shade }
  DyeLibSize = 24;             { historical recipe library }
  DyeTrain = 400;              { synthetic recipes for the SVR route }
  DyeConcMin = 0.01;
  DyeConcMax = 4.00;
  DyeDEYes = 1.00;             { a lab dip within dE 1.0 is accepted }
  DyeBatches = 9000;           { shades per year }
  DyeDipCost = 120.0;          { CNY per lab dip }
  DyeRoutes = 5;

type
  TDyeR = array [0 .. DyeWL - 1] of Double;
  TDyeC = array [0 .. DyePig - 1] of Double;
  TDyeCArr = array of TDyeC;

  TDyeData = record
    N: Integer;
    Target: array of TDyeR;    { measured reflectance of the standard }
    TrueConc: array of TDyeC;  { the recipe that produced the standard }
    Month: array of Integer;
  end;

  TDyeFit = record
    Ok: Boolean;
    Route: Integer;
    MeanDE: Double;            { first dip, CIE76 }
    PassRate: Double;          { first dip within DyeDEYes }
    MeanRounds: Double;        { 1..3, correction rounds to pass }
    MeanCost: Double;          { total dye weight, g/L proxy }
    Ms: Int64;
    Violations: Integer;       { recipes clamped at a bound }
    DE: array of Double;       { per target, first dip }
    DE2: array of Double;      { per target, after one correction }
    Conc: array of TDyeC;
    Got: array of TDyeR;       { achieved reflectance, first dip }
    Score: Double;             { CNY saved per year, 1e4 }
  end;

  TDyeModel = record
    Trained: Boolean;
    Fn: array [0 .. DyePig - 1] of TDecisionFunction;
  end;

function DyeLab(const R: TDyeR; out L, A, B: Double): Boolean;
function DyeDE(const L1, A1, B1, L2, A2, B2: Double): Double;
function DyeSpectrum(const C: TDyeC): TDyeR;
procedure DyeMakeData(out D: TDyeData);
procedure DyeTrainModel(out M: TDyeModel);
function DyeMakeFit(const D: TDyeData; const Route: Integer;
  const M: TDyeModel): TDyeFit;
procedure DyeRank(var F: TDyeFit; const BaseRounds: Double);
function DyeRouteName(const Route: Integer): string;

implementation

function DyeHash01(const Seed: Integer): Double;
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

function DyeGauss(const Seed: Integer): Double;
var
  U1, U2: Double;
begin
  U1 := Max(1E-9, DyeHash01(Seed * 2 + 1));
  U2 := DyeHash01(Seed * 2 + 2);
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function DyeWave(const I: Integer): Double;
begin
  Result := DyeWl0 + I * DyeWlStep;
end;

{ Spectral absorption shape of each dye, per wavelength. }
function DyeK(const Pig, I: Integer): Double;
const
  Peak: array [0 .. 2] of Double = (640.0, 530.0, 450.0);
  Amp: array [0 .. 2] of Double = (2.20, 1.90, 2.00);
  Wid: array [0 .. 2] of Double = (65.0, 55.0, 50.0);
var
  L, T: Double;
begin
  L := DyeWave(I);
  T := (L - Peak[Pig]) / Wid[Pig];
  Result := 0.02 + Amp[Pig] * Exp(-T * T);
end;

function DyeSatB(const Pig: Integer): Double;
const
  B: array [0 .. 2] of Double = (0.12, 0.10, 0.14);
begin
  Result := B[Pig];
end;

{ Effective strength of the whole mixture, per wavelength. }
function DyeKSOf(const C: TDyeC): TDyeR;
var
  I, P: Integer;
  S: Double;
begin
  for I := 0 to DyeWL - 1 do
  begin
    S := 0;
    for P := 0 to DyePig - 1 do
      if C[P] > 0 then
        S := S + DyeK(P, I) * C[P] / (1.0 + DyeSatB(P) * C[P]);
    Result[I] := S;
  end;
end;

function DyeReflFromKS(const KS: Double): Double;
begin
  Result := 1.0 + KS - Sqrt(KS * KS + 2.0 * KS);
  if Result < 0.005 then
    Result := 0.005;
  if Result > 0.995 then
    Result := 0.995;
end;

function DyeSpectrum(const C: TDyeC): TDyeR;
var
  I: Integer;
  KS: TDyeR;
begin
  KS := DyeKSOf(C);
  for I := 0 to DyeWL - 1 do
    Result[I] := DyeReflFromKS(KS[I]);
end;

{ Dye strength drifts per lot: the plant's own model does not know F. }
function DyeSpectrumLot(const C, F: TDyeC): TDyeR;
var
  I, P: Integer;
  S, T: Double;
begin
  for I := 0 to DyeWL - 1 do
  begin
    S := 0;
    for P := 0 to DyePig - 1 do
      if C[P] > 0 then
      begin
        T := DyeK(P, I) * C[P] / (1.0 + DyeSatB(P) * C[P]);
        S := S + T * F[P];
      end;
    Result[I] := DyeReflFromKS(S);
  end;
end;

{ Fitted CIE 1931 2 degree observer plus an equal-energy white. }
function DyeCmf(const I: Integer; out Xb, Yb, Zb: Double): Boolean;
var
  L, T: Double;
begin
  L := DyeWave(I);
  T := (L - 600.0) / 55.0;
  Xb := Exp(-T * T);
  T := (L - 555.0) / 45.0;
  Yb := Exp(-T * T);
  T := (L - 450.0) / 40.0;
  Zb := Exp(-T * T);
  Result := True;
end;

function DyeF(const T: Double): Double;
begin
  if T > 0.008856 then
    Result := Power(T, 1.0 / 3.0)
  else
    Result := 7.787 * T + 16.0 / 116.0;
end;

function DyeLab(const R: TDyeR; out L, A, B: Double): Boolean;
var
  I: Integer;
  Xb, Yb, Zb, Sx, Sy, Sz, Sw, Xn, Yn, Zn: Double;
begin
  Sx := 0;
  Sy := 0;
  Sz := 0;
  Sw := 0;
  for I := 0 to DyeWL - 1 do
  begin
    DyeCmf(I, Xb, Yb, Zb);
    Sx := Sx + R[I] * Xb;
    Sy := Sy + R[I] * Yb;
    Sz := Sz + R[I] * Zb;
    Sw := Sw + Xb;
  end;
  if Sw <= 0 then
    Exit(False);
  Xn := Max(1E-4, Sx / Sw);
  Yn := Max(1E-4, Sy / Sw);
  Zn := Max(1E-4, Sz / Sw);
  L := 116.0 * DyeF(Yn) - 16.0;
  A := 500.0 * (DyeF(Xn) - DyeF(Yn));
  B := 200.0 * (DyeF(Yn) - DyeF(Zn));
  Result := True;
end;

function DyeDE(const L1, A1, B1, L2, A2, B2: Double): Double;
begin
  Result := Sqrt(Sqr(L1 - L2) + Sqr(A1 - A2) + Sqr(B1 - B2));
end;

procedure DyeMakeData(out D: TDyeData);
var
  I, P, M: Integer;
  C, F: TDyeC;
  R: TDyeR;
  K1: Double;
begin
  D.N := DyeTargets;
  SetLength(D.Target, D.N);
  SetLength(D.TrueConc, D.N);
  SetLength(D.Month, D.N);
  for I := 0 to D.N - 1 do
  begin
    for P := 0 to DyePig - 1 do
      C[P] := 0.08 + 2.92 * DyeHash01(I * 7 + P * 131 + 5);
    for P := 0 to DyePig - 1 do
      F[P] := 0.94 + 0.12 * DyeHash01(I * 17 + P * 313 + 88);
    R := DyeSpectrumLot(C, F);
    { Optical brightener on the substrate: a fixed bump no dye recipe can
      reproduce, because dyes only remove light. }
    for P := 0 to DyeWL - 1 do
    begin
      K1 := (DyeWave(P) - 450.0) / 35.0;
      R[P] := R[P] + 0.012 * Exp(-K1 * K1);
    end;
    for P := 0 to DyeWL - 1 do
      R[P] := Max(0.01, Min(0.99, R[P] + 0.004 * DyeGauss(I * 31 + P + 71)));
    D.Target[I] := R;
    D.TrueConc[I] := C;
    M := ((I * 12) div D.N) + 1;
    if M > 12 then
      M := 12;
    D.Month[I] := M;
  end;
end;

{ Historical recipe library: 24 shades spread over the colour solid. }
procedure DyeMakeLibrary(var Lib: TDyeCArr);
var
  I, P: Integer;
begin
  SetLength(Lib, DyeLibSize);
  for I := 0 to DyeLibSize - 1 do
    for P := 0 to DyePig - 1 do
      Lib[I][P] := 0.10 + 2.80 * DyeHash01(9001 + I * 37 + P * 211);
end;

procedure DyeSolve3(const A: array of Double; const Bv: array of Double;
  out X: TDyeC);
var
  M: array [0 .. 2, 0 .. 3] of Double;
  I, J, K, Piv: Integer;
  T, F: Double;
begin
  for I := 0 to 2 do
  begin
    for J := 0 to 2 do
      M[I, J] := A[I * 3 + J];
    M[I, 3] := Bv[I];
  end;
  for I := 0 to 2 do
  begin
    Piv := I;
    for J := I + 1 to 2 do
      if Abs(M[J, I]) > Abs(M[Piv, I]) then
        Piv := J;
    if Piv <> I then
      for J := 0 to 3 do
      begin
        T := M[I, J];
        M[I, J] := M[Piv, J];
        M[Piv, J] := T;
      end;
    if Abs(M[I, I]) < 1E-12 then
      M[I, I] := 1E-12;
    for J := I + 1 to 2 do
    begin
      F := M[J, I] / M[I, I];
      for K := I to 3 do
        M[J, K] := M[J, K] - F * M[I, K];
    end;
  end;
  for I := 2 downto 0 do
  begin
    T := M[I, 3];
    for J := I + 1 to 2 do
      T := T - M[I, J] * X[J];
    X[I] := T / M[I, I];
  end;
end;

procedure DyeClamp(var C: TDyeC; out Viol: Boolean);
var
  P: Integer;
begin
  Viol := False;
  for P := 0 to DyePig - 1 do
  begin
    if C[P] < DyeConcMin then
    begin
      C[P] := DyeConcMin;
      Viol := True;
    end;
    if C[P] > DyeConcMax then
    begin
      C[P] := DyeConcMax;
      Viol := True;
    end;
  end;
end;

{ R2: solve KS_target = sum c_i k_i by normal equations, saturation ignored. }
procedure DyeSolveLinear(const TargKS: TDyeR; out C: TDyeC; out Viol: Boolean);
var
  A: array [0 .. 8] of Double;
  Bv: array [0 .. 2] of Double;
  I, P, Q: Integer;
  K1, K2: Double;
begin
  for I := 0 to 8 do
    A[I] := 0;
  for I := 0 to 2 do
    Bv[I] := 0;
  for I := 0 to DyeWL - 1 do
  begin
    for P := 0 to DyePig - 1 do
    begin
      K1 := DyeK(P, I);
      Bv[P] := Bv[P] + TargKS[I] * K1;
      for Q := 0 to DyePig - 1 do
      begin
        K2 := DyeK(Q, I);
        A[P * 3 + Q] := A[P * 3 + Q] + K1 * K2;
      end;
    end;
  end;
  DyeSolve3(A, Bv, C);
  DyeClamp(C, Viol);
end;

type
  TDyeCtx = record
    L, A, B: Double;
    Targ: TDyeR;
    Lambda: Double;
    Prices: array [0 .. DyePig - 1] of Double;
  end;

{ Colour error that also punishes metamerism: the Lab difference alone is
  satisfied exactly by three dyes, so the whole-curve mismatch must count. }
function DyeCombined(const DE: Double; const R, Targ: TDyeR): Double;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to DyeWL - 1 do
    S := S + Sqr(R[I] - Targ[I]);
  S := 60.0 * Sqrt(S / DyeWL);
  Result := Sqrt(Sqr(DE) + Sqr(S));
end;

function DyeObjective(const N: Integer; const X: PLFloat;
  const Grad: PLFloat; const Data: Pointer): Double;
var
  Ctx: ^TDyeCtx;
  C: TDyeC;
  R: TDyeR;
  L, A, B, Cost, DEc: Double;
  P: Integer;
begin
  Ctx := Data;
  for P := 0 to DyePig - 1 do
    C[P] := X[P];
  R := DyeSpectrum(C);
  DyeLab(R, L, A, B);
  Cost := 0;
  for P := 0 to DyePig - 1 do
    Cost := Cost + C[P] * Ctx^.Prices[P];

  { A pure Lab fit is exactly determined by three dyes and would always
    reach zero; real matching has to follow the whole curve. }
  DEc := DyeCombined(DyeDE(L, A, B, Ctx^.L, Ctx^.A, Ctx^.B), R, Ctx^.Targ);
  if Ctx^.Lambda > 0 then
    { Cost mode: stay inside the shop tolerance, then buy the cheapest mix. }
    Result := 200.0 * Max(0.0, DEc - 0.90) + 0.60 * Cost
  else
    Result := DEc;
end;

function DyeSolveModel(const Targ: TDyeR; const TargL, TargA, TargB,
  Lambda: Double; out C: TDyeC; out Viol: Boolean): Boolean;
var
  Ctx: TDyeCtx;
  Opt: TNloptOpt;
  X: TLVec;
  FOpt: Double;
  P: Integer;
begin
  Ctx.Targ := Targ;
  Ctx.L := TargL;
  Ctx.A := TargA;
  Ctx.B := TargB;
  Ctx.Lambda := Lambda;
  Ctx.Prices[0] := 1.00;
  Ctx.Prices[1] := 1.70;
  Ctx.Prices[2] := 0.80;
  SetLength(X, DyePig);
  for P := 0 to DyePig - 1 do
    X[P] := 0.60;
  Opt := TNloptOpt.Create(nlopt_LN_BOBYQA, DyePig);
  try
    Opt.Set_Lower_Bounds1(DyeConcMin);
    Opt.Set_Upper_Bounds1(DyeConcMax);
    Opt.Set_Min_Objective(@DyeObjective, @Ctx);
    Opt.Set_Maxeval(400);
    Opt.Set_Xtol_Rel(1E-5);
    Opt.Optimize(X, FOpt);
  finally
    Opt.Free;
  end;
  for P := 0 to DyePig - 1 do
    C[P] := X[P];
  DyeClamp(C, Viol);
  Result := True;
end;

procedure DyeTrainModel(out M: TDyeModel);
var
  I, P, J: Integer;
  C: TDyeC;
  R: TDyeR;
  L, A, B: Double;
  Samples: TSamples;
  Targets: TLVec;
  N: Integer;
begin
  M.Trained := False;
  N := DyeTrain;
  SetLength(Samples, N);
  for I := 0 to N - 1 do
  begin
    SetLength(Samples[I], 3);
    for P := 0 to DyePig - 1 do
      C[P] := 0.05 + 3.90 * DyeHash01(5001 + I * 13 + P * 257);
    R := DyeSpectrum(C);
    for P := 0 to DyeWL - 1 do
      R[P] := Max(0.01, Min(0.99, R[P] + 0.004 * DyeGauss(I * 31 + P + 401)));
    DyeLab(R, L, A, B);
    Samples[I][0] := L / 100.0;
    Samples[I][1] := A / 100.0;
    Samples[I][2] := B / 100.0;
  end;
  for P := 0 to DyePig - 1 do
  begin
    SetLength(Targets, N);
    for I := 0 to N - 1 do
    begin
      for J := 0 to DyePig - 1 do
        C[J] := 0.05 + 3.90 * DyeHash01(5001 + I * 13 + J * 257);
      Targets[I] := C[P];
    end;
    M.Fn[P] := TrainSVR(Samples, Targets, 12.0, 0.05, 0.35, ktRBF);
  end;
  M.Trained := True;
end;

function DyeSolveSvr(const M: TDyeModel; const L, A, B: Double;
  out C: TDyeC; out Viol: Boolean): Boolean;
var
  Sample: TSample;
  P: Integer;
begin
  if not M.Trained then
    Exit(False);
  SetLength(Sample, 3);
  Sample[0] := L / 100.0;
  Sample[1] := A / 100.0;
  Sample[2] := B / 100.0;
  for P := 0 to DyePig - 1 do
    C[P] := PredictSVR(M.Fn[P], Sample);
  DyeClamp(C, Viol);
  Result := True;
end;

function DyeRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'library nearest neighbour';
    2: Result := 'linear least squares in K/S';
    3: Result := 'Kubelka-Munk + NLOPT';
    4: Result := 'RBF-SVR inverse map';
  else
    Result := 'Kubelka-Munk + cost penalty';
  end;
end;

function DyeMakeFit(const D: TDyeData; const Route: Integer;
  const M: TDyeModel): TDyeFit;
var
  I, T, P, Q: Integer;
  Stopwatch: TZStopwatch;
  C, C2: TDyeC;
  R: TDyeR;
  TargKS, ResKS: TDyeR;
  Delta: TDyeC;
  L, A, B, TL, TA, TB: Double;
  Viol, V2: Boolean;
  Lib: TDyeCArr;
  BestI, Pass, Rounds: Integer;
  DE1, SumDE, SumDE2, SumCost, BestDE: Double;
  A3: array [0 .. 8] of Double;
  B3: array [0 .. 2] of Double;
  K1, K2: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.Ok := True;
  SetLength(Result.DE, D.N);
  SetLength(Result.DE2, D.N);
  SetLength(Result.Conc, D.N);
  SetLength(Result.Got, D.N);
  if Route = 1 then
    DyeMakeLibrary(Lib)
  else
    SetLength(Lib, 0);

  Stopwatch := TZStopwatch.StartNew;
  SumDE := 0;
  SumDE2 := 0;
  SumCost := 0;
  Pass := 0;
  Rounds := 0;

  for I := 0 to D.N - 1 do
  begin
    DyeLab(D.Target[I], TL, TA, TB);
    { Target K/S comes from the measured standard, never from the truth. }
    for T := 0 to DyeWL - 1 do
    begin
      K1 := D.Target[I][T];
      if K1 >= 0.995 then
        TargKS[T] := 0
      else if K1 <= 0.005 then
        TargKS[T] := 4000.0
      else
        TargKS[T] := Sqr(1.0 - K1) / (2.0 * K1);
    end;

    Viol := False;
    case Route of
      1:
        begin
          BestDE := 1E18;
          BestI := 0;
          for T := 0 to DyeLibSize - 1 do
          begin
            R := DyeSpectrum(Lib[T]);
            DyeLab(R, L, A, B);
            DE1 := DyeDE(L, A, B, TL, TA, TB);
            if DE1 < BestDE then
            begin
              BestDE := DE1;
              BestI := T;
            end;
          end;
          C := Lib[BestI];
          if BestDE > 6.0 then
            Viol := True;
        end;
      2: DyeSolveLinear(TargKS, C, Viol);
      3: DyeSolveModel(D.Target[I], TL, TA, TB, 0.0, C, Viol);
      4:
        if not DyeSolveSvr(M, TL, TA, TB, C, Viol) then
        begin
          DyeSolveModel(D.Target[I], TL, TA, TB, 0.0, C, Viol);
          Result.Ok := False;
        end;
    else
      DyeSolveModel(D.Target[I], TL, TA, TB, 1.00, C, Viol);
    end;

    if Viol then
      Inc(Result.Violations);

    R := DyeSpectrum(C);
    Result.Got[I] := R;
    Result.Conc[I] := C;
    DyeLab(R, L, A, B);
    DE1 := DyeCombined(DyeDE(L, A, B, TL, TA, TB), R, D.Target[I]);
    Result.DE[I] := DE1;
    SumDE := SumDE + DE1;
    SumCost := SumCost + C[0] + C[1] + C[2];

    { One correction round, identical for every route: add dye according to
      the residual measured in K/S space. }
    for T := 0 to DyeWL - 1 do
    begin
      K1 := Max(0.01, Min(0.99, R[T] + 0.004 * DyeGauss(I * 31 + T + 1201)));
      if K1 >= 0.995 then
        ResKS[T] := TargKS[T]
      else
        ResKS[T] := TargKS[T] - Sqr(1.0 - K1) / (2.0 * K1);
    end;

    for P := 0 to 8 do
      A3[P] := 0;
    for P := 0 to 2 do
      B3[P] := 0;
    for T := 0 to DyeWL - 1 do
    begin
      for P := 0 to DyePig - 1 do
      begin
        K1 := DyeK(P, T);
        B3[P] := B3[P] + ResKS[T] * K1;
        for Q := 0 to DyePig - 1 do
        begin
          K2 := DyeK(Q, T);
          A3[P * 3 + Q] := A3[P * 3 + Q] + K1 * K2;
        end;
      end;
    end;
    DyeSolve3(A3, B3, Delta);
    for P := 0 to DyePig - 1 do
      C2[P] := C[P] + Delta[P];
    DyeClamp(C2, V2);
    R := DyeSpectrum(C2);
    DyeLab(R, L, A, B);
    Result.DE2[I] := DyeCombined(DyeDE(L, A, B, TL, TA, TB), R, D.Target[I]);
    SumDE2 := SumDE2 + Result.DE2[I];

    if DE1 <= DyeDEYes then
    begin
      Inc(Pass);
      Inc(Rounds, 1);
    end
    else if Result.DE2[I] <= DyeDEYes then
      Inc(Rounds, 2)
    else
      Inc(Rounds, 3);
  end;

  Stopwatch.Stop;
  Result.Ms := Stopwatch.ElapsedMilliseconds;
  Result.MeanDE := SumDE / D.N;
  Result.MeanCost := SumCost / D.N;
  Result.PassRate := Pass / D.N;
  Result.MeanRounds := Rounds / D.N;
end;

procedure DyeRank(var F: TDyeFit; const BaseRounds: Double);
const
  BaseCost = 4.60;
  CostPerUnit = 8.0;
var
  Saved, DyeSaved: Double;
begin
  Saved := (BaseRounds - F.MeanRounds) * DyeBatches * DyeDipCost;
  DyeSaved := (BaseCost - F.MeanCost) * DyeBatches * CostPerUnit;
  F.Score := (Saved + DyeSaved) / 10000.0;
end;

end.
