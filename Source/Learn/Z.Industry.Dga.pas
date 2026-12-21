unit Z.Industry.Dga;
{ Dissolved gas analysis (DGA) fault typing for power transformers.

  One pain point: the oil-gas ratios that every utility uses are rule tables
  with well-known blind zones, and different standards disagree.  We synthesise
  1400 samples with known fault type, then run five routes through the same
  test set: two ratio tables, one triangle zoning, one multi-class SVM and one
  multinomial logistic regression whose parameters are fitted by NLOPT.

  All numbers are deterministic: the same seed gives the same data. }


{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

{ Z.Define.inc ends by turning pointer math off, and this unit indexes raw
  pointers (PLFloat / PDouble arguments), so the feature is switched back
  on after the include. }
{$POINTERMATH ON}

interface

uses
  SysUtils, Math, Classes, Z.Diagnostics,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM,
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types, Z.Learn.NLOPT.SLSQP;

const
  DgN        = 1400;   // total samples
  DgTrainN   = 840;    // training split (60%)
  DgClasses  = 7;
  DgGases    = 5;      // H2, CH4, C2H2, C2H4, C2H6
  DgRoutes   = 5;

  DgNormal = 0;        // normal ageing
  DgPD     = 1;        // partial discharge
  DgD1     = 2;        // low energy discharge
  DgD2     = 3;        // high energy discharge (arc)
  DgT1     = 4;        // thermal, t < 150 C
  DgT2     = 5;        // thermal, 150..300 C
  DgT3     = 6;        // thermal, t > 300 C

type
  TDgData = record
    Gas: array of array of Double;   // raw concentration, uL/L
    Lab: array of Integer;           // truth class
    Mix: array of Boolean;           // mixed / superposed sample
    TrainIdx: TArray<Integer>;
    TestIdx: TArray<Integer>;
    Mean: array of Double;           // standardisation on log features
    Std: array of Double;
  end;

  TDgFit = record
    Ok: Boolean;
    Route: Integer;
    MacroF1: Double;
    BalAcc: Double;      // macro recall
    BlindRate: Double;   // share of "cannot tell" answers
    FalseAlarm: Double;  // normal judged as a fault
    Ms: Double;
    Params: Integer;     // learned parameters, 0 for rule routes
    Cm: TArray<Integer>; // confusion matrix, DgClasses * DgClasses
  end;

var
  DgSeed: Integer;          // data generator seed
  DgNoiseSigma: Double;     // log-normal noise on top of the class profile
  DgMixShare: Double;       // share of superposed samples
  DgL2: Double;             // L2 penalty of the logistic regression
  DgMaxEval: Integer;       // NLOPT evaluation budget

function DgClassNames: TArray<string>;
function DgGasNames: TArray<string>;
function DgRouteName(const Route: Integer): string;
function DgRouteSteps(const Route: Integer): string;

procedure DgMakeData(out D: TDgData);
function DgProfile(const AClass, AGas: Integer): Double;  // nominal uL/L
function DgMakeFit(const D: TDgData; const Route: Integer): TDgFit;
function DgPredictRule(const D: TDgData; const Route, I: Integer): Integer;
function DgPct(const V: Double): string;

implementation

{ ------------------------------------------------------------------ helpers }

function DgHash01(const ASeed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(ASeed) * 2654435761;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := (X mod 1000003) / 1000003.0;
end;

function DgGauss(const ASeed: Integer): Double;
var
  U1, U2: Double;
begin
  U1 := DgHash01(ASeed) + 1E-9;
  U2 := DgHash01(ASeed + 7919);
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function DgPct(const V: Double): string;
begin
  Result := Format('%.1f%%', [V * 100]);
end;

function DgClassNames: TArray<string>;
begin
  Result := TArray<string>.Create('正常', '局部放电', '低能放电', '高能放电',
    '低温过热', '中温过热', '高温过热');
end;

function DgGasNames: TArray<string>;
begin
  Result := TArray<string>.Create('H2', 'CH4', 'C2H2', 'C2H4', 'C2H6');
end;

function DgRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 IEC 三比值';
    2: Result := 'R2 Rogers 四比值';
    3: Result := 'R3 Duval 三角';
    4: Result := 'R4 多分类 SVM';
    5: Result := 'R5 NLOPT 逻辑回归';
  else
    Result := '?';
  end;
end;

function DgRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := '按 5 种气体算三个比值|查编码表 0/1/2|未命中的组合记为盲区';
    2: Result := '加 C2H6/CH4 第四个比值|按 Rogers 区间划分|区间重叠处取保守类';
    3: Result := 'CH4/C2H2/C2H4 归一化|按三角分区落点|落在边界带记为盲区';
    4: Result := '取 log10 浓度 + 标准化|RBF 核 7 类一对多|投票取最大';
    5: Result := '6 维特征 + 7 类 softmax|NLOPT SLSQP 最小化交叉熵|取最大后验';
  else
    Result := '';
  end;
end;

{ Nominal concentration (uL/L) per class and gas.  These are order-of-magnitude
  values taken from the classic DGA literature, not calibrated to any fleet. }
function DgProfile(const AClass, AGas: Integer): Double;
const
  // log10 of the nominal value, rows = class, cols = H2 CH4 C2H2 C2H4 C2H6
  Prof: array [0 .. DgClasses - 1, 0 .. DgGases - 1] of Double = (
    (1.55, 1.30, -0.40, 0.70, 0.95),  // normal
    (2.95, 1.65, 0.60, 1.08, 0.90),   // PD
    (2.08, 2.30, 1.95, 1.65, 1.34),   // D1
    (2.85, 2.10, 2.95, 2.35, 1.65),   // D2
    (2.00, 2.40, 0.30, 1.51, 1.95),   // T1
    (2.10, 2.60, 0.90, 2.20, 2.10),   // T2
    (2.30, 2.70, 1.60, 2.75, 2.18));  // T3
begin
  if (AClass < 0) or (AClass >= DgClasses) or (AGas < 0) or (AGas >= DgGases) then
    Exit(0);
  Result := Power(10, Prof[AClass, AGas]);
end;

{ --------------------------------------------------------------- data maker }

procedure DgMakeData(out D: TDgData);
var
  I, C, G, Src: Integer;
  Lg, MixW: Double;
  R: Double;
begin
  SetLength(D.Gas, DgN, DgGases);
  SetLength(D.Lab, DgN);
  SetLength(D.Mix, DgN);
  SetLength(D.Mean, DgGases);
  SetLength(D.Std, DgGases);

  for I := 0 to DgN - 1 do
  begin
    C := I mod DgClasses;                       // balanced 200 per class
    D.Lab[I] := C;
    // 12% of the samples are superposed with a neighbour class: the oil does
    // not read like a textbook case when two faults coexist.
    R := DgHash01(DgSeed + I * 131 + 17);
    D.Mix[I] := R < DgMixShare;
    if D.Mix[I] then
    begin
      Src := (C + 1 + Integer(Trunc(DgHash01(DgSeed + I * 977) * 3))) mod DgClasses;
      MixW := 0.30 + 0.25 * DgHash01(DgSeed + I * 613);
    end
    else
    begin
      Src := C;
      MixW := 0.0;
    end;

    for G := 0 to DgGases - 1 do
    begin
      Lg := Ln(DgProfile(C, G));
      if D.Mix[I] and (MixW > 0) then
        Lg := (1.0 - MixW) * Lg + MixW * Ln(DgProfile(Src, G));
      // measurement noise: log-normal, sigma scaled by DgNoiseSigma
      Lg := Lg + DgNoiseSigma * DgGauss(DgSeed + I * 37 + G * 7919);
      D.Gas[I][G] := Exp(Lg);
      if D.Gas[I][G] < 0.1 then
        D.Gas[I][G] := 0.1;
    end;
  end;

  // deterministic split: every fifth sample goes to test -> 280 test samples
  SetLength(D.TrainIdx, 0);
  SetLength(D.TestIdx, 0);
  for I := 0 to DgN - 1 do
    if (I mod 5) = 0 then
    begin
      SetLength(D.TestIdx, Length(D.TestIdx) + 1);
      D.TestIdx[High(D.TestIdx)] := I;
    end
    else
    begin
      SetLength(D.TrainIdx, Length(D.TrainIdx) + 1);
      D.TrainIdx[High(D.TrainIdx)] := I;
    end;

  // standardisation from the training split, on log10(g + 0.1)
  for G := 0 to DgGases - 1 do
  begin
    D.Mean[G] := 0;
    for I := 0 to High(D.TrainIdx) do
      D.Mean[G] := D.Mean[G] + Log10(D.Gas[D.TrainIdx[I]][G] + 0.1);
    D.Mean[G] := D.Mean[G] / Length(D.TrainIdx);
    D.Std[G] := 0;
    for I := 0 to High(D.TrainIdx) do
      D.Std[G] := D.Std[G] + Sqr(Log10(D.Gas[D.TrainIdx[I]][G] + 0.1) - D.Mean[G]);
    D.Std[G] := Sqrt(D.Std[G] / Length(D.TrainIdx));
    if D.Std[G] < 1E-6 then
      D.Std[G] := 1;
  end;
end;

{ ------------------------------------------------------------ ratio routes }

function DgIecCode(const Ratio: Double; const Kind: Integer): Integer;
// Kind 1 = C2H2/C2H4 ; 2 = CH4/H2 ; 3 = C2H4/C2H6
begin
  case Kind of
    1:
      if Ratio < 0.1 then
        Result := 0
      else if Ratio <= 3 then
        Result := 1
      else
        Result := 2;
    2:
      if Ratio < 0.1 then
        Result := 2
      else if Ratio <= 1 then
        Result := 0
      else
        Result := 1;
  else
    if Ratio < 0.1 then
      Result := 2
    else if Ratio <= 1 then
      Result := 0
    else if Ratio <= 3 then
      Result := 1
    else
      Result := 2;
  end;
end;

// Simplified mapping of the IEC three-ratio code table, read as fault physics:
//   C1 = C2H2/C2H4  (acetylene against ethylene: how much arcing)
//   C2 = CH4/H2     (methane against hydrogen: how much the arc energy is)
//   C3 = C2H4/C2H6  (ethylene against ethane: how hot the thermal fault is)
// Combinations that the standard leaves out are answered with -1 (blind).
function DgIecMap(const C1, C2, C3: Integer): Integer;
begin
  if C1 = 2 then Exit(DgD2);                      // acetylene dominant: arc
  if C1 = 1 then
  begin
    if (C2 = 2) and (C3 <= 1) then Exit(DgPD)     // H2 dominant, little heat
    else Exit(DgD1);                              // low energy discharge
  end;
  // no acetylene at all: the answer is thermal, ordered by C3
  if C2 = 2 then
  begin
    if C3 >= 2 then Exit(DgT3);
    Exit(DgPD);                                   // H2 dominant without heat
  end;
  if C3 = 2 then Exit(DgT3);
  if C3 = 1 then Exit(DgT2);
  if C2 = 1 then Exit(DgT1);
  Result := DgNormal;
end;

function DgPredictIec(const D: TDgData; const I: Integer): Integer;
var
  R1, R2, R3: Double;
begin
  R1 := D.Gas[I][2] / Max(D.Gas[I][3], 1E-6);
  R2 := D.Gas[I][1] / Max(D.Gas[I][0], 1E-6);
  R3 := D.Gas[I][3] / Max(D.Gas[I][4], 1E-6);
  if D.Gas[I][0] + D.Gas[I][1] + D.Gas[I][2] + D.Gas[I][3] + D.Gas[I][4] < 120 then
    Exit(DgNormal);                                  // below the significance floor
  Result := DgIecMap(DgIecCode(R1, 1), DgIecCode(R2, 2), DgIecCode(R3, 3));
end;

function DgPredictRogers(const D: TDgData; const I: Integer): Integer;
var
  R1, R2, R3, R4: Double;
begin
  R1 := D.Gas[I][2] / Max(D.Gas[I][3], 1E-6);   // C2H2 / C2H4
  R2 := D.Gas[I][1] / Max(D.Gas[I][0], 1E-6);   // CH4 / H2
  R3 := D.Gas[I][3] / Max(D.Gas[I][4], 1E-6);   // C2H4 / C2H6
  R4 := D.Gas[I][4] / Max(D.Gas[I][1], 1E-6);   // C2H6 / CH4

  if R1 > 3 then
    Exit(DgD2);                                  // heavy acetylene: arcing
  if R1 >= 0.1 then
  begin
    if R2 >= 1 then
      Exit(DgD1);                                // methane dominant: low energy
    Exit(DgPD);                                  // hydrogen dominant: partial discharge
  end;
  // no acetylene: thermal chain, ordered by the ethylene/ethane ratio
  if R3 > 3 then
    Exit(DgT3);
  if R3 >= 1 then
    Exit(DgT2);
  if R2 >= 1 then
    Exit(DgT1);
  if R4 > 0.6 then
    Result := -1                                // ethane rich, no heat: no confident call
  else
    Result := DgNormal;
end;

function DgPredictDuval(const D: TDgData; const I: Integer): Integer;
var
  PC2H2, PC2H4, Tot, AllGas: Double;
  G: Integer;
begin
  Tot := D.Gas[I][1] + D.Gas[I][2] + D.Gas[I][3];
  AllGas := 0;
  for G := 0 to DgGases - 1 do
    AllGas := AllGas + D.Gas[I][G];
  if (Tot <= 0) or (AllGas < 100) then
    Exit(DgNormal);                                   // below the "not significant" floor
  PC2H2 := D.Gas[I][2] / Tot * 100;
  PC2H4 := D.Gas[I][3] / Tot * 100;

  // Percentages are CH4 / C2H2 / C2H4 only: hydrogen, the main PD marker,
  // never enters the triangle.  This is the method, not a mistake of ours.
  if PC2H2 >= 13 then
    Exit(DgD2);
  if PC2H2 >= 4 then
  begin
    if PC2H4 >= 23 then
      Exit(-1);                                  // thermal + discharge zone: not modelled
    Exit(DgD1);
  end;
  if PC2H4 >= 50 then
    Exit(DgT3);
  if PC2H4 >= 20 then
    Exit(DgT2);
  Result := DgT1;
end;

{ ---------------------------------------------------------------- learning }

procedure DgFeatures(const D: TDgData; const I: Integer; out F: TSample);
var
  G: Integer;
begin
  SetLength(F, DgGases);
  for G := 0 to DgGases - 1 do
    F[G] := (Log10(D.Gas[I][G] + 0.1) - D.Mean[G]) / D.Std[G];
end;

function DgTrainSvm(const D: TDgData; out Ms: Double): TMultiClassClassifier;
var
  S: TSamples;
  Lb: TLabels;
  K, G: Integer;
  Sw: TZStopwatch;
begin
  SetLength(S, Length(D.TrainIdx), DgGases);
  SetLength(Lb, Length(D.TrainIdx));
  for K := 0 to High(D.TrainIdx) do
  begin
    for G := 0 to DgGases - 1 do
      S[K][G] := (Log10(D.Gas[D.TrainIdx[K]][G] + 0.1) - D.Mean[G]) / D.Std[G];
    Lb[K] := D.Lab[D.TrainIdx[K]];
  end;
  Sw := TZStopwatch.StartNew;
  Result := TrainMultiClassSVM(S, Lb, 10.0, 0.25, ktRBF);
  Ms := Sw.ElapsedMilliseconds;
end;

function DgPredictSvm(const C: TMultiClassClassifier; const D: TDgData; const I: Integer): Integer;
var
  F: TSample;
begin
  DgFeatures(D, I, F);
  Result := PredictMultiClassSVM(C, F);
end;

{ Multinomial logistic regression, DgClasses x DgGases weights + DgClasses
  biases, fitted by NLOPT SLSQP on the training split. }
type
  TDgLogitCtx = record
    D: ^TDgData;
    Lambda: Double;
    NPar: Integer;
    Calls: Integer;
  end;

function DgLogitNPar: Integer;
begin
  Result := DgClasses * DgGases + DgClasses;
end;

procedure DgSoftmax(const Z: array of Double; out P: array of Double);
var
  K: Integer;
  Mx, Sum: Double;
begin
  Mx := Z[0];
  for K := 1 to High(Z) do
    if Z[K] > Mx then
      Mx := Z[K];
  Sum := 0;
  for K := 0 to High(Z) do
  begin
    P[K] := Exp(Z[K] - Mx);
    Sum := Sum + P[K];
  end;
  for K := 0 to High(Z) do
    P[K] := P[K] / Sum;
end;

function DgLogitEval(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  Ctx: ^TDgLogitCtx;
  LPar, LGrad: PLFloat;
  K, G, C, J: Integer;
  Z, P: array [0 .. DgClasses - 1] of Double;
  W: PLFloat;
  Loss, Reg: Double;
  LabelIdx: Integer;
  DProb: array [0 .. DgClasses - 1] of Double;
  Idx: Integer;

  function ParamAt(const AClass, AGas: Integer): Double;
  begin
    if AGas < 0 then
      Result := LPar[DgClasses * DgGases + AClass]
    else
      Result := LPar[AClass * DgGases + AGas];
  end;

begin
  Ctx := func_data;
  LPar := x;
  LGrad := grad;
  Inc(Ctx^.Calls);
  W := LPar;
  Loss := 0;
  Reg := 0;
  for K := 0 to High(Ctx^.D^.TrainIdx) do
  begin
    Idx := Ctx^.D^.TrainIdx[K];
    // features inline to avoid an allocation per sample
    for C := 0 to DgClasses - 1 do
    begin
      Z[C] := 0;
      for G := 0 to DgGases - 1 do
        Z[C] := Z[C] + ParamAt(C, G) *
          ((Log10(Ctx^.D^.Gas[Idx][G] + 0.1) - Ctx^.D^.Mean[G]) / Ctx^.D^.Std[G]);
      Z[C] := Z[C] + ParamAt(C, -1);
    end;
    DgSoftmax(Z, P);
    LabelIdx := Ctx^.D^.Lab[Idx];
    Loss := Loss - Ln(Max(P[LabelIdx], 1E-12));
  end;
  Loss := Loss / Length(Ctx^.D^.TrainIdx);

  for J := 0 to DgLogitNPar - 1 do
    Reg := Reg + Sqr(W[J]);
  Reg := Ctx^.Lambda * Reg / 2;
  Result := Loss + Reg;

  if Assigned(LGrad) then
  begin
    for J := 0 to DgLogitNPar - 1 do
      LGrad[J] := 0;
    for K := 0 to High(Ctx^.D^.TrainIdx) do
    begin
      Idx := Ctx^.D^.TrainIdx[K];
      C := Ctx^.D^.Lab[Idx];
      for J := 0 to DgClasses - 1 do
      begin
        Z[J] := 0;
        for G := 0 to DgGases - 1 do
          Z[J] := Z[J] + ParamAt(J, G) *
            ((Log10(Ctx^.D^.Gas[Idx][G] + 0.1) - Ctx^.D^.Mean[G]) / Ctx^.D^.Std[G]);
        Z[J] := Z[J] + ParamAt(J, -1);
      end;
      DgSoftmax(Z, P);
      for J := 0 to DgClasses - 1 do
        DProb[J] := P[J];
      DProb[C] := DProb[C] - 1;   // d(-log p_c) / d z_j
      for J := 0 to DgClasses - 1 do
        for G := 0 to DgGases - 1 do
          LGrad[J * DgGases + G] := LGrad[J * DgGases + G] + DProb[J] *
            ((Log10(Ctx^.D^.Gas[Idx][G] + 0.1) - Ctx^.D^.Mean[G]) / Ctx^.D^.Std[G]);
      for J := 0 to DgClasses - 1 do
        LGrad[DgClasses * DgGases + J] := LGrad[DgClasses * DgGases + J] + DProb[J];
    end;
    for J := 0 to DgLogitNPar - 1 do
      LGrad[J] := LGrad[J] / Length(Ctx^.D^.TrainIdx) + Ctx^.Lambda * W[J];
  end;
end;

procedure DgTrainLogit(const D: TDgData; out W: TLVec; out Ms: Double);
var
  Ctx: TDgLogitCtx;
  Opt: TNloptOpt;
  X: TLVec;
  J: Integer;
  FBest: Double;
  Sw: TZStopwatch;
begin
  Ctx.D := @D;
  Ctx.Lambda := DgL2;
  Ctx.Calls := 0;
  Opt := TNloptOpt.Create(nlopt_LD_SLSQP, DgLogitNPar);
  try
    Opt.Set_Min_Objective(@DgLogitEval, @Ctx);
    Opt.Set_Maxeval(DgMaxEval);
    Opt.Set_Ftol_Rel(1E-9);
    Opt.Set_Xtol_Rel(1E-7);
    SetLength(X, DgLogitNPar);
    for J := 0 to DgLogitNPar - 1 do
      X[J] := 0;
    Sw := TZStopwatch.StartNew;
    FBest := 0;
    Opt.Optimize(X, FBest);
    Ms := Sw.ElapsedMilliseconds;
    SetLength(W, DgLogitNPar);
    for J := 0 to DgLogitNPar - 1 do
      W[J] := X[J];
  finally
    Opt.Free;
  end;
end;

function DgPredictLogit(const D: TDgData; const W: TLVec; const I: Integer): Integer;
var
  C, G, Best: Integer;
  Z: array [0 .. DgClasses - 1] of Double;
  P: array [0 .. DgClasses - 1] of Double;
begin
  for C := 0 to DgClasses - 1 do
  begin
    Z[C] := W[DgClasses * DgGases + C];
    for G := 0 to DgGases - 1 do
      Z[C] := Z[C] + W[C * DgGases + G] *
        ((Log10(D.Gas[I][G] + 0.1) - D.Mean[G]) / D.Std[G]);
  end;
  DgSoftmax(Z, P);
  Best := 0;
  for C := 1 to DgClasses - 1 do
    if P[C] > P[Best] then
      Best := C;
  Result := Best;
end;

{ ------------------------------------------------------------- evaluation }

function DgScore(const D: TDgData; const Pred: TArray<Integer>;
  out MacroF1, BalAcc, Blind, FalseAlarm: Double; out Cm: TArray<Integer>): Boolean;
var
  K, T, P, C: Integer;
  Tp, Fp, Fn, Sup, Hit, NormCnt, NormAlarm: Integer;
  F1Sum, RecSum: Double;
  BlindCnt: Integer;
  Denom: Double;
begin
  SetLength(Cm, DgClasses * DgClasses);
  for K := 0 to High(Cm) do
    Cm[K] := 0;
  BlindCnt := 0;
  NormCnt := 0;
  NormAlarm := 0;
  for K := 0 to High(D.TestIdx) do
  begin
    T := D.Lab[D.TestIdx[K]];
    P := Pred[K];
    if P < 0 then
    begin
      Inc(BlindCnt);
      Continue;
    end;
    Inc(Cm[T * DgClasses + P]);
  end;
  Blind := BlindCnt / Max(1, Length(D.TestIdx));

  F1Sum := 0;
  RecSum := 0;
  for C := 0 to DgClasses - 1 do
  begin
    Tp := 0; Fp := 0;
    for T := 0 to DgClasses - 1 do
    begin
      Hit := Cm[T * DgClasses + C];
      if T = C then
        Tp := Tp + Hit
      else
        Fp := Fp + Hit;
    end;
    // support from the truth column, including rows sent to "blind"
    Sup := 0;
    for K := 0 to High(D.TestIdx) do
      if D.Lab[D.TestIdx[K]] = C then
        Inc(Sup);
    Fn := Sup - Tp;
    Denom := 2 * Tp + Fp + Fn;
    if Denom > 0 then
      F1Sum := F1Sum + 2 * Tp / Denom;
    if Sup > 0 then
      RecSum := RecSum + Tp / Sup;
  end;
  MacroF1 := F1Sum / DgClasses;
  BalAcc := RecSum / DgClasses;

  for K := 0 to High(D.TestIdx) do
    if D.Lab[D.TestIdx[K]] = DgNormal then
    begin
      Inc(NormCnt);
      if (Pred[K] >= 0) and (Pred[K] <> DgNormal) then
        Inc(NormAlarm);
    end;
  if NormCnt > 0 then
    FalseAlarm := NormAlarm / NormCnt
  else
    FalseAlarm := 0;
  Result := True;
end;

function DgPredictRule(const D: TDgData; const Route, I: Integer): Integer;
begin
  case Route of
    1: Result := DgPredictIec(D, I);
    2: Result := DgPredictRogers(D, I);
    3: Result := DgPredictDuval(D, I);
  else
    Result := -1;
  end;
end;

function DgMakeFit(const D: TDgData; const Route: Integer): TDgFit;
var
  Pred: TArray<Integer>;
  K: Integer;
  SvmC: TMultiClassClassifier;
  W: TLVec;
  MsTrain: Double;
  SvmOk: Boolean;
  LogitOk: Boolean;
  Sw: TZStopwatch;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.Ok := False;
  SetLength(Pred, Length(D.TestIdx));
  SvmOk := False;
  LogitOk := False;
  MsTrain := 0;
  Sw := TZStopwatch.StartNew;

  case Route of
    1:
      for K := 0 to High(D.TestIdx) do
        Pred[K] := DgPredictIec(D, D.TestIdx[K]);
    2:
      for K := 0 to High(D.TestIdx) do
        Pred[K] := DgPredictRogers(D, D.TestIdx[K]);
    3:
      for K := 0 to High(D.TestIdx) do
        Pred[K] := DgPredictDuval(D, D.TestIdx[K]);
    4:
      begin
        SvmC := DgTrainSvm(D, MsTrain);
        for K := 0 to High(D.TestIdx) do
          Pred[K] := DgPredictSvm(SvmC, D, D.TestIdx[K]);
        SvmOk := True;
        Result.Params := 0;   // SVM: kernel expansion, no closed form parameter count
      end;
    5:
      begin
        DgTrainLogit(D, W, MsTrain);
        for K := 0 to High(D.TestIdx) do
          Pred[K] := DgPredictLogit(D, W, D.TestIdx[K]);
        LogitOk := True;
        Result.Params := DgLogitNPar;
      end;
  else
    Exit;
  end;

  DgScore(D, Pred, Result.MacroF1, Result.BalAcc, Result.BlindRate,
    Result.FalseAlarm, Result.Cm);
  Result.Ms := MsTrain + Sw.ElapsedMilliseconds;

  Result.Ok := (Route in [1, 2, 3]) or SvmOk or LogitOk;
end;

initialization
  DgSeed := 20261128;
  DgNoiseSigma := 0.26;
  DgMixShare := 0.20;
  DgL2 := 0.01;
  DgMaxEval := 3000;

end.
