unit Z.Industry.WindCurve;

{

  360 - a wind turbine power curve, five routes, one truth.

  The power curve is the contract between the operator and the grid: it turns a
  wind speed into kW, and the yearly energy (AEP) is the integral of that curve
  against the site's wind distribution.  A measured curve is always dirty -
  curtailment clips the top, stopped turbines put zeros in, icing halves whole
  days - and a plain least squares fit swallows all of it.

  The data here is synthetic so the truth is known: 2000 ten-minute records
  drawn from a Weibull site, and a four parameter logistic curve
  (Pmax, v0, s, offset) with Pmax 5200 kW, v0 9.2 m/s, s 1.35 m/s.  Three kinds
  of dirty record are injected on purpose: 8% curtailment, 5% stop, 3% icing,
  plus a few dead sensor spikes.

  Five routes, all scored against the truth curve and the truth AEP:

    R1  IEC style speed bins, mean power per bin
    R2  the logistic curve, solved with a hand written Levenberg-Marquardt
    R3  the logistic curve, NLOPT Nelder-Mead, Huber loss
    R4  the logistic curve, NLOPT SLSQP, analytic gradient, Huber loss
    R5  residual space DBSCAN (drops the dirty records), then NLOPT BOBYQA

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
  Z.Learn.NLOPT, Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT.NelderMead,
  Z.Learn.NLOPT.BOBYQA,
  Z.Learn.NLOPT.SLSQP,
  Z.Learn.DBSCAN;

const
  WcPoints = 2000;
  WcRoutes = 5;
  WcParCount = 4;
  WcPmax = 5200.0;
  WcV0 = 9.2;
  WcS = 1.35;
  WcCutIn = 3.0;
  WcCutOut = 25.0;
  WcWeibullK = 2.0;
  WcWeibullC = 7.0;
  WcCurtail = 0.55;
  WcHuberDelta = 300.0;

type
  TWcData = record
    V: TArray<Double>;
    P: TArray<Double>;
    N: Integer;
    Curtailed: Integer;
    Stopped: Integer;
    Iced: Integer;
  end;

  TWcFit = record
    Ok: Boolean;
    Route: Integer;
    Par: TArray<Double>;
    RmseTruth: Double;
    AepDev: Double;
    Inliers: Integer;
    Rejects: Integer;
    Ms: Double;
    Res: Integer;
    Evals: Integer;
  end;

var
  WcCleanEps: Double;
  WcClipSig: Double;
  WcMaxEval: Integer;

function WcTruthPar: TArray<Double>;
function WcMakeData: TWcData;
function WcPower(const Par: TArray<Double>; const V: Double): Double;
function WcSampleTruth(const V: Double): Double;
function WcAEP(const Par: TArray<Double>): Double;
function WcFit(const D: TWcData; const Route: Integer): TWcFit;
function WcRouteName(const Route: Integer): string;
function WcRouteSteps(const Route: Integer): string;
function WcBinCurve(const D: TWcData; out Vc, Pc: TArray<Double>): Integer;
function WcBinLookup(const Vc, Pc: TArray<Double>; const V: Double): Double;
function WcPct(const Value: Double): string;

implementation

type
  PWcData = ^TWcData;
  TWcCtx = record
    D: PWcData;
    Huber: Boolean;
    Count: Integer;
  end;
  PWcCtx = ^TWcCtx;

function WcHash(const A, B, Salt: Cardinal): Cardinal;
var
  H: Cardinal;
begin
  H := A * 73856093 xor B * 19349663 xor Salt * 83492791;
  H := (H xor (H shr 15)) * 2654435761;
  H := H xor (H shr 13);
  Result := H;
end;

function WcHash01(const A, B, Salt: Cardinal): Double;
begin
  Result := (WcHash(A, B, Salt) mod 100000) / 100000.0;
end;

function WcTruthPar: TArray<Double>;
begin
  SetLength(Result, WcParCount);
  Result[0] := WcPmax;
  Result[1] := WcV0;
  Result[2] := WcS;
  Result[3] := 0.0;
end;

function WcPower(const Par: TArray<Double>; const V: Double): Double;
var
  Eu: Double;
begin
  if V <= WcCutIn then
      Exit(0);
  if V >= WcCutOut then
      Exit(0);
  if Par[2] <= 0 then
      Exit(Par[3]);
  Eu := (V - Par[1]) / Par[2];
  if Eu > 40 then
      Result := Par[3] + Par[0]
  else if Eu < -40 then
      Result := Par[3]
  else
      Result := Par[3] + Par[0] / (1 + Exp(-Eu));
end;

function WcSampleTruth(const V: Double): Double;
begin
  Result := WcPower(WcTruthPar, V);
end;

function WcPDF(const V: Double): Double;
begin
  if V <= 0 then
      Exit(0);
  Result := (WcWeibullK / WcWeibullC)
    * Power(V / WcWeibullC, WcWeibullK - 1)
    * Exp(-Power(V / WcWeibullC, WcWeibullK));
end;

function WcAEP(const Par: TArray<Double>): Double;
var
  V, Sum, Fv: Double;
begin
  Sum := 0;
  V := 0;
  while V <= WcCutOut do
    begin
      Fv := WcPower(Par, V);
      Sum := Sum + Fv * WcPDF(V) * 0.02;
      V := V + 0.02;
    end;
  Result := 8760 * Sum;
end;

{ ---- data --------------------------------------------------------------- }

function WcMakeData: TWcData;
var
  I, Kind, Spike: Integer;
  U, V, Pw, Noise: Double;
begin
  Result.N := WcPoints;
  SetLength(Result.V, WcPoints);
  SetLength(Result.P, WcPoints);
  Result.Curtailed := 0;
  Result.Stopped := 0;
  Result.Iced := 0;
  for I := 0 to WcPoints - 1 do
    begin
      U := WcHash01(I, 1, 11);
      if U < 0.001 then
          U := 0.001;
      V := WcWeibullC * Power(-Ln(1 - U), 1 / WcWeibullK);
      if V > 24.9 then
          V := 24.9;
      Pw := WcSampleTruth(V);
      Noise := 0.05 * (WcHash01(I, 2, 22) - 0.5) * 2 + 30 * (WcHash01(I, 3, 33) - 0.5) * 2;
      Pw := Pw * (1 + Noise / 100);
      if Pw < 0 then
          Pw := 0;

      Kind := Integer(WcHash(I, 4, 44) mod 1000);
      if Kind < 80 then
        begin
          if V > WcCutIn then
              Pw := Min(Pw, WcCurtail * WcPmax);
          Inc(Result.Curtailed);
        end
      else if Kind < 130 then
        begin
          Pw := 0;
          Inc(Result.Stopped);
        end
      else if Kind < 160 then
        begin
          Pw := 0.60 * Pw;
          Inc(Result.Iced);
        end;

      Spike := 0;
      while (Spike < 3) and (WcHash01(I, 5, 55) < 0.004) do
        begin
          Pw := Pw + 400 * (WcHash01(I, 6, 66) - 0.5);
          Inc(Spike);
        end;
      if Pw < 0 then
          Pw := 0;

      Result.V[I] := V;
      Result.P[I] := Pw;
    end;
end;

{ ---- loss --------------------------------------------------------------- }

function WcLoss(const D: PWcData; const Par: TArray<Double>;
  const Huber: Boolean): Double;
var
  I: Integer;
  Rr, Aa, Sum: Double;
begin
  Sum := 0;
  for I := 0 to D.N - 1 do
    begin
      Rr := WcPower(Par, D.V[I]) - D.P[I];
      if Huber then
        begin
          Aa := Abs(Rr);
          if Aa <= WcHuberDelta then
              Sum := Sum + 0.5 * Rr * Rr
          else
              Sum := Sum + WcHuberDelta * (Aa - 0.5 * WcHuberDelta);
        end
      else
          Sum := Sum + 0.5 * Rr * Rr;
    end;
  if D.N > 0 then
      Result := Sum / D.N
  else
      Result := 1.0E30;
end;

function WcObj(const n: Integer; const x: PLFloat; const grad: PLFloat;
  const func_data: Pointer): Double;
var
  Par: TArray<Double>;
  Ctx: PWcCtx;
  I, K: Integer;
  Rr, Aa, Wt, Sg, Eu, Dv0, Ds, Sc: Double;
begin
  Ctx := PWcCtx(func_data);
  Inc(Ctx^.Count);
  SetLength(Par, n);
  for K := 0 to n - 1 do
      Par[K] := x[K];

  if grad = nil then
    begin
      Result := WcLoss(Ctx^.D, Par, Ctx^.Huber);
      Exit;
    end;

  for K := 0 to n - 1 do
      grad[K] := 0;
  for I := 0 to Ctx^.D.N - 1 do
    begin
      Eu := (Ctx^.D.V[I] - Par[1]) / Par[2];
      if Eu > 40 then
          Sg := 1.0
      else if Eu < -40 then
          Sg := 0.0
      else
          Sg := 1 / (1 + Exp(-Eu));
      Rr := Par[3] + Par[0] * Sg - Ctx^.D.P[I];
      if Ctx^.Huber then
        begin
          Aa := Abs(Rr);
          if Aa <= WcHuberDelta then
              Wt := 1.0
          else
              Wt := WcHuberDelta / Aa;
        end
      else
          Wt := 1.0;
      Dv0 := Par[0] * Sg * (1 - Sg) * (-1) / Par[2];
      Ds := Par[0] * Sg * (1 - Sg) * (Par[1] - Ctx^.D.V[I]) / (Par[2] * Par[2]);
      Sc := Rr * Wt / Ctx^.D.N;
      grad[0] := grad[0] + Sc * Sg;
      grad[1] := grad[1] + Sc * Dv0;
      grad[2] := grad[2] + Sc * Ds;
      grad[3] := grad[3] + Sc;
    end;
  Result := WcLoss(Ctx^.D, Par, Ctx^.Huber);
end;

{ ---- R1: IEC style bins ------------------------------------------------- }

function WcBinCurve(const D: TWcData; out Vc, Pc: TArray<Double>): Integer;
var
  I, B, Used: Integer;
  Sum: array [0 .. 25] of Double;
  Cnt: array [0 .. 25] of Integer;
begin
  for B := 0 to 25 do
    begin
      Sum[B] := 0;
      Cnt[B] := 0;
    end;
  for I := 0 to D.N - 1 do
    begin
      B := Trunc(D.V[I]);
      if B > 25 then
          B := 25;
      Sum[B] := Sum[B] + D.P[I];
      Inc(Cnt[B]);
    end;
  SetLength(Vc, 0);
  SetLength(Pc, 0);
  for B := 0 to 25 do
    if Cnt[B] >= 3 then
      begin
        Used := Length(Vc);
        SetLength(Vc, Used + 1);
        SetLength(Pc, Used + 1);
        Vc[Used] := B + 0.5;
        Pc[Used] := Sum[B] / Cnt[B];
      end;
  Result := Length(Vc);
end;

function WcBinLookup(const Vc, Pc: TArray<Double>; const V: Double): Double;
var
  I, Hi: Integer;
begin
  if Length(Vc) = 0 then
      Exit(0);
  if V <= Vc[0] then
      Exit(Pc[0]);
  if V >= Vc[High(Vc)] then
      Exit(Pc[High(Vc)]);
  Hi := 1;
  while (Hi < High(Vc)) and (Vc[Hi] < V) do
      Inc(Hi);
  I := Hi - 1;
  if Vc[Hi] - Vc[I] <= 0 then
      Exit(Pc[I]);
  Result := Pc[I] + (Pc[Hi] - Pc[I]) * (V - Vc[I]) / (Vc[Hi] - Vc[I]);
end;

{ ---- R2: Levenberg-Marquardt, written here so one route is ours ---------- }

function WcSolve4(const A, Bv: TArray<Double>; out Sol: array of Double): Boolean;
var
  M: array [0 .. 3, 0 .. 4] of Double;
  I, J, K, Piv: Integer;
  T, Fv: Double;
begin
  for I := 0 to 3 do
    begin
      for J := 0 to 3 do
          M[I, J] := A[I * 4 + J];
      M[I, 4] := Bv[I];
    end;
  Result := True;
  for I := 0 to 3 do
    begin
      Piv := I;
      for K := I + 1 to 3 do
          if Abs(M[K, I]) > Abs(M[Piv, I]) then
              Piv := K;
      if Abs(M[Piv, I]) < 1.0E-14 then
        begin
          Result := False;
          Exit;
        end;
      if Piv <> I then
        for J := 0 to 4 do
          begin
            T := M[I, J];
            M[I, J] := M[Piv, J];
            M[Piv, J] := T;
          end;
      for K := I + 1 to 3 do
        begin
          Fv := M[K, I] / M[I, I];
          for J := I to 4 do
              M[K, J] := M[K, J] - Fv * M[I, J];
        end;
    end;
  for I := 3 downto 0 do
    begin
      T := M[I, 4];
      for J := I + 1 to 3 do
          T := T - M[I, J] * Sol[J];
      Sol[I] := T / M[I, I];
    end;
end;

function WcLM(const D: TWcData; const Start: TArray<Double>): TArray<Double>;
var
  Par, Trial: TArray<Double>;
  J, Nt, A, Bv: TArray<Double>;
  Step: array [0 .. 3] of Double;
  I, K, L, Iter: Integer;
  Rv, Eu, Sg, Lam, Base, TryVal: Double;
  Improved: Boolean;
begin
  SetLength(Par, WcParCount);
  SetLength(Trial, WcParCount);
  SetLength(J, D.N * WcParCount);
  SetLength(Nt, WcParCount * WcParCount);
  SetLength(A, WcParCount * WcParCount);
  SetLength(Bv, WcParCount);
  for K := 0 to 3 do
      Par[K] := Start[K];
  Lam := 0.01;
  Base := WcLoss(@D, Par, False);
  for Iter := 1 to 80 do
    begin
      for K := 0 to 3 do
          Bv[K] := 0;
      for I := 0 to D.N - 1 do
        begin
          Eu := (D.V[I] - Par[1]) / Par[2];
          if Eu > 40 then
              Sg := 1.0
          else if Eu < -40 then
              Sg := 0.0
          else
              Sg := 1 / (1 + Exp(-Eu));
          J[I * WcParCount + 0] := Sg;
          J[I * WcParCount + 1] := Par[0] * Sg * (1 - Sg) * (-1) / Par[2];
          J[I * WcParCount + 2] := Par[0] * Sg * (1 - Sg) * (Par[1] - D.V[I]) / (Par[2] * Par[2]);
          J[I * WcParCount + 3] := 1.0;
          Rv := Par[3] + Par[0] * Sg - D.P[I];
          for K := 0 to 3 do
              Bv[K] := Bv[K] - J[I * WcParCount + K] * Rv;
        end;
      for K := 0 to 15 do
          Nt[K] := 0;
      for I := 0 to D.N - 1 do
        for K := 0 to 3 do
          for L := 0 to 3 do
              Nt[K * 4 + L] := Nt[K * 4 + L] + J[I * WcParCount + K] * J[I * WcParCount + L];
      for K := 0 to 15 do
          A[K] := Nt[K];
      for K := 0 to 3 do
          A[K * 4 + K] := Nt[K * 4 + K] * (1 + Lam) + 1.0E-9;
      for K := 0 to 3 do
          Step[K] := 0;
      if not WcSolve4(A, Bv, Step) then
          Break;
      Improved := False;
      for K := 0 to 3 do
          Trial[K] := Par[K] + Step[K];
      TryVal := WcLoss(@D, Trial, False);
      if TryVal < Base then
        begin
          for K := 0 to 3 do
              Par[K] := Trial[K];
          Improved := True;
          if (Base - TryVal) < 1.0E-4 * (1 + Base) then
            begin
              Break;
            end;
          Base := TryVal;
          Lam := Max(1.0E-7, Lam * 0.3);
        end;
      if not Improved then
        begin
          Lam := Lam * 4;
          if Lam > 1.0E7 then
              Break;
        end;
    end;
  Result := Par;
end;

{ ---- R5 step 1: residual space DBSCAN ------------------------------------ }

function WcClean(const D: TWcData; out Keep: TArray<Boolean>): Integer;
var
  M: TLMatrix;
  CP: TDBSCAN_MultiPoint_Array;
  Counts: TArray<Integer>;
  Vc, Pc: TArray<Double>;
  Row: TLVec;
  I, K, Big: Integer;
begin
  { Step 1: a coarse bin curve gives every record a place on the healthy
    envelope.  Step 2: cluster in (speed, residual) space - the dirty records
    are dense there as well (curtailment on a flat ceiling, stops on the zero
    line), but they sit far from the envelope once it is known.  Step 3: keep
    only the largest cluster; keeping every cluster would keep the curtailment
    band too, because it is dense enough to survive as a cluster of its own. }
  WcBinCurve(D, Vc, Pc);
  SetLength(M, D.N);
  SetLength(Row, 2);
  for I := 0 to D.N - 1 do
    begin
      Row[0] := D.V[I] / 25.0;
      { relative residual: the healthy scatter is multiplicative, a fixed
        kW scale would let a quiet 4 m/s bin and a noisy 12 m/s bin share one
        radius }
      Row[1] := (D.P[I] - WcBinLookup(Vc, Pc, D.V[I])) / (150 + 0.06 * Abs(D.P[I]));
      { a plain M[I] := Row aliases the same buffer for every row on this
        compiler, so every row would carry the last value; Copy forces a
        fresh row per record }
      M[I] := Copy(Row, 0, 2);
    end;
  CP := DBSCAN(M, WcCleanEps, 10);
  SetLength(Counts, 0);
  for I := 0 to D.N - 1 do
    begin
      K := CP[I].ClusterID;
      { ClusterID: -1 = noise, 0 = never assigned, 1.. = a real cluster }
      if K <= 0 then
          Continue;
      if Length(Counts) <= K then
          SetLength(Counts, K + 1);
      Inc(Counts[K]);
    end;
  Big := -1;
  for K := 0 to High(Counts) do
    if (Big < 0) or (Counts[K] > Counts[Big]) then
        Big := K;
  SetLength(Keep, D.N);
  Result := 0;
  for I := 0 to D.N - 1 do
    begin
      Keep[I] := (Big > 0) and (CP[I].ClusterID = Big);
      if Keep[I] then
          Inc(Result);
    end;
end;

{ ---- fitting dispatcher ------------------------------------------------- }

{ One NLOPT run with a three point multistart: the logistic is not convex in
  s, so a single start lands in a different valley depending on the seed. }
function WcNlopt(const D: TWcData; const Alg: TNloptAlgorithm;
  const Huber: Boolean; const Start: TArray<Double>;
  out Evals, ResCode: Integer): TArray<Double>;
var
  Sub: TWcData;
  Ctx: TWcCtx;
  Opt: TNloptOpt;
  X: TLVec;
  Fv, BestVal: Double;
  I, K: Integer;
  Res: TNloptResult;
begin
  Sub := D;
  Ctx.D := @Sub;
  Ctx.Huber := Huber;
  Ctx.Count := 0;
  ResCode := 0;
  Opt := TNloptOpt.Create(Alg, WcParCount);
  try
    Opt.Set_Min_Objective(@WcObj, @Ctx);
    Opt.Set_Lower_Bound(0, 3000);
    Opt.Set_Upper_Bound(0, 8000);
    Opt.Set_Lower_Bound(1, 5);
    Opt.Set_Upper_Bound(1, 14);
    Opt.Set_Lower_Bound(2, 0.5);
    Opt.Set_Upper_Bound(2, 4);
    Opt.Set_Lower_Bound(3, -300);
    Opt.Set_Upper_Bound(3, 300);
    Opt.Set_Maxeval(WcMaxEval);
    Opt.Set_Xtol_Rel(1.0E-7);
    Opt.Set_Ftol_Rel(1.0E-10);
    SetLength(X, WcParCount);
    BestVal := 1.0E30;
    Result := Start;
    for K := 0 to 2 do
      begin
        X[0] := 4600 + K * 400;
        X[1] := 8.6 + K * 0.4;
        X[2] := 1.2 + K * 0.3;
        X[3] := 0;
        Fv := 1.0E30;
        Res := Opt.Optimize(X, Fv);
        ResCode := Res;
        if Fv < BestVal then
          begin
            BestVal := Fv;
            for I := 0 to WcParCount - 1 do
                Result[I] := X[I];
          end;
      end;
  finally
    Evals := Ctx.Count;
    Opt.Free;
  end;
end;

{ Drop every record that sits more than Sig relative residuals away from the
  curve itself - the envelope of pass one is contaminated, the model is not. }
function WcClipByModel(const D: TWcData; const Par: TArray<Double>;
  const Sig: Double; out Keep: TArray<Boolean>): Integer;
var
  I: Integer;
  Rr, Sc: Double;
begin
  SetLength(Keep, D.N);
  Result := 0;
  for I := 0 to D.N - 1 do
    begin
      Rr := WcPower(Par, D.V[I]) - D.P[I];
      Sc := 150 + 0.06 * Abs(D.P[I]);
      Keep[I] := Abs(Rr) / Sc <= Sig;
      if Keep[I] then
          Inc(Result);
    end;
end;

function WcSubset(const D: TWcData; const Keep: TArray<Boolean>): TWcData;
var
  I, K: Integer;
begin
  SetLength(Result.V, D.N);
  SetLength(Result.P, D.N);
  K := 0;
  for I := 0 to D.N - 1 do
    if Keep[I] then
      begin
        Result.V[K] := D.V[I];
        Result.P[K] := D.P[I];
        Inc(K);
      end;
  SetLength(Result.V, K);
  SetLength(Result.P, K);
  Result.N := K;
  Result.Curtailed := 0;
  Result.Stopped := 0;
  Result.Iced := 0;
end;

function WcFit(const D: TWcData; const Route: Integer): TWcFit;
var
  Vc, Pc: TArray<Double>;
  Par, Start: TArray<Double>;
  Keep: TArray<Boolean>;
  Sub: TWcData;
  Alg: TNloptAlgorithm;
  Watch: TZStopwatch;
  K, NIn, Evals, ResCode: Integer;
  TruthAEP, AepRoute, V: Double;
begin
  Result.Ok := False;
  Result.Route := Route;
  Result.Par := WcTruthPar;
  Result.RmseTruth := 0;
  Result.AepDev := 0;
  Result.Inliers := D.N;
  Result.Ms := 0;
  Result.Res := 0;
  Result.Evals := 0;
  Result.Rejects := 0;

  Watch := TZStopwatch.StartNew;

  SetLength(Start, WcParCount);
  Start[0] := 4800;
  Start[1] := 9.0;
  Start[2] := 1.5;
  Start[3] := 0;
  SetLength(Vc, 0);
  SetLength(Pc, 0);
  Par := Start;

  if Route = 1 then
    begin
      WcBinCurve(D, Vc, Pc);
      Result.Ok := Length(Vc) > 2;
    end
  else if Route = 2 then
    begin
      Par := WcLM(D, Start);
      Result.Ok := True;
    end
  else
    begin
      Sub := D;
      if Route = 5 then
        begin
          WcClean(D, Keep);
          Sub := WcSubset(D, Keep);
        end;
      case Route of
        3: Alg := nlopt_LN_NELDERMEAD;
        4: Alg := nlopt_LD_SLSQP;
      else
        Alg := nlopt_LN_BOBYQA;
      end;
      { routes 3 and 4 also switch the loss to Huber: the dirty records are a
        long but dense tail, one quadratic term per record would let them win }
      Par := WcNlopt(Sub, Alg, Route >= 3, Start, Evals, ResCode);
      Result.Ok := True;
      if Route = 5 then
        begin
          { the fit is done on the cleaned set; what is left is measured once
            more against the model itself, and reported instead of refitted.
            Refitting on clip two was measured and made the curve worse
            (asymmetric trim at rated), so the number stays a diagnostic. }
          NIn := WcClipByModel(Sub, Par, WcClipSig, Keep);
          Result.Rejects := Sub.N - NIn;
          Result.Inliers := Sub.N;
        end
      else
        begin
          Result.Inliers := D.N;
          Result.Rejects := 0;
        end;
      Result.Evals := Evals;
      Result.Res := ResCode;
    end;

  TruthAEP := WcAEP(WcTruthPar);
  if Route = 1 then
    begin
      AepRoute := 0;
      V := 0;
      while V <= WcCutOut do
        begin
          AepRoute := AepRoute + WcBinLookup(Vc, Pc, V) * WcPDF(V) * 0.02;
          V := V + 0.02;
        end;
      if TruthAEP > 0 then
          Result.AepDev := (8760 * AepRoute - TruthAEP) / TruthAEP;
    end
  else
    begin
      AepRoute := WcAEP(Par);
      if TruthAEP > 0 then
          Result.AepDev := (AepRoute - TruthAEP) / TruthAEP;
    end;

  { distance to the truth curve on a fixed speed grid, so all five routes are
    judged on the same yardstick }
  K := 0;
  V := 3.5;
  while V <= 24.0 do
    begin
      if Route = 1 then
          Result.RmseTruth := Result.RmseTruth + Sqr(WcBinLookup(Vc, Pc, V) - WcSampleTruth(V))
      else
          Result.RmseTruth := Result.RmseTruth + Sqr(WcPower(Par, V) - WcSampleTruth(V));
      Inc(K);
      V := V + 0.05;
    end;
  if K > 0 then
      Result.RmseTruth := Sqrt(Result.RmseTruth / K);

  Result.Par := Par;
  Watch.Stop;
  Result.Ms := Watch.Elapsed.TotalMilliseconds;
end;

function WcRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 speed bins (IEC)';
    2: Result := 'R2 logistic + LM';
    3: Result := 'R3 logistic + NelderMead';
    4: Result := 'R4 logistic + SLSQP';
  else
    Result := 'R5 DBSCAN + BOBYQA';
  end;
end;

function WcRouteSteps(const Route: Integer): string;
begin
  case Route of
    1: Result := 'Speed bins|Mean per bin|Piecewise curve';
    2: Result := 'Numeric Jacobian|Lam damping|4x4 solve';
    3: Result := 'NLOPT NelderMead|Huber loss|Bounds';
    4: Result := 'Analytic gradient|NLOPT SLSQP|Huber loss';
  else
    Result := 'Residual DBSCAN|Largest cluster|NLOPT BOBYQA';
  end;
end;

function WcPct(const Value: Double): string;
begin
  Result := Format('%.2f%%', [Value * 100]);
end;

initialization
  WcCleanEps := 0.7;
  WcClipSig := 2.5;
  WcMaxEval := 3000;

end.
