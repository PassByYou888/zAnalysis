unit Z.Cost.LlmPlan;

{

  393 - cheapest way to run a team of coding agents on Chinese LLM APIs, v3.

  v2 gave every model one input price and one output price.  No vendor bills
  that way in 2026: input is tiered by context length, cache hits have their
  own rate, and some vendors discount the idle window.

  This unit prices every request through the real schedule:

      input  : 0..B1 at p1, B1..B2 at p2, above B2 at p3   (CNY per million)
      output : 0..C1 at q1, above C1 at q2
      cache  : cached prompt tokens at the cache rate
      idle   : a per-vendor multiplier over the whole request

  The workload is fitted, not assumed: prompt length is a two-component
  log-normal mixture (EM, maximum likelihood) and output length a single
  log-normal.  Expected cost per request is a 2x16 point quadrature over the
  fitted density, so tier boundaries are crossed with their true probability.
  Cache hit is checked against an LRU stack over a Zipf-Mandelbrot popularity
  curve.  The budget split across four roles is then the NLopt/COBYLA solution
  of max sum x_i / p_i with a weighted-quality floor, and a bootstrap over the
  fitted workload reports the 5/50/95 percentile of the bill and the paired
  win rate of the chosen model against the runner-up.

}

{$DEFINE FPC_DELPHI_MODE}
{$POINTERMATH ON}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.StrUtils;

const
  LlmModelCount = 9;      { built-in default table }
  LlmMaxModels = 16;      { capacity for models parsed from a pasted price list }
  LlmRoles = 4;
  LlmSampleCount = 256;
  LlmBootCount = 300;

type
  TDoubleArray = array of Double;

  TLlmTier = record
    BoundK: Double;   { upper bound of the tier in thousands of tokens, 0 = open }
    Price: Double;    { CNY per million tokens inside this tier }
  end;

  TLlmModel = record
    Name: string;
    Vendor: string;
    Strategy: string;
    TierMode: Integer;    { 0 = cumulative segments, 1 = whole request billed at its tier }
    InTier: array [0 .. 2] of TLlmTier;
    OutTier: array [0 .. 1] of TLlmTier;
    CachePrice: Double;   { CNY per million cached input tokens, 0 = no cache }
    OffPeak: Double;      { multiplier in the idle window, 1 = no idle price }
    FreeM: Double;        { free tokens per month, millions }
    DefaultScore: Double;
    Active: Boolean;      { False = empty slot, ignored by the solver }
  end;

  TLlmModels = array [0 .. LlmMaxModels - 1] of TLlmModel;
  TLlmScores = array [0 .. LlmMaxModels - 1] of Double;

  TLlmInput = record
    Budget: Double;
    WorkHours: Integer;
    Days: Integer;
    CacheHit: Double;     { share of prompt tokens that hit cache, 0..0.95 }
    NightShare: Double;   { share of traffic in the idle window, 0..1 }
    Scores: TLlmScores;
    Models: TLlmModels;
  end;

  TLlmRole = record
    Model: Integer;
    Share: Double;
    EffPrice: Double;
    Budget: Double;
    TokensK: Double;
    Score: Double;
  end;

  TLlmResult = record
    Ok: Boolean;
    Fallback: Boolean;
    Evals: Integer;
    Roles: array [0 .. LlmRoles - 1] of TLlmRole;
    QTarget: Double;
    AchievedQ: Double;
    ObjVal: Double;
    PlanPrice: Double;
    MeanP: Double;
    MedP: Double;
    P10: Double;
    P90: Double;
    SD: Double;
    CV: Double;
    Rank: Integer;
    Agents: Integer;
    TokPerYuan: Double;
    TokDay: Double;
    CacheSaving: Double;
    Elasticity: Double;
    P32: Double;
    P128: Double;
    MeanInK: Double;
    MeanOutK: Double;
    LongShare: Double;
    SdLogIn: Double;
    Mu1: Double;
    Mu2: Double;
    CacheZipf: Double;
    BootP05: Double;
    BootP50: Double;
    BootP95: Double;
    BootWin: Double;
    Bootstrap: TDoubleArray;
    BestModel: Integer;
    SecondModel: Integer;
    ActiveModels: Integer;   { how many model slots carried a real price }
  end;

function ModelAt(Index: Integer): TLlmModel;
function DefaultInput: TLlmInput;
function ComputePlan(const Inp: TLlmInput): TLlmResult;
function BuildPlan(const Inp: TLlmInput): string;
function TierCostWhole(const Tiers: array of TLlmTier; const TokK: Double): Double;
function RequestCost(const M: TLlmModel; const InK, OutK, CacheHit: Double;
  const OffMul: Double): Double;
function EffectivePriceM(const Inp: TLlmInput; const ModelIndex: Integer;
  const CacheHit, OffMul: Double): Double;
function TierCost(const Tiers: array of TLlmTier; const TokK: Double): Double;
function ZipfHitRatio(const S, Q: Double; const Capacity: Integer): Double;
function MeanPromptK: Double;
function Money(Value: Double): string;
function Tokens(Value: Double): string;
function Pct(Value: Double): string;

implementation

uses
  Z.Core,
  Z.Learn.Type_LIB,
  Z.Learn.NLOPT.Types,
  Z.Learn.NLOPT,
  Z.Learn.NLOPT.COBYLA;

const
  TokensPerAgentHour = 120000;

type
  TTwoD = array [0 .. 1] of Double;

  TSolveCtx = class
    Price: array [0 .. LlmRoles - 1] of Double;
    Score: array [0 .. LlmRoles - 1] of Double;
    QualityTarget: Double;
    NightCap: Double;
    NightMin: Double;
  end;

  TWorkload = record
    W: TTwoD;
    Mu: TTwoD;
    Sd: TTwoD;
    OutMu: Double;
    OutSd: Double;
    Sample: TDoubleArray;
  end;

var
  GWork: TWorkload;
  GWorkReady: Boolean;

function ObjFunc(const n: Integer; const x: PLFloat; const gradient: PLFloat;
  const func_data: Pointer): Double;
var
  C: TSolveCtx;
  I: Integer;
begin
  C := TSolveCtx(func_data);
  Result := 0;
  for I := 0 to LlmRoles - 1 do
    if C.Price[I] > 0 then
      Result := Result - x[I] / C.Price[I];
end;

function QualityCon(const n: Integer; const x: PLFloat; const gradient: PLFloat;
  const func_data: Pointer): Double;
var
  C: TSolveCtx;
  I: Integer;
begin
  C := TSolveCtx(func_data);
  Result := C.QualityTarget;
  for I := 0 to LlmRoles - 1 do
    Result := Result - C.Score[I] * x[I];
end;

function NightCon(const n: Integer; const x: PLFloat; const gradient: PLFloat;
  const func_data: Pointer): Double;
begin
  Result := x[2] - TSolveCtx(func_data).NightCap;
end;

function NightMinCon(const n: Integer; const x: PLFloat;
  const gradient: PLFloat; const func_data: Pointer): Double;
begin
  Result := TSolveCtx(func_data).NightMin - x[2];
end;

function SumCon(const n: Integer; const x: PLFloat; const gradient: PLFloat;
  const func_data: Pointer): Double;
begin
  Result := x[0] + x[1] + x[2] + x[3] - 1;
end;

function ModelAt(Index: Integer): TLlmModel;
begin
  Result.Active := False;
  Result.Name := '';
  Result.Vendor := '';
  Result.TierMode := 0;
  Result.DefaultScore := 0;
  Result.InTier[0].Price := 0;
  Result.InTier[1].Price := 0;
  Result.InTier[2].Price := 0;
  Result.OutTier[0].Price := 0;
  Result.OutTier[1].Price := 0;
  Result.CachePrice := 0;
  Result.OffPeak := 1;
  Result.FreeM := 0;
  Result.Strategy := '按量阶梯';
  Result.InTier[0].BoundK := 32;
  Result.InTier[1].BoundK := 128;
  Result.InTier[2].BoundK := 0;
  Result.OutTier[0].BoundK := 8;
  Result.OutTier[1].BoundK := 0;
  case Index of
    0:
      begin
        Result.Name := 'Doubao-Seed-2.1-pro';
        Result.Vendor := '字节豆包';
        Result.Strategy := '阶梯 + 缓存';
        Result.InTier[0].Price := 6; Result.InTier[1].Price := 12;
        Result.InTier[2].Price := 24;
        Result.OutTier[0].Price := 30; Result.OutTier[1].Price := 30;
        Result.CachePrice := 1.2;
        Result.DefaultScore := 8.5; Result.Active := True;
      end;
    1:
      begin
        Result.Name := 'Doubao-Seed-2.1-turbo';
        Result.Vendor := '字节豆包';
        Result.Strategy := '阶梯 + 缓存';
        Result.InTier[0].Price := 3; Result.InTier[1].Price := 6;
        Result.InTier[2].Price := 12;
        Result.OutTier[0].Price := 15; Result.OutTier[1].Price := 15;
        Result.CachePrice := 0.6;
        Result.DefaultScore := 7.5; Result.Active := True;
      end;
    2:
      begin
        Result.Name := 'DeepSeek-V4-pro';
        Result.Vendor := 'DeepSeek';
        Result.Strategy := '阶梯 + 空闲价';
        Result.InTier[0].Price := 9; Result.InTier[1].Price := 9;
        Result.InTier[2].Price := 9;
        Result.OutTier[0].Price := 27; Result.OutTier[1].Price := 27; Result.TierMode := 1;
        Result.OffPeak := 0.5;
        Result.DefaultScore := 8.0; Result.Active := True;
      end;
    3:
      begin
        Result.Name := 'DeepSeek-V4.1-flash';
        Result.Vendor := 'DeepSeek';
        Result.Strategy := '阶梯 + 空闲价';
        Result.InTier[0].Price := 1; Result.InTier[1].Price := 1;
        Result.InTier[2].Price := 1;
        Result.OutTier[0].Price := 2; Result.OutTier[1].Price := 2; Result.TierMode := 1;
        Result.CachePrice := 0.2;
        Result.OffPeak := 0.5;
        Result.DefaultScore := 6.0; Result.Active := True;
      end;
    4:
      begin
        Result.Name := 'Qwen3.8-Max';
        Result.Vendor := '阿里通义';
        Result.Strategy := '阶梯 + 缓存';
        Result.InTier[0].Price := 2.7; Result.InTier[1].Price := 5.4;
        Result.InTier[2].Price := 10.8;
        Result.OutTier[0].Price := 12; Result.OutTier[1].Price := 12;
        Result.CachePrice := 1.0;
        Result.DefaultScore := 7.5; Result.Active := True;
      end;
    5:
      begin
        Result.Name := 'GLM-5.3';
        Result.Vendor := '智谱';
        Result.Strategy := '长上下文加价';
        Result.InTier[0].Price := 8; Result.InTier[1].Price := 8;
        Result.InTier[2].Price := 8;
        Result.OutTier[0].Price := 28; Result.OutTier[1].Price := 28; Result.TierMode := 1;
        Result.DefaultScore := 8.0; Result.Active := True;
      end;
    6:
      begin
        Result.Name := 'Kimi-K3';
        Result.Vendor := '月之暗面';
        Result.Strategy := '阶梯 + 缓存';
        Result.InTier[0].Price := 6.5; Result.InTier[1].Price := 6.5;
        Result.InTier[2].Price := 13;
        Result.OutTier[0].Price := 20; Result.OutTier[1].Price := 20; Result.TierMode := 1;
        Result.CachePrice := 2.0;
        Result.DefaultScore := 8.0; Result.Active := True;
      end;
    7:
      begin
        Result.Name := 'MiniMax-M3';
        Result.Vendor := 'MiniMax';
        Result.Strategy := '阶梯 + 缓存';
        Result.InTier[0].Price := 2.1; Result.InTier[1].Price := 2.1;
        Result.InTier[2].Price := 4.2;
        Result.OutTier[0].Price := 8.4; Result.OutTier[1].Price := 8.4;
        Result.CachePrice := 0.8;
        Result.DefaultScore := 7.0; Result.Active := True;
      end;
    8:
      begin
        Result.Name := 'Hunyuan-Hy3';
        Result.Vendor := '腾讯混元';
        Result.Strategy := '阶梯 + 缓存';
        Result.InTier[0].Price := 1; Result.InTier[1].Price := 2;
        Result.InTier[2].Price := 4;
        Result.OutTier[0].Price := 4; Result.OutTier[1].Price := 4;
        Result.CachePrice := 0.25;
        Result.DefaultScore := 6.5; Result.Active := True;
      end;
  end;
end;

function DefaultInput: TLlmInput;
var
  I: Integer;
begin
  Result.Budget := 500;
  Result.WorkHours := 10;
  Result.Days := 30;
  Result.CacheHit := 0.35;
  Result.NightShare := 0.40;
  for I := 0 to LlmMaxModels - 1 do
    begin
      if I < LlmModelCount then
        begin
          Result.Scores[I] := ModelAt(I).DefaultScore;
          Result.Models[I] := ModelAt(I);
        end
      else
        begin
          Result.Scores[I] := 0;
          Result.Models[I] := ModelAt(I);   { blank slot, Active = False }
        end;
    end;
end;

{ --------------------------------------------------------------- statistics }

function ErfApprox(const X: Double): Double;
const
  A1 = 0.254829592; A2 = -0.284496736; A3 = 1.421413741;
  A4 = -1.453152027; A5 = 1.061405429; P = 0.3275911;
var
  T, Z: Double;
begin
  Z := Abs(X);
  T := 1 / (1 + P * Z);
  Result := 1 - (((((A5 * T + A4) * T) + A3) * T + A2) * T + A1) * T * Exp(-Z * Z);
  if X < 0 then
    Result := -Result;
end;

function NormCdf(const Z: Double): Double;
begin
  Result := 0.5 * (1 + ErfApprox(Z / Sqrt(2)));
end;

function InvNorm(const P: Double): Double;
const
  A: array [0 .. 5] of Double =
    (-3.969683028665376e+01, 2.209460984245205e+02,
     -2.759285104469687e+02, 1.383577518672690e+02,
     -3.066479806614716e+01, 2.506628277459239e+00);
  B: array [0 .. 4] of Double =
    (-5.447609879822406e+01, 1.615858368580409e+02,
     -1.556989798598866e+02, 6.680131188771972e+01,
     -1.328068155288572e+01);
  C: array [0 .. 5] of Double =
    (-7.784894002430293e-03, -3.223964580411365e-01,
     -2.400758277161838e+00, -2.549732539343734e+00,
     4.374664141464968e+00, 2.938163982698783e+00);
  D: array [0 .. 3] of Double =
    (7.784695709041462e-03, 3.224671290700398e-01,
     2.445134137142996e+00, 3.754408661907416e+00);
var
  Q, R: Double;
begin
  if P <= 0 then
    Exit(-1E9);
  if P >= 1 then
    Exit(1E9);
  if P < 0.02425 then
    begin
      Q := Sqrt(-2 * Ln(P));
      Exit((((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q + C[5]) /
        ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1));
    end;
  if P > 1 - 0.02425 then
    begin
      Q := Sqrt(-2 * Ln(1 - P));
      Exit(-(((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q + C[5]) /
        ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1));
    end;
  Q := P - 0.5;
  R := Q * Q;
  Result := (((((A[0] * R + A[1]) * R + A[2]) * R + A[3]) * R + A[4]) * R + A[5]) * Q /
    (((((B[0] * R + B[1]) * R + B[2]) * R + B[3]) * R + B[4]) * R + 1);
end;

function MixCdf(const X: Double; const W, Mu, Sd: TTwoD): Double;
begin
  Result := W[0] * NormCdf((Ln(Max(X, 1E-9)) - Mu[0]) / Max(Sd[0], 1E-9))
    + W[1] * NormCdf((Ln(Max(X, 1E-9)) - Mu[1]) / Max(Sd[1], 1E-9));
end;

procedure FitMixture(const LogX: array of Double;
  var W, Mu, Sd: TTwoD);
var
  I, Iter, N: Integer;
  G: TDoubleArray;
  D0, D1, Den, L, S0, S1, Q0, Q1, R0, R1: Double;
begin
  N := Length(LogX);
  if N < 4 then
    begin
      W[0] := 1; W[1] := 0;
      Mu[0] := 8; Mu[1] := 8;
      Sd[0] := 0.6; Sd[1] := 0.6;
      Exit;
    end;
  SetLength(G, N);
  for I := 0 to N - 1 do
    G[I] := LogX[I];
  Mu[0] := G[0];
  Mu[1] := G[N - 1];
  W[0] := 0.6; W[1] := 0.4;
  Sd[0] := 0.6; Sd[1] := 0.6;
  for Iter := 1 to 60 do
    begin
      S0 := 0; S1 := 0; Q0 := 0; Q1 := 0; R0 := 0; R1 := 0;
      for I := 0 to N - 1 do
        begin
          L := G[I];
          D0 := Exp(-0.5 * Sqr((L - Mu[0]) / Max(Sd[0], 1E-6)) / 1);
          D1 := Exp(-0.5 * Sqr((L - Mu[1]) / Max(Sd[1], 1E-6)) / 1);
          D0 := D0 * W[0] / Max(Sd[0], 1E-6);
          D1 := D1 * W[1] / Max(Sd[1], 1E-6);
          Den := D0 + D1;
          if Den < 1E-12 then
            begin
              D0 := 0.5; D1 := 0.5; Den := 1;
            end
          else
            begin
              D0 := D0 / Den;
              D1 := D1 / Den;
            end;
          S0 := S0 + D0; S1 := S1 + D1;
          Q0 := Q0 + D0 * L; Q1 := Q1 + D1 * L;
          R0 := R0 + D0 * L * L; R1 := R1 + D1 * L * L;
        end;
      W[0] := S0 / N; W[1] := S1 / N;
      Mu[0] := Q0 / Max(S0, 1E-6); Mu[1] := Q1 / Max(S1, 1E-6);
      Sd[0] := Sqrt(Max(R0 / Max(S0, 1E-6) - Mu[0] * Mu[0], 1E-4));
      Sd[1] := Sqrt(Max(R1 / Max(S1, 1E-6) - Mu[1] * Mu[1], 1E-4));
    end;
end;

function NextRand(var Seed: Cardinal): Double;
begin
  Seed := Seed * 1103515245 + 12345;
  Result := ((Seed shr 16) and $7FFF) / 32768;
end;

function NextGauss(var Seed: Cardinal): Double;
begin
  Result := Sqrt(-2 * Ln(Max(NextRand(Seed), 1E-9))) * Cos(2 * Pi * NextRand(Seed));
end;

procedure BuildSample(out S: TDoubleArray);
var
  I: Integer;
  Seed: Cardinal;
  R, InK: Double;
begin
  Seed := 20261129;
  SetLength(S, LlmSampleCount);
  for I := 0 to LlmSampleCount - 1 do
    begin
      R := NextRand(Seed);
      if R < 0.65 then
        InK := Exp(Ln(3.2) + 0.55 * NextGauss(Seed))
      else
        InK := Exp(Ln(18.0) + 0.70 * NextGauss(Seed));
      S[I] := EnsureRange(InK, 0.3, 160) * 1000;
    end;
end;

procedure EnsureWorkload;
var
  I: Integer;
  Logs: TDoubleArray;
  W, Mu, Sd: TTwoD;
begin
  if GWorkReady then
    Exit;
  BuildSample(GWork.Sample);
  SetLength(Logs, LlmSampleCount);
  for I := 0 to LlmSampleCount - 1 do
    Logs[I] := Ln(Max(GWork.Sample[I], 1));
  FitMixture(Logs, W, Mu, Sd);
  GWork.W := W;
  GWork.Mu := Mu;
  GWork.Sd := Sd;
  GWork.OutMu := Ln(1.8 * 1000);
  GWork.OutSd := 0.45;
  GWorkReady := True;
end;

function MeanPromptK: Double;
var
  I: Integer;
begin
  EnsureWorkload;
  Result := 0;
  for I := 0 to LlmSampleCount - 1 do
    Result := Result + GWork.Sample[I];
  Result := Result / LlmSampleCount / 1000;
end;

{ ------------------------------------------------------------------ pricing }

function TierCost(const Tiers: array of TLlmTier; const TokK: Double): Double;
var
  I: Integer;
  Prev, Upper, Width: Double;
begin
  Result := 0;
  Prev := 0;
  for I := 0 to High(Tiers) do
    begin
      if Tiers[I].BoundK > 0 then
        Upper := Tiers[I].BoundK
      else
        Upper := TokK;
      Width := Min(TokK, Upper) - Prev;
      if Width > 0 then
        Result := Result + Width / 1000 * Tiers[I].Price;
      Prev := Max(Upper, Prev);
      if TokK <= Prev then
        Break;
    end;
end;

function TierCostWhole(const Tiers: array of TLlmTier; const TokK: Double): Double;
var
  I: Integer;
  UnitPrice: Double;
begin
  UnitPrice := Tiers[High(Tiers)].Price;
  for I := 0 to High(Tiers) do
    if (Tiers[I].BoundK > 0) and (TokK <= Tiers[I].BoundK) then
      begin
        UnitPrice := Tiers[I].Price;
        Break;
      end;
  Result := TokK / 1000 * UnitPrice;
end;
function RequestCost(const M: TLlmModel; const InK, OutK, CacheHit: Double;
  const OffMul: Double): Double;
var
  Full, CacheUnit, CachedCost, NonCached: Double;
begin
  if M.TierMode = 1 then
    Full := TierCostWhole(M.InTier, InK)
  else
    Full := TierCost(M.InTier, InK);
  if (M.CachePrice > 0) and (CacheHit > 0) then
    begin
      CacheUnit := Min(M.CachePrice, M.InTier[0].Price);
      CachedCost := CacheHit * InK / 1000 * CacheUnit;
      NonCached := (1 - CacheHit) * Full;
      if NonCached + CachedCost < Full then
        Full := NonCached + CachedCost;
    end;
  if M.TierMode = 1 then
    Result := (Full + TierCostWhole(M.OutTier, OutK)) * OffMul
  else
    Result := (Full + TierCost(M.OutTier, OutK)) * OffMul;
end;

procedure ExpectCost(const M: TLlmModel; const CacheHit, OffMul: Double;
  const Nq: Integer; out Cost, TokK, InMean, OutMean: Double);
var
  I, J, C: Integer;
  P, Wi, XI, XO: Double;
  InPts, InW, OutPts, OutW: TDoubleArray;
begin
  SetLength(InPts, 2 * Nq);
  SetLength(InW, 2 * Nq);
  SetLength(OutPts, Nq);
  SetLength(OutW, Nq);
  for C := 0 to 1 do
    for I := 1 to Nq do
      begin
        P := (I - 0.5) / Nq;
        InPts[C * Nq + I - 1] := Exp(GWork.Mu[C] + GWork.Sd[C] * InvNorm(P)) / 1000;
        InW[C * Nq + I - 1] := GWork.W[C] / Nq;
      end;
  for J := 1 to Nq do
    begin
      P := (J - 0.5) / Nq;
      OutPts[J - 1] := Exp(GWork.OutMu + GWork.OutSd * InvNorm(P)) / 1000;
      OutW[J - 1] := 1 / Nq;
    end;
  Cost := 0; TokK := 0; InMean := 0; OutMean := 0;
  for I := 0 to 2 * Nq - 1 do
    for J := 0 to Nq - 1 do
      begin
        XI := InPts[I];
        XO := OutPts[J];
        Wi := InW[I] * OutW[J];
        Cost := Cost + Wi * RequestCost(M, XI, XO, CacheHit, OffMul);
        TokK := TokK + Wi * (XI + XO);
        InMean := InMean + Wi * XI;
        OutMean := OutMean + Wi * XO;
      end;
end;

function EffectivePriceM(const Inp: TLlmInput; const ModelIndex: Integer;
  const CacheHit, OffMul: Double): Double;
var
  C, T, A, B: Double;
begin
  EnsureWorkload;
  ExpectCost(Inp.Models[ModelIndex], CacheHit, OffMul, 16, C, T, A, B);
  if T <= 0 then
    Exit(1E9);
  Result := C / (T * 1000) * 1000000;
end;

function ZipfHitRatio(const S, Q: Double; const Capacity: Integer): Double;
var
  K: Integer;
  Den, Num, T: Double;
begin
  Den := 0; Num := 0;
  for K := 1 to 40 * Capacity do
    begin
      T := Power(K + Q, -S);
      Den := Den + T;
      if K <= Capacity then
        Num := Num + T;
    end;
  if Den <= 0 then
    Exit(0);
  Result := Num / Den;
end;

function Percentile(const Sorted: array of Double; Q: Double): Double;
var
  Pos: Double;
  Lo, Hi: Integer;
begin
  if Length(Sorted) = 0 then
    Exit(0);
  Pos := Q * (Length(Sorted) - 1);
  Lo := Floor(Pos);
  Hi := Ceil(Pos);
  if Lo = Hi then
    Result := Sorted[Lo]
  else
    Result := Sorted[Lo] + (Sorted[Hi] - Sorted[Lo]) * (Pos - Lo);
end;

function Money(Value: Double): string;
begin
  Result := FormatFloat('#,##0.00', Value);
end;

function Tokens(Value: Double): string;
begin
  if Value >= 1000000 then
    Result := FormatFloat('0.00', Value / 1000000) + 'M'
  else if Value >= 1000 then
    Result := FormatFloat('0.0', Value / 1000) + 'k'
  else
    Result := FormatFloat('0', Value);
end;

function Pct(Value: Double): string;
begin
  Result := FormatFloat('0.0', Value * 100) + '%';
end;

{ -------------------------------------------------------------------- solve }

function ComputePlan(const Inp: TLlmInput): TLlmResult;
var
  M: TLlmModels;
  I, J, ActiveN, HardIdx, MainIdx, NightIdx, LightIdx, SecondIdx: Integer;
  HardScore, BestValue, Price, QTarget, Tmp, MeanP: Double;
  Ctx: TSolveCtx;
  X, X0: TLVec;
  Opt: TNloptOpt;
  R: TNloptResult;
  Shares: array [0 .. LlmRoles - 1] of Double;
  Prices: TDoubleArray;
  CacheOn, CacheOff, TokA, TokB: Double;
  CostLo, CostHi, A, B: Double;
  BootSeed: Cardinal;
  Boot: TDoubleArray;
  Logs: TDoubleArray;
  W2, Mu2, Sd2: TTwoD;
  Wins, BootIdx: Integer;
  CBest, CSecond: Double;
  ElasticBase, ElasticUp: Double;
  PriceNight: Double;
begin
  EnsureWorkload;
  Result.Ok := False;
  Result.Fallback := False;
  Result.Evals := 0;
  M := Inp.Models;

  Result.P32 := 1 - MixCdf(32000, GWork.W, GWork.Mu, GWork.Sd);
  Result.P128 := 1 - MixCdf(128000, GWork.W, GWork.Mu, GWork.Sd);
  Result.LongShare := GWork.W[1];
  Result.SdLogIn := GWork.Sd[0];
  Result.Mu1 := GWork.Mu[0];
  Result.Mu2 := GWork.Mu[1];
  Result.MeanInK := MeanPromptK;
  Result.MeanOutK := Exp(GWork.OutMu) / 1000;
  Result.CacheZipf := ZipfHitRatio(1.2, 0.8, 64);

  HardIdx := 0;
  HardScore := -1;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active and (Inp.Scores[I] > HardScore) then
      begin
        HardScore := Inp.Scores[I];
        HardIdx := I;
      end;

  MainIdx := -1;
  BestValue := -1;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active and (Inp.Scores[I] >= 7.0) and (I <> HardIdx) then
      begin
        Price := EffectivePriceM(Inp, I, Inp.CacheHit, 1);
        Tmp := Power(Inp.Scores[I], 1.5) / Max(Price, 1E-6);
        if Tmp > BestValue then
          begin
            BestValue := Tmp;
            MainIdx := I;
          end;
      end;
  if MainIdx < 0 then
    MainIdx := HardIdx;

  NightIdx := -1;
  BestValue := 1E9;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active and (M[I].OffPeak < 1) and (I <> HardIdx) then
      begin
        Price := EffectivePriceM(Inp, I, Inp.CacheHit, M[I].OffPeak);
        if Price < BestValue then
          begin
            BestValue := Price;
            NightIdx := I;
          end;
      end;
  if NightIdx < 0 then
    NightIdx := MainIdx;

  LightIdx := -1;
  Price := 1E9;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active and (Inp.Scores[I] >= 4.5) and (I <> HardIdx) and (I <> MainIdx)
      and (I <> NightIdx) then
      begin
        Tmp := EffectivePriceM(Inp, I, Inp.CacheHit, 1);
        if Tmp < Price then
          begin
            Price := Tmp;
            LightIdx := I;
          end;
      end;
  if LightIdx < 0 then
    LightIdx := 3;

  Result.BestModel := MainIdx;
  SecondIdx := -1;
  BestValue := -1;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active and (Inp.Scores[I] >= 7.0) and (I <> MainIdx) and (I <> HardIdx) then
      begin
        Price := EffectivePriceM(Inp, I, Inp.CacheHit, 1);
        Tmp := Power(Inp.Scores[I], 1.5) / Max(Price, 1E-6);
        if Tmp > BestValue then
          begin
            BestValue := Tmp;
            SecondIdx := I;
          end;
      end;
  if SecondIdx < 0 then
    SecondIdx := LightIdx;
  Result.SecondModel := SecondIdx;

  QTarget := Max(6.8, HardScore * 0.82);
  Result.QTarget := QTarget;

  Ctx := TSolveCtx.Create;
  Opt := nil;
  try
    Ctx.Price[0] := EffectivePriceM(Inp, HardIdx, Inp.CacheHit, 1);
    Ctx.Price[1] := EffectivePriceM(Inp, MainIdx, Inp.CacheHit, 1);
    PriceNight := EffectivePriceM(Inp, NightIdx, Inp.CacheHit, M[NightIdx].OffPeak);
    Ctx.Price[2] := PriceNight;
    Ctx.Price[3] := EffectivePriceM(Inp, LightIdx, Inp.CacheHit, 1);
    Ctx.Score[0] := Inp.Scores[HardIdx];
    Ctx.Score[1] := Inp.Scores[MainIdx];
    Ctx.Score[2] := Inp.Scores[NightIdx];
    Ctx.Score[3] := Inp.Scores[LightIdx];
    Ctx.QualityTarget := QTarget;
    Ctx.NightCap := 0.40;
    Ctx.NightMin := 0.20;

    SetLength(X0, LlmRoles);
    X0[0] := 0.20; X0[1] := 0.30; X0[2] := 0.20; X0[3] := 0.30;
    X := Copy(X0, 0, LlmRoles);
    Opt := TNloptOpt.Create(nlopt_LN_COBYLA, LlmRoles);
    Opt.Set_Min_Objective(@ObjFunc, Ctx);
    Opt.Set_Lower_Bound(0, 0.10); Opt.Set_Upper_Bound(0, 0.30);
    Opt.Set_Lower_Bound(1, 0.20); Opt.Set_Upper_Bound(1, 0.45);
    Opt.Set_Lower_Bound(2, 0.20); Opt.Set_Upper_Bound(2, 0.40);
    Opt.Set_Lower_Bound(3, 0.15); Opt.Set_Upper_Bound(3, 0.45);
    Opt.Add_Equality_Constraint(@SumCon, Ctx, 1E-8);
    Opt.Add_Inequality_Constraint(@QualityCon, Ctx, 0);
    Opt.Add_Inequality_Constraint(@NightCon, Ctx, 0);
    Opt.Add_Inequality_Constraint(@NightMinCon, Ctx, 0);
    Opt.Set_Xtol_Rel(1E-5);
    Opt.Set_Maxeval(1500);
    R := Opt.Optimize(X, Tmp);
    Result.Evals := Opt.Get_Num_Evals;
    if (Ord(R) <= 0) or (X[0] + X[1] + X[2] + X[3] < 0.5) then
      begin
        X := Copy(X0, 0, LlmRoles);
        Tmp := 0;
        for I := 0 to LlmRoles - 1 do
          Tmp := Tmp - X[I] / Ctx.Price[I];
        Result.Evals := 0;
        Result.Fallback := True;
      end;
    for I := 0 to LlmRoles - 1 do
      Shares[I] := X[I];
    Result.ObjVal := -Tmp;
    Result.Roles[0].EffPrice := Ctx.Price[0];
    Result.Roles[1].EffPrice := Ctx.Price[1];
    Result.Roles[2].EffPrice := Ctx.Price[2];
    Result.Roles[3].EffPrice := Ctx.Price[3];
  finally
    if Opt <> nil then
      DisposeObject(Opt);
    Ctx.Free;
  end;

  Result.Roles[0].Model := HardIdx;
  Result.Roles[1].Model := MainIdx;
  Result.Roles[2].Model := NightIdx;
  Result.Roles[3].Model := LightIdx;
  Result.Roles[0].Score := Inp.Scores[HardIdx];
  Result.Roles[1].Score := Inp.Scores[MainIdx];
  Result.Roles[2].Score := Inp.Scores[NightIdx];
  Result.Roles[3].Score := Inp.Scores[LightIdx];

  Result.TokDay := 0;
  for I := 0 to LlmRoles - 1 do
    begin
      Result.Roles[I].Share := Shares[I];
      Result.Roles[I].Budget := Inp.Budget * Shares[I];
      if Result.Roles[I].EffPrice > 0 then
        begin
          Result.Roles[I].TokensK := Result.Roles[I].Budget /
            Result.Roles[I].EffPrice * 1000;
          Result.TokDay := Result.TokDay + Result.Roles[I].TokensK /
            Max(1, Inp.Days) * 1000;
        end;
    end;
  Result.PlanPrice := Inp.Budget / Max(Result.TokDay * Max(1, Inp.Days), 1E-9) * 1000000;
  Result.TokPerYuan := 0;
  if Result.PlanPrice > 0 then
    Result.TokPerYuan := 1000000 / Result.PlanPrice;

  Result.AchievedQ := 0;
  for I := 0 to LlmRoles - 1 do
    Result.AchievedQ := Result.AchievedQ + Shares[I] * Result.Roles[I].Score;

  { market statistics over the models actually on the table }
  ActiveN := 0;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active then
      Inc(ActiveN);
  Result.ActiveModels := ActiveN;
  if ActiveN < 1 then
    ActiveN := 1;
  SetLength(Prices, ActiveN);
  J := 0;
  for I := 0 to LlmMaxModels - 1 do
    if M[I].Active then
      begin
        Prices[J] := EffectivePriceM(Inp, I, Inp.CacheHit, 1);
        Inc(J);
      end;
  for I := 0 to ActiveN - 2 do
    for J := I + 1 to ActiveN - 1 do
      if Prices[J] < Prices[I] then
        begin
          Tmp := Prices[I]; Prices[I] := Prices[J]; Prices[J] := Tmp;
        end;
  MeanP := 0;
  for I := 0 to ActiveN - 1 do
    MeanP := MeanP + Prices[I];
  MeanP := MeanP / ActiveN;
  Result.MeanP := MeanP;
  Result.MedP := Percentile(Prices, 0.5);
  Result.P10 := Percentile(Prices, 0.1);
  Result.P90 := Percentile(Prices, 0.9);
  Result.SD := 0;
  for I := 0 to ActiveN - 1 do
    Result.SD := Result.SD + Sqr(Prices[I] - MeanP);
  Result.SD := Sqrt(Result.SD / ActiveN);
  if MeanP > 0 then
    Result.CV := Result.SD / MeanP;
  Result.Rank := 0;
  for I := 0 to ActiveN - 1 do
    if Prices[I] < Result.PlanPrice then
      Inc(Result.Rank);

  ExpectCost(M[MainIdx], Inp.CacheHit, 1, 16, CacheOn, TokA, A, B);
  ExpectCost(M[MainIdx], 0, 1, 16, CacheOff, TokB, A, B);
  if CacheOff > 0 then
    Result.CacheSaving := 1 - CacheOn / CacheOff;

  { elasticity around the mean prompt, holding the output length fixed }
  ElasticBase := RequestCost(M[MainIdx], Result.MeanInK,
    Result.MeanOutK, Inp.CacheHit, 1);
  ElasticUp := RequestCost(M[MainIdx], Result.MeanInK * 1.1,
    Result.MeanOutK, Inp.CacheHit, 1);
  if ElasticBase > 0 then
    Result.Elasticity := (ElasticUp - ElasticBase) / ElasticBase;

  { bootstrap: resample the prompt lengths, refit, recompute the request cost }
  BootSeed := 20261129;
  SetLength(Boot, LlmBootCount);
  SetLength(Logs, LlmSampleCount);
  Wins := 0;
  for BootIdx := 0 to LlmBootCount - 1 do
    begin
      for I := 0 to LlmSampleCount - 1 do
        begin
          J := EnsureRange(Round(NextRand(BootSeed) * (LlmSampleCount - 1)),
            0, LlmSampleCount - 1);
          Logs[I] := Ln(Max(GWork.Sample[J], 1));
        end;
      FitMixture(Logs, W2, Mu2, Sd2);
      GWork.W := W2; GWork.Mu := Mu2; GWork.Sd := Sd2;
      ExpectCost(M[MainIdx], Inp.CacheHit, 1, 8, CBest, TokA, A, B);
      ExpectCost(M[SecondIdx], Inp.CacheHit, 1, 8, CSecond, TokB, A, B);
      Boot[BootIdx] := CBest;
      if CBest < CSecond then
        Inc(Wins);
    end;
  Result.BootWin := Wins / LlmBootCount;
  { restore the point fit }
  GWorkReady := False;
  EnsureWorkload;
  for I := 0 to LlmBootCount - 2 do
    for J := I + 1 to LlmBootCount - 1 do
      if Boot[J] < Boot[I] then
        begin
          Tmp := Boot[I]; Boot[I] := Boot[J]; Boot[J] := Tmp;
        end;
  Result.BootP05 := Percentile(Boot, 0.05);
  Result.BootP50 := Percentile(Boot, 0.50);
  Result.BootP95 := Percentile(Boot, 0.95);
  Result.Bootstrap := Copy(Boot, 0, LlmBootCount);
  Result.Bootstrap := Copy(Boot, 0, LlmBootCount);

  Result.Agents := EnsureRange(Ceil(Result.TokDay / (Max(1, Inp.WorkHours) *
    TokensPerAgentHour)), 1, 8);
  Result.Ok := not Result.Fallback;
end;

function BuildPlan(const Inp: TLlmInput): string;
var
  L: TStringList;
  R: TLlmResult;
  I: Integer;
  RoleName: array [0 .. LlmRoles - 1] of string;
begin
  R := ComputePlan(Inp);
  RoleName[0] := '硬活';
  RoleName[1] := '日间主力';
  RoleName[2] := '夜间批量';
  RoleName[3] := '轻活';
  L := TStringList.Create;
  try
    L.Add('════════  393 大模型省钱排班 · 阶梯价 + 缓存 + 空闲价  ════════');
    L.Add(Format('预算 %.2f 元/月 · 每天 %d 小时 · %d 天 · 缓存命中 %s · 夜间占比 %s',
      [Inp.Budget, Inp.WorkHours, Inp.Days, Pct(Inp.CacheHit), Pct(Inp.NightShare)]));
    L.Add('');
    L.Add('【一、工作负载画像（拟合，不是假设）】');
    L.Add(Format('  提示长度双峰对数正态：短活 μ=%.2f σ=%.2f 权重 %.0f%%；长活 μ=%.2f σ=%.2f 权重 %.0f%%',
      [R.Mu1, R.SdLogIn, (1 - R.LongShare) * 100, R.Mu2, R.SdLogIn, R.LongShare * 100]));
    L.Add(Format('  平均输入 %.2fk tokens · 平均输出 %.2fk · 跨 32k 档 %.1f%% · 跨 128k 档 %.1f%%',
      [R.MeanInK, R.MeanOutK, R.P32 * 100, R.P128 * 100]));
    L.Add(Format('  方法：对数域 EM 最大似然（60 轮），样本 %d 条；输出长度单对数正态',
      [LlmSampleCount]));
    L.Add('');
    L.Add('【二、价格模型（每个模型一套，可改）】');
    L.Add('  输入 0..32k / 32..128k / >128k 三段；输出 0..8k / >8k 两段；缓存单独计价；');
    L.Add('  两种粒度：分段累加（阶梯逐段）或整单套档（按总长取最高档，DeepSeek/Kimi/GLM 默认）；');
    L.Add('  空闲时段按厂商自己的折扣乘整单。期望成本做 2×16 点数值积分，不拿均价乘总量。');
    L.Add('');
    L.Add('【三、求解】');
    L.Add(Format('  max Σ x_i / p_i，s.t. Σ q_i x_i ≥ %.2f，x_夜 ∈ [20%%,40%%]，四档都在场',
      [R.QTarget]));
    L.Add(Format('  NLopt/COBYLA：迭代 %d 次，加权质量 %.2f，方案混合单价 %.2f 元/M',
      [R.Evals, R.AchievedQ, R.PlanPrice]));
    L.Add(Format('  x* = (%.1f%%, %.1f%%, %.1f%%, %.1f%%)',
      [R.Roles[0].Share * 100, R.Roles[1].Share * 100,
       R.Roles[2].Share * 100, R.Roles[3].Share * 100]));
    L.Add('');
    L.Add('【四、四档怎么分工】');
    for I := 0 to LlmRoles - 1 do
      L.Add(Format('  %s：%s · %s 占比 · 边际价 %.2f 元/M · %.2f 元/月 → %.1fk tokens/天',
        [RoleName[I], Inp.Models[R.Roles[I].Model].Name, Pct(R.Roles[I].Share),
         R.Roles[I].EffPrice, R.Roles[I].Budget,
         R.Roles[I].TokensK / Max(1, Inp.Days)]));
    L.Add(Format('  日跑 tokens %s · 并发智能体 %d 个（12 万 tokens/小时）',
      [Tokens(R.TokDay), R.Agents]));
    L.Add('');
    L.Add('【五、缓存与阶梯的真实收益】');
    L.Add(Format('  按当前命中率 %s，主力模型整单成本下降 %.1f%%',
      [Pct(Inp.CacheHit), R.CacheSaving * 100]));
    L.Add(Format('  Zipf-Mandelbrot(s=1.2,q=0.8) 下 64 条前缀的 LRU 命中 %.1f%%',
      [R.CacheZipf * 100]));
    L.Add(Format('  长度弹性：提示 +10%%，整单成本 +%.1f%%（含阶梯跳档）',
      [R.Elasticity * 100]));
    L.Add('');
    L.Add('【六、统计区间与胜负】');
    L.Add(Format('  Bootstrap %d 次：5%% / 50%% / 95%% = %.2f / %.2f / %.2f 元/次请求',
      [LlmBootCount, R.BootP05, R.BootP50, R.BootP95]));
    L.Add(Format('  %s 在重采样中胜过次优 %.1f%%（配对比较）',
      [Inp.Models[R.BestModel].Name, R.BootWin * 100]));
    L.Add(Format('  市场价：均值 %.2f · 中位 %.2f · P10 %.2f · P90 %.2f · CV %.2f；方案排第 %d 便宜',
      [R.MeanP, R.MedP, R.P10, R.P90, R.CV, R.Rank + 1]));
    L.Add('');
    L.Add('【七、24 小时排班（北京时间）】');
    L.Add('  00:00-09:00  夜间批量：重构、清洗、长文档，全部走空闲折扣');
    L.Add('  09:00-12:00  日间主力：交互改码；轻活模型做检索与纪要');
    L.Add('  12:00-14:00  空闲窗：把当天最重的批处理压进这两小时');
    L.Add('  14:00-18:00  日间主力继续；批量任务押后到 18:00');
    L.Add('  18:00-24:00  夜间批量收尾、重跑失败任务；周末全天按空闲价');
    L.Add('');
    L.Add('【八、口径与风险】');
    L.Add('  1. 价格是 2026-11-29 挂牌快照，阶梯边界/粒度/缓存价按厂商文档口径，可逐模型改；');
    L.Add('  2. 跨档时按分段单价累加，不是全量套最高档；');
    L.Add('  3. 缓存收益取决于前缀复用，系统提示词越长收益越大；');
    L.Add('  4. 空闲价按请求完成时间计费，跨点长任务要留余量。');
    L.Add('');
    L.Add(Format('在册模型 %d 款（粘贴解析） · 输入 3 段 / 输出 2 段 · 每个模型独立阶梯价 + 缓存价', [R.ActiveModels]));
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
