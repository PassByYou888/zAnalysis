{ ****************************************************************************** }
{ * Z.Industry.Common                                                          * }
{ *                                                                            * }
{ * Numeric primitives shared by the industry kits (SPC, vision metrology,     * }
{ * credit scoring, retail operations).                                        * }
{ *                                                                            * }
{ * Why a separate unit: every industry kit needs the same descriptive         * }
{ * statistics (mean, sample variance, quantiles, OLS slope) and the same      * }
{ * small dense linear solver (logistic regression needs a 3x3..20x20 normal   * }
{ * equation system). Duplicating those in each kit is how divergent rounding  * }
{ * conventions appear, so they live here once and are unit tested once.       * }
{ *                                                                            * }
{ * Contracts that matter:                                                     * }
{ *   - Variance is the sample variance (n-1). Process capability formulas     * }
{ *     expect that; using the population variance silently biases Cpk.        * }
{ *   - Quantiles interpolate linearly between order statistics, which is the  * }
{ *     definition Excel/NumPy use for PERCENTILE.INC. It keeps bin edges      * }
{ *     stable when the caller compares two runs of the same data.             * }
{ *   - All functions accept an empty array and return 0 instead of raising.   * }
{ *     Industry pipelines routinely receive "no sample yet"; a hard failure   * }
{ *     there would stop a line for a cosmetic reason.                          * }
{ *   - IndGaussSolve reports singularity instead of returning garbage; the    * }
{ *     caller can then drop a collinear feature instead of shipping NaNs.     * }
{ ****************************************************************************** }

unit Z.Industry.Common;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes;

type
  TIndFloatArray = array of Double;
  TIndIntArray = array of Integer;
  TIndBoolArray = array of Boolean;
  TIndMatrix = array of TIndFloatArray;

  { Uniform verdict vocabulary. Every kit returns this instead of inventing
    its own enum, so a dashboard can colour all domains with one rule. }
  TIndVerdict = (ivPass, ivWarn, ivFail);

const
  { Numerical guard used wherever a ratio is formed from measured data. }
  IndEps = 1.0E-12;

function IndVerdictText(const V: TIndVerdict): string;

function IndSum(const V: TIndFloatArray): Double;
{ Arithmetic mean; 0 for an empty array. }
function IndMean(const V: TIndFloatArray): Double;
{ Sample variance (n-1). Returns 0 when fewer than two samples exist. }
function IndVariance(const V: TIndFloatArray): Double;
function IndStdDev(const V: TIndFloatArray): Double;
function IndMinValue(const V: TIndFloatArray): Double; overload;
function IndMinValue(const V: TIndFloatArray; const Default: Double): Double; overload;
function IndMaxValue(const V: TIndFloatArray): Double; overload;
function IndMaxValue(const V: TIndFloatArray; const Default: Double): Double; overload;
function IndRange(const V: TIndFloatArray): Double;

{ Copies the input into ascending order, leaving the caller's array untouched. }
function IndSortedCopy(const V: TIndFloatArray): TIndFloatArray;
{ Median of the raw data. }
function IndMedian(const V: TIndFloatArray): Double;
{ Quantile p in [0,1] of the raw data, linearly interpolated. }
function IndQuantile(const V: TIndFloatArray; const P: Double): Double;

{ Successive absolute differences: |x[i+1]-x[i]|. Used by I-MR charts and by
  any "cycle to cycle" measurement. }
function IndMovingRange(const V: TIndFloatArray): TIndFloatArray;

{ Pearson product moment correlation; 0 when either series is constant. }
function IndPearson(const X, Y: TIndFloatArray): Double;
{ Spearman rank correlation with average ranks for ties. }
function IndSpearman(const X, Y: TIndFloatArray): Double;
{ Average ranks (1-based) of a series, ties share the mean rank. }
function IndRankAverage(const V: TIndFloatArray): TIndFloatArray;

{ Ordinary least squares of Y on X. Slope and intercept are returned
  separately so callers can interpret elasticity (log-log slope) directly. }
function IndOlsSlope(const X, Y: TIndFloatArray): Double;
function IndOlsIntercept(const X, Y: TIndFloatArray): Double;
{ Coefficient of determination of the same fit. }
function IndOlsR2(const X, Y: TIndFloatArray): Double;

{ Dense solver for A*x = B with partial pivoting.
  A is overwritten. Returns False if the matrix is singular to IndEps. }
function IndGaussSolve(var A: TIndMatrix; var B: TIndFloatArray;
  const N: Integer): Boolean;

{ Row-major helpers used by the credit kit. }
function IndMatrixRows(const M: TIndMatrix): Integer;
function IndMatrixCols(const M: TIndMatrix): Integer;

function IndClamp(const V, Lo, Hi: Double): Double;
function IndClampInt(const V, Lo, Hi: Integer): Integer;
{ Division that returns 0 instead of +/-Inf or NaN when the denominator is
  numerically zero. Every ratio in the kits goes through this. }
function IndSafeDiv(const Numerator, Denominator: Double): Double;
{ Natural log guarded for zeros: returns LnFloor for non-positive input. }
function IndLogSafe(const V: Double): Double;

implementation

const
  IndLogFloor = -50.0;

function IndVerdictText(const V: TIndVerdict): string;
begin
  case V of
    ivPass: Result := 'PASS';
    ivWarn: Result := 'WARN';
  else
    Result := 'FAIL';
  end;
end;

function IndSum(const V: TIndFloatArray): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Length(V) - 1 do
      Result := Result + V[I];
end;

function IndMean(const V: TIndFloatArray): Double;
begin
  if Length(V) = 0 then
      Exit(0);
  Result := IndSum(V) / Length(V);
end;

function IndVariance(const V: TIndFloatArray): Double;
var
  I, N: Integer;
  M, S: Double;
begin
  N := Length(V);
  if N < 2 then
      Exit(0);
  M := IndMean(V);
  S := 0;
  for I := 0 to N - 1 do
      S := S + Sqr(V[I] - M);
  Result := S / (N - 1);
end;

function IndStdDev(const V: TIndFloatArray): Double;
begin
  Result := Sqrt(Max(0, IndVariance(V)));
end;

function IndMinValue(const V: TIndFloatArray): Double;
begin
  Result := IndMinValue(V, 0);
end;

function IndMinValue(const V: TIndFloatArray; const Default: Double): Double;
var
  I: Integer;
begin
  if Length(V) = 0 then
      Exit(Default);
  Result := V[0];
  for I := 1 to Length(V) - 1 do
    if V[I] < Result then
        Result := V[I];
end;

function IndMaxValue(const V: TIndFloatArray): Double;
begin
  Result := IndMaxValue(V, 0);
end;

function IndMaxValue(const V: TIndFloatArray; const Default: Double): Double;
var
  I: Integer;
begin
  if Length(V) = 0 then
      Exit(Default);
  Result := V[0];
  for I := 1 to Length(V) - 1 do
    if V[I] > Result then
        Result := V[I];
end;

function IndRange(const V: TIndFloatArray): Double;
begin
  if Length(V) = 0 then
      Exit(0);
  Result := IndMaxValue(V) - IndMinValue(V);
end;

function IndSortedCopy(const V: TIndFloatArray): TIndFloatArray;
var
  I, J: Integer;
  T: Double;
begin
  Result := Copy(V, 0, Length(V));
  { Insertion sort: the arrays in these kits are per-part or per-batch
    (tens to a few thousand), and a stable O(n^2) sort avoids the extra
    comparison-callback allocation that a generic sort would need. }
  for I := 1 to Length(Result) - 1 do
    begin
      T := Result[I];
      J := I - 1;
      while (J >= 0) and (Result[J] > T) do
        begin
          Result[J + 1] := Result[J];
          Dec(J);
        end;
      Result[J + 1] := T;
    end;
end;

function IndMedian(const V: TIndFloatArray): Double;
begin
  Result := IndQuantile(V, 0.5);
end;

function IndQuantile(const V: TIndFloatArray; const P: Double): Double;
var
  S: TIndFloatArray;
  N: Integer;
  Pos: Double;
  Lo, Hi: Integer;
begin
  N := Length(V);
  if N = 0 then
      Exit(0);
  S := IndSortedCopy(V);
  if N = 1 then
      Exit(S[0]);
  Pos := IndClamp(P, 0, 1) * (N - 1);
  Lo := Trunc(Pos);
  if Lo > N - 2 then
      Lo := N - 2;
  Hi := Lo + 1;
  Result := S[Lo] + (S[Hi] - S[Lo]) * (Pos - Lo);
end;

function IndMovingRange(const V: TIndFloatArray): TIndFloatArray;
var
  I, N: Integer;
begin
  N := Length(V);
  if N < 2 then
      Exit(nil);
  SetLength(Result, N - 1);
  for I := 0 to N - 2 do
      Result[I] := Abs(V[I + 1] - V[I]);
end;

function IndPearson(const X, Y: TIndFloatArray): Double;
var
  I, N: Integer;
  MX, MY, SXY, SXX, SYY, DX, DY: Double;
begin
  N := Min(Length(X), Length(Y));
  if N < 2 then
      Exit(0);
  MX := 0;
  MY := 0;
  for I := 0 to N - 1 do
    begin
      MX := MX + X[I];
      MY := MY + Y[I];
    end;
  MX := MX / N;
  MY := MY / N;
  SXY := 0;
  SXX := 0;
  SYY := 0;
  for I := 0 to N - 1 do
    begin
      DX := X[I] - MX;
      DY := Y[I] - MY;
      SXY := SXY + DX * DY;
      SXX := SXX + DX * DX;
      SYY := SYY + DY * DY;
    end;
  { A constant series has no covariance to speak of; returning 0 is the
    convention every downstream chart legend already assumes. }
  if (SXX <= IndEps) or (SYY <= IndEps) then
      Exit(0);
  Result := IndClamp(SXY / Sqrt(SXX * SYY), -1, 1);
end;

function IndRankAverage(const V: TIndFloatArray): TIndFloatArray;
var
  I, J, N: Integer;
  Order: TIndIntArray;
  Temp: Integer;
  TiedFrom, TiedTo: Integer;
  AvgRank: Double;

  procedure SwapIndex(const A, B: Integer);
  var
    T: Integer;
  begin
    T := Order[A];
    Order[A] := Order[B];
    Order[B] := T;
  end;

begin
  N := Length(V);
  SetLength(Result, N);
  if N = 0 then
      Exit;
  SetLength(Order, N);
  for I := 0 to N - 1 do
      Order[I] := I;
  { Plain insertion sort on indices keeps this allocation free and keeps tie
    handling explicit, which matters for Spearman on binned data. }
  for I := 1 to N - 1 do
    begin
      Temp := Order[I];
      J := I - 1;
      while (J >= 0) and (V[Order[J]] > V[Temp]) do
        begin
          Order[J + 1] := Order[J];
          Dec(J);
        end;
      Order[J + 1] := Temp;
    end;
  I := 0;
  while I < N do
    begin
      TiedFrom := I;
      TiedTo := I;
      while (TiedTo + 1 < N) and (Abs(V[Order[TiedTo + 1]] - V[Order[TiedFrom]]) <= IndEps) do
          Inc(TiedTo);
      { Ranks are 1-based; a tie group shares its arithmetic mean rank. }
      AvgRank := (TiedFrom + TiedTo) / 2 + 1;
      for J := TiedFrom to TiedTo do
          Result[Order[J]] := AvgRank;
      I := TiedTo + 1;
    end;
end;

function IndSpearman(const X, Y: TIndFloatArray): Double;
var
  RX, RY: TIndFloatArray;
  N: Integer;
begin
  N := Min(Length(X), Length(Y));
  if N < 2 then
      Exit(0);
  SetLength(RX, N);
  SetLength(RY, N);
  RX := IndRankAverage(Copy(X, 0, N));
  RY := IndRankAverage(Copy(Y, 0, N));
  Result := IndPearson(RX, RY);
end;

function IndOlsSlope(const X, Y: TIndFloatArray): Double;
var
  I, N: Integer;
  MX, MY, SXY, SXX: Double;
begin
  N := Min(Length(X), Length(Y));
  if N < 2 then
      Exit(0);
  MX := 0;
  MY := 0;
  for I := 0 to N - 1 do
    begin
      MX := MX + X[I];
      MY := MY + Y[I];
    end;
  MX := MX / N;
  MY := MY / N;
  SXY := 0;
  SXX := 0;
  for I := 0 to N - 1 do
    begin
      SXY := SXY + (X[I] - MX) * (Y[I] - MY);
      SXX := SXX + Sqr(X[I] - MX);
    end;
  Result := IndSafeDiv(SXY, SXX);
end;

function IndOlsIntercept(const X, Y: TIndFloatArray): Double;
begin
  Result := IndMean(Y) - IndOlsSlope(X, Y) * IndMean(X);
end;

function IndOlsR2(const X, Y: TIndFloatArray): Double;
var
  I, N: Integer;
  A, B, SST, SSE, Predicted: Double;
begin
  N := Min(Length(X), Length(Y));
  if N < 2 then
      Exit(0);
  B := IndOlsSlope(X, Y);
  A := IndOlsIntercept(X, Y);
  SST := 0;
  SSE := 0;
  for I := 0 to N - 1 do
    begin
      Predicted := A + B * X[I];
      SST := SST + Sqr(Y[I] - IndMean(Y));
      SSE := SSE + Sqr(Y[I] - Predicted);
    end;
  if SST <= IndEps then
      Exit(0);
  Result := IndClamp(1 - SSE / SST, 0, 1);
end;

function IndGaussSolve(var A: TIndMatrix; var B: TIndFloatArray;
  const N: Integer): Boolean;
var
  I, J, K, Pivot: Integer;
  MaxAbs, Factor, T: Double;

  procedure SwapRows(const R1, R2: Integer);
  var
    J2: Integer;
    TD: Double;
  begin
    for J2 := 0 to N - 1 do
      begin
        TD := A[R1][J2];
        A[R1][J2] := A[R2][J2];
        A[R2][J2] := TD;
      end;
    TD := B[R1];
    B[R1] := B[R2];
    B[R2] := TD;
  end;

begin
  Result := False;
  if (N < 1) or (Length(A) < N) or (Length(B) < N) then
      Exit;
  for K := 0 to N - 1 do
    begin
      { Partial pivoting: without it, a WOE design matrix with one dominant
        feature loses the smaller coefficients entirely. }
      Pivot := K;
      MaxAbs := Abs(A[K][K]);
      for I := K + 1 to N - 1 do
        if Abs(A[I][K]) > MaxAbs then
          begin
            MaxAbs := Abs(A[I][K]);
            Pivot := I;
          end;
      if MaxAbs <= IndEps then
          Exit(False);
      if Pivot <> K then
          SwapRows(Pivot, K);
      for I := K + 1 to N - 1 do
        begin
          Factor := A[I][K] / A[K][K];
          if Factor = 0 then
              Continue;
          for J := K to N - 1 do
              A[I][J] := A[I][J] - Factor * A[K][J];
          B[I] := B[I] - Factor * B[K];
        end;
    end;
  for I := N - 1 downto 0 do
    begin
      T := B[I];
      for J := I + 1 to N - 1 do
          T := T - A[I][J] * B[J];
      if Abs(A[I][I]) <= IndEps then
          Exit(False);
      B[I] := T / A[I][I];
    end;
  Result := True;
end;

function IndMatrixRows(const M: TIndMatrix): Integer;
begin
  Result := Length(M);
end;

function IndMatrixCols(const M: TIndMatrix): Integer;
begin
  if Length(M) = 0 then
      Result := 0
  else
      Result := Length(M[0]);
end;

function IndClamp(const V, Lo, Hi: Double): Double;
begin
  if V < Lo then
      Result := Lo
  else if V > Hi then
      Result := Hi
  else
      Result := V;
end;

function IndSafeDiv(const Numerator, Denominator: Double): Double;
begin
  if Abs(Denominator) <= IndEps then
      Exit(0);
  Result := Numerator / Denominator;
end;

function IndClampInt(const V, Lo, Hi: Integer): Integer;
begin
  if V < Lo then
      Result := Lo
  else if V > Hi then
      Result := Hi
  else
      Result := V;
end;

function IndLogSafe(const V: Double): Double;
begin
  if V <= 0 then
      Exit(IndLogFloor);
  Result := Ln(V);
end;

end.
