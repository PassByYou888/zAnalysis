{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : gaussian blur of a plane.                            * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/smooth.dispatch.cpp                     * }
{ *   getGaussianKernelBitExact (line ~81), getGaussianKernelFixedPoint_ED       * }
{ *   (line ~224), createGaussianKernels (line ~280), GaussianBlur (line ~609);  * }
{ * modules/imgproc/src/smooth.simd.hpp                                          * }
{ *   hlineSmooth3N121Impl (line ~196), hlineSmooth5N (line ~347),               * }
{ *   hlineSmooth5N14641 (line ~547), hlineSmooth5Nabcba (line ~750),            * }
{ *   GaussianBlurFixedPointImpl (line ~2201).                                   * }
{ *                                                                              * }
{ * What upstream actually does, verified by reading the code                    * }
{ * - Kernel weights: for sigma <= 0 and ksize 1, 3, 5, 7 or 9 it returns exact  * }
{ *   rational tables (1, 1/4 1/2 1/4, 1/16 4/16 6/16 4/16 1/16, and the 8/256   * }
{ *   and 4/256 families), not a gaussian curve. For every other size it uses    * }
{ *   sigma = 0.15 * ksize + 0.35 and evaluates exp(x^2 * -0.125 / sigma^2) in   * }
{ *   softdouble, normalises by the sum, then mirrors the half kernel.           * }
{ * - The 8 bit path then converts those weights to ufixedpoint16 (1/256) with   * }
{ *   error diffusion: adj = weight * 256 + carry, out = cvRound(adj),           * }
{ *   carry = adj - out, and finally the centre tap is forced to 256 - sum so    * }
{ *   the quantised kernel sums exactly to 256.                                  * }
{ * - The filter itself runs as two one dimensional passes through               * }
{ *   GaussianBlurFixedPointImpl with type specific inner loops; every product   * }
{ *   of a pixel by a 16 bit tap is truncated on the way, so the intermediate    * }
{ *   carries a rounding error per tap and per pass.                             * }
{ *                                                                              * }
{ * This unit, and why                                                           * }
{ * - Kernel: the same exact tables for sigma <= 0 and ksize <= 9 (multiplied by * }
{ *   4096 to reach 1/2^20, which is exact because every table entry is a        * }
{ *   multiple of 1/256), and the same sigma = 0.15 * ksize + 0.35 expression    * }
{ *   plus exp() normalisation otherwise, quantised by the same error diffusion  * }
{ *   scheme at 20 bits instead of 8. The taps sum exactly to 2^20 by            * }
{ *   construction, so a constant image survives the filter unchanged.           * }
{ * - Filter: two passes in Int64 with a single final division by 2^40 that      * }
{ *   rounds to nearest, ties to even. This is the deviation: upstream truncates * }
{ *   per tap in ufixedpoint16 and can drift by a level on low contrast edges,   * }
{ *   while a single rounding at the end cannot. The two agree wherever the      * }
{ *   upstream chain happens to be exact, which includes every kernel whose taps * }
{ *   are multiples of 1/256 (all the sigma <= 0 tables) and, empirically, the   * }
{ *   great majority of ordinary pixels everywhere else.                         * }
{ * - Rationale for the single rounding: reproducing the per tap truncation of   * }
{ *   the upstream chain would require reproducing its exact instruction order   * }
{ *   (the 3N121 kernel shifts one tap by 2 bits, the 14641 kernel uses a        * }
{ *   different accumulation order, and the row and column loops differ again),  * }
{ *   which is not observable from the outside and would only add fragility.     * }
{ * - exp() is the only floating point call in the kernel builder; its result is * }
{ *   stored in Double locals at every step, so x87 cannot keep an 80 bit value  * }
{ *   the produced taps are integers, so the filter itself is bit identical.     * }
{ *   bit identical on every target. The tests print the taps, which makes any   * }
{ *   libm difference visible instead of silent.                                 * }
{ *                                                                              * }
{ * Not reproduced                                                               * }
{ * - The binomial fast path used when both sigmas are zero and the kernel is    * }
{ *   square (cv_hal_gaussianBlurBinomial) is a performance shortcut with the    * }
{ *   same maths, so it is not needed here.                                      * }
{ * - ksize == 0 with sigma > 0 derivation (round(sigma * 6 + 1) | 1 for 8 bit)  * }
{ *   is implemented, because it is the documented way to ask for "sigma only".  * }
{ * - Non square kernels are supported through separate KSizeX / KSizeY, but a   * }
{ *   single sigma parameter per axis; upstream's sigmaY <= 0 fallback to sigmaX * }
{ *   is kept.                                                                   * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Gaussian;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Remap;

const
  { Fixed point precision of a gaussian tap: one unit is 1 / 2^20. }
  CVTOOLGaussianScaleBits = 20;

type
  TCVTOOLTaps = array of Integer;

{ Rounds a non negative Double to the nearest integer, ties to even. Written so
  that both the x87 and the SSE2 code path produce the same integer: the value is
  truncated first and the fractional part is compared explicitly. }
function CVTOOLRoundDoubleHalfEven(const V: Double): Int64;

{ One dimensional gaussian taps at 1 / 2^20, summing exactly to 2^20.
  KSize must be odd and positive; Sigma <= 0 selects the exact upstream tables
  for KSize in 1, 3, 5, 7, 9 and sigma = 0.15 * KSize + 0.35 otherwise. }
function CVTOOLGaussianTaps(const KSize: Integer;
  const Sigma: Double): TCVTOOLTaps;

{ Filter with explicit tap sets. Both sets must be odd and sum to exactly 2^20,
  which CVTOOLGaussianTaps guarantees; this is the primitive form so a caller can
  build a kernel once and reuse it across many images, and it is what the tests
  use to compare against a reference without regenerating taps. }
procedure GaussianBlurTapsPlaneTo(const Src: TRasterPlane8;
  const Dst: TRasterPlane8; const TapsX, TapsY: TCVTOOLTaps;
  const Border: TCVTOOLBorderMode = bmReflect101);

{ Blur of Src into Dst, Dst resized to the source size. An empty source collapses
  Dst to 0x0. KSizeX / KSizeY <= 0 are derived from the sigmas the way upstream
  does it for 8 bit data; SigmaY <= 0 falls back to SigmaX. Src and Dst may be
  the same plane. }
procedure GaussianBlurPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode = bmReflect101);

function GaussianBlurPlane(const Src: TRasterPlane8;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode = bmReflect101): TRasterPlane8;

{ Square kernel convenience form. }
procedure GaussianBlurPlaneSquareTo(const Src: TRasterPlane8;
  const Dst: TRasterPlane8; const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode = bmReflect101);

function GaussianBlurPlaneSquare(const Src: TRasterPlane8;
  const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode = bmReflect101): TRasterPlane8;

{ Raster wrappers, all four channels including alpha. }
procedure GaussianBlurRasterTo(const Src, Dst: TMRaster;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode = bmReflect101);

function GaussianBlurRaster(const Src: TMRaster;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode = bmReflect101): TMRaster;

procedure GaussianBlurRasterSquareTo(const Src, Dst: TMRaster;
  const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode = bmReflect101);

function GaussianBlurRasterSquare(const Src: TMRaster;
  const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode = bmReflect101): TMRaster;

implementation

const
  { Numerators over 256, exactly the tables getGaussianKernelBitExact returns for
    sigma <= 0. Every entry is a multiple of 1/256, so multiplying by 4096 gives
    an exact 1/2^20 tap and the sum stays 2^20. }
  Table1: array [0 .. 0] of Integer = (256);
  Table3: array [0 .. 2] of Integer = (64, 128, 64);
  Table5: array [0 .. 4] of Integer = (16, 64, 96, 64, 16);
  Table7: array [0 .. 6] of Integer = (8, 28, 56, 72, 56, 28, 8);
  Table9: array [0 .. 8] of Integer = (4, 13, 30, 51, 60, 51, 30, 13, 4);

function CVTOOLRoundDoubleHalfEven(const V: Double): Int64;
var
  Q: Int64;
  F: Double;
begin
  if V <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  Q := Int64(Trunc(V));
  F := V - Q * 1.0;
  if F > 0.5 then
      Inc(Q)
  else if (F = 0.5) and Odd(Q) then
      Inc(Q);
  Result := Q;
end;

function CVTOOLGaussianTaps(const KSize: Integer;
  const Sigma: Double): TCVTOOLTaps;
var
  N, N2, I, X: Integer;
  SigmaUsed, Scale2, Sum_, Mul1, Value_, Adj, Err: Double;
  Half: array of Double;
  SumHalf: Int64;
  Center: Integer;
begin
  N := KSize;
  if N <= 0 then
      raise EArgumentException.CreateFmt(
      'GaussianBlur: kernel size must be positive (given %d)', [N]);
  if N mod 2 = 0 then
      raise EArgumentException.CreateFmt(
      'GaussianBlur: kernel size must be odd (given %d)', [N]);

  Result := nil;
  SetLength(Result, N);

  if (Sigma <= 0) and ((N = 1) or (N = 3) or (N = 5) or (N = 7) or (N = 9)) then
    begin
      for I := 0 to N - 1 do
        case N of
          1: Result[I] := Table1[I] * 4096;
          3: Result[I] := Table3[I] * 4096;
          5: Result[I] := Table5[I] * 4096;
          7: Result[I] := Table7[I] * 4096;
        else
          Result[I] := Table9[I] * 4096;
        end;
      Exit;
    end;

  if Sigma > 0 then
      SigmaUsed := Sigma
  else
      SigmaUsed := 0.15 * N + 0.35;
  Scale2 := -0.125 / (SigmaUsed * SigmaUsed);

  N2 := (N - 1) div 2;
  SetLength(Half, N2);
  Sum_ := 0.0;
  for I := 0 to N2 - 1 do
    begin
      X := 1 - N + 2 * I;
      Value_ := X * 1.0;
      Value_ := Value_ * Value_;
      Value_ := Value_ * Scale2;
      Half[I] := Exp(Value_);
      Sum_ := Sum_ + Half[I];
    end;
  Sum_ := Sum_ * 2.0 + 1.0;
  Mul1 := 1.0 / Sum_;

  { Error diffused quantisation at 20 bits, the same scheme upstream applies at
    8 bits, with the centre forced so the taps sum exactly to 2^20. }
  Err := 0.0;
  SumHalf := 0;
  for I := 0 to N2 - 1 do
    begin
      Value_ := Half[I] * Mul1;
      Value_ := Value_ * 1048576.0;
      Adj := Value_ + Err;
      Result[I] := Integer(CVTOOLRoundDoubleHalfEven(Adj));
      Err := Adj - Result[I] * 1.0;
      Result[N - 1 - I] := Result[I];
      Inc(SumHalf, Result[I]);
    end;
  Center := (1 shl CVTOOLGaussianScaleBits) - 2 * Integer(SumHalf);
  if Center < 0 then
      Center := 0;
  Result[N2] := Center;
end;

procedure GaussianBlurTapsPlaneTo(const Src: TRasterPlane8;
  const Dst: TRasterPlane8; const TapsX, TapsY: TCVTOOLTaps;
  const Border: TCVTOOLBorderMode);
var
  W, H, KX, KY, AX, AY, X, Y, I, J, Idx: Integer;
  HSum: array of Int64;
  Result_: array of Byte;
  Sum: Int64;
  Q, R, D: Int64;
  MaxV: Integer;
  SumX, SumY: Int64;
begin
  KX := Length(TapsX);
  KY := Length(TapsY);
  if (KX <= 0) or (KX mod 2 = 0) then
      raise EArgumentException.CreateFmt(
      'GaussianBlur: tap count must be positive and odd (given %d)', [KX]);
  if (KY <= 0) or (KY mod 2 = 0) then
      raise EArgumentException.CreateFmt(
      'GaussianBlur: tap count must be positive and odd (given %d)', [KY]);
  SumX := 0;
  for I := 0 to KX - 1 do
      Inc(SumX, TapsX[I]);
  SumY := 0;
  for J := 0 to KY - 1 do
      Inc(SumY, TapsY[J]);
  if (SumX <> (Int64(1) shl CVTOOLGaussianScaleBits)) or
    (SumY <> (Int64(1) shl CVTOOLGaussianScaleBits)) then
      raise EArgumentException.CreateFmt(
      'GaussianBlur: taps must sum to 2^%d, got %d and %d',
      [CVTOOLGaussianScaleBits, SumX, SumY]);

  W := Src.Width;
  H := Src.Height;
  AX := KX div 2;
  AY := KY div 2;

  SetLength(HSum, W * H);
  SetLength(Result_, W * H);

  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        for I := 0 to KX - 1 do
          begin
            Idx := CVTOOLBorderIndex(Int64(X) + I - AX, W, Border);
            if Idx >= 0 then
                Sum := Sum + Int64(TapsX[I]) * Src.ScanLine[Y][Idx];
          end;
        HSum[Y * W + X] := Sum;
      end;

  D := Int64(1) shl 40;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        for J := 0 to KY - 1 do
          begin
            Idx := CVTOOLBorderIndex(Int64(Y) + J - AY, H, Border);
            if Idx >= 0 then
                Sum := Sum + Int64(TapsY[J]) * HSum[Idx * W + X];
          end;
        { Single division by 2^40, ties to even, then the clamp. }
        Q := Sum div D;
        R := Sum - Q * D;
        if R * 2 > D then
            Inc(Q)
        else if (R * 2 = D) and Odd(Q) then
            Inc(Q);
        if Q > 255 then
            MaxV := 255
        else if Q < 0 then
            MaxV := 0
        else
            MaxV := Integer(Q);
        Result_[Y * W + X] := Byte(MaxV);
      end;

  Dst.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Dst.ScanLine[Y][X] := Result_[Y * W + X];
end;

procedure GaussianBlurPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode);
var
  KX, KY: Integer;
  SigX, SigY: Double;
  TapsX, TapsY: TCVTOOLTaps;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  SigX := SigmaX;
  SigY := SigmaY;
  if SigY <= 0 then
      SigY := SigX;

  KX := KSizeX;
  KY := KSizeY;
  { Upstream derivation for 8 bit data: round(sigma * 6 + 1) or 1. }
  if (KX <= 0) and (SigX > 0) then
      KX := Integer(CVTOOLRoundDoubleHalfEven(SigX * 6.0 + 1.0)) or 1;
  if (KY <= 0) and (SigY > 0) then
      KY := Integer(CVTOOLRoundDoubleHalfEven(SigY * 6.0 + 1.0)) or 1;
  if (KX <= 0) or (KY <= 0) then
      raise EArgumentException.CreateFmt(
      'GaussianBlur: cannot derive a kernel size from sigma %g / %g',
      [SigX, SigY]);
  if SigX < 0 then
      SigX := 0;
  if SigY < 0 then
      SigY := 0;

  TapsX := CVTOOLGaussianTaps(KX, SigX);
  TapsY := CVTOOLGaussianTaps(KY, SigY);

  { Every tap set sums to exactly 2^20, so the worst case response is
    255 * 2^40, about 2.8e14, and always fits Int64. Nothing can overflow here,
    unlike the Sobel and box accumulators which need an explicit bound check. }
  GaussianBlurTapsPlaneTo(Src, Dst, TapsX, TapsY, Border);
end;

function GaussianBlurPlane(const Src: TRasterPlane8;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    GaussianBlurPlaneTo(Src, Result, KSizeX, KSizeY, SigmaX, SigmaY, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure GaussianBlurPlaneSquareTo(const Src: TRasterPlane8;
  const Dst: TRasterPlane8; const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode);
begin
  GaussianBlurPlaneTo(Src, Dst, KSize, KSize, Sigma, Sigma, Border);
end;

function GaussianBlurPlaneSquare(const Src: TRasterPlane8;
  const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := GaussianBlurPlane(Src, KSize, KSize, Sigma, Sigma, Border);
end;

procedure GaussianBlurRasterTo(const Src, Dst: TMRaster;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  X, Y: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  PlaneA := TRasterPlane8.Create;
  try
    SrcPlane.BuildFromChannel(Src, mpR);
    GaussianBlurPlaneTo(SrcPlane, PlaneR, KSizeX, KSizeY, SigmaX, SigmaY, Border);
    SrcPlane.BuildFromChannel(Src, mpG);
    GaussianBlurPlaneTo(SrcPlane, PlaneG, KSizeX, KSizeY, SigmaX, SigmaY, Border);
    SrcPlane.BuildFromChannel(Src, mpB);
    GaussianBlurPlaneTo(SrcPlane, PlaneB, KSizeX, KSizeY, SigmaX, SigmaY, Border);
    SrcPlane.BuildFromChannel(Src, mpA);
    GaussianBlurPlaneTo(SrcPlane, PlaneA, KSizeX, KSizeY, SigmaX, SigmaY, Border);

    Dst.SetSize(Src.Width, Src.Height, RColor(0, 0, 0, 0));
    for Y := 0 to Dst.Height - 1 do
      for X := 0 to Dst.Width - 1 do
          Dst.Pixel[X, Y] := RColor(PlaneR.Pixel[X, Y], PlaneG.Pixel[X, Y],
            PlaneB.Pixel[X, Y], PlaneA.Pixel[X, Y]);
  finally
    DisposeObject(SrcPlane);
    DisposeObject(PlaneR);
    DisposeObject(PlaneG);
    DisposeObject(PlaneB);
    DisposeObject(PlaneA);
  end;
end;

function GaussianBlurRaster(const Src: TMRaster;
  const KSizeX, KSizeY: Integer; const SigmaX, SigmaY: Double;
  const Border: TCVTOOLBorderMode): TMRaster;
begin
  Result := TMRaster.Create;
  try
    GaussianBlurRasterTo(Src, Result, KSizeX, KSizeY, SigmaX, SigmaY, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure GaussianBlurRasterSquareTo(const Src, Dst: TMRaster;
  const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode);
begin
  GaussianBlurRasterTo(Src, Dst, KSize, KSize, Sigma, Sigma, Border);
end;

function GaussianBlurRasterSquare(const Src: TMRaster;
  const KSize: Integer; const Sigma: Double;
  const Border: TCVTOOLBorderMode): TMRaster;
begin
  Result := GaussianBlurRaster(Src, KSize, KSize, Sigma, Sigma, Border);
end;

end.
