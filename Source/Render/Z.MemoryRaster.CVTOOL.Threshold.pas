{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : fixed, adaptive, Otsu and triangle thresholding.     * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/thresh.cpp (cv::threshold,              * }
{ * cv::adaptiveThreshold, getThreshVal_Otsu_8u, getThreshVal_Triangle_8u)       * }
{ * and smooth.dispatch.cpp (getGaussianKernelBitExact) for the sigma and the    * }
{ * exact small kernel tables.                                                   * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ *   - MEAN_C    : T(x,y) = round(mean of BlockSize x BlockSize window)         * }
{ *   - GAUSSIAN_C: T(x,y) = round(gaussian weighted mean), sigma = 0.15*n+0.35  * }
{ *                 (upstream's sigma when sigma <= 0; identical to the classic  * }
{ *                 0.3*((n-1)/2 - 1) + 0.8 after the factor 2 in x is undone).  * }
{ *   - Borders use BORDER_REPLICATE. Implemented by materialising a padded      * }
{ *     plane, which makes both the box mean and the gaussian exact and fast     * }
{ *     (integral image for the box, separable kernel for the gaussian).         * }
{ *   - BINARY    : out = src > T - delta   (delta rounded with ceil)            * }
{ *     BINARY_INV: out = src <= T - delta  (delta rounded with floor)           * }
{ *     Note the strict '>' on the non inverted case: it is what makes a flat    * }
{ *     mid grey region come out black instead of half white.                    * }
{ *   - Fixed modes : BINARY, BINARY_INV, TRUNC, TOZERO and TOZERO_INV with      * }
{ *     the upstream strict src > thresh test and 8 bit maxValue.                * }
{ *   - Otsu maximizes between class variance over the 256 bin histogram; a      * }
{ *     uniform plane returns 0, matching getThreshVal_Otsu_8u.                  * }
{ *   - Triangle returns -1..256 because upstream can step outside a byte.       * }
{ *     ThresholdAutoPlaneTo applies the 8 bit src > 255 / src < 0 special       * }
{ *     cases instead of truncating the value.                                   * }
{ *   - Output is a Boolean mask because maxValue is meaningless for a mask      * }
{ *     consumer; use DrawToRaster on the plane wrapper to visualise it.         * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Threshold;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLAdaptiveMethod = (amMeanC, amGaussianC);

  { Maximum supported kernel length; upstream allows block sizes up to the image
    size, but beyond a few dozen taps the kernel is numerically zero anyway. }
  TCVTOOLTapArray = array [0 .. 127] of Double;

{ BlockSize must be odd and > 1 (upstream requirement). Delta follows the upstream
  sign convention: it is subtracted from the local mean, so a positive delta
  makes the threshold stricter. }
procedure AdaptiveThresholdPlane(const Src: TRasterPlane8;
  const Dst: TMorphologyBinaryzation;
  const Method: TCVTOOLAdaptiveMethod;
  const BlockSize: Integer; const Delta: Double;
  const Inverted: Boolean = False);

procedure AdaptiveThresholdRaster(const Src: TMRaster;
  const Dst: TMorphologyBinaryzation;
  const Method: TCVTOOLAdaptiveMethod;
  const BlockSize: Integer; const Delta: Double;
  const Inverted: Boolean = False;
  const GrayMode: TCVTOOLGrayMode = gmAverage); overload;

function AdaptiveThresholdRaster(const Src: TMRaster;
  const Method: TCVTOOLAdaptiveMethod;
  const BlockSize: Integer; const Delta: Double;
  const Inverted: Boolean = False;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TMorphologyBinaryzation; overload;

type
  TCVTOOLThresholdType = (ttBinary, ttBinaryInv, ttTrunc, ttToZero,
    ttToZeroInv);
  TCVTOOLAutoThreshold = (atOtsu, atTriangle);

{ Fixed-level thresholding, the cv::threshold 8 bit branch. The comparison is
  strictly src > thresh, as upstream. TRUNC clamps above the threshold to the
  threshold, TOZERO keeps values above it and clears the rest, TOZERO_INV is
  the reverse. Dst may alias Src. }
procedure ThresholdPlaneTo(const Src, Dst: TRasterPlane8;
  const Thresh, MaxVal: Byte;
  const ThreshType: TCVTOOLThresholdType = ttBinary);

function ThresholdPlane(const Src: TRasterPlane8;
  const Thresh, MaxVal: Byte;
  const ThreshType: TCVTOOLThresholdType = ttBinary): TRasterPlane8;

procedure ThresholdRasterTo(const Src: TMRaster; const Dst: TRasterPlane8;
  const Thresh, MaxVal: Byte;
  const ThreshType: TCVTOOLThresholdType = ttBinary;
  const GrayMode: TCVTOOLGrayMode = gmAverage);

function ThresholdRaster(const Src: TMRaster;
  const Thresh, MaxVal: Byte;
  const ThreshType: TCVTOOLThresholdType = ttBinary;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TRasterPlane8;

{ Otsu's between-class variance threshold; 0 for a uniform plane, matching
  upstream's zero return in that case. }
function OtsuThresholdPlane(const Src: TRasterPlane8): Byte;

{ Triangle threshold. The range is -1..256 because upstream can return values
  outside a byte; the automatic wrapper below applies the 8 bit special cases
  instead of truncating. Returns 0 for an empty plane. }
function TriangleThresholdPlane(const Src: TRasterPlane8): Integer;

{ Otsu/Triangle binary threshold. ThreshValue reports the exact automatic
  threshold (Triangle may be -1 or 256). }
procedure ThresholdAutoPlaneTo(const Src, Dst: TRasterPlane8;
  out ThreshValue: Integer; const Auto: TCVTOOLAutoThreshold;
  const MaxVal: Byte = 255; const Inverted: Boolean = False);

function ThresholdAutoPlane(const Src: TRasterPlane8;
  out ThreshValue: Integer; const Auto: TCVTOOLAutoThreshold;
  const MaxVal: Byte = 255;
  const Inverted: Boolean = False): TRasterPlane8;

implementation

{ Builds a plane grown by Pad pixels on every side, filled with replicated
  border values (BORDER_REPLICATE). Caller owns the result. }
function CVTOOLBuildPadded(const Src: TRasterPlane8; const Pad: Integer): TRasterPlane8;
var
  x, y, sx, sy: Integer;
begin
  Result := TRasterPlane8.Create;
  if (Src = nil) or Src.IsEmpty then
      Exit;

  Result.SetSize(Src.Width + Pad * 2, Src.Height + Pad * 2);
  for y := 0 to Result.Height - 1 do
    begin
      sy := CVTOOLClampInt(y - Pad, 0, Src.Height - 1);
      for x := 0 to Result.Width - 1 do
        begin
          sx := CVTOOLClampInt(x - Pad, 0, Src.Width - 1);
          Result.Pixel[x, y] := Src.Pixel[sx, sy];
        end;
    end;
end;

{ Exact 1D gaussian taps used by upstream for sigma <= 0. The small sizes come
  from the hard coded tables in getGaussianKernelBitExact (they are the classic
  gaussian rounded to binary fractions); larger sizes use the analytic formula. }
procedure CVTOOLGaussianTaps(const KSize: Integer; var Taps: TCVTOOLTapArray);
var
  i, Center: Integer;
  Sigma, Sum, d: Double;
begin
  if (KSize < 1) or (KSize > Length(Taps)) or ((KSize mod 2) = 0) then
      raise EArgumentException.Create('AdaptiveThreshold: invalid gaussian size');

  Center := (KSize - 1) div 2;
  case KSize of
    1:
      begin
        Taps[0] := 1;
        Exit;
      end;
    3:
      begin
        Taps[0] := 0.25; Taps[1] := 0.5; Taps[2] := 0.25;
        Exit;
      end;
    5:
      begin
        Taps[0] := 0.0625; Taps[1] := 0.25; Taps[2] := 0.375;
        Taps[3] := 0.25; Taps[4] := 0.0625;
        Exit;
      end;
    7:
      begin
        Taps[0] := 0.03125; Taps[1] := 0.109375; Taps[2] := 0.21875;
        Taps[3] := 0.28125; Taps[4] := 0.21875; Taps[5] := 0.109375;
        Taps[6] := 0.03125;
        Exit;
      end;
    9:
      begin
        Taps[0] := 4 / 256; Taps[1] := 13 / 256; Taps[2] := 30 / 256;
        Taps[3] := 51 / 256; Taps[4] := 60 / 256; Taps[5] := 51 / 256;
        Taps[6] := 30 / 256; Taps[7] := 13 / 256; Taps[8] := 4 / 256;
        Exit;
      end;
  end;

  Sigma := 0.15 * KSize + 0.35;
  Sum := 0;
  for i := 0 to KSize - 1 do
    begin
      d := i - Center;
      Taps[i] := Exp(-(d * d) / (2 * Sigma * Sigma));
      Sum := Sum + Taps[i];
    end;
  { Normalise to unit sum, as getGaussianKernel does. }
  for i := 0 to KSize - 1 do
      Taps[i] := Taps[i] / Sum;
end;

procedure AdaptiveThresholdPlane(const Src: TRasterPlane8;
  const Dst: TMorphologyBinaryzation;
  const Method: TCVTOOLAdaptiveMethod;
  const BlockSize: Integer; const Delta: Double; const Inverted: Boolean);
var
  W, H, x, y, Half, N, MeanV, SrcV: Integer;
  Padded: TRasterPlane8;
  II: TCVTOOLIntegralImage;
  Taps: TCVTOOLTapArray;
  ky, kx: Integer;
  Acc: Double;
  DeltaInt: Integer;
  Sum64: Int64;
  { Separable gaussian scratch: horizontal sums for every padded row. }
  Temp: array of Double;
  RowsPadded, RowBase: Integer;
  RowPtr: PByte;
begin
  if Dst = nil then
      raise EArgumentException.Create('AdaptiveThreshold: destination is nil');
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, False);
      Exit;
    end;
  if (BlockSize < 3) or ((BlockSize mod 2) = 0) then
      raise EArgumentException.Create('AdaptiveThreshold: block size must be odd and >= 3');
  if BlockSize > Length(Taps) then
      raise EArgumentException.Create('AdaptiveThreshold: block size too large');

  W := Src.Width;
  H := Src.Height;
  Half := BlockSize div 2;
  N := BlockSize * BlockSize;

  { upstream rounds delta up for THRESH_BINARY and down for BINARY_INV. }
  if Inverted then
      DeltaInt := Floor(Delta)
  else
      DeltaInt := Ceil(Delta);

  Dst.SetSize(W, H, False);
  Padded := CVTOOLBuildPadded(Src, Half);
  II := TCVTOOLIntegralImage.Create;
  try
    if Method = amMeanC then
      begin
        II.Build(Padded, False);
        for y := 0 to H - 1 do
          for x := 0 to W - 1 do
            begin
              Sum64 := II.BoxSum(x, y, x + BlockSize - 1, y + BlockSize - 1);
              { N is odd, so the integer half-up rounding below is exact. }
              MeanV := Integer((Sum64 + N div 2) div N);
              SrcV := Src.Pixel[x, y];
              if Inverted then
                  Dst.Pixel[x, y] := (SrcV - MeanV) <= -DeltaInt
              else
                  Dst.Pixel[x, y] := (SrcV - MeanV) > -DeltaInt;
            end;
      end
    else
      begin
        CVTOOLGaussianTaps(BlockSize, Taps);
        { Separable two pass instead of the former BlockSize^2 dot product per
          pixel.  A 31 x 31 window on a 760 x 1228 scan took 10.5 s with the
          direct 2D loop; the horizontal pass below reduces that to about
          BlockSize taps per pixel, which is the same arithmetic the reference
          implementation performs (separable kernels are exact in real
          arithmetic), just evaluated in a different order.  The accumulated
          result is still a double, so Round() keeps the upstream rounding rule. }
        RowsPadded := H + BlockSize - 1;
        SetLength(Temp, RowsPadded * W);
        for y := 0 to RowsPadded - 1 do
          begin
            RowPtr := Padded.ScanLine[y];
            RowBase := y * W;
            for x := 0 to W - 1 do
              begin
                Acc := 0;
                for kx := 0 to BlockSize - 1 do
                    Acc := Acc + Taps[kx] * PByteArray(RowPtr)^[x + kx];
                Temp[RowBase + x] := Acc;
              end;
          end;
        for y := 0 to H - 1 do
          for x := 0 to W - 1 do
            begin
              Acc := 0;
              for ky := 0 to BlockSize - 1 do
                  Acc := Acc + Taps[ky] * Temp[(y + ky) * W + x];
              MeanV := CVTOOLClampInt(Round(Acc), 0, 255);
              SrcV := Src.Pixel[x, y];
              if Inverted then
                  Dst.Pixel[x, y] := (SrcV - MeanV) <= -DeltaInt
              else
                  Dst.Pixel[x, y] := (SrcV - MeanV) > -DeltaInt;
            end;
      end;
  finally
    DisposeObject(II);
    DisposeObject(Padded);
  end;
end;

procedure AdaptiveThresholdRaster(const Src: TMRaster;
  const Dst: TMorphologyBinaryzation;
  const Method: TCVTOOLAdaptiveMethod;
  const BlockSize: Integer; const Delta: Double;
  const Inverted: Boolean; const GrayMode: TCVTOOLGrayMode); overload;
var
  Plane: TRasterPlane8;
begin
  if Src = nil then
    begin
      if Dst <> nil then
          Dst.SetSize(0, 0, False);
      Exit;
    end;

  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    AdaptiveThresholdPlane(Plane, Dst, Method, BlockSize, Delta, Inverted);
  finally
    DisposeObject(Plane);
  end;
end;

function AdaptiveThresholdRaster(const Src: TMRaster;
  const Method: TCVTOOLAdaptiveMethod;
  const BlockSize: Integer; const Delta: Double;
  const Inverted: Boolean; const GrayMode: TCVTOOLGrayMode): TMorphologyBinaryzation; overload;
begin
  Result := TMorphologyBinaryzation.Create;
  AdaptiveThresholdRaster(Src, Result, Method, BlockSize, Delta, Inverted, GrayMode);
end;

procedure ThresholdPlaneTo(const Src, Dst: TRasterPlane8;
  const Thresh, MaxVal: Byte; const ThreshType: TCVTOOLThresholdType);
var
  X, Y: Integer;
  V, D: Byte;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if Dst <> Src then
      Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        V := Src.Pixel[X, Y];
        case ThreshType of
          ttBinaryInv:
            if V > Thresh then
                D := 0
            else
                D := MaxVal;
          ttTrunc:
            if V > Thresh then
                D := Thresh
            else
                D := V;
          ttToZero:
            if V > Thresh then
                D := V
            else
                D := 0;
          ttToZeroInv:
            if V > Thresh then
                D := 0
            else
                D := V;
          else
            if V > Thresh then
                D := MaxVal
            else
                D := 0;
        end;
        Dst.Pixel[X, Y] := D;
      end;
end;

function ThresholdPlane(const Src: TRasterPlane8;
  const Thresh, MaxVal: Byte;
  const ThreshType: TCVTOOLThresholdType): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ThresholdPlaneTo(Src, Result, Thresh, MaxVal, ThreshType);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure ThresholdRasterTo(const Src: TMRaster; const Dst: TRasterPlane8;
  const Thresh, MaxVal: Byte; const ThreshType: TCVTOOLThresholdType;
  const GrayMode: TCVTOOLGrayMode);
var
  Plane: TRasterPlane8;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    ThresholdPlaneTo(Plane, Dst, Thresh, MaxVal, ThreshType);
  finally
    DisposeObject(Plane);
  end;
end;

function ThresholdRaster(const Src: TMRaster;
  const Thresh, MaxVal: Byte;
  const ThreshType: TCVTOOLThresholdType;
  const GrayMode: TCVTOOLGrayMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ThresholdRasterTo(Src, Result, Thresh, MaxVal, ThreshType, GrayMode);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function OtsuThresholdPlane(const Src: TRasterPlane8): Byte;
var
  H: array [0 .. 255] of Int64;
  X, Y, I: Integer;
  Total: Int64;
  Scale, Mu, Mu1, Q1, Q2, Mu2, Sigma, MaxSigma, P: Double;
  MaxI: Integer;
begin
  Result := 0;
  if (Src = nil) or Src.IsEmpty then
      Exit;
  for I := 0 to 255 do
      H[I] := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(H[Src.Pixel[X, Y]]);
  Total := Int64(Src.Width) * Src.Height;
  Scale := 1.0 / Total;

  Mu := 0;
  for I := 0 to 255 do
      Mu := Mu + I * H[I];
  Mu := Mu * Scale;

  Mu1 := 0;
  Q1 := 0;
  MaxSigma := 0;
  MaxI := 0;
  for I := 0 to 255 do
    begin
      P := H[I] * Scale;
      Mu1 := Mu1 * Q1;
      Q1 := Q1 + P;
      Q2 := 1.0 - Q1;
      if (Min(Q1, Q2) < 1.1920929e-7) or
        (Max(Q1, Q2) > 1.0 - 1.1920929e-7) then
          Continue;
      Mu1 := (Mu1 + I * P) / Q1;
      Mu2 := (Mu - Q1 * Mu1) / Q2;
      Sigma := Q1 * Q2 * Sqr(Mu1 - Mu2);
      if Sigma > MaxSigma then
        begin
          MaxSigma := Sigma;
          MaxI := I;
        end;
    end;
  Result := Byte(MaxI);
end;

function TriangleThresholdPlane(const Src: TRasterPlane8): Integer;
var
  H, RH: array [0 .. 255] of Integer;
  X, Y, I, J, Tmp: Integer;
  LeftBound, RightBound, MaxH, MaxInd, Thresh: Integer;
  Flipped: Boolean;
  A, B, Dist, TempDist: Double;
begin
  Result := 0;
  if (Src = nil) or Src.IsEmpty then
      Exit;
  for I := 0 to 255 do
      H[I] := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(H[Src.Pixel[X, Y]]);

  LeftBound := 0;
  for I := 0 to 255 do
    if H[I] > 0 then
      begin
        LeftBound := I;
        Break;
      end;
  if LeftBound > 0 then
      Dec(LeftBound);

  RightBound := 0;
  for I := 255 downto 1 do
    if H[I] > 0 then
      begin
        RightBound := I;
        Break;
      end;
  if RightBound < 255 then
      Inc(RightBound);

  MaxH := 0;
  MaxInd := 0;
  for I := 0 to 255 do
    if H[I] > MaxH then
      begin
        MaxH := H[I];
        MaxInd := I;
      end;

  Flipped := False;
  if MaxInd - LeftBound < RightBound - MaxInd then
    begin
      Flipped := True;
      for I := 0 to 255 do
          RH[I] := H[255 - I];
      LeftBound := 255 - RightBound;
      MaxInd := 255 - MaxInd;
    end
  else
    for I := 0 to 255 do
        RH[I] := H[I];

  Thresh := LeftBound;
  A := MaxH;
  B := LeftBound - MaxInd;
  Dist := 0;
  for I := LeftBound + 1 to MaxInd do
    begin
      TempDist := A * I + B * RH[I];
      if TempDist > Dist then
        begin
          Dist := TempDist;
          Thresh := I;
        end;
    end;
  Dec(Thresh);
  if Flipped then
      Thresh := 255 - Thresh;
  Result := Thresh;
end;

procedure ThresholdAutoPlaneTo(const Src, Dst: TRasterPlane8;
  out ThreshValue: Integer; const Auto: TCVTOOLAutoThreshold;
  const MaxVal: Byte; const Inverted: Boolean);
var
  X, Y: Integer;
  FillValue: Byte;
begin
  ThreshValue := 0;
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if Auto = atTriangle then
      ThreshValue := TriangleThresholdPlane(Src)
  else
      ThreshValue := OtsuThresholdPlane(Src);

  if (ThreshValue < 0) or (ThreshValue >= 255) then
    begin
      if (ThreshValue >= 255) = Inverted then
          FillValue := MaxVal
      else
          FillValue := 0;
      Dst.SetSize(Src.Width, Src.Height, FillValue);
      if Dst = Src then
          for Y := 0 to Src.Height - 1 do
            for X := 0 to Src.Width - 1 do
                Dst.Pixel[X, Y] := FillValue;
      Exit;
    end;

  if Inverted then
      ThresholdPlaneTo(Src, Dst, Byte(ThreshValue), MaxVal, ttBinaryInv)
  else
      ThresholdPlaneTo(Src, Dst, Byte(ThreshValue), MaxVal, ttBinary);
end;

function ThresholdAutoPlane(const Src: TRasterPlane8;
  out ThreshValue: Integer; const Auto: TCVTOOLAutoThreshold;
  const MaxVal: Byte; const Inverted: Boolean): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ThresholdAutoPlaneTo(Src, Result, ThreshValue, Auto, MaxVal, Inverted);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
