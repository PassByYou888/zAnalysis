{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : 8-bit histogram, equalisation and comparison.        * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/histogram.cpp, the calcHist /           * }
{ * equalizeHist / compareHist family, restricted to the one channel 8-bit       * }
{ * path used by this library.                                                   * }
{ *                                                                              * }
{ * Scope reproduced                                                             * }
{ * - calcHist over a plane, a binary mask or a grey TMRaster.                   * }
{ * - equalizeHist: first non zero bin maps to 0, the last occupied bin maps     * }
{ *   to 255, intermediate bins follow the cumulative distribution with          * }
{ *   round half even. A constant image is returned unchanged, matching          * }
{ *   OpenCV setTo(i).                                                           * }
{ * - compareHist correlation, chi-square, intersection and Bhattacharyya        * }
{ *   over the raw 256 bin counts. The formulas are OpenCV exact; input          * }
{ *   normalisation is the caller responsibility.                                * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Only 8-bit single channel histograms. No multi-channel, 16-bit, float      * }
{ *   or sparse histogram API.                                                   * }
{ * - calcHist accepts a same-size binary mask; OpenCV general mask offset is    * }
{ *   not reproduced.                                                            * }
{ * - equalizeHist has no mask parameter; use CalcHistMaskedPlane if a           * }
{ *   masked histogram is needed.                                                * }
{ * - compareHist uses raw counts and OpenCV exact correlation formula. A        * }
{ *   zero variance still returns 1, matching OpenCV.                            * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - All counting is integer. Equalisation divides a Double cumulative          * }
{ *   count by a Double denominator and rounds half even, so the LUT is          * }
{ *   compiler independent. No locale dependent formatting is used.              * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Histogram;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  { 256 bin histogram of an 8-bit plane. Counts are Int64 so a large image
    cannot overflow a 32-bit accumulator. }
  TCVTOOLHistogram = array [0 .. 255] of Int64;

  { A 0..255 byte mapping produced by equalizeHist. }
  TCVTOOLHistogramLUT = array [0 .. 255] of Byte;

  TCVTOOLHistogramCompare = (hcmCorrelation, hcmChiSquare,
    hcmIntersection, hcmBhattacharyya);

{ Histogram of every pixel in Src. Nil or empty input gives all zero counts. }
function CalcHistPlane(const Src: TRasterPlane8): TCVTOOLHistogram;

{ Histogram of pixels whose mask byte is non zero. Mask and Src must have the
  same dimensions; a nil mask counts every pixel. }
function CalcHistMaskedPlane(const Src: TRasterPlane8;
  const Mask: TMorphologyBinaryzation): TCVTOOLHistogram;

{ Histogram of a binary mask: set pixels are counted in bin 255. }
function CalcHistBinary(const Src: TMorphologyBinaryzation): TCVTOOLHistogram;

{ Grey histogram of a colour raster. Alpha is not counted. }
function CalcHistRaster(const Src: TMRaster;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TCVTOOLHistogram;

function HistogramTotal(const H: TCVTOOLHistogram): Int64;

{ Builds the equalisation mapping. Returns False for a nil or empty source; the
  mapping is then all zero. A non empty source always returns True. }
function EqualizeHistLUT(const Src: TRasterPlane8;
  var LUT: TCVTOOLHistogramLUT): Boolean;

{ Equalises a plane in place or into a separate destination. The histogram is
  built before any destination byte is written, so Src and Dst may alias. }
procedure EqualizeHistPlaneTo(const Src, Dst: TRasterPlane8);

function EqualizeHistPlane(const Src: TRasterPlane8): TRasterPlane8;

{ Scales the 256 raw counts into a byte LUT. The largest bin maps to MaxValue;
  all other bins are proportional. An all-zero histogram produces an all-zero
  LUT. This is the usual preparation step for CalcBackProjectPlane. }
function NormalizeHistLUT(const H: TCVTOOLHistogram;
  const MaxValue: Byte = 255): TCVTOOLHistogramLUT;

{ Back projection: Dst(x,y) = LUT[Src(x,y)]. Dst is resized to Src; a nil or
  empty source produces 0 x 0. Src and Dst may alias because each pixel is
  independent. }
procedure CalcBackProjectPlaneTo(const Src, Dst: TRasterPlane8;
  const LUT: TCVTOOLHistogramLUT);

function CalcBackProjectPlane(const Src: TRasterPlane8;
  const LUT: TCVTOOLHistogramLUT): TRasterPlane8;

{ Standard histogram comparison over raw counts. Identical histograms give
  correlation 1, chi-square 0, intersection = total and Bhattacharyya 0.
  Chi-square is sum((a-b)^2/a) and skips bins where a is zero; the symmetric
  (a+b) denominator is OpenCV's CHISQR_ALT and is not exposed. }
function CompareHist(const A, B: TCVTOOLHistogram;
  const Method: TCVTOOLHistogramCompare): Double;

implementation

function RoundHalfEvenLocal(const V: Double): Int64;
var
  Base: Int64;
  Frac: Double;
begin
  Base := Trunc(V);
  Frac := V - Base;
  if Frac > 0.5 then
      Inc(Base)
  else if Frac < -0.5 then
      Dec(Base)
  else if Frac = 0.5 then
    begin
      if (Base and 1) <> 0 then
          Inc(Base);
    end
  else if Frac = -0.5 then
    begin
      if (Base and 1) <> 0 then
          Dec(Base);
    end;
  Result := Base;
end;

function CalcHistPlane(const Src: TRasterPlane8): TCVTOOLHistogram;
var
  X, Y: Integer;
  Row: PByte;
begin
  FillChar(Result, SizeOf(Result), 0);
  if (Src = nil) or Src.IsEmpty then
      Exit;

  for Y := 0 to Src.Height - 1 do
    begin
      Row := Src.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
          Inc(Result[Row[X]]);
    end;
end;

function CalcHistMaskedPlane(const Src: TRasterPlane8;
  const Mask: TMorphologyBinaryzation): TCVTOOLHistogram;
var
  X, Y: Integer;
  Row: PByte;
begin
  if Mask = nil then
      Exit(CalcHistPlane(Src));

  FillChar(Result, SizeOf(Result), 0);
  if (Src = nil) or Src.IsEmpty then
      Exit;
  if (Mask.Width <> Src.Width) or (Mask.Height <> Src.Height) then
      raise EArgumentException.CreateFmt(
        'CalcHistMaskedPlane: mask is %dx%d, source is %dx%d',
        [Mask.Width, Mask.Height, Src.Width, Src.Height]);

  for Y := 0 to Src.Height - 1 do
    begin
      Row := Src.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
        if Mask.Pixel[X, Y] then
            Inc(Result[Row[X]]);
    end;
end;

function CalcHistBinary(const Src: TMorphologyBinaryzation): TCVTOOLHistogram;
var
  X, Y: Integer;
begin
  FillChar(Result, SizeOf(Result), 0);
  if Src = nil then
      Exit;

  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Src.Pixel[X, Y] then
          Inc(Result[255]);
end;

function CalcHistRaster(const Src: TMRaster;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLHistogram;
var
  X, Y: Integer;
  Color_: TRColor;
begin
  FillChar(Result, SizeOf(Result), 0);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;

  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Color_ := Src.Pixel[X, Y];
        Inc(Result[CVTOOLGrayOfColor(Color_, GrayMode)]);
      end;
end;

function HistogramTotal(const H: TCVTOOLHistogram): Int64;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 255 do
      Result := Result + H[I];
end;

function EqualizeHistLUT(const Src: TRasterPlane8;
  var LUT: TCVTOOLHistogramLUT): Boolean;
var
  H: TCVTOOLHistogram;
  I, First: Integer;
  Total, Cdf, CdfMin, Denom: Int64;
  V: Int64;
begin
  FillChar(LUT, SizeOf(LUT), 0);
  if (Src = nil) or Src.IsEmpty then
      Exit(False);

  H := CalcHistPlane(Src);
  Total := HistogramTotal(H);
  First := 0;
  while (First < 256) and (H[First] = 0) do
      Inc(First);
  if First = 256 then
      Exit(True);

  CdfMin := H[First];
  Denom := Total - CdfMin;
  if Denom <= 0 then
    begin
      { OpenCV writes dst.setTo(i) for a constant source. Keep that value
        in the LUT so the generic mapping path reproduces it. }
      LUT[First] := Byte(First);
      Exit(True);
    end;

  Cdf := 0;
  for I := First to 255 do
    begin
      Cdf := Cdf + H[I];
      V := RoundHalfEvenLocal((Cdf - CdfMin) * 255.0 / Denom);
      if V < 0 then
          V := 0
      else if V > 255 then
          V := 255;
      LUT[I] := Byte(V);
    end;
  Result := True;
end;

procedure EqualizeHistPlaneTo(const Src, Dst: TRasterPlane8);
var
  LUT: TCVTOOLHistogramLUT;
  X, Y: Integer;
  SrcRow, DstRow: PByte;
  SrcValid: Boolean;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  SrcValid := EqualizeHistLUT(Src, LUT);
  if Src <> Dst then
      Dst.SetSize(Src.Width, Src.Height, 0);
  if not SrcValid then
      Exit;

  for Y := 0 to Src.Height - 1 do
    begin
      SrcRow := Src.ScanLine[Y];
      DstRow := Dst.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
          DstRow[X] := LUT[SrcRow[X]];
    end;
end;

function EqualizeHistPlane(const Src: TRasterPlane8): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    EqualizeHistPlaneTo(Src, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function NormalizeHistLUT(const H: TCVTOOLHistogram;
  const MaxValue: Byte): TCVTOOLHistogramLUT;
var
  I: Integer;
  MaxCount: Int64;
begin
  FillChar(Result, SizeOf(Result), 0);
  MaxCount := 0;
  for I := 0 to 255 do
    if H[I] > MaxCount then
        MaxCount := H[I];
  if MaxCount <= 0 then
      Exit;
  for I := 0 to 255 do
      Result[I] := Byte(RoundHalfEvenLocal(H[I] * MaxValue / MaxCount));
end;

procedure CalcBackProjectPlaneTo(const Src, Dst: TRasterPlane8;
  const LUT: TCVTOOLHistogramLUT);
var
  X, Y: Integer;
  SrcRow, DstRow: PByte;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if Src <> Dst then
      Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    begin
      SrcRow := Src.ScanLine[Y];
      DstRow := Dst.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
          DstRow[X] := LUT[SrcRow[X]];
    end;
end;

function CalcBackProjectPlane(const Src: TRasterPlane8;
  const LUT: TCVTOOLHistogramLUT): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    CalcBackProjectPlaneTo(Src, Result, LUT);
  except
    DisposeObject(Result);
    raise;
  end;
end;

function CompareHist(const A, B: TCVTOOLHistogram;
  const Method: TCVTOOLHistogramCompare): Double;
var
  I: Integer;
  V, SumA, SumB, SumAB, S1, S2, S11, S22, S12, Denom: Double;
  Ai, Bi: Double;
begin
  case Method of
    hcmCorrelation:
      begin
        { OpenCV CV_COMP_CORREL uses uncentred sums with total = 256 bins.
          This is algebraically the same as the centred covariance, but keeps
          the upstream zero-variance result of exactly 1. }
        S1 := 0;
        S2 := 0;
        S11 := 0;
        S22 := 0;
        S12 := 0;
        for I := 0 to 255 do
          begin
            Ai := A[I];
            Bi := B[I];
            S1 := S1 + Ai;
            S2 := S2 + Bi;
            S11 := S11 + Ai * Ai;
            S22 := S22 + Bi * Bi;
            S12 := S12 + Ai * Bi;
          end;
        Denom := (S11 - S1 * S1 / 256.0) * (S22 - S2 * S2 / 256.0);
        if Abs(Denom) > 2.220446049250313E-16 then
            Result := (S12 - S1 * S2 / 256.0) / Sqrt(Denom)
        else
            Result := 1;
      end;
    hcmChiSquare:
      begin
        { CV_COMP_CHISQR divides by the first histogram bin, not by A+B;
          that sum is CV_COMP_CHISQR_ALT and is not exposed here. }
        Result := 0;
        for I := 0 to 255 do
          begin
            Ai := A[I];
            Bi := B[I];
            if Ai <> 0 then
                Result := Result + Sqr(Ai - Bi) / Ai;
          end;
      end;
    hcmIntersection:
      begin
        Result := 0;
        for I := 0 to 255 do
          begin
            if A[I] < B[I] then
                Result := Result + A[I]
            else
                Result := Result + B[I];
          end;
      end;
    hcmBhattacharyya:
      begin
        SumA := 0;
        SumB := 0;
        SumAB := 0;
        for I := 0 to 255 do
          begin
            Ai := A[I];
            Bi := B[I];
            SumA := SumA + Ai;
            SumB := SumB + Bi;
            SumAB := SumAB + Sqrt(Ai * Bi);
          end;
        Denom := Sqrt(SumA * SumB);
        if Denom = 0 then
            Result := 1
        else
          begin
            V := SumAB / Denom;
            if V > 1 then V := 1;
            if V < 0 then V := 0;
            Result := Sqrt(1 - V);
          end;
      end;
  else
    Result := 0;
  end;
end;

end.

