{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : box filter and median filter of a plane.             * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/box_filter.dispatch.cpp                 * }
{ *   boxFilter (line ~440), blur (line ~492);                                   * }
{ * modules/imgproc/src/box_filter.simd.hpp                                      * }
{ *   ColumnSum<int, uchar> (line ~276), createBoxFilter (line ~52);             * }
{ * modules/imgproc/src/median_blur.dispatch.cpp (medianBlur, line ~279);        * }
{ * modules/imgproc/src/median_blur.simd.hpp                                     * }
{ *   medianBlur_8u_O1 (line ~84), medianBlur_8u_Om (line ~348),                 * }
{ *   the copyMakeBorder call with BORDER_REPLICATE (line ~877).                 * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - boxFilter sums a KWidth x KHeight window around the pixel, with the        * }
{ *   anchor at (width/2, height/2) like upstream's Point(-1,-1) default, so an  * }
{ *   even size puts one more tap on the left and above the centre. Borders are  * }
{ *   folded per axis with the five modes of TCVTOOLBorderMode; bmConstant adds  * }
{ *   nothing for an outside tap, which is upstream's default border value       * }
{ *   Scalar(0).                                                                 * }
{ * - With Normalize the sum is divided by the full window area, never by the    * }
{ *   number of taps that happened to be inside the image. Upstream's scalar     * }
{ *   path is saturate_cast<uchar>(sum * (1.0 / (kw * kh))), i.e. round to the   * }
{ *   nearest integer, ties to even, then clamp to 0..255. This unit performs    * }
{ *   that division in integer arithmetic, so the tie rule cannot drift with the * }
{ *   FPU.                                                                       * }
{ * - With Normalize false the sum itself is saturated to 0..255, which is       * }
{ *   upstream's saturate_cast<uchar>(sum) on the same scalar path.              * }
{ * - medianBlur takes the element of rank ksize*ksize div 2 of the sorted       * }
{ *   window. For an odd window that element is unique, so any correct median    * }
{ *   algorithm returns the same byte as upstream's histogram and sorting        * }
{ *   network paths; this unit uses a sliding histogram for speed. The window    * }
{ *   is padded with bmReplicate on all four sides, because upstream calls       * }
{ *   medianBlur without a border parameter and pads with BORDER_REPLICATE.      * }
{ *   ksize <= 1 copies the source, ksize must be odd, both as upstream asserts. * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Sums are accumulated in Int64 and a window whose worst case response       * }
{ *   255 * kw * kh does not fit in 32 bits is refused with the bound in the     * }
{ *   message. Upstream accumulates in int32 and would wrap silently; the        * }
{ *   threshold is the same one used by the Sobel unit.                          * }
{ * - Upstream's SIMD box path multiplies the int32 sum by a float32 scale and   * }
{ *   rounds in float32, while its scalar tail multiplies by a double. The two   * }
{ *   paths can disagree for sums above 2^24. This unit implements the scalar    * }
{ *   formula, which is the one written down in the source, and therefore agrees * }
{ *   with the scalar tail on every target and with the SIMD path whenever the   * }
{ *   sum fits float32 exactly.                                                  * }
{ * - GaussianBlur is not in this unit on purpose. Upstream computes it in       * }
{ *   ufixedpoint16 with a per tap truncating chain (hlineSmooth3N121 shifts     * }
{ *   each tap by 1 and 2 bits, the generic path truncates every product), and   * }
{ *   reproducing that bit for bit needs its own study. It will be a separate    * }
{ *   unit rather than an approximation hidden inside this one.                  * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - No floating point operation anywhere: integer sums, integer division with  * }
{ *   an explicit ties-to-even step, integer histogram. FPC, Delphi 32 bit and   * }
{ *   Delphi 64 bit therefore produce identical planes; the three transcripts    * }
{ *   are compared character by character in blur_test.                          * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Blur;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Remap;

{ Box filter of Src into Dst, Dst resized to the source size. An empty source
  collapses Dst to 0x0. Normalize divides by the full window area, otherwise the
  sum is saturated. Border defaults to bmReflect101, upstream's BORDER_DEFAULT.
  Src and Dst may be the same plane. }
procedure BoxFilterPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode = bmReflect101);

function BoxFilterPlane(const Src: TRasterPlane8;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode = bmReflect101): TRasterPlane8;

{ Median of an odd window, padded with bmReplicate like upstream. KSize <= 1
  copies the source. Src and Dst may be the same plane. }
procedure MedianBlurPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const KSize: Integer);

function MedianBlurPlane(const Src: TRasterPlane8;
  const KSize: Integer): TRasterPlane8;

{ Raster wrappers: all four channels are filtered independently, which is what a
  per channel filter does upstream. Alpha is filtered as well, because a blur of
  opacity is meaningful and keeping it unblurred would mix two geometries. }
procedure BoxFilterRasterTo(const Src, Dst: TMRaster;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode = bmReflect101);

function BoxFilterRaster(const Src: TMRaster;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode = bmReflect101): TMRaster;

procedure MedianBlurRasterTo(const Src, Dst: TMRaster; const KSize: Integer);

function MedianBlurRaster(const Src: TMRaster; const KSize: Integer): TMRaster;

implementation

{ Integer division of a non negative value by a positive one, rounding to the
  nearest integer with ties to even. This is the exact integer form of
  cvRound(value / divisor) for value >= 0, divisor > 0. }
function DivRoundHalfEven(const Value, Divisor: Int64): Int64;
var
  Q, R: Int64;
begin
  Q := Value div Divisor;
  R := Value mod Divisor;
  if R * 2 > Divisor then
      Inc(Q)
  else if (R * 2 = Divisor) and Odd(Q) then
      Inc(Q);
  Result := Q;
end;

procedure CheckBoxBound(const KWidth, KHeight: Integer);
var
  Bound: Int64;
begin
  if (KWidth <= 0) or (KHeight <= 0) then
      raise EArgumentException.CreateFmt(
      'BoxFilter: kernel size must be positive (%dx%d)', [KWidth, KHeight]);
  Bound := Int64(255) * Int64(KWidth) * Int64(KHeight);
  if Bound > High(Integer) then
      raise EArgumentException.CreateFmt(
      'BoxFilter: the worst case sum 255 * %d * %d is %d and does not fit in ' +
      'a 32 bit accumulator; use a smaller kernel', [KWidth, KHeight, Bound]);
end;

procedure BoxFilterPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode);
var
  W, H, AX, AY, X, Y, I, J, Idx: Integer;
  RowSums: array of Int64;
  Result_: array of Byte;
  Sum, Area: Int64;
  MaxV: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  CheckBoxBound(KWidth, KHeight);

  W := Src.Width;
  H := Src.Height;
  AX := KWidth div 2;
  AY := KHeight div 2;

  SetLength(RowSums, W * H);
  SetLength(Result_, W * H);

  { Pass one: horizontal sums, Int64, border folded per tap. }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        for I := 0 to KWidth - 1 do
          begin
            Idx := CVTOOLBorderIndex(Int64(X) + I - AX, W, Border);
            if Idx >= 0 then
                Sum := Sum + Src.ScanLine[Y][Idx];
          end;
        RowSums[Y * W + X] := Sum;
      end;

  { Pass two: vertical sums, then the rounding or the saturation. }
  Area := Int64(KWidth) * Int64(KHeight);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        for J := 0 to KHeight - 1 do
          begin
            Idx := CVTOOLBorderIndex(Int64(Y) + J - AY, H, Border);
            if Idx >= 0 then
                Sum := Sum + RowSums[Idx * W + X];
          end;
        if Normalize then
            MaxV := Integer(DivRoundHalfEven(Sum, Area))
        else
            MaxV := Integer(Sum);
        if MaxV > 255 then
            MaxV := 255
        else if MaxV < 0 then
            MaxV := 0;
        Result_[Y * W + X] := Byte(MaxV);
      end;

  { The whole result exists before Dst is touched, so Src = Dst is safe. }
  Dst.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Dst.ScanLine[Y][X] := Result_[Y * W + X];
end;

function BoxFilterPlane(const Src: TRasterPlane8;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    BoxFilterPlaneTo(Src, Result, KWidth, KHeight, Normalize, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure MedianBlurPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const KSize: Integer);
var
  W, H, AX, X, Y, I, J, Idx, ColIdx, Rank, Cum, MedianV, Value_, LeftCol: Integer;
  Rows: array of Integer;
  Hist: array [0 .. 255] of Integer;
  Result_: array of Byte;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  if KSize mod 2 = 0 then
      raise EArgumentException.CreateFmt(
      'MedianBlur: kernel size must be odd (given %d)', [KSize]);
  if KSize < 0 then
      raise EArgumentException.CreateFmt(
      'MedianBlur: kernel size must not be negative (given %d)', [KSize]);

  W := Src.Width;
  H := Src.Height;
  if KSize <= 1 then
    begin
      { Upstream copies the source for ksize <= 1. }
      Dst.SetSize(W, H, 0);
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
            Dst.ScanLine[Y][X] := Src.Pixel[X, Y];
      Exit;
    end;

  AX := KSize div 2;
  Rank := (KSize * KSize) div 2;
  SetLength(Result_, W * H);
  SetLength(Rows, KSize);

  for Y := 0 to H - 1 do
    begin
      for J := 0 to KSize - 1 do
          Rows[J] := CVTOOLBorderIndex(Int64(Y) + J - AX, H, bmReplicate);

      FillChar(Hist, SizeOf(Hist), 0);
      { Full window at x = 0. }
      for J := 0 to KSize - 1 do
        for I := 0 to KSize - 1 do
          begin
            Idx := CVTOOLBorderIndex(Int64(I) - AX, W, bmReplicate);
            Inc(Hist[Src.ScanLine[Rows[J]][Idx]]);
          end;

      for X := 0 to W - 1 do
        begin
          Cum := 0;
          MedianV := 255;
          for Value_ := 0 to 255 do
            begin
              Cum := Cum + Hist[Value_];
              if Cum > Rank then
                begin
                  MedianV := Value_;
                  Break;
                end;
            end;
          Result_[Y * W + X] := Byte(MedianV);

          if X + 1 < W then
            begin
              { Move the window one pixel right: drop the leaving column,
                insert the arriving one. Both go through the same folding as the
                initial fill, so replicated and reflected columns stay
                consistent. }
              LeftCol := CVTOOLBorderIndex(Int64(X) - AX, W, bmReplicate);
              for J := 0 to KSize - 1 do
                  Dec(Hist[Src.ScanLine[Rows[J]][LeftCol]]);
              ColIdx := CVTOOLBorderIndex(Int64(X) + 1 - AX + KSize - 1, W,
                bmReplicate);
              for J := 0 to KSize - 1 do
                  Inc(Hist[Src.ScanLine[Rows[J]][ColIdx]]);
            end;
        end;
    end;

  Dst.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Dst.ScanLine[Y][X] := Result_[Y * W + X];
end;

function MedianBlurPlane(const Src: TRasterPlane8;
  const KSize: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    MedianBlurPlaneTo(Src, Result, KSize);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure BoxFilterRasterTo(const Src, Dst: TMRaster;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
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
    { Every channel is read into a plane before Dst is resized, so Src = Dst
      cannot lose its content. }
    SrcPlane.BuildFromChannel(Src, mpR);
    BoxFilterPlaneTo(SrcPlane, PlaneR, KWidth, KHeight, Normalize, Border);
    SrcPlane.BuildFromChannel(Src, mpG);
    BoxFilterPlaneTo(SrcPlane, PlaneG, KWidth, KHeight, Normalize, Border);
    SrcPlane.BuildFromChannel(Src, mpB);
    BoxFilterPlaneTo(SrcPlane, PlaneB, KWidth, KHeight, Normalize, Border);
    SrcPlane.BuildFromChannel(Src, mpA);
    BoxFilterPlaneTo(SrcPlane, PlaneA, KWidth, KHeight, Normalize, Border);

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

function BoxFilterRaster(const Src: TMRaster;
  const KWidth, KHeight: Integer; const Normalize: Boolean;
  const Border: TCVTOOLBorderMode): TMRaster;
begin
  Result := TMRaster.Create;
  try
    BoxFilterRasterTo(Src, Result, KWidth, KHeight, Normalize, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure MedianBlurRasterTo(const Src, Dst: TMRaster; const KSize: Integer);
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
    MedianBlurPlaneTo(SrcPlane, PlaneR, KSize);
    SrcPlane.BuildFromChannel(Src, mpG);
    MedianBlurPlaneTo(SrcPlane, PlaneG, KSize);
    SrcPlane.BuildFromChannel(Src, mpB);
    MedianBlurPlaneTo(SrcPlane, PlaneB, KSize);
    SrcPlane.BuildFromChannel(Src, mpA);
    MedianBlurPlaneTo(SrcPlane, PlaneA, KSize);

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

function MedianBlurRaster(const Src: TMRaster; const KSize: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    MedianBlurRasterTo(Src, Result, KSize);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
