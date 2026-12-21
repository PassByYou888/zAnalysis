{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : remap, sampling a plane through a floating map.      * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/imgwarp.cpp                             * }
{ * remapNearest (line ~330), remapBilinear (line ~676),                         * }
{ * RemapInvoker (line ~1130), initInterTab2D (line ~213),                       * }
{ * initInterTab1D (line ~190), FixedPtCast (line ~311),                         * }
{ * borderInterpolate in modules/core/src/copy.cpp (line ~748).                  * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - The map holds one source location per destination pixel, in pixel          * }
{ * centre coordinates: 0.0 is the centre of the first column, so the            * }
{ * identity map for a W x H destination is X = dx, Y = dy. This is the          * }
{ * cv::remap convention, not a corner based one.                                * }
{ * - rmNearest takes ix = round(x) and iy = round(y), because the float         * }
{ * map path of upstream converts the coordinate with                            * }
{ * saturate_cast<short>, which rounds. Ties go to even, which is what           * }
{ * cvRound does on SSE2. The 1/32 grid that the precomputed CV_16SC2            * }
{ * maps use for nearest neighbour is NOT applied here: upstream only            * }
{ * applies it to maps that were already quantised.                              * }
{ * - rmLinear quantises to 1/32 of a pixel: sx32 = round(x*32),                 * }
{ * ix = floor(sx32/32), fx = sx32 - 32*ix. The four taps are                    * }
{ * (ix,iy), (ix+1,iy), (ix,iy+1), (ix+1,iy+1) and they are combined with        * }
{ * the exact integer weights (32-fx)*(32-fy)*32, fx*(32-fy)*32,                 * }
{ * (32-fx)*fy*32 and fx*fy*32, which sum to 32768 for every fraction.           * }
{ * The result is (sum + 16384) >> 15, saturated to 0..255, which is             * }
{ * upstream's FixedPtCast<int, uchar, 15>.                                      * }
{ * - Those weights are not an approximation of upstream's coefficient           * }
{ * table, they are the same numbers. initInterTab2D multiplies the float        * }
{ * product (32-fx)*(32-fy)/1024 by 32768; every such product is an              * }
{ * integer that fits in 24 bits, so the float value is exact and                * }
{ * saturate_cast<short> stores exactly that integer. The sum is exactly         * }
{ * 32768, so the "diff" correction loop never fires. Deriving them in           * }
{ * integer arithmetic simply avoids building the table.                         * }
{ * - Borders are resolved per tap, for all five modes, after upstream:          * }
{ * BORDER_CONSTANT returns a sentinel and the tap contributes the border        * }
{ * colour; BORDER_REPLICATE clamps; REFLECT, REFLECT_101 and WRAP fold.         * }
{ * Upstream also has a shortcut that returns the border colour when the         * }
{ * whole footprint is outside the source; that shortcut is provably             * }
{ * equal to the per tap rule, because then all four taps get the border         * }
{ * colour and the weights sum to 32768, so the shortcut is not                  * }
{ * reproduced as a separate branch.                                             * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Coordinates are not saturated to 16 bits. Upstream stores them in a        * }
{ * CV_16SC2 buffer, so a coordinate beyond +-32767 is clamped before the        * }
{ * border is applied; with WRAP or REFLECT that produces a wrong but            * }
{ * bounded pixel. Here the coordinate stays a 64 bit integer and the            * }
{ * border folding is done on the true value, which is the mathematical          * }
{ * answer. For |coordinate| <= 32767, the two agree everywhere.                 * }
{ * - Only nearest neighbour and bilinear are implemented, and only the          * }
{ * float map form (two CV_32FC1 style maps). The packed CV_16SC2 form,          * }
{ * INTER_CUBIC, INTER_LANCZOS4, BORDER_TRANSPARENT and the                      * }
{ * WARP_RELATIVE_MAP flag are not reproduced. BORDER_ISOLATED is not            * }
{ * needed because a plane here has no parent image.                             * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - The whole pixel pipeline is integer arithmetic. The only floating          * }
{ * point step is reading a Single map value and multiplying it by 32,           * }
{ * i.e. by a power of two, which is exact in binary floating point on           * }
{ * every target: no x87/SSE2 rounding difference can appear downstream,         * }
{ * so FPC, Delphi 32 bit and Delphi 64 bit produce bit identical                * }
{ * planes. The rounding itself is implemented explicitly (half to even),        * }
{ * never through Round, whose tie rule differs between compilers.               * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Remap;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  { Border extrapolation for sampling outside the source plane. The names map
    to BORDER_CONSTANT, BORDER_REPLICATE, BORDER_REFLECT, BORDER_REFLECT_101
    and BORDER_WRAP of upstream; BORDER_TRANSPARENT is not modelled. }
  TCVTOOLBorderMode = (bmConstant, bmReplicate, bmReflect, bmReflect101, bmWrap);

  TCVTOOLRemapMethod = (rmNearest, rmLinear);

{ Maps an out of range index P onto [0, Len-1] for the given border mode.
  Returns -1 for bmConstant when P is outside, which the callers translate into
  the border colour. Len <= 0 yields 0. P is 64 bit so extreme map values cannot
  overflow the folding arithmetic. }
function CVTOOLBorderIndex(const P: Int64; const Len: Integer;
  const Border: TCVTOOLBorderMode): Integer;

{ Round to nearest, ties to even, in 64 bit. Implemented here so the tie rule
  does not depend on the compiler's Round, whose behaviour differs between FPC
  and Delphi. }
function CVTOOLRoundHalfEven(const V: Double): Int64;

{ One bilinear tap, resolved through the border mode. Returns BorderValue when
  the tap falls outside a plane sampled with bmConstant. Exported because the
  affine warp samples the same footprints and must not reimplement the border
  folding that remap already defines. }
function CVTOOLBorderTap(const Src: TRasterPlane8; const X, Y: Int64;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte): Integer;

{ Resamples Src through the two maps. Both maps must have the same size, and
  that size becomes the destination size. Dst is resized accordingly; an empty
  source or empty maps collapse Dst to 0x0. Mismatched map sizes raise
  EArgumentException, because that is a programming error, not data. }
procedure RemapPlaneTo(const Src, Dst: TRasterPlane8;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte);

function RemapPlane(const Src: TRasterPlane8;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte): TRasterPlane8;

{ Raster wrappers: every channel is sampled independently, so a colour image
  keeps its alignment and alpha is remapped like any other channel. }
procedure RemapRasterTo(const Src, Dst: TMRaster;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderColor: TRColor);

function RemapRaster(const Src: TMRaster;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderColor: TRColor): TMRaster;

implementation

const
  { 1/32 of a pixel, INTER_BITS and the coefficient scale of upstream. }
  TabBits = 5;
  TabSize = 1 shl TabBits;
  CoefBits = 15;
  CoefDelta = 1 shl (CoefBits - 1);

function CVTOOLBorderIndex(const P: Int64; const Len: Integer;
  const Border: TCVTOOLBorderMode): Integer;
var
  R, M: Int64;
begin
  if Len <= 0 then
    Exit(0);

  if (P >= 0) and (P < Len) then
    Exit(Integer(P));

  case Border of
    bmConstant:
      Exit(-1);
    bmReplicate:
      begin
        if P < 0 then
          Exit(0);
        Exit(Len - 1);
      end;
    bmWrap:
      begin
        R := P mod Len;
        if R < 0 then
          Inc(R, Len);
        Result := Integer(R);
      end;
  else
    begin
      { REFLECT and REFLECT_101 differ by one sample: the period of a
        reflected sequence is 2*Len for REFLECT and 2*Len-2 for REFLECT_101,
        because REFLECT_101 does not repeat the edge sample. }
      if Len = 1 then
        Exit(0);
      if Border = bmReflect then
        M := 2 * Int64(Len)
      else
        M := 2 * Int64(Len) - 2;
      R := P mod M;
      if R < 0 then
        Inc(R, M);
      if R >= Len then
        begin
          if Border = bmReflect then
            R := M - 1 - R
          else
            R := M - R;
        end;
      Result := Integer(R);
    end;
  end;
end;

function CVTOOLRoundHalfEven(const V: Double): Int64;
var
  F: Double;
  I: Int64;
begin
  { Trunc rounds toward zero, so the fraction is moved into [0,1) first. The
    fraction itself is exact: it is the difference of two doubles. }
  I := Trunc(V);
  F := V - I;
  if F < 0 then
    begin
      Dec(I);
      F := F + 1;
    end;
  if F > 0.5 then
    Inc(I)
  else if F = 0.5 then
    if Odd(I) then
      Inc(I);
  Result := I;
end;

{ Quantisation of a map coordinate to the 1/32 grid. Multiplying a float32 by
  a power of two is exact, so this is deterministic on every target. The value
  is widened through an assignment: FPC rejects a hard typecast between float
  types (see NOTES item 9), and an assignment is the portable form. }
function QuantizeTab(const V: Single): Int64; inline;
var
  D: Double;
begin
  D := V;
  Result := CVTOOLRoundHalfEven(D * TabSize);
end;

{ floor(P / 32) without relying on the compiler's shift semantics for signed
  values, which differ between FPC and Delphi. }
function FloorDivTab(const P: Int64): Int64;
begin
  Result := P div TabSize;
  if (P < 0) and (P mod TabSize <> 0) then
    Dec(Result);
end;

{ One tap of the bilinear footprint, resolved through the border mode. }
function CVTOOLBorderTap(const Src: TRasterPlane8; const X, Y: Int64;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte): Integer;
var
  Ix, Iy: Integer;
begin
  Ix := CVTOOLBorderIndex(X, Src.Width, Border);
  Iy := CVTOOLBorderIndex(Y, Src.Height, Border);
  if (Ix < 0) or (Iy < 0) then
    Result := BorderValue
  else
    Result := Src.ScanLine[Iy][Ix];
end;

procedure RemapPlaneTo(const Src, Dst: TRasterPlane8;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte);
var
  W, H, DW, DH, X, Y: Integer;
  DstRow: PByte;
  CoordX, CoordY, FX, FY: Int64;
  Ix, Iy: Int64;
  CoordF: Double;
  W00, W10, W01, W11: Integer;
  V00, V10, V01, V11: Integer;
  Sum, OutV, Q: Int64;
begin
  if Dst = nil then
    Exit;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (MapX = nil) or (MapY = nil) or MapX.IsEmpty or MapY.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if (MapX.Width <> MapY.Width) or (MapX.Height <> MapY.Height) then
      raise EArgumentException.CreateFmt(
      'RemapPlaneTo: map sizes differ (%dx%d vs %dx%d)',
      [MapX.Width, MapX.Height, MapY.Width, MapY.Height]);

  W := Src.Width;
  H := Src.Height;
  DW := MapX.Width;
  DH := MapX.Height;
  Dst.SetSize(DW, DH, 0);

  for Y := 0 to DH - 1 do
    begin
      DstRow := Dst.ScanLine[Y];
      for X := 0 to DW - 1 do
        begin
          if Method = rmNearest then
            begin
              { The float map path of upstream converts the coordinate with
                saturate_cast<short>, i.e. it rounds it. Widening through an
                assignment keeps both compilers happy. Map values are read
                through the default property: Delphi rejects indexing a
                PSingle, see NOTES item 11. }
              CoordF := MapX.Value[X, Y];
              Ix := CVTOOLRoundHalfEven(CoordF);
              CoordF := MapY.Value[X, Y];
              Iy := CVTOOLRoundHalfEven(CoordF);
              if (Ix >= 0) and (Ix < W) and (Iy >= 0) and (Iy < H) then
                DstRow[X] := Src.ScanLine[Integer(Iy)][Integer(Ix)]
              else if Border = bmConstant then
                DstRow[X] := BorderValue
              else
                DstRow[X] := Byte(CVTOOLBorderTap(Src, Ix, Iy, Border, BorderValue));
            end
          else
            begin
              CoordX := QuantizeTab(MapX.Value[X, Y]);
              CoordY := QuantizeTab(MapY.Value[X, Y]);
              Ix := FloorDivTab(CoordX);
              Iy := FloorDivTab(CoordY);
              FX := CoordX - Ix * TabSize;
              FY := CoordY - Iy * TabSize;

              { Weights are exact integers that sum to 32768, so no lookup
                table is needed and a fraction of zero still concentrates all
                the weight on the first tap. }
              W00 := Integer((TabSize - FX) * (TabSize - FY)) * TabSize;
              W10 := Integer(FX * (TabSize - FY)) * TabSize;
              W01 := Integer((TabSize - FX) * FY) * TabSize;
              W11 := Integer(FX * FY) * TabSize;

              if (Ix >= 0) and (Ix + 1 < W) and (Iy >= 0) and (Iy + 1 < H) then
                begin
                  { Interior: one row pair, no border work. }
                  V00 := Src.ScanLine[Integer(Iy)][Integer(Ix)];
                  V10 := Src.ScanLine[Integer(Iy)][Integer(Ix) + 1];
                  V01 := Src.ScanLine[Integer(Iy) + 1][Integer(Ix)];
                  V11 := Src.ScanLine[Integer(Iy) + 1][Integer(Ix) + 1];
                end
              else
                begin
                  V00 := CVTOOLBorderTap(Src, Ix, Iy, Border, BorderValue);
                  V10 := CVTOOLBorderTap(Src, Ix + 1, Iy, Border, BorderValue);
                  V01 := CVTOOLBorderTap(Src, Ix, Iy + 1, Border, BorderValue);
                  V11 := CVTOOLBorderTap(Src, Ix + 1, Iy + 1, Border, BorderValue);
                end;

              Sum := Int64(V00) * W00 + Int64(V10) * W10 + Int64(V01) * W01 +
                Int64(V11) * W11;
              Q := (Sum + CoefDelta) div (Int64(1) shl CoefBits);
              OutV := Q;
              if OutV < 0 then
                OutV := 0
              else if OutV > 255 then
                OutV := 255;
              DstRow[X] := Byte(OutV);
            end;
        end;
    end;
end;

function RemapPlane(const Src: TRasterPlane8;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderValue: Byte): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    RemapPlaneTo(Src, Result, MapX, MapY, Method, Border, BorderValue);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure RemapRasterTo(const Src, Dst: TMRaster;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderColor: TRColor);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  X, Y: Integer;
  C: TRColorEntry;
begin
  if Dst = nil then
    Exit;

  C := TRColorEntry(BorderColor);

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (MapX = nil) or (MapY = nil) or MapX.IsEmpty or MapY.IsEmpty then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  if (MapX.Width <> MapY.Width) or (MapX.Height <> MapY.Height) then
      raise EArgumentException.CreateFmt(
      'RemapRasterTo: map sizes differ (%dx%d vs %dx%d)',
      [MapX.Width, MapX.Height, MapY.Width, MapY.Height]);

  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  PlaneA := TRasterPlane8.Create;
  try
    SrcPlane.BuildFromChannel(Src, mpR);
    RemapPlaneTo(SrcPlane, PlaneR, MapX, MapY, Method, Border, C.R);
    SrcPlane.BuildFromChannel(Src, mpG);
    RemapPlaneTo(SrcPlane, PlaneG, MapX, MapY, Method, Border, C.G);
    SrcPlane.BuildFromChannel(Src, mpB);
    RemapPlaneTo(SrcPlane, PlaneB, MapX, MapY, Method, Border, C.B);
    SrcPlane.BuildFromChannel(Src, mpA);
    RemapPlaneTo(SrcPlane, PlaneA, MapX, MapY, Method, Border, C.A);

    Dst.SetSize(MapX.Width, MapX.Height, RColor(0, 0, 0, 0));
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

function RemapRaster(const Src: TMRaster;
  const MapX, MapY: TCVTOOLFloatMap; const Method: TCVTOOLRemapMethod;
  const Border: TCVTOOLBorderMode; const BorderColor: TRColor): TMRaster;
begin
  Result := TMRaster.Create;
  try
    RemapRasterTo(Src, Result, MapX, MapY, Method, Border, BorderColor);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
