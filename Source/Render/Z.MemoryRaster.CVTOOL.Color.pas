{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : HSV colour conversion and range masking.             * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/color_hsv.simd.hpp                      * }
{ *   RGB2HSV_b (line ~47, tables ~61, scalar body ~234),                        * }
{ *   HSV2RGB_native (line ~432), HSV2RGB_b (line ~518),                         * }
{ *   RGB2HSV_f (line ~269) for the hrange semantics;                            * }
{ * modules/imgproc/src/color.simd_helpers.hpp for the loop shape;               * }
{ * modules/imgproc/src/color.dispatch.cpp, cvtColor entry for inRange masks.    * }
{ *                                                                              * }
{ * What upstream does for 8 bit RGB to HSV, verified in the source              * }
{ * - Two 12 bit tables are built once: sdiv[v] = round(255 * 4096 / v) and      * }
{ *   hdiv[diff] = round(hrange * 4096 / (6 * diff)), entry 0 being 0.           * }
{ * - v = max(r,g,b), diff = v - min(r,g,b), s = (diff * sdiv[v] + 2048) >> 12,  * }
{ *   i.e. nearest integer of diff * 255 / v because the shift is half up.       * }
{ * - The hue numerator is g - b when v == r, b - r + 2*diff when v == g and     * }
{ *   r - g + 4*diff otherwise, with the r test taking precedence when two       * }
{ *   channels tie for the maximum. h = (numerator * hdiv[diff] + 2048) >> 12,   * }
{ *   then h += hrange when negative. The shift is applied to a signed value,    * }
{ *   so it floors rather than truncates; this unit reproduces that exactly with * }
{ *   an explicit floor division.                                                * }
{ * - hrange is 180 for the classic 8 bit convention or 256, nothing else.       * }
{ *                                                                              * }
{ * What upstream does for 8 bit HSV to RGB                                      * }
{ * - It converts to float, divides by 255, runs HSV2RGB_native (tab[0] = v,     * }
{ *   tab[1] = v*(1-s), tab[2] = v*(1-s*h), tab[3] = v*(1-s*(1-h)), sector table * }
{ *   (1,3,0) (1,0,2) (3,0,1) (0,2,1) (0,1,3) (2,1,0) for b,g,r, multiplies      * }
{ *   back by 255 and TRUNCATES. This unit performs the same rational expression * }
{ *   in exact integers and truncates, so it is independent of the FPU. The      * }
{ *   deviation is bounded: it can differ by one level from upstream exactly     * }
{ *   where the float32 intermediate crosses an integer boundary.                * }
{ *                                                                              * }
{ * Not reproduced                                                               * }
{ * - RGB to HLS and HLS to RGB remain open. Upstream runs those through a       * }
{ *   separate float path with its own tables, and that study is a unit of its   * }
{ *   own rather than a half finished addition here.                             * }
{ * - cvtColor's channel reordering, 16 bit and float variants, and the YUV      * }
{ *   family are out of scope.                                                   * }
{ *                                                                              * }
{ * inRange: the mask is 255 where every compared channel of the pixel lies      * }
{ * inside the inclusive low..high interval, 0 otherwise, which is the           * }
{ * documented meaning of cv::inRange. Alpha is not compared by default because  * }
{ * a mask that changes with transparency surprises callers; CompareAlpha=True   * }
{ * reproduces upstream's behaviour for four channel input.                      * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Color;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Remap;

const
  CVTOOLHSVShift = 12;

{ BGR raster to HSV raster: the result carries H in R, S in G and V in B, and
  copies alpha. HRange is 180 (the OpenCV 8 bit default) or 256; H stays below
  HRange and S, V are 0..255. Src and Dst may be the same raster. }
procedure RasterToHSVTo(const Src, Dst: TMRaster;
  const HRange: Integer = 180);

function RasterToHSV(const Src: TMRaster;
  const HRange: Integer = 180): TMRaster;

{ Inverse of RasterToHSV. H is read from R, S from G, V from B. Alpha is copied.
  Src and Dst may be the same raster. }
procedure HSVToRasterTo(const Src, Dst: TMRaster;
  const HRange: Integer = 180);

function HSVToRaster(const Src: TMRaster;
  const HRange: Integer = 180): TMRaster;

{ Single plane range mask: 255 where LoV <= pixel <= HiV, both bounds inclusive. }
procedure InRangePlaneTo(const Src: TRasterPlane8; const LoV, HiV: Byte;
  const Mask: TRasterPlane8);

function InRangePlane(const Src: TRasterPlane8; const LoV, HiV: Byte): TRasterPlane8;

{ Three channel range mask. CompareAlpha additionally requires alpha to lie
  between the alpha fields of Lo and Hi. }
procedure InRangeRasterTo(const Src: TMRaster; const Lo, Hi: TRColor;
  const Mask: TRasterPlane8; const CompareAlpha: Boolean = False);

function InRangeRaster(const Src: TMRaster; const Lo, Hi: TRColor;
  const CompareAlpha: Boolean = False): TRasterPlane8;

implementation

type
  TDivTable255 = array [0 .. 255] of Integer;
  TDivTableHue = array [0 .. 255] of Integer;

var
  GSdiv: TDivTable255;
  GHdiv180: TDivTableHue;
  GHdiv256: TDivTableHue;
  GTablesReady: Boolean = False;

{ Nearest integer of a non negative value with ties to even. }
function RoundHalfEvenI(const Value, Divisor: Int64): Int64;
var
  Q, R: Int64;
begin
  Q := Value div Divisor;
  R := Value - Q * Divisor;
  if R * 2 > Divisor then
      Inc(Q)
  else if (R * 2 = Divisor) and Odd(Q) then
      Inc(Q);
  Result := Q;
end;

{ Floor of a signed division by 4096, which is what a right shift of a signed
  int does in the C++ the upstream source is compiled as. }
function FloorShift12(const Value: Int64): Int64;
var
  Q: Int64;
begin
  Q := Value div 4096;
  if (Value < 0) and (Value mod 4096 <> 0) then
      Dec(Q);
  Result := Q;
end;

procedure BuildTables;
var
  I: Integer;
begin
  if GTablesReady then
      Exit;
  GSdiv[0] := 0;
  GHdiv180[0] := 0;
  GHdiv256[0] := 0;
  for I := 1 to 255 do
    begin
      GSdiv[I] := Integer(RoundHalfEvenI(Int64(255) * 4096, I));
      GHdiv180[I] := Integer(RoundHalfEvenI(Int64(180) * 4096, Int64(6) * I));
      GHdiv256[I] := Integer(RoundHalfEvenI(Int64(256) * 4096, Int64(6) * I));
    end;
  GTablesReady := True;
end;

{ The hue numerator of the upstream scalar path. r is checked first, so a tie
  between r and g for the maximum resolves to the r branch as upstream does. }
function HueNumerator(const R, G, B, V, Diff: Integer): Integer;
begin
  if V = R then
      Result := G - B
  else if V = G then
      Result := B - R + 2 * Diff
  else
      Result := R - G + 4 * Diff;
end;

procedure HsvPixel(const R, G, B, HRange: Integer;
  const Hdiv: TDivTableHue; out OH, OS, OV: Integer);
var
  V, VMin, Diff, S, HNum: Integer;
  H: Int64;
begin
  V := R;
  if G > V then
      V := G;
  if B > V then
      V := B;
  VMin := R;
  if G < VMin then
      VMin := G;
  if B < VMin then
      VMin := B;
  Diff := V - VMin;

  if V = 0 then
      S := 0
  else
      S := Integer((Int64(Diff) * GSdiv[V] + 2048) div 4096);

  HNum := HueNumerator(R, G, B, V, Diff);
  H := FloorShift12(Int64(HNum) * Hdiv[Diff] + 2048);
  if H < 0 then
      Inc(H, HRange);
  if H > 255 then
      H := 255
  else if H < 0 then
      H := 0;

  OH := Integer(H);
  OS := S;
  OV := V;
end;

procedure RasterToHSVTo(const Src, Dst: TMRaster; const HRange: Integer);
var
  W, H, X, Y, R, G, B, OH, OS, OV, A: Integer;
  Hdiv: TDivTableHue;
  SrcPixels: array of TRColor;
begin
  if Dst = nil then
      Exit;
  if HRange <> 180 then
    if HRange <> 256 then
        raise EArgumentException.CreateFmt(
        'cvtColor: hrange must be 180 or 256 (given %d)', [HRange]);

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  BuildTables;
  if HRange = 180 then
      Hdiv := GHdiv180
  else
      Hdiv := GHdiv256;

  W := Src.Width;
  H := Src.Height;
  { Everything is read before Dst is resized, so Src = Dst is safe. }
  SetLength(SrcPixels, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        SrcPixels[Y * W + X] := Src.Pixel[X, Y];

  Dst.SetSize(W, H, RColor(0, 0, 0, 0));
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        R := TRColorEntry(SrcPixels[Y * W + X]).R;
        G := TRColorEntry(SrcPixels[Y * W + X]).G;
        B := TRColorEntry(SrcPixels[Y * W + X]).B;
        A := TRColorEntry(SrcPixels[Y * W + X]).A;
        HsvPixel(R, G, B, HRange, Hdiv, OH, OS, OV);
        Dst.Pixel[X, Y] := RColor(OH, OS, OV, A);
      end;
end;

function RasterToHSV(const Src: TMRaster; const HRange: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    RasterToHSVTo(Src, Result, HRange);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure HSVToRasterTo(const Src, Dst: TMRaster; const HRange: Integer);
var
  W, H, X, Y, HH, S, V, A, Sector, Frac, Den, R, G, B, T0, T1, T2, T3: Integer;
  V6H: Integer;
  Pixels: array of TRColor;

  function TruncDiv(const Num, Den_: Int64): Integer;
  begin
    Result := Integer(Num div Den_);
    if Result > 255 then
        Result := 255
    else if Result < 0 then
        Result := 0;
  end;

begin
  if Dst = nil then
      Exit;
  if HRange <> 180 then
    if HRange <> 256 then
        raise EArgumentException.CreateFmt(
        'cvtColor: hrange must be 180 or 256 (given %d)', [HRange]);

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  W := Src.Width;
  H := Src.Height;
  SetLength(Pixels, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Pixels[Y * W + X] := Src.Pixel[X, Y];

  Dst.SetSize(W, H, RColor(0, 0, 0, 0));
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        HH := TRColorEntry(Pixels[Y * W + X]).R;
        S := TRColorEntry(Pixels[Y * W + X]).G;
        V := TRColorEntry(Pixels[Y * W + X]).B;
        A := TRColorEntry(Pixels[Y * W + X]).A;

        if S = 0 then
          begin
            R := V;
            G := V;
            B := V;
          end
        else
          begin
            { h * 6 / hrange, written as an integer fraction: sector is the
              integer part, Frac / Den the remaining fraction of the sector. }
            Den := HRange;
            V6H := 6 * HH;
            Sector := V6H div Den;
            if Sector < 0 then
                Sector := 0
            else if Sector > 5 then
                Sector := 5;
            Frac := V6H - Sector * Den;

            T0 := V;
            T1 := TruncDiv(Int64(V) * (255 - S), 255);
            T2 := TruncDiv(Int64(V) * (Int64(255) * Den - Int64(S) * Frac),
              Int64(255) * Den);
            T3 := TruncDiv(Int64(V) * (Int64(255) * Den - Int64(S) * (Den - Frac)),
              Int64(255) * Den);

            case Sector of
              0:
                begin
                  B := T1;
                  G := T3;
                  R := T0;
                end;
              1:
                begin
                  B := T1;
                  G := T0;
                  R := T2;
                end;
              2:
                begin
                  B := T3;
                  G := T0;
                  R := T1;
                end;
              3:
                begin
                  B := T0;
                  G := T2;
                  R := T1;
                end;
              4:
                begin
                  B := T0;
                  G := T1;
                  R := T3;
                end;
            else
              begin
                B := T2;
                G := T1;
                R := T0;
              end;
            end;
          end;

        Dst.Pixel[X, Y] := RColor(R, G, B, A);
      end;
end;

function HSVToRaster(const Src: TMRaster; const HRange: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    HSVToRasterTo(Src, Result, HRange);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure InRangePlaneTo(const Src: TRasterPlane8; const LoV, HiV: Byte;
  const Mask: TRasterPlane8);
var
  W, H, X, Y: Integer;
  V: Integer;
  Bits: array of Byte;
begin
  if Mask = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Mask.SetSize(0, 0, 0);
      Exit;
    end;
  W := Src.Width;
  H := Src.Height;
  SetLength(Bits, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := Src.Pixel[X, Y];
        if (V >= LoV) and (V <= HiV) then
            Bits[Y * W + X] := 255
        else
            Bits[Y * W + X] := 0;
      end;
  Mask.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Mask.ScanLine[Y][X] := Bits[Y * W + X];
end;

function InRangePlane(const Src: TRasterPlane8; const LoV, HiV: Byte): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    InRangePlaneTo(Src, LoV, HiV, Result);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure InRangeRasterTo(const Src: TMRaster; const Lo, Hi: TRColor;
  const Mask: TRasterPlane8; const CompareAlpha: Boolean);
var
  W, H, X, Y, R, G, B, A: Integer;
  LoE, HiE: TRColorEntry;
  Bits: array of Byte;
  Ok: Boolean;
begin
  if Mask = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Mask.SetSize(0, 0, 0);
      Exit;
    end;
  LoE := TRColorEntry(Lo);
  HiE := TRColorEntry(Hi);
  W := Src.Width;
  H := Src.Height;
  SetLength(Bits, W * H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        R := TRColorEntry(Src.Pixel[X, Y]).R;
        G := TRColorEntry(Src.Pixel[X, Y]).G;
        B := TRColorEntry(Src.Pixel[X, Y]).B;
        A := TRColorEntry(Src.Pixel[X, Y]).A;
        Ok := (R >= LoE.R) and (R <= HiE.R) and (G >= LoE.G) and
          (G <= HiE.G) and (B >= LoE.B) and (B <= HiE.B);
        if CompareAlpha then
            Ok := Ok and (A >= LoE.A) and (A <= HiE.A);
        if Ok then
            Bits[Y * W + X] := 255
        else
            Bits[Y * W + X] := 0;
      end;
  Mask.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Mask.ScanLine[Y][X] := Bits[Y * W + X];
end;

function InRangeRaster(const Src: TMRaster; const Lo, Hi: TRColor;
  const CompareAlpha: Boolean): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    InRangeRasterTo(Src, Lo, Hi, Result, CompareAlpha);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
