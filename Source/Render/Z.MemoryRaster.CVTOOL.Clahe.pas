{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : CLAHE, contrast limited adaptive histogram           * }
{ * equalisation on an 8 bit plane.                                              * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/clahe.cpp                               * }
{ * CLAHE_CalcLut_Body (line ~143), CLAHE_Interpolation_Body (line ~278),        * }
{ * CLAHE_Impl::apply (line ~349).                                               * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * The raster library equalises a whole image (HistogramEqualize) and the       * }
{ * morphomatics path has a global HistogramEqualization; neither adapts to      * }
{ * local contrast, which is the standard fix for uneven illumination in         * }
{ * documents and medical images. No tile based variant exists anywhere in the   * }
{ * tree, so this unit adds capability instead of duplicating it.                * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - The image is divided into TilesX by TilesY tiles. When a dimension is not  * }
{ * divisible by the tile count, the source is extended on the bottom and the    * }
{ * right by BORDER_REFLECT_101 until it is, exactly as apply() does with        * }
{ * copyMakeBorder; only the original W x H area is written to the result.       * }
{ * - Every tile builds a 256 bin histogram of the extended image. When          * }
{ * ClipLimit > 0, the integer limit is Trunc(ClipLimit * tileArea / 256), at    * }
{ * least 1. Each bin above the limit is cut down to it and the clipped mass is  * }
{ * redistributed: first evenly by tileArea/256, then the remainder one pixel    * }
{ * at a time with step max(256 div remainder, 1), starting at bin 0.            * }
{ * - The tile LUT is the cumulative histogram mapped to 0..255 by               * }
{ * LUT[i] = round_half_even(sum * 255 / tileArea).                              * }
{ * - Interpolation uses the tile grid, not pixel blocks: for a column x the     * }
{ * fractional position is x / tileWidth - 0.5, the two neighbouring tile        * }
{ * indices are clamped to [0, tilesX-1], and the same is done per row. The      * }
{ * result is the bilinear blend of the four tile LUTs at the pixel value.       * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Upstream computes the fractional positions, the LUT scale and the blend    * }
{ * in float32 and rounds with cvRound. Here the same fractions are exact        * }
{ * rationals (2x - tileWidth over 2*tileWidth) and the blend is one integer     * }
{ * division with an explicit ties to even rule. The result is the exact         * }
{ * bilinear value of the same anchors, so a pixel can differ by one level       * }
{ * where upstream float32 crosses an integer, and a tile boundary can move by   * }
{ * one pixel where x/tileWidth - 0.5 lands exactly on an integer in rationals   * }
{ * but not in float32. Both are bounded and covered by the tests.               * }
{ * - cv::CLAHE accepts a single channel only. The raster wrapper therefore      * }
{ * equalises R, G and B and copies alpha unchanged, which is the usual way      * }
{ * CLAHE is applied to colour, and it is stated in the header rather than       * }
{ * silently equalising the alpha channel.                                       * }
{ * - A source dimension of 1 cannot be extended by REFLECT_101 at all; the      * }
{ * padding guard raises EArgumentException instead of reading outside the       * }
{ * plane. Upstream would assert in copyMakeBorder for the same input.           * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Every step after the padding index is integer: histogram counts, clipping, * }
{ * cumulative sums, LUT rounding, rational interpolation weights and the final  * }
{ * division. The only floating point input is ClipLimit, which is truncated     * }
{ * once. FPC, Delphi 32 bit and Delphi 64 bit therefore produce identical       * }
{ * planes for identical arguments.                                              * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Clahe;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap;

{ Contrast limited adaptive histogram equalisation of one 8 bit plane.
  ClipLimit <= 0 disables clipping, like upstream. TilesX and TilesY must be
  positive, otherwise EArgumentException is raised. The grid may be denser
  than the source as long as the REFLECT_101 extension stays valid. An empty
  source yields a 0 x 0 result. }
procedure CLAHEPlaneTo(const Src, Dst: TRasterPlane8; const ClipLimit: Double;
  const TilesX, TilesY: Integer);

function CLAHEPlane(const Src: TRasterPlane8; const ClipLimit: Double;
  const TilesX, TilesY: Integer): TRasterPlane8;

{ Raster wrapper: CLAHE on R, G and B, alpha copied from the source. }
procedure CLAHERasterTo(const Src, Dst: TMRaster; const ClipLimit: Double;
  const TilesX, TilesY: Integer);

function CLAHERaster(const Src: TMRaster; const ClipLimit: Double;
  const TilesX, TilesY: Integer): TMRaster;

implementation

const
  HistSize = 256;

{ Round Num/Den to the nearest integer, ties to even. Both arguments are
  non negative here, so the remainder arithmetic is simple. }
function DivRoundHalfEven(const Num, Den: Int64): Int64;
var
  Q, R, Twice: Int64;
begin
  Q := Num div Den;
  R := Num - Q * Den;
  Twice := R * 2;
  if Twice > Den then
    Inc(Q)
  else if Twice = Den then
    if Odd(Q) then
      Inc(Q);
  Result := Q;
end;

{ floor(P / D) for signed P, D > 0. Pascal div truncates toward zero. }
function FloorDivSigned(const P, D: Int64): Int64;
begin
  Result := P div D;
  if (P < 0) and (P mod D <> 0) then
    Dec(Result);
end;

{ Integer clip limit of upstream: static_cast<int>(clipLimit * tileArea / 256),
  then at least one. A non positive limit disables clipping entirely. }
function ClipLimitOf(const ClipLimit: Double; const TileArea: Int64): Integer;
var
  D: Double;
begin
  if ClipLimit <= 0 then
    begin
      Result := 0;
      Exit;
    end;
  D := ClipLimit * TileArea / HistSize;
  if D < 1 then
    Result := 1
  else if D > 2147483647 then
    Result := 2147483647
  else
    Result := Trunc(D);
end;

procedure CLAHEPlaneTo(const Src, Dst: TRasterPlane8; const ClipLimit: Double;
  const TilesX, TilesY: Integer);
var
  W, H, PW, PH, PadX, PadY, TX, TY, TileW, TileH, X, Y: Integer;
  TileArea, ClipInt, Tile, Bin, I: Integer;
  Hist: array [0 .. HistSize - 1] of Int64;
  Lut: array of Byte;
  Sum, Clipped, Batch, Residual, Step, Left, V, OutV: Int64;
  NumX, DenX, NumY, DenY, Q, R, WX1, WX2, WY1, WY2: Int64;
  TX1, TX2, TY1, TY2: Integer;
  L11, L12, L21, L22: Integer;
  DstRow: PByte;
  Tmp: TRasterPlane8;
  P: Int64;

  function Padded(const PX, PY: Integer): Byte;
  var
    SX, SY: Integer;
  begin
    SX := CVTOOLBorderIndex(Int64(PX), W, bmReflect101);
    SY := CVTOOLBorderIndex(Int64(PY), H, bmReflect101);
    Result := Src.ScanLine[SY][SX];
  end;

begin
  if Dst = nil then
    Exit;

  if Src = Dst then
    begin
      Tmp := TRasterPlane8.Create;
      try
        CLAHEPlaneTo(Src, Tmp, ClipLimit, TilesX, TilesY);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if (TilesX <= 0) or (TilesY <= 0) then
      raise EArgumentException.CreateFmt(
      'CLAHEPlaneTo: the tile grid must be positive, got %d x %d',
      [TilesX, TilesY]);

  W := Src.Width;
  H := Src.Height;

  { The grid may be denser than the source as long as the extension stays
    inside REFLECT_101's valid range, which is the condition upstream's
    copyMakeBorder asserts on. }

  { Upstream extends the source only when the dimension is not divisible. }
  PW := W;
  PadX := 0;
  if W mod TilesX <> 0 then
    begin
      PadX := TilesX - (W mod TilesX);
      PW := W + PadX;
    end;
  PH := H;
  PadY := 0;
  if H mod TilesY <> 0 then
    begin
      PadY := TilesY - (H mod TilesY);
      PH := H + PadY;
    end;

  { A single column or row cannot be mirrored: REFLECT_101 would leave the
    valid range. This is the one input upstream asserts on as well. }
  if (PadX > 0) and (W < 2) then
      raise EArgumentException.Create(
      'CLAHEPlaneTo: a single column cannot be extended by REFLECT_101');
  if (PadY > 0) and (H < 2) then
      raise EArgumentException.Create(
      'CLAHEPlaneTo: a single row cannot be extended by REFLECT_101');
  if PadX > W - 1 then
      raise EArgumentException.Create(
      'CLAHEPlaneTo: the horizontal padding is wider than the source');
  if PadY > H - 1 then
      raise EArgumentException.Create(
      'CLAHEPlaneTo: the vertical padding is taller than the source');

  TileW := PW div TilesX;
  TileH := PH div TilesY;
  TileArea := TileW * TileH;
  ClipInt := ClipLimitOf(ClipLimit, TileArea);

  SetLength(Lut, TilesX * TilesY * HistSize);

  for TY := 0 to TilesY - 1 do
    for TX := 0 to TilesX - 1 do
      begin
        Tile := TY * TilesX + TX;

        for Bin := 0 to HistSize - 1 do
            Hist[Bin] := 0;
        for Y := 0 to TileH - 1 do
          for X := 0 to TileW - 1 do
              Inc(Hist[Padded(TX * TileW + X, TY * TileH + Y)]);

        if ClipInt > 0 then
          begin
            Clipped := 0;
            for Bin := 0 to HistSize - 1 do
              if Hist[Bin] > ClipInt then
                begin
                  Inc(Clipped, Hist[Bin] - ClipInt);
                  Hist[Bin] := ClipInt;
                end;

            Batch := Clipped div HistSize;
            Residual := Clipped - Batch * HistSize;
            for Bin := 0 to HistSize - 1 do
                Inc(Hist[Bin], Batch);

            if Residual <> 0 then
              begin
                Step := HistSize div Residual;
                if Step < 1 then
                    Step := 1;
                Bin := 0;
                while (Bin < HistSize) and (Residual > 0) do
                  begin
                    Inc(Hist[Bin]);
                    Inc(Bin, Integer(Step));
                    Dec(Residual);
                  end;
              end;
          end;

        Sum := 0;
        for Bin := 0 to HistSize - 1 do
          begin
            Inc(Sum, Hist[Bin]);
            OutV := DivRoundHalfEven(Sum * 255, TileArea);
            if OutV > 255 then
                OutV := 255;
            Lut[Tile * HistSize + Bin] := Byte(OutV);
          end;
      end;

  Dst.SetSize(W, H, 0);

  DenX := 2 * Int64(TileW);
  DenY := 2 * Int64(TileH);

  for Y := 0 to H - 1 do
    begin
      DstRow := Dst.ScanLine[Y];

      { Row weights, exact rational: y / tileHeight - 0.5 = (2y - TileH) /
        2*TileH. }
      NumY := 2 * Int64(Y) - TileH;
      Q := FloorDivSigned(NumY, DenY);
      R := NumY - Q * DenY;
      if R < 0 then
          raise EArgumentException.Create('CLAHEPlaneTo: negative row weight');
      TY1 := Integer(Q);
      TY2 := Integer(Q + 1);
      if TY1 < 0 then
          TY1 := 0;
      if TY2 > TilesY - 1 then
          TY2 := TilesY - 1;
      WY2 := R;
      WY1 := DenY - R;

      for X := 0 to W - 1 do
        begin
          NumX := 2 * Int64(X) - TileW;
          Q := FloorDivSigned(NumX, DenX);
          R := NumX - Q * DenX;
          TX1 := Integer(Q);
          TX2 := Integer(Q + 1);
          if TX1 < 0 then
              TX1 := 0;
          if TX2 > TilesX - 1 then
              TX2 := TilesX - 1;
          WX2 := R;
          WX1 := DenX - R;

          V := Padded(X, Y);

          I := (TY1 * TilesX + TX1) * HistSize + Integer(V);
          L11 := Lut[I];
          I := (TY1 * TilesX + TX2) * HistSize + Integer(V);
          L12 := Lut[I];
          I := (TY2 * TilesX + TX1) * HistSize + Integer(V);
          L21 := Lut[I];
          I := (TY2 * TilesX + TX2) * HistSize + Integer(V);
          L22 := Lut[I];

          P := (Int64(L11) * WX1 + Int64(L12) * WX2) * WY1 +
            (Int64(L21) * WX1 + Int64(L22) * WX2) * WY2;
          OutV := DivRoundHalfEven(P, DenX * DenY);
          if OutV < 0 then
              OutV := 0
          else if OutV > 255 then
              OutV := 255;
          DstRow[X] := Byte(OutV);
        end;
    end;
end;

function CLAHEPlane(const Src: TRasterPlane8; const ClipLimit: Double;
  const TilesX, TilesY: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    CLAHEPlaneTo(Src, Result, ClipLimit, TilesX, TilesY);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure CLAHERasterTo(const Src, Dst: TMRaster; const ClipLimit: Double;
  const TilesX, TilesY: Integer);
var
  SrcPlane, PlaneR, PlaneG, PlaneB: TRasterPlane8;
  Tmp: TMRaster;
  X, Y: Integer;
begin
  if Dst = nil then
    Exit;

  if Src = Dst then
    begin
      Tmp := TMRaster.Create;
      try
        CLAHERasterTo(Src, Tmp, ClipLimit, TilesX, TilesY);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, RColor(0, 0, 0, 0));
      Exit;
    end;

  SrcPlane := TRasterPlane8.Create;
  PlaneR := TRasterPlane8.Create;
  PlaneG := TRasterPlane8.Create;
  PlaneB := TRasterPlane8.Create;
  try
    SrcPlane.BuildFromChannel(Src, mpR);
    CLAHEPlaneTo(SrcPlane, PlaneR, ClipLimit, TilesX, TilesY);
    SrcPlane.BuildFromChannel(Src, mpG);
    CLAHEPlaneTo(SrcPlane, PlaneG, ClipLimit, TilesX, TilesY);
    SrcPlane.BuildFromChannel(Src, mpB);
    CLAHEPlaneTo(SrcPlane, PlaneB, ClipLimit, TilesX, TilesY);

    Dst.SetSize(Src.Width, Src.Height, RColor(0, 0, 0, 0));
    for Y := 0 to Dst.Height - 1 do
      for X := 0 to Dst.Width - 1 do
          Dst.Pixel[X, Y] := RColor(PlaneR.Pixel[X, Y], PlaneG.Pixel[X, Y],
            PlaneB.Pixel[X, Y], TRColorEntry(Src.Pixel[X, Y]).A);
  finally
    DisposeObject(SrcPlane);
    DisposeObject(PlaneR);
    DisposeObject(PlaneG);
    DisposeObject(PlaneB);
  end;
end;

function CLAHERaster(const Src: TMRaster; const ClipLimit: Double;
  const TilesX, TilesY: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    CLAHERasterTo(Src, Result, ClipLimit, TilesX, TilesY);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
