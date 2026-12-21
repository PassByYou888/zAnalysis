{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : 8-bit RGB to HLS and HLS to RGB conversion.          * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/color_hsv.simd.hpp                      * }
{ *   RGB2HLS_f (line ~673), RGB2HLS_b (line ~790), HLS2RGB_f (line ~968),       * }
{ *   HLS2RGB_b (line ~1086), ComputeSectorAndClampedH.                          * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - RGB channels are normalised with the upstream reciprocal 1/255, then the   * }
{ *   float RGB2HLS_f equations are evaluated in Single precision.               * }
{ * - L and S are written as round(value * 255), H as round(degrees * hrange /   * }
{ *   360). The conversion uses ties-to-even, like cvRound on SSE2.              * }
{ * - HLS to RGB follows HLS2RGB_f: S == 0 yields grey, otherwise the six        * }
{ *   sectors use the upstream tab[4] and sector_data table.                     * }
{ * - HRange is 180 or 256. Alpha is copied through unchanged.                   * }
{ *                                                                              * }
{ * Deliberate deviations                                                        * }
{ * - The 8-bit path in upstream stores intermediate floats in a buffer; this    * }
{ *   unit uses a Single local per pixel, which is the same precision class.     * }
{ * - The raster wrapper copies alpha; cv::cvtColor writes an opaque 255 alpha   * }
{ *   for a four channel destination.                                            * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.HLS;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

procedure RasterToHLSTo(const Src, Dst: TMRaster;
  const HRange: Integer = 180);

function RasterToHLS(const Src: TMRaster;
  const HRange: Integer = 180): TMRaster;

procedure HLSToRasterTo(const Src, Dst: TMRaster;
  const HRange: Integer = 180);

function HLSToRaster(const Src: TMRaster;
  const HRange: Integer = 180): TMRaster;

implementation

const
  Inv255: Single = 1.0 / 255.0;
  FloatEps: Single = 1.1920929e-7;

function RoundHalfEvenS(const V: Single): Integer;
var
  I: Integer;
  F: Single;
begin
  I := Trunc(V);
  F := V - I;
  if F > 0.5 then
      Inc(I)
  else if (F = 0.5) and Odd(I) then
      Inc(I);
  Result := I;
end;

function SaturateByte(const V: Single): Byte;
var
  I: Integer;
begin
  if V <= 0.0 then
      Result := 0
  else if V >= 255.0 then
      Result := 255
  else
    begin
      I := RoundHalfEvenS(V);
      if I < 0 then
          I := 0
      else if I > 255 then
          I := 255;
      Result := Byte(I);
    end;
end;

procedure CheckHRange(const HRange: Integer);
begin
  if (HRange <> 180) and (HRange <> 256) then
      raise EArgumentException.CreateFmt(
        'CVTOOL HLS: HRange must be 180 or 256, got %d', [HRange]);
end;

procedure RasterToHLSTo(const Src, Dst: TMRaster; const HRange: Integer);
var
  X, Y: Integer;
  C: TRColor;
  R, G, B, VMax, VMin, Diff, L, S, H, HScale: Single;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  CheckHRange(HRange);
  if Dst <> Src then
      Dst.SetSize(Src.Width, Src.Height);
  HScale := HRange / 360.0;

  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        C := Src.Pixel[X, Y];
        B := TRColorEntry(C).B * Inv255;
        G := TRColorEntry(C).G * Inv255;
        R := TRColorEntry(C).R * Inv255;

        VMax := R;
        if VMax < G then
            VMax := G;
        if VMax < B then
            VMax := B;
        VMin := R;
        if VMin > G then
            VMin := G;
        if VMin > B then
            VMin := B;

        Diff := VMax - VMin;
        L := (VMax + VMin) * 0.5;
        H := 0.0;
        S := 0.0;
        if Diff > FloatEps then
          begin
            if L < 0.5 then
                S := Diff / (VMax + VMin)
            else
                S := Diff / (2.0 - VMax - VMin);
            Diff := 60.0 / Diff;
            if VMax = R then
                H := (G - B) * Diff
            else if VMax = G then
                H := (B - R) * Diff + 120.0
            else
                H := (R - G) * Diff + 240.0;
            if H < 0.0 then
                H := H + 360.0;
          end;

        Dst.Pixel[X, Y] := RColor(SaturateByte(H * HScale),
          SaturateByte(L * 255.0), SaturateByte(S * 255.0),
          TRColorEntry(C).A);
      end;
end;

function RasterToHLS(const Src: TMRaster;
  const HRange: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    RasterToHLSTo(Src, Result, HRange);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure HLSToRasterTo(const Src, Dst: TMRaster; const HRange: Integer);
var
  X, Y: Integer;
  C: TRColor;
  H, L, S, P1, P2, HH, Tab0, Tab1, Tab2, Tab3, B, G, R, HScale: Single;
  Sector: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;
  CheckHRange(HRange);
  if Dst <> Src then
      Dst.SetSize(Src.Width, Src.Height);
  HScale := 6.0 / HRange;

  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        C := Src.Pixel[X, Y];
        H := TRColorEntry(C).R;
        L := TRColorEntry(C).G * Inv255;
        S := TRColorEntry(C).B * Inv255;

        if S = 0.0 then
          begin
            B := L;
            G := L;
            R := L;
          end
        else
          begin
            if L <= 0.5 then
                P2 := L * (1.0 + S)
            else
                P2 := L + S - L * S;
            P1 := 2.0 * L - P2;

            HH := H * HScale;
            Sector := Trunc(HH);
            HH := HH - Sector;
            Sector := Sector mod 6;
            if Sector < 0 then
                Sector := Sector + 6;

            Tab0 := P2;
            Tab1 := P1;
            Tab2 := P1 + (P2 - P1) * (1.0 - HH);
            Tab3 := P1 + (P2 - P1) * HH;

            case Sector of
              0:
                begin
                  B := Tab1;
                  G := Tab3;
                  R := Tab0;
                end;
              1:
                begin
                  B := Tab1;
                  G := Tab0;
                  R := Tab2;
                end;
              2:
                begin
                  B := Tab3;
                  G := Tab0;
                  R := Tab1;
                end;
              3:
                begin
                  B := Tab0;
                  G := Tab2;
                  R := Tab1;
                end;
              4:
                begin
                  B := Tab0;
                  G := Tab1;
                  R := Tab3;
                end;
              else
                begin
                  B := Tab2;
                  G := Tab1;
                  R := Tab0;
                end;
            end;
          end;

        Dst.Pixel[X, Y] := RColor(SaturateByte(R * 255.0),
          SaturateByte(G * 255.0), SaturateByte(B * 255.0),
          TRColorEntry(C).A);
      end;
end;

function HLSToRaster(const Src: TMRaster;
  const HRange: Integer): TMRaster;
begin
  Result := TMRaster.Create;
  try
    HLSToRasterTo(Src, Result, HRange);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
