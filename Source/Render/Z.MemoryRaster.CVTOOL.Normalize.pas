{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : normalize an 8-bit plane to a requested range.       * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/norm.cpp                                   * }
{ *   normalize (line ~300). The public norm types mirror OpenCV: MINMAX, L1,    * }
{ *   L2 and INF. The destination is always 8-bit, matching the rest of this     * }
{ *   CVTOOL generation.                                                         * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - MINMAX maps min(Src) to Alpha and max(Src) to Beta. A constant source      * }
{ *   maps every pixel to Alpha, which is OpenCV's zero-scale special case.      * }
{ * - L1/L2/INF divide by the corresponding norm and multiply by Alpha; Beta is  * }
{ *   ignored, exactly as cv::normalize does for these types. A zero norm gives  * }
{ *   an all-zero result.                                                        * }
{ * - The scaled value is rounded half-even and saturated to 0..255. OpenCV's    * }
{ *   8-bit path uses convertScaleAbs, so an inverted Alpha/Beta range may       * }
{ *   differ in sign; the common Alpha<=Beta range is reproduced exactly.        * }
{ * - Src=Dst is safe: the scaled result is built in a temporary plane before    * }
{ *   the destination is touched. Nil or empty Src collapses Dst to 0x0.         * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Normalize;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap;

type
  TCVTOOLNormType = (ntMinMax, ntL1, ntL2, ntInf);

procedure NormalizePlaneTo(const Src, Dst: TRasterPlane8;
  const Alpha, Beta: Double; const NormType: TCVTOOLNormType);

function NormalizePlane(const Src: TRasterPlane8;
  const Alpha, Beta: Double; const NormType: TCVTOOLNormType): TRasterPlane8;

implementation

function ClampByteF(const V: Double): Byte;
var
  R: Int64;
begin
  if V <= 0 then
      Exit(0);
  if V >= 255 then
      Exit(255);
  R := CVTOOLRoundHalfEven(V);
  if R <= 0 then
      Result := 0
  else if R >= 255 then
      Result := 255
  else
      Result := Byte(R);
end;

procedure NormalizePlaneTo(const Src, Dst: TRasterPlane8;
  const Alpha, Beta: Double; const NormType: TCVTOOLNormType);
var
  Tmp: TRasterPlane8;
  X, Y, MinV, MaxV: Integer;
  B: Byte;
  L1, L2, InfNorm, Scale, Shift, D: Double;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  MinV := 255;
  MaxV := 0;
  L1 := 0;
  L2 := 0;
  InfNorm := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        B := Src.Pixel[X, Y];
        if B < MinV then
            MinV := B;
        if B > MaxV then
            MaxV := B;
        L1 := L1 + B;
        L2 := L2 + B * B;
        D := Abs(B);
        if D > InfNorm then
            InfNorm := D;
      end;
  L2 := Sqrt(L2);

  Scale := 0;
  Shift := 0;
  case NormType of
    ntMinMax:
      begin
        if MaxV <> MinV then
          begin
            Scale := (Beta - Alpha) / (MaxV - MinV);
            Shift := Alpha - Scale * MinV;
          end
        else
            Shift := Alpha;
      end;
    ntL1:
      if L1 > 0 then
          Scale := Alpha / L1;
    ntL2:
      if L2 > 0 then
          Scale := Alpha / L2;
    ntInf:
      if InfNorm > 0 then
          Scale := Alpha / InfNorm;
  end;

  Tmp := TRasterPlane8.Create;
  try
    Tmp.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
          Tmp.Pixel[X, Y] := ClampByteF(Src.Pixel[X, Y] * Scale + Shift);
    if Dst <> Src then
        Dst.SetSize(Src.Width, Src.Height, 0);
    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
          Dst.Pixel[X, Y] := Tmp.Pixel[X, Y];
  finally
    DisposeObject(Tmp);
  end;
end;

function NormalizePlane(const Src: TRasterPlane8;
  const Alpha, Beta: Double; const NormType: TCVTOOLNormType): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    NormalizePlaneTo(Src, Result, Alpha, Beta, NormType);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
