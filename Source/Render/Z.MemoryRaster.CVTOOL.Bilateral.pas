{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : bilateral filter (ported from upstream).             * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/bilateral_filter.dispatch.cpp           * }
{ * and bilateral_filter.simd.hpp.                                               * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ *   - d <= 0 means "radius = round(sigma_space * 1.5)", d > 0 means            * }
{ *     "radius = d / 2"; the radius is then clamped to at least 1.              * }
{ *   - sigma_color <= 0 and sigma_space <= 0 are replaced by 1.                 * }
{ *   - colour weight LUT: exp(i^2 * (-0.5 / sigma_color^2)) for i in 0..765     * }
{ *     where i is the sum of the absolute differences over R, G and B.          * }
{ *     Summing instead of taking the euclidean norm is not an approximation     * }
{ *     we introduced: it is how upstream indexes the LUT.                       * }
{ *   - space weight: exp(-(dx^2+dy^2) * (0.5 / sigma_space^2))                  * }
{ *   - border: BORDER_REFLECT_101 (the default of cv::bilateralFilter).         * }
{ *   - output = round(sum(weight*value) / sum(weight)).                         * }
{ *                                                                              * }
{ * The raster entry point leaves the alpha channel untouched: upstream supports * }
{ * 1 and 3 channel 8 bit images only, so alpha is not part of the filter and    * }
{ * must simply survive.                                                         * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Bilateral;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

procedure BilateralFilterPlane(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const D: Integer; const SigmaColor, SigmaSpace: Double);

procedure BilateralFilterRaster(const Src: TMRaster; const Dst: TMRaster;
  const D: Integer; const SigmaColor, SigmaSpace: Double); overload;

function BilateralFilterRaster(const Src: TMRaster;
  const D: Integer; const SigmaColor, SigmaSpace: Double): TMRaster; overload;

implementation

{ BORDER_REFLECT_101: fedcba|abcdefgh|hgfedc -- the border pixel is not repeated. }
function Reflect101(I, N: Integer): Integer;
begin
  if N <= 1 then
    begin
      Result := 0;
      Exit;
    end;
  while (I < 0) or (I >= N) do
    begin
      if I < 0 then
          I := -I
      else
          I := 2 * (N - 1) - I;
    end;
  Result := I;
end;

procedure BilateralFilterPlane(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const D: Integer; const SigmaColor, SigmaSpace: Double);
var
  W, H, x, y, Radius, KSize, KCount, kx, ky, i: Integer;
  SigmaC, SigmaS, GaussColor, GaussSpace: Double;
  SpaceWeight: array of Double;
  ColorWeight: array of Double;
  Center, Value, Diff: Integer;
  WSum, Sum, Wt: Double;
  XMap, YMap: array of Integer;
  SrcLine, DstLine: PByte;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0);
      Exit;
    end;

  W := Src.Width;
  H := Src.Height;

  SigmaC := SigmaColor;
  SigmaS := SigmaSpace;
  if SigmaC <= 0 then
      SigmaC := 1;
  if SigmaS <= 0 then
      SigmaS := 1;

  if D <= 0 then
      Radius := Round(SigmaS * 1.5)
  else
      Radius := D div 2;
  Radius := Max(Radius, 1);

  KSize := Radius * 2 + 1;
  KCount := KSize * KSize;

  GaussColor := -0.5 / (SigmaC * SigmaC);
  GaussSpace := -0.5 / (SigmaS * SigmaS);

  SetLength(ColorWeight, 768);
  for i := 0 to 767 do
      ColorWeight[i] := Exp(i * i * GaussColor);

  SetLength(SpaceWeight, KCount);
  i := 0;
  for ky := -Radius to Radius do
    for kx := -Radius to Radius do
      begin
        SpaceWeight[i] := Exp(-(kx * kx + ky * ky) * 0.5 / (SigmaS * SigmaS));
        Inc(i);
      end;

  { Precompute the reflected source coordinates for every tap; this keeps the
    inner loop free of branches. }
  SetLength(XMap, W * KSize);
  for x := 0 to W - 1 do
    for kx := 0 to KSize - 1 do
        XMap[x * KSize + kx] := Reflect101(x + kx - Radius, W);
  SetLength(YMap, H * KSize);
  for y := 0 to H - 1 do
    for ky := 0 to KSize - 1 do
        YMap[y * KSize + ky] := Reflect101(y + ky - Radius, H);

  Dst.SetSize(W, H);
  for y := 0 to H - 1 do
    begin
      DstLine := Dst.ScanLine[y];
      for x := 0 to W - 1 do
        begin
          Center := Src.Pixel[x, y];
          WSum := 0;
          Sum := 0;
          i := 0;
          for ky := 0 to KSize - 1 do
            begin
              SrcLine := Src.ScanLine[YMap[y * KSize + ky]];
              for kx := 0 to KSize - 1 do
                begin
                  Value := PByteBuffer(SrcLine)[XMap[x * KSize + kx]];
                  Diff := Abs(Value - Center);
                  Wt := SpaceWeight[i] * ColorWeight[Diff];
                  WSum := WSum + Wt;
                  Sum := Sum + Wt * Value;
                  Inc(i);
                end;
            end;
          if WSum > 0 then
              PByteBuffer(DstLine)^[x] := Byte(CVTOOLClampInt(Round(Sum / WSum), 0, 255))
          else
              PByteBuffer(DstLine)^[x] := Byte(Center);
        end;
    end;
end;

procedure BilateralFilterRaster(const Src: TMRaster; const Dst: TMRaster;
  const D: Integer; const SigmaColor, SigmaSpace: Double); overload;
var
  W, H, x, y, Radius, KSize, KCount, kx, ky, i: Integer;
  SigmaC, SigmaS: Double;
  SpaceWeight: array of Double;
  ColorWeight: array of Double;
  CenterR, CenterG, CenterB, ValueR, ValueG, ValueB, Diff: Integer;
  WSum, SumR, SumG, SumB, Wt: Double;
  XMap, YMap: array of Integer;
  SrcLine, DstLine: PRColorArray;
  C: TRColor;
begin
  if Dst = nil then
      Exit;
  if Src = nil then
    begin
      Dst.SetSize(0, 0);
      Exit;
    end;

  W := Src.Width;
  H := Src.Height;
  if (W <= 0) or (H <= 0) then
    begin
      Dst.SetSize(0, 0);
      Exit;
    end;

  SigmaC := SigmaColor;
  SigmaS := SigmaSpace;
  if SigmaC <= 0 then
      SigmaC := 1;
  if SigmaS <= 0 then
      SigmaS := 1;

  if D <= 0 then
      Radius := Round(SigmaS * 1.5)
  else
      Radius := D div 2;
  Radius := Max(Radius, 1);

  KSize := Radius * 2 + 1;
  KCount := KSize * KSize;

  SetLength(ColorWeight, 768);
  for i := 0 to 767 do
      ColorWeight[i] := Exp(i * i * (-0.5 / (SigmaC * SigmaC)));

  SetLength(SpaceWeight, KCount);
  i := 0;
  for ky := -Radius to Radius do
    for kx := -Radius to Radius do
      begin
        SpaceWeight[i] := Exp(-(kx * kx + ky * ky) * 0.5 / (SigmaS * SigmaS));
        Inc(i);
      end;

  SetLength(XMap, W * KSize);
  for x := 0 to W - 1 do
    for kx := 0 to KSize - 1 do
        XMap[x * KSize + kx] := Reflect101(x + kx - Radius, W);
  SetLength(YMap, H * KSize);
  for y := 0 to H - 1 do
    for ky := 0 to KSize - 1 do
        YMap[y * KSize + ky] := Reflect101(y + ky - Radius, H);

  Dst.SetSize(W, H, RColor(0, 0, 0, $FF));
  for y := 0 to H - 1 do
    begin
      DstLine := Dst.ScanLine[y];
      for x := 0 to W - 1 do
        begin
          C := Src.Pixel[x, y];
          CenterR := TRColorEntry(C).R;
          CenterG := TRColorEntry(C).G;
          CenterB := TRColorEntry(C).B;

          WSum := 0;
          SumR := 0;
          SumG := 0;
          SumB := 0;
          i := 0;
          for ky := 0 to KSize - 1 do
            begin
              SrcLine := Src.ScanLine[YMap[y * KSize + ky]];
              for kx := 0 to KSize - 1 do
                begin
                  C := SrcLine^[XMap[x * KSize + kx]];
                  ValueR := TRColorEntry(C).R;
                  ValueG := TRColorEntry(C).G;
                  ValueB := TRColorEntry(C).B;
                  Diff := Abs(ValueR - CenterR) + Abs(ValueG - CenterG) + Abs(ValueB - CenterB);
                  Wt := SpaceWeight[i] * ColorWeight[Diff];
                  WSum := WSum + Wt;
                  SumR := SumR + Wt * ValueR;
                  SumG := SumG + Wt * ValueG;
                  SumB := SumB + Wt * ValueB;
                  Inc(i);
                end;
            end;

          { Alpha comes from the source pixel: upstream cannot filter 4 channel
            images, so alpha must not be averaged. }
          C := Src.Pixel[x, y];
          if WSum > 0 then
              DstLine^[x] := RColor(Byte(CVTOOLClampInt(Round(SumR / WSum), 0, 255)),
            Byte(CVTOOLClampInt(Round(SumG / WSum), 0, 255)),
            Byte(CVTOOLClampInt(Round(SumB / WSum), 0, 255)), TRColorEntry(C).A)
          else
              DstLine^[x] := C;
        end;
    end;
  Dst.DoChange;
end;

function BilateralFilterRaster(const Src: TMRaster;
  const D: Integer; const SigmaColor, SigmaSpace: Double): TMRaster; overload;
begin
  Result := TMRaster.Create;
  if Src <> nil then
      BilateralFilterRaster(Src, Result, D, SigmaColor, SigmaSpace);
end;

end.
