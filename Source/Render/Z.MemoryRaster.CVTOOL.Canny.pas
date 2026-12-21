{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Canny edge detector (ported from upstream).          * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/canny.cpp (parallelCanny) and           * }
{ * the separable Sobel/Scharr kernel generator in imgproc/src/deriv.cpp.        * }
{ *                                                                              * }
{ * Pipeline:                                                                    * }
{ *   1. Sx = Sobel(src, dx=1, dy=0, aperture), Sy = Sobel(src, dx=0, dy=1).     * }
{ *   2. mag = |Sx|+|Sy| (L1) or Sx^2+Sy^2 (L2).                                 * }
{ *   3. Non maximum suppression using the quantised gradient direction (the     * }
{ *      TG22 = tan(22.5 deg) trick), so no atan2 is needed.                     * }
{ *   4. Double threshold + 8 connected hysteresis.                              * }
{ *                                                                              * }
{ * Faithfulness notes                                                           * }
{ *   - upstream stores derivatives in CV_16S and therefore saturates them for   * }
{ *     8 bit input; this port reproduces that saturation on purpose so the      * }
{ *     produced edges match the reference for every aperture size.              * }
{ *   - The NMS comparisons are deliberately asymmetric (strict on one side,     * }
{ *     non strict on the other). That is what upstream does; it breaks ties in  * }
{ *     favour of the first tested direction and must not be "fixed".            * }
{ *   - Border pixels can never become edges: upstream marks the map border as   * }
{ *     1 (cannot be an edge), which also stops the hysteresis at the border.    * }
{ *   - Low > High is normalised by swapping, exactly like cv::Canny.            * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Canny;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLSmallIntArray = array of SmallInt;

{ Canny on a grey plane. ApertureSize accepts 3, 5, 7 or -1 (Scharr 3x3).
  LowThreshold/HighThreshold follow the upstream convention: with L2Gradient they
  are clamped to 32767 and squared before being compared with Sx^2+Sy^2. }
procedure CannyEdgePlane(const Src: TRasterPlane8; const Dst: TMorphologyBinaryzation;
  const LowThreshold, HighThreshold: Double;
  const ApertureSize: Integer = 3; const L2Gradient: Boolean = False);

{ Raster convenience overloads. The source is converted to grey first. }
procedure CannyEdgeRaster(const Src: TMRaster; const Dst: TMorphologyBinaryzation;
  const LowThreshold, HighThreshold: Double;
  const ApertureSize: Integer = 3; const L2Gradient: Boolean = False;
  const GrayMode: TCVTOOLGrayMode = gmAverage); overload;

function CannyEdgeRaster(const Src: TMRaster;
  const LowThreshold, HighThreshold: Double;
  const ApertureSize: Integer = 3; const L2Gradient: Boolean = False;
  const GrayMode: TCVTOOLGrayMode = gmAverage): TMorphologyBinaryzation; overload;

implementation

const
  { 2^15 * tan(22.5 deg); canny.cpp uses TG22 = 13573. }
  CVTOOL_TG22 = 13573;

type
  TCVTOOLKernel = array [0 .. 7] of Integer;

{ Reproduces upstream's getSobelKernels for 1D order 0 or 1 kernels.
  Order 0 yields the binomial smoothing kernel, order 1 the derivative kernel. }
procedure CVTOOLMakeSobelKernel(const Order, KSize: Integer; var K: TCVTOOLKernel);
var
  i, j, oldval, newval: Integer;
begin
  FillChar(K, SizeOf(K), 0);
  if (KSize <> 3) and (KSize <> 5) and (KSize <> 7) then
      raise EArgumentException.Create('Canny: aperture must be 3, 5 or 7 (or -1 for Scharr)');

  { Zero the whole 1D kernel, then seed it with 1. The previous version wrote
    K[i+1] for i in 0..KSize, i.e. K[KSize+1]: one element PAST the end of the
    array. FPC silently corrupted the stack, Delphi raises ERangeError. }
  for i := 0 to KSize do
      K[i] := 0;
  K[0] := 1;

  { Binomial smoothing: repeated convolution with [1,1]. }
  for i := 1 to KSize - Order - 1 do
    begin
      oldval := K[0];
      for j := 1 to KSize do
        begin
          newval := K[j] + K[j - 1];
          K[j - 1] := oldval;
          oldval := newval;
        end;
    end;

  { Derivative: repeated convolution with [-1,1] (sign as in upstream). }
  for i := 1 to Order do
    begin
      oldval := -K[0];
      for j := 1 to KSize do
        begin
          newval := K[j - 1] - K[j];
          K[j - 1] := oldval;
          oldval := newval;
        end;
    end;
end;

{ Scharr 3x3, deriv.cpp: smoothing [3,10,3], derivative [-1,0,1]. }
procedure CVTOOLMakeScharrKernel(const Order: Integer; var K: TCVTOOLKernel);
begin
  FillChar(K, SizeOf(K), 0);
  if Order = 0 then
    begin
      K[0] := 3;
      K[1] := 10;
      K[2] := 3;
    end
  else
    begin
      K[0] := -1;
      K[1] := 0;
      K[2] := 1;
    end;
end;

function CVTOOLCastInt16(const Value: Int64): SmallInt;
begin
  if Value < -32768 then
      Result := -32768
  else if Value > 32767 then
      Result := 32767
  else
      Result := SmallInt(Value);
end;

{ Separable Sobel. KSmooth is applied along the axis that is not differentiated,
  KDeriv along the differentiated axis. Border handling is BORDER_REPLICATE.
  Output is saturated to Int16, mirroring CV_16S in upstream. }
procedure CVTOOLSobelPlane(const Src: TRasterPlane8;
  const KSmooth, KDeriv: TCVTOOLKernel; const KSize: Integer;
  var DX, DY: TCVTOOLSmallIntArray);
var
  W, H, x, y, k, Half: Integer;
  TmpX, TmpY: array of Int32;
  Line: PByte;
  v, xi, yi: Integer;
  sx, sy: Int64;
  Idx, RowIdx: Integer;
begin
  W := Src.Width;
  H := Src.Height;
  Half := KSize div 2;

  SetLength(TmpX, W * H);
  SetLength(TmpY, W * H);
  SetLength(DX, W * H);
  SetLength(DY, W * H);

  { Horizontal pass. For DX the taps are the derivative (KDeriv); for DY the
    taps are the smoothing kernel (KSmooth). }
  for y := 0 to H - 1 do
    begin
      Line := Src.ScanLine[y];
      RowIdx := y * W;
      for x := 0 to W - 1 do
        begin
          sx := 0;
          sy := 0;
          for k := 0 to KSize - 1 do
            begin
              xi := CVTOOLClampInt(x + k - Half, 0, W - 1);
              v := PByteBuffer(Line)^[xi];
              sx := sx + Int64(KDeriv[k]) * v;
              sy := sy + Int64(KSmooth[k]) * v;
            end;
          TmpX[RowIdx + x] := Int32(sx);
          TmpY[RowIdx + x] := Int32(sy);
        end;
    end;

  { Vertical pass. DX is completed with the smoothing taps, DY with the
    derivative taps. }
  for y := 0 to H - 1 do
    begin
      RowIdx := y * W;
      for x := 0 to W - 1 do
        begin
          sx := 0;
          sy := 0;
          for k := 0 to KSize - 1 do
            begin
              yi := CVTOOLClampInt(y + k - Half, 0, H - 1);
              Idx := yi * W + x;
              sx := sx + Int64(KSmooth[k]) * TmpX[Idx];
              sy := sy + Int64(KDeriv[k]) * TmpY[Idx];
            end;
          DX[RowIdx + x] := CVTOOLCastInt16(sx);
          DY[RowIdx + x] := CVTOOLCastInt16(sy);
        end;
    end;
end;

procedure CVTOOLBuildKernels(const ApertureSize: Integer;
  var KSmooth, KDeriv: TCVTOOLKernel; var KSize: Integer);
begin
  if ApertureSize = -1 then
    begin
      KSize := 3;
      CVTOOLMakeScharrKernel(0, KSmooth);
      CVTOOLMakeScharrKernel(1, KDeriv);
    end
  else
    begin
      KSize := ApertureSize;
      CVTOOLMakeSobelKernel(0, KSize, KSmooth);
      CVTOOLMakeSobelKernel(1, KSize, KDeriv);
    end;
end;

procedure CannyEdgePlane(const Src: TRasterPlane8; const Dst: TMorphologyBinaryzation;
  const LowThreshold, HighThreshold: Double;
  const ApertureSize: Integer; const L2Gradient: Boolean);
var
  W, H, x, y, i, idx: Integer;
  KSmooth, KDeriv: TCVTOOLKernel;
  KSize: Integer;
  DX, DY: TCVTOOLSmallIntArray;
  Mag: array of Int32;
  Map: array of Byte;
  LowT, HighT, m: Double;
  LowI, HighI: Int64;
  xs, ys, ax, ay, s: Integer;
  tg22x, tg67x: Int64;
  IsMax: Boolean;
  Stack: array of Integer;
  StackTop: Integer;

  procedure PushPixel(const PixelIndex: Integer);
  begin
    if StackTop >= Length(Stack) then
      begin
        if Length(Stack) = 0 then
            SetLength(Stack, 1024)
        else
            SetLength(Stack, Length(Stack) * 2);
      end;
    Stack[StackTop] := PixelIndex;
    Inc(StackTop);
  end;

  procedure TryHysteresis(const PixelIndex: Integer);
  begin
    if (PixelIndex >= 0) and (PixelIndex < W * H) and (Map[PixelIndex] = 0) then
      begin
        Map[PixelIndex] := 2;
        PushPixel(PixelIndex);
      end;
  end;

begin
  if Dst = nil then
      raise EArgumentException.Create('Canny: destination is nil');
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, False);
      Exit;
    end;

  W := Src.Width;
  H := Src.Height;

  { Threshold normalisation, copied from cv::Canny: swap if inverted, clamp and
    square for L2, then floor. }
  LowT := LowThreshold;
  HighT := HighThreshold;
  if LowT > HighT then
    begin
      m := LowT;
      LowT := HighT;
      HighT := m;
    end;

  if L2Gradient then
    begin
      LowT := Min(32767.0, LowT);
      HighT := Min(32767.0, HighT);
      if LowT > 0 then
          LowT := LowT * LowT;
      if HighT > 0 then
          HighT := HighT * HighT;
    end;

  LowI := Floor(LowT);
  HighI := Floor(HighT);
  if LowI < 0 then
      LowI := 0;
  if HighI < 0 then
      HighI := 0;

  CVTOOLBuildKernels(ApertureSize, KSmooth, KDeriv, KSize);
  CVTOOLSobelPlane(Src, KSmooth, KDeriv, KSize, DX, DY);

  SetLength(Mag, W * H);
  for i := 0 to W * H - 1 do
    begin
      if L2Gradient then
          Mag[i] := Int32(Int64(DX[i]) * DX[i] + Int64(DY[i]) * DY[i])
      else
          Mag[i] := Abs(Integer(DX[i])) + Abs(Integer(DY[i]));
    end;

  { Map values: 0 = weak candidate (expandable), 1 = cannot be an edge,
    2 = edge. }
  SetLength(Map, W * H);
  FillChar(Map[0], Length(Map), 0);

  if (W >= 2) and (H >= 2) then
    begin
      for x := 0 to W - 1 do
        begin
          Map[x] := 1;
          Map[(H - 1) * W + x] := 1;
        end;
      for y := 0 to H - 1 do
        begin
          Map[y * W] := 1;
          Map[y * W + W - 1] := 1;
        end;
    end;

  SetLength(Stack, 0);
  StackTop := 0;

  { Non maximum suppression over the interior. }
  if (W > 2) and (H > 2) then
    for y := 1 to H - 2 do
      for x := 1 to W - 2 do
        begin
          idx := y * W + x;
          if Mag[idx] > LowI then
            begin
              IsMax := False;
              xs := DX[idx];
              ys := DY[idx];
              ax := Abs(xs);
              { upstream shifts |dy| left by 15 to compare against tan(22.5) * |dx|
                in the same fixed point scale. 64 bit intermediates are used for
                the 67.5 degree limit because |dx| << 16 can exceed Int32 at
                saturated gradients; upstream's 32 bit expression overflows there,
                which we deliberately do not reproduce. }
              ay := Abs(ys) shl 15;
              tg22x := Int64(ax) * CVTOOL_TG22;
              tg67x := tg22x + (Int64(ax) shl 16);

              if ay < tg22x then
                begin
                  IsMax := (Mag[idx] > Mag[idx - 1]) and (Mag[idx] >= Mag[idx + 1]);
                end
              else if ay > tg67x then
                begin
                  IsMax := (Mag[idx] > Mag[idx - W]) and (Mag[idx] >= Mag[idx + W]);
                end
              else
                begin
                  if (xs xor ys) < 0 then
                      s := -1
                  else
                      s := 1;
                  IsMax := (Mag[idx] > Mag[idx - W - s]) and (Mag[idx] > Mag[idx + W + s]);
                end;

              if IsMax then
                begin
                  if Mag[idx] > HighI then
                    begin
                      Map[idx] := 2;
                      PushPixel(idx);
                    end
                  else
                      Map[idx] := 0;
                end
              else
                  Map[idx] := 1;
            end
          else
              Map[idx] := 1;
        end;

  { Hysteresis: expand strong edges into 8 connected weak candidates.
    Map[] border pixels are 1, so the expansion cannot leave the image and no
    explicit coordinate test is needed here. }
  while StackTop > 0 do
    begin
      Dec(StackTop);
      idx := Stack[StackTop];
      TryHysteresis(idx - W - 1);
      TryHysteresis(idx - W);
      TryHysteresis(idx - W + 1);
      TryHysteresis(idx - 1);
      TryHysteresis(idx + 1);
      TryHysteresis(idx + W - 1);
      TryHysteresis(idx + W);
      TryHysteresis(idx + W + 1);
    end;

  Dst.SetSize(W, H, False);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
        Dst.Pixel[x, y] := Map[y * W + x] = 2;
end;

procedure CannyEdgeRaster(const Src: TMRaster; const Dst: TMorphologyBinaryzation;
  const LowThreshold, HighThreshold: Double;
  const ApertureSize: Integer; const L2Gradient: Boolean; const GrayMode: TCVTOOLGrayMode); overload;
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
    CannyEdgePlane(Plane, Dst, LowThreshold, HighThreshold, ApertureSize, L2Gradient);
  finally
    DisposeObject(Plane);
  end;
end;

function CannyEdgeRaster(const Src: TMRaster;
  const LowThreshold, HighThreshold: Double;
  const ApertureSize: Integer; const L2Gradient: Boolean;
  const GrayMode: TCVTOOLGrayMode): TMorphologyBinaryzation; overload;
begin
  Result := TMorphologyBinaryzation.Create;
  CannyEdgeRaster(Src, Result, LowThreshold, HighThreshold, ApertureSize, L2Gradient, GrayMode);
end;

end.
