{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Sobel, Scharr and ksize=1 Laplacian.                 * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/deriv.cpp                               * }
{ *   getScharrKernels (line ~56), getSobelKernels (line ~87),                   * }
{ *   getDerivKernels (line ~166), Sobel (line ~414), Scharr (line ~468).        * }
{ * The separable engine that Sobel and Scharr delegate to:                      * }
{ *   modules/imgproc/src/filter.dispatch.cpp                                    * }
{ *     createSeparableLinearFilter (line ~305),                                 * }
{ *     createBitExactKernel_32S (line ~288);                                    * }
{ *   modules/imgproc/src/filter.simd.hpp                                        * }
{ *     ColumnFilter (line ~2580), Cast / FixedPtCastEx (line ~2920).            * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Kernel generation is upstream's, branch for branch. Order 0 on an axis     * }
{ *   is the binomial smoothing kernel of that axis (row ksize-1 of Pascal's     * }
{ *   triangle), order n is n successive differences of it with the sign         * }
{ *   convention of upstream. KSize 3 uses the explicit table (1,2,1 /           * }
{ *   -1,0,1 / 1,-2,1). A KSize of 1 is widened to 3 on the axes whose order     * }
{ *   is positive, so dx=1 with KSize 1 still differentiates while dy=0 uses     * }
{ *   the single tap 1. Scharr is selected by KSize <= 0 and accepts only        * }
{ *   dx+dy = 1, with smoothing 3,10,3 and derivative -1,0,1.                    * }
{ * - Laplacian exposes only the ksize=1 five-tap aperture                       * }
{ *   [0,1,0; 1,-4,1; 0,1,0], with the signed response in a label map.           * }
{ * - The filter is applied as two passes, horizontal first and vertical         * }
{ *   second, exactly like the separable engine: the horizontal pass writes an   * }
{ *   32 bit intermediate plane of the full size, the vertical pass reads it     * }
{ *   with its own border folding and produces the destination.                  * }
{ * - Borders are folded per tap and per axis with the five modes of             * }
{ *   TCVTOOLBorderMode, using CVTOOLBorderIndex from the Remap unit so the      * }
{ *   folding rules have a single implementation in the family. For              * }
{ *   bmConstant an outside tap contributes nothing, which is upstream's         * }
{ *   default border value Scalar(0).                                            * }
{ * - The anchor is the centre tap, length div 2, which is what upstream         * }
{ *   computes from Point(-1,-1).                                                * }
{ * - For 8 bit data with an integral kernel upstream does not go through        * }
{ *   floats at all: createBitExactKernel_32S accepts the kernel, the            * }
{ *   intermediate is CV_32S, and ColumnFilter stores delta as                   * }
{ *   saturate_cast<int>(delta) before the sum, then Cast<int,short>, i.e.       * }
{ *   round to nearest even and saturate. That is the path this unit models:     * }
{ *   an int32 intermediate, delta rounded to the nearest integer once, and      * }
{ *   nearest even rounding where a fractional value remains.                    * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - The integer destination plane keeps the value before the int16             * }
{ *   saturation of upstream, because a 32 bit accumulator is available here.    * }
{ *   Upstream would clamp 40000 to 32767; this unit stores 40000. The 8 bit     * }
{ *   wrapper is unaffected: it clamps the absolute value to 255, and any        * }
{ *   value that upstream clamped to +-32768 already clamps to 255 here, so      * }
{ *   the 8 bit result equals Sobel + convertScaleAbs for every aperture size.   * }
{ * - Scale and Delta are integers. Upstream takes doubles; a fractional scale   * }
{ *   makes the kernel non integral, which pushes it into the CV_32F             * }
{ *   accumulator whose last bit depends on the floating point unit, so it       * }
{ *   cannot be reproduced bit exactly on x87 and SSE2 alike. Refusing them is   * }
{ *   the only way to keep every target identical. Scale the integer result      * }
{ *   yourself if you need a fractional factor.                                  * }
{ * - A kernel whose theoretical response bound does not fit in 32 bits is       * }
{ *   refused instead of computed. The bound 255 * sum|kx| * sum|ky| * |Scale|   * }
{ *   is printed in the exception. Upstream does not check this and silently     * }
{ *   wraps its own int32 buffer for large apertures on 8 bit data.              * }
{ * - BORDER_TRANSPARENT and BORDER_ISOLATED are not modelled; a plane here has  * }
{ *   no parent image and no transparency channel.                               * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Every arithmetic step is integer: int32 intermediate, int64 accumulation,  * }
{ *   delta added as an integer. There is no floating point operation in the     * }
{ *   pixel path at all, so FPC, Delphi 32 bit (x87) and Delphi 64 bit (SSE2)    * }
{ *   must produce bit identical planes. The rounding helper is used only to     * }
{ *   document intent; with integer inputs it is never a tie.                    * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Deriv;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Remap;

type
  { Integer 1D derivative kernel, the coefficients of one axis. }
  TCVTOOLKernel = array of Integer;

{ Builds the two 1D kernels for a Sobel or Scharr derivative, exactly as
  upstream getDerivKernels does with normalize = false, so the coefficients are
  integers. KSize <= 0 selects Scharr (dx+dy must then be 1); otherwise KSize
  must be odd and at most 31 and every axis must satisfy size > order.
  Raises EArgumentException for anything upstream asserts on, because an
  invalid order or aperture is a programming error, not data. }
procedure CVTOOLDerivKernels(const DX, DY, KSize: Integer;
  out KX, KY: TCVTOOLKernel);

{ Sobel (or Scharr, with KSize <= 0) of a plane into a 32 bit integer plane.
  Dst is resized to the source size. An empty source collapses Dst to 0x0.
  Scale multiplies the response, Delta is added afterwards; both are integers
  for the reason given in the header. Border defaults to bmReflect101, which is
  upstream's BORDER_DEFAULT. }
procedure SobelPlaneTo(const Src: TRasterPlane8; const Dst: TCVTOOLLabelMap;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101);

function SobelPlane(const Src: TRasterPlane8;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101): TCVTOOLLabelMap;

{ Same filter, then the absolute value saturated to 0..255: the usual
  Sobel + convertScaleAbs pairing. Src and Dst may be the same plane, because
  the whole response is computed before the destination is written. }
procedure SobelAbsPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101);

function SobelAbsPlane(const Src: TRasterPlane8;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101): TRasterPlane8;

{ Raster wrappers. The red, green and blue channels are differentiated
  independently, like every other raster wrapper of this family, but alpha is
  copied from the source instead of being differentiated: a derivative of
  opacity carries no meaning and would punch holes into the alpha of the
  result. The plane level entry points are the way to differentiate alpha too. }
procedure SobelRasterTo(const Src, Dst: TMRaster;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101);

function SobelRaster(const Src: TMRaster;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101): TMRaster;

{ Laplacian with the OpenCV ksize=1 aperture:
    [ 0  1  0 ]
    [ 1 -4  1 ]
    [ 0  1  0 ]
  The response is signed int32; Scale and Delta are applied as integers. }
procedure LaplacianPlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLLabelMap; const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101);

function LaplacianPlane(const Src: TRasterPlane8;
  const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101): TCVTOOLLabelMap;

{ Absolute Laplacian saturated to 0..255, the usual Laplacian +
  convertScaleAbs pairing. Src and Dst may alias. }
procedure LaplacianAbsPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101);

function LaplacianAbsPlane(const Src: TRasterPlane8;
  const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode = bmReflect101): TRasterPlane8;

implementation

{ One axis of the kernel, generated the way upstream's loop does it: start from
  1, apply (ksize-order-1) binomial smoothing passes, then order difference
  passes. The array is one element longer than the kernel because the C loop
  reads one element past the last coefficient while shifting. }
function BuildDeriv1D(const Order, KSize: Integer): TCVTOOLKernel;
var
  K: array of Integer;
  I, J, OldVal, NewVal: Integer;
begin
  SetLength(K, KSize + 1);
  for I := 0 to KSize do
      K[I] := 0;
  K[0] := 1;

  if KSize = 1 then
    begin
      SetLength(Result, 1);
      Result[0] := 1;
      Exit;
    end;

  if KSize = 3 then
    begin
      SetLength(Result, 3);
      case Order of
        0:
          begin
            Result[0] := 1;
            Result[1] := 2;
            Result[2] := 1;
          end;
        1:
          begin
            Result[0] := -1;
            Result[1] := 0;
            Result[2] := 1;
          end;
        2:
          begin
            Result[0] := 1;
            Result[1] := -2;
            Result[2] := 1;
          end;
      end;
      Exit;
    end;

  for I := 1 to KSize - Order - 1 do
    begin
      OldVal := K[0];
      for J := 1 to KSize do
        begin
          NewVal := K[J] + K[J - 1];
          K[J - 1] := OldVal;
          OldVal := NewVal;
        end;
    end;

  for I := 1 to Order do
    begin
      OldVal := -K[0];
      for J := 1 to KSize do
        begin
          NewVal := K[J - 1] - K[J];
          K[J - 1] := OldVal;
          OldVal := NewVal;
        end;
    end;

  SetLength(Result, KSize);
  for I := 0 to KSize - 1 do
      Result[I] := K[I];
end;

{ Scharr kernels: order 0 gives the smoothing 3,10,3, order 1 the derivative
  -1,0,1. Upstream keeps them in a separate generator with ksize fixed to 3. }
procedure BuildScharr1D(const Order: Integer; out K: TCVTOOLKernel);
begin
  SetLength(K, 3);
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

procedure CVTOOLDerivKernels(const DX, DY, KSize: Integer;
  out KX, KY: TCVTOOLKernel);
var
  KSizeX, KSizeY: Integer;
begin
  if (DX < 0) or (DY < 0) then
      raise EArgumentException.CreateFmt(
      'Sobel/Scharr: orders must not be negative (dx=%d, dy=%d)', [DX, DY]);

  if KSize <= 0 then
    begin
      if DX + DY <> 1 then
          raise EArgumentException.CreateFmt(
          'Scharr: dx+dy must be 1 (dx=%d, dy=%d)', [DX, DY]);
      BuildScharr1D(DX, KX);
      BuildScharr1D(DY, KY);
      Exit;
    end;

  if DX + DY <= 0 then
      raise EArgumentException.Create('Sobel: dx+dy must be greater than 0');
  if (KSize mod 2 = 0) or (KSize > 31) then
      raise EArgumentException.CreateFmt(
      'Sobel: kernel size must be odd and at most 31 (given %d)', [KSize]);

  { A single tap is widened to three on the axis that differentiates. }
  KSizeX := KSize;
  if (KSizeX = 1) and (DX > 0) then
      KSizeX := 3;
  KSizeY := KSize;
  if (KSizeY = 1) and (DY > 0) then
      KSizeY := 3;

  if KSizeX <= DX then
      raise EArgumentException.CreateFmt(
      'Sobel: dx (%d) must be smaller than the kernel on that axis (%d)',
      [DX, KSizeX]);
  if KSizeY <= DY then
      raise EArgumentException.CreateFmt(
      'Sobel: dy (%d) must be smaller than the kernel on that axis (%d)',
      [DY, KSizeY]);

  KX := BuildDeriv1D(DX, KSizeX);
  KY := BuildDeriv1D(DY, KSizeY);
end;

{ True when A * B fits in Int64. Both operands are non negative. }
function TryMulInt64(const A, B: Int64; out R: Int64): Boolean;
begin
  R := 0;
  if A = 0 then
    begin
      Result := True;
      Exit;
    end;
  if B > High(Int64) div A then
    begin
      Result := False;
      Exit;
    end;
  R := A * B;
  Result := True;
end;

{ Refuses kernels that the 32 bit intermediate or the 32 bit destination cannot
  hold. Upstream would accumulate such a kernel in an int32 buffer and wrap
  silently; this library refuses and says how large the bound is. The two
  bounds are separate: the intermediate holds the horizontal response only,
  so it is bounded by 255 * sum|kx| and does not depend on the scale at all
  (scale 0 would otherwise hide a huge intermediate). }
procedure CheckResponseBound(const KX, KY: TCVTOOLKernel; const Scale: Integer);
var
  SumAbsX, SumAbsY, RowBound, Bound, ScaleAbs: Int64;
  I: Integer;
  Ok: Boolean;
  Text: string;
begin
  SumAbsX := 0;
  for I := 0 to Length(KX) - 1 do
      SumAbsX := SumAbsX + Abs(Int64(KX[I]));
  SumAbsY := 0;
  for I := 0 to Length(KY) - 1 do
      SumAbsY := SumAbsY + Abs(Int64(KY[I]));

  Ok := TryMulInt64(255, SumAbsX, RowBound) and (RowBound <= High(Integer));
  if not Ok then
      raise EArgumentException.CreateFmt(
        'Sobel/Scharr: the horizontal response bound 255 * sum|kx| is %d, ' +
        'which does not fit in the 32 bit intermediate plane; use a smaller ' +
        'aperture', [RowBound]);

  ScaleAbs := Abs(Int64(Scale));
  Ok := TryMulInt64(255, SumAbsX, Bound);
  if Ok then
      Ok := TryMulInt64(Bound, SumAbsY, Bound);
  if Ok then
      Ok := TryMulInt64(Bound, ScaleAbs, Bound);
  if Ok then
      Ok := Bound <= High(Integer);

  if not Ok then
    begin
      Ok := TryMulInt64(255, SumAbsX, Bound);
      if Ok then
          Ok := TryMulInt64(Bound, SumAbsY, Bound);
      if Ok then
          Text := IntToStr(Bound) + ' * |scale| ' + IntToStr(ScaleAbs)
      else
          Text := 'more than 2^63';
      raise EArgumentException.CreateFmt(
        'Sobel/Scharr: the response bound 255 * sum|kx| * sum|ky| * |scale| ' +
        'does not fit in a 32 bit integer (%s); use a smaller aperture or ' +
        'a smaller scale', [Text]);
    end;
end;

function ClampToInt32(const Value: Int64): Integer;
begin
  if Value > High(Integer) then
      Result := High(Integer)
  else if Value < Low(Integer) then
      Result := Low(Integer)
  else
      Result := Integer(Value);
end;

{ The two pass core. The arguments are already validated by SobelPlaneTo. }
procedure SobelCore(const Src: TRasterPlane8; const Dst: TCVTOOLLabelMap;
  const KX, KY: TCVTOOLKernel; const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode);
var
  W, H, KXLen, KYLen, AX, AY, X, Y, I, Idx, RowBase: Integer;
  Row: PByte;
  RowBuf: array of Integer;
  Sum: Int64;
  Value: Int64;
begin
  W := Src.Width;
  H := Src.Height;
  KXLen := Length(KX);
  KYLen := Length(KY);
  AX := KXLen div 2;
  AY := KYLen div 2;

  SetLength(RowBuf, W * H);

  { Pass one: horizontal, with the border folded on the source rows. }
  for Y := 0 to H - 1 do
    begin
      Row := Src.ScanLine[Y];
      RowBase := Y * W;
      for X := 0 to W - 1 do
        begin
          Sum := 0;
          for I := 0 to KXLen - 1 do
            begin
              Idx := CVTOOLBorderIndex(Int64(X) + I - AX, W, Border);
              if Idx >= 0 then
                  Sum := Sum + Int64(KX[I]) * Row[Idx];
            end;
          RowBuf[RowBase + X] := Integer(Sum);
        end;
    end;

  { Pass two: vertical, folding the intermediate plane on its own axis. }
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        Sum := 0;
        for I := 0 to KYLen - 1 do
          begin
            Idx := CVTOOLBorderIndex(Int64(Y) + I - AY, H, Border);
            if Idx >= 0 then
                Sum := Sum + Int64(KY[I]) * RowBuf[Idx * W + X];
          end;
        Value := Sum * Scale + Delta;
        Dst.Labels[X, Y] := ClampToInt32(Value);
      end;
end;

procedure SobelPlaneTo(const Src: TRasterPlane8; const Dst: TCVTOOLLabelMap;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode);
var
  KX, KY: TCVTOOLKernel;
begin
  if Dst = nil then
      Exit;

  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0);
      Exit;
    end;

  CVTOOLDerivKernels(DX, DY, KSize, KX, KY);
  CheckResponseBound(KX, KY, Scale);

  Dst.SetSize(Src.Width, Src.Height);
  SobelCore(Src, Dst, KX, KY, Scale, Delta, Border);
end;

function SobelPlane(const Src: TRasterPlane8;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode): TCVTOOLLabelMap;
begin
  Result := TCVTOOLLabelMap.Create;
  try
    SobelPlaneTo(Src, Result, DX, DY, KSize, Scale, Delta, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure SobelAbsPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode);
var
  Map: TCVTOOLLabelMap;
  X, Y: Integer;
  Value: Int64;
begin
  if Dst = nil then
      Exit;

  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  Map := TCVTOOLLabelMap.Create;
  try
    { The response is complete before Dst is touched, so Src = Dst is safe. }
    SobelPlaneTo(Src, Map, DX, DY, KSize, Scale, Delta, Border);
    Dst.SetSize(Map.Width, Map.Height, 0);
    for Y := 0 to Map.Height - 1 do
      for X := 0 to Map.Width - 1 do
        begin
          Value := Map.Labels[X, Y];
          if Value < 0 then
              Value := -Value;
          if Value > 255 then
              Value := 255;
          Dst.Pixel[X, Y] := Byte(Value);
        end;
  finally
    DisposeObject(Map);
  end;
end;

function SobelAbsPlane(const Src: TRasterPlane8;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    SobelAbsPlaneTo(Src, Result, DX, DY, KSize, Scale, Delta, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure LaplacianPlaneTo(const Src: TRasterPlane8;
  const Dst: TCVTOOLLabelMap; const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode);
var
  X, Y: Integer;
  Center, Up, Down, Left, Right, Sum: Integer;
begin
  if Dst = nil then
      Exit;
  if (Src = nil) or Src.IsEmpty then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  Dst.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Center := CVTOOLBorderTap(Src, X, Y, Border, 0);
        Up := CVTOOLBorderTap(Src, X, Y - 1, Border, 0);
        Down := CVTOOLBorderTap(Src, X, Y + 1, Border, 0);
        Left := CVTOOLBorderTap(Src, X - 1, Y, Border, 0);
        Right := CVTOOLBorderTap(Src, X + 1, Y, Border, 0);
        Sum := Up + Down + Left + Right - 4 * Center;
        Dst.Labels[X, Y] := Sum * Scale + Delta;
      end;
end;

function LaplacianPlane(const Src: TRasterPlane8;
  const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode): TCVTOOLLabelMap;
begin
  Result := TCVTOOLLabelMap.Create;
  try
    LaplacianPlaneTo(Src, Result, Scale, Delta, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure LaplacianAbsPlaneTo(const Src: TRasterPlane8; const Dst: TRasterPlane8;
  const Scale, Delta: Integer; const Border: TCVTOOLBorderMode);
var
  L: TCVTOOLLabelMap;
  X, Y, V, AbsV: Integer;
begin
  if Dst = nil then
      Exit;
  L := LaplacianPlane(Src, Scale, Delta, Border);
  try
    if L.IsEmpty then
      begin
        Dst.SetSize(0, 0, 0);
        Exit;
      end;
    if Dst <> Src then
        Dst.SetSize(L.Width, L.Height, 0);
    for Y := 0 to L.Height - 1 do
      for X := 0 to L.Width - 1 do
        begin
          V := L.Labels[X, Y];
          if V < 0 then
              AbsV := -V
          else
              AbsV := V;
          if AbsV > 255 then
              AbsV := 255;
          Dst.Pixel[X, Y] := Byte(AbsV);
        end;
  finally
    DisposeObject(L);
  end;
end;

function LaplacianAbsPlane(const Src: TRasterPlane8;
  const Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    LaplacianAbsPlaneTo(Src, Result, Scale, Delta, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure SobelRasterTo(const Src, Dst: TMRaster;
  const DX, DY, KSize, Scale, Delta: Integer;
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
    { Alpha is read into a plane before the destination is resized, so
      Src = Dst cannot lose it. }
    SrcPlane.BuildFromChannel(Src, mpA);
    PlaneA.Assign(SrcPlane);
    SrcPlane.BuildFromChannel(Src, mpR);
    SobelAbsPlaneTo(SrcPlane, PlaneR, DX, DY, KSize, Scale, Delta, Border);
    SrcPlane.BuildFromChannel(Src, mpG);
    SobelAbsPlaneTo(SrcPlane, PlaneG, DX, DY, KSize, Scale, Delta, Border);
    SrcPlane.BuildFromChannel(Src, mpB);
    SobelAbsPlaneTo(SrcPlane, PlaneB, DX, DY, KSize, Scale, Delta, Border);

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

function SobelRaster(const Src: TMRaster;
  const DX, DY, KSize, Scale, Delta: Integer;
  const Border: TCVTOOLBorderMode): TMRaster;
begin
  Result := TMRaster.Create;
  try
    SobelRasterTo(Src, Result, DX, DY, KSize, Scale, Delta, Border);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
