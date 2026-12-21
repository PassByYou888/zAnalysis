{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : image resize (ported from upstream).                 * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/resize.cpp (resizeNN, resizeGeneric_,   * }
{ * computeResizeAreaTab, resizeAreaFast_) and interpolateCubic from the same    * }
{ * file.                                                                        * }
{ *                                                                              * }
{ * Supported methods                                                            * }
{ *   - rmNearest : one tap at Floor(d * src / dst), clamped.                    * }
{ *   - rmLinear  : two taps per axis; the source coordinate is the half pixel   * }
{ *                 mapping s = (d + 0.5) * scale - 0.5, so no pixel centre      * }
{ *                 drift is introduced when scaling up.                         * }
{ *   - rmCubic   : four taps per axis with the Keys kernel and A = -0.75,       * }
{ *                 which is the coefficient set the upstream code uses.         * }
{ *   - rmArea    : exact overlap averaging when both axes shrink (an integer    * }
{ *                 factor reduces to a plain block mean); otherwise the         * }
{ *                 upstream two tap emulation, which degenerates to pixel       * }
{ *                 replication for integer upscaling.                           * }
{ *                                                                              * }
{ * Faithfulness notes                                                           * }
{ *   - Borders use replicate semantics for every method: each tap index is      * }
{ *     clamped into the image. For linear and area this is bit identical to     * }
{ *     upstream, which clamps the base index and zeroes the fraction at the     * }
{ *     border. For cubic the upstream generic path instead wraps the out of     * }
{ *     range taps around the row (while (sxj < 0) sxj += cn; while (sxj >=      * }
{ *     swidth) sxj -= cn;). Clamping is used here on purpose: wrapping copies   * }
{ *     opposite edge pixels into a cubic lobe and leaves a visible seam.        * }
{ *   - Weights are accumulated in Double and rounded once per output pixel with * }
{ *     banker's rounding (Delphi/FPC Round), which is what cvRound does. The    * }
{ *     upstream 8 bit paths use 11 bit fixed point with round half up, so the   * }
{ *     two can differ by one at exact .5 boundaries only.                       * }
{ *   - Upstream reroutes INTER_LINEAR to the area fast path when the scale is   * }
{ *     exactly 2 on both axes. That aliasing is not reproduced here; linear     * }
{ *     always stays bilinear.                                                   * }
{ *   - rmArea uses Round(sum / area) for the integer fast path, matching the    * }
{ *     upstream scalar path. Upstream's 2x2 SIMD kernel rounds half up instead, * }
{ *     an internal inconsistency that is not reproduced.                        * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Resize;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLResizeMethod = (rmNearest, rmLinear, rmArea, rmCubic);

  { Local array types: the same names are declared by the connected components
    unit, and two identically named types in two used units would be ambiguous
    for any third unit that uses both. }
  TCVTOOLResizeIntArray = array of Integer;
  TCVTOOLResizeDoubleArray = array of Double;

  { Sampling plan for one axis.
      For destination index i the contributing source indices are
        Starts[i] .. Starts[i] + Counts[i] - 1
      (unclamped for linear/cubic, already inside the image for area) and their
      weights are
        Weights[Offsets[i] .. Offsets[i] + Counts[i] - 1]. }
  TCVTOOLResizeAxis = record
    Starts: TCVTOOLResizeIntArray;
    Counts: TCVTOOLResizeIntArray;
    Offsets: TCVTOOLResizeIntArray;
    Weights: TCVTOOLResizeDoubleArray;
  end;

  { Resamples Src into Dst (resized to DstWidth x DstHeight). An empty source or
    a non positive destination size clears Dst. }
procedure ResizePlaneTo(const Src, Dst: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod = rmLinear);

function ResizePlane(const Src: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod = rmLinear): TRasterPlane8;

{ Every channel, alpha included, is resampled with the same method; that is what
  upstream does for a four channel image and it keeps the alpha coverage of a
  semi transparent image consistent with its colour. }
procedure ResizeRaster(const Src: TMRaster; const Dst: TMRaster;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod = rmLinear); overload;

function ResizeRaster(const Src: TMRaster;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod = rmLinear): TMRaster; overload;

{ Helper exposed for tests and for callers that build their own sampling plans.
  Builds the plan for one axis only; AreaOverlap must be True when the whole
  operation qualifies for exact area averaging. }
procedure CVTOOLBuildResizeAxis(const SrcN, DstN: Integer;
  const Method: TCVTOOLResizeMethod; const AreaOverlap: Boolean;
  out Axis: TCVTOOLResizeAxis);

implementation

const
  { Keys cubic coefficient, identical to interpolateCubic in the upstream file. }
  CVTOOL_CUBIC_A = -0.75;
  { Smallest difference treated as a real overlap; see computeResizeAreaTab. }
  CVTOOL_AREA_EPS = 1e-3;

function ClampIndex(const Value, MaxIndex: Integer): Integer; inline;
begin
  if Value < 0 then
    Result := 0
  else if Value > MaxIndex then
    Result := MaxIndex
  else
    Result := Value;
end;

{ Coefficients of the four cubic taps for a fraction F in [0, 1). The taps
  apply to pixels base-1, base, base+1, base+2 in that order. }
procedure CVTOCubicCoeffs(const F: Double; out C0, C1, C2, C3: Double);
const
  A = CVTOOL_CUBIC_A;
begin
  C0 := ((A * (F + 1) - 5 * A) * (F + 1) + 8 * A) * (F + 1) - 4 * A;
  C1 := ((A + 2) * F - (A + 3)) * F * F + 1;
  C2 := ((A + 2) * (1 - F) - (A + 3)) * (1 - F) * (1 - F) + 1;
  C3 := 1 - C0 - C1 - C2;
end;

procedure AxisNearest(const SrcN, DstN: Integer; out A: TCVTOOLResizeAxis);
var
  d, S: Integer;
begin
  A.Starts := nil;
  A.Counts := nil;
  A.Offsets := nil;
  A.Weights := nil;
  SetLength(A.Starts, DstN);
  SetLength(A.Counts, DstN);
  SetLength(A.Offsets, DstN);
  SetLength(A.Weights, DstN);

  for d := 0 to DstN - 1 do
    begin
      { Exact rational floor. Upstream computes Floor(d * (src / dst)) in double;
        the integer form cannot land on the wrong side of an integer boundary. }
      S := Integer((Int64(d) * SrcN) div DstN);
      if S > SrcN - 1 then
        S := SrcN - 1;
      A.Starts[d] := S;
      A.Counts[d] := 1;
      A.Offsets[d] := d;
      A.Weights[d] := 1.0;
    end;
end;

procedure AxisLinear(const SrcN, DstN: Integer; out A: TCVTOOLResizeAxis);
var
  d, Base: Integer;
  S, F: Double;
  Scale: Double;
begin
  A.Starts := nil;
  A.Counts := nil;
  A.Offsets := nil;
  A.Weights := nil;
  SetLength(A.Starts, DstN);
  SetLength(A.Counts, DstN);
  SetLength(A.Offsets, DstN);
  SetLength(A.Weights, DstN * 2);

  Scale := SrcN / DstN;
  for d := 0 to DstN - 1 do
    begin
      S := (d + 0.5) * Scale - 0.5;
      Base := Integer(Floor(S));
      F := S - Base;
      A.Starts[d] := Base;
      A.Counts[d] := 2;
      A.Offsets[d] := d * 2;
      A.Weights[d * 2] := 1 - F;
      A.Weights[d * 2 + 1] := F;
    end;
end;

procedure AxisCubic(const SrcN, DstN: Integer; out A: TCVTOOLResizeAxis);
var
  d, Base: Integer;
  S, F, C0, C1, C2, C3: Double;
  Scale: Double;
begin
  A.Starts := nil;
  A.Counts := nil;
  A.Offsets := nil;
  A.Weights := nil;
  SetLength(A.Starts, DstN);
  SetLength(A.Counts, DstN);
  SetLength(A.Offsets, DstN);
  SetLength(A.Weights, DstN * 4);

  Scale := SrcN / DstN;
  for d := 0 to DstN - 1 do
    begin
      S := (d + 0.5) * Scale - 0.5;
      Base := Integer(Floor(S));
      F := S - Base;
      CVTOCubicCoeffs(F, C0, C1, C2, C3);
      A.Starts[d] := Base - 1;
      A.Counts[d] := 4;
      A.Offsets[d] := d * 4;
      A.Weights[d * 4] := C0;
      A.Weights[d * 4 + 1] := C1;
      A.Weights[d * 4 + 2] := C2;
      A.Weights[d * 4 + 3] := C3;
    end;
end;

{ Exact overlap weights for one destination index. Returns the tap count and
  fills TapIndex / TapWeight. Mirrors computeResizeAreaTab line by line. }
function AreaTapsOf(const SrcN, DstN, D: Integer;
  const Scale: Double; var TapIndex: TCVTOOLResizeIntArray;
  var TapWeight: TCVTOOLResizeDoubleArray): Integer;
var
  Fsx1, Fsx2, Cell, A: Double;
  Sx, Sx1, Sx2, N: Integer;
begin
  Fsx1 := D * Scale;
  Fsx2 := Fsx1 + Scale;
  Cell := Min(Scale, SrcN - Fsx1);

  Sx1 := Integer(Ceil(Fsx1));
  Sx2 := Integer(Floor(Fsx2));
  if Sx2 > SrcN - 1 then
    Sx2 := SrcN - 1;
  if Sx1 > Sx2 then
    Sx1 := Sx2;

  N := 0;
  if Sx1 - Fsx1 > CVTOOL_AREA_EPS then
    begin
      TapIndex[N] := Sx1 - 1;
      TapWeight[N] := (Sx1 - Fsx1) / Cell;
      Inc(N);
    end;

  Sx := Sx1;
  while Sx < Sx2 do
    begin
      TapIndex[N] := Sx;
      TapWeight[N] := 1.0 / Cell;
      Inc(N);
      Inc(Sx);
    end;

  if Fsx2 - Sx2 > CVTOOL_AREA_EPS then
    begin
      A := Min(Min(Fsx2 - Sx2, 1.0), Cell);
      TapIndex[N] := Sx2;
      TapWeight[N] := A / Cell;
      Inc(N);
    end;

  if N = 0 then
    begin
      { Degenerate case (can only happen for a zero width cell): keep one tap so
        that the caller never has to special case an empty plan. }
      TapIndex[0] := Sx1;
      TapWeight[0] := 1.0;
      N := 1;
    end;

  Result := N;
end;

procedure AxisAreaOverlap(const SrcN, DstN: Integer; out A: TCVTOOLResizeAxis);
var
  d, N, K, Total: Integer;
  Scale: Double;
  TmpIndex: TCVTOOLResizeIntArray;
  TmpWeight: TCVTOOLResizeDoubleArray;
begin
  A.Starts := nil;
  A.Counts := nil;
  A.Offsets := nil;
  A.Weights := nil;
  SetLength(A.Starts, DstN);
  SetLength(A.Counts, DstN);
  SetLength(A.Offsets, DstN);

  SetLength(TmpIndex, SrcN + 2);
  SetLength(TmpWeight, SrcN + 2);

  Scale := SrcN / DstN;

  { First pass sizes the weight buffer exactly, second pass fills it. Both
    passes call AreaTapsOf, so the weights cannot disagree with the counts. }
  Total := 0;
  for d := 0 to DstN - 1 do
    begin
      N := AreaTapsOf(SrcN, DstN, d, Scale, TmpIndex, TmpWeight);
      A.Starts[d] := TmpIndex[0];
      A.Counts[d] := N;
      A.Offsets[d] := Total;
      Inc(Total, N);
    end;

  SetLength(A.Weights, Total);
  for d := 0 to DstN - 1 do
    begin
      N := AreaTapsOf(SrcN, DstN, d, Scale, TmpIndex, TmpWeight);
      for K := 0 to N - 1 do
        A.Weights[A.Offsets[d] + K] := TmpWeight[K];
    end;
end;

{ Upstream emulation for area when at least one axis grows: sx = Floor(d*scale)
  and the fraction is measured from the right edge of the destination cell. }
procedure AxisAreaTwoTap(const SrcN, DstN: Integer; out A: TCVTOOLResizeAxis);
var
  d, Sx: Integer;
  Scale, InvScale, Fx: Double;
begin
  A.Starts := nil;
  A.Counts := nil;
  A.Offsets := nil;
  A.Weights := nil;
  SetLength(A.Starts, DstN);
  SetLength(A.Counts, DstN);
  SetLength(A.Offsets, DstN);
  SetLength(A.Weights, DstN * 2);

  Scale := SrcN / DstN;
  InvScale := DstN / SrcN;
  for d := 0 to DstN - 1 do
    begin
      Sx := Integer(Floor(d * Scale));
      if Sx > SrcN - 1 then
        Sx := SrcN - 1;
      Fx := (d + 1) - (Sx + 1) * InvScale;
      if Fx <= 0 then
        Fx := 0
      else
        Fx := Fx - Floor(Fx);
      A.Starts[d] := Sx;
      A.Counts[d] := 2;
      A.Offsets[d] := d * 2;
      A.Weights[d * 2] := 1 - Fx;
      A.Weights[d * 2 + 1] := Fx;
    end;
end;

procedure CVTOOLBuildResizeAxis(const SrcN, DstN: Integer;
  const Method: TCVTOOLResizeMethod; const AreaOverlap: Boolean;
  out Axis: TCVTOOLResizeAxis);
begin
  Axis.Starts := nil;
  Axis.Counts := nil;
  Axis.Offsets := nil;
  Axis.Weights := nil;

  if (SrcN <= 0) or (DstN <= 0) then
    Exit;

  case Method of
    rmNearest:
      AxisNearest(SrcN, DstN, Axis);
    rmLinear:
      AxisLinear(SrcN, DstN, Axis);
    rmCubic:
      AxisCubic(SrcN, DstN, Axis);
    rmArea:
      if AreaOverlap then
        AxisAreaOverlap(SrcN, DstN, Axis)
      else
        AxisAreaTwoTap(SrcN, DstN, Axis);
  else
    AxisLinear(SrcN, DstN, Axis);
  end;
end;

procedure ResizePlaneTo(const Src, Dst: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod);
var
  AxisX, AxisY: TCVTOOLResizeAxis;
  RowBuf: TCVTOOLResizeDoubleArray;
  AreaOverlap: Boolean;
  SrcW, SrcH, DstW, DstH: Integer;
  X, Y, Xd, Yd, K, Cnt, Ofs, First, Idx, RowCount: Integer;
  Sum, W: Double;
  SumImage: Int64;
  SrcRow: PByte;
  DstRow: PByte;
begin
  if Dst = nil then
    Exit;

  SrcW := 0;
  SrcH := 0;
  if Src <> nil then
    begin
      SrcW := Src.Width;
      SrcH := Src.Height;
    end;

  DstW := DstWidth;
  DstH := DstHeight;
  if DstW < 0 then
    DstW := 0;
  if DstH < 0 then
    DstH := 0;

  if (SrcW <= 0) or (SrcH <= 0) then
    begin
      { An empty source cannot produce a non empty result; a zero sized
        destination is the only honest answer. }
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if (DstW <= 0) or (DstH <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  { Exact area averaging needs both axes to shrink; upstream falls back to its
    two tap emulation otherwise. }
  AreaOverlap := (Method = rmArea) and (SrcW >= DstW) and (SrcH >= DstH);

  AxisX.Starts := nil;
  AxisX.Counts := nil;
  AxisX.Offsets := nil;
  AxisX.Weights := nil;
  AxisY.Starts := nil;
  AxisY.Counts := nil;
  AxisY.Offsets := nil;
  AxisY.Weights := nil;
  CVTOOLBuildResizeAxis(SrcW, DstW, Method, AreaOverlap, AxisX);
  CVTOOLBuildResizeAxis(SrcH, DstH, Method, AreaOverlap, AxisY);

  Dst.SetSize(DstW, DstH, 0);

  SumImage := Int64(DstW) * SrcH;
  if SumImage > High(Integer) then
    raise EOutOfMemory.CreateFmt('resize intermediate needs %d doubles', [SumImage]);
  SetLength(RowBuf, Integer(SumImage));

  { Pass one: horizontal, every source row resampled to destination width. }
  RowCount := 0;
  for Y := 0 to SrcH - 1 do
    begin
      SrcRow := Src.ScanLine[Y];
      for Xd := 0 to DstW - 1 do
        begin
          Cnt := AxisX.Counts[Xd];
          Ofs := AxisX.Offsets[Xd];
          First := AxisX.Starts[Xd];
          Sum := 0;
          for K := 0 to Cnt - 1 do
            begin
              Idx := ClampIndex(First + K, SrcW - 1);
              W := AxisX.Weights[Ofs + K];
              if W <> 0 then
                Sum := Sum + W * SrcRow[Idx];
            end;
          RowBuf[RowCount + Xd] := Sum;
        end;
      Inc(RowCount, DstW);
    end;

  { Pass two: vertical, then clamp and round once per output pixel. }
  for Yd := 0 to DstH - 1 do
    begin
      Cnt := AxisY.Counts[Yd];
      Ofs := AxisY.Offsets[Yd];
      First := AxisY.Starts[Yd];
      DstRow := Dst.ScanLine[Yd];
      for Xd := 0 to DstW - 1 do
        begin
          Sum := 0;
          for K := 0 to Cnt - 1 do
            begin
              Idx := ClampIndex(First + K, SrcH - 1);
              W := AxisY.Weights[Ofs + K];
              if W <> 0 then
                Sum := Sum + W * RowBuf[Idx * DstW + Xd];
            end;
          if Sum <= 0 then
            DstRow[Xd] := 0
          else if Sum >= 255 then
            DstRow[Xd] := 255
          else
            DstRow[Xd] := Byte(Round(Sum));
        end;
    end;
end;

function ResizePlane(const Src: TRasterPlane8;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    ResizePlaneTo(Src, Result, DstWidth, DstHeight, Method);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure ResizeRaster(const Src: TMRaster; const Dst: TMRaster;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  X, Y: Integer;
begin
  if Dst = nil then
    Exit;

  { Same rule as the plane version: an empty source or a non positive target
    axis collapses the whole destination to 0x0. Keeping one valid axis would
    hand callers a half sized raster that no later read can be trusted on. }
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (DstWidth <= 0) or (DstHeight <= 0) then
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
    ResizePlaneTo(SrcPlane, PlaneR, DstWidth, DstHeight, Method);
    SrcPlane.BuildFromChannel(Src, mpG);
    ResizePlaneTo(SrcPlane, PlaneG, DstWidth, DstHeight, Method);
    SrcPlane.BuildFromChannel(Src, mpB);
    ResizePlaneTo(SrcPlane, PlaneB, DstWidth, DstHeight, Method);
    SrcPlane.BuildFromChannel(Src, mpA);
    ResizePlaneTo(SrcPlane, PlaneA, DstWidth, DstHeight, Method);

    Dst.SetSize(DstWidth, DstHeight, RColor(0, 0, 0, 0));
    { Per channel resampling cannot be recombined through raw scanline pointers
      portably: Delphi only permits indexing a PByte when POINTERMATH is enabled,
      while FPC rejects P^[i] on a pointer to a scalar. The default Pixel
      property of TRasterPlane8 is used instead, which behaves identically on
      both compilers and keeps this unit platform neutral. }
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

function ResizeRaster(const Src: TMRaster;
  const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLResizeMethod): TMRaster;
begin
  Result := TMRaster.Create;
  try
    ResizeRaster(Src, Result, DstWidth, DstHeight, Method);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
