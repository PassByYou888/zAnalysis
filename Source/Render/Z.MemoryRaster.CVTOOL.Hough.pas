{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Hough circles and polar/probabilistic lines.         * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/hough.cpp                               * }
{ * HoughLinesStandard (line ~120), HoughLinesProbabilistic (line ~476),         * }
{ * HoughCirclesAccumInvoker (line ~1120),                                       * }
{ * HoughCirclesFindCentersInvoker (line ~1252), GetCircleCenters (line ~1329),  * }
{ * RemoveOverlaps (line ~1364), HoughCircleEstimateRadiusInvoker (line ~1393),  * }
{ * HoughCirclesGradient (line ~1635), public HoughCircles (line ~2254).         * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * The raster library ships THoughLineProcessor, which finds straight lines.    * }
{ * Nothing in CVTOOL detects circles, and circle finding is the usual next      * }
{ * step for gauges, wells, cells and industrial inspection. This unit adds      * }
{ * OpenCV-compatible circles plus the standard polar HoughLines accumulator,    * }
{ * so both can share the CVTOOL plane pipeline.                                 * }
{ *                                                                              * }
{ * Pipeline reproduced                                                          * }
{ * 1. dx and dy are Sobel responses of the plane, scale 1, delta 0, with        * }
{ * BORDER_REPLICATE, exactly the two calls HoughCirclesGradient makes.          * }
{ * 2. Edges come from the gradient pair with the non maximum suppression and    * }
{ * the 8 connected hysteresis of Canny, L1 norm, thresholds                     * }
{ * low = max(1, round(param1) div 2) and high = round(param1).                  * }
{ * 3. Every edge pixel with a non zero gradient and magnitude at least one      * }
{ * votes for centres along both gradient directions, from minRadius to          * }
{ * maxRadius, at a resolution of 1/dp: the direction and the pixel origin       * }
{ * are both quantised to 1/1024, the centre is floor(x1 / 1024), and a vote     * }
{ * outside the accumulator is dropped together with the rest of its ray.        * }
{ * 4. Centre candidates are interior accumulator cells above param2 that are    * }
{ * strictly larger than the left and the upper neighbour and at least as        * }
{ * large as the right and the lower one.                                        * }
{ * 5. For every candidate the radius is estimated from the edge points within   * }
{ * minRadius..maxRadius: their distances are histogrammed in bins of            * }
{ * dp/10, and a running window of ten bins picks the radius with the best       * }
{ * support, weighted by radius. Candidates whose best support does not          * }
{ * exceed param2 are dropped.                                                   * }
{ * 6. Survivors are sorted by support, reduced by minDist (the best supported   * }
{ * survives), and truncated to maxCircles.                                      * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - The gradients here are the int32 planes of this family                     * }
{ * (TCVTOOLLabelMap); upstream uses CV_16S and therefore saturates at 32767.    * }
{ * For apertures 3 and 5 the 8 bit source cannot reach that bound, so only      * }
{ * aperture 7 can differ, and there the wider intermediate is the more          * }
{ * accurate choice. This is the same deviation already documented by Deriv.     * }
{ * - Coordinates, direction and radius are computed in double and rounded       * }
{ * with an explicit ties to even rule (cvRound on SSE2). The accumulator is     * }
{ * identical to upstream for dp 1 and for any integer dp, and can differ only   * }
{ * by one cell where a 1/1024 coordinate lands exactly on a half.               * }
{ * - Sorting is deterministic: equal supports are ordered by cell index for     * }
{ * centres, and by X, Y, radius for circles. Upstream leaves those orders to    * }
{ * std::sort and to the thread count.                                           * }
{ * - nBins is forced to at least one. Upstream would allocate a zero length     * }
{ * buffer and read it when MaxRadius - MinRadius is smaller than dp/20, which   * }
{ * is a crash rather than a result.                                             * }
{ * - Only HOUGH_GRADIENT is ported, not HOUGH_GRADIENT_ALT. The ALT method is   * }
{ * a different algorithm with its own arc tracing, angular coverage mask and    * }
{ * cosine parameter, and it is out of scope for this batch.                     * }
{ * - MaxRadius < 0 selects the upstream centresOnly mode: the result carries    * }
{ * the centre and zero radius, and Accumulator holds the accumulator cell.      * }
{ * - The result type is a record with double X, Y, Radius and an integer        * }
{ * Accumulator instead of Vec3f/Vec4f. A plane API has no Mat type to carry.    * }
{ * - HoughLinesP visits points in reverse scan order instead of upstream's      * }
{ * fixed seed RNG, and breaks equal accumulator peaks by the longest masked     * }
{ * run. The result is deterministic, but overlapping segment selection can      * }
{ * differ from OpenCV.                                                          * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Sobel, thresholds, accumulator cells, centre tests and bin counts are      * }
{ * integers. The only floating point stage is the direction quantisation, the   * }
{ * radius histogram distances and the reported radius, all evaluated in         * }
{ * double with every intermediate stored back into a double variable. FPC,      * }
{ * Delphi 32 bit and Delphi 64 bit agree on the tested corpus.                  * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Hough;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Deriv;

type
  { One detected circle. Accumulator is the support count of the centre or of
    the radius, depending on the mode. }
  TCVTOOLCircle = record
    X, Y, Radius: Double;
    Accumulator: Integer;
  end;

  TCVTOOLCircleArray = array of TCVTOOLCircle;

const
  { Exact pi for the standard angle table and its duplicate-pi drop rule. }
  CVTOOLHoughPi = 3.1415926535897932384626433832795;

type
  { One line in normal form: X*cos(Theta) + Y*sin(Theta) = Rho. }
  TCVTOOLLinePolar = record
    Rho: Double;
    Theta: Double;
    Accumulator: Integer;
  end;

  TCVTOOLLinePolarArray = array of TCVTOOLLinePolar;

  { One probabilistic Hough segment, in OpenCV's x1/y1/x2/y2 order. }
  TCVTOOLLineSegment = record
    X1, Y1, X2, Y2: Integer;
  end;

  TCVTOOLLineSegmentArray = array of TCVTOOLLineSegment;

{ HOUGH_GRADIENT circle detection on one 8 bit plane.
  DP and MinDist are the usual OpenCV parameters; Param1 is the Canny high
  threshold, Param2 the accumulator and radius support threshold (must be
  positive). MinRadius and MaxRadius bound the radius; MaxRadius < 0 returns
  centres only, MaxRadius <= MinRadius is widened to MinRadius + 2 like
  upstream, and MaxRadius <= 0 (but not negative) means max(width, height).
  MaxCircles < 0 means unlimited. KernelSize must be 3, 5 or 7, or -1 for the
  default 3. The result is sorted by support, best first. }
function HoughCirclesPlane(const Src: TRasterPlane8; const DP, MinDist,
  Param1, Param2: Double; const MinRadius, MaxRadius, MaxCircles,
  KernelSize: Integer): TCVTOOLCircleArray;

{ Standard Hough line transform, the single-scale cv::HoughLines path. The
  source is used directly as a binary image (any non-zero pixel votes). Rho and
  Theta are the accumulator resolutions in pixels and radians; Threshold is the
  exclusive local-maximum support floor. MaxLines < 0 means unlimited.
  MinTheta/MaxTheta bound the angle table and must be strictly increasing.
  Lines are sorted by accumulator support, with ties kept in scan order. }
function HoughLinesPlane(const Src: TRasterPlane8;
  const Rho, Theta: Double; const Threshold, MaxLines: Integer;
  const MinTheta, MaxTheta: Double): TCVTOOLLinePolarArray;

{ Raster wrapper for HoughLinesPlane: the source is converted to grey first. }
function HoughLinesRaster(const Src: TMRaster;
  const Rho, Theta: Double; const Threshold, MaxLines: Integer;
  const MinTheta, MaxTheta: Double;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLLinePolarArray;

{ Probabilistic Hough line segments, the cv::HoughLinesP path. The source is
  used directly as a binary image; MinLineLength and MaxLineGap have their
  OpenCV meanings. MaxLines < 0 is unlimited. Points are visited in reverse
  scan order rather than upstream's fixed-seed RNG; equal accumulator peaks are
  broken by the longest masked run. The segment list is deterministic but can
  differ from OpenCV in which overlapping segments are selected. }
function HoughLinesPPlane(const Src: TRasterPlane8;
  const Rho, Theta: Double; const Threshold, MinLineLength,
  MaxLineGap, MaxLines: Integer): TCVTOOLLineSegmentArray;

{ Raster wrapper for HoughLinesPPlane: the source is converted to grey first. }
function HoughLinesPRaster(const Src: TMRaster;
  const Rho, Theta: Double; const Threshold, MinLineLength,
  MaxLineGap, MaxLines: Integer;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLLineSegmentArray;

{ Raster wrapper: the source is converted to grey with the given mode. }
function HoughCirclesRaster(const Src: TMRaster; const DP, MinDist,
  Param1, Param2: Double; const MinRadius, MaxRadius, MaxCircles,
  KernelSize: Integer; const GrayMode: TCVTOOLGrayMode): TCVTOOLCircleArray;

implementation

type
  TIntArray = array of Integer;
  TByteArray = array of Byte;
  THoughInt64Array = array of Int64;
  THoughFloatArray = array of Double;
  THoughPointArray = array of TPoint;

const
  AccumShift = 10;
  AccumScale = 1 shl AccumShift;
  { 2^15 * tan(22.5 deg), the constant canny.cpp uses. }
  Tg22 = 13573;

{ cvRound: nearest integer, ties to even, for values in the range where the
  integer part still fits. }
function RoundHalfEvenD(const V: Double): Int64;
var
  Base: Int64;
  F: Double;
  Neg: Boolean;
begin
  Neg := V < 0;
  F := Abs(V);
  Base := Trunc(F);
  F := F - Base;
  if F > 0.5 then
      Inc(Base)
  else if F = 0.5 then
    if Odd(Base) then
        Inc(Base);
  if Neg then
      Result := -Base
  else
      Result := Base;
end;

{ computeNumangle: the last angle is dropped when the range is exactly pi,
  so a line is not detected twice at theta and theta + pi. }
function ComputeNumangle(const MinTheta, MaxTheta, Theta: Double): Integer;
begin
  Result := Trunc((MaxTheta - MinTheta) / Theta) + 1;
  if (Result > 1) and
    (Abs(CVTOOLHoughPi - (Result - 1) * Theta) < Theta / 2) then
      Dec(Result);
end;

{ Arithmetic shift right by ten, i.e. floor(V / 1024), for signed V. }
function FloorShift10(const V: Int64): Int64;
begin
  Result := V div AccumScale;
  if (V < 0) and (V mod AccumScale <> 0) then
      Dec(Result);
end;

{ Merge sort of centre cell indices by accumulator value, descending. Ties keep
  the original order, which makes the whole detector deterministic. }
procedure MergeCenters(var A, Tmp: TIntArray; const Keys: array of Int64;
  const Lo, Hi: Integer);
var
  Mid, I, J, K: Integer;
begin
  if Lo >= Hi then
    Exit;
  Mid := (Lo + Hi) div 2;
  MergeCenters(A, Tmp, Keys, Lo, Mid);
  MergeCenters(A, Tmp, Keys, Mid + 1, Hi);
  I := Lo;
  J := Mid + 1;
  K := Lo;
  while (I <= Mid) and (J <= Hi) do
    begin
      if Keys[A[I]] >= Keys[A[J]] then
        begin
          Tmp[K] := A[I];
          Inc(I);
        end
      else
        begin
          Tmp[K] := A[J];
          Inc(J);
        end;
      Inc(K);
    end;
  while I <= Mid do
    begin
      Tmp[K] := A[I];
      Inc(I);
      Inc(K);
    end;
  while J <= Hi do
    begin
      Tmp[K] := A[J];
      Inc(J);
      Inc(K);
    end;
  for K := Lo to Hi do
      A[K] := Tmp[K];
end;

procedure SortCenters(var A: TIntArray; const Keys: array of Int64);
var
  Tmp: TIntArray;
begin
  if Length(A) < 2 then
    Exit;
  SetLength(Tmp, Length(A));
  MergeCenters(A, Tmp, Keys, 0, Length(A) - 1);
end;

{ Descending support; ties by X, then Y, then radius, so that equal supports
  never depend on the sort implementation. }
function CircleBefore(const A, B: TCVTOOLCircle): Boolean;
begin
  if A.Accumulator <> B.Accumulator then
      Exit(A.Accumulator > B.Accumulator);
  if A.X <> B.X then
      Exit(A.X < B.X);
  if A.Y <> B.Y then
      Exit(A.Y < B.Y);
  Result := A.Radius < B.Radius;
end;

procedure MergeCircles(var A: TCVTOOLCircleArray; var Tmp: TCVTOOLCircleArray;
  const Lo, Hi: Integer);
var
  Mid, I, J, K: Integer;
begin
  if Lo >= Hi then
    Exit;
  Mid := (Lo + Hi) div 2;
  MergeCircles(A, Tmp, Lo, Mid);
  MergeCircles(A, Tmp, Mid + 1, Hi);
  I := Lo;
  J := Mid + 1;
  K := Lo;
  while (I <= Mid) and (J <= Hi) do
    begin
      if not CircleBefore(A[J], A[I]) then
        begin
          Tmp[K] := A[I];
          Inc(I);
        end
      else
        begin
          Tmp[K] := A[J];
          Inc(J);
        end;
      Inc(K);
    end;
  while I <= Mid do
    begin
      Tmp[K] := A[I];
      Inc(I);
      Inc(K);
    end;
  while J <= Hi do
    begin
      Tmp[K] := A[J];
      Inc(J);
      Inc(K);
    end;
  for K := Lo to Hi do
      A[K] := Tmp[K];
end;

procedure SortCircles(var A: TCVTOOLCircleArray);
var
  Tmp: TCVTOOLCircleArray;
begin
  if Length(A) < 2 then
    Exit;
  SetLength(Tmp, Length(A));
  MergeCircles(A, Tmp, 0, Length(A) - 1);
end;

{ Canny's non maximum suppression and hysteresis applied to a precomputed
  gradient pair. The rules are those of Z.MemoryRaster.CVTOOL.Canny, which in
  turn reproduces canny.cpp: border pixels are blocked, the low threshold is
  strict, the high threshold is strict, the diagonal comparison is strict on
  both sides and the axis comparisons are strict on one side and inclusive on
  the other. Keeping the two implementations separate lets Hough accept its own
  gradient pair without forcing Canny to expose an internal entry point. }
procedure BuildEdges(const DX, DY: TCVTOOLLabelMap; const W, H, LowI,
  HighI: Int64; var Edges: TByteArray);
var
  Mag: array of Int32;
  Map: array of Byte;
  Stack: array of Integer;
  StackTop, I, X, Y, Idx, XS, YS, AX, AY, S: Integer;
  TG22X, TG67X: Int64;
  IsMax: Boolean;

  procedure PushPixel(const P: Integer);
  begin
    if StackTop >= Length(Stack) then
      begin
        if Length(Stack) = 0 then
            SetLength(Stack, 1024)
        else
            SetLength(Stack, Length(Stack) * 2);
      end;
    Stack[StackTop] := P;
    Inc(StackTop);
  end;

  procedure TryHysteresis(const P: Integer);
  begin
    if (P >= 0) and (P < W * H) and (Map[P] = 0) then
      begin
        Map[P] := 2;
        PushPixel(P);
      end;
  end;

begin
  SetLength(Edges, W * H);
  if (W <= 0) or (H <= 0) then
    Exit;

  SetLength(Mag, W * H);
  for I := 0 to W * H - 1 do
      Mag[I] := Int32(Abs(Int64(DX.Labels[I mod W, I div W])) +
        Abs(Int64(DY.Labels[I mod W, I div W])));

  SetLength(Map, W * H);
  FillChar(Map[0], Length(Map), 0);

  if (W >= 2) and (H >= 2) then
    begin
      for X := 0 to W - 1 do
        begin
          Map[X] := 1;
          Map[(H - 1) * W + X] := 1;
        end;
      for Y := 0 to H - 1 do
        begin
          Map[Y * W] := 1;
          Map[Y * W + W - 1] := 1;
        end;
    end;

  StackTop := 0;

  if (W > 2) and (H > 2) then
    for Y := 1 to H - 2 do
      for X := 1 to W - 2 do
        begin
          Idx := Y * W + X;
          if Mag[Idx] > LowI then
            begin
              IsMax := False;
              XS := DX.Labels[X, Y];
              YS := DY.Labels[X, Y];
              AX := Abs(XS);
              AY := Abs(YS) shl 15;
              TG22X := Int64(AX) * Tg22;
              TG67X := TG22X + (Int64(AX) shl 16);

              if AY < TG22X then
                  IsMax := (Mag[Idx] > Mag[Idx - 1]) and
                    (Mag[Idx] >= Mag[Idx + 1])
              else if AY > TG67X then
                  IsMax := (Mag[Idx] > Mag[Idx - W]) and
                    (Mag[Idx] >= Mag[Idx + W])
              else
                begin
                  if (XS xor YS) < 0 then
                      S := -1
                  else
                      S := 1;
                  IsMax := (Mag[Idx] > Mag[Idx - W - S]) and
                    (Mag[Idx] > Mag[Idx + W + S]);
                end;

              if IsMax then
                begin
                  if Mag[Idx] > HighI then
                    begin
                      Map[Idx] := 2;
                      PushPixel(Idx);
                    end
                  else
                      Map[Idx] := 0;
                end
              else
                  Map[Idx] := 1;
            end
          else
              Map[Idx] := 1;
        end;

  while StackTop > 0 do
    begin
      Dec(StackTop);
      Idx := Stack[StackTop];
      TryHysteresis(Idx - W - 1);
      TryHysteresis(Idx - W);
      TryHysteresis(Idx - W + 1);
      TryHysteresis(Idx - 1);
      TryHysteresis(Idx + 1);
      TryHysteresis(Idx + W - 1);
      TryHysteresis(Idx + W);
      TryHysteresis(Idx + W + 1);
    end;

  for I := 0 to W * H - 1 do
      Edges[I] := Ord(Map[I] = 2);
end;

function HoughLinesPlane(const Src: TRasterPlane8;
  const Rho, Theta: Double; const Threshold, MaxLines: Integer;
  const MinTheta, MaxTheta: Double): TCVTOOLLinePolarArray;
var
  W, H, N, R, I, J, NumAngle, NumRho, Base, Count, Ri: Integer;
  Accum, Candidates, Tmp: TIntArray;
  Keys: THoughInt64Array;
  TabSin, TabCos: THoughFloatArray;
  Ang: Double;
  RV: Double;
  AccumLen: Int64;
begin
  Result := nil;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  if Rho <= 0 then
      raise EArgumentException.Create('HoughLines: rho must be positive');
  if Theta <= 0 then
      raise EArgumentException.Create('HoughLines: theta must be positive');
  if Threshold <= 0 then
      raise EArgumentException.Create('HoughLines: threshold must be positive');
  if MaxLines = 0 then
      raise EArgumentException.Create('HoughLines: maxLines must be non-zero');
  if MaxTheta <= MinTheta then
      raise EArgumentException.Create('HoughLines: maxTheta must exceed minTheta');

  W := Src.Width;
  H := Src.Height;
  NumAngle := ComputeNumangle(MinTheta, MaxTheta, Theta);
  if NumAngle < 1 then
      raise EArgumentException.Create('HoughLines: empty angle table');

  NumRho := Integer(RoundHalfEvenD((2.0 * (W + H) + 1.0) / Rho));
  if NumRho < 1 then
      raise EArgumentException.Create('HoughLines: empty rho table');
  AccumLen := Int64(NumAngle + 2) * Int64(NumRho + 2);
  if AccumLen > Int64(High(Integer) div 4) then
      raise EOutOfMemory.Create('HoughLines: accumulator too large');
  SetLength(Accum, Integer(AccumLen));

  SetLength(TabSin, NumAngle);
  SetLength(TabCos, NumAngle);
  Ang := MinTheta;
  for N := 0 to NumAngle - 1 do
    begin
      TabSin[N] := Sin(Ang) / Rho;
      TabCos[N] := Cos(Ang) / Rho;
      Ang := Ang + Theta;
    end;

  { Stage 1: every non-zero pixel votes for all angles. The one-cell border in
    the accumulator keeps the local-maximum test branch-free. }
  for J := 0 to H - 1 do
    for I := 0 to W - 1 do
      if Src.Pixel[I, J] <> 0 then
        for N := 0 to NumAngle - 1 do
          begin
            RV := I * TabCos[N] + J * TabSin[N];
            R := Integer(RoundHalfEvenD(RV)) + (NumRho - 1) div 2;
            if (R >= 0) and (R < NumRho) then
                Inc(Accum[(N + 1) * (NumRho + 2) + R + 1]);
          end;

  { Stage 2: a cell must be strictly above its left and upper neighbours and
    at least its right and lower neighbours, matching findLocalMaximums. }
  SetLength(Candidates, 0);
  for R := 0 to NumRho - 1 do
    for N := 0 to NumAngle - 1 do
      begin
        Base := (N + 1) * (NumRho + 2) + R + 1;
        if (Accum[Base] > Threshold) and
          (Accum[Base] > Accum[Base - 1]) and
          (Accum[Base] >= Accum[Base + 1]) and
          (Accum[Base] > Accum[Base - (NumRho + 2)]) and
          (Accum[Base] >= Accum[Base + (NumRho + 2)]) then
            begin
              SetLength(Candidates, Length(Candidates) + 1);
              Candidates[High(Candidates)] := Base;
            end;
      end;

  { Stage 3: descending support, stable for equal votes. }
  SetLength(Keys, Length(Accum));
  for I := 0 to High(Accum) do
      Keys[I] := Int64(Accum[I]);
  SetLength(Tmp, Length(Candidates));
  if Length(Candidates) > 1 then
      MergeCenters(Candidates, Tmp, Keys, 0, High(Candidates));

  Count := Length(Candidates);
  if (MaxLines >= 0) and (Count > MaxLines) then
      Count := MaxLines;
  SetLength(Result, Count);
  for I := 0 to Count - 1 do
    begin
      Base := Candidates[I];
      N := (Base div (NumRho + 2)) - 1;
      Ri := Base - (N + 1) * (NumRho + 2) - 1;
      Result[I].Rho := (Ri - (NumRho - 1) * 0.5) * Rho;
      Result[I].Theta := MinTheta + N * Theta;
      Result[I].Accumulator := Accum[Base];
    end;
end;

function HoughLinesRaster(const Src: TMRaster;
  const Rho, Theta: Double; const Threshold, MaxLines: Integer;
  const MinTheta, MaxTheta: Double;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLLinePolarArray;
var
  Plane: TRasterPlane8;
begin
  SetLength(Result, 0);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := HoughLinesPlane(Plane, Rho, Theta, Threshold, MaxLines,
      MinTheta, MaxTheta);
  finally
    DisposeObject(Plane);
  end;
end;

function HoughLinesPPlane(const Src: TRasterPlane8;
  const Rho, Theta: Double; const Threshold, MinLineLength,
  MaxLineGap, MaxLines: Integer): TCVTOOLLineSegmentArray;
var
  W, H, NumAngle, NumRho, N, K, I, J, Idx, Count, Ri: Integer;
  MaxVal, MaxN, Val, X0, Y0, DX0, DY0, DX, DY, X, Y, I1, J1, Gap: Integer;
  XFlag: Integer;
  AccumLen: Int64;
  A, B: Double;
  Accum: TIntArray;
  Mask: TByteArray;
  Points: THoughPointArray;
  TTab: THoughFloatArray;
  Point: TPoint;
  LineEnd: array[0..1] of TPoint;
  GoodLine: Boolean;
  BestN, BestLen, Len: Integer;
  E0, E1: TPoint;

  { Probes one quantized angle without changing the mask.  The returned value
    is the longer coordinate span of the segment, used only to break equal
    accumulator peaks in favour of the line that actually covers more pixels. }
  function ProbeLineLength(const AngleIndex: Integer;
    const Start: TPoint; out A0, A1: TPoint): Integer;
  var
    PA, PB: Double;
    PX0, PY0, PDX0, PDY0, PDX, PDY, PX, PY, PX1, PY1, PGap, PK: Integer;
    PXFlag: Integer;
  begin
    PA := -TTab[AngleIndex*2+1];
    PB := TTab[AngleIndex*2];
    PX0 := Start.X;
    PY0 := Start.Y;
    PDX0 := 0;
    PDY0 := 0;
    PXFlag := 0;
    if Abs(PA) > Abs(PB) then
      begin
        PXFlag := 1;
        if PA > 0 then
            PDX0 := 1
        else
            PDX0 := -1;
        PDY0 := Integer(RoundHalfEvenD(PB * (1 shl 16) / Abs(PA)));
        PY0 := (Start.Y shl 16) + (1 shl 15);
      end
    else
      begin
        PXFlag := 0;
        if PB > 0 then
            PDY0 := 1
        else
            PDY0 := -1;
        PDX0 := Integer(RoundHalfEvenD(PA * (1 shl 16) / Abs(PB)));
        PX0 := (Start.X shl 16) + (1 shl 15);
      end;
    A0 := Start;
    A1 := Start;
    for PK := 0 to 1 do
      begin
        PGap := 0;
        PX := PX0;
        PY := PY0;
        PDX := PDX0;
        PDY := PDY0;
        if PK > 0 then
          begin
            PDX := -PDX;
            PDY := -PDY;
          end;
        while True do
          begin
            if PXFlag = 1 then
              begin
                PX1 := PX;
                PY1 := PY shr 16;
              end
            else
              begin
                PX1 := PX shr 16;
                PY1 := PY;
              end;
            if (PX1 < 0) or (PX1 >= W) or (PY1 < 0) or (PY1 >= H) then
                Break;
            if Mask[PY1 * W + PX1] <> 0 then
              begin
                PGap := 0;
                if PK = 0 then
                  begin
                    A0.X := PX1;
                    A0.Y := PY1;
                  end
                else
                  begin
                    A1.X := PX1;
                    A1.Y := PY1;
                  end;
              end
            else
              begin
                Inc(PGap);
                if PGap > MaxLineGap then
                    Break;
              end;
            Inc(PX, PDX);
            Inc(PY, PDY);
          end;
      end;
    Result := Abs(A1.X - A0.X);
    Len := Abs(A1.Y - A0.Y);
    if Len > Result then
        Result := Len;
  end;
begin
  Result := nil;
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  if Rho <= 0 then
      raise EArgumentException.Create('HoughLinesP: rho must be positive');
  if Theta <= 0 then
      raise EArgumentException.Create('HoughLinesP: theta must be positive');
  if Threshold <= 0 then
      raise EArgumentException.Create('HoughLinesP: threshold must be positive');
  if MinLineLength < 0 then
      raise EArgumentException.Create('HoughLinesP: min line length must be non-negative');
  if MaxLineGap < 0 then
      raise EArgumentException.Create('HoughLinesP: max line gap must be non-negative');
  if MaxLines = 0 then
      raise EArgumentException.Create('HoughLinesP: maxLines must be non-zero');

  W := Src.Width;
  H := Src.Height;
  NumAngle := ComputeNumangle(0, CVTOOLHoughPi, Theta);
  if NumAngle < 1 then
      raise EArgumentException.Create('HoughLinesP: empty angle table');
  NumRho := Integer(RoundHalfEvenD((2.0 * (W + H) + 1.0) / Rho));
  if NumRho < 1 then
      raise EArgumentException.Create('HoughLinesP: empty rho table');
  AccumLen := Int64(NumAngle) * Int64(NumRho);
  if AccumLen > Int64(High(Integer) div 4) then
      raise EOutOfMemory.Create('HoughLinesP: accumulator too large');
  SetLength(Accum, Integer(AccumLen));

  SetLength(Mask, W * H);
  SetLength(Points, 0);
  for J := 0 to H - 1 do
    for I := 0 to W - 1 do
      if Src.Pixel[I, J] <> 0 then
        begin
          Mask[J * W + I] := 1;
          SetLength(Points, Length(Points) + 1);
          Points[High(Points)].X := I;
          Points[High(Points)].Y := J;
        end;

  SetLength(TTab, NumAngle * 2);
  for N := 0 to NumAngle - 1 do
    begin
      TTab[N*2] := Cos(N * Theta) / Rho;
      TTab[N*2+1] := Sin(N * Theta) / Rho;
    end;

  Count := Length(Points);
  while Count > 0 do
    begin
      Dec(Count);
      Idx := Count;
      Point := Points[Idx];
      if Mask[Point.Y * W + Point.X] = 0 then
          Continue;

      MaxVal := Threshold - 1;
      MaxN := 0;
      for N := 0 to NumAngle - 1 do
        begin
          Ri := Integer(RoundHalfEvenD(Point.X * TTab[N*2] +
            Point.Y * TTab[N*2+1])) + (NumRho - 1) div 2;
          if (Ri >= 0) and (Ri < NumRho) then
            begin
              Val := Accum[N * NumRho + Ri] + 1;
              Accum[N * NumRho + Ri] := Val;
              if MaxVal < Val then
                begin
                  MaxVal := Val;
                  MaxN := N;
                end;
            end;
        end;

      if MaxVal < Threshold then
          Continue;

      { Equal quantized peaks are common near horizontal or vertical lines.
        Prefer the angle whose actual masked run is longest, so a one-degree
        neighbour does not truncate a valid segment. }
      BestN := MaxN;
      BestLen := -1;
      for N := 0 to NumAngle - 1 do
        begin
          Ri := Integer(RoundHalfEvenD(Point.X * TTab[N*2] +
            Point.Y * TTab[N*2+1])) + (NumRho - 1) div 2;
          if (Ri >= 0) and (Ri < NumRho) and
            (Accum[N * NumRho + Ri] = MaxVal) then
              begin
                Len := ProbeLineLength(N, Point, E0, E1);
                if Len > BestLen then
                  begin
                    BestLen := Len;
                    BestN := N;
                  end;
              end;
        end;
      MaxN := BestN;

      A := -TTab[MaxN*2+1];
      B := TTab[MaxN*2];
      X0 := Point.X;
      Y0 := Point.Y;
      DX0 := 0;
      DY0 := 0;
      XFlag := 0;
      if Abs(A) > Abs(B) then
        begin
          XFlag := 1;
          if A > 0 then
              DX0 := 1
          else
              DX0 := -1;
          DY0 := Integer(RoundHalfEvenD(B * (1 shl 16) / Abs(A)));
          Y0 := (Point.Y shl 16) + (1 shl 15);
          X0 := Point.X;
        end
      else
        begin
          XFlag := 0;
          if B > 0 then
              DY0 := 1
          else
              DY0 := -1;
          DX0 := Integer(RoundHalfEvenD(A * (1 shl 16) / Abs(B)));
          X0 := (Point.X shl 16) + (1 shl 15);
          Y0 := Point.Y;
        end;

      LineEnd[0] := Point;
      LineEnd[1] := Point;
      for K := 0 to 1 do
        begin
          Gap := 0;
          X := X0;
          Y := Y0;
          DX := DX0;
          DY := DY0;
          if K > 0 then
            begin
              DX := -DX;
              DY := -DY;
            end;
          while True do
            begin
              if XFlag = 1 then
                begin
                  J1 := X;
                  I1 := Y shr 16;
                end
              else
                begin
                  J1 := X shr 16;
                  I1 := Y;
                end;
              if (J1 < 0) or (J1 >= W) or (I1 < 0) or (I1 >= H) then
                  Break;
              if Mask[I1 * W + J1] <> 0 then
                begin
                  Gap := 0;
                  LineEnd[K].X := J1;
                  LineEnd[K].Y := I1;
                end
              else
                begin
                  Inc(Gap);
                  if Gap > MaxLineGap then
                      Break;
                end;
              Inc(X, DX);
              Inc(Y, DY);
            end;
        end;

      GoodLine := (Abs(LineEnd[1].X - LineEnd[0].X) >= MinLineLength) or
        (Abs(LineEnd[1].Y - LineEnd[0].Y) >= MinLineLength);

      for K := 0 to 1 do
        begin
          X := X0;
          Y := Y0;
          DX := DX0;
          DY := DY0;
          if K > 0 then
            begin
              DX := -DX;
              DY := -DY;
            end;
          while True do
            begin
              if XFlag = 1 then
                begin
                  J1 := X;
                  I1 := Y shr 16;
                end
              else
                begin
                  J1 := X shr 16;
                  I1 := Y;
                end;
              if (J1 < 0) or (J1 >= W) or (I1 < 0) or (I1 >= H) then
                  Break;
              if Mask[I1 * W + J1] <> 0 then
                begin
                  if GoodLine then
                    for N := 0 to NumAngle - 1 do
                      begin
                        Ri := Integer(RoundHalfEvenD(J1 * TTab[N*2] +
                          I1 * TTab[N*2+1])) + (NumRho - 1) div 2;
                        if (Ri >= 0) and (Ri < NumRho) and
                          (Accum[N * NumRho + Ri] > 0) then
                            Dec(Accum[N * NumRho + Ri]);
                      end;
                  Mask[I1 * W + J1] := 0;
                end;
              if (I1 = LineEnd[K].Y) and (J1 = LineEnd[K].X) then
                  Break;
              Inc(X, DX);
              Inc(Y, DY);
            end;
        end;

      if GoodLine then
        begin
          SetLength(Result, Length(Result) + 1);
          Result[High(Result)].X1 := LineEnd[0].X;
          Result[High(Result)].Y1 := LineEnd[0].Y;
          Result[High(Result)].X2 := LineEnd[1].X;
          Result[High(Result)].Y2 := LineEnd[1].Y;
          if (MaxLines > 0) and (Length(Result) >= MaxLines) then
              Exit;
        end;
    end;
end;

function HoughLinesPRaster(const Src: TMRaster;
  const Rho, Theta: Double; const Threshold, MinLineLength,
  MaxLineGap, MaxLines: Integer;
  const GrayMode: TCVTOOLGrayMode): TCVTOOLLineSegmentArray;
var
  Plane: TRasterPlane8;
begin
  SetLength(Result, 0);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := HoughLinesPPlane(Plane, Rho, Theta, Threshold, MinLineLength,
      MaxLineGap, MaxLines);
  finally
    DisposeObject(Plane);
  end;
end;

function HoughCirclesPlane(const Src: TRasterPlane8; const DP, MinDist,
  Param1, Param2: Double; const MinRadius, MaxRadius, MaxCircles,
  KernelSize: Integer): TCVTOOLCircleArray;
var
  W, H, ACols, ARows, AStep, MinR, MaxR, KSize, CannyThresh, LowT, HighT: Integer;
  CentersOnly: Boolean;
  DX, DY: TCVTOOLLabelMap;
  Edges: TByteArray;
  Accum: array of Int64;
  Idp, Mag, VX, VY, CX, CY, D, Best: Double;
  X, Y, X0, Y0, SX, SY, X1, Y1, X2, Y2, R, I, J, K, NZCount: Integer;
  Cell, Base, CenterCount, CenterX, CenterY, NBins, Bin, UpBin, CurCount: Integer;
  CenterIdx: TIntArray;
  Bins, NzxArr, NzyArr: TIntArray;
  Circles: TCVTOOLCircleArray;
  NewCircle: TCVTOOLCircle;
  TooClose: Boolean;

  procedure AddCircle(const C: TCVTOOLCircle);
  begin
    SetLength(Circles, Length(Circles) + 1);
    Circles[Length(Circles) - 1] := C;
  end;

begin
  SetLength(Result, 0);
  if (Src = nil) or Src.IsEmpty then
    Exit;

  if (DP <= 0) or (MinDist <= 0) or (Param1 <= 0) then
      raise EArgumentException.Create(
      'HoughCirclesPlane: dp, minDist and param1 must all be positive');
  if Param2 <= 0 then
      raise EArgumentException.Create(
      'HoughCirclesPlane: param2 must be positive');
  if (KernelSize <> -1) and (KernelSize <> 3) and (KernelSize <> 5) and
    (KernelSize <> 7) then
      raise EArgumentException.CreateFmt(
      'HoughCirclesPlane: kernel size %d is not -1, 3, 5 or 7',
      [KernelSize]);

  W := Src.Width;
  H := Src.Height;

  KSize := KernelSize;
  if KSize = -1 then
      KSize := 3;

  CannyThresh := Integer(RoundHalfEvenD(Param1));
  LowT := CannyThresh div 2;
  if LowT < 1 then
      LowT := 1;
  HighT := CannyThresh;

  CentersOnly := MaxRadius < 0;
  MinR := MinRadius;
  if MinR < 0 then
      MinR := 0;
  if MaxRadius <= 0 then
      MaxR := Max(W, H)
  else
      MaxR := MaxRadius;
  if MaxR <= MinR then
      MaxR := MinR + 2;

  DX := TCVTOOLLabelMap.Create;
  DY := TCVTOOLLabelMap.Create;
  try
    SobelPlaneTo(Src, DX, 1, 0, KSize, 1, 0, bmReplicate);
    SobelPlaneTo(Src, DY, 0, 1, KSize, 1, 0, bmReplicate);

    if LowT > HighT then
      begin
        I := LowT;
        LowT := HighT;
        HighT := I;
      end;

    BuildEdges(DX, DY, W, H, LowT, HighT, Edges);

    Idp := 1.0 / DP;
    ACols := Ceil(W * Idp);
    ARows := Ceil(H * Idp);
    AStep := ACols + 2;

    SetLength(Accum, Int64(ARows + 2) * (ACols + 2));
    for I := 0 to High(Accum) do
        Accum[I] := 0;

    SetLength(NzxArr, W * H);
    SetLength(NzyArr, W * H);
    NZCount := 0;

    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
        if Edges[Y * W + X] <> 0 then
          begin
            VX := DX.Labels[X, Y];
            VY := DY.Labels[X, Y];
            if (VX = 0) and (VY = 0) then
                Continue;
            Mag := Sqrt(VX * VX + VY * VY);
            if Mag < 1.0 then
                Continue;

            NzxArr[NZCount] := X;
            NzyArr[NZCount] := Y;
            Inc(NZCount);

            SX := Integer(RoundHalfEvenD((VX * Idp) * AccumScale / Mag));
            SY := Integer(RoundHalfEvenD((VY * Idp) * AccumScale / Mag));
            X0 := Integer(RoundHalfEvenD((X * Idp) * AccumScale));
            Y0 := Integer(RoundHalfEvenD((Y * Idp) * AccumScale));

            for K := 0 to 1 do
              begin
                X1 := X0 + MinR * SX;
                Y1 := Y0 + MinR * SY;
                for R := MinR to MaxR do
                  begin
                    X2 := Integer(FloorShift10(X1));
                    Y2 := Integer(FloorShift10(Y1));
                    if (X2 < 0) or (X2 >= ACols) or (Y2 < 0) or (Y2 >= ARows) then
                        Break;
                    Inc(Accum[Int64(Y2) * AStep + X2]);
                    Inc(X1, SX);
                    Inc(Y1, SY);
                  end;
                SX := -SX;
                SY := -SY;
              end;
          end;

    { Centre candidates. Upstream scans the padded accumulator from row and
      column one and stops one short of the last index, so the very first
      accumulator row and column can never host a centre. That asymmetry is
      reproduced on purpose; the extra last row and column are empty padding
      and never pass the threshold. }
    SetLength(CenterIdx, 0);
    for Y := 1 to ARows do
      for X := 1 to ACols do
        begin
          Cell := Y * AStep + X;
          if (Accum[Cell] > Param2) and
             (Accum[Cell] > Accum[Cell - 1]) and
             (Accum[Cell] >= Accum[Cell + 1]) and
             (Accum[Cell] > Accum[Cell - AStep]) and
             (Accum[Cell] >= Accum[Cell + AStep]) then
            begin
              SetLength(CenterIdx, Length(CenterIdx) + 1);
              CenterIdx[Length(CenterIdx) - 1] := Cell;
            end;
        end;

    if Length(CenterIdx) = 0 then
      Exit;

    SortCenters(CenterIdx, Accum);
    CenterCount := Length(CenterIdx);

    if CentersOnly then
      begin
        for I := 0 to CenterCount - 1 do
          begin
            Base := CenterIdx[I];
            CenterY := Base div AStep;
            CenterX := Base - CenterY * AStep;
            CX := (CenterX + 0.5) * DP;
            CY := (CenterY + 0.5) * DP;
            if Length(Circles) > 0 then
              begin
                TooClose := False;
                for J := 0 to Length(Circles) - 1 do
                  if Sqr(Circles[J].X - CX) + Sqr(Circles[J].Y - CY) <
                    MinDist * MinDist then
                      TooClose := True;
                if TooClose then
                  Continue;
              end;
            NewCircle.X := CX;
            NewCircle.Y := CY;
            NewCircle.Radius := 0;
            NewCircle.Accumulator := Accum[Base];
            AddCircle(NewCircle);
          end;
        { Centres only still honours maxCircles. }
        if (MaxCircles >= 0) and (Length(Circles) > MaxCircles) then
            SetLength(Circles, MaxCircles);
        Result := Circles;
        Exit;
      end;

    { Radius estimation per candidate centre. }
    for I := 0 to CenterCount - 1 do
      begin
        Base := CenterIdx[I];
        CenterY := Base div AStep;
        CenterX := Base - CenterY * AStep;
        CX := (CenterX + 0.5) * DP;
        CY := (CenterY + 0.5) * DP;

        NBins := Integer(RoundHalfEvenD((MaxR - MinR) / DP * 10));
        if NBins < 1 then
            NBins := 1;

        SetLength(Bins, NBins);
        for J := 0 to NBins - 1 do
            Bins[J] := 0;

        for J := 0 to NZCount - 1 do
          begin
            D := Sqr(CX - NzxArr[J]) + Sqr(CY - NzyArr[J]);
            if (D >= MinR * MinR) and (D <= MaxR * MaxR) then
              begin
                Bin := Integer(RoundHalfEvenD((Sqrt(D) - MinR) / DP * 10));
                if Bin < 0 then
                    Bin := 0
                else if Bin > NBins - 1 then
                    Bin := NBins - 1;
                Inc(Bins[Bin]);
              end;
          end;

        Best := 0;
        K := 0;
        J := NBins - 1;
        while J > 0 do
          begin
            if Bins[J] <> 0 then
              begin
                UpBin := J;
                CurCount := 0;
                while (J > UpBin - 10) and (J >= 0) do
                  begin
                    Inc(CurCount, Bins[J]);
                    Dec(J);
                  end;
                D := (UpBin + J) / 20.0 * DP + MinR;
                if (CurCount * Best >= K * D) or
                  ((Best < 1.1920929E-7) and (CurCount >= K)) then
                  begin
                    Best := D;
                    K := CurCount;
                  end;
              end;
            Dec(J);
          end;

        if K > Param2 then
          begin
            NewCircle.X := CX;
            NewCircle.Y := CY;
            NewCircle.Radius := Best;
            NewCircle.Accumulator := K;
            AddCircle(NewCircle);
          end;
      end;

    if Length(Circles) = 0 then
      Exit;

    SortCircles(Circles);

    { RemoveOverlaps: keep the best supported of any group closer than
      minDist. }
    if Length(Circles) > 1 then
      begin
        K := 1;
        for I := 1 to Length(Circles) - 1 do
          begin
            TooClose := False;
            for J := 0 to K - 1 do
              if Sqr(Circles[J].X - Circles[I].X) +
                Sqr(Circles[J].Y - Circles[I].Y) < MinDist * MinDist then
                  TooClose := True;
            if not TooClose then
              begin
                Circles[K] := Circles[I];
                Inc(K);
              end;
          end;
        SetLength(Circles, K);
      end;

    if (MaxCircles >= 0) and (Length(Circles) > MaxCircles) then
        SetLength(Circles, MaxCircles);

    Result := Circles;
  finally
    DisposeObject(DX);
    DisposeObject(DY);
  end;
end;

function HoughCirclesRaster(const Src: TMRaster; const DP, MinDist,
  Param1, Param2: Double; const MinRadius, MaxRadius, MaxCircles,
  KernelSize: Integer; const GrayMode: TCVTOOLGrayMode): TCVTOOLCircleArray;
var
  Plane: TRasterPlane8;
begin
  SetLength(Result, 0);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
    Exit;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := HoughCirclesPlane(Plane, DP, MinDist, Param1, Param2, MinRadius,
      MaxRadius, MaxCircles, KernelSize);
  finally
    DisposeObject(Plane);
  end;
end;

end.
