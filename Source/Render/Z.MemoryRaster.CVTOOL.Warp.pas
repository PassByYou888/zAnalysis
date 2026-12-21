{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : warpAffine and warpPerspective resampling.           * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/imgwarp.cpp                             * }
{ * warpAffine (line ~2788), WarpAffineInvoker (line ~2233),                     * }
{ * warpAffineBlockline (line ~2732), warpAffineBlocklineNN (line ~2702),        * }
{ * invertAffineTransform (line ~3579), getRotationMatrix2D_ (line ~3469),       * }
{ * getAffineTransform (line ~3556), warpPerspective (line ~3390),               * }
{ * getPerspectiveTransform (line ~3556).                                        * }
{ *                                                                              * }
{ * Why this unit exists                                                         * }
{ * The raster library already rotates by exact multiples of ninety degrees      * }
{ * (Rotate90, Rotate180, Rotate270) and scales uniformly (Scale). It has no     * }
{ * way to resample along an arbitrary affine or perspective matrix, which is    * }
{ * what deskewing, registration and region alignment need. This unit supplies   * }
{ * exactly that and deliberately does not reimplement fixed rotations.          * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Affine M is 2 x 3. Without WARP_INVERSE_MAP it maps source to destination  * }
{ *   and is inverted internally; with it, M is already the destination map.     * }
{ * - Affine coordinates quantised to 1/1024. Nearest uses floor(sample/1024);   * }
{ *   bilinear folds the sample onto the 1/32 remap grid and the 15-bit weights. * }
{ * - Affine singular matrices do not raise: 1/det is zero and the map collapses * }
{ *   to the origin, matching invertAffineTransform.                             * }
{ * - getRotationMatrix2D uses alpha=scale*cos, beta=scale*sin and the usual     * }
{ *   centre translation.                                                        * }
{ * - Perspective M is 3 x 3. Without InverseMap it is inverted first. For each  * }
{ *   destination pixel the Double sample is (M11*x+M12*y+M13)/W,                * }
{ *   (M21*x+M22*y+M23)/W, with W=M31*x+M32*y+M33. W=0 gives sample (0,0),       * }
{ *   matching OpenCV 1/W=0.                                                     * }
{ * - Perspective nearest rounds the sample to the nearest integer. Bilinear     * }
{ *   rounds to the 1/32 grid, floors the pixel index for negative coordinates   * }
{ *   and reuses the same 15-bit weights and border taps as remap.               * }
{ * - getPerspectiveTransform solves the 8 x 8 system with Gauss-Jordan and      * }
{ *   partial pivoting; M33 is 1. A degenerate system raises an exception.       * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - Only INTER_NEAREST and INTER_LINEAR. INTER_CUBIC, INTER_LANCZOS4,          * }
{ *   WARP_RELATIVE_MAP and BORDER_TRANSPARENT are not reproduced.               * }
{ * - Destination size is explicit; 0 means an empty result.                     * }
{ * - getAffineTransform and getPerspectiveTransform use Gauss-Jordan rather     * }
{ *   than LU. Degenerate inputs raise EArgumentException instead of returning   * }
{ *   silent garbage.                                                            * }
{ * - Perspective uses a Double per pixel inverse map, not OpenCV optional       * }
{ *   1/1024 fixed point table. An exact tie can differ by one pixel.            * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Affine is integer after the 1/1024 quantisation; only the matrix product   * }
{ *   is floating point. Perspective divides in Double per destination pixel.    * }
{ * A 1/1024 or 1/32 boundary on .5 can round differently on x87 and SSE2, so    * }
{ * tests accept either neighbour at tie pixels, the same policy as Resize.      * }
{ * - Matrix helpers call libm cos/sin, so the last bit can differ between       * }
{ * compilers; this is upstream of quantisation and stated, not hidden.          * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Warp;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap;

type
  { A point in continuous image coordinates, independent of the raster type so
    that the matrix helpers do not depend on Types.TPointF being identical in
    FPC and Delphi. }
  TCVTOOLPoint2F = record
    X, Y: Double;
  end;

  { The 2 x 3 affine matrix of cv::warpAffine, stored row major. }
  TCVTOOLAffineMatrix = record
    M11, M12, M13: Double;
    M21, M22, M23: Double;
  end;

  { The 3 x 3 perspective matrix of cv::warpPerspective, stored row major.
    The homogeneous coordinate is W = M31*X + M32*Y + M33. }
  TCVTOOLPerspectiveMatrix = record
    M11, M12, M13: Double;
    M21, M22, M23: Double;
    M31, M32, M33: Double;
  end;

function CVTOOLIdentityAffine: TCVTOOLAffineMatrix;
function CVTOOLAffineDeterminant(const M: TCVTOOLAffineMatrix): Double;
function CVTOOLAffineApply(const M: TCVTOOLAffineMatrix;
  const X, Y: Double): TCVTOOLPoint2F;

{ Identity, determinant, homogeneous map and inverse of a 3 x 3 perspective
  matrix. A singular matrix inverts to the zero matrix, matching the no-raise
  policy of CVTOOLInvertAffine. }
function CVTOOLIdentityPerspective: TCVTOOLPerspectiveMatrix;
function CVTOOLPerspectiveDeterminant(
  const M: TCVTOOLPerspectiveMatrix): Double;
function CVTOOLPerspectiveApply(const M: TCVTOOLPerspectiveMatrix;
  const X, Y: Double): TCVTOOLPoint2F;
function CVTOOLInvertPerspective(
  const M: TCVTOOLPerspectiveMatrix): TCVTOOLPerspectiveMatrix;

{ Inverse of a 2 x 3 affine matrix. A matrix whose determinant is exactly zero
  yields the zero matrix, which is upstream's behaviour in
  invertAffineTransform: it sets 1/det to 0. No exception is raised. }
function CVTOOLInvertAffine(const M: TCVTOOLAffineMatrix): TCVTOOLAffineMatrix;

{ Matrix of cv::getRotationMatrix2D: rotate AngleDeg counter clockwise around
  (CenterX, CenterY) and scale by Scale. }
function CVTOOLRotationMatrix2D(const CenterX, CenterY, AngleDeg,
  Scale: Double): TCVTOOLAffineMatrix;

{ Matrix of cv::getAffineTransform from three point pairs. The matrix maps S
  onto D. Raises EArgumentException when the three source points are collinear
  or the system is numerically degenerate. }
function CVTOOLGetAffineTransform(const S0, S1, S2, D0, D1, D2:
  TCVTOOLPoint2F): TCVTOOLAffineMatrix;

{ Matrix of cv::getPerspectiveTransform from four point pairs. The matrix maps
  S onto D and has M33 = 1. Raises EArgumentException when the system is
  degenerate. }
function CVTOOLGetPerspectiveTransform(const S0, S1, S2, S3,
  D0, D1, D2, D3: TCVTOOLPoint2F): TCVTOOLPerspectiveMatrix;

{ Affine resampling of a plane. The destination is resized to DstWidth x
  DstHeight; a non positive size or an empty source produces 0 x 0. Src may
  equal Dst: the source is read through a temporary in that case. }
procedure WarpAffinePlaneTo(const Src, Dst: TRasterPlane8;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean);

function WarpAffinePlane(const Src: TRasterPlane8;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean): TRasterPlane8;

{ Raster wrappers: every channel is warped with the same matrix, alpha included,
  and the border colour is applied per channel. }
procedure WarpAffineRasterTo(const Src, Dst: TMRaster;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean);

function WarpAffineRaster(const Src: TMRaster;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean): TMRaster;

{ Perspective resampling. M maps source to destination unless InverseMap is
  true. Sampling uses a Double homogeneous divide per destination pixel; it is
  semantically equivalent to OpenCV's default Double path and deliberately not
  the 1/1024 fixed point table optimisation. }
procedure WarpPerspectivePlaneTo(const Src, Dst: TRasterPlane8;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean);

function WarpPerspectivePlane(const Src: TRasterPlane8;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean): TRasterPlane8;

procedure WarpPerspectiveRasterTo(const Src, Dst: TMRaster;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean);

function WarpPerspectiveRaster(const Src: TMRaster;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean): TMRaster;

implementation

const
  { Upstream AB_BITS is max(10, INTER_BITS) and INTER_BITS is 5, so the affine
    quantisation is 1/1024 while the interpolation grid stays 1/32. }
  AffineBits = 10;
  AffineScale = 1 shl AffineBits;
  TabBits = 5;
  TabSize = 1 shl TabBits;
  CoefBits = 15;
  CoefDelta = 1 shl (CoefBits - 1);

{ saturate_cast<int>(double) of upstream is cvRound, i.e. round to nearest with
  ties to even, then clamped to the int32 range. Splitting the two steps keeps
  the tie rule explicit and compiler independent. }
function CVTOOLAffineFix(const V: Double): Int64;
var
  D: Double;
begin
  D := V * AffineScale;
  Result := CVTOOLRoundHalfEven(D);
  if Result < -2147483648 then
    Result := -2147483648
  else if Result > 2147483647 then
    Result := 2147483647;
end;

{ floor(P / 2^Bits) for signed P. div alone truncates toward zero, which would
  fold the fractional part of negative samples onto the wrong pixel. }
function FloorDivPow2(const P: Int64; const Bits: Integer): Int64;
var
  D: Int64;
begin
  D := Int64(1) shl Bits;
  Result := P div D;
  if (P < 0) and (P mod D <> 0) then
    Dec(Result);
end;

{ Upstream stores the nearest sample in a short, so a coordinate beyond the 16
  bit range is clamped before the border folding. Reproduced. }
function ShortClamp(const V: Int64): Int64;
begin
  if V < -32768 then
    Result := -32768
  else if V > 32767 then
    Result := 32767
  else
    Result := V;
end;

function CVTOOLIdentityAffine: TCVTOOLAffineMatrix;
begin
  Result.M11 := 1;
  Result.M12 := 0;
  Result.M13 := 0;
  Result.M21 := 0;
  Result.M22 := 1;
  Result.M23 := 0;
end;

function CVTOOLAffineDeterminant(const M: TCVTOOLAffineMatrix): Double;
begin
  Result := M.M11 * M.M22 - M.M12 * M.M21;
end;

function CVTOOLAffineApply(const M: TCVTOOLAffineMatrix;
  const X, Y: Double): TCVTOOLPoint2F;
begin
  Result.X := M.M11 * X + M.M12 * Y + M.M13;
  Result.Y := M.M21 * X + M.M22 * Y + M.M23;
end;

function CVTOOLInvertAffine(const M: TCVTOOLAffineMatrix): TCVTOOLAffineMatrix;
var
  D, A11, A12, A21, A22: Double;
begin
  D := CVTOOLAffineDeterminant(M);
  { Upstream: D = D != 0 ? 1/D : 0. The comparison is exact, so a determinant
    that is merely small is still inverted, just badly. Same here. }
  if D <> 0 then
    D := 1.0 / D
  else
    D := 0;

  A11 := M.M22 * D;
  A12 := -M.M12 * D;
  A21 := -M.M21 * D;
  A22 := M.M11 * D;

  Result.M11 := A11;
  Result.M12 := A12;
  Result.M13 := -A11 * M.M13 - A12 * M.M23;
  Result.M21 := A21;
  Result.M22 := A22;
  Result.M23 := -A21 * M.M13 - A22 * M.M23;
end;

function CVTOOLRotationMatrix2D(const CenterX, CenterY, AngleDeg,
  Scale: Double): TCVTOOLAffineMatrix;
var
  Radians, Alpha, Beta, OneMinusAlpha: Double;
begin
  Radians := AngleDeg * (Pi / 180.0);
  Alpha := Cos(Radians) * Scale;
  Beta := Sin(Radians) * Scale;
  OneMinusAlpha := 1.0 - Alpha;

  Result.M11 := Alpha;
  Result.M12 := Beta;
  Result.M13 := OneMinusAlpha * CenterX - Beta * CenterY;
  Result.M21 := -Beta;
  Result.M22 := Alpha;
  Result.M23 := Beta * CenterX + OneMinusAlpha * CenterY;
end;

function CVTOOLGetAffineTransform(const S0, S1, S2, D0, D1, D2:
  TCVTOOLPoint2F): TCVTOOLAffineMatrix;
var
  A: array [0 .. 5, 0 .. 5] of Double;
  B: array [0 .. 5] of Double;
  Row, Col, Pivot, I, J: Integer;
  PivotValue, Factor, Temp, MaxAbs, Diag: Double;
  X: array [0 .. 5] of Double;

  procedure SetRowX(const R: Integer; const P: TCVTOOLPoint2F;
    const DX: Double);
  begin
    A[R, 0] := P.X;
    A[R, 1] := P.Y;
    A[R, 2] := 1;
    A[R, 3] := 0;
    A[R, 4] := 0;
    A[R, 5] := 0;
    B[R] := DX;
  end;

  procedure SetRowY(const R: Integer; const P: TCVTOOLPoint2F;
    const DY: Double);
  begin
    A[R, 0] := 0;
    A[R, 1] := 0;
    A[R, 2] := 0;
    A[R, 3] := P.X;
    A[R, 4] := P.Y;
    A[R, 5] := 1;
    B[R] := DY;
  end;

begin
  SetRowX(0, S0, D0.X);
  SetRowY(1, S0, D0.Y);
  SetRowX(2, S1, D1.X);
  SetRowY(3, S1, D1.Y);
  SetRowX(4, S2, D2.X);
  SetRowY(5, S2, D2.Y);

  MaxAbs := 0;
  for Row := 0 to 5 do
    for Col := 0 to 5 do
        if Abs(A[Row, Col]) > MaxAbs then
            MaxAbs := Abs(A[Row, Col]);
  if MaxAbs = 0 then
      raise EArgumentException.Create('CVTOOLGetAffineTransform: empty system');

  for Col := 0 to 5 do
    begin
      Pivot := Col;
      PivotValue := Abs(A[Col, Col]);
      for Row := Col + 1 to 5 do
        if Abs(A[Row, Col]) > PivotValue then
          begin
            Pivot := Row;
            PivotValue := Abs(A[Row, Col]);
          end;

      { The system is degenerate when the pivot is below the rounding noise of
        the coefficients; upstream's LU solve simply reports failure. }
      if PivotValue <= 1E-12 * MaxAbs then
          raise EArgumentException.Create(
        'CVTOOLGetAffineTransform: the three source points are collinear');

      if Pivot <> Col then
        begin
          for J := 0 to 5 do
            begin
              Temp := A[Col, J];
              A[Col, J] := A[Pivot, J];
              A[Pivot, J] := Temp;
            end;
          Temp := B[Col];
          B[Col] := B[Pivot];
          B[Pivot] := Temp;
        end;

      Diag := A[Col, Col];
      for J := Col to 5 do
          A[Col, J] := A[Col, J] / Diag;
      B[Col] := B[Col] / Diag;

      for Row := 0 to 5 do
        if Row <> Col then
          begin
            Factor := A[Row, Col];
            if Factor <> 0 then
              begin
                for J := Col to 5 do
                    A[Row, J] := A[Row, J] - Factor * A[Col, J];
                B[Row] := B[Row] - Factor * B[Col];
              end;
          end;
    end;

  for I := 0 to 5 do
      X[I] := B[I];

  Result.M11 := X[0];
  Result.M12 := X[1];
  Result.M13 := X[2];
  Result.M21 := X[3];
  Result.M22 := X[4];
  Result.M23 := X[5];
end;

function CVTOOLIdentityPerspective: TCVTOOLPerspectiveMatrix;
begin
  Result.M11 := 1;
  Result.M12 := 0;
  Result.M13 := 0;
  Result.M21 := 0;
  Result.M22 := 1;
  Result.M23 := 0;
  Result.M31 := 0;
  Result.M32 := 0;
  Result.M33 := 1;
end;

function CVTOOLPerspectiveDeterminant(
  const M: TCVTOOLPerspectiveMatrix): Double;
begin
  Result := M.M11 * (M.M22 * M.M33 - M.M23 * M.M32) -
    M.M12 * (M.M21 * M.M33 - M.M23 * M.M31) +
    M.M13 * (M.M21 * M.M32 - M.M22 * M.M31);
end;

function CVTOOLPerspectiveApply(const M: TCVTOOLPerspectiveMatrix;
  const X, Y: Double): TCVTOOLPoint2F;
var
  W: Double;
begin
  W := M.M31 * X + M.M32 * Y + M.M33;
  if W = 0 then
    begin
      Result.X := 0;
      Result.Y := 0;
      Exit;
    end;
  Result.X := (M.M11 * X + M.M12 * Y + M.M13) / W;
  Result.Y := (M.M21 * X + M.M22 * Y + M.M23) / W;
end;

function CVTOOLInvertPerspective(
  const M: TCVTOOLPerspectiveMatrix): TCVTOOLPerspectiveMatrix;
var
  D, InvD: Double;
begin
  D := CVTOOLPerspectiveDeterminant(M);
  if D <> 0 then
    InvD := 1.0 / D
  else
    InvD := 0;

  Result.M11 := (M.M22 * M.M33 - M.M23 * M.M32) * InvD;
  Result.M12 := (M.M13 * M.M32 - M.M12 * M.M33) * InvD;
  Result.M13 := (M.M12 * M.M23 - M.M13 * M.M22) * InvD;
  Result.M21 := (M.M23 * M.M31 - M.M21 * M.M33) * InvD;
  Result.M22 := (M.M11 * M.M33 - M.M13 * M.M31) * InvD;
  Result.M23 := (M.M13 * M.M21 - M.M11 * M.M23) * InvD;
  Result.M31 := (M.M21 * M.M32 - M.M22 * M.M31) * InvD;
  Result.M32 := (M.M12 * M.M31 - M.M11 * M.M32) * InvD;
  Result.M33 := (M.M11 * M.M22 - M.M12 * M.M21) * InvD;
end;

function CVTOOLGetPerspectiveTransform(const S0, S1, S2, S3,
  D0, D1, D2, D3: TCVTOOLPoint2F): TCVTOOLPerspectiveMatrix;
var
  A: array [0 .. 7, 0 .. 7] of Double;
  B: array [0 .. 7] of Double;
  Row, Col, Pivot, I, J: Integer;
  PivotValue, Factor, Temp, MaxAbs, Diag: Double;
  X: array [0 .. 7] of Double;

  procedure SetXRow(const R: Integer; const S, D: TCVTOOLPoint2F);
  begin
    A[R, 0] := S.X;
    A[R, 1] := S.Y;
    A[R, 2] := 1;
    A[R, 3] := 0;
    A[R, 4] := 0;
    A[R, 5] := 0;
    A[R, 6] := -S.X * D.X;
    A[R, 7] := -S.Y * D.X;
    B[R] := D.X;
  end;

  procedure SetYRow(const R: Integer; const S, D: TCVTOOLPoint2F);
  begin
    A[R, 0] := 0;
    A[R, 1] := 0;
    A[R, 2] := 0;
    A[R, 3] := S.X;
    A[R, 4] := S.Y;
    A[R, 5] := 1;
    A[R, 6] := -S.X * D.Y;
    A[R, 7] := -S.Y * D.Y;
    B[R] := D.Y;
  end;

begin
  SetXRow(0, S0, D0);
  SetYRow(1, S0, D0);
  SetXRow(2, S1, D1);
  SetYRow(3, S1, D1);
  SetXRow(4, S2, D2);
  SetYRow(5, S2, D2);
  SetXRow(6, S3, D3);
  SetYRow(7, S3, D3);

  MaxAbs := 0;
  for Row := 0 to 7 do
    for Col := 0 to 7 do
        if Abs(A[Row, Col]) > MaxAbs then
            MaxAbs := Abs(A[Row, Col]);
  if MaxAbs = 0 then
      raise EArgumentException.Create(
        'CVTOOLGetPerspectiveTransform: empty system');

  for Col := 0 to 7 do
    begin
      Pivot := Col;
      PivotValue := Abs(A[Col, Col]);
      for Row := Col + 1 to 7 do
        if Abs(A[Row, Col]) > PivotValue then
          begin
            Pivot := Row;
            PivotValue := Abs(A[Row, Col]);
          end;

      if PivotValue <= 1E-12 * MaxAbs then
          raise EArgumentException.Create(
        'CVTOOLGetPerspectiveTransform: degenerate four point system');

      if Pivot <> Col then
        begin
          for J := 0 to 7 do
            begin
              Temp := A[Col, J];
              A[Col, J] := A[Pivot, J];
              A[Pivot, J] := Temp;
            end;
          Temp := B[Col];
          B[Col] := B[Pivot];
          B[Pivot] := Temp;
        end;

      Diag := A[Col, Col];
      for J := Col to 7 do
          A[Col, J] := A[Col, J] / Diag;
      B[Col] := B[Col] / Diag;

      for Row := 0 to 7 do
        if Row <> Col then
          begin
            Factor := A[Row, Col];
            if Factor <> 0 then
              begin
                for J := Col to 7 do
                    A[Row, J] := A[Row, J] - Factor * A[Col, J];
                B[Row] := B[Row] - Factor * B[Col];
              end;
          end;
    end;

  for I := 0 to 7 do
      X[I] := B[I];

  Result.M11 := X[0];
  Result.M12 := X[1];
  Result.M13 := X[2];
  Result.M21 := X[3];
  Result.M22 := X[4];
  Result.M23 := X[5];
  Result.M31 := X[6];
  Result.M32 := X[7];
  Result.M33 := 1;
end;

procedure WarpAffinePlaneTo(const Src, Dst: TRasterPlane8;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean);
var
  Inv: TCVTOOLAffineMatrix;
  Tmp: TRasterPlane8;
  W, H, DW, DH, X, Y: Integer;
  DstRow: PByte;
  ADelta, BDelta: array of Int64;
  X0, Y0, SampleX, SampleY, QX, QY, FX, FY: Int64;
  Ix, Iy, RawIx, RawIy, RoundDelta: Int64;
  W00, W10, W01, W11: Integer;
  V00, V10, V01, V11: Integer;
  Sum, OutV, Q: Int64;
begin
  if Dst = nil then
    Exit;

  { Reading the source while writing the same plane would resample already
    resampled rows. Upstream receives distinct src and dst matrices, so a
    caller that aliases them gets an explicit temporary here. }
  if Src = Dst then
    begin
      Tmp := TRasterPlane8.Create;
      try
        WarpAffinePlaneTo(Src, Tmp, M, DstWidth, DstHeight, Method, Border,
          BorderValue, InverseMap);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (DstWidth <= 0) or (DstHeight <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if InverseMap then
    Inv := M
  else
    Inv := CVTOOLInvertAffine(M);

  W := Src.Width;
  H := Src.Height;
  DW := DstWidth;
  DH := DstHeight;
  Dst.SetSize(DW, DH, 0);

  SetLength(ADelta, DW);
  SetLength(BDelta, DW);
  for X := 0 to DW - 1 do
    begin
      ADelta[X] := CVTOOLAffineFix(Inv.M11 * X);
      BDelta[X] := CVTOOLAffineFix(Inv.M21 * X);
    end;

  if Method = rmNearest then
    RoundDelta := AffineScale div 2
  else
    RoundDelta := AffineScale div TabSize div 2;

  for Y := 0 to DH - 1 do
    begin
      DstRow := Dst.ScanLine[Y];
      X0 := CVTOOLAffineFix(Inv.M12 * Y + Inv.M13) + RoundDelta;
      Y0 := CVTOOLAffineFix(Inv.M22 * Y + Inv.M23) + RoundDelta;

      for X := 0 to DW - 1 do
        begin
          SampleX := X0 + ADelta[X];
          SampleY := Y0 + BDelta[X];

          if Method = rmNearest then
            begin
              Ix := ShortClamp(FloorDivPow2(SampleX, AffineBits));
              Iy := ShortClamp(FloorDivPow2(SampleY, AffineBits));
              if (Ix >= 0) and (Ix < W) and (Iy >= 0) and (Iy < H) then
                DstRow[X] := Src.ScanLine[Integer(Iy)][Integer(Ix)]
              else if Border = bmConstant then
                DstRow[X] := BorderValue
              else
                DstRow[X] := Byte(CVTOOLBorderTap(Src, Ix, Iy, Border,
                  BorderValue));
            end
          else
            begin
              { Fold 1/1024 onto the 1/32 interpolation grid exactly like
                warpAffineBlockline: shift by AB_BITS - INTER_BITS first. }
              QX := FloorDivPow2(SampleX, AffineBits - TabBits);
              QY := FloorDivPow2(SampleY, AffineBits - TabBits);
              RawIx := FloorDivPow2(QX, TabBits);
              RawIy := FloorDivPow2(QY, TabBits);
              { The fraction is taken from the unclamped 1/32 value, because
                upstream fills alpha before packing the coordinate into a
                short. Only the pixel index is saturated. }
              FX := QX - RawIx * TabSize;
              FY := QY - RawIy * TabSize;
              Ix := ShortClamp(RawIx);
              Iy := ShortClamp(RawIy);

              W00 := Integer((TabSize - FX) * (TabSize - FY)) * TabSize;
              W10 := Integer(FX * (TabSize - FY)) * TabSize;
              W01 := Integer((TabSize - FX) * FY) * TabSize;
              W11 := Integer(FX * FY) * TabSize;

              if (Ix >= 0) and (Ix + 1 < W) and (Iy >= 0) and (Iy + 1 < H) then
                begin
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
                  V11 := CVTOOLBorderTap(Src, Ix + 1, Iy + 1, Border,
                    BorderValue);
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

function WarpAffinePlane(const Src: TRasterPlane8;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    WarpAffinePlaneTo(Src, Result, M, DstWidth, DstHeight, Method, Border,
      BorderValue, InverseMap);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure WarpAffineRasterTo(const Src, Dst: TMRaster;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  Tmp: TMRaster;
  X, Y: Integer;
  C: TRColorEntry;
begin
  if Dst = nil then
    Exit;

  if Src = Dst then
    begin
      Tmp := TMRaster.Create;
      try
        WarpAffineRasterTo(Src, Tmp, M, DstWidth, DstHeight, Method, Border,
          BorderColor, InverseMap);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  C := TRColorEntry(BorderColor);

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
    WarpAffinePlaneTo(SrcPlane, PlaneR, M, DstWidth, DstHeight, Method, Border,
      C.R, InverseMap);
    SrcPlane.BuildFromChannel(Src, mpG);
    WarpAffinePlaneTo(SrcPlane, PlaneG, M, DstWidth, DstHeight, Method, Border,
      C.G, InverseMap);
    SrcPlane.BuildFromChannel(Src, mpB);
    WarpAffinePlaneTo(SrcPlane, PlaneB, M, DstWidth, DstHeight, Method, Border,
      C.B, InverseMap);
    SrcPlane.BuildFromChannel(Src, mpA);
    WarpAffinePlaneTo(SrcPlane, PlaneA, M, DstWidth, DstHeight, Method, Border,
      C.A, InverseMap);

    Dst.SetSize(DstWidth, DstHeight, RColor(0, 0, 0, 0));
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

function WarpAffineRaster(const Src: TMRaster;
  const M: TCVTOOLAffineMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean): TMRaster;
begin
  Result := TMRaster.Create;
  try
    WarpAffineRasterTo(Src, Result, M, DstWidth, DstHeight, Method, Border,
      BorderColor, InverseMap);
  except
    DisposeObject(Result);
    raise;
  end;
end;

{ OpenCV clamps the Double coordinate to the int range before cvRound. The
  clamp matters only for a nearly degenerate W; keeping it explicit avoids a
  conversion overflow in that edge case. }
function ClampPerspectiveCoord(const V: Double): Double;
begin
  if V <= -2147483648.0 then
      Result := -2147483648.0
  else if V >= 2147483647.0 then
      Result := 2147483647.0
  else
      Result := V;
end;

procedure WarpPerspectivePlaneTo(const Src, Dst: TRasterPlane8;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean);
var
  Inv: TCVTOOLPerspectiveMatrix;
  Tmp: TRasterPlane8;
  W, H, DW, DH, X, Y: Integer;
  DstRow: PByte;
  Wd, SampleX, SampleY, FixedX, FixedY: Double;
  RawIx, RawIy, FX, FY: Int64;
  Ix, Iy: Int64;
  W00, W10, W01, W11: Integer;
  V00, V10, V01, V11: Integer;
  Sum, OutV, Q: Int64;
begin
  if Dst = nil then
    Exit;

  if Src = Dst then
    begin
      Tmp := TRasterPlane8.Create;
      try
        WarpPerspectivePlaneTo(Src, Tmp, M, DstWidth, DstHeight, Method,
          Border, BorderValue, InverseMap);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) or
    (DstWidth <= 0) or (DstHeight <= 0) then
    begin
      Dst.SetSize(0, 0, 0);
      Exit;
    end;

  if InverseMap then
    Inv := M
  else
    Inv := CVTOOLInvertPerspective(M);

  W := Src.Width;
  H := Src.Height;
  DW := DstWidth;
  DH := DstHeight;
  Dst.SetSize(DW, DH, 0);

  for Y := 0 to DH - 1 do
    begin
      DstRow := Dst.ScanLine[Y];
      for X := 0 to DW - 1 do
        begin
          Wd := Inv.M31 * X + Inv.M32 * Y + Inv.M33;
          { OpenCV sets 1/W to 0 when W is exactly zero, so both sample
            coordinates collapse to zero rather than being left undefined. }
          if Wd = 0 then
            begin
              SampleX := 0;
              SampleY := 0;
            end
          else
            begin
              SampleX := (Inv.M11 * X + Inv.M12 * Y + Inv.M13) / Wd;
              SampleY := (Inv.M21 * X + Inv.M22 * Y + Inv.M23) / Wd;
            end;

          if Method = rmNearest then
            begin
              Ix := ShortClamp(CVTOOLRoundHalfEven(
                ClampPerspectiveCoord(SampleX)));
              Iy := ShortClamp(CVTOOLRoundHalfEven(
                ClampPerspectiveCoord(SampleY)));
              if (Ix >= 0) and (Ix < W) and (Iy >= 0) and (Iy < H) then
                DstRow[X] := Src.ScanLine[Integer(Iy)][Integer(Ix)]
              else
                DstRow[X] := Byte(CVTOOLBorderTap(Src, Ix, Iy, Border,
                  BorderValue));
            end
          else
            begin
              { Match warPerspectiveBlockline: round the homogeneous sample to
                the 1/32 grid, then split the fixed value into an integer pixel
                and a tab index. The split must floor for negative samples. }
              FixedX := ClampPerspectiveCoord(SampleX * TabSize);
              FixedY := ClampPerspectiveCoord(SampleY * TabSize);
              RawIx := FloorDivPow2(CVTOOLRoundHalfEven(FixedX), TabBits);
              RawIy := FloorDivPow2(CVTOOLRoundHalfEven(FixedY), TabBits);
              FX := CVTOOLRoundHalfEven(FixedX) - RawIx * TabSize;
              FY := CVTOOLRoundHalfEven(FixedY) - RawIy * TabSize;
              Ix := ShortClamp(RawIx);
              Iy := ShortClamp(RawIy);

              W00 := Integer((TabSize - FX) * (TabSize - FY)) * TabSize;
              W10 := Integer(FX * (TabSize - FY)) * TabSize;
              W01 := Integer((TabSize - FX) * FY) * TabSize;
              W11 := Integer(FX * FY) * TabSize;

              if (Ix >= 0) and (Ix + 1 < W) and (Iy >= 0) and (Iy + 1 < H) then
                begin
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
                  V11 := CVTOOLBorderTap(Src, Ix + 1, Iy + 1, Border,
                    BorderValue);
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

function WarpPerspectivePlane(const Src: TRasterPlane8;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderValue: Byte; const InverseMap: Boolean): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  try
    WarpPerspectivePlaneTo(Src, Result, M, DstWidth, DstHeight, Method, Border,
      BorderValue, InverseMap);
  except
    DisposeObject(Result);
    raise;
  end;
end;

procedure WarpPerspectiveRasterTo(const Src, Dst: TMRaster;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean);
var
  SrcPlane, PlaneR, PlaneG, PlaneB, PlaneA: TRasterPlane8;
  Tmp: TMRaster;
  X, Y: Integer;
  C: TRColorEntry;
begin
  if Dst = nil then
    Exit;

  if Src = Dst then
    begin
      Tmp := TMRaster.Create;
      try
        WarpPerspectiveRasterTo(Src, Tmp, M, DstWidth, DstHeight, Method,
          Border, BorderColor, InverseMap);
        Dst.Assign(Tmp);
      finally
        DisposeObject(Tmp);
      end;
      Exit;
    end;

  C := TRColorEntry(BorderColor);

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
    WarpPerspectivePlaneTo(SrcPlane, PlaneR, M, DstWidth, DstHeight, Method,
      Border, C.R, InverseMap);
    SrcPlane.BuildFromChannel(Src, mpG);
    WarpPerspectivePlaneTo(SrcPlane, PlaneG, M, DstWidth, DstHeight, Method,
      Border, C.G, InverseMap);
    SrcPlane.BuildFromChannel(Src, mpB);
    WarpPerspectivePlaneTo(SrcPlane, PlaneB, M, DstWidth, DstHeight, Method,
      Border, C.B, InverseMap);
    SrcPlane.BuildFromChannel(Src, mpA);
    WarpPerspectivePlaneTo(SrcPlane, PlaneA, M, DstWidth, DstHeight, Method,
      Border, C.A, InverseMap);

    Dst.SetSize(DstWidth, DstHeight, RColor(0, 0, 0, 0));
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

function WarpPerspectiveRaster(const Src: TMRaster;
  const M: TCVTOOLPerspectiveMatrix; const DstWidth, DstHeight: Integer;
  const Method: TCVTOOLRemapMethod; const Border: TCVTOOLBorderMode;
  const BorderColor: TRColor; const InverseMap: Boolean): TMRaster;
begin
  Result := TMRaster.Create;
  try
    WarpPerspectiveRasterTo(Src, Result, M, DstWidth, DstHeight, Method,
      Border, BorderColor, InverseMap);
  except
    DisposeObject(Result);
    raise;
  end;
end;

end.
