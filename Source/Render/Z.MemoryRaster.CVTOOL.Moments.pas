{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : spatial and central moments of an 8 bit plane, and   * }
{ * the seven Hu invariants.                                                     * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/moments.cpp                             * }
{ *   completeMomentState (line 50), momentsInTile (line 314),                   * }
{ *   moments (line 595), HuMoments (line 709).                                  * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - m_ij is the sum of pixel weight * x^i * y^j over the plane, with x the     * }
{ *   column and y the row. With Binary true every non zero pixel weighs one;    * }
{ *   upstream does this by comparing with zero (255 where non zero) and then    * }
{ *   dividing the ten raw sums by 255, which is the same as counting.           * }
{ * - The centroid is (m10 / m00, m01 / m00) and the central moments follow      * }
{ *   completeMomentState literally, including the asymmetric mu11 chain         * }
{ *   (m11 - m10*cy) and the doubled intermediate before mu21 and mu12.          * }
{ * - Normalised moments are mu_ij / m00^(1 + (i+j)/2), computed as              * }
{ *   mu * (1/m00)^2 and mu30..mu03 * (1/m00)^2 * sqrt(1/|m00|). When |m00| is   * }
{ *   not above DBL_EPSILON the inverse is zero, so the central moments stay     * }
{ *   equal to the raw ones and every normalised moment is zero, exactly like    * }
{ *   upstream.                                                                  * }
{ * - HuMoments writes the seven combinations in the order of the upstream       * }
{ *   source, with the two t terms scaled before the q terms are reassigned.     * }
{ *                                                                              * }
{ * Deviations, deliberate and visible in the output                             * }
{ * - The plane is 8 bit only. 16 bit, float, contour and mask forms are not     * }
{ *   ported. The raster wrapper converts to grey first.                         * }
{ * - No 32 x 32 tiling: the ten raw sums are accumulated directly in Double.    * }
{ *   That is exact for any sum below 2^53, while upstream accumulates integer   * }
{ *   tile sums and then expands them into Double; the difference can only be    * }
{ *   a final rounding step on very large planes.                                * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Only addition and multiplication of exactly representable 8 bit weights    * }
{ *   and small coordinates are used until the central moment division, so the   * }
{ *   tests use literals for small fixtures and compare invariants under         * }
{ *   translation, scaling, rotation and reflection with explicit tolerances.    * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Moments;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  { The ten spatial moments, the seven central moments and the seven normalised
    moments, in the field order of the upstream Moments struct. }
  TCVTOOLMoments = record
    M00, M10, M01, M20, M11, M02, M30, M21, M12, M03: Double;
    Mu20, Mu11, Mu02, Mu30, Mu21, Mu12, Mu03: Double;
    Nu20, Nu11, Nu02, Nu30, Nu21, Nu12, Nu03: Double;
  end;

  TCVTOOLHuMoments = array [0 .. 6] of Double;

{ Moments of the whole plane. An empty plane returns an all zero record, which
  is also what upstream returns for an empty source. Binary counts non zero
  pixels as one instead of using their value. }
function PlaneMoments(const Src: TRasterPlane8;
  const Binary: Boolean): TCVTOOLMoments;

{ Grey conversion, then the same computation. }
function RasterMoments(const Src: TMRaster; const GrayMode: TCVTOOLGrayMode;
  const Binary: Boolean): TCVTOOLMoments;

{ The seven Hu invariants of the given moments. All zero when the moment
  record is all zero, as upstream. }
function HuMomentsOf(const M: TCVTOOLMoments): TCVTOOLHuMoments;

implementation

const
  DblEpsilon = 2.2204460492503131E-16;

function PlaneMoments(const Src: TRasterPlane8;
  const Binary: Boolean): TCVTOOLMoments;
var
  X, Y, W, H: Integer;
  P: Byte;
  V: Double;
  InvM00, Cx, Cy, T11, InvSqrt, S2, S3: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  if (Src = nil) or (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;

  W := Src.Width;
  H := Src.Height;
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        P := Src.ScanLine[Y][X];
        if Binary then
          begin
            if P <> 0 then
                V := 1.0
            else
                V := 0.0;
          end
        else
            V := P;

        Result.M00 := Result.M00 + V;
        Result.M10 := Result.M10 + V * X;
        Result.M01 := Result.M01 + V * Y;
        Result.M20 := Result.M20 + V * X * X;
        Result.M11 := Result.M11 + V * X * Y;
        Result.M02 := Result.M02 + V * Y * Y;
        Result.M30 := Result.M30 + V * X * X * X;
        Result.M21 := Result.M21 + V * X * X * Y;
        Result.M12 := Result.M12 + V * X * Y * Y;
        Result.M03 := Result.M03 + V * Y * Y * Y;
      end;

  InvM00 := 0.0;
  Cx := 0.0;
  Cy := 0.0;
  if Abs(Result.M00) > DblEpsilon then
    begin
      InvM00 := 1.0 / Result.M00;
      Cx := Result.M10 * InvM00;
      Cy := Result.M01 * InvM00;
    end;

  Result.Mu20 := Result.M20 - Result.M10 * Cx;
  Result.Mu11 := Result.M11 - Result.M10 * Cy;
  Result.Mu02 := Result.M02 - Result.M01 * Cy;
  Result.Mu30 := Result.M30 - Cx * (3.0 * Result.Mu20 + Cx * Result.M10);
  T11 := Result.Mu11 + Result.Mu11;
  Result.Mu21 := Result.M21 - Cx * (T11 + Cx * Result.M01) -
    Cy * Result.Mu20;
  Result.Mu12 := Result.M12 - Cy * (T11 + Cy * Result.M10) -
    Cx * Result.Mu02;
  Result.Mu03 := Result.M03 - Cy * (3.0 * Result.Mu02 + Cy * Result.M01);

  InvSqrt := Sqrt(Abs(InvM00));
  S2 := InvM00 * InvM00;
  S3 := S2 * InvSqrt;
  Result.Nu20 := Result.Mu20 * S2;
  Result.Nu11 := Result.Mu11 * S2;
  Result.Nu02 := Result.Mu02 * S2;
  Result.Nu30 := Result.Mu30 * S3;
  Result.Nu21 := Result.Mu21 * S3;
  Result.Nu12 := Result.Mu12 * S3;
  Result.Nu03 := Result.Mu03 * S3;
end;

function RasterMoments(const Src: TMRaster; const GrayMode: TCVTOOLGrayMode;
  const Binary: Boolean): TCVTOOLMoments;
var
  Plane: TRasterPlane8;
begin
  FillChar(Result, SizeOf(Result), 0);
  if Src = nil then
      Exit;
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Src, GrayMode);
    Result := PlaneMoments(Plane, Binary);
  finally
    DisposeObject(Plane);
  end;
end;

function HuMomentsOf(const M: TCVTOOLMoments): TCVTOOLHuMoments;
var
  T0, T1, Q0, Q1, N4, S, D: Double;
begin
  T0 := M.Nu30 + M.Nu12;
  T1 := M.Nu21 + M.Nu03;
  Q0 := T0 * T0;
  Q1 := T1 * T1;
  N4 := 4.0 * M.Nu11;
  S := M.Nu20 + M.Nu02;
  D := M.Nu20 - M.Nu02;

  Result[0] := S;
  Result[1] := D * D + N4 * M.Nu11;
  Result[3] := Q0 + Q1;
  Result[5] := D * (Q0 - Q1) + N4 * T0 * T1;

  T0 := T0 * (Q0 - 3.0 * Q1);
  T1 := T1 * (3.0 * Q0 - Q1);
  Q0 := M.Nu30 - 3.0 * M.Nu12;
  Q1 := 3.0 * M.Nu21 - M.Nu03;

  Result[2] := Q0 * Q0 + Q1 * Q1;
  Result[4] := Q0 * T0 + Q1 * T1;
  Result[6] := Q1 * T0 - Q0 * T1;
end;

end.
