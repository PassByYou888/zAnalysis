{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : Hu-moment contour matching.                          * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/matchcontours.cpp (matchShapes) and     * }
{ * modules/imgproc/src/moments.cpp (contourMoments, completeMomentState).       * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - ContourMoments uses the upstream Green-theorem polygon sums over integer   * }
{ *   pixel centres. An empty or zero-area contour yields an all-zero record.    * }
{ * - HuMomentsOf then supplies the seven raw signed invariants in upstream      * }
{ *   order; MatchShapes applies the same I1/I2/I3 log-domain formulas.          * }
{ * - I1 and I2 sum absolute differences, I3 keeps the largest relative          * }
{ *   difference and is therefore not symmetric.                                 * }
{ * - If exactly one contour has any non-zero Hu invariant, the result is        * }
{ *   DBL_MAX, matching upstream's false-zero guard.                             * }
{ *                                                                              * }
{ * Deliberate deviations                                                        * }
{ * - Public contours are integer TPoint arrays, not float Point2f arrays.       * }
{ * - Invalid method values are impossible at the Pascal enum boundary; the      * }
{ *   upstream StsBadArg branch is therefore not reachable.                      * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.MatchShapes;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Contours,
  Z.MemoryRaster.CVTOOL.Moments;

type
  TCVTOOLShapeMatchMethod = (smmI1, smmI2, smmI3);

{ Polygon moments of a contour, with central and normalised moments filled in. }
function ContourMoments(const C: TCVTOOLContour): TCVTOOLMoments;

{ compare two contours with the upstream CONTOURS_MATCH_I1/I2/I3 formulas. }
function MatchShapes(const A, B: TCVTOOLContour;
  const Method: TCVTOOLShapeMatchMethod): Double;

implementation

const
  DblEpsilon = 2.2204460492503131E-16;
  FltEpsilon = 1.1920929E-7;
  DblMax = 1.7976931348623157E308;

procedure CompleteMoments(var M: TCVTOOLMoments);
var
  InvM00, Cx, Cy, T11, InvSqrt, S2, S3: Double;
begin
  InvM00 := 0.0;
  Cx := 0.0;
  Cy := 0.0;
  if Abs(M.M00) > DblEpsilon then
    begin
      InvM00 := 1.0 / M.M00;
      Cx := M.M10 * InvM00;
      Cy := M.M01 * InvM00;
    end;

  M.Mu20 := M.M20 - M.M10 * Cx;
  M.Mu11 := M.M11 - M.M10 * Cy;
  M.Mu02 := M.M02 - M.M01 * Cy;
  M.Mu30 := M.M30 - Cx * (3.0 * M.Mu20 + Cx * M.M10);
  T11 := M.Mu11 + M.Mu11;
  M.Mu21 := M.M21 - Cx * (T11 + Cx * M.M01) - Cy * M.Mu20;
  M.Mu12 := M.M12 - Cy * (T11 + Cy * M.M10) - Cx * M.Mu02;
  M.Mu03 := M.M03 - Cy * (3.0 * M.Mu02 + Cy * M.M01);

  InvSqrt := Sqrt(Abs(InvM00));
  S2 := InvM00 * InvM00;
  S3 := S2 * InvSqrt;
  M.Nu20 := M.Mu20 * S2;
  M.Nu11 := M.Mu11 * S2;
  M.Nu02 := M.Mu02 * S2;
  M.Nu30 := M.Mu30 * S3;
  M.Nu21 := M.Mu21 * S3;
  M.Nu12 := M.Mu12 * S3;
  M.Nu03 := M.Mu03 * S3;
end;

function ContourMoments(const C: TCVTOOLContour): TCVTOOLMoments;
var
  I: Integer;
  A00, A10, A01, A20, A11, A02, A30, A21, A12, A03: Double;
  Xi, Yi, Xi2, Yi2, Xi_1, Yi_1, Xi_12, Yi_12, Dxy, Xii_1, Yii_1: Double;
  Db1_2, Db1_6, Db1_12, Db1_24, Db1_20, Db1_60: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  if Length(C) = 0 then
      Exit;

  A00 := 0.0;
  A10 := 0.0;
  A01 := 0.0;
  A20 := 0.0;
  A11 := 0.0;
  A02 := 0.0;
  A30 := 0.0;
  A21 := 0.0;
  A12 := 0.0;
  A03 := 0.0;

  Xi_1 := C[High(C)].X;
  Yi_1 := C[High(C)].Y;
  Xi_12 := Xi_1 * Xi_1;
  Yi_12 := Yi_1 * Yi_1;

  for I := 0 to High(C) do
    begin
      Xi := C[I].X;
      Yi := C[I].Y;
      Xi2 := Xi * Xi;
      Yi2 := Yi * Yi;
      Dxy := Xi_1 * Yi - Xi * Yi_1;
      Xii_1 := Xi_1 + Xi;
      Yii_1 := Yi_1 + Yi;

      A00 := A00 + Dxy;
      A10 := A10 + Dxy * Xii_1;
      A01 := A01 + Dxy * Yii_1;
      A20 := A20 + Dxy * (Xi_1 * Xii_1 + Xi2);
      A11 := A11 + Dxy * (Xi_1 * (Yii_1 + Yi_1) + Xi * (Yii_1 + Yi));
      A02 := A02 + Dxy * (Yi_1 * Yii_1 + Yi2);
      A30 := A30 + Dxy * Xii_1 * (Xi_12 + Xi2);
      A03 := A03 + Dxy * Yii_1 * (Yi_12 + Yi2);
      A21 := A21 + Dxy * (Xi_12 * (3.0 * Yi_1 + Yi) +
        2.0 * Xi * Xi_1 * Yii_1 + Xi2 * (Yi_1 + 3.0 * Yi));
      A12 := A12 + Dxy * (Yi_12 * (3.0 * Xi_1 + Xi) +
        2.0 * Yi * Yi_1 * Xii_1 + Yi2 * (Xi_1 + 3.0 * Xi));

      Xi_1 := Xi;
      Yi_1 := Yi;
      Xi_12 := Xi2;
      Yi_12 := Yi2;
    end;

  if Abs(A00) > FltEpsilon then
    begin
      if A00 > 0 then
        begin
          Db1_2 := 0.5;
          Db1_6 := 0.16666666666666666666666666666667;
          Db1_12 := 0.083333333333333333333333333333333;
          Db1_24 := 0.041666666666666666666666666666667;
          Db1_20 := 0.05;
          Db1_60 := 0.016666666666666666666666666666667;
        end
      else
        begin
          Db1_2 := -0.5;
          Db1_6 := -0.16666666666666666666666666666667;
          Db1_12 := -0.083333333333333333333333333333333;
          Db1_24 := -0.041666666666666666666666666666667;
          Db1_20 := -0.05;
          Db1_60 := -0.016666666666666666666666666666667;
        end;

      Result.M00 := A00 * Db1_2;
      Result.M10 := A10 * Db1_6;
      Result.M01 := A01 * Db1_6;
      Result.M20 := A20 * Db1_12;
      Result.M11 := A11 * Db1_24;
      Result.M02 := A02 * Db1_12;
      Result.M30 := A30 * Db1_20;
      Result.M21 := A21 * Db1_60;
      Result.M12 := A12 * Db1_60;
      Result.M03 := A03 * Db1_20;
      CompleteMoments(Result);
    end;
end;

function SignOf(const V: Double): Integer; inline;
begin
  if V > 0 then
      Result := 1
  else if V < 0 then
      Result := -1
  else
      Result := 0;
end;

function MatchShapes(const A, B: TCVTOOLContour;
  const Method: TCVTOOLShapeMatchMethod): Double;
var
  Ma, Mb: TCVTOOLHuMoments;
  I, Sma, Smb: Integer;
  Ama, Amb, Mmm: Double;
  AnyA, AnyB: Boolean;
const
  Eps = 1.0E-5;
begin
  Ma := HuMomentsOf(ContourMoments(A));
  Mb := HuMomentsOf(ContourMoments(B));
  Result := 0.0;
  AnyA := False;
  AnyB := False;

  for I := 0 to 6 do
    begin
      Ama := Abs(Ma[I]);
      Amb := Abs(Mb[I]);
      if Ama > 0 then
          AnyA := True;
      if Amb > 0 then
          AnyB := True;
      Sma := SignOf(Ma[I]);
      Smb := SignOf(Mb[I]);

      if (Ama > Eps) and (Amb > Eps) then
        case Method of
          smmI1:
            begin
              Ama := 1.0 / (Sma * Log10(Ama));
              Amb := 1.0 / (Smb * Log10(Amb));
              Result := Result + Abs(-Ama + Amb);
            end;
          smmI2:
            begin
              Ama := Sma * Log10(Ama);
              Amb := Smb * Log10(Amb);
              Result := Result + Abs(-Ama + Amb);
            end;
          smmI3:
            begin
              Ama := Sma * Log10(Ama);
              Amb := Smb * Log10(Amb);
              Mmm := Abs((Ama - Amb) / Ama);
              if Result < Mmm then
                  Result := Mmm;
            end;
        end;
    end;

  if AnyA <> AnyB then
      Result := DblMax;
end;

end.
