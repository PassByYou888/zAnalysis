{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : minimum circle, minimum rectangle, minimum        * }
{ * triangle, line fit and polygon intersection.                              * }
{ * Source of truth: modules/imgproc/src/shapedescr.cpp (minEnclosingCircle,     * }
{ * findMinEnclosingCircle, findCircle3pts),                                     * }
{ * modules/imgproc/src/rotcalipers.cpp (rotatingCalipers, minAreaRect),         * }
{ * modules/imgproc/src/min_enclosing_triangle.cpp (minEnclosingTriangle),       * }
{ * modules/imgproc/src/linefit.cpp (fitLine2D_wods, robust weight functions),   * }
{ * modules/imgproc/src/intersection.cpp (rotatedRectangleIntersection).         * }
{ * modules/imgproc/src/geometry.cpp (intersectConvexConvex).                   * }
{ *                                                                              * }
{ * Semantics reproduced                                                         * }
{ * - Both minimum routines start from the convex hull of the input contour.     * }
{ * - minEnclosingCircle uses the incremental Welzl-style sweep of upstream:     * }
{ *   an initial diameter, then a second-point and third-point pass. The         * }
{ *   upstream epsilon 1e-4 is added to every computed radius.                   * }
{ * - minAreaRect runs the four-calipers rotating rectangle algorithm and        * }
{ *   returns center, width, height and angle in degrees. The angle follows      * }
{ *   atan2 of the first caliper vector, as in upstream.                         * }
{ * - minEnclosingTriangle follows the upstream hull, tangency advance, gamma    * }
{ *   and local-minimum scan; float point sets build a local monotone hull.      * }
{ * - Empty, one-point, two-point and collinear contours return the same         * }
{ *   degenerate boxes/circles as the upstream entry points.                     * }
{ * - FitLineL2 follows linefit.cpp fitLine2D_wods: mean point plus the          * }
{ *   principal axis of the covariance matrix, with direction normalised.        * }
{ * - FitLine adds the L1, L12, Fair, Huber and Welsch M-estimators through      * }
{ *   the same weighted least-squares covariance step and the upstream weight    * }
{ *   formulas, using twenty deterministic five-point seed subsets.              * }
{ * - RotatedRectangleIntersection follows intersection.cpp: edge crossings,     * }
{ *   containment tests, duplicate removal, the eight-point cap and the          * }
{ *   counter-clockwise ordering pass.                                           * }
{ * - IntersectConvexConvex follows geometry.cpp with a half-plane clipping      * }
{ *   pass; it normalises both rings to counter-clockwise first, reports         * }
{ *   nested pairs as itFull and removes duplicate vertices at the end.          * }
{ *                                                                              * }
{ * Deliberate deviations                                                        * }
{ * - Coordinates stay Double in the public result; upstream returns float       * }
{ *   Point2f/RotatedRect. Tests use a 1e-3 tolerance for this precision class.  * }
{ * - A contour is an open sequence of integer pixel centres, so the first       * }
{ *   point is not repeated. RotatedRect angles are not normalised to a          * }
{ *   particular quadrant; width and height describe the same box when swapped.  * }
{ * - FitLine does not perform upstream's 20 fixed-seed random restarts; it      * }
{ *   uses twenty deterministic five-point seeds, capped seed scoring and        * }
{ *   capped best-line selection, then one IRLS run. It is deterministic but    * }
{ *   can choose a different local minimum on heavily ambiguous data.           * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Shape;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.Contours;

type
  TCVTOOLCircleF = record
    Center: TCVTOOLPointF;
    Radius: Double;
  end;

  { Width and height are side lengths; Angle is degrees. The box centre and
    side vectors follow cv::RotatedRect, not an axis aligned bounding box. }
  TCVTOOLRotatedRect = record
    Center: TCVTOOLPointF;
    Width: Double;
    Height: Double;
    Angle: Double;
  end;

  { A line through Point with a unit Direction, matching the four floats of
    cv::fitLine's L2 result (vx, vy, x0, y0). }
  TCVTOOLLineF = record
    Point: TCVTOOLPointF;
    Direction: TCVTOOLPointF;
  end;

  TCVTOOLPointFArray = array of TCVTOOLPointF;

  { Robust fitting methods supported by FitLine. flmL2 leaves FitLineL2
    unchanged; the other methods use the matching OpenCV M-estimator weights. }
  TCVTOOLFitLineMethod = (flmL2, flmL1, flmL12, flmFair, flmHuber, flmWelsch);

  { Return code of RotatedRectangleIntersection; matches
    cv::RectanglesIntersectTypes. }
  TCVTOOLIntersectionType = (itNone, itPartial, itFull);

  { Overlap polygon returned by the two intersection routines. Points follow
    the counter-clockwise order after duplicate removal. }
  TCVTOOLPolygonIntersection = record
    Status: TCVTOOLIntersectionType;
    Points: TCVTOOLPointFArray;
  end;

  { Minimum-area triangle enclosing a contour. Points are in source order
    returned by the upstream algorithm; Area is the absolute triangle area. }
  TCVTOOLTriangleF = record
    Points: array[0..2] of TCVTOOLPointF;
    Area: Double;
  end;

function MinEnclosingCircle(const C: TCVTOOLContour): TCVTOOLCircleF;

function MinAreaRect(const C: TCVTOOLContour): TCVTOOLRotatedRect;

function FitLineL2(const C: TCVTOOLContour): TCVTOOLLineF;

{ Robust cv::fitLine for the supplied M-estimator. Param is the Fair/Huber/Welsch
  tuning constant (0 selects the upstream default); Reps/Aeps are the relative
  point and angle convergence thresholds. L2 delegates to FitLineL2. }
function FitLine(const C: TCVTOOLContour;
  const Method: TCVTOOLFitLineMethod = flmL2;
  const Param: Double = 0; const Reps: Double = 0.05;
  const Aeps: Double = 0.01): TCVTOOLLineF;

{ Four vertices of a rotated rectangle in cv::boxPoints order. }
function BoxPoints(const R: TCVTOOLRotatedRect): TCVTOOLPointFArray;

{ Intersection of two rotated rectangles, matching
  cv::rotatedRectangleIntersection. Empty rectangles return itNone. }
function RotatedRectangleIntersection(const R1, R2: TCVTOOLRotatedRect):
  TCVTOOLPolygonIntersection;

{ Intersection of two convex polygons, following the result convention of
  cv::intersectConvexConvex. Inputs are closed implicitly; clockwise rings are
  reversed. The result is empty for a disjoint pair, itFull when one polygon is
  contained in the other, and itPartial when the boundaries cross. HandleNested
  is the upstream switch: False reports a contained pair as itNone. Points are
  counter-clockwise and duplicate vertices are removed. }
function IntersectConvexConvex(const A, B: TCVTOOLPointFArray;
  const HandleNested: Boolean = True): TCVTOOLPolygonIntersection; overload;
function IntersectConvexConvex(const A, B: TCVTOOLContour;
  const HandleNested: Boolean = True): TCVTOOLPolygonIntersection; overload;

{ Minimum-area triangle enclosing a contour or a float point set, following the
  linear minEnclosingTriangle algorithm of
  modules/imgproc/src/min_enclosing_triangle.cpp. Both overloads reduce the
  input to its convex hull; empty input returns an all-zero triangle with
  Area 0. }
function MinEnclosingTriangle(const C: TCVTOOLContour):
  TCVTOOLTriangleF; overload;
function MinEnclosingTriangle(const P: TCVTOOLPointFArray):
  TCVTOOLTriangleF; overload;

{ Direct least-squares ellipse fit using the normalized algebraic system of
  cv::fitEllipse. Requires at least five points; raises EArgumentException for
  a shorter or degenerate contour. Width/Height and Angle follow the
  cv::RotatedRect convention. }
function FitEllipse(const C: TCVTOOLContour): TCVTOOLRotatedRect;

implementation

const
  ShapeEps = 1.0e-4;

type
  TPointFArray = array of TCVTOOLPointF;
  TDoubleArray = array of Double;
  TPolygonPoints = array[0..7] of TCVTOOLPointF;

function EmptyCircle: TCVTOOLCircleF;
begin
  Result.Center.X := 0.0;
  Result.Center.Y := 0.0;
  Result.Radius := 0.0;
end;

function EmptyRect: TCVTOOLRotatedRect;
begin
  Result.Center.X := 0.0;
  Result.Center.Y := 0.0;
  Result.Width := 0.0;
  Result.Height := 0.0;
  Result.Angle := 0.0;
end;

function DistanceF(const A, B: TCVTOOLPointF): Double; inline;
var
  DX, DY: Double;
begin
  DX := A.X - B.X;
  DY := A.Y - B.Y;
  Result := Sqrt(DX * DX + DY * DY);
end;

procedure Circle3Pts(const P0, P1, P2: TCVTOOLPointF;
  out Center: TCVTOOLPointF; out Radius: Double);
var
  V1X, V1Y, V2X, V2Y, C1, C2, Det, CX, CY: Double;
  D1, D2, D3: Double;
begin
  V1X := P1.X - P0.X;
  V1Y := P1.Y - P0.Y;
  V2X := P2.X - P0.X;
  V2Y := P2.Y - P0.Y;
  C1 := ((P0.X + P1.X) * 0.5) * V1X + ((P0.Y + P1.Y) * 0.5) * V1Y;
  C2 := ((P0.X + P2.X) * 0.5) * V2X + ((P0.Y + P2.Y) * 0.5) * V2Y;
  Det := V1X * V2Y - V1Y * V2X;
  if Abs(Det) <= ShapeEps then
    begin
      D1 := DistanceF(P0, P1);
      D2 := DistanceF(P0, P2);
      D3 := DistanceF(P1, P2);
      if (D1 >= D2) and (D1 >= D3) then
        begin
          Center.X := (P0.X + P1.X) * 0.5;
          Center.Y := (P0.Y + P1.Y) * 0.5;
          Radius := D1 * 0.5 + ShapeEps;
        end
      else if (D2 >= D1) and (D2 >= D3) then
        begin
          Center.X := (P0.X + P2.X) * 0.5;
          Center.Y := (P0.Y + P2.Y) * 0.5;
          Radius := D2 * 0.5 + ShapeEps;
        end
      else
        begin
          Center.X := (P1.X + P2.X) * 0.5;
          Center.Y := (P1.Y + P2.Y) * 0.5;
          Radius := D3 * 0.5 + ShapeEps;
        end;
      Exit;
    end;

  CX := (C1 * V2Y - C2 * V1Y) / Det;
  CY := (V1X * C2 - V2X * C1) / Det;
  Center.X := CX;
  Center.Y := CY;
  Radius := Sqrt(Sqr(CX - P0.X) + Sqr(CY - P0.Y)) + ShapeEps;
end;

function FindThirdPoint(const Pts: TPointFArray;
  const I, J: Integer): TCVTOOLCircleF;
var
  K: Integer;
  C, NC: TCVTOOLPointF;
  R, NR: Double;
begin
  C.X := (Pts[J].X + Pts[I].X) * 0.5;
  C.Y := (Pts[J].Y + Pts[I].Y) * 0.5;
  R := DistanceF(Pts[I], Pts[J]) * 0.5 + ShapeEps;
  for K := 0 to J - 1 do
    begin
      if DistanceF(C, Pts[K]) < R then
          Continue;
      Circle3Pts(Pts[I], Pts[J], Pts[K], NC, NR);
      if NR > 0 then
        begin
          R := NR;
          C := NC;
        end;
    end;
  Result.Center := C;
  Result.Radius := R;
end;

function FindSecondPoint(const Pts: TPointFArray; const I: Integer): TCVTOOLCircleF;
var
  J: Integer;
  C, NC: TCVTOOLPointF;
  R, NR: Double;
  One: TCVTOOLCircleF;
begin
  C.X := (Pts[0].X + Pts[I].X) * 0.5;
  C.Y := (Pts[0].Y + Pts[I].Y) * 0.5;
  R := DistanceF(Pts[0], Pts[I]) * 0.5 + ShapeEps;
  for J := 1 to I - 1 do
    begin
      if DistanceF(C, Pts[J]) < R then
          Continue;
      One := FindThirdPoint(Pts, I, J);
      NC := One.Center;
      NR := One.Radius;
      if NR > 0 then
        begin
          R := NR;
          C := NC;
        end;
    end;
  Result.Center := C;
  Result.Radius := R;
end;

function MinEnclosingCircle(const C: TCVTOOLContour): TCVTOOLCircleF;
var
  H: TCVTOOLContour;
  Pts: TPointFArray;
  I, N: Integer;
  D: Double;
begin
  Result := EmptyCircle;
  if Length(C) = 0 then
      Exit;
  if Length(C) = 1 then
    begin
      Result.Center.X := C[0].X;
      Result.Center.Y := C[0].Y;
      Result.Radius := ShapeEps;
      Exit;
    end;

  H := ConvexHull(C);
  N := Length(H);
  if N = 0 then
    begin
      SetLength(H, Length(C));
      for I := 0 to High(C) do
          H[I] := C[I];
      N := Length(H);
    end;
  if N = 1 then
    begin
      Result.Center.X := H[0].X;
      Result.Center.Y := H[0].Y;
      Result.Radius := ShapeEps;
      Exit;
    end;
  if N = 2 then
    begin
      Result.Center.X := (H[0].X + H[1].X) * 0.5;
      Result.Center.Y := (H[0].Y + H[1].Y) * 0.5;
      Result.Radius := Sqrt(Sqr(H[0].X - H[1].X) + Sqr(H[0].Y - H[1].Y)) *
        0.5 + ShapeEps;
      Exit;
    end;

  SetLength(Pts, N);
  for I := 0 to N - 1 do
    begin
      Pts[I].X := H[I].X;
      Pts[I].Y := H[I].Y;
    end;

  Result.Center.X := (Pts[0].X + Pts[1].X) * 0.5;
  Result.Center.Y := (Pts[0].Y + Pts[1].Y) * 0.5;
  Result.Radius := DistanceF(Pts[0], Pts[1]) * 0.5 + ShapeEps;

  for I := 2 to N - 1 do
    begin
      D := DistanceF(Pts[I], Result.Center);
      if D < Result.Radius then
          Continue;
      Result := FindSecondPoint(Pts, I);
    end;
end;

procedure Rotate90CW(const In_: TCVTOOLPointF; out Out_: TCVTOOLPointF); inline;
begin
  Out_.X := In_.Y;
  Out_.Y := -In_.X;
end;

procedure Rotate90CCW(const In_: TCVTOOLPointF; out Out_: TCVTOOLPointF); inline;
begin
  Out_.X := -In_.Y;
  Out_.Y := In_.X;
end;

procedure Rotate180(const In_: TCVTOOLPointF; out Out_: TCVTOOLPointF); inline;
begin
  Out_.X := -In_.X;
  Out_.Y := -In_.Y;
end;

function FirstVecIsRight(const V1, V2: TCVTOOLPointF): Boolean; inline;
var
  T: TCVTOOLPointF;
begin
  Rotate90CW(V1, T);
  Result := T.X * V2.X + T.Y * V2.Y < 0;
end;

function DegenerateRect(const H: TCVTOOLContour): TCVTOOLRotatedRect;
var
  I, J, BestI, BestJ: Integer;
  D, Best: Double;
begin
  Result := EmptyRect;
  if Length(H) = 0 then
      Exit;
  if Length(H) = 1 then
    begin
      Result.Center.X := H[0].X;
      Result.Center.Y := H[0].Y;
      Exit;
    end;

  BestI := 0;
  BestJ := 1;
  Best := -1.0;
  for I := 0 to High(H) - 1 do
    for J := I + 1 to High(H) do
      begin
        D := Sqr(H[J].X - H[I].X) + Sqr(H[J].Y - H[I].Y);
        if D > Best then
          begin
            Best := D;
            BestI := I;
            BestJ := J;
          end;
      end;
  Result.Center.X := (H[BestI].X + H[BestJ].X) * 0.5;
  Result.Center.Y := (H[BestI].Y + H[BestJ].Y) * 0.5;
  Result.Width := Sqrt(Best);
  Result.Angle := ArcTan2(H[BestJ].Y - H[BestI].Y,
    H[BestJ].X - H[BestI].X) * 180.0 / Pi;
end;

function MinAreaRect(const C: TCVTOOLContour): TCVTOOLRotatedRect;
var
  H: TCVTOOLContour;
  Pts, Vect, RotVect: TPointFArray;
  InvLen: array of Double;
  N, I, K, MainEl, LeftIdx, BottomIdx, Seq0, Seq1, Seq2, Seq3: Integer;
  BaseA, BaseB, LeadX, LeadY, Width, Height, Area, MinArea: Double;
  BestWidth, BestHeight: Double;
  Orientation, Convexity, AX, AY, BX, BY: Double;
  A1, B1, A2, B2, C1, C2, Det, PX, PY, V1X, V1Y, V2X, V2Y: Double;
  Next: Integer;
begin
  Result := EmptyRect;
  if Length(C) = 0 then
      Exit;

  H := ConvexHull(C);
  N := Length(H);
  if N = 0 then
    begin
      SetLength(H, Length(C));
      for I := 0 to High(C) do
          H[I] := C[I];
      N := Length(H);
    end;
  if N <= 2 then
      Exit(DegenerateRect(H));

  SetLength(Pts, N);
  SetLength(Vect, N);
  SetLength(InvLen, N);
  for I := 0 to N - 1 do
    begin
      Pts[I].X := H[I].X;
      Pts[I].Y := H[I].Y;
    end;

  for I := 0 to N - 1 do
    begin
      Next := (I + 1) mod N;
      Vect[I].X := Pts[Next].X - Pts[I].X;
      Vect[I].Y := Pts[Next].Y - Pts[I].Y;
      if (Vect[I].X = 0) and (Vect[I].Y = 0) then
          InvLen[I] := 0.0
      else
          InvLen[I] := 1.0 / Sqrt(Vect[I].X * Vect[I].X +
            Vect[I].Y * Vect[I].Y);
    end;

  AX := Vect[N - 1].X;
  AY := Vect[N - 1].Y;
  Orientation := 0.0;
  for I := 0 to N - 1 do
    begin
      BX := Vect[I].X;
      BY := Vect[I].Y;
      Convexity := AX * BY - AY * BX;
      if Convexity <> 0 then
        begin
          if Convexity > 0 then
              Orientation := 1.0
          else
              Orientation := -1.0;
          Break;
        end;
      AX := BX;
      AY := BY;
    end;
  if Orientation = 0 then
      Exit(DegenerateRect(H));

  BaseA := Orientation;
  BaseB := 0.0;
  LeftIdx := 0;
  BottomIdx := 0;
  for I := 0 to N - 1 do
    begin
      if Pts[I].X < Pts[LeftIdx].X then
          LeftIdx := I;
      if Pts[I].Y < Pts[BottomIdx].Y then
          BottomIdx := I;
    end;

  Seq0 := BottomIdx;
  Seq1 := 0;
  Seq2 := 0;
  Seq3 := LeftIdx;
  for I := 0 to N - 1 do
    begin
      if Pts[I].X > Pts[Seq1].X then
          Seq1 := I;
      if Pts[I].Y > Pts[Seq2].Y then
          Seq2 := I;
    end;

  MinArea := 1.7e38;
  BestWidth := 0.0;
  BestHeight := 0.0;
  SetLength(RotVect, 4);
  for K := 0 to N - 1 do
    begin
      RotVect[0] := Vect[Seq0];
      Rotate90CW(Vect[Seq1], RotVect[1]);
      Rotate180(Vect[Seq2], RotVect[2]);
      Rotate90CCW(Vect[Seq3], RotVect[3]);
      MainEl := 0;
      for I := 1 to 3 do
          if FirstVecIsRight(RotVect[I], RotVect[MainEl]) then
              MainEl := I;

      case MainEl of
        0:
          begin
            BaseA := Vect[Seq0].X * InvLen[Seq0];
            BaseB := Vect[Seq0].Y * InvLen[Seq0];
          end;
        1:
          begin
            LeadX := Vect[Seq1].X * InvLen[Seq1];
            LeadY := Vect[Seq1].Y * InvLen[Seq1];
            BaseA := LeadY;
            BaseB := -LeadX;
          end;
        2:
          begin
            BaseA := -Vect[Seq2].X * InvLen[Seq2];
            BaseB := -Vect[Seq2].Y * InvLen[Seq2];
          end;
      else
        begin
          LeadX := Vect[Seq3].X * InvLen[Seq3];
          LeadY := Vect[Seq3].Y * InvLen[Seq3];
          BaseA := -LeadY;
          BaseB := LeadX;
        end;
      end;

      case MainEl of
        0: Inc(Seq0);
        1: Inc(Seq1);
        2: Inc(Seq2);
        3: Inc(Seq3);
      end;
      case MainEl of
        0: if Seq0 = N then Seq0 := 0;
        1: if Seq1 = N then Seq1 := 0;
        2: if Seq2 = N then Seq2 := 0;
        3: if Seq3 = N then Seq3 := 0;
      end;

      Width := (Pts[Seq1].X - Pts[Seq3].X) * BaseA +
        (Pts[Seq1].Y - Pts[Seq3].Y) * BaseB;
      Height := -(Pts[Seq2].X - Pts[Seq0].X) * BaseB +
        (Pts[Seq2].Y - Pts[Seq0].Y) * BaseA;
      Area := Abs(Width * Height);
      if Area <= MinArea then
        begin
          MinArea := Area;
          LeftIdx := Seq3;
          BottomIdx := Seq0;
          A1 := BaseA;
          B1 := BaseB;
          BestWidth := Width;
          BestHeight := Height;
        end;
    end;

  if MinArea >= 1.7e38 then
      Exit(DegenerateRect(H));

  { A1/B1 is the first side direction; BestWidth and BestHeight are its
    extent and the perpendicular extent from the selected caliper position. }
  A2 := -B1;
  B2 := A1;
  Det := A1 * B2 - A2 * B1;
  if Abs(Det) < 1e-12 then
      Exit(DegenerateRect(H));
  C1 := A1 * Pts[LeftIdx].X + Pts[LeftIdx].Y * B1;
  C2 := A2 * Pts[BottomIdx].X + Pts[BottomIdx].Y * B2;
  PX := (C1 * B2 - C2 * B1) / Det;
  PY := (A1 * C2 - A2 * C1) / Det;
  V1X := A1 * BestWidth;
  V1Y := B1 * BestWidth;
  V2X := A2 * BestHeight;
  V2Y := B2 * BestHeight;

  Result.Center.X := PX + (V1X + V2X) * 0.5;
  Result.Center.Y := PY + (V1Y + V2Y) * 0.5;
  Result.Width := Sqrt(V1X * V1X + V1Y * V1Y);
  Result.Height := Sqrt(V2X * V2X + V2Y * V2Y);
  Result.Angle := ArcTan2(V1Y, V1X) * 180.0 / Pi;
end;

function FitLineL2(const C: TCVTOOLContour): TCVTOOLLineF;
var
  I: Integer;
  SumX, SumY, SumX2, SumY2, SumXY, W: Double;
  Dx2, Dy2, Dxy, T: Double;
begin
  Result.Point.X := 0.0;
  Result.Point.Y := 0.0;
  Result.Direction.X := 0.0;
  Result.Direction.Y := 0.0;
  if Length(C) = 0 then
      Exit;

  SumX := 0.0;
  SumY := 0.0;
  SumX2 := 0.0;
  SumY2 := 0.0;
  SumXY := 0.0;
  for I := 0 to High(C) do
    begin
      SumX := SumX + C[I].X;
      SumY := SumY + C[I].Y;
      SumX2 := SumX2 + C[I].X * C[I].X;
      SumY2 := SumY2 + C[I].Y * C[I].Y;
      SumXY := SumXY + C[I].X * C[I].Y;
    end;
  W := Length(C);
  SumX := SumX / W;
  SumY := SumY / W;
  SumX2 := SumX2 / W;
  SumY2 := SumY2 / W;
  SumXY := SumXY / W;
  Dx2 := SumX2 - SumX * SumX;
  Dy2 := SumY2 - SumY * SumY;
  Dxy := SumXY - SumX * SumY;
  T := ArcTan2(2.0 * Dxy, Dx2 - Dy2) / 2.0;
  Result.Point.X := SumX;
  Result.Point.Y := SumY;
  Result.Direction.X := Cos(T);
  Result.Direction.Y := Sin(T);
end;

{ Weighted covariance line fit, the same covariance step as fitLine2D_wods. }
function FitLineWeighted(const C: TCVTOOLContour;
  const Weights: TDoubleArray): TCVTOOLLineF;
var
  I: Integer;
  SumX, SumY, SumX2, SumY2, SumXY, W, WI: Double;
  Dx2, Dy2, Dxy, T: Double;
begin
  Result.Point.X := 0.0;
  Result.Point.Y := 0.0;
  Result.Direction.X := 0.0;
  Result.Direction.Y := 0.0;
  if Length(C) = 0 then
      Exit;

  SumX := 0.0;
  SumY := 0.0;
  SumX2 := 0.0;
  SumY2 := 0.0;
  SumXY := 0.0;
  W := 0.0;
  for I := 0 to High(C) do
    begin
      if Length(Weights) = Length(C) then
          WI := Weights[I]
      else
          WI := 1.0;
      SumX := SumX + WI * C[I].X;
      SumY := SumY + WI * C[I].Y;
      SumX2 := SumX2 + WI * C[I].X * C[I].X;
      SumY2 := SumY2 + WI * C[I].Y * C[I].Y;
      SumXY := SumXY + WI * C[I].X * C[I].Y;
      W := W + WI;
    end;
  if W <= 0.0 then
      Exit;

  SumX := SumX / W;
  SumY := SumY / W;
  SumX2 := SumX2 / W;
  SumY2 := SumY2 / W;
  SumXY := SumXY / W;
  Dx2 := SumX2 - SumX * SumX;
  Dy2 := SumY2 - SumY * SumY;
  Dxy := SumXY - SumX * SumY;
  T := ArcTan2(2.0 * Dxy, Dx2 - Dy2) / 2.0;
  Result.Point.X := SumX;
  Result.Point.Y := SumY;
  Result.Direction.X := Cos(T);
  Result.Direction.Y := Sin(T);
end;

function LineDistances(const C: TCVTOOLContour;
  const L: TCVTOOLLineF): TDoubleArray;
var
  I: Integer;
  NX, NY, DX, DY: Double;
begin
  SetLength(Result, Length(C));
  NX := L.Direction.Y;
  NY := -L.Direction.X;
  for I := 0 to High(C) do
    begin
      DX := C[I].X - L.Point.X;
      DY := C[I].Y - L.Point.Y;
      Result[I] := Abs(NX * DX + NY * DY);
    end;
end;

{ The five upstream weight functions.  Distances are already unsigned. }
procedure BuildLineWeights(const D: TDoubleArray;
  const Method: TCVTOOLFitLineMethod; const Param: Double;
  var W: TDoubleArray);
const
  WeightEps = 1.0e-6;
var
  I: Integer;
  C, Sum: Double;
begin
  SetLength(W, Length(D));
  C := Param;
  if C <= 0.0 then
    begin
      case Method of
        flmFair: C := 1.0 / 1.3998;
        flmWelsch: C := 1.0 / 2.9846;
        flmHuber: C := 1.345;
      else
        C := 0.0;
      end;
    end;
  for I := 0 to High(D) do
      case Method of
        flmL1: W[I] := 1.0 / Max(D[I], WeightEps);
        flmL12: W[I] := 1.0 / Sqrt(1.0 + D[I] * D[I] * 0.5);
        flmFair: W[I] := 1.0 / (1.0 + D[I] * C);
        flmHuber:
          if D[I] < C then
              W[I] := 1.0
          else
              W[I] := C / Max(D[I], WeightEps);
        flmWelsch: W[I] := Exp(-D[I] * D[I] * C * C);
      else
        W[I] := 1.0;
      end;
  Sum := 0.0;
  for I := 0 to High(W) do
      Sum := Sum + W[I];
  if Sum > WeightEps then
    begin
      for I := 0 to High(W) do
          W[I] := W[I] / Sum;
    end
  else
    begin
      for I := 0 to High(W) do
          W[I] := 1.0;
    end;
end;

function CappedDistanceSum(const D: TDoubleArray; const Cap: Double): Double;
var
  I: Integer;
begin
  Result := 0.0;
  for I := 0 to High(D) do
      Result := Result + Min(D[I], Cap);
end;

function FitLine(const C: TCVTOOLContour; const Method: TCVTOOLFitLineMethod;
  const Param, Reps, Aeps: Double): TCVTOOLLineF;
var
  I, K, Count, Idx, N: Integer;
  W: TDoubleArray;
  D: TDoubleArray;
  Current, Best, SeedLine, BestSeed, Prev: TCVTOOLLineF;
  CurrentErr, BestErr, SeedErr, BestSeedErr: Double;
  Dot, Angle, MaxMove, RepsV, AepsV: Double;
  State: UInt64;
begin
  Result := FitLineL2(C);
  if (Method = flmL2) or (Length(C) = 0) then
      Exit;

  RepsV := Reps;
  if RepsV <= 0.0 then
      RepsV := 1.0;
  AepsV := Aeps;
  if AepsV <= 0.0 then
      AepsV := 0.01;

  N := Length(C);
  BestSeedErr := 1.0e30;
  BestSeed := Result;
  if N <= 5 then
    begin
      SetLength(W, N);
      for I := 0 to High(W) do
          W[I] := 1.0;
      BestSeed := FitLineWeighted(C, W);
    end
  else
    begin
      State := 123456789;
      for K := 0 to 19 do
        begin
          SetLength(W, N);
          for I := 0 to High(W) do
              W[I] := 0.0;
          Count := 0;
          while Count < 5 do
            begin
              State := State * UInt64(1664525) + UInt64(1013904223);
              Idx := Integer(State mod UInt64(N));
              if W[Idx] = 0.0 then
                begin
                  W[Idx] := 1.0;
                  Inc(Count);
                end;
            end;
          SeedLine := FitLineWeighted(C, W);
          D := LineDistances(C, SeedLine);
          SeedErr := CappedDistanceSum(D, 3.0);
          if SeedErr < BestSeedErr then
            begin
              BestSeedErr := SeedErr;
              BestSeed := SeedLine;
            end;
        end;
    end;

  SetLength(W, N);
  for I := 0 to High(W) do
      W[I] := 1.0;
  Current := FitLineWeighted(C, W);
  if BestSeedErr < 1.0e30 then
      Current := BestSeed;
  D := LineDistances(C, Current);
  Best := Current;
  BestErr := CappedDistanceSum(D, 3.0);

  for K := 0 to 29 do
    begin
      Prev := Current;
      BuildLineWeights(D, Method, Param, W);
      Current := FitLineWeighted(C, W);
      D := LineDistances(C, Current);
      CurrentErr := CappedDistanceSum(D, 3.0);
      if CurrentErr < BestErr then
        begin
          BestErr := CurrentErr;
          Best := Current;
        end;

      Dot := Prev.Direction.X * Current.Direction.X +
        Prev.Direction.Y * Current.Direction.Y;
      Dot := Max(-1.0, Min(1.0, Dot));
      Angle := ArcCos(Dot);
      MaxMove := Max(Abs(Current.Point.X - Prev.Point.X),
        Abs(Current.Point.Y - Prev.Point.Y));
      if (K > 0) and (Angle < AepsV) and (MaxMove < RepsV) then
          Break;
    end;
  Result := Best;
end;


function BoxPoints(const R: TCVTOOLRotatedRect): TCVTOOLPointFArray;
var
  CA, SA, DX, DY, EX, EY: Double;
begin
  SetLength(Result, 4);
  CA := Cos(R.Angle * Pi / 180.0);
  SA := Sin(R.Angle * Pi / 180.0);
  DX := CA * 0.5 * R.Width;
  DY := SA * 0.5 * R.Width;
  EX := SA * 0.5 * R.Height;
  EY := -CA * 0.5 * R.Height;

  Result[0].X := R.Center.X - DX - EX;
  Result[0].Y := R.Center.Y - DY - EY;
  Result[1].X := R.Center.X - DX + EX;
  Result[1].Y := R.Center.Y - DY + EY;
  Result[2].X := R.Center.X + DX + EX;
  Result[2].Y := R.Center.Y + DY + EY;
  Result[3].X := R.Center.X + DX - EX;
  Result[3].Y := R.Center.Y + DY - EY;
end;

function PointDistanceSqr(const A, B: TCVTOOLPointF): Double; inline;
begin
  Result := Sqr(A.X - B.X) + Sqr(A.Y - B.Y);
end;

function CrossPointF(const A, B: TCVTOOLPointF): Double; inline;
begin
  Result := A.X * B.Y - A.Y * B.X;
end;

function IsOnPositiveSide(const LineVec, LinePt, P: TCVTOOLPointF): Boolean; inline;
begin
  Result := LineVec.Y * (LinePt.X - P.X) >= LineVec.X * (LinePt.Y - P.Y);
end;

function CrossComponents(const AX, AY, BX, BY: Double): Double; inline;
begin
  Result := AX * BY - AY * BX;
end;

function PolygonSignedAreaF(const P: TCVTOOLPointFArray): Double;
var
  I, J: Integer;
begin
  Result := 0.0;
  if Length(P) < 3 then
      Exit;
  for I := 0 to High(P) do
    begin
      J := (I + 1) mod Length(P);
      Result := Result + P[I].X * P[J].Y - P[J].X * P[I].Y;
    end;
  Result := Result * 0.5;
end;

function PolygonEpsilon(const A, B: TCVTOOLPointFArray): Double;
var
  I: Integer;
  MinX, MinY, MaxX, MaxY, Span: Double;
begin
  MinX := 0.0;
  MinY := 0.0;
  MaxX := 0.0;
  MaxY := 0.0;
  if Length(A) > 0 then
    begin
      MinX := A[0].X;
      MaxX := A[0].X;
      MinY := A[0].Y;
      MaxY := A[0].Y;
    end;
  for I := 0 to High(A) do
    begin
      MinX := Min(MinX, A[I].X);
      MaxX := Max(MaxX, A[I].X);
      MinY := Min(MinY, A[I].Y);
      MaxY := Max(MaxY, A[I].Y);
    end;
  for I := 0 to High(B) do
    begin
      MinX := Min(MinX, B[I].X);
      MaxX := Max(MaxX, B[I].X);
      MinY := Min(MinY, B[I].Y);
      MaxY := Max(MaxY, B[I].Y);
    end;
  Span := Max(MaxX - MinX, MaxY - MinY);
  Result := 1.0e-9 * Max(1.0, Span);
end;

function CopyPolygonCCW(const P: TCVTOOLPointFArray): TCVTOOLPointFArray;
var
  I, J: Integer;
  Tmp: TCVTOOLPointF;
begin
  Result := Copy(P);
  if PolygonSignedAreaF(Result) < 0.0 then
    begin
      I := 0;
      J := High(Result);
      while I < J do
        begin
          Tmp := Result[I];
          Result[I] := Result[J];
          Result[J] := Tmp;
          Inc(I);
          Dec(J);
        end;
    end;
end;

procedure AddPointF(var P: TCVTOOLPointFArray; const Q: TCVTOOLPointF);
begin
  SetLength(P, Length(P) + 1);
  P[High(P)] := Q;
end;

function CleanPolygon(const P: TCVTOOLPointFArray; const Eps: Double):
  TCVTOOLPointFArray;
var
  I: Integer;
begin
  SetLength(Result, 0);
  for I := 0 to High(P) do
    begin
      if (Length(Result) = 0) or
        (PointDistanceSqr(Result[High(Result)], P[I]) > Sqr(Eps)) then
          AddPointF(Result, P[I]);
    end;
  while (Length(Result) > 1) and
    (PointDistanceSqr(Result[0], Result[High(Result)]) <= Sqr(Eps)) do
      SetLength(Result, Length(Result) - 1);
end;

function ClipByHalfPlane(const Subject: TCVTOOLPointFArray;
  const LineA, LineB: TCVTOOLPointF; const Eps: Double):
  TCVTOOLPointFArray;
var
  I, N: Integer;
  Prev, Cur, Delta, ClipDelta, Hit: TCVTOOLPointF;
  PrevInside, CurInside: Boolean;
  Denom, T: Double;
begin
  SetLength(Result, 0);
  N := Length(Subject);
  if N = 0 then
      Exit;
  ClipDelta.X := LineB.X - LineA.X;
  ClipDelta.Y := LineB.Y - LineA.Y;
  Prev := Subject[N - 1];
  PrevInside := CrossComponents(ClipDelta.X, ClipDelta.Y,
    Prev.X - LineA.X, Prev.Y - LineA.Y) >= -Eps;
  for I := 0 to N - 1 do
    begin
      Cur := Subject[I];
      CurInside := CrossComponents(ClipDelta.X, ClipDelta.Y,
        Cur.X - LineA.X, Cur.Y - LineA.Y) >= -Eps;

      Delta.X := Cur.X - Prev.X;
      Delta.Y := Cur.Y - Prev.Y;
      Denom := CrossPointF(Delta, ClipDelta);
      if CurInside <> PrevInside then
        begin
          if Abs(Denom) > 1.0e-18 then
            begin
              T := CrossComponents(LineA.X - Prev.X, LineA.Y - Prev.Y,
                ClipDelta.X, ClipDelta.Y) / Denom;
              if (T >= 0.0) and (T <= 1.0) then
                begin
                  Hit.X := Prev.X + Delta.X * T;
                  Hit.Y := Prev.Y + Delta.Y * T;
                  AddPointF(Result, Hit);
                end;
            end;
        end;
      if CurInside then
          AddPointF(Result, Cur);
      Prev := Cur;
      PrevInside := CurInside;
    end;
end;

function RotatedRectangleIntersection(const R1, R2: TCVTOOLRotatedRect):
  TCVTOOLPolygonIntersection;
var
  Pts1, Pts2: TCVTOOLPointFArray;
  V1, V2: array[0..3] of TCVTOOLPointF;
  I, J, N, BestI, BestJ, PosSign, NegSign: Integer;
  SameEps, Det, T1, T2, Xi, Yi, D2, MinD: Double;
  P: TCVTOOLPointF;
  Identical: Boolean;
  DiffI, DiffJ: TCVTOOLPointF;
  Tmp: TCVTOOLPointF;
  Ret: TCVTOOLIntersectionType;
begin
  Result.Status := itNone;
  SetLength(Result.Points, 0);
  if (R1.Width <= 0.0) or (R1.Height <= 0.0) or
    (R2.Width <= 0.0) or (R2.Height <= 0.0) then
      Exit;

  Pts1 := BoxPoints(R1);
  Pts2 := BoxPoints(R2);
  SameEps := 1.0e-6 * Max(Abs(R1.Width * R1.Height),
    Abs(R2.Width * R2.Height));

  Identical := True;
  for I := 0 to 3 do
    if (Abs(Pts1[I].X - Pts2[I].X) > SameEps) or
      (Abs(Pts1[I].Y - Pts2[I].Y) > SameEps) then
        begin
          Identical := False;
          Break;
        end;
  if Identical then
    begin
      Result.Status := itFull;
      SetLength(Result.Points, 4);
      for I := 0 to 3 do
          Result.Points[I] := Pts1[I];
      Exit;
    end;

  for I := 0 to 3 do
    begin
      V1[I].X := Pts1[(I + 1) mod 4].X - Pts1[I].X;
      V1[I].Y := Pts1[(I + 1) mod 4].Y - Pts1[I].Y;
      V2[I].X := Pts2[(I + 1) mod 4].X - Pts2[I].X;
      V2[I].Y := Pts2[(I + 1) mod 4].Y - Pts2[I].Y;
      SameEps := Min(SameEps, Sqrt(Sqr(V1[I].X) + Sqr(V1[I].Y)));
      SameEps := Min(SameEps, Sqrt(Sqr(V2[I].X) + Sqr(V2[I].Y)));
    end;
  SameEps := Max(1.0e-16, SameEps);

  Ret := itFull;
  SetLength(Result.Points, 0);
  for I := 0 to 3 do
    for J := 0 to 3 do
      begin
        Det := V2[J].X * V1[I].Y - V1[I].X * V2[J].Y;
        if Abs(Det) < 1.0e-12 then
            Continue;
        T1 := (V2[J].X * (Pts2[J].Y - Pts1[I].Y) -
          V2[J].Y * (Pts2[J].X - Pts1[I].X)) / Det;
        T2 := (V1[I].X * (Pts2[J].Y - Pts1[I].Y) -
          V1[I].Y * (Pts2[J].X - Pts1[I].X)) / Det;
        if (T1 >= 0.0) and (T1 <= 1.0) and
          (T2 >= 0.0) and (T2 <= 1.0) then
            begin
              Xi := Pts1[I].X + V1[I].X * T1;
              Yi := Pts1[I].Y + V1[I].Y * T1;
              P.X := Xi;
              P.Y := Yi;
              SetLength(Result.Points, Length(Result.Points) + 1);
              Result.Points[High(Result.Points)] := P;
            end;
      end;

  if Length(Result.Points) > 0 then
      Ret := itPartial;

  for I := 0 to 3 do
    begin
      PosSign := 0;
      NegSign := 0;
      P := Pts1[I];
      for J := 0 to 3 do
        if IsOnPositiveSide(V2[J], Pts2[J], P) then
            Inc(PosSign)
        else
            Inc(NegSign);
      if (PosSign = 4) or (NegSign = 4) then
        begin
          SetLength(Result.Points, Length(Result.Points) + 1);
          Result.Points[High(Result.Points)] := P;
        end;
    end;

  for I := 0 to 3 do
    begin
      PosSign := 0;
      NegSign := 0;
      P := Pts2[I];
      for J := 0 to 3 do
        if IsOnPositiveSide(V1[J], Pts1[J], P) then
            Inc(PosSign)
        else
            Inc(NegSign);
      if (PosSign = 4) or (NegSign = 4) then
        begin
          SetLength(Result.Points, Length(Result.Points) + 1);
          Result.Points[High(Result.Points)] := P;
        end;
    end;

  N := Length(Result.Points);
  if N = 0 then
    begin
      Result.Status := itNone;
      Exit;
    end;

  { Drop coincident vertices, then cap the list at eight points. }
  I := 0;
  while I < Length(Result.Points) do
    begin
      J := I + 1;
      while J < Length(Result.Points) do
        begin
          D2 := PointDistanceSqr(Result.Points[I], Result.Points[J]);
          if D2 <= SameEps then
            begin
              Result.Points[J] := Result.Points[High(Result.Points)];
              SetLength(Result.Points, Length(Result.Points) - 1);
            end
          else
              Inc(J);
        end;
      Inc(I);
    end;

  while Length(Result.Points) > 8 do
    begin
      MinD := 1.0e30;
      BestI := 0;
      BestJ := 1;
      for I := 0 to Length(Result.Points) - 2 do
        for J := I + 1 to Length(Result.Points) - 1 do
          begin
            D2 := PointDistanceSqr(Result.Points[I], Result.Points[J]);
            if D2 < MinD then
              begin
                MinD := D2;
                BestI := I;
                BestJ := J;
              end;
          end;
      Result.Points[BestJ] := Result.Points[High(Result.Points)];
      SetLength(Result.Points, Length(Result.Points) - 1);
    end;

  { Upstream orders the overlap polygon counter-clockwise with this pass. }
  N := Length(Result.Points);
  for I := 0 to N - 2 do
    begin
      DiffI.X := Result.Points[I + 1].X - Result.Points[I].X;
      DiffI.Y := Result.Points[I + 1].Y - Result.Points[I].Y;
      for J := I + 2 to N - 1 do
        begin
          DiffJ.X := Result.Points[J].X - Result.Points[I].X;
          DiffJ.Y := Result.Points[J].Y - Result.Points[I].Y;
          if CrossPointF(DiffI, DiffJ) < 0.0 then
            begin
              Tmp := Result.Points[I + 1];
              Result.Points[I + 1] := Result.Points[J];
              Result.Points[J] := Tmp;
              DiffI := DiffJ;
            end;
        end;
    end;

  Result.Status := Ret;
end;

function IntersectConvexConvex(const A, B: TCVTOOLPointFArray;
  const HandleNested: Boolean): TCVTOOLPolygonIntersection;
var
  Subject, Clip, NextSubject: TCVTOOLPointFArray;
  I, J, N, M: Integer;
  Eps, AreaA, AreaB, AreaOut, Tol: Double;
begin
  Result.Status := itNone;
  SetLength(Result.Points, 0);
  N := Length(A);
  M := Length(B);
  if (N < 3) or (M < 3) then
      Exit;

  Subject := CopyPolygonCCW(A);
  Clip := CopyPolygonCCW(B);
  Eps := PolygonEpsilon(Subject, Clip);

  { Sutherland-Hodgman clipping against the left half-plane of every clip
    edge. The edge direction and inside test follow a counter-clockwise ring. }
  for J := 0 to M - 1 do
    begin
      NextSubject := ClipByHalfPlane(Subject, Clip[J],
        Clip[(J + 1) mod M], Eps);
      Subject := NextSubject;
      if Length(Subject) = 0 then
          Exit;
    end;

  Subject := CleanPolygon(Subject, Eps * 4.0);
  if Length(Subject) < 3 then
      Exit;

  AreaOut := Abs(PolygonSignedAreaF(Subject));
  if AreaOut <= Eps then
      Exit;

  AreaA := Abs(PolygonSignedAreaF(CopyPolygonCCW(A)));
  AreaB := Abs(PolygonSignedAreaF(CopyPolygonCCW(B)));
  Tol := 1.0e-7 * Max(1.0, Max(AreaA, AreaB));

  if (Abs(AreaOut - AreaA) <= Tol) or (Abs(AreaOut - AreaB) <= Tol) then
    begin
      if not HandleNested then
          Exit;
      Result.Status := itFull;
    end
  else
      Result.Status := itPartial;

  Result.Points := CopyPolygonCCW(Subject);
end;

function IntersectConvexConvex(const A, B: TCVTOOLContour;
  const HandleNested: Boolean): TCVTOOLPolygonIntersection;
var
  PA, PB: TCVTOOLPointFArray;
  I: Integer;
begin
  SetLength(PA, Length(A));
  for I := 0 to High(A) do
    begin
      PA[I].X := A[I].X;
      PA[I].Y := A[I].Y;
    end;
  SetLength(PB, Length(B));
  for I := 0 to High(B) do
    begin
      PB[I].X := B[I].X;
      PB[I].Y := B[I].Y;
    end;
  Result := IntersectConvexConvex(PA, PB, HandleNested);
end;

const
  MTFlagBelow = 1;
  MTFlagAbove = 2;
  MTFlagCritical = 3;
  MTEpsilon = 1.0e-5;

type
  TMTLineParams = record
    A, B, C: Double;
  end;

function MTSign(const V: Double): Integer; inline;
begin
  if V > 0.0 then
      Result := 1
  else if V < 0.0 then
      Result := -1
  else
      Result := 0;
end;

function MTMaximum(const A, B, C: Double): Double; inline;
begin
  Result := Max(Max(A, B), C);
end;

function MTAlmostEqual(const A, B: Double): Boolean; inline;
begin
  Result := Abs(A - B) <= MTEpsilon * MTMaximum(1.0, Abs(A), Abs(B));
end;

function MTLessOrEqual(const A, B: Double): Boolean;
begin
  Result := (A < B) or MTAlmostEqual(A, B);
end;

function MTGreaterOrEqual(const A, B: Double): Boolean; inline;
begin
  Result := (A > B) or MTAlmostEqual(A, B);
end;

function MTAngleOfLine(const A, B: TCVTOOLPointF): Double;
begin
  Result := ArcTan2(B.Y - A.Y, B.X - A.X) * 180.0 / Pi;
  if Result < 0.0 then
      Result := Result + 360.0;
end;

function MTOppositeAngle(const Angle: Double): Double; inline;
begin
  if Angle > 180.0 then
      Result := Angle - 180.0
  else
      Result := Angle + 180.0;
end;

function MTIsAngleBetween(const Angle1, Angle2, Angle3: Double): Boolean;
begin
  if (Trunc(Angle2 - Angle3) mod 180) > 0 then
      Result := (Angle3 < Angle1) and (Angle1 < Angle2)
  else
      Result := (Angle2 < Angle1) and (Angle1 < Angle3);
end;

function MTIsAngleBetweenNonReflex(const Angle1, Angle2, Angle3: Double):
  Boolean;
var
  UpperHalf, LowerHalf: Boolean;
begin
  if Abs(Angle2 - Angle3) > 180.0 then
    begin
      // FPC 3.2.2 i386 hit Internal error 200501161 on the nested inline
      // boolean expression below; splitting it into explicit temporaries
      // keeps the original predicate identical and compile-safe on Win32.
      if Angle2 > Angle3 then
        begin
          UpperHalf := (Angle2 < Angle1) and MTLessOrEqual(Angle1, 360.0);
          LowerHalf := MTLessOrEqual(0.0, Angle1) and (Angle1 < Angle3);
          Result := UpperHalf or LowerHalf;
        end
      else
        begin
          UpperHalf := (Angle3 < Angle1) and MTLessOrEqual(Angle1, 360.0);
          LowerHalf := MTLessOrEqual(0.0, Angle1) and (Angle1 < Angle2);
          Result := UpperHalf or LowerHalf;
        end;
    end
  else
      Result := MTIsAngleBetween(Angle1, Angle2, Angle3);
end;

function MTIsOppositeAngleBetweenNonReflex(const Angle1, Angle2,
  Angle3: Double): Boolean;
begin
  Result := MTIsAngleBetweenNonReflex(MTOppositeAngle(Angle1), Angle2, Angle3);
end;

function MTIsFlushAngleBtwPredAndSucc(var AngleFlushEdge: Double;
  const AnglePred, AngleSucc: Double): Boolean;
begin
  if MTIsAngleBetweenNonReflex(AngleFlushEdge, AnglePred, AngleSucc) then
      Result := True
  else if MTIsOppositeAngleBetweenNonReflex(AngleFlushEdge, AnglePred,
    AngleSucc) then
    begin
      AngleFlushEdge := MTOppositeAngle(AngleFlushEdge);
      Result := True;
    end
  else
      Result := False;
end;

function MTIsGammaAngleEqualTo(const GammaAngle: Double;
  const Angle: Double): Boolean; inline;
begin
  Result := MTAlmostEqual(GammaAngle, Angle);
end;

function MTIsGammaAngleBtw(const GammaAngle: Double;
  const Angle1, Angle2: Double): Boolean; inline;
begin
  Result := MTIsAngleBetweenNonReflex(GammaAngle, Angle1, Angle2);
end;

function MTDistanceBtwPoints(const A, B: TCVTOOLPointF): Double; inline;
begin
  Result := Sqrt(Sqr(A.X - B.X) + Sqr(A.Y - B.Y));
end;

function MTDistanceFromPointToLine(const A, LinePointB,
  LinePointC: TCVTOOLPointF): Double;
var
  Term1, Term2, Term3, Term4, Numerator, Denominator: Double;
begin
  Term1 := LinePointC.X - LinePointB.X;
  Term2 := LinePointB.Y - A.Y;
  Term3 := LinePointB.X - A.X;
  Term4 := LinePointC.Y - LinePointB.Y;
  Numerator := Abs(Term1 * Term2 - Term3 * Term4);
  Denominator := Sqrt(Term1 * Term1 + Term4 * Term4);
  if Denominator <> 0.0 then
      Result := Numerator / Denominator
  else
      Result := 0.0;
end;

function MTAreaOfTriangle(const A, B, C: TCVTOOLPointF): Double;
var
  PosTerm, NegTerm: Double;
begin
  PosTerm := A.X * B.Y + A.Y * C.X + B.X * C.Y;
  NegTerm := B.Y * C.X + A.X * C.Y + A.Y * B.X;
  Result := Abs(PosTerm - NegTerm) * 0.5;
end;

function MTMiddlePoint(const A, B: TCVTOOLPointF): TCVTOOLPointF; inline;
begin
  Result.X := (A.X + B.X) * 0.5;
  Result.Y := (A.Y + B.Y) * 0.5;
end;

procedure MTLineEquation(const P, Q: TCVTOOLPointF;
  out A, B, C: Double);
begin
  A := Q.Y - P.Y;
  B := P.X - Q.X;
  C := -P.Y * B - P.X * A;
end;

function MTLineParams(const P, Q: TCVTOOLPointF): TMTLineParams;
begin
  MTLineEquation(P, Q, Result.A, Result.B, Result.C);
end;

function MTLineIntersectionCoeff(const A1, B1, C1, A2, B2,
  C2: Double; out P: TCVTOOLPointF): Boolean;
var
  Det: Double;
begin
  Det := A1 * B2 - A2 * B1;
  Result := not MTAlmostEqual(Det, 0.0);
  if Result then
    begin
      P.X := (C1 * B2 - C2 * B1) / Det;
      P.Y := (C2 * A1 - C1 * A2) / Det;
    end;
end;

function MTLineIntersection(const A1, B1, A2, B2: TCVTOOLPointF;
  out P: TCVTOOLPointF): Boolean;
var
  C1, C2, D1, D2, E1, E2: Double;
begin
  MTLineEquation(A1, B1, C1, D1, E1);
  MTLineEquation(A2, B2, C2, D2, E2);
  Result := MTLineIntersectionCoeff(C1, D1, -E1, C2, D2, -E2, P);
end;

function MTAreOnTheSameSideOfLine(const P1, P2, A, B: TCVTOOLPointF):
  Boolean;
var
  LA, LB, LC, V1, V2: Double;
begin
  MTLineEquation(A, B, LA, LB, LC);
  V1 := LA * P1.X + LB * P1.Y + LC;
  V2 := LA * P2.X + LB * P2.Y + LC;
  Result := MTSign(V1) = MTSign(V2);
end;

function MTIsPointOnLineSegment(const Point, LineSegmentStart,
  LineSegmentEnd: TCVTOOLPointF): Boolean;
var
  D1, D2, L: Double;
begin
  D1 := MTDistanceBtwPoints(Point, LineSegmentStart);
  D2 := MTDistanceBtwPoints(Point, LineSegmentEnd);
  L := MTDistanceBtwPoints(LineSegmentStart, LineSegmentEnd);
  Result := MTAlmostEqual(D1 + D2, L);
end;

function MTAreEqualPoints(const P1, P2: TCVTOOLPointF): Boolean; inline;
begin
  Result := MTAlmostEqual(P1.X, P2.X) and MTAlmostEqual(P1.Y, P2.Y);
end;

function MTAreIdenticalLines(const A1, B1, C1, A2, B2, C2: Double):
  Boolean;
begin
  Result := MTAlmostEqual(A1 * B2, A2 * B1) and
    MTAlmostEqual(B1 * C2, B2 * C1) and
    MTAlmostEqual(A1 * C2, A2 * C1);
end;

function MTAreIdenticalLineParams(const Side1, Side2: TMTLineParams;
  const Extra: Double): Boolean;
begin
  Result :=
    MTAreIdenticalLines(Side1.A, Side1.B, -Side1.C,
      Side2.A, Side2.B, -Side2.C - Extra) or
    MTAreIdenticalLines(Side1.A, Side1.B, -Side1.C,
      Side2.A, Side2.B, -Side2.C + Extra);
end;

function MTAreIntersectingLines(const Side1, Side2: TMTLineParams;
  const Extra: Double; out P1, P2: TCVTOOLPointF): Boolean;
begin
  Result :=
    MTLineIntersectionCoeff(Side1.A, Side1.B, -Side1.C,
      Side2.A, Side2.B, -Side2.C - Extra, P1) and
    MTLineIntersectionCoeff(Side1.A, Side1.B, -Side1.C,
      Side2.A, Side2.B, -Side2.C + Extra, P2);
end;

function MTHeightPoint(const PolygonPoint: TCVTOOLPointF;
  const Polygon: TCVTOOLPointFArray; const C: Integer): Double;
begin
  Result := MTDistanceFromPointToLine(PolygonPoint, Polygon[C],
    Polygon[(C + Length(Polygon) - 1) mod Length(Polygon)]);
end;

function MTHeightIndex(const Index: Integer; const Polygon: TCVTOOLPointFArray;
  const C: Integer): Double;
begin
  Result := MTHeightPoint(Polygon[Index], Polygon, C);
end;

function MTFindGammaIntersectionPoints(const Polygon: TCVTOOLPointFArray;
  const C, PolygonPointIndex: Integer; const Side1Start, Side1End,
  Side2Start, Side2End: TCVTOOLPointF; out P1, P2: TCVTOOLPointF):
  Boolean;
var
  Side1, Side2: TMTLineParams;
  Height, Denom, Extra: Double;
begin
  Side1 := MTLineParams(Side1Start, Side1End);
  Side2 := MTLineParams(Side2Start, Side2End);
  Height := MTHeightIndex(PolygonPointIndex, Polygon, C);
  Denom := Sqrt(Side2.A * Side2.A + Side2.B * Side2.B);
  Extra := 2.0 * Height * Denom;
  if MTAreIntersectingLines(Side1, Side2, Extra, P1, P2) then
      Result := True
  else if MTAreIdenticalLineParams(Side1, Side2, Extra) then
    begin
      P1 := Side1Start;
      P2 := Side1End;
      Result := True;
    end
  else
      Result := False;
end;

function MTGamma(const PolygonPointIndex, A, C: Integer;
  const Polygon: TCVTOOLPointFArray; out GammaPoint: TCVTOOLPointF):
  Boolean;
var
  P1, P2: TCVTOOLPointF;
  N: Integer;
begin
  N := Length(Polygon);
  Result := MTFindGammaIntersectionPoints(Polygon, C, PolygonPointIndex,
    Polygon[A], Polygon[(A + N - 1) mod N],
    Polygon[C], Polygon[(C + N - 1) mod N], P1, P2);
  if Result then
    begin
      if MTAreOnTheSameSideOfLine(P1, Polygon[(C + 1) mod N],
        Polygon[C], Polygon[(C + N - 1) mod N]) then
          GammaPoint := P1
      else
          GammaPoint := P2;
    end;
end;

function MTIntersectsAboveOrBelow(const SuccPredIndex, PointIndex,
  C: Integer; const Polygon: TCVTOOLPointFArray): Integer;
begin
  if MTHeightIndex(SuccPredIndex, Polygon, C) >
    MTHeightIndex(PointIndex, Polygon, C) then
      Result := MTFlagAbove
  else
      Result := MTFlagBelow;
end;

function MTIntersects(const AngleGammaAndPoint: Double;
  const PolygonPointIndex, C: Integer; const Polygon: TCVTOOLPointFArray):
  Integer;
var
  AnglePred, AngleSucc, AngleFlush: Double;
  N: Integer;
  PredIdx, SuccIdx: Integer;
begin
  N := Length(Polygon);
  PredIdx := (PolygonPointIndex + N - 1) mod N;
  SuccIdx := (PolygonPointIndex + 1) mod N;
  AnglePred := MTAngleOfLine(Polygon[PredIdx], Polygon[PolygonPointIndex]);
  AngleSucc := MTAngleOfLine(Polygon[SuccIdx], Polygon[PolygonPointIndex]);
  AngleFlush := MTAngleOfLine(Polygon[(C + N - 1) mod N], Polygon[C]);

  if MTIsFlushAngleBtwPredAndSucc(AngleFlush, AnglePred, AngleSucc) then
    begin
      if MTIsGammaAngleBtw(AngleGammaAndPoint, AnglePred, AngleFlush) or
        MTAlmostEqual(AngleGammaAndPoint, AnglePred) then
          Exit(MTIntersectsAboveOrBelow(PredIdx, PolygonPointIndex, C,
            Polygon))
      else if MTIsGammaAngleBtw(AngleGammaAndPoint, AngleSucc, AngleFlush) or
        MTAlmostEqual(AngleGammaAndPoint, AngleSucc) then
          Exit(MTIntersectsAboveOrBelow(SuccIdx, PolygonPointIndex, C,
            Polygon));
    end
  else
    begin
      if MTIsGammaAngleBtw(AngleGammaAndPoint, AnglePred, AngleSucc) or
        (MTAlmostEqual(AngleGammaAndPoint, AnglePred) and
        not MTAlmostEqual(AngleGammaAndPoint, AngleFlush)) or
        (MTAlmostEqual(AngleGammaAndPoint, AngleSucc) and
        not MTAlmostEqual(AngleGammaAndPoint, AngleFlush)) then
          Exit(MTFlagBelow);
    end;

  Result := MTFlagCritical;
end;

function MTIntersectsBelow(const GammaPoint: TCVTOOLPointF;
  const PolygonPointIndex, C: Integer; const Polygon: TCVTOOLPointFArray):
  Boolean;
begin
  Result := MTIntersects(MTAngleOfLine(Polygon[PolygonPointIndex],
    GammaPoint), PolygonPointIndex, C, Polygon) = MTFlagBelow;
end;

function MTIntersectsAbove(const GammaPoint: TCVTOOLPointF;
  const PolygonPointIndex, C: Integer; const Polygon: TCVTOOLPointFArray):
  Boolean;
begin
  Result := MTIntersects(MTAngleOfLine(GammaPoint,
    Polygon[PolygonPointIndex]), PolygonPointIndex, C, Polygon) = MTFlagAbove;
end;

function MTFindVertexCOnSideB(const Polygon: TCVTOOLPointFArray;
  const A, C: Integer; const SideBStart, SideBEnd, SideCStart,
  SideCEnd: TCVTOOLPointF): TCVTOOLPointF;
var
  P1, P2: TCVTOOLPointF;
  N, PredA, SuccC, PredC: Integer;
begin
  N := Length(Polygon);
  PredA := (A + N - 1) mod N;
  SuccC := (C + 1) mod N;
  PredC := (C + N - 1) mod N;
  if not MTFindGammaIntersectionPoints(Polygon, C, PredA,
    SideBStart, SideBEnd, SideCStart, SideCEnd, P1, P2) then
      raise EArgumentException.Create('MinEnclosingTriangle: no vertex on side B');
  if MTAreOnTheSameSideOfLine(P1, Polygon[SuccC], Polygon[C],
    Polygon[PredC]) then
      Result := P1
  else
      Result := P2;
end;

function MTMiddlePointOfSideB(out Middle: TCVTOOLPointF;
  const SideAStart, SideAEnd, SideBStart, SideBEnd, SideCStart,
  SideCEnd: TCVTOOLPointF): Boolean;
var
  VertexA, VertexC: TCVTOOLPointF;
begin
  Result := MTLineIntersection(SideBStart, SideBEnd, SideCStart, SideCEnd,
    VertexA) and
    MTLineIntersection(SideBStart, SideBEnd, SideAStart, SideAEnd, VertexC);
  if Result then
      Middle := MTMiddlePoint(VertexA, VertexC);
end;

procedure MTAdvanceBToRightChain(const Polygon: TCVTOOLPointFArray;
  var B: Integer; const C: Integer);
var
  Guard, N: Integer;
begin
  N := Length(Polygon);
  Guard := 0;
  while MTGreaterOrEqual(MTHeightIndex((B + 1) mod N, Polygon, C),
    MTHeightIndex(B, Polygon, C)) and (Guard < N * 4) do
    begin
      B := (B + 1) mod N;
      Inc(Guard);
    end;
end;

procedure MTMoveAIfLowAndBIfHigh(const Polygon: TCVTOOLPointFArray;
  var A, B: Integer; const C: Integer);
var
  GammaPoint: TCVTOOLPointF;
  Guard, N: Integer;
begin
  N := Length(Polygon);
  Guard := 0;
  while (MTHeightIndex(B, Polygon, C) > MTHeightIndex(A, Polygon, C)) and
    (Guard < N * 4) do
    begin
      if (MTGamma(A, A, C, Polygon, GammaPoint) and
        MTIntersectsBelow(GammaPoint, B, C, Polygon)) then
          B := (B + 1) mod N
      else
          A := (A + 1) mod N;
      Inc(Guard);
    end;
end;

procedure MTSearchForBTangency(const Polygon: TCVTOOLPointFArray;
  var A, B: Integer; const C: Integer);
var
  GammaPoint: TCVTOOLPointF;
  Guard, N: Integer;
begin
  N := Length(Polygon);
  Guard := 0;
  while MTGamma(B, A, C, Polygon, GammaPoint) and
    MTIntersectsBelow(GammaPoint, B, C, Polygon) and
    MTGreaterOrEqual(MTHeightIndex(B, Polygon, C),
    MTHeightIndex((A + N - 1) mod N, Polygon, C)) and (Guard < N * 4) do
    begin
      B := (B + 1) mod N;
      Inc(Guard);
    end;
end;

function MTIsNotBTangency(const Polygon: TCVTOOLPointFArray;
  const A, B, C: Integer): Boolean;
var
  GammaPoint: TCVTOOLPointF;
  N: Integer;
begin
  N := Length(Polygon);
  if (MTGamma(B, A, C, Polygon, GammaPoint) and
    MTIntersectsAbove(GammaPoint, B, C, Polygon)) or
    (MTHeightIndex(B, Polygon, C) <
    MTHeightIndex((A + N - 1) mod N, Polygon, C)) then
      Result := True
  else
      Result := False;
end;

procedure MTUpdateSidesCA(const Polygon: TCVTOOLPointFArray;
  const A, C: Integer; out SideAStart, SideAEnd, SideCStart, SideCEnd:
  TCVTOOLPointF);
var
  N: Integer;
begin
  N := Length(Polygon);
  SideCStart := Polygon[(C + N - 1) mod N];
  SideCEnd := Polygon[C];
  SideAStart := Polygon[(A + N - 1) mod N];
  SideAEnd := Polygon[A];
end;

procedure MTUpdateSidesBA(const Polygon: TCVTOOLPointFArray;
  const A, B, C: Integer; out ValidationFlag: Integer;
  var SideAStart, SideAEnd, SideBStart, SideBEnd: TCVTOOLPointF;
  const SideCStart, SideCEnd: TCVTOOLPointF);
var
  N: Integer;
  Middle: TCVTOOLPointF;
begin
  N := Length(Polygon);
  SideBStart := Polygon[(B + N - 1) mod N];
  SideBEnd := Polygon[B];
  if MTMiddlePointOfSideB(Middle, SideAStart, SideAEnd, SideBStart,
    SideBEnd, SideCStart, SideCEnd) and
    (MTHeightPoint(Middle, Polygon, C) <
    MTHeightIndex((A + N - 1) mod N, Polygon, C)) then
    begin
      SideAStart := Polygon[(A + N - 1) mod N];
      SideAEnd := MTFindVertexCOnSideB(Polygon, A, C, SideBStart, SideBEnd,
        SideCStart, SideCEnd);
      ValidationFlag := 0;
    end
  else
      ValidationFlag := 2;
end;

procedure MTUpdateSideB(const Polygon: TCVTOOLPointFArray;
  const A, B, C: Integer; out ValidationFlag: Integer;
  out SideBStart, SideBEnd: TCVTOOLPointF);
var
  GammaPoint: TCVTOOLPointF;
begin
  if not MTGamma(B, A, C, Polygon, GammaPoint) then
      raise EArgumentException.Create('MinEnclosingTriangle: side B gamma');
  SideBStart := GammaPoint;
  SideBEnd := Polygon[B];
  ValidationFlag := 1;
end;

function MTIsValidMinimalTriangle(const VertexA, VertexB, VertexC:
  TCVTOOLPointF; const Polygon: TCVTOOLPointFArray; const A, B,
  ValidationFlag: Integer; const SideAStart, SideAEnd, SideBStart,
  SideBEnd, SideCStart, SideCEnd: TCVTOOLPointF): Boolean;
var
  MidA, MidB, MidC: TCVTOOLPointF;
  N: Integer;
begin
  N := Length(Polygon);
  MidA := MTMiddlePoint(VertexB, VertexC);
  MidB := MTMiddlePoint(VertexA, VertexC);
  MidC := MTMiddlePoint(VertexA, VertexB);
  Result := False;

  if ValidationFlag = 0 then
      Result := MTAreEqualPoints(MidA, Polygon[(A + N - 1) mod N])
  else
      Result := MTIsPointOnLineSegment(MidA, SideAStart, SideAEnd);
  if not Result then
      Exit;

  if ValidationFlag = 1 then
      Result := MTAreEqualPoints(MidB, Polygon[B])
  else
      Result := MTIsPointOnLineSegment(MidB, SideBStart, SideBEnd);
  if not Result then
      Exit;

  Result := (ValidationFlag = 2) or
    MTIsPointOnLineSegment(MidC, SideCStart, SideCEnd);
end;

function MTIsLocalMinimalTriangle(out VertexA, VertexB, VertexC:
  TCVTOOLPointF; const Polygon: TCVTOOLPointFArray; const A, B,
  ValidationFlag: Integer; const SideAStart, SideAEnd, SideBStart,
  SideBEnd, SideCStart, SideCEnd: TCVTOOLPointF): Boolean;
begin
  Result :=
    MTLineIntersection(SideAStart, SideAEnd, SideBStart, SideBEnd, VertexC) and
    MTLineIntersection(SideAStart, SideAEnd, SideCStart, SideCEnd, VertexB) and
    MTLineIntersection(SideBStart, SideBEnd, SideCStart, SideCEnd, VertexA);
  if Result then
      Result := MTIsValidMinimalTriangle(VertexA, VertexB, VertexC, Polygon,
        A, B, ValidationFlag, SideAStart, SideAEnd, SideBStart, SideBEnd,
        SideCStart, SideCEnd);
end;

procedure MTUpdateMinimum(var Triangle: TCVTOOLTriangleF;
  const VertexA, VertexB, VertexC: TCVTOOLPointF);
var
  Area: Double;
begin
  Area := MTAreaOfTriangle(VertexA, VertexB, VertexC);
  if Area < Triangle.Area then
    begin
      Triangle.Area := Area;
      Triangle.Points[0] := VertexA;
      Triangle.Points[1] := VertexB;
      Triangle.Points[2] := VertexC;
    end;
end;

procedure MTFindMinimumAreaEnclosingTriangle(const Polygon: TCVTOOLPointFArray;
  var Triangle: TCVTOOLTriangleF);
var
  A, B, C, N, ValidationFlag: Integer;
  VertexA, VertexB, VertexC: TCVTOOLPointF;
  SideAStart, SideAEnd, SideBStart, SideBEnd: TCVTOOLPointF;
  SideCStart, SideCEnd: TCVTOOLPointF;
begin
  N := Length(Polygon);
  A := 1;
  B := 2;
  for C := 0 to N - 1 do
    begin
      MTAdvanceBToRightChain(Polygon, B, C);
      MTMoveAIfLowAndBIfHigh(Polygon, A, B, C);
      MTSearchForBTangency(Polygon, A, B, C);
      MTUpdateSidesCA(Polygon, A, C, SideAStart, SideAEnd, SideCStart,
        SideCEnd);
      if MTIsNotBTangency(Polygon, A, B, C) then
          MTUpdateSidesBA(Polygon, A, B, C, ValidationFlag, SideAStart,
            SideAEnd, SideBStart, SideBEnd, SideCStart, SideCEnd)
      else
          MTUpdateSideB(Polygon, A, B, C, ValidationFlag, SideBStart,
            SideBEnd);
      if MTIsLocalMinimalTriangle(VertexA, VertexB, VertexC, Polygon, A, B,
        ValidationFlag, SideAStart, SideAEnd, SideBStart, SideBEnd,
        SideCStart, SideCEnd) then
          MTUpdateMinimum(Triangle, VertexA, VertexB, VertexC);
    end;
end;

function MTPointBeforeF(const A, B: TCVTOOLPointF): Boolean; inline;
begin
  Result := (A.X < B.X) or ((A.X = B.X) and (A.Y < B.Y));
end;

procedure MTSortPointsF(var A: TCVTOOLPointFArray);
var
  I, J: Integer;
  Key: TCVTOOLPointF;
begin
  for I := 1 to High(A) do
    begin
      Key := A[I];
      J := I - 1;
      while (J >= 0) and MTPointBeforeF(Key, A[J]) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := Key;
    end;
end;

function MTCrossF(const O, A, B: TCVTOOLPointF): Double; inline;
begin
  Result := (A.X - O.X) * (B.Y - O.Y) -
    (A.Y - O.Y) * (B.X - O.X);
end;

procedure MTAppendPointF(var A: TCVTOOLPointFArray;
  const P: TCVTOOLPointF); inline;
begin
  SetLength(A, Length(A) + 1);
  A[High(A)] := P;
end;

{ Monotone-chain hull for float point sets. Returns a counter-clockwise ring
  without duplicate or collinear edge points. }
function MTConvexHullF(const C: TCVTOOLPointFArray): TCVTOOLPointFArray;
var
  Sorted, Points, ChainLow, ChainHigh: TCVTOOLPointFArray;
  I, N, K: Integer;
begin
  Result := nil;
  N := Length(C);
  if N = 0 then
      Exit;
  if N = 1 then
    begin
      SetLength(Result, 1);
      Result[0] := C[0];
      Exit;
    end;

  SetLength(Sorted, N);
  for I := 0 to N - 1 do
      Sorted[I] := C[I];
  MTSortPointsF(Sorted);

  SetLength(Points, 0);
  for I := 0 to N - 1 do
    if (Length(Points) = 0) or
      (Sorted[I].X <> Points[High(Points)].X) or
      (Sorted[I].Y <> Points[High(Points)].Y) then
        MTAppendPointF(Points, Sorted[I]);
  if Length(Points) = 1 then
    begin
      Result := Points;
      Exit;
    end;
  N := Length(Points);

  SetLength(ChainLow, 0);
  for I := 0 to N - 1 do
    begin
      while (Length(ChainLow) >= 2) and
        (MTCrossF(ChainLow[High(ChainLow) - 1],
          ChainLow[High(ChainLow)], Points[I]) <= 0.0) do
          SetLength(ChainLow, Length(ChainLow) - 1);
      MTAppendPointF(ChainLow, Points[I]);
    end;

  SetLength(ChainHigh, 0);
  for I := N - 1 downto 0 do
    begin
      while (Length(ChainHigh) >= 2) and
        (MTCrossF(ChainHigh[High(ChainHigh) - 1],
          ChainHigh[High(ChainHigh)], Points[I]) <= 0.0) do
          SetLength(ChainHigh, Length(ChainHigh) - 1);
      MTAppendPointF(ChainHigh, Points[I]);
    end;

  K := Length(ChainLow) + Length(ChainHigh) - 2;
  SetLength(Result, K);
  for I := 0 to Length(ChainLow) - 2 do
      Result[I] := ChainLow[I];
  for I := 0 to Length(ChainHigh) - 2 do
      Result[Length(ChainLow) - 1 + I] := ChainHigh[I];
end;

function MTMinimumTriangleFromHull(const Source: TCVTOOLPointFArray):
  TCVTOOLTriangleF;
var
  Polygon: TCVTOOLPointFArray;
  I, J, N: Integer;
  Tmp: TCVTOOLPointF;
begin
  Result.Area := 0.0;
  for I := 0 to 2 do
    begin
      Result.Points[I].X := 0.0;
      Result.Points[I].Y := 0.0;
    end;

  N := Length(Source);
  if N = 0 then
      Exit;

  SetLength(Polygon, N);
  for I := 0 to N - 1 do
      Polygon[I] := Source[I];

  if N <= 3 then
    begin
      for I := 0 to 2 do
          Result.Points[I] := Polygon[I mod N];
      Result.Area := MTAreaOfTriangle(Result.Points[0], Result.Points[1],
        Result.Points[2]);
      Exit;
    end;

  { The upstream routine calls convexHull with clockwise=true. The hull
    producers used here return counter-clockwise rings, so reverse them. }
  I := 0;
  J := N - 1;
  while I < J do
    begin
      Tmp := Polygon[I];
      Polygon[I] := Polygon[J];
      Polygon[J] := Tmp;
      Inc(I);
      Dec(J);
    end;

  Result.Area := 1.0e300;
  MTFindMinimumAreaEnclosingTriangle(Polygon, Result);
  if Result.Area >= 1.0e299 then
    begin
      Result.Area := 0.0;
      Result.Points[0] := Polygon[0];
      Result.Points[1] := Polygon[0];
      Result.Points[2] := Polygon[0];
    end;
end;

function MinEnclosingTriangle(const C: TCVTOOLContour): TCVTOOLTriangleF;
var
  Hull: TCVTOOLContour;
  Polygon: TCVTOOLPointFArray;
  I, N: Integer;
begin
  Hull := ConvexHull(C);
  N := Length(Hull);
  SetLength(Polygon, N);
  for I := 0 to N - 1 do
    begin
      Polygon[I].X := Hull[I].X;
      Polygon[I].Y := Hull[I].Y;
    end;
  Result := MTMinimumTriangleFromHull(Polygon);
end;

function MinEnclosingTriangle(const P: TCVTOOLPointFArray): TCVTOOLTriangleF;
begin
  Result := MTMinimumTriangleFromHull(MTConvexHullF(P));
end;

function SolveDenseSystem(var A: array of Double; const N: Integer;
  var B: array of Double): Boolean;
var
  I, J, K, PivotRow: Integer;
  Pivot, Factor, Tmp: Double;
begin
  Result := False;
  for K := 0 to N - 1 do
    begin
      PivotRow := K;
      Pivot := Abs(A[K * N + K]);
      for I := K + 1 to N - 1 do
        if Abs(A[I * N + K]) > Pivot then
          begin
            Pivot := Abs(A[I * N + K]);
            PivotRow := I;
          end;
      if Pivot < 1e-18 then
          Exit;

      if PivotRow <> K then
        begin
          for J := 0 to N - 1 do
            begin
              Tmp := A[K * N + J];
              A[K * N + J] := A[PivotRow * N + J];
              A[PivotRow * N + J] := Tmp;
            end;
          Tmp := B[K];
          B[K] := B[PivotRow];
          B[PivotRow] := Tmp;
        end;

      Pivot := A[K * N + K];
      for I := K + 1 to N - 1 do
        begin
          Factor := A[I * N + K] / Pivot;
          if Factor = 0.0 then
              Continue;
          for J := K to N - 1 do
              A[I * N + J] := A[I * N + J] - Factor * A[K * N + J];
          B[I] := B[I] - Factor * B[K];
        end;
    end;

  for K := N - 1 downto 0 do
    begin
      Tmp := B[K];
      for J := K + 1 to N - 1 do
          Tmp := Tmp - A[K * N + J] * B[J];
      B[K] := Tmp / A[K * N + K];
    end;
  Result := True;
end;

function FitEllipse(const C: TCVTOOLContour): TCVTOOLRotatedRect;
var
  I, J, N: Integer;
  MeanX, MeanY, Scale, PX, PY, QX, QY: Double;
  Col: array[0..4] of Double;
  A5: array[0..24] of Double;
  M2: array[0..3] of Double;
  A3: array[0..8] of Double;
  B5, B3: array[0..4] of Double;
  B2: array[0..1] of Double;
  CtrX, CtrY, TFactor, R1, R2, Angle: Double;
begin
  N := Length(C);
  if N < 5 then
      raise EArgumentException.Create('FitEllipse needs at least five points');

  MeanX := 0.0;
  MeanY := 0.0;
  for I := 0 to N - 1 do
    begin
      MeanX := MeanX + C[I].X;
      MeanY := MeanY + C[I].Y;
    end;
  MeanX := MeanX / N;
  MeanY := MeanY / N;

  Scale := 0.0;
  for I := 0 to N - 1 do
    begin
      if Abs(C[I].X - MeanX) > Scale then
          Scale := Abs(C[I].X - MeanX);
      if Abs(C[I].Y - MeanY) > Scale then
          Scale := Abs(C[I].Y - MeanY);
    end;
  if Scale <= 1e-12 then
      raise EArgumentException.Create('FitEllipse needs non-degenerate points');
  Scale := 1.0 / Scale;

  for I := 0 to 24 do
      A5[I] := 0.0;
  for I := 0 to 3 do
      M2[I] := 0.0;
  for I := 0 to 8 do
      A3[I] := 0.0;
  for I := 0 to 4 do
    begin
      B5[I] := 0.0;
      B3[I] := 0.0;
    end;
  for I := 0 to 1 do
      B2[I] := 0.0;

  for I := 0 to N - 1 do
    begin
      PX := (C[I].X - MeanX) * Scale;
      PY := (C[I].Y - MeanY) * Scale;
      Col[0] := -PX * PX;
      Col[1] := -PY * PY;
      Col[2] := -PX * PY;
      Col[3] := PX;
      Col[4] := PY;
      for J := 0 to 4 do
        begin
          B5[J] := B5[J] + Col[J] * 10000.0;
          A5[J * 5 + 0] := A5[J * 5 + 0] + Col[J] * Col[0];
          A5[J * 5 + 1] := A5[J * 5 + 1] + Col[J] * Col[1];
          A5[J * 5 + 2] := A5[J * 5 + 2] + Col[J] * Col[2];
          A5[J * 5 + 3] := A5[J * 5 + 3] + Col[J] * Col[3];
          A5[J * 5 + 4] := A5[J * 5 + 4] + Col[J] * Col[4];
        end;
    end;
  if not SolveDenseSystem(A5, 5, B5) then
      raise EArgumentException.Create('FitEllipse singular normal equations');

  M2[0] := 2.0 * B5[0];
  M2[1] := B5[2];
  M2[2] := B5[2];
  M2[3] := 2.0 * B5[1];
  B2[0] := B5[3];
  B2[1] := B5[4];
  if not SolveDenseSystem(M2, 2, B2) then
      raise EArgumentException.Create('FitEllipse singular centre system');
  CtrX := B2[0];
  CtrY := B2[1];

  for I := 0 to N - 1 do
    begin
      PX := (C[I].X - MeanX) * Scale;
      PY := (C[I].Y - MeanY) * Scale;
      QX := PX - CtrX;
      QY := PY - CtrY;
      Col[0] := QX * QX;
      Col[1] := QY * QY;
      Col[2] := QX * QY;
      for J := 0 to 2 do
        begin
          B3[J] := B3[J] + Col[J];
          A3[J * 3 + 0] := A3[J * 3 + 0] + Col[J] * Col[0];
          A3[J * 3 + 1] := A3[J * 3 + 1] + Col[J] * Col[1];
          A3[J * 3 + 2] := A3[J * 3 + 2] + Col[J] * Col[2];
        end;
    end;
  if not SolveDenseSystem(A3, 3, B3) then
      raise EArgumentException.Create('FitEllipse singular axis system');

  Angle := -0.5 * ArcTan2(B3[2], B3[1] - B3[0]);
  if Abs(B3[2]) > 1e-12 then
      TFactor := B3[2] / Sin(-2.0 * Angle)
  else
      TFactor := B3[1] - B3[0];
  R1 := Abs(B3[0] + B3[1] - TFactor);
  R2 := Abs(B3[0] + B3[1] + TFactor);
  if R1 > 1e-12 then
      R1 := Sqrt(2.0 / R1)
  else
      R1 := 0.0;
  if R2 > 1e-12 then
      R2 := Sqrt(2.0 / R2)
  else
      R2 := 0.0;

  Result.Center.X := CtrX / Scale + MeanX;
  Result.Center.Y := CtrY / Scale + MeanY;
  Result.Width := 2.0 * R1 / Scale;
  Result.Height := 2.0 * R2 / Scale;
  Result.Angle := Angle * 180.0 / Pi;
  if Result.Width > Result.Height then
    begin
      TFactor := Result.Width;
      Result.Width := Result.Height;
      Result.Height := TFactor;
      Result.Angle := Result.Angle + 90.0;
    end;
  while Result.Angle < -180.0 do
      Result.Angle := Result.Angle + 360.0;
  while Result.Angle > 180.0 do
      Result.Angle := Result.Angle - 360.0;
end;


end.
