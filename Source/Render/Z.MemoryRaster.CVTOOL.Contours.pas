{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : external contour extraction and contour geometry.    * }
{ *                                                                              * }
{ * Source of truth: modules/imgproc/src/contours.cpp, the findContours /        * }
{ * contourArea / arcLength / boundingRect / convexHull / approxPolyDP /         * }
{ * pointPolygonTest family.                                                     * }
{ *                                                                              * }
{ * Scope reproduced                                                             * }
{ * - findContours with RETR_EXTERNAL and 8 connected foreground components.     * }
{ *   Every component gets exactly one outer border. Interior holes are not      * }
{ *   returned as separate contours; the outer polygon still encloses them.      * }
{ * - CHAIN_APPROX_NONE keeps every boundary pixel. CHAIN_APPROX_SIMPLE removes  * }
{ *   collinear intermediate pixels, including diagonal runs.                    * }
{ * - contourArea (signed or absolute), arcLength, boundingRect, centroid,       * }
{ *   convexHull (monotone chain, counter clockwise), approxPolyDP (Ramer-       * }
{ *   Douglas-Peucker), pointPolygonTest and a convexity predicate.              * }
{ *                                                                              * }
{ * Deviations, deliberate and visible                                           * }
{ * - No RETR_LIST, RETR_CCOMP or RETR_TREE and no hierarchy output. This unit   * }
{ *   is an external-contour extractor, not a full Suzuki-Abe border tree.       * }
{ * - Foreground is any non zero plane byte; there is no threshold parameter on  * }
{ *   the plane entry point. The raster wrapper exposes Threshold and GrayMode.  * }
{ * - Coordinates are integer pixel centres. Curves are closed implicitly: the   * }
{ *   first point is not repeated at the end.                                    * }
{ * - CHAIN_APPROX_SIMPLE is a collinear reduction, not upstream's packed 8      * }
{ *   direction chain encoding. The returned point sequence is semantically      * }
{ *   equivalent for this API.                                                   * }
{ * - Holes do not create additional contours. A donut therefore has one outer   * }
{ *   contour and an area that includes the hole.                                * }
{ * - A one pixel wide line has no interior, so the Moore walk traverses it out  * }
{ *   and back: caNone repeats interior pixels, caSimple keeps two endpoints.    * }
{ * - approxPolyDP uses RDP on the closed point sequence. It preserves original  * }
{ *   vertices (no new intersections), and a closed input is split at its        * }
{ *   farthest point so the first vertex choice does not bias the result.        * }
{ *                                                                              * }
{ * Determinism                                                                  * }
{ * - Components are numbered by ConnectedComponentsPlane, whose first-pixel     * }
{ *   raster order is stable. Each border starts at the topmost, then leftmost   * }
{ *   pixel of its component and walks the fixed clockwise 8-neighbour ring.     * }
{ * - All geometry is integer or Double with no locale dependent formatting.     * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Contours;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.ConnectedComponents;

type
  { A closed contour. The first point is not duplicated at the end. }
  TCVTOOLContour = array of TPoint;
  TCVTOOLContourArray = array of TCVTOOLContour;

  { A convexity defect uses OpenCV's [start, end, far, depth] layout; Depth is
    the 8.8 fixed-point distance, i.e. pixels multiplied by 256. }
  TCVTOOLConvexityDefect = record
    StartIndex: Integer;
    EndIndex: Integer;
    FarIndex: Integer;
    Depth: Integer;
  end;
  TCVTOOLConvexityDefectArray = array of TCVTOOLConvexityDefect;
  TCVTOOLIntArray = array of Integer;

  { CHAIN_APPROX_NONE keeps every boundary pixel; CHAIN_APPROX_SIMPLE removes
    collinear intermediate pixels. }
  TCVTOOLContourApprox = (caNone, caSimple);

  TCVTOOLPointF = record
    X, Y: Double;
  end;

{ Extracts one outer contour per 8 connected non zero component. Offset is
  added to every point after tracing. Components are returned in the stable
  first-pixel raster order used by ConnectedComponentsPlane. }
function FindContoursPlane(const Src: TRasterPlane8;
  const Approx: TCVTOOLContourApprox = caSimple;
  const OffsetX: Integer = 0; const OffsetY: Integer = 0): TCVTOOLContourArray;

{ Binary host mask entry point. }
function FindContoursBinary(const Src: TMorphologyBinaryzation;
  const Approx: TCVTOOLContourApprox = caSimple;
  const OffsetX: Integer = 0; const OffsetY: Integer = 0): TCVTOOLContourArray;

{ Grey raster entry point: values below Threshold become background, then the
  plane extractor runs. Threshold is clamped to at least 1. }
function FindContoursRaster(const Src: TMRaster;
  const Threshold: Byte = 1;
  const Approx: TCVTOOLContourApprox = caSimple;
  const GrayMode: TCVTOOLGrayMode = gmAverage;
  const OffsetX: Integer = 0; const OffsetY: Integer = 0): TCVTOOLContourArray;

{ Signed shoelace area. With Oriented = False the absolute area is returned,
  matching cv::contourArea's default. }
function ContourArea(const C: TCVTOOLContour; const Oriented: Boolean = False): Double;

{ Sum of Euclidean segment lengths. Closed curves include the last-to-first
  segment. }
function ContourArcLength(const C: TCVTOOLContour; const Closed: Boolean = True): Double;

{ Arc length of one component's outer boundary chain, in pixels: axis steps
  count 1 and diagonal steps count sqrt(2), the convention OpenCV's arcLength
  uses. Zero when the label has no pixels. }
function ComponentBoundaryPerimeter(const CC: TCVTOOLConnectedComponents;
  const Label_: Integer): Double;

{ Integer bounding rectangle, right/bottom exclusive. Empty input returns
  Rect(0, 0, 0, 0). }
function ContourBoundingRect(const C: TCVTOOLContour): TRect;

{ Polygon centroid. Degenerate contours fall back to the arithmetic mean of
  their points; an empty contour returns (0, 0). }
function ContourCentroid(const C: TCVTOOLContour): TCVTOOLPointF;

{ Counter clockwise convex hull without duplicate endpoints. Collinear input
  returns its two extreme points; a single point is returned unchanged. }
function ConvexHull(const C: TCVTOOLContour): TCVTOOLContour;

{ Convexity defects of the contour, measured against its own convex hull.
  Depth is the OpenCV 8.8 fixed-point distance (pixels multiplied by 256). }
function ConvexityDefects(const C: TCVTOOLContour): TCVTOOLConvexityDefectArray;

{ Same defect computation with caller-supplied hull indices, matching
  cv::convexityDefects' second argument. }
function ConvexityDefectsWithHull(const C: TCVTOOLContour;
  const HullIndices: TCVTOOLIntArray): TCVTOOLConvexityDefectArray;

{ Convex hull vertex indices into C, equivalent to cv::convexHull with
  returnPoints=False. Returns nil for an empty contour. }
function ConvexHullIndices(const C: TCVTOOLContour): TCVTOOLIntArray;

{ Ramer-Douglas-Peucker reduction. Epsilon < 0 is clamped to zero. Closed
  sequences are split at the point farthest from the first vertex. }
function ApproxPolyDP(const C: TCVTOOLContour; const Epsilon: Double;
  const Closed: Boolean = True): TCVTOOLContour;

{ Returns 1 inside, 0 on the boundary, -1 outside. Coordinates are pixel
  centres, so an integer point exactly on a segment is reported as 0. }
function PointPolygonTest(const C: TCVTOOLContour; const P: TPoint): Integer;

{ Signed distance to the contour boundary: positive inside, negative outside,
  zero on the boundary. Empty contours return zero. }
function PointPolygonTestDistance(const C: TCVTOOLContour;
  const P: TPoint): Double;

{ True for fewer than four points, or when every non zero cross product has
  the same sign. Collinear triples are ignored. }
function ContourIsConvex(const C: TCVTOOLContour): Boolean;

implementation

const
  { Clockwise 8-neighbour ring starting at north. }
  DirX: array [0 .. 7] of Integer = (0, 1, 1, 1, 0, -1, -1, -1);
  DirY: array [0 .. 7] of Integer = (-1, -1, 0, 1, 1, 1, 0, -1);

procedure AppendPoint(var A: TCVTOOLContour; const P: TPoint);
var
  N: Integer;
begin
  N := Length(A);
  SetLength(A, N + 1);
  A[N] := P;
end;

function CloneContour(const C: TCVTOOLContour): TCVTOOLContour;
var
  I: Integer;
begin
  SetLength(Result, Length(C));
  for I := 0 to High(C) do
      Result[I] := C[I];
end;

function SamePoint(const A, B: TPoint): Boolean;
begin
  Result := (A.X = B.X) and (A.Y = B.Y);
end;

function DirIndex(const DX, DY: Integer): Integer;
begin
  if (DX = 0) and (DY = -1) then
      Result := 0
  else if (DX = 1) and (DY = -1) then
      Result := 1
  else if (DX = 1) and (DY = 0) then
      Result := 2
  else if (DX = 1) and (DY = 1) then
      Result := 3
  else if (DX = 0) and (DY = 1) then
      Result := 4
  else if (DX = -1) and (DY = 1) then
      Result := 5
  else if (DX = -1) and (DY = 0) then
      Result := 6
  else if (DX = -1) and (DY = -1) then
      Result := 7
  else
      Result := 6; { West is the initial backtrack; only used defensively. }
end;

function IsForeground(const CC: TCVTOOLConnectedComponents;
  const X, Y, Label_: Integer): Boolean;
begin
  Result := (X >= 0) and (Y >= 0) and (X < CC.Width) and (Y < CC.Height) and
    (CC.Labels[X, Y] = Label_);
end;

function FindNextBoundaryPixel(const CC: TCVTOOLConnectedComponents;
  const Cur, Prev: TPoint; const Label_: Integer; out Next: TPoint): Boolean;
var
  D, K, Step, NX, NY: Integer;
begin
  D := DirIndex(Prev.X - Cur.X, Prev.Y - Cur.Y);
  for K := 1 to 8 do
    begin
      Step := (D + K) mod 8;
      NX := Cur.X + DirX[Step];
      NY := Cur.Y + DirY[Step];
      if IsForeground(CC, NX, NY, Label_) then
        begin
          Next := Point(NX, NY);
          Exit(True);
        end;
    end;
  Result := False;
end;

{ Moore-neighbour border following. The component's topmost-leftmost pixel is
  the start; its west neighbour is background by construction, which gives a
  deterministic initial backtrack. The walk stops when the next boundary pixel
  would be the start again, so the start is stored exactly once. }
function TraceBoundary(const CC: TCVTOOLConnectedComponents;
  const Label_: Integer; const Start: TPoint;
  const OffsetX, OffsetY: Integer): TCVTOOLContour;
var
  Cur, Prev, Next: TPoint;
  HasNext: Boolean;
  Steps, MaxSteps: Int64;
begin
  Result := nil;
  AppendPoint(Result, Point(Start.X + OffsetX, Start.Y + OffsetY));

  Prev := Point(Start.X - 1, Start.Y);
  HasNext := FindNextBoundaryPixel(CC, Start, Prev, Label_, Next);
  if not HasNext then
      Exit;

  { The first move starts at the start pixel; Prev must follow it, otherwise
    the second step searches from the artificial west neighbour and can walk
    straight back to the start. }
  Prev := Start;
  Cur := Next;
  { A one pixel wide line is walked out and back, so allow twice the pixel
    count before declaring a runaway trace. }
  MaxSteps := Int64(CC.Width) * CC.Height * 2 + 16;
  Steps := 0;
  while not SamePoint(Cur, Start) do
    begin
      AppendPoint(Result, Point(Cur.X + OffsetX, Cur.Y + OffsetY));
      HasNext := FindNextBoundaryPixel(CC, Cur, Prev, Label_, Next);
      if not HasNext then
          Break;

      Prev := Cur;
      Cur := Next;
      Inc(Steps);
      if Steps > MaxSteps then
          Break;
    end;
end;

{ Removes a vertex when its two incident segments continue in the same
  direction. The dot product guard keeps a genuine 180 degree reversal, which
  would otherwise collapse a thin line to one point. }
function SimplifyCollinear(const C: TCVTOOLContour): TCVTOOLContour;
var
  Work, NextWork: array of Integer;
  I, Count, PrevIdx, NextIdx, K, Farthest, DX, DY: Integer;
  CA, CB, CCp: TPoint;
  Cross, Dot, D, MaxD: Int64;
  Changed: Boolean;
begin
  Count := Length(C);
  if Count <= 3 then
    begin
      Result := CloneContour(C);
      Exit;
    end;

  SetLength(Work, Count);
  for I := 0 to Count - 1 do
      Work[I] := I;

  repeat
    if Length(Work) <= 3 then
        Break;

    Changed := False;
    SetLength(NextWork, 0);
    for I := 0 to High(Work) do
      begin
        PrevIdx := Work[(I - 1 + Length(Work)) mod Length(Work)];
        NextIdx := Work[(I + 1) mod Length(Work)];
        CA := C[PrevIdx];
        CB := C[Work[I]];
        CCp := C[NextIdx];
        Cross := Int64(CB.X - CA.X) * Int64(CCp.Y - CB.Y) -
          Int64(CB.Y - CA.Y) * Int64(CCp.X - CB.X);
        Dot := Int64(CB.X - CA.X) * Int64(CCp.X - CB.X) +
          Int64(CB.Y - CA.Y) * Int64(CCp.Y - CB.Y);
        if (Cross = 0) and (Dot >= 0) then
            Changed := True
        else
          begin
            SetLength(NextWork, Length(NextWork) + 1);
            NextWork[High(NextWork)] := Work[I];
          end;
      end;

    if Changed then
      begin
        { A completely collinear component can lose every vertex in one pass.
          Keep two distinct endpoints so a thin line never collapses to empty. }
        if Length(NextWork) < 2 then
          begin
            SetLength(NextWork, 1);
            NextWork[0] := Work[0];
            Farthest := 0;
            MaxD := 0;
            for K := 1 to High(Work) do
              begin
                DX := C[Work[K]].X - C[Work[0]].X;
                DY := C[Work[K]].Y - C[Work[0]].Y;
                D := Int64(DX) * DX + Int64(DY) * DY;
                if D > MaxD then
                  begin
                    MaxD := D;
                    Farthest := K;
                  end;
              end;
            if Farthest > 0 then
              begin
                SetLength(NextWork, 2);
                NextWork[1] := Work[Farthest];
              end;
          end;
        Work := NextWork;
      end
    else
        Break;
  until False;

  SetLength(Result, Length(Work));
  for I := 0 to High(Work) do
      Result[I] := C[Work[I]];
end;

function FindContoursPlane(const Src: TRasterPlane8;
  const Approx: TCVTOOLContourApprox;
  const OffsetX: Integer; const OffsetY: Integer): TCVTOOLContourArray;
var
  CC: TCVTOOLConnectedComponents;
  Label_, X, StartY: Integer;
  Start: TPoint;
  Found: Boolean;
  Contour: TCVTOOLContour;
begin
  Result := nil;
  if (Src = nil) or Src.IsEmpty then
      Exit;

  CC := ConnectedComponentsPlane(Src, True);
  try
    SetLength(Result, CC.Count);
    for Label_ := 1 to CC.Count do
      begin
        { Stat.Top is the first row of the component, so only that row needs
          a left-to-right scan for the topmost-leftmost start pixel. }
        StartY := CC.Stat(Label_).Top;
        Start := Point(0, 0);
        Found := False;
        for X := 0 to CC.Width - 1 do
          if CC.Labels[X, StartY] = Label_ then
            begin
              Start := Point(X, StartY);
              Found := True;
              Break;
            end;

        if not Found then
            Continue;

        Contour := TraceBoundary(CC, Label_, Start, OffsetX, OffsetY);
        if Approx = caSimple then
            Contour := SimplifyCollinear(Contour);
        Result[Label_ - 1] := Contour;
      end;
  finally
    DisposeObject(CC);
  end;
end;

function FindContoursBinary(const Src: TMorphologyBinaryzation;
  const Approx: TCVTOOLContourApprox;
  const OffsetX: Integer; const OffsetY: Integer): TCVTOOLContourArray;
var
  P: TRasterPlane8;
  X, Y: Integer;
begin
  Result := nil;
  if Src = nil then
      Exit;

  P := TRasterPlane8.Create;
  try
    P.SetSize(Src.Width, Src.Height);
    for Y := 0 to P.Height - 1 do
      for X := 0 to P.Width - 1 do
        if Src.Pixel[X, Y] then
            P.Pixel[X, Y] := 255
        else
            P.Pixel[X, Y] := 0;
    Result := FindContoursPlane(P, Approx, OffsetX, OffsetY);
  finally
    DisposeObject(P);
  end;
end;

function FindContoursRaster(const Src: TMRaster;
  const Threshold: Byte;
  const Approx: TCVTOOLContourApprox;
  const GrayMode: TCVTOOLGrayMode;
  const OffsetX: Integer; const OffsetY: Integer): TCVTOOLContourArray;
var
  P: TRasterPlane8;
  X, Y, T: Integer;
begin
  Result := nil;
  if Src = nil then
      Exit;

  P := TRasterPlane8.Create;
  try
    P.BuildFromRaster(Src, GrayMode);
    T := Threshold;
    if T < 1 then
        T := 1;
    for Y := 0 to P.Height - 1 do
      for X := 0 to P.Width - 1 do
        if P.Pixel[X, Y] < T then
            P.Pixel[X, Y] := 0;
    Result := FindContoursPlane(P, Approx, OffsetX, OffsetY);
  finally
    DisposeObject(P);
  end;
end;

function ContourArea(const C: TCVTOOLContour; const Oriented: Boolean): Double;
var
  I, J, N: Integer;
  Sum: Double;
begin
  N := Length(C);
  if N < 3 then
    begin
      Result := 0;
      Exit;
    end;

  Sum := 0;
  for I := 0 to N - 1 do
    begin
      J := (I + 1) mod N;
      Sum := Sum + C[I].X * 1.0 * C[J].Y -
        C[J].X * 1.0 * C[I].Y;
    end;
  Sum := Sum * 0.5;
  if Oriented then
      Result := Sum
  else
      Result := Abs(Sum);
end;

function ContourArcLength(const C: TCVTOOLContour; const Closed: Boolean): Double;
var
  I, N: Integer;
  DX, DY: Double;
begin
  Result := 0;
  N := Length(C);
  if N < 2 then
      Exit;

  for I := 0 to N - 2 do
    begin
      DX := (C[I + 1].X - C[I].X) * 1.0;
      DY := (C[I + 1].Y - C[I].Y) * 1.0;
      Result := Result + Sqrt(DX * DX + DY * DY);
    end;

  if Closed then
    begin
      DX := (C[0].X - C[N - 1].X) * 1.0;
      DY := (C[0].Y - C[N - 1].Y) * 1.0;
      Result := Result + Sqrt(DX * DX + DY * DY);
    end;
end;

{ One component's outer boundary chain, traced from its topmost leftmost pixel.
  The perimeter is the Euclidean sum of the chain, so diagonal steps cost
  sqrt(2) and a digitised disc measures near its analytic circumference instead
  of the 4/Pi inflated staircase. }
function ComponentBoundaryPerimeter(const CC: TCVTOOLConnectedComponents;
  const Label_: Integer): Double;
var
  X, StartY: Integer;
  Start: TPoint;
  Found: Boolean;
  Contour: TCVTOOLContour;
begin
  Result := 0;
  if (CC = nil) or (Label_ < 1) or (Label_ > CC.Count) then
      Exit;

  StartY := CC.Stat(Label_).Top;
  Start := Point(0, 0);
  Found := False;
  for X := 0 to CC.Width - 1 do
    if CC.Labels[X, StartY] = Label_ then
      begin
        Start := Point(X, StartY);
        Found := True;
        Break;
      end;
  if not Found then
      Exit;

  Contour := TraceBoundary(CC, Label_, Start, 0, 0);
  Result := ContourArcLength(Contour, True);
end;

function ContourBoundingRect(const C: TCVTOOLContour): TRect;
var
  I, MinX, MinY, MaxX, MaxY: Integer;
begin
  if Length(C) = 0 then
    begin
      Result := Rect(0, 0, 0, 0);
      Exit;
    end;

  MinX := C[0].X;
  MaxX := C[0].X;
  MinY := C[0].Y;
  MaxY := C[0].Y;
  for I := 1 to High(C) do
    begin
      if C[I].X < MinX then MinX := C[I].X;
      if C[I].X > MaxX then MaxX := C[I].X;
      if C[I].Y < MinY then MinY := C[I].Y;
      if C[I].Y > MaxY then MaxY := C[I].Y;
    end;
  Result := Rect(MinX, MinY, MaxX + 1, MaxY + 1);
end;

function ContourCentroid(const C: TCVTOOLContour): TCVTOOLPointF;
var
  I, J, N: Integer;
  Area2, SumX, SumY, A: Double;
begin
  Result.X := 0;
  Result.Y := 0;
  N := Length(C);
  if N = 0 then
      Exit;

  if N < 3 then
    begin
      for I := 0 to N - 1 do
        begin
          Result.X := Result.X + C[I].X;
          Result.Y := Result.Y + C[I].Y;
        end;
      Result.X := Result.X / N;
      Result.Y := Result.Y / N;
      Exit;
    end;

  Area2 := 0;
  SumX := 0;
  SumY := 0;
  for I := 0 to N - 1 do
    begin
      J := (I + 1) mod N;
      A := C[I].X * 1.0 * C[J].Y - C[J].X * 1.0 * C[I].Y;
      Area2 := Area2 + A;
      SumX := SumX + (C[I].X + C[J].X) * 1.0 * A;
      SumY := SumY + (C[I].Y + C[J].Y) * 1.0 * A;
    end;

  if Abs(Area2) < 1E-12 then
    begin
      for I := 0 to N - 1 do
        begin
          Result.X := Result.X + C[I].X;
          Result.Y := Result.Y + C[I].Y;
        end;
      Result.X := Result.X / N;
      Result.Y := Result.Y / N;
      Exit;
    end;

  Result.X := SumX / (3 * Area2);
  Result.Y := SumY / (3 * Area2);
end;

function Cross(const A, B, C: TPoint): Int64;
begin
  Result := Int64(B.X - A.X) * Int64(C.Y - A.Y) -
    Int64(B.Y - A.Y) * Int64(C.X - A.X);
end;

procedure SortPoints(var A: TCVTOOLContour);
var
  I, J: Integer;
  Key: TPoint;
begin
  for I := 1 to High(A) do
    begin
      Key := A[I];
      J := I - 1;
      while (J >= 0) and ((A[J].X > Key.X) or
        ((A[J].X = Key.X) and (A[J].Y > Key.Y))) do
        begin
          A[J + 1] := A[J];
          Dec(J);
        end;
      A[J + 1] := Key;
    end;
end;

function ConvexHull(const C: TCVTOOLContour): TCVTOOLContour;
var
  Sorted, Points, ChainLow, ChainHigh: TCVTOOLContour;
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

  Sorted := CloneContour(C);
  SortPoints(Sorted);

  { Remove exact duplicates before the chain. }
  SetLength(Points, 0);
  for I := 0 to N - 1 do
    if (Length(Points) = 0) or
      (Sorted[I].X <> Points[High(Points)].X) or
      (Sorted[I].Y <> Points[High(Points)].Y) then
        AppendPoint(Points, Sorted[I]);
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
        (Cross(ChainLow[High(ChainLow) - 1],
          ChainLow[High(ChainLow)], Points[I]) <= 0) do
          SetLength(ChainLow, Length(ChainLow) - 1);
      AppendPoint(ChainLow, Points[I]);
    end;

  SetLength(ChainHigh, 0);
  for I := N - 1 downto 0 do
    begin
      while (Length(ChainHigh) >= 2) and
        (Cross(ChainHigh[High(ChainHigh) - 1],
          ChainHigh[High(ChainHigh)], Points[I]) <= 0) do
          SetLength(ChainHigh, Length(ChainHigh) - 1);
      AppendPoint(ChainHigh, Points[I]);
    end;

  K := Length(ChainLow) + Length(ChainHigh) - 2;
  SetLength(Result, K);
  for I := 0 to Length(ChainLow) - 2 do
      Result[I] := ChainLow[I];
  for I := 0 to Length(ChainHigh) - 2 do
      Result[Length(ChainLow) - 1 + I] := ChainHigh[I];
end;

function DistancePointSegment(const P, A, B: TPoint): Double;
var
  DX, DY, T, D2: Double;
begin
  DX := (B.X - A.X) * 1.0;
  DY := (B.Y - A.Y) * 1.0;
  D2 := DX * DX + DY * DY;
  if D2 = 0 then
      Result := Sqrt(Sqr((P.X - A.X) * 1.0) + Sqr((P.Y - A.Y) * 1.0))
  else
    begin
      T := ((P.X - A.X) * 1.0 * DX + (P.Y - A.Y) * 1.0 * DY) / D2;
      if T < 0 then T := 0;
      if T > 1 then T := 1;
      Result := Sqrt(Sqr(P.X * 1.0 - (A.X + T * DX)) +
        Sqr(P.Y * 1.0 - (A.Y + T * DY)));
    end;
end;

procedure RDPRange(const C: TCVTOOLContour; const A, B: Integer;
  const Epsilon: Double; var OutC: TCVTOOLContour);
var
  I, Index: Integer;
  D, MaxD: Double;
begin
  Index := -1;
  MaxD := 0;
  for I := A + 1 to B - 1 do
    begin
      D := DistancePointSegment(C[I], C[A], C[B]);
      if D > MaxD then
        begin
          MaxD := D;
          Index := I;
        end;
    end;

  if MaxD > Epsilon then
    begin
      RDPRange(C, A, Index, Epsilon, OutC);
      RDPRange(C, Index, B, Epsilon, OutC);
    end
  else
      AppendPoint(OutC, C[B]);
end;

function ApproxPolyDP(const C: TCVTOOLContour; const Epsilon: Double;
  const Closed: Boolean): TCVTOOLContour;
var
  Work, OutC: TCVTOOLContour;
  Eps: Double;
  I, N, FarIndex: Integer;
  FarDist, D: Double;
begin
  N := Length(C);
  if N <= 2 then
    begin
      Result := CloneContour(C);
      Exit;
    end;

  Eps := Epsilon;
  if Eps < 0 then
      Eps := 0;
  if (not Closed) and (Eps = 0) then
    begin
      Result := CloneContour(C);
      Exit;
    end;

  if Closed then
    begin
      SetLength(Work, N + 1);
      for I := 0 to N - 1 do
          Work[I] := C[I];
      Work[N] := C[0];
    end
  else
      Work := CloneContour(C);

  SetLength(OutC, 0);
  AppendPoint(OutC, Work[0]);

  if Closed then
    begin
      { Split at the point farthest from the start so the result does not
        depend on where the cyclic sequence happened to begin. }
      FarIndex := 0;
      FarDist := 0;
      for I := 1 to N - 1 do
        begin
          D := Sqrt(Sqr((C[I].X - C[0].X) * 1.0) +
            Sqr((C[I].Y - C[0].Y) * 1.0));
          if D > FarDist then
            begin
              FarDist := D;
              FarIndex := I;
            end;
        end;
      if FarIndex > 0 then
        begin
          RDPRange(Work, 0, FarIndex, Eps, OutC);
          RDPRange(Work, FarIndex, N, Eps, OutC);
        end
      else
          RDPRange(Work, 0, N, Eps, OutC);
    end
  else
      RDPRange(Work, 0, N - 1, Eps, OutC);

  if (Length(OutC) > 1) and SamePoint(OutC[0], OutC[High(OutC)]) then
      SetLength(OutC, Length(OutC) - 1);

  if (Length(OutC) = 1) and (N > 1) then
    begin
      { Degenerate epsilon swallowed every vertex. Keep one far point. }
      if Closed then
        begin
          FarIndex := 0;
          FarDist := 0;
          for I := 1 to N - 1 do
            begin
              D := Sqrt(Sqr((C[I].X - C[0].X) * 1.0) +
                Sqr((C[I].Y - C[0].Y) * 1.0));
              if D > FarDist then
                begin
                  FarDist := D;
                  FarIndex := I;
                end;
            end;
          AppendPoint(OutC, C[FarIndex]);
        end
      else
          AppendPoint(OutC, C[N - 1]);
    end;

  Result := OutC;
end;

function OnSegment(const A, B, P: TPoint): Boolean;
var
  Crs, Dot: Int64;
begin
  if (A.X = B.X) and (A.Y = B.Y) then
    begin
      Result := SamePoint(A, P);
      Exit;
    end;

  Crs := Int64(B.X - A.X) * Int64(P.Y - A.Y) -
    Int64(B.Y - A.Y) * Int64(P.X - A.X);
  Dot := Int64(P.X - A.X) * Int64(P.X - B.X) +
    Int64(P.Y - A.Y) * Int64(P.Y - B.Y);
  Result := (Crs = 0) and (Dot <= 0);
end;

function PointPolygonTest(const C: TCVTOOLContour; const P: TPoint): Integer;
var
  I, J, N: Integer;
  Inside: Boolean;
  XI, YI, YJ, XInters: Double;
begin
  N := Length(C);
  if N = 0 then
    begin
      Result := -1;
      Exit;
    end;

  for I := 0 to N - 1 do
    begin
      J := (I + 1) mod N;
      if OnSegment(C[I], C[J], P) then
        begin
          Result := 0;
          Exit;
        end;
    end;

  Inside := False;
  J := N - 1;
  for I := 0 to N - 1 do
    begin
      YI := C[I].Y;
      YJ := C[J].Y;
      if (YI > P.Y) <> (YJ > P.Y) then
        begin
          XI := C[I].X;
          XInters := XI + (P.Y - YI) * (C[J].X - XI) / (YJ - YI);
          if P.X < XInters then
              Inside := not Inside;
        end;
      J := I;
    end;

  if Inside then
      Result := 1
  else
      Result := -1;
end;

function PointPolygonTestDistance(const C: TCVTOOLContour;
  const P: TPoint): Double;
var
  I, J, N, Sign: Integer;
  D, MinD: Double;
begin
  N := Length(C);
  if N = 0 then
    begin
      Result := 0.0;
      Exit;
    end;

  Sign := PointPolygonTest(C, P);
  if Sign = 0 then
    begin
      Result := 0.0;
      Exit;
    end;

  MinD := 1.7976931348623157E308;
  for I := 0 to N - 1 do
    begin
      J := (I + 1) mod N;
      D := DistancePointSegment(P, C[I], C[J]);
      if D < MinD then
          MinD := D;
    end;

  if Sign > 0 then
      Result := MinD
  else
      Result := -MinD;
end;

function ConvexHullIndices(const C: TCVTOOLContour): TCVTOOLIntArray;
var
  H: TCVTOOLContour;
  Used: array of Boolean;
  N, HN, I, J: Integer;
begin
  Result := nil;
  N := Length(C);
  if N = 0 then
      Exit;
  H := ConvexHull(C);
  HN := Length(H);
  if HN = 0 then
      Exit;

  SetLength(Result, HN);
  SetLength(Used, N);
  for I := 0 to HN - 1 do
    begin
      Result[I] := -1;
      for J := 0 to N - 1 do
        if (not Used[J]) and (C[J].X = H[I].X) and (C[J].Y = H[I].Y) then
          begin
            Result[I] := J;
            Used[J] := True;
            Break;
          end;
    end;
  for I := 0 to HN - 1 do
    if Result[I] < 0 then
      begin
        Result := nil;
        Exit;
      end;
end;

function ConvexityDefectsWithHull(const C: TCVTOOLContour;
  const HullIndices: TCVTOOLIntArray): TCVTOOLConvexityDefectArray;
var
  HIdx: TCVTOOLIntArray;
  N, HN, I, J, K, S, Steps, AIdx, BIdx, FarIdx, DepthVal: Integer;
  MaxD, D: Double;
  A, B, P: TPoint;
  TmpIdx: Integer;
begin
  Result := nil;
  N := Length(C);
  if N < 3 then
      Exit;
  HN := Length(HullIndices);
  if HN < 3 then
      Exit;

  SetLength(HIdx, HN);
  for I := 0 to HN - 1 do
    begin
      if (HullIndices[I] < 0) or (HullIndices[I] >= N) then
          Exit;
      HIdx[I] := HullIndices[I];
    end;

  { A clockwise contour visits the hull in the reverse order. }
  if ContourArea(C, True) < 0 then
    for I := 0 to (HN div 2) - 1 do
      begin
        TmpIdx := HIdx[I];
        HIdx[I] := HIdx[HN - 1 - I];
        HIdx[HN - 1 - I] := TmpIdx;
      end;

  for K := 0 to HN - 1 do
    begin
      AIdx := HIdx[K];
      BIdx := HIdx[(K + 1) mod HN];
      if AIdx = BIdx then
          Continue;
      Steps := (BIdx - AIdx + N) mod N;
      if Steps <= 1 then
          Continue;

      A := C[AIdx];
      B := C[BIdx];
      MaxD := 0.0;
      FarIdx := -1;
      for S := 1 to Steps - 1 do
        begin
          J := (AIdx + S) mod N;
          P := C[J];
          D := Abs((B.X - A.X) * 1.0 * (P.Y - A.Y) -
            (B.Y - A.Y) * 1.0 * (P.X - A.X));
          D := D / Sqrt(Sqr((B.X - A.X) * 1.0) + Sqr((B.Y - A.Y) * 1.0));
          if D > MaxD then
            begin
              MaxD := D;
              FarIdx := J;
            end;
        end;

      if FarIdx >= 0 then
        begin
          DepthVal := Round(MaxD * 256.0);
          if DepthVal > 0 then
            begin
              SetLength(Result, Length(Result) + 1);
              Result[High(Result)].StartIndex := AIdx;
              Result[High(Result)].EndIndex := BIdx;
              Result[High(Result)].FarIndex := FarIdx;
              Result[High(Result)].Depth := DepthVal;
            end;
        end;
    end;
end;

function ConvexityDefects(const C: TCVTOOLContour): TCVTOOLConvexityDefectArray;
var
  HIdx: TCVTOOLIntArray;
begin
  HIdx := ConvexHullIndices(C);
  Result := ConvexityDefectsWithHull(C, HIdx);
end;

function ContourIsConvex(const C: TCVTOOLContour): Boolean;
var
  I, J, K, N: Integer;
  Crs: Int64;
  Pos, Neg: Boolean;
begin
  N := Length(C);
  if N < 4 then
    begin
      Result := True;
      Exit;
    end;

  Pos := False;
  Neg := False;
  for I := 0 to N - 1 do
    begin
      J := (I + 1) mod N;
      K := (I + 2) mod N;
      Crs := Cross(C[I], C[J], C[K]);
      if Crs > 0 then Pos := True;
      if Crs < 0 then Neg := True;
    end;
  Result := not (Pos and Neg);
end;

end.


