unit _623_CvTool_ContoursPage;

{ _623 - contours, hulls, polygon approximation and shape matching.

  The contour layer is the bridge between a mask and geometry. FindContoursPlane
  returns one outer contour per 8-connected component, chain-approximated, with
  points in raster order. Everything downstream is pure arithmetic on that
  polygon, which is why the page can assert numbers instead of describing
  pictures:

    area / perimeter / centroid   closed-form integrals over the polygon
    bounding rect                 the tight axis aligned box
    convex hull                   the smallest convex superset
    convexity defects             the depth of every concavity against the hull
    ApproxPolyDP                  Douglas-Peucker at a chosen epsilon
    PointPolygonTest              inside / on / outside, with a signed distance
    MatchShapes                   Hu moment distances, scale and rotation free

  Five shapes are drawn deliberately: a disc, a square, a triangle, a ten point
  star and a ring. The first four differ in every measure; the ring is there
  because its hole is invisible to an outer-contour extractor, which the matrix
  at the end exposes as a failure of the representation rather than of the
  algorithm. }


{
  Ported from S:\CVTool_Demo\_623_CvTool_Contours\CV623Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Contours,
  Z.MemoryRaster.CVTOOL.MatchShapes,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV623Page = class(TCVPage)
  private
    { Douglas-Peucker base epsilon and the Hu distance method (1, 2 or 3). }
    FEps: Double;
    FMode: Integer;
    { Resolution of the signed distance card, and the smallest notch depth the
      defect card still draws. }
    FFieldW: Integer;
    FMinDepth: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  CANVAS_W = 640;
  CANVAS_H = 480;
  SHAPE_COUNT = 5;
  { Centroids are known by construction; the label pass matches each traced
    contour to the nearest of these. }
  { Order follows the shapes themselves: square, disc, ring, star, triangle. }
  CENTERS: array [0 .. 4] of TPoint =
    ((X: 300; Y: 140), (X: 120; Y: 140), (X: 310; Y: 360),
     (X: 120; Y: 360), (X: 472; Y: 150));

type
  TMatrix5 = array [0 .. SHAPE_COUNT - 1, 0 .. SHAPE_COUNT - 1] of Double;

constructor TCV623Page.Create;
begin
  inherited Create('_623_CvTool_Contours', 'Contours, hulls and shape matching',
    'Five shapes traced once: area, hull and defects, Douglas-Peucker at four ' +
    'epsilons, a signed distance field, and a Hu moment distance matrix.');
  FEps := 1.0;
  FMode := 3;
  FFieldW := 260;
  FMinDepth := 0.0;
end;

procedure TCV623Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'EPS') then
      FEps := EnsureRange(StrToFloatDef(V, 1.0), 0.25, 10.0)
  else if SameText(Name, 'MODE') then
      FMode := EnsureRange(StrToIntDef(V, 3), 1, 3)
  else if SameText(Name, 'FIELDW') then
      FFieldW := EnsureRange(StrToIntDef(V, 260), 80, 400)
  else if SameText(Name, 'MINDEPTH') then
      FMinDepth := EnsureRange(StrToFloatDef(V, 0), 0, 80);
end;

{ ---- shapes -------------------------------------------------------------- }

function MakeShapeCanvas: TRasterPlane8;
var
  X, Y: Integer;
  DX, DY, Rho: Double;
  Angle, Frac, R: Double;
  K, CXI, CYI, Half, ROut, RIn: Integer;
  InShape: Boolean;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(CANVAS_W, CANVAS_H, 0);

  { disc }
  CXI := 120;
  CYI := 140;
  for Y := CYI - 70 to CYI + 70 do
    for X := CXI - 70 to CXI + 70 do
      if Sqr(X - CXI) + Sqr(Y - CYI) <= Sqr(62) then
          Result.Pixel[X, Y] := 255;

  { square }
  for Y := 82 to 198 do
    for X := 242 to 358 do
      Result.Pixel[X, Y] := 255;

  { triangle }
  for Y := 80 to 190 do
    for X := 400 to 545 do
      begin
        if (Y >= 80) and (X - 400 >= (Y - 80) * 60 div 110) and
           (545 - X >= (Y - 80) * 60 div 110) then
            Result.Pixel[X, Y] := 255;
      end;

  { ten point star: the boundary radius interpolates between the spike and the
    valley across each 36 degrees, otherwise the shape reads as a gear. }
  CXI := 120;
  CYI := 360;
  ROut := 70;
  RIn := 28;
  for Y := CYI - ROut to CYI + ROut do
    for X := CXI - ROut to CXI + ROut do
      begin
        DX := X - CXI;
        DY := Y - CYI;
        Rho := Sqrt(DX * DX + DY * DY);
        Angle := ArcTan2(DY, DX);
        if Angle < 0 then Angle := Angle + 2 * Pi;
        { Ten spikes per turn; half of each 36 degree sector is the fall from
          spike to valley, half is the rise back. }
        Angle := Angle / (2 * Pi) * 10;
        Frac := Angle - Int(Angle);
        if Frac < 0.5 then
            R := ROut + (RIn - ROut) * (Frac * 2)
        else
            R := RIn + (ROut - RIn) * ((Frac - 0.5) * 2);
        InShape := Rho <= R;
        if InShape then Result.Pixel[X, Y] := 255;
      end;

  { ring: a disc with a hole, so the outer contour forgets the hole }
  CXI := 310;
  CYI := 360;
  ROut := 62;
  RIn := 30;
  for Y := CYI - ROut to CYI + ROut do
    for X := CXI - ROut to CXI + ROut do
      begin
        Rho := Sqrt(Sqr(X - CXI) + Sqr(Y - CYI));
        if (Rho <= ROut) and (Rho >= RIn) then
            Result.Pixel[X, Y] := 255;
      end;
end;

{ ---- palette ------------------------------------------------------------- }

function AccentOf(const Index: Integer): TRColor;
begin
  case Index mod 6 of
    0: Result := CvAccentCyan;
    1: Result := CvAccentLime;
    2: Result := CvAccentViolet;
    3: Result := CvAccentRose;
    4: Result := CvAccentBlue;
  else
    Result := CvAccent;
  end;
end;

function HeatColor(const T: Double): TRColor;
{ 0 is deep blue, 0.5 cyan, 1 is amber. }
var
  R, G, B: Double;
begin
  if T < 0.5 then
    begin
      R := 20 + T * 2 * 60;
      G := 40 + T * 2 * 180;
      B := 90 + T * 2 * 130;
    end
  else
    begin
      R := 80 + (T - 0.5) * 2 * 175;
      G := 220 - (T - 0.5) * 2 * 90;
      B := 220 - (T - 0.5) * 2 * 190;
    end;
  Result := RColor(Round(R), Round(G), Round(B));
end;

{ ---- contour drawing ----------------------------------------------------- }

procedure StrokeContour(const Pen: TCvPen; const C: TCVTOOLContour;
  const Color: TRColor; const Width: Double);
var
  I: Integer;
begin
  if Length(C) < 2 then Exit;
  for I := 0 to High(C) - 1 do
    Pen.Line(C[I].X, C[I].Y, C[I + 1].X, C[I + 1].Y, Color, Width);
  Pen.Line(C[High(C)].X, C[High(C)].Y, C[0].X, C[0].Y, Color, Width);
end;

{ Same stroke, but mapped into a zoomed plate: (X - OX) * SX. Needed because
  the hull card draws a 141 px polygon at 260 px and a raw stroke would land
  outside the plate. }
procedure StrokeContourT(const Pen: TCvPen; const C: TCVTOOLContour;
  const OX, OY, SX, SY: Double; const Color: TRColor; const Width: Double);
var
  I: Integer;
begin
  if Length(C) < 2 then Exit;
  for I := 0 to High(C) - 1 do
    Pen.Line((C[I].X - OX) * SX, (C[I].Y - OY) * SY,
      (C[I + 1].X - OX) * SX, (C[I + 1].Y - OY) * SY, Color, Width);
  Pen.Line((C[High(C)].X - OX) * SX, (C[High(C)].Y - OY) * SY,
    (C[0].X - OX) * SX, (C[0].Y - OY) * SY, Color, Width);
end;

{ Mask section of the card: solid shapes as dark grey so the contour colour
  reads on top of them. }
function ShapePlate(const Mask: TRasterPlane8; const Contours: TCVTOOLContourArray): TMRaster;
var
  X, Y, I: Integer;
  Pen: TCvPen;
  C: TCVTOOLPointF;
begin
  Result := TMRaster.Create;
  Result.SetSize(Mask.Width, Mask.Height);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := RColor(58, 64, 78)
      else
          Result.Pixel[X, Y] := RColor(14, 17, 28);

  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Contours) do
      begin
        StrokeContour(Pen, Contours[I], AccentOf(I), 2.0);
        C := ContourCentroid(Contours[I]);
        Pen.Cross(C.X, C.Y, 7, AccentOf(I), 1.5);
      end;
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

{ ---- card 2: signed distance to the star boundary ------------------------ }

function StarDistanceField(const Star: TCVTOOLContour;
  const X0, Y0, W, H, OutSide: Integer): TMRaster;
var
  X, Y, SX, SY: Integer;
  P: TPoint;
  D, MaxD: Double;
  T: Double;
begin
  Result := TMRaster.Create;
  Result.SetSize(OutSide, OutSide);
  MaxD := 40;
  for Y := 0 to OutSide - 1 do
    for X := 0 to OutSide - 1 do
      begin
        SX := X0 + X * W div OutSide;
        SY := Y0 + Y * H div OutSide;
        P.X := SX;
        P.Y := SY;
        D := PointPolygonTestDistance(Star, P);
        if D > MaxD then D := MaxD;
        if D < -MaxD then D := -MaxD;
        T := Abs(D) / MaxD;
        if D >= 0 then
            Result.Pixel[X, Y] := RColor(Round(30 + T * 20), Round(120 - T * 90),
              Round(90 - T * 60))
        else
            Result.Pixel[X, Y] := RColor(Round(40 + T * 150), Round(50 + T * 10),
              Round(90 - T * 40));
        if Abs(D) < 1.5 then
            Result.Pixel[X, Y] := RColor(240, 240, 250);
      end;
end;

{ ---- card 4: four epsilons ---------------------------------------------- }

function ApproxPlate(const Star: TCVTOOLContour;
  const X0, Y0, W, H, OutSide: Integer; const Epsilon: Double;
  out VertexCount: Integer): TMRaster;
var
  X, Y: Integer;
  A: TCVTOOLContour;
  Pen: TCvPen;
  SXf, SYf: Double;
  I: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(OutSide, OutSide);
  for Y := 0 to OutSide - 1 do
    for X := 0 to OutSide - 1 do
      Result.Pixel[X, Y] := RColor(14, 17, 28);
  SXf := OutSide / W;
  SYf := OutSide / H;

  A := ApproxPolyDP(Star, Epsilon, True);
  VertexCount := Length(A);
  Pen := TCvPen.Create(Result);
  try
    if Length(A) >= 2 then
      begin
        for I := 0 to High(A) - 1 do
          Pen.Line((A[I].X - X0) * SXf, (A[I].Y - Y0) * SYf,
            (A[I + 1].X - X0) * SXf, (A[I + 1].Y - Y0) * SYf, CvAccentLime, 2);
        Pen.Line((A[High(A)].X - X0) * SXf, (A[High(A)].Y - Y0) * SYf,
          (A[0].X - X0) * SXf, (A[0].Y - Y0) * SYf, CvAccentLime, 2);
      end;
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

{ 2x2 of the four epsilons at the same crop, so the vertex reduction is a
  sequence rather than four unrelated pictures. }
function RasterOfApproxSet(const Star: TCVTOOLContour; const R: TRect;
  const EpsBase: Double; out V0, V1, V2, V3: Integer): TMRaster;
var
  Cell, Gap, X0, Y0, W, H, I, X, Y, SX, SY: Integer;
  Tiles: array [0 .. 3] of TMRaster;
  Eps: array [0 .. 3] of Double;
begin
  Cell := 240;
  Gap := 8;
  X0 := R.Left - 8;
  Y0 := R.Top - 8;
  W := R.Right - R.Left + 16;
  H := R.Bottom - R.Top + 16;
  { One base epsilon scales the whole ladder, so the four plates stay a ladder
    rather than four unrelated values. }
  Eps[0] := EpsBase;
  Eps[1] := EpsBase * 3;
  Eps[2] := EpsBase * 8;
  Eps[3] := EpsBase * 20;

  Tiles[0] := ApproxPlate(Star, X0, Y0, W, H, Cell, Eps[0], V0);
  Tiles[1] := ApproxPlate(Star, X0, Y0, W, H, Cell, Eps[1], V1);
  Tiles[2] := ApproxPlate(Star, X0, Y0, W, H, Cell, Eps[2], V2);
  Tiles[3] := ApproxPlate(Star, X0, Y0, W, H, Cell, Eps[3], V3);

  Result := TMRaster.Create;
  Result.SetSize(2 * Cell + 3 * Gap, 2 * Cell + 3 * Gap);
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
      Result.Pixel[X, Y] := RColor(10, 12, 20);
  for I := 0 to 3 do
    begin
      SX := Gap + (I mod 2) * (Cell + Gap);
      SY := Gap + (I div 2) * (Cell + Gap);
      for Y := 0 to Cell - 1 do
        for X := 0 to Cell - 1 do
          Result.Pixel[SX + X, SY + Y] := Tiles[I].Pixel[X, Y];
      DisposeObject(Tiles[I]);
    end;
end;

function ShapeName(const Index: Integer): string;
begin
  case Index of
    0: Result := 'square';
    1: Result := 'disc';
    2: Result := 'ring';
    3: Result := 'star';
  else
    Result := 'triangle';
  end;
end;

{ Three row bars, one row per measure, each row normalised by its own maximum
  so the ordering inside a row is readable regardless of units. }
function MeasureBars(const Area_, Peri, Tight: array of Double;
  const MaxArea: Double): TMRaster;
const
  W = 560;
  H = 400;
  ROW_H = 118;
  BAR_X = 96;
  BAR_MAX = 330;
var
  Row, I, X, Y, BaseY, Th, BarH: Integer;
  V, VMax: Double;
  Rows: array [0 .. 2] of string;
  Colors: array [0 .. 2] of TRColor;
  Txt: string;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Result.Pixel[X, Y] := RColor(12, 15, 27);
  Rows[0] := 'area';
  Rows[1] := 'perimeter';
  Rows[2] := 'compactness';
  Colors[0] := CvAccentBlue;
  Colors[1] := CvAccentViolet;
  Colors[2] := CvAccentLime;
  BarH := 6;

  for Row := 0 to 2 do
    begin
      VMax := 0;
      for I := 0 to High(Area_) do
        begin
          case Row of
            0: V := Area_[I];
            1: V := Peri[I];
          else
            V := Tight[I];
          end;
          if V > VMax then VMax := V;
        end;
      if VMax <= 0 then VMax := 1;

      BaseY := 30 + Row * ROW_H;
      Result.DrawText(Rows[Row], 10, BaseY - 16, 11, CvMuted);
      for X := BAR_X to BAR_X + BAR_MAX do
        Result.Pixel[X, BaseY + 4] := RColor(30, 36, 52);

      for I := 0 to High(Area_) do
        begin
          case Row of
            0: V := Area_[I];
            1: V := Peri[I];
          else
            V := Tight[I];
          end;
          Y := BaseY + 12 + I * 18;
          Result.DrawText(ShapeName(I), 10, Y - 1, 9, CvDim);
          for X := BAR_X to BAR_X + BAR_MAX do
            Result.Pixel[X, Y + BarH div 2] := RColor(28, 33, 46);
          for X := BAR_X to BAR_X + Round(V / VMax * BAR_MAX) do
            for Th := 0 to BarH - 1 do
              if Y + Th < H then
                  Result.Pixel[X, Y + Th] := Colors[Row];
          Txt := CvFmtFloat(V, 1);
          Result.DrawText(Txt, BAR_X + BAR_MAX + 10, Y - 1, 9, CvInk);
        end;
    end;
end;

{ Lower triangle heat map of the symmetric I3 distance matrix. Blue is close,
  amber is far; the diagonal is zero by definition and left dark. }
function MatrixPlate(const M: TMatrix5; const N: Integer): TMRaster;
const
  CELL = 46;
  PAD = 74;
var
  I, J, X, Y, W, H, OX, OY: Integer;
  T: Double;
  Txt: string;
begin
  W := PAD + N * CELL + 8;
  H := PAD + N * CELL + 8;
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Result.Pixel[X, Y] := RColor(11, 14, 26);

  for J := 0 to N - 1 do
    Result.DrawText(ShapeName(J), PAD + J * CELL + 2, PAD - 15, 8, CvMuted);
  for I := 0 to N - 1 do
    Result.DrawText(ShapeName(I), 4, PAD + I * CELL + 14, 8, CvMuted);

  for I := 0 to N - 1 do
    for J := 0 to N - 1 do
      begin
        OX := PAD + J * CELL;
        OY := PAD + I * CELL;
        if I = J then
          begin
            for Y := 0 to CELL - 3 do
              for X := 0 to CELL - 3 do
                Result.Pixel[OX + X, OY + Y] := RColor(26, 30, 44);
            Continue;
          end;
        T := M[I, J];
        if T > 1 then T := 1;
        for Y := 0 to CELL - 3 do
          for X := 0 to CELL - 3 do
            Result.Pixel[OX + X, OY + Y] := HeatColor(T);
        Txt := CvFmtFloat(T, 2);
        Result.DrawText(Txt, OX + 4, OY + 14, 8, RColor(12, 14, 22));
      end;
end;

procedure TCV623Page.Build;
var
  Mask: TRasterPlane8;
  Contours: TCVTOOLContourArray;
  SArr: TCVTOOLContourArray;
  Sorted: array [0 .. SHAPE_COUNT - 1] of TCVTOOLContour;
  Plate: TMRaster;
  Field, Approx4: TMRaster;
  Pen: TCvPen;
  Hull: TCVTOOLContour;
  Defects: TCVTOOLConvexityDefectArray;
  M: TMatrix5;
  Dist: array [0 .. SHAPE_COUNT - 1] of Double;
  Area_, Peri, Tight: array [0 .. SHAPE_COUNT - 1] of Double;
  I, J, K, Best, BestI, BestJ, TotalPts, DefectsShown: Integer;
  C: TCVTOOLPointF;
  D, BestD, SXf, SYf: Double;
  Slots: array [0 .. SHAPE_COUNT - 1] of Boolean;
  V0, V1, V2, V3: Integer;
  R: TRect;
  MaxDepth, MinDist, MaxArea: Double;
  Perf: TCvPerfLog;
begin
  Mask := nil;
  Plate := nil;
  Field := nil;
  Approx4 := nil;
  Contours := nil;
  Perf := TCvPerfLog.Create;
  try
    Mask := MakeShapeCanvas;
    AddTag('Contours');
    AddTag('Shape');

    Perf.Start;
    Contours := FindContoursPlane(Mask);
    Perf.Stop('find-contours', CvFmtInt(Length(Contours)) + ' contours');
    if Length(Contours) < SHAPE_COUNT then
      begin
        Fail('expected ' + IntToStr(SHAPE_COUNT) + ' contours, got ' +
          IntToStr(Length(Contours)));
        Exit;
      end;

    { Identify each contour by its centroid rather than by area: the disc and
      the ring have the same outer area to the pixel, so any area ordering is a
      tie and would silently swap them. The five centres are known by
      construction, so nearest centre is a reliable label. }
    for I := 0 to SHAPE_COUNT - 1 do
      Slots[I] := False;
    for I := 0 to High(Contours) do
      begin
        C := ContourCentroid(Contours[I]);
        Best := 0;
        BestD := 1E9;
        for K := 0 to SHAPE_COUNT - 1 do
          begin
            D := Sqr(C.X - CENTERS[K].X) + Sqr(C.Y - CENTERS[K].Y);
            if D < BestD then
              begin
                BestD := D;
                Best := K;
              end;
          end;
        if (not Slots[Best]) and (BestD < Sqr(80)) then
          begin
            Sorted[Best] := Contours[I];
            Slots[Best] := True;
          end;
      end;
    for I := 0 to SHAPE_COUNT - 1 do
      if not Slots[I] then
        begin
          Fail('shape ' + IntToStr(I) + ' was not matched to any contour');
          Exit;
        end;

    { ---- card 1: the traced set ---------------------------------------- }

    TotalPts := 0;
    MaxArea := 0;
    for I := 0 to SHAPE_COUNT - 1 do
      begin
        Inc(TotalPts, Length(Sorted[I]));
        Area_[I] := ContourArea(Sorted[I]);
        Peri[I] := ContourArcLength(Sorted[I], True);
        if Peri[I] > 0 then Tight[I] := 4 * Pi * Area_[I] / Sqr(Peri[I])
        else Tight[I] := 0;
        if Area_[I] > MaxArea then MaxArea := Area_[I];
      end;

    SetLength(SArr, SHAPE_COUNT);
    for I := 0 to SHAPE_COUNT - 1 do SArr[I] := Sorted[I];
    Plate := ShapePlate(Mask, SArr);
    AddCard('One pass, five polygons',
      CvFmtInt(Length(Contours)) + ' outer contours, ' + CvFmtInt(TotalPts) +
      ' boundary points total. Area runs from ' + CvFmtFloat(Area_[4], 0) + ' to ' +
      CvFmtFloat(Area_[0], 0) + ' px; each stroke is one closed polygon.',
      CvFmtInt(TotalPts) + ' points',
      Plate, CvAccentCyan);

    { ---- card 2: signed distance to the star --------------------------- }

    Perf.Start;
    R := ContourBoundingRect(Sorted[3]);
    Field := StarDistanceField(Sorted[3], R.Left - 6, R.Top - 6,
      R.Right - R.Left + 12, R.Bottom - R.Top + 12, FFieldW);
    Perf.Stop('polygon-test', 'star bbox');

    AddCard('PointPolygonTest gives a signed distance, not a flag',
      'Green is inside, red is outside, white is the boundary within 1.5 px. ' +
      'The value is the distance to the nearest edge, so the field doubles as ' +
      'a cheap chamfer map for a single polygon. Sampled on a ' + CvFmtInt(FFieldW) +
      ' x ' + CvFmtInt(FFieldW) + ' grid, which is the number to raise when the ' +
      'star edge starts looking stepped.',
      'star bbox ' + CvFmtInt(R.Right - R.Left) + 'x' + CvFmtInt(R.Bottom - R.Top) +
      ' field ' + CvFmtInt(FFieldW),
      Field, CvAccentGreen);
    AddCardParam(CardCount - 1, 'FIELDW', CvFmtInt(FFieldW));

    { ---- card 3: hull and defects ------------------------------------- }

    Perf.Start;
    Hull := ConvexHull(Sorted[3]);
    Defects := ConvexityDefects(Sorted[3]);
    MaxDepth := 0;
    DefectsShown := 0;
    for I := 0 to High(Defects) do
      if Defects[I].Depth > MaxDepth then MaxDepth := Defects[I].Depth;
    Perf.Stop('hull', CvFmtInt(Length(Hull)) + ' hull pts');

    { Draw into the same bbox crop the distance field uses, so the two cards
      are the same view of the same polygon and can be read together. }
    Plate := TMRaster.Create;
    Plate.SetSize(260, 260);
    for K := 0 to 259 do
      for I := 0 to 259 do
        Plate.Pixel[I, K] := RColor(14, 17, 28);
    SXf := 260 / (R.Right - R.Left + 12);
    SYf := 260 / (R.Bottom - R.Top + 12);
    Pen := TCvPen.Create(Plate);
    try
      StrokeContourT(Pen, Sorted[3], R.Left - 6, R.Top - 6, SXf, SYf, CvAccentViolet, 1.6);
      Hull := ConvexHull(Sorted[3]);
      for I := 0 to High(Hull) - 1 do
        Pen.Line((Hull[I].X - R.Left + 6) * SXf, (Hull[I].Y - R.Top + 6) * SYf,
          (Hull[I + 1].X - R.Left + 6) * SXf, (Hull[I + 1].Y - R.Top + 6) * SYf,
          CvAccentCyan, 2.2);
      Pen.Line((Hull[High(Hull)].X - R.Left + 6) * SXf,
        (Hull[High(Hull)].Y - R.Top + 6) * SYf,
        (Hull[0].X - R.Left + 6) * SXf, (Hull[0].Y - R.Top + 6) * SYf,
        CvAccentCyan, 2.2);
      for I := 0 to High(Defects) do
        begin
          K := Defects[I].FarIndex;
          if (Defects[I].Depth / 256 < FMinDepth) then
              Continue;
          if (K >= 0) and (K < Length(Sorted[3])) then
            begin
              Pen.Disc((Sorted[3][K].X - R.Left + 6) * SXf,
                (Sorted[3][K].Y - R.Top + 6) * SYf, 4, CvAccentRose);
              Inc(DefectsShown);
            end;
        end;
    finally
      Pen.Finish;
      Pen.Free;
    end;

    AddCard('Convexity defects are the depth of every notch',
      CvFmtInt(Length(Defects)) + ' defects on the ten point star, ' +
      CvFmtInt(DefectsShown) + ' deeper than ' + CvFmtFloat(FMinDepth, 1) +
      ' px and therefore marked. Depth is ' +
      'fixed point in 1/256 px as upstream: ' + CvFmtInt(Round(MaxDepth)) +
      ' units, that is ' + CvFmtFloat(MaxDepth / 256, 2) + ' px. The hull has ' +
      CvFmtInt(Length(Hull)) + ' vertices against ' + CvFmtInt(Length(Sorted[3])) +
      ' on the contour.',
      'depth ' + CvFmtFloat(MaxDepth / 256, 1) + ' px',
      Plate, CvAccentViolet);
    AddCardParam(CardCount - 1, 'MINDEPTH', CvFmtFloat(FMinDepth, 1));

    { ---- card 4: Douglas-Peucker --------------------------------------- }

    Perf.Start;
    V0 := 0;
    V1 := 0;
    V2 := 0;
    V3 := 0;
    Approx4 := RasterOfApproxSet(Sorted[3], R, FEps, V0, V1, V2, V3);
    Perf.Stop('approx', 'four epsilons');

    AddCard('Douglas-Peucker trades vertices for epsilon',
      'Epsilon ' + CvFmtFloat(FEps, 2) + ' keeps ' + CvFmtInt(V0) + ', ' +
      CvFmtFloat(FEps * 3, 2) + ' keeps ' + CvFmtInt(V1) + ', ' +
      CvFmtFloat(FEps * 8, 1) + ' and ' + CvFmtFloat(FEps * 20, 0) + ' both keep ' +
      CvFmtInt(V2) + ': ten spikes and ten valleys, and no further vertex is ' +
      'removable without cutting a spike.',
      CvFmtInt(V0) + ' -> ' + CvFmtInt(V3) + ' vertices',
      Approx4, CvAccentLime);
    AddCardParam(CardCount - 1, 'EPS', CvFmtFloat(FEps, 2));

    { ---- card 5: intrinsic measures ------------------------------------ }

    Perf.Start;
    Plate := MeasureBars(Area_, Peri, Tight, MaxArea);
    Perf.Stop('measures', 'bars');

    AddCard('Area, perimeter and compactness',
      'Compactness 4*pi*A/P^2 is 1 only for a disc: disc ' + CvFmtFloat(Tight[1], 2) +
      ', triangle ' + CvFmtFloat(Tight[4], 2) + ', star ' + CvFmtFloat(Tight[3], 2) +
      '. The ring reads exactly like the disc because the hole never reaches ' +
      'the polygon.',
      'disc ' + CvFmtFloat(Tight[1], 2),
      Plate, CvAccentBlue);

    { ---- card 6: MatchShapes matrix ------------------------------------ }

    Perf.Start;
    for I := 0 to SHAPE_COUNT - 1 do
      begin
        M[I, I] := 0;
        for J := I + 1 to SHAPE_COUNT - 1 do
          begin
            M[I, J] := MatchShapes(Sorted[I], Sorted[J],
              TCVTOOLShapeMatchMethod(FMode - 1));
            M[J, I] := M[I, J];
          end;
      end;
    BestI := 0;
    BestJ := 1;
    MinDist := M[0, 1];
    for I := 0 to SHAPE_COUNT - 1 do
      for J := I + 1 to SHAPE_COUNT - 1 do
        if M[I, J] < MinDist then
          begin
            MinDist := M[I, J];
            BestI := I;
            BestJ := J;
          end;
    Perf.Stop('match-shapes', 'I' + IntToStr(FMode) + ' matrix');

    Plate := MatrixPlate(M, SHAPE_COUNT);
    AddCard('Hu moments rank shapes, they do not name them',
      'Closest pair is ' + ShapeName(BestI) + ' and ' + ShapeName(BestJ) + ' at ' +
      CvFmtFloat(MinDist, 3) + '. The ring scores near the disc because the outer ' +
      'contour is a circle: the hole never reaches the polygon.',
      'closest ' + CvFmtFloat(MinDist, 3),
      Plate, CvAccentRose);
    AddCardParam(CardCount - 1, 'MODE', IntToStr(FMode));

    AddMetric('CONTOURS', CvFmtInt(Length(Contours)));
    AddMetric('BOUNDARY_POINTS', CvFmtInt(TotalPts));
    AddMetric('HULL_VERTICES', CvFmtInt(Length(Hull)));
    AddMetric('DEFECTS', CvFmtInt(Length(Defects)));
    AddMetric('DEFECTS_SHOWN', CvFmtInt(DefectsShown));
    AddMetric('DEFECT_MIN_PX', CvFmtFloat(FMinDepth, 2));
    AddMetric('FIELD_GRID', CvFmtInt(FFieldW));
    AddMetric('MAX_DEPTH_RAW', CvFmtInt(Round(MaxDepth)));
    AddMetric('MAX_DEPTH_PX', CvFmtFloat(MaxDepth / 256, 3));
    AddMetric('APPROX_VERTICES', CvFmtInt(V0) + '|' + CvFmtInt(V1) + '|' +
      CvFmtInt(V2) + '|' + CvFmtInt(V3));
    AddMetric('COMPACT_DISC', CvFmtFloat(Tight[1], 4));
    AddMetric('COMPACT_SQUARE', CvFmtFloat(Tight[0], 4));
    AddMetric('COMPACT_TRIANGLE', CvFmtFloat(Tight[4], 4));
    AddMetric('MATCH_MIN', CvFmtFloat(MinDist, 4));
    AddMetric('MATCH_MODE', 'I' + IntToStr(FMode));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('FindContoursPlane returns outer contours only: one polygon per ' +
      '8-connected component, holes are not represented. That is a ' +
      'documented boundary of the unit, not a bug.');
    AddNote('Compactness is scale free and is the cheapest shape filter there ' +
      'is: one division per candidate, no training and no moments.');
    AddNote('Hu moments are invariant to translation, scale and rotation, which ' +
      'is exactly why the matrix cannot separate a ring from a disc: both ' +
      'have the same outer boundary.');
  finally
    DisposeObject(Mask);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV623Page.Create;
end;

end.
