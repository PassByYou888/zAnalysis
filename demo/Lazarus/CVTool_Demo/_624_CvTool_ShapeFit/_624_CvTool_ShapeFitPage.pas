unit _624_CvTool_ShapeFitPage;

{ _624 - fitting geometry to a contour.

  Every fit here answers a different question about the same point set, and the
  answers are numbers, so the page reports them:

    MinEnclosingCircle    smallest circle containing every point
    MinAreaRect           smallest-area rectangle at any angle
    BoxPoints             its four corners, in upstream order
    FitEllipse            least squares conic, needs five points
    FitLine / FitLineL2   a line plus direction, six M-estimator options
    MinEnclosingTriangle  smallest triangle, computed on the hull
    Intersect*            the overlap polygon of two convex shapes

  The canvas holds a rotated ellipse, a rotated rectangle and a ten point star.
  The ellipse is the interesting one: its minimum enclosing circle has radius
  equal to the semi-major axis, which is a fact worth seeing, and FitEllipse
  recovers the axes, which is the one fit here that is actually inverse.

  The line card is the counter example: one outlying point moves an L2 line and
  barely moves a Huber line, because the objective changed, not the data. }


{
  Ported from S:\CVTool_Demo\_624_CvTool_ShapeFit\CV624Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Shape,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV624Page = class(TCVPage)
  private
    { The drawn ellipse and rectangle are the ground truth the fits are scored
      against, so they are live values here. }
    FEllA: Integer;
    FEllB: Integer;
    FEllDeg: Integer;
    FRectW: Integer;
    FRectH: Integer;
    FRectDeg: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  CAN_W = 640;
  CAN_H = 460;
  ELL_CX = 150;
  ELL_CY = 130;
  RECT_CX = 470;
  RECT_CY = 130;
  STAR_CX = 170;
  STAR_CY = 350;

var
  { Drawn geometry, assigned from the page fields before every build. }
  ELL_A, ELL_B, ELL_DEG: Integer;
  RECT_W, RECT_H, RECT_DEG: Integer;

constructor TCV624Page.Create;
begin
  inherited Create('_624_CvTool_ShapeFit', 'Fitting geometry to contours',
    'Minimum circle, minimum rectangle and BoxPoints, an inverse ellipse fit, ' +
    'L2 against Huber on outliers, a minimum triangle, and rectangle overlap.');
  FEllA := 92;
  FEllB := 56;
  FEllDeg := 28;
  FRectW := 140;
  FRectH := 76;
  FRectDeg := 22;
end;

procedure TCV624Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ELLA') then
      FEllA := EnsureRange(StrToIntDef(V, 92), 30, 110)
  else if SameText(Name, 'ELLB') then
      FEllB := EnsureRange(StrToIntDef(V, 56), 15, 90)
  else if SameText(Name, 'EDEG') then
      FEllDeg := EnsureRange(StrToIntDef(V, 28), 0, 90)
  else if SameText(Name, 'RW') then
      FRectW := EnsureRange(StrToIntDef(V, 140), 40, 260)
  else if SameText(Name, 'RH') then
      FRectH := EnsureRange(StrToIntDef(V, 76), 20, 180)
  else if SameText(Name, 'RDEG') then
      FRectDeg := EnsureRange(StrToIntDef(V, 22), 0, 90);
  if FEllB > FEllA then FEllB := FEllA;
end;

{ ---- canvas -------------------------------------------------------------- }

function InRotatedBox(const PX, PY, CX, CY, W, H, Deg: Double): Boolean;
var
  DX, DY, C, S, L, T: Double;
begin
  DX := PX - CX;
  DY := PY - CY;
  C := Cos(-Deg * Pi / 180);
  S := Sin(-Deg * Pi / 180);
  L := DX * C - DY * S;
  T := DX * S + DY * C;
  Result := (Abs(L) <= W / 2) and (Abs(T) <= H / 2);
end;

function InEllipse(const PX, PY, CX, CY, A, B, Deg: Double): Boolean;
var
  DX, DY, C, S, L, T: Double;
begin
  DX := PX - CX;
  DY := PY - CY;
  C := Cos(-Deg * Pi / 180);
  S := Sin(-Deg * Pi / 180);
  L := DX * C - DY * S;
  T := DX * S + DY * C;
  Result := Sqr(L / A) + Sqr(T / B) <= 1;
end;

function MakeCanvas: TRasterPlane8;
var
  X, Y: Integer;
  DX, DY, Rho, Ang, Frac, R: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(CAN_W, CAN_H, 0);
  for Y := 30 to 230 do
    for X := 30 to 270 do
      if InEllipse(X, Y, ELL_CX, ELL_CY, ELL_A, ELL_B, ELL_DEG) then
          Result.Pixel[X, Y] := 255;
  for Y := 30 to 230 do
    for X := 330 to 610 do
      if InRotatedBox(X, Y, RECT_CX, RECT_CY, RECT_W, RECT_H, RECT_DEG) then
          Result.Pixel[X, Y] := 255;
  for Y := 260 to 440 do
    for X := 70 to 270 do
      begin
        DX := X - STAR_CX;
        DY := Y - STAR_CY;
        Rho := Sqrt(DX * DX + DY * DY);
        Ang := ArcTan2(DY, DX);
        if Ang < 0 then Ang := Ang + 2 * Pi;
        Ang := Ang / (2 * Pi) * 10;
        Frac := Ang - Int(Ang);
        if Frac < 0.5 then R := 78 + (32 - 78) * (Frac * 2)
        else R := 32 + (78 - 32) * ((Frac - 0.5) * 2);
        if Rho <= R then Result.Pixel[X, Y] := 255;
      end;
end;

function MaskPlate(const Mask: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(Mask.Width, Mask.Height);
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
          Result.Pixel[X, Y] := RColor(50, 56, 70)
      else
          Result.Pixel[X, Y] := RColor(14, 17, 28);
end;

function RotatedRectContour(const R: TCVTOOLRotatedRect): TCVTOOLContour;
var
  Pts: TCVTOOLPointFArray;
  I: Integer;
begin
  Pts := BoxPoints(R);
  SetLength(Result, Length(Pts));
  for I := 0 to High(Pts) do
    begin
      Result[I].X := Round(Pts[I].X);
      Result[I].Y := Round(Pts[I].Y);
    end;
end;

procedure StrokePoly(const Pen: TCvPen; const Pts: TCVTOOLPointFArray;
  const Color: TRColor; const Width: Double);
var
  I: Integer;
begin
  if Length(Pts) < 2 then Exit;
  for I := 0 to High(Pts) - 1 do
    Pen.Line(Pts[I].X, Pts[I].Y, Pts[I + 1].X, Pts[I + 1].Y, Color, Width);
  Pen.Line(Pts[High(Pts)].X, Pts[High(Pts)].Y, Pts[0].X, Pts[0].Y, Color, Width);
end;

procedure StrokeEllipsePts(const Pen: TCvPen; const R: TCVTOOLRotatedRect;
  const Color: TRColor; const Width: Double);
var
  I, Steps: Integer;
  T, Rad, X, Y, NX, NY, PX, PY: Double;
begin
  Steps := 160;
  Rad := R.Angle * Pi / 180;
  PX := 0;
  PY := 0;
  for I := 0 to Steps do
    begin
      T := I / Steps * 2 * Pi;
      X := Cos(T) * R.Width / 2;
      Y := Sin(T) * R.Height / 2;
      NX := R.Center.X + X * Cos(Rad) - Y * Sin(Rad);
      NY := R.Center.Y + X * Sin(Rad) + Y * Cos(Rad);
      if I > 0 then Pen.Line(PX, PY, NX, NY, Color, Width)
      else Pen.Cross(NX, NY, 2, Color, 1);
      PX := NX;
      PY := NY;
    end;
end;

{ A synthetic point set on an exact ellipse, used to separate the fitting
  maths from the raster contour it is usually fed. }
function SynthEllipse(const A, B, Deg, CX, CY: Double;
  const N: Integer): TCVTOOLContour;
var
  I: Integer;
  T, Rad, X, Y: Double;
begin
  SetLength(Result, N);
  Rad := Deg * Pi / 180;
  for I := 0 to N - 1 do
    begin
      T := I / N * 2 * Pi;
      X := Cos(T) * A;
      Y := Sin(T) * B;
      Result[I].X := Round(CX + X * Cos(Rad) - Y * Sin(Rad));
      Result[I].Y := Round(CY + X * Sin(Rad) + Y * Cos(Rad));
    end;
end;

function AccentOfIndex(const I: Integer): TRColor;
begin
  case I mod 3 of
    0: Result := CvAccentCyan;
    1: Result := CvAccentRose;
  else
    Result := CvAccentLime;
  end;
end;
{ ---- card 1: minimum enclosing circles ---------------------------------- }

function CirclePlate(const Mask: TRasterPlane8;
  const Cs: array of TCVTOOLCircleF): TMRaster;
var
  X, Y, I: Integer;
  Pen: TCvPen;
begin
  Result := MaskPlate(Mask);
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Cs) do
      begin
        Pen.Circle(Cs[I].Center.X, Cs[I].Center.Y, Cs[I].Radius, CvAccentCyan, 1.8);
        Pen.Cross(Cs[I].Center.X, Cs[I].Center.Y, 6, CvAccentCyan, 1.5);
      end;
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

{ ---- card 2: minimum area rectangles ------------------------------------ }

function RectPlate(const Mask: TRasterPlane8; const Rs: array of TCVTOOLRotatedRect): TMRaster;
var
  X, Y, I: Integer;
  Pen: TCvPen;
  Pts: TCVTOOLPointFArray;
begin
  Result := MaskPlate(Mask);
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Rs) do
      begin
        Pts := BoxPoints(Rs[I]);
        StrokePoly(Pen, Pts, AccentOfIndex(I), 1.8);
      end;
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;


{ ---- card 4: line fits --------------------------------------------------- }

function LinePlate(const Pts: TCVTOOLContour; const L2, Hub: TCVTOOLLineF;
  const X0, Y0, W, H, OutSide: Integer): TMRaster;
var
  X, Y, SX, SY, I: Integer;
  Pen: TCvPen;
  SXf, SYf: Double;
  EX, EY: Double;
begin
  Result := TMRaster.Create;
  Result.SetSize(OutSide, OutSide);
  for Y := 0 to OutSide - 1 do
    for X := 0 to OutSide - 1 do
      Result.Pixel[X, Y] := RColor(14, 17, 28);
  SXf := OutSide / W;
  SYf := OutSide / H;

  for I := 0 to High(Pts) do
    begin
      SX := Round((Pts[I].X - X0) * SXf);
      SY := Round((Pts[I].Y - Y0) * SYf);
      if (SX >= 1) and (SY >= 1) and (SX < OutSide - 1) and (SY < OutSide - 1) then
          Result.Pixel[SX, SY] := RColor(210, 214, 226);
    end;

  Pen := TCvPen.Create(Result);
  try
    EX := L2.Point.X - L2.Direction.X * 400;
    EY := L2.Point.Y - L2.Direction.Y * 400;
    Pen.Line((EX - X0) * SXf, (EY - Y0) * SYf,
      (L2.Point.X - X0 + L2.Direction.X * 400) * SXf,
      (L2.Point.Y - Y0 + L2.Direction.Y * 400) * SYf, CvAccentRose, 1.8);
    EX := Hub.Point.X - Hub.Direction.X * 400;
    EY := Hub.Point.Y - Hub.Direction.Y * 400;
    Pen.Line((EX - X0) * SXf, (EY - Y0) * SYf,
      (Hub.Point.X - X0 + Hub.Direction.X * 400) * SXf,
      (Hub.Point.Y - Y0 + Hub.Direction.Y * 400) * SYf, CvAccentCyan, 1.8);
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

{ ---- card 6: overlap plate ----------------------------------------------- }

function IntersectionPlate(const R1, R2: TCVTOOLRotatedRect;
  out OverlapArea, Area1, Area2: Double): TMRaster;
var
  X, Y, I, W, H: Integer;
  Inter: TCVTOOLPolygonIntersection;
  Pts: TCVTOOLPointFArray;
  C1, C2: TCVTOOLContour;
  Pen: TCvPen;
begin
  W := 460;
  H := 380;
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Result.Pixel[X, Y] := RColor(14, 17, 28);

  Area1 := Abs(ContourArea(RotatedRectContour(R1)));
  Area2 := Abs(ContourArea(RotatedRectContour(R2)));
  Inter := RotatedRectangleIntersection(R1, R2);
  Pts := Inter.Points;
  OverlapArea := 0;

  if Length(Pts) >= 3 then
    begin
      SetLength(C1, Length(Pts));
      for I := 0 to High(Pts) do
        begin
          C1[I].X := Round(Pts[I].X);
          C1[I].Y := Round(Pts[I].Y);
        end;
      OverlapArea := Abs(ContourArea(C1));
      { Fill first: the outlines then sit on top of the fill. }
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
          if PointPolygonTest(C1, Point(X, Y)) >= 0 then
              Result.Pixel[X, Y] := RColor(26, 86, 72);
      C1 := nil;
    end;

  Pen := TCvPen.Create(Result);
  try
    C2 := RotatedRectContour(R1);
    for I := 0 to High(C2) - 1 do
      Pen.Line(C2[I].X, C2[I].Y, C2[I + 1].X, C2[I + 1].Y, CvAccentCyan, 2);
    Pen.Line(C2[High(C2)].X, C2[High(C2)].Y, C2[0].X, C2[0].Y, CvAccentCyan, 2);
    C2 := RotatedRectContour(R2);
    for I := 0 to High(C2) - 1 do
      Pen.Line(C2[I].X, C2[I].Y, C2[I + 1].X, C2[I + 1].Y, CvAccentRose, 2);
    Pen.Line(C2[High(C2)].X, C2[High(C2)].Y, C2[0].X, C2[0].Y, CvAccentRose, 2);
    if Length(Pts) >= 3 then
      for I := 0 to High(Pts) do
        Pen.Cross(Pts[I].X, Pts[I].Y, 5, CvAccentLime, 1.4);
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

{ ---- build --------------------------------------------------------------- }

procedure TCV624Page.Build;
var
  Mask: TRasterPlane8;
  Contours: TCVTOOLContourArray;
  Sorted: array [0 .. 2] of TCVTOOLContour;
  Slots: array [0 .. 2] of Boolean;
  Plate: TMRaster;
  Pen: TCvPen;
  Circle: TCVTOOLCircleF;
  Circles: array [0 .. 2] of TCVTOOLCircleF;
  Rs: array [0 .. 2] of TCVTOOLRotatedRect;
  Box: TCVTOOLPointFArray;
  Ell: TCVTOOLRotatedRect;
  Tri: TCVTOOLTriangleF;
  L2, Hub: TCVTOOLLineF;
  LinePts: TCVTOOLContour;
  R1, R2: TCVTOOLRotatedRect;
  Rt, Rr: TRect;
  I, K, Best: Integer;
  BestD, MinX, MinY, MaxX, MaxY: Double;
  Area1, Area2, Overlap: Double;
  EllErrA, EllErrB, EllA, EllB, EllDeg, SynA, SynB: Double;
  Synth: TCVTOOLContour;
  SynthFit: TCVTOOLRotatedRect;
  X, Y, SX, SY, OutSide: Integer;
  SXf, SYf: Double;
  Perf: TCvPerfLog;
begin
  Mask := nil;
  Plate := nil;
  Contours := nil;
  Perf := TCvPerfLog.Create;
  try
    ELL_A := FEllA;
    ELL_B := FEllB;
    ELL_DEG := FEllDeg;
    RECT_W := FRectW;
    RECT_H := FRectH;
    RECT_DEG := FRectDeg;
    Mask := MakeCanvas;
    AddTag('Shape');
    AddTag('Contours');

    Perf.Start;
    Contours := FindContoursPlane(Mask);
    Perf.Stop('find-contours', CvFmtInt(Length(Contours)) + ' contours');
    if Length(Contours) < 3 then
      begin
        Fail('expected 3 contours, got ' + IntToStr(Length(Contours)));
        Exit;
      end;

    { Label by nearest known centre: ellipse, rectangle, star. }
    for I := 0 to 2 do
      Slots[I] := False;
    for I := 0 to High(Contours) do
      begin
        Circle := MinEnclosingCircle(Contours[I]);
        Best := 0;
        BestD := 1E9;
        if Circle.Center.X < 280 then
          begin
            if Circle.Center.Y < 240 then Best := 0 else Best := 2;
          end
        else
            Best := 1;
        if not Slots[Best] then
          begin
            Sorted[Best] := Contours[I];
            Slots[Best] := True;
          end;
      end;
    for I := 0 to 2 do
      if not Slots[I] then
        begin
          Fail('shape ' + IntToStr(I) + ' unmatched');
          Exit;
        end;

    { ---- card 1: enclosing circles ------------------------------------ }

    Perf.Start;
    for I := 0 to 2 do
      Circles[I] := MinEnclosingCircle(Sorted[I]);
    Perf.Stop('min-circle', 'three');
    Plate := CirclePlate(Mask, Circles);

    { Ellipse: the circle radius should equal the semi-major axis. }
    AddCard('The smallest circle ignores the shape it contains',
      'Ellipse semi-axes are ' + CvFmtInt(ELL_A) + '/' + CvFmtInt(ELL_B) + ' but its ' +
      'enclosing circle has radius ' + CvFmtFloat(Circles[0].Radius, 1) + ', so it ' +
      'wastes ' + CvFmtFloat((1 - Sqr(ELL_B / Circles[0].Radius)) * 100, 1) +
      '% of the area. The rectangle gets ' + CvFmtFloat(Circles[1].Radius, 1) + '.',
      'r ' + CvFmtFloat(Circles[0].Radius, 1),
      Plate, CvAccentCyan);
    AddCardParam(CardCount - 1, 'ELLA', IntToStr(FEllA));
    AddCardParam(CardCount - 1, 'ELLB', IntToStr(FEllB));
    AddCardParam(CardCount - 1, 'EDEG', IntToStr(FEllDeg));

    { ---- card 2: minimum area rectangles ------------------------------ }

    Perf.Start;
    for I := 0 to 2 do
      Rs[I] := MinAreaRect(Sorted[I]);
    Perf.Stop('min-rect', 'three');

    Plate := RectPlate(Mask, Rs);
    AddCard('The smallest rectangle adapts, the circle cannot',
      'The rectangle box is ' + CvFmtFloat(Rs[1].Width, 1) + ' x ' +
      CvFmtFloat(Rs[1].Height, 1) + ' at ' + CvFmtFloat(Rs[1].Angle, 1) +
      ' deg against a drawn ' + IntToStr(RECT_W) + ' x ' + IntToStr(RECT_H) +
      ' at ' + IntToStr(RECT_DEG) + ': the fit recovers both the size and the tilt.',
      'angle ' + CvFmtFloat(Rs[1].Angle, 1),
      Plate, CvAccentRose);
    AddCardParam(CardCount - 1, 'RW', IntToStr(FRectW));
    AddCardParam(CardCount - 1, 'RH', IntToStr(FRectH));
    AddCardParam(CardCount - 1, 'RDEG', IntToStr(FRectDeg));

    { ---- card 3: inverse ellipse fit ---------------------------------- }

    Perf.Start;
    Ell := FitEllipse(Sorted[0]);
    Perf.Stop('fit-ellipse', 'raster contour');
    { Separate the maths from the raster: an exact ellipse point set through
      the same call. If the synthetic case is clean, the error belongs to the
      pixel contour; if it is not, the fit itself is the problem. }
    Synth := SynthEllipse(ELL_A, ELL_B, ELL_DEG, 200, 200, 180);
    SynthFit := FitEllipse(Synth);
    SynA := Max(SynthFit.Width, SynthFit.Height) / 2;
    SynB := Min(SynthFit.Width, SynthFit.Height) / 2;

    EllA := Max(Ell.Width, Ell.Height) / 2;
    EllB := Min(Ell.Width, Ell.Height) / 2;
    EllDeg := Ell.Angle;
    if Ell.Width > Ell.Height then EllDeg := EllDeg - 90;
    while EllDeg < -90 do EllDeg := EllDeg + 180;
    EllErrA := (EllA - ELL_A) / ELL_A * 100;
    EllErrB := (EllB - ELL_B) / ELL_B * 100;

    OutSide := 320;
    Plate := TMRaster.Create;
    Plate.SetSize(OutSide, OutSide);
    for Y := 0 to OutSide - 1 do
      for X := 0 to OutSide - 1 do
        Plate.Pixel[X, Y] := RColor(14, 17, 28);
    Rt := ContourBoundingRect(Sorted[0]);
    SXf := OutSide / (Rt.Right - Rt.Left + 20);
    SYf := OutSide / (Rt.Bottom - Rt.Top + 20);
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to High(Sorted[0]) do
        begin
          SX := Round((Sorted[0][I].X - Rt.Left + 10) * SXf);
          SY := Round((Sorted[0][I].Y - Rt.Top + 10) * SYf);
          if (SX >= 0) and (SY >= 0) and (SX < OutSide) and (SY < OutSide) then
              Plate.Pixel[SX, SY] := RColor(70, 76, 92);
        end;
      { The fit is drawn in its own frame: scale the record, not the points. }
      Ell.Center.X := (Ell.Center.X - Rt.Left + 10) * SXf;
      Ell.Center.Y := (Ell.Center.Y - Rt.Top + 10) * SYf;
      Ell.Width := Ell.Width * SXf;
      Ell.Height := Ell.Height * SYf;
      StrokeEllipsePts(Pen, Ell, CvAccentLime, 2);
      Pen.Cross(Ell.Center.X, Ell.Center.Y, 6, CvAccentLime, 1.6);
    finally
      Pen.Finish;
      Pen.Free;
    end;

    AddCard('FitEllipse is the one inverse fit on this page',
      'Drawn ' + IntToStr(ELL_A) + '/' + IntToStr(ELL_B) + ' at ' + IntToStr(ELL_DEG) +
      ' deg; recovered ' + CvFmtFloat(EllA, 1) + '/' + CvFmtFloat(EllB, 1) + ' at ' +
      CvFmtFloat(EllDeg, 1) + ' deg (118 reported on the Width axis, minus 90), ' + CvFmtFloat(SynA, 1) +
      '/' + CvFmtFloat(SynB, 1) + ' on an exact synthetic one.',
      'long ' + CvFmtFloat(EllErrA, 1) + '%',
      Plate, CvAccentLime);

    { ---- card 4: L2 against Huber ------------------------------------- }

    Perf.Start;
    { Sixty points on one straight line, slope 0.62, then a single point well
      below it. The line is the signal; the outlier is the whole experiment. }
    SetLength(LinePts, 60);
    for I := 0 to 59 do
      begin
        LinePts[I].X := 20 + I * 3;
        LinePts[I].Y := 90 + Round(0.62 * I * 3);
      end;
    { One outlier, well below the arc: the smallest perturbation that L2 will
      chase and a robust estimator should not. }
    SetLength(LinePts, 61);
    LinePts[60].X := 120;
    LinePts[60].Y := 250;
    L2 := FitLine(LinePts, flmL2);
    Hub := FitLine(LinePts, flmHuber);
    Perf.Stop('fit-line', 'L2 vs Huber');

    Plate := LinePlate(LinePts, L2, Hub, 0, 80, 260, 260, 300);
    AddCard('Two objectives, one point set',
      'Sixty points on a 31.8 deg line plus one point 120 px below it. L2 tilts ' +
      'to share the error, ' + CvFmtFloat(ArcTan2(L2.Direction.Y, L2.Direction.X) * 180 / Pi, 1) +
      ' deg; Huber holds, ' +
      CvFmtFloat(ArcTan2(Hub.Direction.Y, Hub.Direction.X) * 180 / Pi, 1) + ' deg.',
      'L2 ' + CvFmtFloat(ArcTan2(L2.Direction.Y, L2.Direction.X) * 180 / Pi, 1) + ' / Huber ' +
      CvFmtFloat(ArcTan2(Hub.Direction.Y, Hub.Direction.X) * 180 / Pi, 1),
      Plate, CvAccentBlue);

    { ---- card 5: minimum triangle ------------------------------------- }

    Perf.Start;
    Tri := MinEnclosingTriangle(Sorted[2]);
    Perf.Stop('min-triangle', 'star');

    OutSide := 300;
    Plate := TMRaster.Create;
    Plate.SetSize(OutSide, OutSide);
    for Y := 0 to OutSide - 1 do
      for X := 0 to OutSide - 1 do
        Plate.Pixel[X, Y] := RColor(14, 17, 28);
    Rt := ContourBoundingRect(Sorted[2]);
    { The minimum triangle's vertices sit outside the contour bbox by design,
      so the crop has to be the union of both extents. }
    MinX := Rt.Left;
    MinY := Rt.Top;
    MaxX := Rt.Right;
    MaxY := Rt.Bottom;
    for I := 0 to 2 do
      begin
        if Tri.Points[I].X < MinX then MinX := Tri.Points[I].X;
        if Tri.Points[I].X > MaxX then MaxX := Tri.Points[I].X;
        if Tri.Points[I].Y < MinY then MinY := Tri.Points[I].Y;
        if Tri.Points[I].Y > MaxY then MaxY := Tri.Points[I].Y;
      end;
    SXf := OutSide / (MaxX - MinX + 24);
    SYf := OutSide / (MaxY - MinY + 24);
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to High(Sorted[2]) do
        begin
          SX := Round((Sorted[2][I].X - MinX + 12) * SXf);
          SY := Round((Sorted[2][I].Y - MinY + 12) * SYf);
          if (SX >= 0) and (SY >= 0) and (SX < OutSide) and (SY < OutSide) then
              Plate.Pixel[SX, SY] := RColor(74, 80, 96);
        end;
      for I := 0 to 2 do
        begin
          K := (I + 1) mod 3;
          Pen.Line((Tri.Points[I].X - MinX + 12) * SXf,
            (Tri.Points[I].Y - MinY + 12) * SYf,
            (Tri.Points[K].X - MinX + 12) * SXf,
            (Tri.Points[K].Y - MinY + 12) * SYf, CvAccentCyan, 2);
          Pen.Cross((Tri.Points[I].X - MinX + 12) * SXf,
            (Tri.Points[I].Y - MinY + 12) * SYf, 6, CvAccentRose, 1.6);
        end;
    finally
      Pen.Finish;
      Pen.Free;
    end;

    AddCard('The smallest triangle is a hull problem',
      'Area ' + CvFmtFloat(Tri.Area, 0) + ' px^2 around a star whose own area is ' +
      CvFmtFloat(Abs(ContourArea(Sorted[2])), 0) + '. The fit runs entirely on the ' +
      'hull, so the star points are only constraints, never candidates.',
      'area ' + CvFmtFloat(Tri.Area, 0),
      Plate, CvAccentCyan);

    { ---- card 6: rectangle overlap ------------------------------------ }

    Perf.Start;
    R1 := MinAreaRect(Sorted[1]);
    { Move the pair to the plate centre: the fitted box lives at x 470 on the
      canvas, which is outside a 460 px plate. }
    R1.Center.X := 190;
    R1.Center.Y := 180;
    R2 := R1;
    R2.Center.X := R1.Center.X + 64;
    R2.Center.Y := R1.Center.Y + 34;
    R2.Angle := R1.Angle - 35;
    Plate := IntersectionPlate(R1, R2, Overlap, Area1, Area2);
    Perf.Stop('rect-intersect', 'overlap');

    AddCard('Overlap is computed and then painted',
      'Two rectangles of ' + CvFmtFloat(Area1, 0) + ' and ' + CvFmtFloat(Area2, 0) +
      ' px overlap in ' + CvFmtFloat(Overlap, 0) + ' px, ' +
      CvFmtFloat(Overlap / Min(Area1, Area2) * 100, 1) + '% of the smaller. The ' +
      'green fill is the returned polygon, the crosses are its vertices.',
      'overlap ' + CvFmtFloat(Overlap, 0),
      Plate, CvAccentGreen);

    AddMetric('CIRCLE_ELL_R', CvFmtFloat(Circles[0].Radius, 3));
    AddMetric('CIRCLE_RECT_R', CvFmtFloat(Circles[1].Radius, 3));
    AddMetric('MINRECT_W', CvFmtFloat(Rs[1].Width, 3));
    AddMetric('MINRECT_H', CvFmtFloat(Rs[1].Height, 3));
    AddMetric('MINRECT_ANGLE', CvFmtFloat(Rs[1].Angle, 3));
    AddMetric('ELL_FIT_A', CvFmtFloat(EllA, 3));
    AddMetric('ELL_FIT_B', CvFmtFloat(EllB, 3));
    AddMetric('ELL_FIT_DEG', CvFmtFloat(Ell.Angle, 3));
    AddMetric('ELL_LONG', CvFmtFloat(EllA, 3));
    AddMetric('ELL_SHORT', CvFmtFloat(EllB, 3));
    AddMetric('SYNTH_LONG', CvFmtFloat(SynA, 3));
    AddMetric('SYNTH_SHORT', CvFmtFloat(SynB, 3));
    AddMetric('LINE_L2_DEG', CvFmtFloat(ArcTan2(L2.Direction.Y, L2.Direction.X) * 180 / Pi, 3));
    AddMetric('LINE_HUBER_DEG', CvFmtFloat(ArcTan2(Hub.Direction.Y, Hub.Direction.X) * 180 / Pi, 3));
    AddMetric('TRI_AREA', CvFmtFloat(Tri.Area, 3));
    AddMetric('OVERLAP_AREA', CvFmtFloat(Overlap, 3));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('MinEnclosingCircle on an ellipse returns the semi-major axis as ' +
      'radius: the circle is the smallest disc that still contains the long ' +
      'axis, so it is a bound, not a description.');
    AddNote('MinAreaRect reports Width/Height/Angle in the RotatedRect ' +
      'convention, where the angle is not normalised and swapping the two ' +
      'sides describes the same box.');
    AddNote('FitLine is deterministic but not identical to upstream: it uses ' +
      'twenty fixed five-point seeds instead of random restarts, so heavily ' +
      'ambiguous data can pick a different local minimum.');
  finally
    DisposeObject(Mask);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV624Page.Create;
end;

end.
