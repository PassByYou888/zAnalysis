unit _675_CvTool_CameraModelPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  A camera model is three steps in a row: rotate the point, divide by depth,
  bend it with the distortion polynomial, then scale into pixels. This page
  walks the chain forwards and backwards and measures what each step costs
  in pixels. }


{
  Ported from S:\CVTool_Demo\_675_CvTool_CameraModel\CV675Page.pas.  What changed:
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
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Homography,
  Z.MemoryRaster.CVTOOL.Calib3D;

type
  TCV675Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

uses
  Windows;

function Qpc: Int64;
begin
  QueryPerformanceCounter(Result);
end;

var
  { Live values: the two radial coefficients card 3 plants in the camera. }
  G675K1: Double;
  G675K2: Double;

procedure TCV675Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'K1') then
    G675K1 := EnsureRange(StrToFloatDef(V, -0.30), -1.00, 0.60)
  else if SameText(Name, 'K2') then
    G675K2 := EnsureRange(StrToFloatDef(V, 0.08), -0.40, 0.40);
end;

const
  FocalX = 500.0;
  FocalY = 500.0;
  CentreX = 160.0;
  CentreY = 120.0;

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      if (X >= 0) and (X < Dst.Width) then
          Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      for Y := Base - HH to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;
function P3(const X, Y, Z: Double): TCVTOOLPoint3D;
begin
  Result.X := X;
  Result.Y := Y;
  Result.Z := Z;
end;

function P2(const X, Y: Double): TCVTOOLPoint2F;
begin
  Result.X := X;
  Result.Y := Y;
end;

function Camera: TCVTOOLPerspectiveMatrix;
begin
  Result.M11 := FocalX; Result.M12 := 0; Result.M13 := CentreX;
  Result.M21 := 0; Result.M22 := FocalY; Result.M23 := CentreY;
  Result.M31 := 0; Result.M32 := 0; Result.M33 := 1;
end;

function Dist(const K1, K2, P1, P2v: Double): TCVTOOLDistortion;
begin
  Result := CVTOOLZeroDistortion;
  Result.K1 := K1;
  Result.K2 := K2;
  Result.P1 := P1;
  Result.P2 := P2v;
end;

{ ---- card 1: rotation vector round trip --------------------------------- }

function MatrixDiff(const A, B: TCVTOOLPerspectiveMatrix): Double;
begin
  Result := Math.Max(Abs(A.M11 - B.M11), Abs(A.M12 - B.M12));
  Result := Math.Max(Result, Abs(A.M13 - B.M13));
  Result := Math.Max(Result, Abs(A.M21 - B.M21));
  Result := Math.Max(Result, Abs(A.M22 - B.M22));
  Result := Math.Max(Result, Abs(A.M23 - B.M23));
  Result := Math.Max(Result, Abs(A.M31 - B.M31));
  Result := Math.Max(Result, Abs(A.M32 - B.M32));
  Result := Math.Max(Result, Abs(A.M33 - B.M33));
end;

procedure BuildRodriguesCard(const Page: TCVPage; const Patch: TMRaster);
var
  Rvec, Back: TCVTOOLPoint3D;
  M, M2: TCVTOOLPerspectiveMatrix;
  I, J, K: Integer;
  Axis: TCVTOOLPoint3D;
  Angles: array[0..3] of Double;
  VectorErr, Ortho, Wrap, Sum: Double;
begin
  { A unit axis, so the magnitude of the vector is the angle. }
  Axis := P3(0.0, 0.0, 0.0);
  Axis.X := 0.577; Axis.Y := 0.519; Axis.Z := 0.630;
  Angles[0] := 0.30; Angles[1] := 1.00; Angles[2] := 2.50; Angles[3] := Pi;
  VectorErr := 0; Ortho := 0;
  for I := 0 to 3 do
    begin
      Rvec := P3(Axis.X * Angles[I], Axis.Y * Angles[I], Axis.Z * Angles[I]);
      M := RodriguesToMatrix(Rvec);
      Back := RodriguesFromMatrix(M);
      VectorErr := Math.Max(VectorErr, Abs(Back.X - Rvec.X));
      VectorErr := Math.Max(VectorErr, Abs(Back.Y - Rvec.Y));
      VectorErr := Math.Max(VectorErr, Abs(Back.Z - Rvec.Z));
      for K := 0 to 2 do
        for J := 0 to 2 do
          begin
            case K of
              0: case J of
                   0: Sum := M.M11 * M.M11 + M.M12 * M.M12 + M.M13 * M.M13;
                   1: Sum := M.M11 * M.M21 + M.M12 * M.M22 + M.M13 * M.M23;
                 else Sum := M.M11 * M.M31 + M.M12 * M.M32 + M.M13 * M.M33;
                 end;
              1: case J of
                   0: Sum := M.M21 * M.M11 + M.M22 * M.M12 + M.M23 * M.M13;
                   1: Sum := M.M21 * M.M21 + M.M22 * M.M22 + M.M23 * M.M23;
                 else Sum := M.M21 * M.M31 + M.M22 * M.M32 + M.M23 * M.M33;
                 end;
              else case J of
                   0: Sum := M.M31 * M.M11 + M.M32 * M.M12 + M.M33 * M.M13;
                   1: Sum := M.M31 * M.M21 + M.M32 * M.M22 + M.M33 * M.M23;
                 else Sum := M.M31 * M.M31 + M.M32 * M.M32 + M.M33 * M.M33;
                 end;
            end;
            if K = J then
                Sum := Sum - 1;
            if Abs(Sum) > Ortho then
                Ortho := Abs(Sum);
          end;
    end;

  { The inverse always reports the shortest rotation, so a vector longer than
    half a turn comes back as its equivalent on the other side. }
  Rvec := P3(Axis.X * 4.0, Axis.Y * 4.0, Axis.Z * 4.0);
  M := RodriguesToMatrix(Rvec);
  Back := RodriguesFromMatrix(M);
  M2 := RodriguesToMatrix(Back);
  Wrap := MatrixDiff(M, M2);
  Rvec.X := Sqrt(Sqr(Back.X) + Sqr(Back.Y) + Sqr(Back.Z));

  Page.AddMetric('ROD_ROUND_MAX', CvFmtFloat(VectorErr, 9));
  Page.AddMetric('ROD_ORTHO_MAX', CvFmtFloat(Ortho, 9));
  Page.AddMetric('ROD_WRAP_MATRIX', CvFmtFloat(Wrap, 9));
  Page.AddMetric('ROD_WRAP_LEN', CvFmtFloat(Rvec.X, 4) + ' rad for 4.0');

  ClearPatch(Patch);
  Patch.DrawText('angles 0.30, 1.00, 2.50, pi', 6, 10, 9, CvMuted);
  Patch.DrawText('worst vector error ' + CvFmtFloat(VectorErr, 9), 6, 30, 9,
    CvAccentGreen);
  Patch.DrawText('orthogonality     ' + CvFmtFloat(Ortho, 9), 6, 44, 9,
    CvAccentGreen);
  Patch.DrawText('built from axis and angle, so it is', 6, 66, 9, CvDim);
  Patch.DrawText('orthonormal by construction', 6, 80, 9, CvDim);
  Patch.DrawText('past half a turn the inverse returns', 6, 104, 9, CvMuted);
  Patch.DrawText('the short way instead: 4.0 rad comes', 6, 118, 9, CvMuted);
  Patch.DrawText('back as ' + CvFmtFloat(Rvec.X, 3) + ' rad, same matrix', 6, 132, 9,
    CvAccentCyan);
  Patch.DrawText('compare rotations, not vectors', 6, 154, 9, CvAccentGreen);
  Page.AddCard('Axis angle goes to matrix and back',
    'Half a turn round trips exactly; past it the inverse comes back the short way.',
    CvFmtFloat(VectorErr, 6), Patch, CvAccentGreen);
end;
{ ---- card 2: project then undistort, and the units ---------------------- }

procedure BuildRoundTripCard(const Page: TCVPage; const Patch: TMRaster);
var
  Obj: TCVTOOLPoint3DArray;
  Pix, Back: TCVTOOLPoint2FArray;
  K: TCVTOOLPerspectiveMatrix;
  D0: TCVTOOLDistortion;
  I: Integer;
  NX, NY, XC, YC, ZC: Double;
  M: TCVTOOLPerspectiveMatrix;
  Rvec: TCVTOOLPoint3D;
  ErrN, ErrPix, Worst, SignRatio: Double;
begin
  K := Camera;
  D0 := CVTOOLZeroDistortion;
  Rvec := P3(0.12, -0.25, 0.35);
  M := RodriguesToMatrix(Rvec);
  SetLength(Obj, 12);
  for I := 0 to 11 do
      Obj[I] := P3((I mod 4) * 0.3 - 0.30, (I div 4) * 0.24 - 0.24, 3.0);

  Pix := ProjectPoints(Obj, Rvec, P3(0.1, -0.2, 0.3), K, D0);
  UndistortPoints(Pix, Back, K, D0, 8);

  { Expected normalized coordinates, computed here without the library. }
  Worst := 0;
  for I := 0 to High(Obj) do
    begin
      XC := M.M11 * Obj[I].X + M.M12 * Obj[I].Y + M.M13 * Obj[I].Z + 0.1;
      YC := M.M21 * Obj[I].X + M.M22 * Obj[I].Y + M.M23 * Obj[I].Z - 0.2;
      ZC := M.M31 * Obj[I].X + M.M32 * Obj[I].Y + M.M33 * Obj[I].Z + 0.3;
      NX := XC / ZC;
      NY := YC / ZC;
      Worst := Math.Max(Worst, Abs(Back[I].X - NX));
      Worst := Math.Max(Worst, Abs(Back[I].Y - NY));
    end;
  ErrN := Worst;

  { The same round trip read as pixels: multiply back by the focal length. }
  ErrPix := 0;
  for I := 0 to High(Back) do
    begin
      ErrPix := Math.Max(ErrPix, Abs(Back[I].X * FocalX + CentreX - Pix[I].X));
      ErrPix := Math.Max(ErrPix, Abs(Back[I].Y * FocalY + CentreY - Pix[I].Y));
    end;

  Page.AddMetric('RT_NORM_ERR', CvFmtFloat(ErrN, 9));
  Page.AddMetric('RT_PIX_ERR', CvFmtFloat(ErrPix, 6));
  Page.AddMetric('RT_FIRST_PIX_X', CvFmtFloat(Pix[0].X, 2));
  SignRatio := Abs(Pix[0].X - CentreX) / Math.Max(1e-12, Abs(Pix[0].X));
  Page.AddMetric('RT_FIRST_NORM_X', CvFmtFloat(Back[0].X, 6));
  Page.AddMetric('RT_READ_AS_PIX', CvFmtFloat(Back[0].X, 4) + ' x reads as ' +
    CvFmtFloat(Back[0].X * FocalX, 1) + ' px');

  ClearPatch(Patch);
  Patch.DrawText('project, then undistort, no distortion', 6, 10, 9, CvMuted);
  Patch.DrawText('normalized difference ' + CvFmtFloat(ErrN, 9), 6, 30, 9,
    CvAccentGreen);
  Patch.DrawText('backsolved pixel error ' + CvFmtFloat(ErrPix, 4), 6, 44, 9,
    CvAccentGreen);
  Patch.DrawText('the raw output is normalized, not', 6, 64, 9, CvDim);
  Patch.DrawText('pixels: point 1 leaves as x =', 6, 78, 9, CvDim);
  Patch.DrawText(CvFmtFloat(Back[0].X, 4) + ', that is ' +
    CvFmtFloat(Back[0].X * FocalX, 1) + ' px', 6, 92, 9, CvAccentCyan);
  Patch.DrawText('undistort never gives back the pixel', 6, 112, 9, CvAccentRose);
  Patch.DrawText('grid it was handed', 6, 126, 9, CvAccentRose);
  Patch.DrawText('a silent unit mismatch', 6, 148, 9, CvMuted);
  Page.AddCard('Undistort returns normalized units',
    'Undistort gives x/z, not pixels: multiply by f to close the trip.',
    CvFmtFloat(ErrN, 6), Patch, CvAccentGreen);
end;

{ ---- card 3: what radial distortion does to a corner -------------------- }

procedure BuildRadialCard(const Page: TCVPage; const Patch: TMRaster);
var
  Obj, Obj2: TCVTOOLPoint3DArray;
  A, B: TCVTOOLPoint2FArray;
  K: TCVTOOLPerspectiveMatrix;
  D: TCVTOOLDistortion;
  I: Integer;
  Off, Worst: Double;
  R: array[0..3] of Double;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  K := Camera;
  R[0] := 0.25; R[1] := 0.45; R[2] := 0.65; R[3] := 0.85;
  SetLength(Obj, 4);
  for I := 0 to 3 do
      Obj[I] := P3(R[I] * 2.0, 0, 2.0);

  A := ProjectPoints(Obj, P3(0, 0, 0), P3(0, 0, 0), K, CVTOOLZeroDistortion);
  D := Dist(G675K1, G675K2, 0, 0);
  B := ProjectPoints(Obj, P3(0, 0, 0), P3(0, 0, 0), K, D);

  Worst := 0;
  for I := 0 to 3 do
    begin
      Off := Sqrt(Sqr(A[I].X - B[I].X) + Sqr(A[I].Y - B[I].Y));
      Vals[I] := Off;
      if Off > Worst then
          Worst := Off;
      Names[I] := 'r ' + CvFmtFloat(R[I], 2);
      Cols[I] := CvAccentRose;
    end;

  Page.AddMetric('RAD_CORNER_PX', CvFmtFloat(Worst, 2));
  Page.AddMetric('RAD_R025_PX', CvFmtFloat(Vals[0], 2));
  Page.AddMetric('RAD_R085_PX', CvFmtFloat(Vals[3], 2));
  Page.AddMetric('RAD_K1', CvFmtFloat(D.K1, 2));
  Page.AddMetric('RAD_SIGN', 'negative pulls in');

  ClearPatch(Patch);
  BarPlot(Patch, Vals, Names, Cols, 128, 28, 26, 78, 56, 2);
  Patch.DrawText('pixels moved by k1 = ' + CvFmtFloat(G675K1, 2) + ', k2 = ' +
    CvFmtFloat(G675K2, 2), 6, 10, 9, CvDim);
  Patch.DrawText('the offset grows with the square of', 6, 26, 9, CvMuted);
  Patch.DrawText('the radius, so the centre is untouched', 6, 40, 9, CvMuted);
  Patch.DrawText('and the corner carries it all', 6, 54, 9, CvDim);
  Patch.DrawText('at r 0.85 the point moves ' + CvFmtFloat(Vals[3], 1) + ' px', 6, 74,
    9, CvAccentRose);
  Page.AddCard('Radial distortion is a function of radius',
    'The same k1 moves the corner by tens of px and the centre by none.',
    CvFmtFloat(Worst, 1) + ' px', Patch, CvAccentRose);
end;

{ ---- card 4: the inverse is a fixed point iteration --------------------- }

procedure BuildIterationCard(const Page: TCVPage; const Patch: TMRaster);
var
  Obj: TCVTOOLPoint3DArray;
  Pix, Back: TCVTOOLPoint2FArray;
  K: TCVTOOLPerspectiveMatrix;
  D: TCVTOOLDistortion;
  I, It: Integer;
  E: array[0..3] of Double;

  function IterErr(const Iterations: Integer): Double;
  var
    J: Integer;
    Worst, NX, NY: Double;
  begin
    UndistortPoints(Pix, Back, K, D, Iterations);
    Worst := 0;
    for J := 0 to High(Back) do
      begin
        NX := (0.05 + J * 0.07);
        NY := (0.04 - J * 0.03);
        Worst := Math.Max(Worst, Abs(Back[J].X - NX));
        Worst := Math.Max(Worst, Abs(Back[J].Y - NY));
      end;
    Result := Worst;
  end;

begin
  K := Camera;
  D := Dist(-0.35, 0.12, 0, 0);
  { Points whose normalized coordinates are known exactly: put them on z = 1. }
  SetLength(Obj, 8);
  for I := 0 to 7 do
      Obj[I] := P3(0.05 + I * 0.07, 0.04 - I * 0.03, 1.0);
  Pix := ProjectPoints(Obj, P3(0, 0, 0), P3(0, 0, 0), K, D);

  E[0] := IterErr(1);
  E[1] := IterErr(2);
  E[2] := IterErr(4);
  E[3] := IterErr(8);

  Page.AddMetric('IT_1_ERR', CvFmtFloat(E[0], 6));
  Page.AddMetric('IT_2_ERR', CvFmtFloat(E[1], 6));
  Page.AddMetric('IT_4_ERR', CvFmtFloat(E[2], 9));
  Page.AddMetric('IT_8_ERR', CvFmtFloat(E[3], 9));
  Page.AddMetric('IT_8_IN_PIX', CvFmtFloat(E[3] * FocalX, 4));

  ClearPatch(Patch);
  Patch.DrawText('error after N fixed point steps', 6, 10, 9, CvMuted);
  Patch.DrawText('one step   ' + CvFmtFloat(E[0], 6), 6, 30, 9, CvAccentRose);
  Patch.DrawText('two steps  ' + CvFmtFloat(E[1], 6), 6, 44, 9, CvAccentCyan);
  Patch.DrawText('four steps ' + CvFmtFloat(E[2], 9), 6, 58, 9, CvAccentGreen);
  Patch.DrawText('eight      ' + CvFmtFloat(E[3], 9), 6, 72, 9, CvAccentGreen);
  Patch.DrawText('the step is x - (f(x) - xd), not Newton,', 6, 94, 9, CvDim);
  Patch.DrawText('so the residual only falls by about a', 6, 108, 9, CvDim);
  Patch.DrawText('quarter per round - it never hits zero', 6, 122, 9, CvMuted);
  Patch.DrawText('eight rounds leave ' + CvFmtFloat(E[3] * FocalX, 4) + ' px', 6, 146, 9,
    CvAccentGreen);
  Page.AddCard('The inverse converges, it does not solve',
    'Undistort iterates towards a fixed point: a quarter of the residual per round.',
    CvFmtFloat(E[0], 4), Patch, CvAccentCyan);
end;

{ ---- card 5: tangential terms are not radial ---------------------------- }

procedure BuildTangentialCard(const Page: TCVPage; const Patch: TMRaster);
var
  Obj: TCVTOOLPoint3DArray;
  A, B: TCVTOOLPoint2FArray;
  K: TCVTOOLPerspectiveMatrix;
  D: TCVTOOLDistortion;
  I: Integer;
  Side, Spread, Dx, Dy: Double;
begin
  K := Camera;
  { Four points on the x axis, at the same radius. }
  SetLength(Obj, 4);
  Obj[0] := P3(1.5, 0, 2.0);
  Obj[1] := P3(-1.5, 0, 2.0);
  Obj[2] := P3(0, 1.5, 2.0);
  Obj[3] := P3(0, -1.5, 2.0);
  A := ProjectPoints(Obj, P3(0, 0, 0), P3(0, 0, 0), K, CVTOOLZeroDistortion);
  D := Dist(0, 0, 0.05, 0.03);
  B := ProjectPoints(Obj, P3(0, 0, 0), P3(0, 0, 0), K, D);

  Spread := 0; Side := 0;
  for I := 0 to 3 do
    begin
      Dx := B[I].X - A[I].X;
      Dy := B[I].Y - A[I].Y;
      if I <> 0 then
        begin
          Spread := Math.Max(Spread, Abs(Dx - (B[0].X - A[0].X)));
          Spread := Math.Max(Spread, Abs(Dy - (B[0].Y - A[0].Y)));
        end;
      if Dy > Side then
          Side := Dy;
    end;

  Page.AddMetric('TAN_SIDE_PX', CvFmtFloat(B[0].Y - A[0].Y, 3));
  Page.AddMetric('TAN_SPREAD_PX', CvFmtFloat(Spread, 6));
  Page.AddMetric('TAN_DX_PX', CvFmtFloat(B[0].X - A[0].X, 6));
  Page.AddMetric('TAN_P1', CvFmtFloat(D.P1, 2));

  ClearPatch(Patch);
  Patch.DrawText('p1 0.05, p2 0.03, radial zero', 6, 10, 9, CvMuted);
  Patch.DrawText('point on the x axis moves to', 6, 32, 9, CvDim);
  Patch.DrawText('dx ' + CvFmtFloat(B[0].X - A[0].X, 2) + '  dy ' +
    CvFmtFloat(B[0].Y - A[0].Y, 2) + ' px', 6, 46, 9, CvAccentRose);
  Patch.DrawText('it had no y at all; a radial term', 6, 68, 9, CvMuted);
  Patch.DrawText('can only push along the radius', 6, 82, 9, CvMuted);
  Patch.DrawText('the four points on the axes now', 6, 104, 9, CvDim);
  Patch.DrawText('disagree by ' + CvFmtFloat(Spread, 1) + ' px', 6, 118, 9,
    CvAccentCyan);
  Patch.DrawText('so the term is a shear, not a push', 6, 138, 9, CvDim);
  Page.AddCard('A point on the axis leaves the axis',
    'An on-axis point gains a sideways shift: the term is a shear, not a radial push.',
    CvFmtFloat(B[0].Y - A[0].Y, 1) + ' px', Patch, CvAccentRose);
end;
{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  Obj: TCVTOOLPoint3DArray;
  Pix, Back: TCVTOOLPoint2FArray;
  K: TCVTOOLPerspectiveMatrix;
  D: TCVTOOLDistortion;
  I: Integer;
  T0, Freq: Int64;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  ProjMS, UndMS: Double;
begin
  K := Camera;
  D := Dist(-0.30, 0.08, 0.01, 0.01);
  SetLength(Obj, 1000);
  for I := 0 to 999 do
      Obj[I] := P3((I mod 40) * 0.05 - 1.0, (I div 40) * 0.05 - 0.6,
        2.0 + (I mod 7) * 0.1);
  Pix := ProjectPoints(Obj, P3(0.1, 0.2, 0.3), P3(0, 0, 0.4), K, D);
  QueryPerformanceFrequency(Freq);

  T0 := Qpc;
  for I := 1 to 1000 do
      Pix := ProjectPoints(Obj, P3(0.1, 0.2, 0.3), P3(0, 0, 0.4), K, D);
  ProjMS := (Qpc - T0) * 1000 / Freq / 1000;
  Pix := ProjectPoints(Obj, P3(0.1, 0.2, 0.3), P3(0, 0, 0.4), K, D);

  T0 := Qpc;
  for I := 1 to 1000 do
      UndistortPoints(Pix, Back, K, D, 8);
  UndMS := (Qpc - T0) * 1000 / Freq / 1000;

  Vals[0] := ProjMS * 1000000 / 1000;
  Vals[1] := UndMS * 1000000 / 1000;
  Vals[2] := Vals[1] / 8;
  Names[0] := 'project'; Names[1] := 'undistort x8'; Names[2] := 'one step';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentRose; Cols[2] := CvAccentCyan;

  Page.AddMetric('COST_PROJ_1000_MS', CvFmtFloat(ProjMS, 4));
  Page.AddMetric('COST_UND_1000_MS', CvFmtFloat(UndMS, 4));
  Page.AddMetric('COST_PER_POINT_NS', CvFmtFloat(Vals[0], 1));
  Page.AddMetric('COST_ONE_STEP_NS', CvFmtFloat(Vals[2], 1));
  Page.AddMetric('COST_UND_OVER_PROJ', CvFmtFloat(Vals[1] / Math.Max(1e-9, Vals[0]), 2));

  ClearPatch(Patch);
  Patch.DrawText('nanoseconds per point, 1000 points', 6, 10, 9, CvDim);
  Patch.DrawText('projection is a rotation, one divide', 6, 26, 9, CvMuted);
  Patch.DrawText('and one distortion polynomial', 6, 40, 9, CvMuted);
  Patch.DrawText('the inverse cannot invert it, so it', 6, 54, 9, CvDim);
  Patch.DrawText('runs the same polynomial eight times', 6, 68, 9, CvDim);
  Patch.DrawText('eight steps cost ' + CvFmtFloat(Vals[1] / Math.Max(1e-9, Vals[0]), 1) +
    'x one projection', 6, 86, 9, CvAccentCyan);
  BarPlot(Patch, Vals, Names, Cols, 146, 28, 26, 96, 58, -1);
  Page.AddCard('The inverse costs eight polynomials',
    'Projection is one rotation and one distortion; undistortion repeats the same polynomial once per iteration.',
    CvFmtFloat(Vals[0], 0) + ' ns', Patch, CvAccentCyan);
end;

procedure TCV675Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  NewPatch; BuildRodriguesCard(Self, Patch);
  NewPatch; BuildRoundTripCard(Self, Patch);
  NewPatch; BuildRadialCard(Self, Patch);
  NewPatch; BuildIterationCard(Self, Patch);
  NewPatch; BuildTangentialCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

    AddCardParam(0, 'K1', CvFmtFloat(G675K1, 2));
    AddCardParam(1, 'K1', CvFmtFloat(G675K1, 2));
    AddCardParam(2, 'K1', CvFmtFloat(G675K1, 2));
    AddCardParam(3, 'K1', CvFmtFloat(G675K1, 2));
    AddCardParam(4, 'K1', CvFmtFloat(G675K1, 2));
    AddCardParam(5, 'K1', CvFmtFloat(G675K1, 2));
    AddCardParam(0, 'K2', CvFmtFloat(G675K2, 2));
    AddCardParam(1, 'K2', CvFmtFloat(G675K2, 2));
    AddCardParam(2, 'K2', CvFmtFloat(G675K2, 2));
    AddCardParam(3, 'K2', CvFmtFloat(G675K2, 2));
    AddCardParam(4, 'K2', CvFmtFloat(G675K2, 2));
    AddCardParam(5, 'K2', CvFmtFloat(G675K2, 2));

  AddNote('UndistortPoints returns normalized camera coordinates, not pixels, ' +
    'and it ignores the skew terms of the camera matrix.');
  AddNote('The inverse is a fixed point iteration on the distortion polynomial; ' +
    'four rounds already reach round off at moderate distortion.');
  AddNote('ProjectPoints skips a point whose depth is zero and writes (0,0) ' +
    'instead of raising, so a plane through the camera leaves holes.');
end;

constructor TCV675Page.Create;
begin
  inherited Create('_675_CvTool_CameraModel',
    'Camera model: Rodrigues, project, undistort',
    'The chain from a 3D point to a pixel, walked forwards and backwards.');
  G675K1 := -0.30;
  G675K2 := 0.08;

end;

function CreatePage: TCVPage;
begin
  Result := TCV675Page.Create;
end;

end.
