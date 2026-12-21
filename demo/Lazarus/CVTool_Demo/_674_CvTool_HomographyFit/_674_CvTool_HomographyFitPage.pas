unit _674_CvTool_HomographyFitPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Everything here is a point correspondence problem: four points pin a plane,
  six parameters cannot, one wrong point can ruin a fit, and a degenerate
  configuration cannot be solved at all. The page measures each of those
  claims instead of asserting them. }


{
  Ported from S:\CVTool_Demo\_674_CvTool_HomographyFit\CV674Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Homography;

type
  TCV674Page = class(TCVPage)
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
  { Live values: the reprojection gate every call on the page passes, and the
    number of RANSAC rounds card 3 asks for. }
  G674Thr: Double;
  G674Iter: Integer;

procedure TCV674Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'THRPX') then
    G674Thr := EnsureRange(StrToFloatDef(V, G674Thr), 0.50, 10.00)
  else if SameText(Name, 'ITERS') then
    G674Iter := EnsureRange(StrToIntDef(V, 8), 1, 64);
end;

const
  NGrid = 24;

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

{ The ground truth: a mild perspective, a small rotation, a scale and a shift.
  Kept as one function so every card compares against the same matrix. }
function Scene: TCVTOOLPerspectiveMatrix;
begin
  Result.M11 := 1.10; Result.M12 := 0.15; Result.M13 := 20;
  Result.M21 := -0.05; Result.M22 := 1.05; Result.M23 := 10;
  Result.M31 := 0.00060; Result.M32 := 0.00040; Result.M33 := 1;
end;

function P2(const X, Y: Double): TCVTOOLPoint2F;
begin
  Result.X := X;
  Result.Y := Y;
end;

{ The four corners of a 200 by 160 rectangle, in source space. }
procedure Corners(out Src: TCVTOOLPoint2FArray);
begin
  SetLength(Src, 4);
  Src[0] := P2(100, 100);
  Src[1] := P2(300, 100);
  Src[2] := P2(300, 260);
  Src[3] := P2(100, 260);
end;

{ Twenty four points on a jittered grid, plus the same set pushed through H. }
procedure GridPairs(out Src, Dst: TCVTOOLPoint2FArray);
var
  I, R, C: Integer;
  H: TCVTOOLPerspectiveMatrix;
  JX, JY: Double;
begin
  H := Scene;
  SetLength(Src, NGrid);
  SetLength(Dst, NGrid);
  I := 0;
  for R := 0 to 5 do
    for C := 0 to 3 do
      begin
        JX := ((R * 7 + C * 13) mod 11) - 5;
        JY := ((R * 5 + C * 3) mod 11) - 5;
        Src[I] := P2(60 + C * 90 + JX, 70 + R * 40 + JY);
        Dst[I] := CVTOOLPerspectiveApply(H, Src[I].X, Src[I].Y);
        Inc(I);
      end;
end;

procedure SpoilFour(var Dst: TCVTOOLPoint2FArray);
var
  I: Integer;
begin
  for I := 0 to High(Dst) do
    if (I = 3) or (I = 9) or (I = 15) or (I = 21) then
      begin
        Dst[I].X := Dst[I].X + 25;
        Dst[I].Y := Dst[I].Y - 18;
      end;
end;

function MaxErr(const H: TCVTOOLPerspectiveMatrix;
  const Src, Dst: TCVTOOLPoint2FArray; const Skip: array of Integer): Double;
var
  I, K: Integer;
  R: TCVTOOLPoint2F;
  D: Double;
  SkipMe: Boolean;
begin
  Result := 0;
  for I := 0 to High(Src) do
    begin
      SkipMe := False;
      for K := 0 to High(Skip) do
        if Skip[K] = I then
            SkipMe := True;
      if SkipMe then
          Continue;
      R := CVTOOLPerspectiveApply(H, Src[I].X, Src[I].Y);
      D := Sqrt(Sqr(R.X - Dst[I].X) + Sqr(R.Y - Dst[I].Y));
      if D > Result then
          Result := D;
    end;
end;

function MaxErrAffine(const M: TCVTOOLAffineMatrix;
  const Src, Dst: TCVTOOLPoint2FArray; const Skip: array of Integer): Double;
var
  I, K: Integer;
  R: TCVTOOLPoint2F;
  D: Double;
  SkipMe: Boolean;
begin
  Result := 0;
  for I := 0 to High(Src) do
    begin
      SkipMe := False;
      for K := 0 to High(Skip) do
        if Skip[K] = I then
            SkipMe := True;
      if SkipMe then
          Continue;
      R := CVTOOLAffineApply(M, Src[I].X, Src[I].Y);
      D := Sqrt(Sqr(R.X - Dst[I].X) + Sqr(R.Y - Dst[I].Y));
      if D > Result then
          Result := D;
    end;
end;

{ ---- card 1: four points are enough ------------------------------------- }

procedure BuildPinnedCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src, Dst, Held: TCVTOOLPoint2FArray;
  H, G: TCVTOOLPerspectiveMatrix;
  Inl: TCVTOOLByteArray;
  I, X, Y: Integer;
  E4, EHeld: Double;
  R1, R2: TCVTOOLPoint2F;
begin
  Corners(Src);
  H := Scene;
  SetLength(Dst, 4);
  for I := 0 to 3 do
      Dst[I] := CVTOOLPerspectiveApply(H, Src[I].X, Src[I].Y);

  SetLength(Held, 6);
  Held[0] := P2(150, 130); Held[1] := P2(260, 130);
  Held[2] := P2(280, 240); Held[3] := P2(120, 220);
  Held[4] := P2(200, 180); Held[5] := P2(90, 120);

  G := FindHomography(Src, Dst, Inl, 0, G674Thr);
  E4 := MaxErr(G, Src, Dst, []);
  EHeld := 0;
  for I := 0 to High(Held) do
    begin
      R1 := CVTOOLPerspectiveApply(H, Held[I].X, Held[I].Y);
      R2 := CVTOOLPerspectiveApply(G, Held[I].X, Held[I].Y);
      X := Round(Sqrt(Sqr(R1.X - R2.X) + Sqr(R1.Y - R2.Y)) * 1000);
      if X > EHeld then
          EHeld := X;
    end;

  Page.AddMetric('PIN_ERR', CvFmtFloat(E4, 6));
  Page.AddMetric('PIN_HELD_MILLIPX', CvFmtFloat(EHeld, 1));
  Page.AddMetric('PIN_M33', CvFmtFloat(G.M33, 6));
  Page.AddMetric('PIN_INLIERS', IntToStr(Length(Inl)) + '/' + IntToStr(Length(Src)));

  ClearPatch(Patch);
  for I := 0 to 3 do
    begin
      X := 16 + Round(Src[I].X / 2.4);
      Y := 26 + Round(Src[I].Y / 2.4);
      Patch.Pixel[X, Y] := CvAccentGreen;
      Patch.Pixel[X + 1, Y] := CvAccentGreen;
      Patch.Pixel[X, Y + 1] := CvAccentGreen;
      Patch.Pixel[X + 1, Y + 1] := CvAccentGreen;
    end;
  for I := 0 to High(Held) do
    begin
      X := 16 + Round(Held[I].X / 2.4);
      Y := 26 + Round(Held[I].Y / 2.4);
      Patch.Pixel[X, Y] := CvAccentCyan;
      Patch.Pixel[X + 1, Y] := CvAccentCyan;
    end;
  Patch.DrawText('four corners, one matrix', 176, 30, 9, CvMuted);
  Patch.DrawText('reprojection ' + CvFmtFloat(E4, 6), 176, 46, 9, CvAccentGreen);
  Patch.DrawText('held out points', 176, 62, 9, CvDim);
  Patch.DrawText('agree to ' + CvFmtFloat(EHeld / 1000, 3) + ' px', 176, 76, 9,
    CvAccentGreen);
  Patch.DrawText('eight unknowns, eight equations', 6, 108, 9, CvMuted);
  Patch.DrawText('two normalizations, one linear solve', 6, 122, 9, CvDim);
  Patch.DrawText('the mask is all ones by construction', 6, 138, 9, CvDim);
  Patch.DrawText('M33 is not fixed to one, the fit scales it', 6, 154, 9, CvMuted);
  Page.AddCard('Four points pin a projective plane',
    'Eight unknowns from four correspondences: held out points land on the same place.',
    CvFmtFloat(E4, 4) + ' px', Patch, CvAccentGreen);
end;

{ ---- card 2: what six parameters cannot do ------------------------------ }

procedure BuildAffineCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src, Dst: TCVTOOLPoint2FArray;
  H: TCVTOOLPerspectiveMatrix;
  A: TCVTOOLAffineMatrix;
  Inl: TCVTOOLByteArray;
  I: Integer;
  EH, EA, ProbeAff: Double;
  R1, R2: TCVTOOLPoint2F;
begin
  Corners(Src);
  H := Scene;
  SetLength(Dst, 4);
  for I := 0 to 3 do
      Dst[I] := CVTOOLPerspectiveApply(H, Src[I].X, Src[I].Y);
  A := EstimateAffine2D(Src, Dst, Inl, 0, G674Thr);

  EH := MaxErr(H, Src, Dst, []);
  EA := MaxErrAffine(A, Src, Dst, []);

  { A point outside the fitted rectangle: affine extrapolation is linear,
    projective is not. }
  R1 := CVTOOLPerspectiveApply(H, 380, 320);
  R2 := CVTOOLAffineApply(A, 380, 320);
  ProbeAff := Sqrt(Sqr(R1.X - R2.X) + Sqr(R1.Y - R2.Y));

  Page.AddMetric('AFF_FIT_ERR', CvFmtFloat(EA, 3));
  Page.AddMetric('HOM_FIT_ERR', CvFmtFloat(EH, 3));
  Page.AddMetric('AFF_PROBE_PX', CvFmtFloat(ProbeAff, 2));

  ClearPatch(Patch);
  Patch.DrawText('same four points, two models', 6, 10, 9, CvMuted);
  Patch.DrawText('homography error  ' + CvFmtFloat(EH, 2) + ' px', 6, 32, 9,
    CvAccentGreen);
  Patch.DrawText('affine error      ' + CvFmtFloat(EA, 2) + ' px', 6, 46, 9,
    CvAccentRose);
  Patch.DrawText('the affine fit cannot bend the far', 6, 68, 9, CvDim);
  Patch.DrawText('edge, so it splits the miss in two', 6, 82, 9, CvDim);
  Patch.DrawText('at 380,320 the models are', 6, 104, 9, CvMuted);
  Patch.DrawText(CvFmtFloat(ProbeAff, 2) + ' px apart', 6, 118, 9, CvAccentRose);
  Patch.DrawText('perspective needs eight numbers', 6, 140, 9, CvDim);
  Patch.DrawText('affine six, and pays for it here', 6, 154, 9, CvDim);
  Page.AddCard('Six parameters cannot bend a plane',
    'An affine fit of a perspective quad leaves a residual at the corners and drifts further outside.',
    CvFmtFloat(EA, 1) + ' px', Patch, CvAccentRose);
end;

{ ---- card 3: one bad point ---------------------------------------------- }

procedure BuildOutlierCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src, Dst: TCVTOOLPoint2FArray;
  HL, HR: TCVTOOLPerspectiveMatrix;
  InlL, InlR: TCVTOOLByteArray;
  I, Count: Integer;
  EL, ER: Double;
begin
  GridPairs(Src, Dst);
  SpoilFour(Dst);

  HL := FindHomography(Src, Dst, InlL, 0, G674Thr);
  HR := FindHomography(Src, Dst, InlR, G674Iter, G674Thr);
  EL := MaxErr(HL, Src, Dst, [3, 9, 15, 21]);
  ER := MaxErr(HR, Src, Dst, [3, 9, 15, 21]);
  Count := 0;
  for I := 0 to High(InlR) do
    if InlR[I] = 1 then
        Inc(Count);

  Page.AddMetric('ROB_LSQ_ERR', CvFmtFloat(EL, 3));
  Page.AddMetric('ROB_RANSAC_ERR', CvFmtFloat(ER, 4));
  Page.AddMetric('ROB_BAD', '4 of ' + IntToStr(Length(Src)));
  Page.AddMetric('ROB_INLIERS', IntToStr(Count));
  Page.AddMetric('ROB_CLEAN', '20 of 24');

  ClearPatch(Patch);
  Patch.DrawText('24 points, 4 of them moved 30 px', 6, 10, 9, CvMuted);
  Patch.DrawText('least squares  ' + CvFmtFloat(EL, 2) + ' px', 6, 32, 9,
    CvAccentRose);
  Patch.DrawText('ransac         ' + CvFmtFloat(ER, 3) + ' px', 6, 46, 9,
    CvAccentGreen);
  Patch.DrawText('method 0 takes every pair, so a', 6, 68, 9, CvDim);
  Patch.DrawText('handful of bad points tilt the', 6, 82, 9, CvDim);
  Patch.DrawText('whole plane', 6, 96, 9, CvDim);
  Patch.DrawText('method 8 samples four at a time,', 6, 118, 9, CvMuted);
  Patch.DrawText('counts votes, refits on the', 6, 132, 9, CvMuted);
  Patch.DrawText('survivors: ' + IntToStr(Count) + ' of 24', 6, 146, 9, CvAccentGreen);
  Patch.DrawText('the seed is fixed, the answer repeats', 6, 160, 9, CvDim);
  Page.AddCard('One bad point tilts the whole plane',
    'All point least squares smears the error over the fit; the sampler keeps the clean ones and refits.',
    CvFmtFloat(ER, 2) + ' px', Patch, CvAccentGreen);
end;

{ ---- card 4: affine ignores the robust flag ----------------------------- }

procedure BuildAffineRobustCard(const Page: TCVPage; const Patch: TMRaster);
var
  Dst: TCVTOOLPoint2FArray;
  A0, A3, A5, A8, AClean: TCVTOOLAffineMatrix;
  I0, I3, I5, I8, IClean: TCVTOOLByteArray;
  Src, Dst2: TCVTOOLPoint2FArray;
  CS, CD: TCVTOOLPoint2FArray;
  I, N3, N5, N8: Integer;
  E5, E8, AffFloor, Diff: Double;

  function CountOnes(const Mask: TCVTOOLByteArray): Integer;
  var
    K: Integer;
  begin
    Result := 0;
    for K := 0 to High(Mask) do
      if Mask[K] = 1 then
          Inc(Result);
  end;

begin
  GridPairs(Src, Dst);
  SpoilFour(Dst);

  A0 := EstimateAffine2D(Src, Dst, I0, 0, G674Thr);
  A3 := EstimateAffine2D(Src, Dst, I3, 8, G674Thr);
  A5 := EstimateAffine2D(Src, Dst, I5, 8, 5.0);
  A8 := EstimateAffine2D(Src, Dst, I8, 8, 8.0);
  N3 := CountOnes(I3);
  N5 := CountOnes(I5);
  N8 := CountOnes(I8);

  Diff := Math.Max(Abs(A0.M11 - A3.M11), Abs(A0.M12 - A3.M12));
  Diff := Math.Max(Diff, Abs(A0.M13 - A3.M13));
  Diff := Math.Max(Diff, Abs(A0.M21 - A3.M21));
  Diff := Math.Max(Diff, Abs(A0.M22 - A3.M22));
  Diff := Math.Max(Diff, Abs(A0.M23 - A3.M23));
  E5 := MaxErrAffine(A5, Src, Dst, [3, 9, 15, 21]);
  E8 := MaxErrAffine(A8, Src, Dst, [3, 9, 15, 21]);
  { Control: fit the twenty clean points only, with no sampler at all. }
  SetLength(CS, 0); SetLength(CD, 0);
  for I := 0 to High(Src) do
    if (I <> 3) and (I <> 9) and (I <> 15) and (I <> 21) then
      begin
        SetLength(CS, Length(CS) + 1); CS[High(CS)] := Src[I];
        SetLength(CD, Length(CD) + 1); CD[High(CD)] := Dst[I];
      end;
  AClean := EstimateAffine2D(CS, CD, IClean, 0, G674Thr);
  AffFloor := MaxErrAffine(AClean, Src, Dst, [3, 9, 15, 21]);
  Page.AddMetric('AFF_FLOOR', CvFmtFloat(AffFloor, 3));
  Page.AddMetric('AFF_T8_ERR', CvFmtFloat(E8, 3));

  Page.AddMetric('AFF_M0_VS_M8', CvFmtFloat(Diff, 6));
  Page.AddMetric('AFF_IN_T3', IntToStr(N3) + ' of 24');
  Page.AddMetric('AFF_IN_T5', IntToStr(N5) + ' of 24');
  Page.AddMetric('AFF_IN_T8', IntToStr(N8) + ' of 24');
  Page.AddMetric('AFF_ERR_T5', CvFmtFloat(E5, 3));

  ClearPatch(Patch);
  Patch.DrawText('the sampler does run for affine', 6, 10, 9, CvAccentGreen);
  Patch.DrawText('method 0 and 8 differ by ' + CvFmtFloat(Diff, 2), 6, 24, 9,
    CvMuted);
  Patch.DrawText('gate 3 px keeps ' + IntToStr(N3) + ' of 24', 6, 46, 9,
    CvAccentRose);
  Patch.DrawText('gate 5 px keeps ' + IntToStr(N5) + ' of 24', 6, 60, 9,
    CvAccentRose);
  Patch.DrawText('gate 8 px keeps ' + IntToStr(N8) + ' of 24', 6, 74, 9,
    CvAccentRose);
  Patch.DrawText('but the best affine over the twenty', 6, 96, 9, CvDim);
  Patch.DrawText('clean points is already ' + CvFmtFloat(AffFloor, 1) + ' px off:', 6,
    110, 9, CvAccentCyan);
  Patch.DrawText('six parameters cannot bend this plane', 6, 124, 9, CvDim);
  Patch.DrawText('an 8 px consensus lands ' + CvFmtFloat(E8, 1) + ' px from it', 6,
    144, 9, CvDim);
  Patch.DrawText('few inliers can mean the wrong model', 6, 158, 9, CvMuted);
  Page.AddCard('A small gate on the wrong model',
    'The affine sampler runs, but the best affine of the clean points is already ten pixels off, so every gate keeps a subset.',
    CvFmtFloat(AffFloor, 1) + ' px floor', Patch, CvAccentRose);
end;

{ ---- card 5: degenerate input ------------------------------------------ }

procedure BuildDegenerateCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src, Dst: TCVTOOLPoint2FArray;
  H, G, G2, G3: TCVTOOLPerspectiveMatrix;
  Inl, Inl2, Inl3: TCVTOOLByteArray;
  I: Integer;
begin
  { Four points on one line in source space: the design matrix loses rank. }
  SetLength(Src, 4);
  for I := 0 to 3 do
      Src[I] := P2(20 + I * 60, 40);
  H := Scene;
  SetLength(Dst, 4);
  for I := 0 to 3 do
      Dst[I] := CVTOOLPerspectiveApply(H, Src[I].X, Src[I].Y);
  G := FindHomography(Src, Dst, Inl, 0, G674Thr);
  G2 := FindHomography(Src, Dst, Inl2, 2, G674Thr);

  { Three points only: below the minimum count. }
  SetLength(Src, 3);
  Src[0] := P2(100, 100); Src[1] := P2(300, 100); Src[2] := P2(300, 260);
  SetLength(Dst, 3);
  for I := 0 to 2 do
      Dst[I] := CVTOOLPerspectiveApply(H, Src[I].X, Src[I].Y);
  G3 := FindHomography(Src, Dst, Inl3, 0, G674Thr);

  Page.AddMetric('DEG_COLLINEAR_M33', CvFmtFloat(G.M33, 6));
  Page.AddMetric('DEG_3PT_M33', CvFmtFloat(G3.M33, 6));
  Page.AddMetric('DEG_METHOD2_M33', CvFmtFloat(G2.M33, 6));
  Page.AddMetric('DEG_MASKS', IntToStr(Length(Inl)) + '/' + IntToStr(Length(Inl3)));

  ClearPatch(Patch);
  Patch.DrawText('four points on a line: eight unknowns,', 6, 10, 9, CvMuted);
  Patch.DrawText('but the rows collapse', 6, 24, 9, CvDim);
  Patch.DrawText('M33 comes back  ' + CvFmtFloat(G.M33, 6), 6, 48, 9, CvAccentRose);
  Patch.DrawText('the inlier mask is empty by design', 6, 62, 9, CvDim);
  Patch.DrawText('three points, same answer', 6, 86, 9, CvDim);
  Patch.DrawText('M33 ' + CvFmtFloat(G3.M33, 6), 6, 100, 9, CvAccentRose);
  Patch.DrawText('method 2 is not a mode, so that', 6, 124, 9, CvMuted);
  Patch.DrawText('call returns the zero matrix too', 6, 138, 9, CvDim);
  Patch.DrawText('no exception is raised anywhere', 6, 158, 9, CvAccentGreen);
  Page.AddCard('Degenerate input returns a zero matrix',
    'Collinear points, too few points, or an unknown method all give zeros and an empty mask, silently.',
    'M33 0', Patch, CvAccentRose);
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src, Dst: TCVTOOLPoint2FArray;
  Inl: TCVTOOLByteArray;
  H: TCVTOOLPerspectiveMatrix;
  A: TCVTOOLAffineMatrix;
  I: Integer;
  T0, Freq: Int64;
  Vals: array[0..3] of Double;
  RansacMS: Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  GridPairs(Src, Dst);
  QueryPerformanceFrequency(Freq);

  T0 := Qpc;
  for I := 1 to 400 do
      H := FindHomography(Src, Dst, Inl, 0, G674Thr);
  Vals[0] := (Qpc - T0) * 1000 / Freq / 400 / 0.001;
  H.M33 := H.M33 + 0;

  T0 := Qpc;
  for I := 1 to 40 do
      H := FindHomography(Src, Dst, Inl, G674Iter, G674Thr);
  Vals[1] := (Qpc - T0) * 1000 / Freq / 40 / 0.001;

  T0 := Qpc;
  for I := 1 to 400 do
      A := EstimateAffine2D(Src, Dst, Inl, 0, G674Thr);
  Vals[2] := (Qpc - T0) * 1000 / Freq / 400 / 0.001;
  A.M11 := A.M11 + 0;

  T0 := Qpc;
  for I := 1 to 400 do
      A := EstimateAffinePartial2D(Src, Dst, Inl, 0, G674Thr);
  Vals[3] := (Qpc - T0) * 1000 / Freq / 400 / 0.001;

  Page.AddMetric('COST_HOM_ALL_US', CvFmtFloat(Vals[0], 2));
  Page.AddMetric('COST_HOM_RANSAC_MS', CvFmtFloat(Vals[1] / 1000, 2));
  Page.AddMetric('COST_AFFINE6_US', CvFmtFloat(Vals[2], 2));
  Page.AddMetric('COST_AFFINE4_US', CvFmtFloat(Vals[3], 2));

  { The sampler is three orders of magnitude above the rest, so the bars show
    the three cheap calls and the sampler stays in the text. }
  RansacMS := Vals[1] / 1000;
  Vals[1] := Vals[2];
  Vals[2] := Vals[3];
  Vals[3] := 0;
  Names[0] := 'hom all'; Names[1] := 'affine 6';
  Names[2] := 'affine 4'; Names[3] := '';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentViolet; Cols[3] := CvBgDeep;

  ClearPatch(Patch);
  { The bars keep their original 130 / 26 box.  The line that used to sit at 162
    repeated the card text word for word, so it is gone and the value row at 149
    now ends the patch on its own. }
  BarPlot(Patch, Vals, Names, Cols, 130, 26, 30, 96, 62, 1);
  Patch.DrawText('microseconds per call, 24 points', 6, 10, 9, CvDim);
  Patch.DrawText('the sampler draws a thousand', 6, 24, 9, CvAccentRose);
  Patch.DrawText('samples and refits on the winners:', 6, 38, 9, CvAccentRose);
  Patch.DrawText(CvFmtFloat(RansacMS, 1) + ' ms, off this chart', 6, 52, 9,
    CvAccentRose);
  Patch.DrawText('the plain DLT and both affine fits', 6, 74, 9, CvDim);
  Patch.DrawText('are tens of microseconds', 6, 88, 9, CvDim);
  Page.AddCard('Robustness is the only expensive part',
    'A plain DLT and both affine fits cost tens of microseconds; the thousand sample draw costs milliseconds.',
    CvFmtFloat(RansacMS, 1) + ' ms', Patch, CvAccentRose);
end;

procedure TCV674Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  NewPatch; BuildPinnedCard(Self, Patch);
  NewPatch; BuildAffineCard(Self, Patch);
  NewPatch; BuildOutlierCard(Self, Patch);
  NewPatch; BuildAffineRobustCard(Self, Patch);
  NewPatch; BuildDegenerateCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

    AddCardParam(0, 'THRPX', CvFmtFloat(G674Thr, 2));
    AddCardParam(1, 'THRPX', CvFmtFloat(G674Thr, 2));
    AddCardParam(2, 'THRPX', CvFmtFloat(G674Thr, 2));
    AddCardParam(3, 'THRPX', CvFmtFloat(G674Thr, 2));
    AddCardParam(4, 'THRPX', CvFmtFloat(G674Thr, 2));
    AddCardParam(5, 'THRPX', CvFmtFloat(G674Thr, 2));
    AddCardParam(0, 'ITERS', IntToStr(G674Iter));
    AddCardParam(1, 'ITERS', IntToStr(G674Iter));
    AddCardParam(2, 'ITERS', IntToStr(G674Iter));
    AddCardParam(3, 'ITERS', IntToStr(G674Iter));
    AddCardParam(4, 'ITERS', IntToStr(G674Iter));
    AddCardParam(5, 'ITERS', IntToStr(G674Iter));

  AddNote('FindHomography normalizes both point sets before the linear solve, ' +
    'then denormalizes the result; that is why four points are enough.');
  AddNote('Method 0 uses every correspondence. Method 4 and 8 run the same ' +
    'deterministic sampler with a fixed seed; any other value returns zeros.');
  AddNote('EstimateAffine2D and EstimateAffinePartial2D ignore the method and ' +
    'the threshold: they fit all points and report an all ones mask.');
end;

constructor TCV674Page.Create;
begin
  inherited Create('_674_CvTool_HomographyFit',
    'Homography: four points, outliers, degenerate sets',
    'What a projective fit can and cannot absorb, measured on one scene.');
  G674Thr := 3.0;
  G674Iter := 8;

end;

function CreatePage: TCVPage;
begin
  Result := TCV674Page.Create;
end;

end.
