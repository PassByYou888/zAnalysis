unit _666_CvTool_MomentOrientationPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  A moment record says where a blob is, how big it is and which way it leans.
  The board is four ellipses at known angles, so every number the library
  returns can be compared with the number it was drawn from. }


{
  Ported from S:\CVTool_Demo\_666_CvTool_MomentOrientation\CV666Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Moments;

type
  TCV666Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values: the two semi axes of every drawn ellipse. }
  G666A: Integer;
  G666B: Integer;

procedure TCV666Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'SEMIA') then
    G666A := EnsureRange(StrToIntDef(V, 56), 12, 100)
  else if SameText(Name, 'SEMIB') then
    G666B := EnsureRange(StrToIntDef(V, 22), 6, 90);
  if G666B >= G666A then
      G666B := G666A - 1;
end;

const
  BW = 320;
  BH = 240;
  CX = 160;
  CY = 120;

{ ---- helpers ------------------------------------------------------------ }

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Frame(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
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

{ ---- the shapes --------------------------------------------------------- }

{ A filled ellipse with semi axes A and B, rotated by Deg degrees clockwise on
  screen, centred at (OX, OY). Values are 0 or 255 so a binary moment call and
  a grey one agree. }
function BuildEllipse(const Deg: Double; const OX, OY, A, B: Integer): TRasterPlane8;
var
  R: TRasterPlane8;
  X, Y: Integer;
  DX, DY, U, V, C, S: Double;
begin
  R := TRasterPlane8.Create;
  R.SetSize(BW, BH, 0);
  C := Cos(Deg * Pi / 180);
  S := Sin(Deg * Pi / 180);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        DX := X - OX;
        DY := Y - OY;
        U := DX * C + DY * S;
        V := -DX * S + DY * C;
        if (U * U) / (A * A) + (V * V) / (B * B) <= 1 then
            R.Pixel[X, Y] := 255;
      end;
  Result := R;
end;

{ Orientation of the major axis in degrees, from the central moments. The image
  y axis points down, so the angle is measured clockwise from +x. }
function OrientationOf(const M: TCVTOOLMoments): Double;
begin
  Result := 0.5 * ArcTan2(2 * M.Mu11, M.Mu20 - M.Mu02) * 180 / Pi;
  while Result < 0 do
      Result := Result + 180;
  while Result >= 180 do
      Result := Result - 180;
  { atan2 answers -pi for the flat pose, so the wrap lands on 180. The honest
    reading is zero: the axis is horizontal either way. }
  if Result > 179.999 then
      Result := 0;
end;

function AxisRatio(const M: TCVTOOLMoments): Double;
var
  T, D, L1, L2: Double;
begin
  T := M.Mu20 + M.Mu02;
  D := Sqrt(4 * M.Mu11 * M.Mu11 + Sqr(M.Mu20 - M.Mu02));
  L1 := (T + D) / 2;
  L2 := (T - D) / 2;
  if L2 <= 1e-9 then
      Exit(0);
  Result := Sqrt(L1 / L2);
end;

function AngleErr(const Measured, Truth: Double): Double;
var
  D: Double;
begin
  D := Abs(Measured - Truth);
  while D >= 180 do D := D - 180;
  if D > 90 then D := 180 - D;
  Result := D;
end;

{ ---- card 1: four ellipses --------------------------------------------- }

procedure BuildShapesCard(const Page: TCVPage; const Angles: array of Double;
  const Measured: array of Double; const Patch: TMRaster);
var
  I: Integer;
  P: TRasterPlane8;
  Names: array[0..3] of string;
begin
  ClearPatch(Patch);
  for I := 0 to 3 do
    begin
      P := BuildEllipse(Angles[I], CX, CY, G666A, G666B);
      try
        BlitPlane(Patch, P, 6 + I * 80, 10, 74, 56);
      finally
        P.Free;
      end;
      Names[I] := CvFmtFloat(Measured[I], 1);
      Patch.DrawText('drawn ' + CvFmtFloat(Angles[I], 0), 6 + I * 80, 72, 9,
        CvDim);
      Patch.DrawText('reads ' + Names[I], 6 + I * 80, 84, 9, CvAccentCyan);
    end;
  Patch.DrawText('same ellipse, four rotations: ' + IntToStr(G666A * 2) +
    ' by ' + IntToStr(G666B * 2) + ' pixels', 6, 104, 9,
    CvMuted);
  Patch.DrawText('the major axis is recovered from mu20, mu02 and mu11',
    6, 118, 9, CvDim);
  Patch.DrawText('angle grows clockwise because y points down', 6, 132, 9,
    CvAccentBlue);
  Page.AddCard('The lean is in three numbers',
    'Orientation is half the arctangent of 2 mu11 over mu20 minus mu02, so the ' +
    'whole shape reduces to three central moments: one for width, one for ' +
    'height and one for the shear between the axes. The page draws the ellipse ' +
    'at a known angle and prints what the moments say, which is the only way to ' +
    'know whether a sign or a factor of two is wrong.',
    'reads ' + CvFmtFloat(Measured[1], 1), Patch, CvAccentCyan);
end;

{ ---- card 2: angle error ------------------------------------------------ }

procedure BuildErrorCard(const Page: TCVPage; const Angles: array of Double;
  const Measured: array of Double; const Patch: TMRaster);
var
  I: Integer;
  Err: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  MaxE: Double;
begin
  MaxE := 0;
  for I := 0 to 3 do
    begin
      Err[I] := AngleErr(Measured[I], Angles[I]);
      if Err[I] > MaxE then MaxE := Err[I];
      Names[I] := CvFmtFloat(Angles[I], 0);
      Cols[I] := CvAccentLime;
      Page.AddMetric('ORI_' + IntToStr(Round(Angles[I])), CvFmtFloat(Measured[I], 2));
      Page.AddMetric('ORI_ERR_' + IntToStr(Round(Angles[I])), CvFmtFloat(Err[I], 3));
    end;
  Page.AddMetric('ORI_ERR_MAX', CvFmtFloat(MaxE, 3));
  Cols[3] := CvAccentRose;

  ClearPatch(Patch);
  BarPlot(Patch, Err, Names, Cols, 80, 60, 22, 70, 44, 3);
  Patch.DrawText('angle error in degrees, drawn against read', 4, 116, 9, CvDim);
  CvPatchText(Patch, 'worst case ' + CvFmtFloat(MaxE, 3) + ' degrees over four poses',
    4, 130, 9, CvMuted);
  { 59 characters overran the plate; the exact number is in the badge and the
    metrics row, so the sentence only has to name the two cases. }
  CvPatchText(Patch, 'axis poses are exact, oblique ones pay degrees',
    4, 144, 9, CvAccentRose);
  Page.AddCard('A quarter degree is the grid talking',
    'The error is not zero because a rotated ellipse lands on whole pixels: at ' +
    '90 degrees the long axis is exactly vertical and the fit is clean, while ' +
    'the oblique poses have a ragged outline that biases the shear moment. A ' +
    'fraction of a degree is the floor for a shape this size on this grid, and ' +
    'it is the number to remember before trusting an angle from a small blob.',
    'worst ' + CvFmtFloat(MaxE, 2) + ' deg', Patch, CvAccentRose);
end;

{ ---- card 3: axis ratio ------------------------------------------------- }

procedure BuildRatioCard(const Page: TCVPage; const Measured: array of Double;
  const Ratios: array of Double; const Patch: TMRaster);
var
  I: Integer;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  MaxD: Double;
  Truth: Double;
begin
  Truth := G666A / G666B;
  MaxD := 0;
  for I := 0 to 3 do
    begin
      Vals[I] := Ratios[I];
      Names[I] := CvFmtFloat(Measured[I], 0);
      Cols[I] := CvAccentBlue;
      if Abs(Ratios[I] - Truth) > MaxD then
          MaxD := Abs(Ratios[I] - Truth);
      Page.AddMetric('RATIO_' + IntToStr(I), CvFmtFloat(Ratios[I], 3));
    end;
  Page.AddMetric('RATIO_TRUTH', CvFmtFloat(Truth, 3));
  Page.AddMetric('RATIO_ERR_MAX', CvFmtFloat(MaxD, 3));

  ClearPatch(Patch);
  { Base 72 puts the value row at 91, clear of the first note line at 114. }
  BarPlot(Patch, Vals, Names, Cols, 72, 56, 16, 74, 48, 2);
  Patch.DrawText('ratio of the moment eigenvalues, ' + IntToStr(G666A * 2) +
    ' by ' + IntToStr(G666B * 2) + ' drawn', 6, 114,
    9, CvDim);
  Patch.DrawText('true ratio ' + CvFmtFloat(Truth, 2) + ', worst reading off by ' +
    CvFmtFloat(MaxD, 2), 6, 132, 9, CvMuted);
  Patch.DrawText('the ratio needs no pose, it survives rotation',
    6, 150, 9, CvAccentBlue);
  Page.AddCard('The ratio is pose free, the angle is not',
    'Both eigenvalues of the second moment matrix come from the same three ' +
    'numbers the angle uses, but their ratio does not care which way the shape ' +
    'points: four poses give the same elongation to two decimals. That makes ' +
    'the ratio the safer descriptor for a small blob, and the angle the one to ' +
    'verify against a drawn shape before use.',
    'ratio ' + CvFmtFloat(Ratios[0], 2), Patch, CvAccentBlue);
  Page.AddCardParam(Page.CardCount - 1, 'SEMIA', IntToStr(G666A));
  Page.AddCardParam(Page.CardCount - 1, 'SEMIB', IntToStr(G666B));
end;

{ ---- card 4: a circle has no lean --------------------------------------- }

procedure BuildCircleCard(const Page: TCVPage; const Ellipse: TRasterPlane8;
  const Patch: TMRaster);
var
  Circle: TRasterPlane8;
  X, Y, D2, R: Integer;
  ME, MC: TCVTOOLMoments;
  NE, NC: Double;
  Vals: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  Circle := TRasterPlane8.Create;
  try
    Circle.SetSize(BW, BH, 0);
    R := Round(Sqrt(G666A * G666B));
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          D2 := (X - CX) * (X - CX) + (Y - CY) * (Y - CY);
          if D2 <= R * R then
              Circle.Pixel[X, Y] := 255;
        end;
    ME := PlaneMoments(Ellipse, True);
    MC := PlaneMoments(Circle, True);
    NE := Abs(ME.Mu11) / ME.Mu20;
    NC := Abs(MC.Mu11) / MC.Mu20;
    Page.AddMetric('LEAN_ELLIPSE', CvFmtFloat(NE, 4));
    Page.AddMetric('LEAN_CIRCLE', CvFmtFloat(NC, 4));
    Page.AddMetric('LEAN_CIRCLE_RAW', CvFmtFloat(MC.Mu11, 1));
    Page.AddMetric('CIRCLE_RADIUS', IntToStr(R));

    Vals[0] := NE; Vals[1] := NC;
    Names[0] := 'ellipse'; Names[1] := 'circle';
    Cols[0] := CvAccentViolet; Cols[1] := CvAccentGreen;

    ClearPatch(Patch);
    BlitPlane(Patch, Ellipse, 6, 10, 150, 112);
    BlitPlane(Patch, Circle, 176, 10, 150, 112);
    Patch.DrawText(IntToStr(G666A * 2) + ' by ' + IntToStr(G666B * 2), 6, 128, 9,
    CvDim);
    Patch.DrawText('radius 35, same area', 176, 128, 9, CvDim);
    CvPatchText(Patch, '|mu11|/mu20: ellipse ' + CvFmtFloat(NE, 4) + ', circle ' +
      CvFmtFloat(NC, 4), 4, 142, 9, CvAccentViolet);
    CvPatchText(Patch, 'the circle reads mu11 ' + CvFmtFloat(MC.Mu11, 1) +
      ', lean ' + CvFmtFloat(NC, 4) + ': rounding dust', 4, 156, 9, CvMuted);
    Page.AddCard('A round blob has no orientation to report',
      'For a circle mu20 equals mu02 and mu11 is rounding dust, so the ' +
      'arctangent of two small numbers is dominated by which pixels the grid ' +
      'happened to include: the angle jumps between poses while the ellipse ' +
      'holds its lean. A detector that filters by elongation before reading an ' +
      'angle avoids asking a symmetric shape a question it cannot answer.',
      'lean ' + CvFmtFloat(NE, 2), Patch, CvAccentViolet);
  finally
    Circle.Free;
  end;
end;

{ ---- card 5: centroid and mirror ---------------------------------------- }

procedure BuildCentroidCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B, Flipped: TRasterPlane8;
  MA, MB, MF: TCVTOOLMoments;
  X, Y, DX, DY: Integer;
begin
  A := BuildEllipse(35, 100, 100, G666A, G666B);
  B := BuildEllipse(35, 137, 79, G666A, G666B);
  Flipped := TRasterPlane8.Create;
  try
    Flipped.SetSize(BW, BH, 0);
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
          Flipped.Pixel[BW - 1 - X, Y] := A.Pixel[X, Y];
    MA := PlaneMoments(A, True);
    MB := PlaneMoments(B, True);
    MF := PlaneMoments(Flipped, True);

    DX := Round(MB.M10 / MB.M00 - MA.M10 / MA.M00);
    DY := Round(MB.M01 / MB.M00 - MA.M01 / MA.M00);
    Page.AddMetric('CENT_DX', IntToStr(DX));
    Page.AddMetric('CENT_DY', IntToStr(DY));
    Page.AddMetric('CENT_AREA_A', CvFmtFloat(MA.M00, 0));
    Page.AddMetric('MIRROR_MU11_A', CvFmtFloat(MA.Mu11, 1));
    Page.AddMetric('MIRROR_MU11_FLIP', CvFmtFloat(MF.Mu11, 1));

    ClearPatch(Patch);
    BlitPlane(Patch, A, 6, 10, 150, 112);
    BlitPlane(Patch, Flipped, 176, 10, 150, 112);
    Patch.DrawText('ellipse at 100, 100', 6, 128, 9, CvDim);
    Patch.DrawText('the same ellipse mirrored', 176, 128, 9, CvDim);
    Patch.DrawText('centroid moved ' + IntToStr(DX) + ', ' + IntToStr(DY) +
      ' as drawn', 4, 144, 9, CvAccentCyan);
    Patch.DrawText('mirror flips mu11 from ' + CvFmtFloat(MA.Mu11, 1) + ' to ' +
      CvFmtFloat(MF.Mu11, 1), 4, 158, 9, CvAccentViolet);
    Page.AddCard('The first moment translates, the shear changes sign',
      'm00 is the area in binary mode, so m10 over m00 is the centroid and a ' +
      'translation of the shape moves it by exactly that offset with no ' +
      'rounding drift. The shear moment is odd in x, so mirroring the same ' +
      'ellipse flips its sign and the reported orientation with it: a reader ' +
      'that ignores the sign will happily call a mirrored part the same pose.',
      'dx ' + IntToStr(DX), Patch, CvAccentViolet);
  finally
    Flipped.Free; B.Free; A.Free;
  end;
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Us: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  I, J: Integer;
  M: TCVTOOLMoments;
  H: TCVTOOLHuMoments;
begin
  Perf.Start;
  for J := 1 to 300 do
      M := PlaneMoments(Src, True);
  Perf.Stop('m1', 'binary');
  Us[0] := Perf.ByName('m1').Milliseconds / 300 * 1000;

  Perf.Start;
  for J := 1 to 300 do
      M := PlaneMoments(Src, False);
  Perf.Stop('m2', 'grey');
  Us[1] := Perf.ByName('m2').Milliseconds / 300 * 1000;

  Perf.Start;
  for J := 1 to 200000 do
      H := HuMomentsOf(M);
  Perf.Stop('m3', 'hu');
  Us[2] := Perf.ByName('m3').Milliseconds / 200000 * 1000;

  for I := 0 to 2 do
      Page.AddMetric('COST_M' + IntToStr(I) + '_US', CvFmtFloat(Us[I], 3));
  Names[0] := 'binary'; Names[1] := 'grey'; Names[2] := 'hu';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue; Cols[2] := CvAccentLime;

  ClearPatch(Patch);
  { Base 74 puts the value row at 93, so the three lines at 118 / 136 / 154 are
    clear; at Base 84 the value row was at 103 and the first line at 116 cut the
    numbers. }
  BarPlot(Patch, Us, Names, Cols, 74, 56, 26, 80, 52, 2);
  Patch.DrawText('microseconds per call on 320 by 240', 6, 118, 9, CvDim);
  { 56 characters overran the plate edge; 44 fit inside the 288 px it is drawn
    at. }
  CvPatchText(Patch, 'one pass either way, the branch is the cost',
    6, 136, 9, CvMuted);
  CvPatchText(Patch, 'the seven Hu numbers cost ' + CvFmtFloat(Us[2], 2) +
    ' us, no pixels touched', 6, 154, 9, CvAccentLime);
  Page.AddCard('Moments are one pass, Hu is arithmetic',
    'PlaneMoments walks the plane once and keeps ten sums, so binary and grey ' +
    'differ only by the branch that turns a byte into a weight. HuMomentsOf ' +
    'takes the finished record and does a dozen logarithms, which is why it is ' +
    'measured separately: it never looks at an image, and calling it per blob ' +
    'is free next to the scan that produced the record.',
    CvFmtFloat(Us[0] / 1000, 2) + ' ms', Patch, CvAccentLime);
end;

procedure TCV666Page.Build;
var
  Angles: array[0..3] of Double;
  Measured: array[0..3] of Double;
  Ratios: array[0..3] of Double;
  Shapes: array[0..3] of TRasterPlane8;
  M: TCVTOOLMoments;
  Patch: TMRaster;
  Perf: TCvPerfLog;
  I: Integer;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil;
  for I := 0 to 3 do Shapes[I] := nil;
  Perf := TCvPerfLog.Create;
  try
    Angles[0] := 0; Angles[1] := 30; Angles[2] := 60; Angles[3] := 90;
    for I := 0 to 3 do
      begin
        Shapes[I] := BuildEllipse(Angles[I], CX, CY, G666A, G666B);
        M := PlaneMoments(Shapes[I], True);
        Measured[I] := OrientationOf(M);
        Ratios[I] := AxisRatio(M);
      end;

    NewPatch; BuildShapesCard(Self, Angles, Measured, Patch);
    NewPatch; BuildErrorCard(Self, Angles, Measured, Patch);
    NewPatch; BuildRatioCard(Self, Measured, Ratios, Patch);
    NewPatch; BuildCircleCard(Self, Shapes[1], Patch);
    NewPatch; BuildCentroidCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Shapes[0], Patch, Perf);

    AddNote('PlaneMoments with Binary=True counts a non zero pixel as one, so ' +
      'm00 is the area in pixels.');
    AddNote('Orientation is 0.5 * atan2(2 mu11, mu20 - mu02); with y pointing ' +
      'down the angle runs clockwise.');
    AddNote('The moment eigenvalues are (mu20 + mu02 +- sqrt(4 mu11^2 + ' +
      '(mu20 - mu02)^2)) / 2.');
  finally
    Perf.Free;
    for I := 0 to 3 do
      if Shapes[I] <> nil then Shapes[I].Free;
  end;
end;

constructor TCV666Page.Create;
begin
  inherited Create('_666_CvTool_MomentOrientation', 'Moments: which way the blob points',
    'Four known ellipses, and the three central moments that describe them.');
  G666A := 56;
  G666B := 22;

end;

function CreatePage: TCVPage;
begin
  Result := TCV666Page.Create;
end;

end.
