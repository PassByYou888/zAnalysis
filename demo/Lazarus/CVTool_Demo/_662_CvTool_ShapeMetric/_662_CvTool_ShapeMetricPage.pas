unit _662_CvTool_ShapeMetricPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  MatchShapes compares two contours through their seven Hu invariants. This
  page measures what that number is worth: it is blind to scale, rotation and
  translation, the three methods do not always agree, I3 takes a maximum
  instead of a sum, and I3 is not symmetric in its two arguments. }


{
  Ported from S:\CVTool_Demo\_662_CvTool_ShapeMetric\CV662Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Contours,
  Z.MemoryRaster.CVTOOL.Moments,
  Z.MemoryRaster.CVTOOL.MatchShapes;

type
  TCV662Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values: the odd test angle and the tilt of the second shape. }
  G662Odd: Integer;
  G662BRot: Integer;

procedure TCV662Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ODDDEG') then
    G662Odd := EnsureRange(StrToIntDef(V, 33), 5, 85)
  else if SameText(Name, 'BROT') then
    G662BRot := EnsureRange(StrToIntDef(V, 0), 0, 90);
end;

const
  { Transform centre, kept on a lattice point so a quarter turn and an integer
    scale map every vertex exactly; a fractional centre would round them. }
  CX0 = 100.0;
  CY0 = 90.0;
  SW = 200;
  SH = 180;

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

{ ---- polygons ----------------------------------------------------------- }

procedure AddP(var C: TCVTOOLContour; const X, Y: Integer);
begin
  SetLength(C, Length(C) + 1);
  C[High(C)] := Point(X, Y);
end;

function Square: TCVTOOLContour;
begin
  Result := nil;
  AddP(Result, 60, 46); AddP(Result, 140, 46);
  AddP(Result, 140, 126); AddP(Result, 60, 126);
end;

function WideRect: TCVTOOLContour;
begin
  Result := nil;
  AddP(Result, 40, 66); AddP(Result, 160, 66);
  AddP(Result, 160, 121); AddP(Result, 40, 121);
end;

function Triangle: TCVTOOLContour;
begin
  Result := nil;
  AddP(Result, 100, 38); AddP(Result, 158, 138); AddP(Result, 42, 138);
end;

function Star: TCVTOOLContour;
var
  I: Integer;
  A, R: Double;
begin
  Result := nil;
  for I := 0 to 15 do
    begin
      A := I * Pi / 8 - Pi / 2;
      if (I mod 2) = 0 then R := 60 else R := 26;
      AddP(Result, Round(100 + R * Cos(A)), Round(90 + R * Sin(A)));
    end;
end;

function Circle: TCVTOOLContour;
var
  I: Integer;
  A: Double;
begin
  Result := nil;
  for I := 0 to 47 do
    begin
      A := I * 2 * Pi / 48;
      AddP(Result, Round(100 + 55 * Cos(A)), Round(90 + 55 * Sin(A)));
    end;
end;

{ An L, deliberately not symmetric, so mirroring it changes the shape. }
function LShape: TCVTOOLContour;
begin
  Result := nil;
  AddP(Result, 55, 35); AddP(Result, 95, 35); AddP(Result, 95, 105);
  AddP(Result, 145, 105); AddP(Result, 145, 145); AddP(Result, 55, 145);
end;

{ Similarity transforms, the three things a shape descriptor has to ignore. }
function Scaled(const C: TCVTOOLContour; const K: Double): TCVTOOLContour;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(C));
  for I := 0 to High(C) do
      Result[I] := Point(Round(CX0 + (C[I].X - CX0) * K),
        Round(CY0 + (C[I].Y - CY0) * K));
end;

function Rotated(const C: TCVTOOLContour; const Deg: Double): TCVTOOLContour;
var
  I: Integer;
  DX, DY, CA, SA: Double;
begin
  CA := Cos(Deg * Pi / 180);
  SA := Sin(Deg * Pi / 180);
  Result := nil;
  SetLength(Result, Length(C));
  for I := 0 to High(C) do
    begin
      DX := C[I].X - CX0;
      DY := C[I].Y - CY0;
      Result[I] := Point(Round(CX0 + DX * CA - DY * SA),
        Round(CY0 + DX * SA + DY * CA));
    end;
end;

function Shifted(const C: TCVTOOLContour; const DX, DY: Integer): TCVTOOLContour;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(C));
  for I := 0 to High(C) do
      Result[I] := Point(C[I].X + DX, C[I].Y + DY);
end;

function Mirrored(const C: TCVTOOLContour): TCVTOOLContour;
var
  I, MaxX: Integer;
begin
  MaxX := 0;
  for I := 0 to High(C) do
    if C[I].X > MaxX then
        MaxX := C[I].X;
  Result := nil;
  SetLength(Result, Length(C));
  for I := 0 to High(C) do
      Result[I] := Point(MaxX - C[I].X, C[I].Y);
end;

function Inside(const C: TCVTOOLContour; const X, Y: Double): Boolean;
var
  I, J: Integer;
  XI, YI, XJ, YJ: Double;
begin
  Result := False;
  J := High(C);
  for I := 0 to High(C) do
    begin
      XI := C[I].X; YI := C[I].Y;
      XJ := C[J].X; YJ := C[J].Y;
      if ((YI > Y) <> (YJ > Y)) and
         (X < (XJ - XI) * (Y - YI) / (YJ - YI) + XI) then
          Result := not Result;
      J := I;
    end;
end;

function RasterOf(const C: TCVTOOLContour): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(SW, SH, 0);
  for Y := 0 to SH - 1 do
    for X := 0 to SW - 1 do
      if Inside(C, X + 0.5, Y + 0.5) then
          Result.Pixel[X, Y] := 220;
end;

{ Two shapes side by side, filled, on one patch. }
procedure ShowPair(const Patch: TMRaster; const A, B: TCVTOOLContour;
  const NameA, NameB: string);
var
  P: TRasterPlane8;
begin
  ClearPatch(Patch);
  P := RasterOf(A);
  try
    BlitPlane(Patch, P, 6, 10, 150, 112);
  finally
    P.Free;
  end;
  P := RasterOf(B);
  try
    BlitPlane(Patch, P, 176, 10, 150, 112);
  finally
    P.Free;
  end;
  Patch.DrawText(NameA, 6, 128, 9, CvMuted);
  Patch.DrawText(NameB, 176, 128, 9, CvMuted);
end;

{ ---- card 1: two shapes and the first method ---------------------------- }

procedure BuildPairCard(const Page: TCVPage; const A, B: TCVTOOLContour;
  const Patch: TMRaster);
var
  D1, D2, D3: Double;
begin
  D1 := MatchShapes(A, B, smmI1);
  D2 := MatchShapes(A, B, smmI2);
  D3 := MatchShapes(A, B, smmI3);
  Page.AddMetric('PAIR_I1', CvFmtFloat(D1, 4));
  Page.AddMetric('PAIR_I2', CvFmtFloat(D2, 4));
  Page.AddMetric('PAIR_I3', CvFmtFloat(D3, 4));
  ShowPair(Patch, A, B, 'square, 4 vertices', 'triangle, 3 vertices');
  Patch.DrawText('I1 ' + CvFmtFloat(D1, 3) + '   I2 ' + CvFmtFloat(D2, 3) +
    '   I3 ' + CvFmtFloat(D3, 3), 6, 144, 9, CvAccentRose);
  Page.AddCard('Two shapes, three numbers',
    'MatchShapes reduces each contour to seven Hu moments and compares them ' +
    'with one of three formulas. All three are zero for identical shapes and ' +
    'all three grow as the shapes differ, but they are not the same number: ' +
    'I1 works on the reciprocal of the log moment, I2 on the log itself, and ' +
    'I3 on a relative difference. This card fixes the pair the rest of the ' +
    'page measures against.',
    'I1 ' + CvFmtFloat(D1, 3), Patch, CvAccentRose);
end;

{ ---- card 2: scale, rotation, translation are free ---------------------- }

procedure BuildInvarianceCard(const Page: TCVPage; const Base: TCVTOOLContour;
  const Patch: TMRaster);
var
  C1, C2, C3: TCVTOOLContour;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Worst: Double;
begin
  C1 := Scaled(Base, 2.0);
  C2 := Rotated(Base, 90);
  C3 := Rotated(Base, G662Odd);
  Vals[0] := MatchShapes(Base, Base, smmI1);
  Vals[1] := MatchShapes(Base, C1, smmI1);
  Vals[2] := MatchShapes(Base, C2, smmI1);
  Vals[3] := MatchShapes(Base, C3, smmI1);
  C3 := nil; C2 := nil; C1 := nil;
  Names[0] := 'self'; Names[1] := 'x2'; Names[2] := '90 deg';
  Names[3] := IntToStr(G662Odd) + ' deg';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentGreen; Cols[2] := CvAccentGreen;
  Cols[3] := CvAccentRose;
  Worst := Max(Vals[0], Max(Vals[1], Vals[2]));

  Page.AddMetric('INV_SELF', CvFmtFloat(Vals[0], 6));
  Page.AddMetric('INV_SCALE', CvFmtFloat(Vals[1], 6));
  Page.AddMetric('INV_ROTATE', CvFmtFloat(Vals[2], 6));
  Page.AddMetric('INV_ODD_ANGLE', CvFmtFloat(Vals[3], 6));
  Page.AddMetric('INV_WORST', CvFmtFloat(Worst, 6));

  ClearPatch(Patch);
  BarPlot(Patch, Vals, Names, Cols, 78, 56, 26, 72, 40, 4);
  Patch.DrawText('I1 against the same L shape, transformed', 4, 120, 9, CvDim);
  Patch.DrawText('exact transforms vanish, an odd angle only rounds', 4, 134, 9,
    CvMuted);
  Patch.DrawText('worst exact ' + CvFmtFloat(Worst, 6) + ', odd angle ' +
    CvFmtFloat(Vals[3], 6), 4, 148, 9, CvAccentGreen);
  Page.AddCard('Scale, rotation and translation are free',
    'Hu moments come from normalised central moments, so scale cancels in the ' +
    'normalisation and a rotation only turns the axes. Doubling the L and ' +
    'quarter turning it about a lattice point map every vertex exactly and the ' +
    'distance stays at zero to the last digit. An odd angle cannot be exact: ' +
    'the vertices land on rounded pixels, so the polygon itself shifts and the ' +
    'residual is the rounding, not the descriptor.',
    'exact ' + CvFmtFloat(Worst, 6) + ', odd ' + CvFmtFloat(Vals[3], 4), Patch,
    CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'ODDDEG', IntToStr(G662Odd));
end;

{ ---- card 3: the three methods rank differently ------------------------- }

procedure BuildMethodCard(const Page: TCVPage; const Sq, Tr, Re, St: TCVTOOLContour;
  const Patch: TMRaster);
var
  Vals: array[0..8] of Double;
  Names: array[0..8] of string;
  Cols: array[0..8] of TRColor;
  I: Integer;

  procedure Put(const Idx: Integer; const A, B: TCVTOOLContour;
    const Method: TCVTOOLShapeMatchMethod);
  begin
    Vals[Idx] := MatchShapes(A, B, Method);
  end;

begin
  Put(0, Sq, Tr, smmI1); Put(1, Sq, Re, smmI1); Put(2, Sq, St, smmI1);
  Put(3, Sq, Tr, smmI2); Put(4, Sq, Re, smmI2); Put(5, Sq, St, smmI2);
  Put(6, Sq, Tr, smmI3); Put(7, Sq, Re, smmI3); Put(8, Sq, St, smmI3);
  for I := 0 to 8 do
    begin
      Names[I] := '';
      if I < 3 then
          Cols[I] := CvAccentRose
      else if I < 6 then
          Cols[I] := CvAccentBlue
      else
          Cols[I] := CvAccentViolet;
    end;
  Names[0] := 'tri';
  Names[3] := 'rect';
  Names[6] := 'star';

  Page.AddMetric('M_I1_TRI', CvFmtFloat(Vals[0], 3));
  Page.AddMetric('M_I1_RECT', CvFmtFloat(Vals[1], 3));
  Page.AddMetric('M_I1_STAR', CvFmtFloat(Vals[2], 3));
  Page.AddMetric('M_I2_TRI', CvFmtFloat(Vals[3], 3));
  Page.AddMetric('M_I2_RECT', CvFmtFloat(Vals[4], 3));
  Page.AddMetric('M_I2_STAR', CvFmtFloat(Vals[5], 3));
  Page.AddMetric('M_I3_TRI', CvFmtFloat(Vals[6], 3));
  Page.AddMetric('M_I3_RECT', CvFmtFloat(Vals[7], 3));
  Page.AddMetric('M_I3_STAR', CvFmtFloat(Vals[8], 3));

  ClearPatch(Patch);
  BarPlot(Patch, Vals, Names, Cols, 78, 52, 8, 35, 16, 2);
  Patch.DrawText('square against triangle, wide rect, star', 4, 116, 9, CvDim);
  Patch.DrawText('rose I1, blue I2, violet I3, three pairs each', 4, 130, 9,
    CvMuted);
  Patch.DrawText('the methods do not agree on the ordering', 4, 144, 9,
    CvAccentViolet);
  Page.AddCard('The three methods do not rank alike',
    'The same seven moments are folded into a number in three different ways, ' +
    'so the nine bars here are three orderings of the same three pairs. I1 ' +
    'amplifies moments near one, I2 keeps the log scale, and I3 normalises by ' +
    'the first shape. Picking a method is picking a ranking, not just a unit, ' +
    'and a threshold tuned on one will not transfer to another.',
    'I3 rect ' + CvFmtFloat(Vals[7], 2), Patch, CvAccentViolet);
end;

{ ---- card 4: I3 takes a maximum, not a sum ------------------------------ }

procedure BuildMaxCard(const Page: TCVPage; const A, B: TCVTOOLContour;
  const Patch: TMRaster);
var
  HA, HB: TCVTOOLHuMoments;
  Terms: array[0..6] of Double;
  Names: array[0..6] of string;
  Cols: array[0..6] of TRColor;
  I, BestI: Integer;
  Best, Sum, D3: Double;
  MA, MB: Double;
begin
  HA := HuMomentsOf(ContourMoments(A));
  { The second shape is tilted by the knob; every vertex lands on a rounded
    lattice point, so I3 is expected to sit still and only the rounding shows. }
  HB := HuMomentsOf(ContourMoments(Rotated(B, G662BRot)));
  Best := 0; BestI := 0; Sum := 0;
  for I := 0 to 6 do
    begin
      { The library folds each invariant into m = sign(h) * log10|h| and only
        uses a moment when both sides clear its epsilon. Reproduce that here,
        otherwise the bars and the returned value are built from different
        numbers. }
      if (Abs(HA[I]) > 1e-5) and (Abs(HB[I]) > 1e-5) then
        begin
          MA := Sign(HA[I]) * Log10(Abs(HA[I]));
          MB := Sign(HB[I]) * Log10(Abs(HB[I]));
          Terms[I] := Abs((MA - MB) / MA);
          Sum := Sum + Terms[I];
          if Terms[I] > Best then
            begin
              Best := Terms[I];
              BestI := I;
            end;
        end
      else
          Terms[I] := 0;
      Names[I] := 'h' + IntToStr(I + 1);
      Cols[I] := CvAccentViolet;
    end;
  Cols[BestI] := CvAccentRose;
  D3 := MatchShapes(A, B, smmI3);

  Page.AddMetric('MAX_I3', CvFmtFloat(D3, 6));
  Page.AddMetric('MAX_TERM', CvFmtFloat(Best, 6));
  Page.AddMetric('MAX_TERM_INDEX', IntToStr(BestI + 1));
  Page.AddMetric('MAX_SUM', CvFmtFloat(Sum, 6));
  Page.AddMetric('MAX_GAP', CvFmtFloat(Abs(D3 - Best), 9));

  ClearPatch(Patch);
  BarPlot(Patch, Terms, Names, Cols, 78, 56, 14, 46, 26, 3);
  Patch.DrawText('relative difference of each of the seven invariants', 4, 120,
    9, CvDim);
  Patch.DrawText('I3 returns the tallest bar, not their total', 4, 134, 9,
    CvMuted);
  Patch.DrawText('sum ' + CvFmtFloat(Sum, 4) + '   max ' + CvFmtFloat(Best, 4) +
    '   I3 ' + CvFmtFloat(D3, 4), 4, 148, 9, CvAccentRose);
  Page.AddCard('I3 keeps the largest term, not the total',
    'The I3 branch divides each moment difference by the first shape moment ' +
    'and keeps whichever term is largest, so a pair that differs wildly in one ' +
    'invariant and barely in the other six scores the same as a pair that ' +
    'differs by that amount in all seven. The bars are the seven terms and the ' +
    'returned value sits on top of the tallest, not at their sum.',
    'gap ' + CvFmtFloat(Abs(D3 - Best), 9), Patch, CvAccentRose);
  Page.AddCardParam(Page.CardCount - 1, 'BROT', IntToStr(G662BRot));
end;

{ ---- card 5: I3 is not symmetric --------------------------------------- }

procedure BuildAsymCard(const Page: TCVPage; const A, B: TCVTOOLContour;
  const Patch: TMRaster);
var
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  AB1, BA1, AB3, BA3: Double;
begin
  AB1 := MatchShapes(A, B, smmI1);
  BA1 := MatchShapes(B, A, smmI1);
  AB3 := MatchShapes(A, B, smmI3);
  BA3 := MatchShapes(B, A, smmI3);
  Vals[0] := AB1; Vals[1] := BA1; Vals[2] := AB3; Vals[3] := BA3;
  Names[0] := 'I1 A,B'; Names[1] := 'I1 B,A'; Names[2] := 'I3 A,B';
  Names[3] := 'I3 B,A';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentBlue;
  Cols[2] := CvAccentRose; Cols[3] := CvAccentRose;

  Page.AddMetric('ASYM_I1_AB', CvFmtFloat(AB1, 6));
  Page.AddMetric('ASYM_I1_BA', CvFmtFloat(BA1, 6));
  Page.AddMetric('ASYM_I3_AB', CvFmtFloat(AB3, 6));
  Page.AddMetric('ASYM_I3_BA', CvFmtFloat(BA3, 6));
  Page.AddMetric('ASYM_DIFF_I1', CvFmtFloat(Abs(AB1 - BA1), 9));
  Page.AddMetric('ASYM_DIFF_I3', CvFmtFloat(Abs(AB3 - BA3), 6));

  ClearPatch(Patch);
  BarPlot(Patch, Vals, Names, Cols, 78, 52, 16, 78, 46, 3);
  Patch.DrawText('same pair, arguments swapped', 4, 116, 9, CvDim);
  { 55 characters ran off the plate; the shape is named in the card text. }
  Patch.DrawText('I1 is blind to the order, I3 divides by the first', 4,
    130, 9, CvMuted);
  Patch.DrawText('I3 differs by ' + CvFmtFloat(Abs(AB3 - BA3), 3), 4, 144, 9,
    CvAccentRose);
  Page.AddCard('I3 changes when you swap the arguments',
    'I1 takes the difference of two reciprocals and I2 the difference of two ' +
    'logs, so both are symmetric: swapping the shapes gives the same number. ' +
    'I3 divides by the first shape moment instead, so the two directions are ' +
    'different numbers. A matcher that stores a distance matrix therefore has ' +
    'to keep the query on the left hand side.',
    'I1 gap ' + CvFmtFloat(Abs(AB1 - BA1), 9), Patch, CvAccentRose);
end;

{ ---- card 6: cost ------------------------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const A, B: TCVTOOLContour;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  M: TCVTOOLMoments;
  D: Double;
  I, J: Integer;
begin
  Names[0] := 'moments'; Names[1] := 'match I1'; Names[2] := 'match I3';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen; Cols[2] := CvAccentViolet;

  M := ContourMoments(A);
  Perf.Start;
  for J := 1 to 20000 do
      M := ContourMoments(A);
  Perf.Stop('cost_mom', '16 vertices');
  Ms[0] := Perf.ByName('cost_mom').Milliseconds / 20000 * 1000;

  Perf.Start;
  for J := 1 to 20000 do
      D := MatchShapes(A, B, smmI1);
  Perf.Stop('cost_i1', 'two moment sets');
  Ms[1] := Perf.ByName('cost_i1').Milliseconds / 20000 * 1000;

  Perf.Start;
  for J := 1 to 20000 do
      D := MatchShapes(A, B, smmI3);
  Perf.Stop('cost_i3', 'seven divides');
  Ms[2] := Perf.ByName('cost_i3').Milliseconds / 20000 * 1000;

  for I := 0 to 2 do
      Page.AddMetric('COST_C' + IntToStr(I) + '_US', CvFmtFloat(Ms[I], 3));
  Page.AddMetric('COST_M00', CvFmtFloat(M.M00, 1));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 78, 52, 30, 90, 56, 3);
  Patch.DrawText('microseconds per call, two thousand calls averaged', 4, 116,
    9, CvDim);
  Patch.DrawText('a handful of logarithms, not a search', 4,
    130, 9, CvMuted);
  Patch.DrawText('moments ' + CvFmtFloat(Ms[0], 2) + ' us, match ' +
    CvFmtFloat(Ms[1], 2) + ' us', 4, 144, 9, CvAccentCyan);
  Page.AddCard('The comparison costs nothing next to the trace',
    'Moments walk the vertices once and the match reduces seven numbers, so ' +
    'both run in microseconds. Whatever budget a shape matcher has, it is ' +
    'spent finding and simplifying the contour, never in this function. That ' +
    'is also why the cost of a database search is the number of stored ' +
    'contours, not the size of each one.',
    CvFmtFloat(Ms[1], 1) + ' us per match', Patch, CvAccentCyan);
end;

procedure TCV662Page.Build;
var
  Sq, Tr, Re, St, Ci, L: TCVTOOLContour;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil;
  Sq := Square; Tr := Triangle; Re := WideRect; St := Star; Ci := Circle;
  L := LShape;
  Perf := TCvPerfLog.Create;
  try
    NewPatch; BuildPairCard(Self, Sq, Tr, Patch);
    NewPatch; BuildInvarianceCard(Self, L, Patch);
    NewPatch; BuildMethodCard(Self, Sq, Tr, Re, St, Patch);
    NewPatch; BuildMaxCard(Self, L, Tr, Patch);
    NewPatch; BuildAsymCard(Self, Sq, St, Patch);
    NewPatch; BuildCostCard(Self, Sq, St, Patch, Perf);

    AddNote('MatchShapes returns DblMax when only one of the two contours has a non-zero moment, so a degenerate contour is detectable but not raised.');
    AddNote('Contour vertices are compared as a polygon, not as a raster; the picture only exists to show which shape is which.');
    AddNote('The mask raster used for the pictures is filled by an even-odd test, so it is a pure illustration and never feeds the numbers.');
  finally
    Perf.Free;
    L := nil; Ci := nil; St := nil; Re := nil; Tr := nil; Sq := nil;
  end;
end;

constructor TCV662Page.Create;
begin
  inherited Create('_662_CvTool_ShapeMetric', 'MatchShapes: what it ignores',
    'Hu moments see shape, not size, pose or position.');
  G662Odd := 33;
  G662BRot := 0;
end;

function CreatePage: TCVPage;
begin
  Result := TCV662Page.Create;
end;

end.
