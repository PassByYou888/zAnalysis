unit _650_CvTool_MorphShapesPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Morphology is one primitive - a stamp - with three dials: the shape of the
  stamp, its size, and how many times it is pressed. The page reads the dials
  off a synthetic board of stroke widths, so every bar has a clear meaning:
  erosion removes anything thinner than the stamp. }


{
  Ported from S:\CVTool_Demo\_650_CvTool_MorphShapes\CV650Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Morph;

type
  TCV650Page = class(TCVPage)
  private
    FSizeMax: Integer;
    FIterMax: Integer;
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
  { Live values the card helpers read. }
  G650SizeMax: Integer;
  G650IterMax: Integer;
  { Span of the stamp card. Odd only, because a cross needs a centre cell. }
  G650StampW: Integer = 5;

procedure TCV650Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'STAMPW') then
    begin
      G650StampW := EnsureRange(StrToIntDef(V, 5), 3, 13);
      if not Odd(G650StampW) then Inc(G650StampW);
    end
  else if SameText(Name, 'SIZEMAX') then
    begin
      FSizeMax := EnsureRange(StrToIntDef(V, 15), 7, 31);
      G650SizeMax := FSizeMax;
    end
  else if SameText(Name, 'ITERMAX') then
    begin
      FIterMax := EnsureRange(StrToIntDef(V, 3), 1, 8);
      G650IterMax := FIterMax;
    end;
end;

const
  BoardW = 320;
  BoardH = 240;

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

function InkPercent(const Bin: TRasterPlane8): Double;
var
  X, Y, N, Total: Integer;
begin
  N := 0; Total := 0;
  for Y := 0 to Bin.Height - 1 do
    for X := 0 to Bin.Width - 1 do
      begin
        if Bin.Pixel[X, Y] <> 0 then
            Inc(N);
        Inc(Total);
      end;
  if Total > 0 then
      Result := N * 100 / Total
  else
      Result := 0;
end;

{ Ink of Src that Ref lost, and ink Ref has that Src lacks. }
procedure DiffCounts(const Src, Ref: TRasterPlane8;
  out Lost, Gained: Integer);
var
  X, Y: Integer;
  A, B: Boolean;
begin
  Lost := 0; Gained := 0;
  if (Src.Width <> Ref.Width) or (Src.Height <> Ref.Height) then
      Exit;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        A := Src.Pixel[X, Y] <> 0;
        B := Ref.Pixel[X, Y] <> 0;
        if A and not B then
            Inc(Lost);
        if B and not A then
            Inc(Gained);
      end;
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1, Y1: Integer;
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
      Y1 := Base - HH;
      for Y := Y1 to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ One zoomed view of the element's mask, cell by cell. }
procedure DrawElement(const Dst: TMRaster; const Elem: TCVTOOLStructElement;
  const X0, Y0, Cell: Integer; const Ink: TRColor);
var
  Pen: TCvPen;
  X, Y: Integer;
begin
  Pen := TCvPen.Create(Dst);
  try
    for Y := 0 to Elem.Height - 1 do
      for X := 0 to Elem.Width - 1 do
        begin
          Dst.Pixel[X0 + X * Cell, Y0 + Y * Cell] := CvBorder;
          if Elem.Mask[Y * Elem.Width + X] <> 0 then
              Pen.Disc(X0 + X * Cell + Cell div 2, Y0 + Y * Cell + Cell div 2,
                Cell div 2 - 2, Ink)
          else
              Pen.Disc(X0 + X * Cell + Cell div 2, Y0 + Y * Cell + Cell div 2,
                Cell div 2 - 2, CvPanel);
        end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ ---- the board ---------------------------------------------------------- }

{ A ladder of horizontal bars, one per stroke width, then specks and three
  45 degree hairlines. It is built as a mask directly: 255 is ink. }
procedure BuildBoard(const P: TRasterPlane8);
var
  Thick: array[0..6] of Integer;
  RowY: array[0..6] of Integer;
  X, Y, I, K: Integer;

  procedure Bar(const X0, X1, Y0, Thick: Integer);
  var
    A, B: Integer;
  begin
    for B := Y0 to Y0 + Thick - 1 do
      for A := X0 to X1 - 1 do
          P.Pixel[A, B] := 255;
  end;

begin
  P.SetSize(BoardW, BoardH, 0);
  Thick[0] := 2; Thick[1] := 4; Thick[2] := 6; Thick[3] := 8;
  Thick[4] := 12; Thick[5] := 18; Thick[6] := 26;
  RowY[0] := 8; RowY[1] := 16; RowY[2] := 26; RowY[3] := 38;
  RowY[4] := 52; RowY[5] := 70; RowY[6] := 94;
  for I := 0 to 6 do
      Bar(10, 310 - I * 4, RowY[I], Thick[I]);

  { Pinholes inside the widest bar, one pixel wide. }
  for I := 0 to 5 do
    for K := 0 to 1 do
        P.Pixel[72 + I * 34, 104 + K] := 0;
  for I := 0 to 5 do
      P.Pixel[72 + I * 34, 116] := 0;

  { Isolated one pixel specks. }
  for I := 0 to 15 do
      P.Pixel[14 + I * 19, 128] := 255;

  { Three 45 degree hairlines, each three pixels thick on the vertical axis. }
  for I := 0 to 2 do
    for X := 12 to 120 do
      for K := -1 to 1 do
        begin
          Y := 232 - X + I * 12;
          if (Y >= 132) and (Y < BoardH) and (X < BoardW) then
              P.Pixel[X, Y + K] := 255;
        end;
end;

{ ---- card 1: the stamp -------------------------------------------------- }

procedure BuildStampCard(const Page: TCVPage; const Patch: TMRaster;
  const Mask: TRasterPlane8);
var
  R, C, E: TCVTOOLStructElement;
  Rc, Cc, Ec: Integer;
begin
  R := StructElement(ssRect, G650StampW, G650StampW, -1, -1);
  C := StructElement(ssCross, G650StampW, G650StampW, -1, -1);
  E := StructElement(ssEllipse, G650StampW, G650StampW, -1, -1);
  Rc := StructElementMemberCount(R);
  Cc := StructElementMemberCount(C);
  Ec := StructElementMemberCount(E);
  Page.AddMetric('ELEM_RECT', CvFmtInt(Rc));
  Page.AddMetric('ELEM_CROSS', CvFmtInt(Cc));
  Page.AddMetric('ELEM_ELLIPSE', CvFmtInt(Ec));
  Page.AddMetric('BOARD_INK', CvFmtFloat(InkPercent(Mask), 1));

  ClearPatch(Patch);
  DrawElement(Patch, R, 40, 8, 15, CvAccentBlue);
  DrawElement(Patch, C, 140, 8, 15, CvAccentGreen);
  DrawElement(Patch, E, 240, 8, 15, CvAccentViolet);
  Patch.DrawText('rect ' + CvFmtInt(Rc), 40, 98, 9, CvMuted);
  Patch.DrawText('cross ' + CvFmtInt(Cc), 140, 98, 9, CvMuted);
  Patch.DrawText('ellipse ' + CvFmtInt(Ec), 240, 98, 9, CvMuted);
  Patch.DrawText(IntToStr(G650StampW) + ' x ' + IntToStr(G650StampW) +
    ' stamps, one bit per cell', 40, 116, 9, CvDim);
  Patch.DrawText('erode = min under the stamp, dilate = max', 40, 130, 9,
    CvAccentCyan);
  Page.AddCard('A structuring element is a stamp',
    IntToStr(G650StampW) + ' x ' + IntToStr(G650StampW) + ' span: the shape ' +
    'only decides which neighbours take part, ' + CvFmtInt(Rc) + ' cells in the ' +
    'box, ' + CvFmtInt(Cc) + ' in a cross, ' + CvFmtInt(Ec) + ' in a disc. ' +
    'Erosion takes the smallest value under the stamp, dilation the largest.',
    CvFmtInt(Rc) + '/' + CvFmtInt(Cc) + '/' + CvFmtInt(Ec) + ' cells', Patch,
    CvAccentBlue);
end;

{ ---- card 2: shape ------------------------------------------------------ }

procedure BuildShapeCard(const Page: TCVPage; const Mask: TRasterPlane8;
  const Patch: TMRaster);
var
  Elems: array[0..2] of TCVTOOLStructElement;
  Ink: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TRasterPlane8;
  I: Integer;
begin
  Elems[0] := StructElement(ssRect, 5, 5, -1, -1);
  Elems[1] := StructElement(ssCross, 5, 5, -1, -1);
  Elems[2] := StructElement(ssEllipse, 5, 5, -1, -1);
  Names[0] := 'rect'; Names[1] := 'cross'; Names[2] := 'ellipse';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentViolet;
  for I := 0 to 2 do
    begin
      D := ErodePlane(Mask, Elems[I], 1, bmConstant);
      Ink[I] := InkPercent(D);
      D.Free;
      Page.AddMetric('SHAPE' + IntToStr(I) + '_INK', CvFmtFloat(Ink[I], 2));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ink, Names, Cols, 82, 58, 46, 92, 58, 2);
  Patch.DrawText('ink left after one erosion with each shape', 4, 126, 9, CvDim);
  Patch.DrawText('same 5 x 5 span, three neighbour sets', 4, 140, 9, CvAccentCyan);
  Page.AddCard('Shape only shows on diagonals',
    'All three stamps span 5 x 5 and every bar on the board is axis aligned, ' +
    'so the three ink figures sit within a fraction of a point of each other. ' +
    'The spread comes from the hairlines: a cross reaches further along the axes, ' +
    'a disc keeps the diagonals.',
    CvFmtFloat(Ink[1] - Ink[0], 2) + ' pt spread', Patch, CvAccentGreen);
end;

{ ---- card 3: size ------------------------------------------------------- }

procedure BuildSizeCard(const Page: TCVPage; const Mask: TRasterPlane8;
  const Patch: TMRaster);
var
  Sizes: array[0..3] of Integer;
  Ink: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  D: TRasterPlane8;
  Elem: TCVTOOLStructElement;
  I: Integer;
begin
  Sizes[0] := 3; Sizes[1] := 5; Sizes[2] := 9; Sizes[3] := G650SizeMax;
  Cols[0] := CvAccentLime; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;
  for I := 0 to 3 do
    begin
      Elem := StructElement(ssRect, Sizes[I], Sizes[I], -1, -1);
      D := ErodePlane(Mask, Elem, 1, bmConstant);
      Ink[I] := InkPercent(D);
      D.Free;
      Names[I] := IntToStr(Sizes[I]);
      Page.AddMetric('SIZE' + IntToStr(Sizes[I]) + '_INK', CvFmtFloat(Ink[I], 2));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ink, Names, Cols, 82, 58, 26, 82, 58, 2);
  Patch.DrawText('ink left after one erosion, square side 3 / 5 / 9 / ' +
    IntToStr(Sizes[3]), 4, 126, 9, CvDim);
  Patch.DrawText('the board is a ladder of stroke widths', 4, 140, 9, CvAccentCyan);
  Page.AddCard('Size is a stroke width filter',
    'A square of side k keeps only strokes at least k pixels thick, so the ' +
    'bars fall in steps as the ladder loses its thin rungs. Size is the cheap ' +
    'dial: one pass, one tap count.',
    CvFmtFloat(Ink[0], 2) + '% at 3', Patch, CvAccent);
end;

{ ---- card 4: iteration ------------------------------------------------- }

procedure BuildIterCard(const Page: TCVPage; const Mask: TRasterPlane8;
  const Patch: TMRaster);
var
  Steps: array[0..3] of Integer;
  Ink: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  D: TRasterPlane8;
  Elem: TCVTOOLStructElement;
  I: Integer;
begin
  Steps[0] := 0; Steps[1] := 1; Steps[2] := 2; Steps[3] := G650IterMax;
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;
  Elem := StructElement(ssRect, 3, 3, -1, -1);
  for I := 0 to 3 do
    begin
      D := ErodePlane(Mask, Elem, Steps[I], bmConstant);
      Ink[I] := InkPercent(D);
      D.Free;
      Names[I] := IntToStr(Steps[I]);
      Page.AddMetric('ITER' + IntToStr(Steps[I]) + '_INK', CvFmtFloat(Ink[I], 2));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ink, Names, Cols, 82, 58, 26, 82, 58, 2);
  Patch.DrawText('ink left after 0 / 1 / 2 / 3 presses of a 3 x 3 square', 4, 126, 9,
    CvDim);
  Patch.DrawText('iteration 0 is the identity; each press costs one pass', 4, 140,
    9, CvAccentCyan);
  Page.AddCard('Iteration repeats the same stamp',
    'A box is separable, so pressing a 3 x 3 square three times lands on the ' +
    'same result as one 7 x 7 square; a cross pressed twice becomes a diamond, ' +
    'not a bigger cross. Iteration grows the shape honestly rather than ' +
    'pretending a larger stamp was used.',
    CvFmtFloat(Ink[0], 2) + '% -> ' + CvFmtFloat(Ink[3], 2) + '%', Patch,
    CvAccentRose);
end;

{ ---- card 5: open and close --------------------------------------------- }

procedure BuildOpenCloseCard(const Page: TCVPage; const Mask: TRasterPlane8;
  const Patch: TMRaster);
var
  Op, Cl: TRasterPlane8;
  Lost, Gained, OpenLost, CloseFilled: Integer;
  Elem: TCVTOOLStructElement;
begin
  Elem := StructElement(ssRect, 3, 3, -1, -1);
  Op := MorphologyExPlane(Mask, moOpen, Elem, 1, bmConstant);
  Cl := MorphologyExPlane(Mask, moClose, Elem, 1, bmConstant);
  try
    DiffCounts(Mask, Op, Lost, Gained);
    Page.AddMetric('OPEN_INK', CvFmtFloat(InkPercent(Op), 2));
    OpenLost := Lost;
    Page.AddMetric('OPEN_LOST', CvFmtInt(Lost));
    DiffCounts(Mask, Cl, Lost, Gained);
    Page.AddMetric('CLOSE_INK', CvFmtFloat(InkPercent(Cl), 2));
    CloseFilled := Gained;
    Page.AddMetric('CLOSE_FILLED', CvFmtInt(Gained));

    ClearPatch(Patch);
    BlitPlane(Patch, Mask, 8, 6, 100, 75);
    BlitPlane(Patch, Op, 118, 6, 100, 75);
    BlitPlane(Patch, Cl, 228, 6, 100, 75);
    Patch.DrawText('ink', 8, 86, 9, CvMuted);
    Patch.DrawText('open 3 x 3', 118, 86, 9, CvMuted);
    Patch.DrawText('close 3 x 3', 228, 86, 9, CvMuted);
    Patch.DrawText('open drops specks, close fills pinholes', 8, 104, 9, CvDim);
    Patch.DrawText('lost ' + CvFmtInt(OpenLost) + ' px, filled ' +
      CvFmtInt(CloseFilled) + ' px', 8, 118, 9, CvAccentCyan);
    Page.AddCard('Open drops specks, close fills pinholes',
      'Open is erode then dilate: a pixel survives only where the whole stamp ' +
      'fits, so isolated specks go. Close is dilate then erode: it fills holes ' +
      'smaller than the stamp. Both keep the stroke widths of the fat bars.',
      'open ' + CvFmtFloat(InkPercent(Op), 2) + '%', Patch, CvAccentCyan);
  finally
    Cl.Free;
    Op.Free;
  end;
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Mask: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TRasterPlane8;
  R5, C5: TCVTOOLStructElement;
  I, J: Integer;
begin
  R5 := StructElement(ssRect, 5, 5, -1, -1);
  C5 := StructElement(ssCross, 5, 5, -1, -1);
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  Names[0] := 'rect5'; Names[1] := 'cross5'; Names[2] := 'open5';

  Perf.Start;
  for J := 1 to 5 do
    begin
      D := ErodePlane(Mask, R5, 1, bmConstant);
      D.Free;
    end;
  Perf.Stop('cost_rect5', 'erode');
  Ms[0] := Perf.ByName('cost_rect5').Milliseconds / 5;

  Perf.Start;
  for J := 1 to 5 do
    begin
      D := ErodePlane(Mask, C5, 1, bmConstant);
      D.Free;
    end;
  Perf.Stop('cost_cross5', 'erode');
  Ms[1] := Perf.ByName('cost_cross5').Milliseconds / 5;

  Perf.Start;
  for J := 1 to 5 do
    begin
      D := MorphologyExPlane(Mask, moOpen, R5, 1, bmConstant);
      D.Free;
    end;
  Perf.Stop('cost_open5', 'two passes');
  Ms[2] := Perf.ByName('cost_open5').Milliseconds / 5;

  for I := 0 to 2 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 46, 92, 58, 2);
  Patch.DrawText('ms per call, five calls averaged, on 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('open is two passes, so it pays twice', 4, 140, 9, CvAccentCyan);
  Page.AddCard('Cost follows the tap count',
    'A 5 x 5 box visits 25 taps per pixel, a cross visits 9, so the cross is ' +
    'cheaper per pass. Open and close are two passes by construction; size and ' +
    'iteration multiply the passes, never the tap count.',
    CvFmtFloat(Ms[2], 2) + ' ms open', Patch, CvAccentRose);
end;

procedure TCV650Page.Build;
var
  Patch: TMRaster;
  Mask: TRasterPlane8;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Perf := TCvPerfLog.Create;
  Mask := nil;
  try
    Mask := TRasterPlane8.Create;
    BuildBoard(Mask);

    NewPatch; BuildStampCard(Self, Patch, Mask);
    NewPatch; BuildShapeCard(Self, Mask, Patch);
    NewPatch; BuildSizeCard(Self, Mask, Patch);
    NewPatch; BuildIterCard(Self, Mask, Patch);
    NewPatch; BuildOpenCloseCard(Self, Mask, Patch);
    NewPatch; BuildCostCard(Self, Mask, Patch, Perf);

    AddNote('ErodePlane / DilatePlane / MorphologyExPlane take a TCVTOOLStructElement, an iteration count and a border mode.');
    AddNote('StructElement(Shape, Width, Height, AnchorX, AnchorY): a negative anchor centres the element.');
    AddNote('The board is synthetic: seven bars of width 2 / 4 / 6 / 8 / 12 / 18 / 26 px, six pinholes, sixteen specks and three hairlines.');
  finally
    Perf.Free;
    if Mask <> nil then Mask.Free;
  end;
    AddCardParam(0, 'STAMPW', IntToStr(G650StampW));
    AddCardParam(1, 'STAMPW', IntToStr(G650StampW));
    AddCardParam(4, 'STAMPW', IntToStr(G650StampW));
    AddCardParam(5, 'STAMPW', IntToStr(G650StampW));
    AddCardParam(2, 'SIZEMAX', IntToStr(G650SizeMax));
    AddCardParam(3, 'ITERMAX', IntToStr(G650IterMax));

end;

constructor TCV650Page.Create;
begin
  inherited Create('_650_CvTool_MorphShapes', 'Morphology: shape, size, iteration',
    'One stamp, three dials, read off a ladder of stroke widths.');
  FSizeMax := 15;
  FIterMax := 3;
  G650SizeMax := 15;
  G650IterMax := 3;
end;

function CreatePage: TCVPage;
begin
  Result := TCV650Page.Create;
end;

end.
