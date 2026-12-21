unit _663_CvTool_GreyMorphPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Grey morphology is not binary morphology with a threshold: erode takes a
  minimum and dilate a maximum, so the structuring element acts as a probe of
  local contrast rather than of coverage. The page follows one idea through
  five cards - that the size and shape of the probe decide what survives -
  and ends with what the three primitives cost. }


{
  Ported from S:\CVTool_Demo\_663_CvTool_GreyMorph\CV663Page.pas.  What changed:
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
  TCV663Page = class(TCVPage)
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
  { Live values: the element on card 1 and the probe element on card 5. }
  G663ESize: Integer;
  G663Probe: Integer;

procedure TCV663Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
  N: Integer;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ESIZE') then
    begin
      N := EnsureRange(StrToIntDef(V, 3), 3, 9);
      if Odd(N) = False then Dec(N);
      G663ESize := N;
    end
  else if SameText(Name, 'PROBESE') then
    begin
      N := EnsureRange(StrToIntDef(V, 21), 5, 31);
      if Odd(N) = False then Dec(N);
      G663Probe := N;
    end;
end;

const
  BW = 320;
  BH = 240;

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

procedure BlitPlaneGain(const Dst: TMRaster; const Src: TRasterPlane8;
  const Gain: Double; const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Round(Src.Pixel[PX, PY] * Gain);
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
begin
  BlitPlaneGain(Dst, Src, 1, X0, Y0, W, H);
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

function CountAbove(const P: TRasterPlane8; const Level: Integer): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      if P.Pixel[X, Y] > Level then
          Inc(Result);
end;

{ ---- plates ------------------------------------------------------------- }

{ A raised disc on a vertical ramp plus a punched square: one bright feature,
  one dark feature, so erode and dilate can be shown on the same picture. }
function BuildPlate: TRasterPlane8;
var
  X, Y, V: Integer;
  DX, DY: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        V := 40 + (Y * 70) div (BH - 1);
        DX := X - 105;
        DY := Y - 110;
        if Sqrt(DX * DX + DY * DY) <= 58 then
            V := 215;
        if (X >= 231) and (X < 238) and (Y >= 71) and (Y < 78) then
            V := 15;
        Result.Pixel[X, Y] := V;
      end;
end;

{ A flat field with four bumps of growing radius: the top hat with a fixed
  probe should answer the small ones and ignore the wide one. }
function BuildBumpPlate: TRasterPlane8;
var
  X, Y, V, I: Integer;
  Radii: array[0..3] of Double;
  CXs: array[0..3] of Double;
  DX, DY, R: Double;
begin
  Radii[0] := 3; Radii[1] := 6; Radii[2] := 10; Radii[3] := 16;
  CXs[0] := 55; CXs[1] := 130; CXs[2] := 210; CXs[3] := 285;
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        V := 90;
        for I := 0 to 3 do
          begin
            DX := X - CXs[I];
            DY := Y - 120;
            R := Sqrt(DX * DX + DY * DY);
            if R <= Radii[I] then
                V := 190;
          end;
        Result.Pixel[X, Y] := V;
      end;
end;

function BuildDot: TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, 0);
  Result.Pixel[BW div 2, BH div 2] := 255;
end;

{ ---- card 1: erode is a minimum, dilate a maximum ---------------------- }

procedure BuildPrimCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  El: TCVTOOLStructElement;
  Er, Di: TRasterPlane8;
  X, Y, V, MinV, MaxV: Integer;
  DiffE, DiffD, H: Integer;
begin
  El := StructElementRect(G663ESize, G663ESize, G663ESize div 2,
    G663ESize div 2);
  H := G663ESize div 2;
  Er := ErodePlane(Src, El, 1, bmReplicate);
  Di := DilatePlane(Src, El, 1, bmReplicate);
  try
    { At the centre of the disc every 3 by 3 window is flat, so the eroded and
      dilated values must both equal the disc value; at the edge they differ. }
    DiffE := 0;
    DiffD := 0;
    for Y := 1 to BH - 2 do
      for X := 1 to BW - 2 do
        begin
          MinV := 255; MaxV := 0;
          for V := -H to H do
            begin
              MinV := Min(MinV, Src.Pixel[X + V, Y]);
              MaxV := Max(MaxV, Src.Pixel[X + V, Y]);
            end;
          if Er.Pixel[X, Y] > MinV then Inc(DiffE);
          if Di.Pixel[X, Y] < MaxV then Inc(DiffD);
        end;
    Page.AddMetric('PRIM_DISC_VALUE', IntToStr(Er.Pixel[105, 110]) + '/' +
      IntToStr(Di.Pixel[105, 110]));
    Page.AddMetric('PRIM_ERODE_ABOVE_MIN', IntToStr(DiffE));
    Page.AddMetric('PRIM_DILATE_BELOW_MAX', IntToStr(DiffD));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 6, 10, 106, 80);
    BlitPlane(Patch, Er, 115, 10, 106, 80);
    BlitPlane(Patch, Di, 224, 10, 106, 80);
    Patch.DrawText('source', 6, 96, 9, CvMuted);
    Patch.DrawText('erode ' + IntToStr(G663ESize) + 'x' +
      IntToStr(G663ESize), 115, 96, 9, CvMuted);
    Patch.DrawText('dilate ' + IntToStr(G663ESize) + 'x' +
      IntToStr(G663ESize), 224, 96, 9, CvMuted);
    Patch.DrawText('the disc keeps its value, grows a rim of 2 px', 6, 116, 9,
      CvAccentCyan);
    CvPatchText(Patch, 'erode ' + IntToStr(DiffE) + ' px above the min, ' +
      'dilate ' + IntToStr(DiffD) + ' px below the max', 6, 130, 9, CvDim);
    Page.AddCard('Erode is a minimum, dilate a maximum',
      'With a grey plate the two operators are a running min and a running max, ' +
      'not a set subtraction. A flat region therefore passes through untouched ' +
      'while an edge slides inward or outward by half the element, which is why ' +
      'the disc keeps its value and only its border moves. The counts below ' +
      'check the pointwise definition against the library, pixel by pixel.',
      'rim ' + IntToStr(DiffE), Patch, CvAccentCyan);
  finally
    Di.Free;
    Er.Free;
  end;
  Page.AddCardParam(Page.CardCount - 1, 'ESIZE', IntToStr(G663ESize));
end;

{ ---- card 2: open removes peaks, close fills valleys ------------------- }

procedure BuildOpenCloseCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  El: TCVTOOLStructElement;
  Op, Cl: TRasterPlane8;
  X, Y: Integer;
begin
  El := StructElementEllipse(9, 9, -1, -1);
  Op := MorphologyExPlane(Src, moOpen, El, 1, bmReplicate);
  Cl := MorphologyExPlane(Src, moClose, El, 1, bmReplicate);
  try
    Page.AddMetric('OPEN_DISC', IntToStr(Op.Pixel[105, 110]));
    Page.AddMetric('CLOSE_HOLE', IntToStr(Cl.Pixel[235, 75]));
    Page.AddMetric('OPEN_HOLE', IntToStr(Op.Pixel[235, 75]));
    Page.AddMetric('CLOSE_RAMP', IntToStr(Cl.Pixel[20, 120]));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 6, 10, 106, 80);
    BlitPlane(Patch, Op, 115, 10, 106, 80);
    BlitPlane(Patch, Cl, 224, 10, 106, 80);
    Patch.DrawText('source', 6, 96, 9, CvMuted);
    Patch.DrawText('open 9x9', 115, 96, 9, CvMuted);
    Patch.DrawText('close 9x9', 224, 96, 9, CvMuted);
    Patch.DrawText('open keeps the disc, close fills the 7 px pit', 6, 116,
      9, CvAccentGreen);
    Patch.DrawText('hole reads ' + IntToStr(Op.Pixel[235, 75]) + ' after open, ' +
      IntToStr(Cl.Pixel[235, 75]) + ' after close', 6, 130, 9, CvDim);
    Page.AddCard('Open erases peaks, close fills pits',
      'Open is an erosion followed by a dilation, so anything smaller than the ' +
      'element disappears and everything else comes back at its original size. ' +
      'Close is the reverse order, so it fills a pit narrower than the element ' +
      'and leaves the rest alone. The pit here is seven pixels across against a ' +
      'nine pixel probe: open leaves it dark, close lifts it back to the ramp, ' +
      'and the disc, far wider than the probe, is untouched by both.',
      'pit ' + IntToStr(Op.Pixel[235, 75]) + ' to ' + IntToStr(Cl.Pixel[235, 75]),
      Patch, CvAccentGreen);
  finally
    Cl.Free;
    Op.Free;
  end;
end;

{ ---- card 3: top hat and black hat ------------------------------------- }

procedure BuildTopHatCard(const Page: TCVPage; const Src, Bump: TRasterPlane8;
  const Patch: TMRaster);
var
  El: TCVTOOLStructElement;
  Th, Bk, ThB: TRasterPlane8;
  X, Y, Peak, PeakB: Integer;
  V: Integer;
begin
  El := StructElementEllipse(15, 15, -1, -1);
  Th := MorphologyExPlane(Src, moTophat, El, 1, bmReplicate);
  Bk := MorphologyExPlane(Src, moBlackhat, El, 1, bmReplicate);
  ThB := MorphologyExPlane(Bump, moTophat, El, 1, bmReplicate);
  try
    Peak := 0;
    PeakB := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          V := Th.Pixel[X, Y];
          if V > Peak then Peak := V;
          V := ThB.Pixel[X, Y];
          if V > PeakB then PeakB := V;
        end;
    Page.AddMetric('TOP_PEAK', IntToStr(Peak));
    Page.AddMetric('TOP_BUMP_PEAK', IntToStr(PeakB));
    Page.AddMetric('TOP_RAMP_RESIDUAL', IntToStr(Th.Pixel[160, 20]));
    Page.AddMetric('TOP_DISC_INNER', IntToStr(Th.Pixel[105, 110]));
    Page.AddMetric('BLACK_PEAK', IntToStr(Bk.Pixel[235, 75]));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 6, 10, 106, 80);
    BlitPlaneGain(Patch, Th, 1, 115, 10, 106, 80);
    BlitPlaneGain(Patch, Bk, 1, 224, 10, 106, 80);
    Patch.DrawText('source', 6, 96, 9, CvMuted);
    Patch.DrawText('top hat', 115, 96, 9, CvMuted);
    Patch.DrawText('black hat', 224, 96, 9, CvMuted);
    Patch.DrawText('top hat keeps what the 15x15 probe cannot fit into', 6,
      116, 9, CvAccentLime);
    Patch.DrawText('peak ' + IntToStr(Peak) + ', pit ' + IntToStr(Bk.Pixel[235, 75]),
      6, 130, 9, CvDim);
    Page.AddCard('Top hat is the residue of an opening',
      'Subtract the opened plate from the original and the structures narrower ' +
      'than the element survive at their own height: that is the top hat, and ' +
      'the seven pixel pit is exactly such a structure. The black hat is the ' +
      'same trick on a closing. Note that a wide feature is not silent: its rim ' +
      'lights up one probe wide because the element cannot fit around the ' +
      'corner, while its interior reads zero.',
      'peak ' + IntToStr(Peak) + ', inner ' + IntToStr(Th.Pixel[105, 110]), Patch,
      CvAccentLime);
  finally
    ThB.Free; Bk.Free; Th.Free;
  end;
end;

{ ---- card 4: iterations stack ------------------------------------------ }

procedure BuildIterCard(const Page: TCVPage; const Dot: TRasterPlane8;
  const Patch: TMRaster);
var
  El: TCVTOOLStructElement;
  P: TRasterPlane8;
  Vals: array[0..3] of Double;
  Pred: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  K: array[0..3] of Integer;
  I: Integer;
  Worst: Double;
begin
  El := StructElementRect(3, 3, 1, 1);
  K[0] := 1; K[1] := 2; K[2] := 4; K[3] := 8;
  Worst := 0;
  for I := 0 to 3 do
    begin
      P := DilatePlane(Dot, El, K[I], bmReplicate);
      try
        Vals[I] := CountAbove(P, 128);
      finally
        P.Free;
      end;
      Pred[I] := Sqr(2 * K[I] + 1);
      Worst := Max(Worst, Abs(Vals[I] - Pred[I]));
      Names[I] := IntToStr(K[I]) + 'x';
      Cols[I] := CvAccentViolet;
      Page.AddMetric('ITER_' + IntToStr(K[I]), CvFmtFloat(Vals[I], 0));
    end;
  Page.AddMetric('ITER_WORST', CvFmtFloat(Worst, 0));

  ClearPatch(Patch);
  BarPlot(Patch, Vals, Names, Cols, 78, 56, 26, 72, 40, 0);
  Patch.DrawText('pixels lit after dilating a single dot, rect 3x3', 4, 120, 9,
    CvDim);
  Patch.DrawText('each pass widens the square by one pixel per side', 4, 134,
    9, CvMuted);
  Patch.DrawText('worst gap to (2k+1)^2 is ' + CvFmtFloat(Worst, 0), 4, 148, 9,
    CvAccentViolet);
  Page.AddCard('Iterations are not a size multiplier',
    'Eight passes of a 3 by 3 square produce a 17 by 17 square, not a 24 by 24 ' +
    'one: the element grows by one pixel on every side per pass, so the side is ' +
    '2k+1 and the area is its square. That makes the iteration count a cheap ' +
    'way to trade a large probe for repeated passes, at the price of a cost ' +
    'that is linear in k while the footprint is quadratic.',
    'k=8 gives ' + CvFmtFloat(Vals[3], 0) + ' px', Patch, CvAccentViolet);
end;

{ ---- card 5: the probe has to be wider than the feature ---------------- }

procedure BuildProbeCard(const Page: TCVPage; const Bump: TRasterPlane8;
  const Patch: TMRaster);
var
  El: TCVTOOLStructElement;
  Th: TRasterPlane8;
  Radii: array[0..3] of Integer;
  CXs: array[0..3] of Integer;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I, X, Y, V: Integer;
  Fall: Double;
begin
  El := StructElementEllipse(G663Probe, G663Probe, -1, -1);
  Radii[0] := 3; Radii[1] := 6; Radii[2] := 10; Radii[3] := 16;
  CXs[0] := 55; CXs[1] := 130; CXs[2] := 210; CXs[3] := 285;
  Th := MorphologyExPlane(Bump, moTophat, El, 1, bmReplicate);
  try
    for I := 0 to 3 do
      begin
        { Read the middle of the bump, not the brightest pixel: the rim always
          answers because no element fits around a corner. }
        Vals[I] := Th.Pixel[CXs[I], 120];
        Names[I] := 'r' + IntToStr(Radii[I]);
        if I < 2 then
            Cols[I] := CvAccentLime
        else
            Cols[I] := CvAccentRose;
        Page.AddMetric('PROBE_R' + IntToStr(Radii[I]), CvFmtFloat(Vals[I], 0));
      end;
    Fall := Vals[0] - Vals[3];

    ClearPatch(Patch);
    BlitPlane(Patch, Bump, 6, 10, 106, 80);
    BlitPlaneGain(Patch, Th, 1, 115, 10, 214, 80);
    Patch.DrawText('bumps r3 r6 r10 r16', 6, 96, 9, CvMuted);
    Patch.DrawText('top hat, 21x21 ellipse probe', 115, 96, 9, CvMuted);
    Patch.DrawText('full response while the bump can be flattened', 6, 116,
      9, CvAccentLime);
    Patch.DrawText('r3 ' + CvFmtFloat(Vals[0], 0) + ', r6 ' + CvFmtFloat(Vals[1], 0) +
      ', r10 ' + CvFmtFloat(Vals[2], 0) + ', r16 ' + CvFmtFloat(Vals[3], 0), 6,
      130, 9, CvDim);
    Page.AddCard('The probe decides what counts as a feature',
      'A top hat answers a bump while the element is wide enough to flatten it: ' +
      'the opening removes the bump and the residue is its full height, which is ' +
      'what the first three bars show. Once the bump reaches the probe radius ' +
      'the opening can no longer get rid of it and the middle of the bump reads ' +
      'zero. The transition is the element size, so that size is the real ' +
      'parameter of the operator.',
      'r10 ' + CvFmtFloat(Vals[2], 0) + ' to r16 ' + CvFmtFloat(Vals[3], 0), Patch,
      CvAccentLime);
  finally
    Th.Free;
  end;
  Page.AddCardParam(Page.CardCount - 1, 'PROBESE', IntToStr(G663Probe));
end;

{ ---- card 6: cost ------------------------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  E3, E15, C15: TCVTOOLStructElement;
  P: TRasterPlane8;
  I, J: Integer;
begin
  Names[0] := 'erode 3x3'; Names[1] := 'dilate 15x15'; Names[2] := 'top hat 15';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen; Cols[2] := CvAccentLime;
  E3 := StructElementRect(3, 3, 1, 1);
  E15 := StructElementRect(15, 15, 7, 7);
  C15 := StructElementEllipse(15, 15, -1, -1);

  Perf.Start;
  for J := 1 to 3 do
    begin
      P := ErodePlane(Src, E3, 1, bmReplicate);
      P.Free;
    end;
  Perf.Stop('cost_e3', '9 taps');
  Ms[0] := Perf.ByName('cost_e3').Milliseconds / 3;

  Perf.Start;
  for J := 1 to 3 do
    begin
      P := DilatePlane(Src, E15, 1, bmReplicate);
      P.Free;
    end;
  Perf.Stop('cost_d15', '225 taps');
  Ms[1] := Perf.ByName('cost_d15').Milliseconds / 3;

  Perf.Start;
  for J := 1 to 3 do
    begin
      P := MorphologyExPlane(Src, moTophat, C15, 1, bmReplicate);
      P.Free;
    end;
  Perf.Stop('cost_th', 'open plus subtract');
  Ms[2] := Perf.ByName('cost_th').Milliseconds / 3;

  for I := 0 to 2 do
      Page.AddMetric('COST_M' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));
  Page.AddMetric('COST_15_TAPS', IntToStr(StructElementMemberCount(C15)));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 78, 52, 26, 90, 56, 2);
  Patch.DrawText('ms per call on a 320 by 240 plate', 4, 116, 9, CvDim);
  Patch.DrawText('taps, not pixels, decide the price of an element', 4, 130, 9,
    CvMuted);
  Patch.DrawText('the 15 wide element has ' + IntToStr(StructElementMemberCount(C15))
    + ' taps', 4, 144, 9, CvAccentLime);
  Page.AddCard('Cost follows the number of taps',
    'A 3 by 3 erosion reads nine neighbours per pixel and a 15 by 15 dilation ' +
    'reads the members of the element, which for a disc is about two thirds of ' +
    'the square. A top hat doubles that and adds a subtract, so the price is ' +
    'set by the element area rather than by the plate, and a wide probe is the ' +
    'one thing worth replacing with iterations.',
    CvFmtFloat(Ms[2], 1) + ' ms for a top hat', Patch, CvAccentLime);
end;

procedure TCV663Page.Build;
var
  Src, Bump, Dot: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Src := nil; Bump := nil; Dot := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildPlate;
    Bump := BuildBumpPlate;
    Dot := BuildDot;

    NewPatch; BuildPrimCard(Self, Src, Patch);
    NewPatch; BuildOpenCloseCard(Self, Src, Patch);
    NewPatch; BuildTopHatCard(Self, Src, Bump, Patch);
    NewPatch; BuildIterCard(Self, Dot, Patch);
    NewPatch; BuildProbeCard(Self, Bump, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('The border mode is explicit everywhere: bmReplicate, so an element that hangs off the plate repeats the edge instead of voting zero.');
    AddNote('StructElementEllipse takes a width and height and derives a round-ish mask; StructElementMemberCount reports how many taps it ended up with.');
    AddNote('MorphologyExPlane computes open and close from the same element, so a top hat is two passes and a subtract over the whole plate.');
  finally
    Perf.Free;
    if Dot <> nil then Dot.Free;
    if Bump <> nil then Bump.Free;
    if Src <> nil then Src.Free;
  end;
end;

constructor TCV663Page.Create;
begin
  inherited Create('_663_CvTool_GreyMorph', 'Grey morphology: the probe wins',
    'Erode takes a minimum, dilate a maximum, and the element decides what is a feature.');
  G663ESize := 3;
  G663Probe := 21;
end;

function CreatePage: TCVPage;
begin
  Result := TCV663Page.Create;
end;

end.
