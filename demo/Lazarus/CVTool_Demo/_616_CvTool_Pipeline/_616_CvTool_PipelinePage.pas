unit _616_CvTool_PipelinePage;

{
  _616 - one document pipeline, end to end, with a measured cost bar chart.

  Every earlier page in this suite shows a single unit. This one answers the
  question a user actually asks: what does a real chain cost, and does each
  stage hand the next stage something usable?

      grey  ->  Otsu  ->  open  ->  components  ->  text lines  ->  Canny

  Two things are deliberately visible on the page:

    - the text line boxes are built from the component rectangles, not from
      anything the library returns, so the grouping rule is stated in the
      caption and the reader can check it against the glyph boxes;
    - the Canny card draws those line boxes on top of the edge image. If the
      two disagreed the disagreement would be impossible to miss.

  One honest note about the family: Threshold exposes only adaptive thresholding
  (AdaptiveThresholdPlane), and Otsu lives inside the Barcode and QRCode units as
  a private helper. The page therefore computes the Otsu level itself, with the
  usual 256 bin histogram, and prints the level it picked.
}


{
  Ported from S:\CVTool_Demo\_616_CvTool_Pipeline\CV616Page.pas.  What changed:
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
  SysUtils, Classes, Math, Types, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Threshold,
  Z.MemoryRaster.CVTOOL.Morph,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.Canny,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  { One rectangle in pixel coordinates plus the pixel count behind it, so the
    area histogram can read the same array the boxes came from. }
  TCV616Box = record
    L, T, R, B, Area: Integer;
  end;

  TCV616BoxArray = array of TCV616Box;

  TCV616Page = class(TCVPage)
  private
    FMorphK: Integer;
    FMinGlyphArea: Integer;
    FMaxGlyphHeight: Integer;
    FOtsuOff: Integer;
    FCanLo: Integer;
    FCanHi: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  { Components below this pixel count are specks, not glyphs: one CJK stroke is
    already 40 to 120 px at this scan resolution. }
  MIN_GLYPH_AREA = 40;
  { A component taller than this is a rule, a stain or a border, never a glyph. }
  MAX_GLYPH_HEIGHT = 90;

constructor TCV616Page.Create;
begin
  FMorphK := 3;
  FMinGlyphArea := MIN_GLYPH_AREA;
  FMaxGlyphHeight := MAX_GLYPH_HEIGHT;
  FOtsuOff := 0;
  FCanLo := 40;
  FCanHi := 110;
  inherited Create('_616_CvTool_Pipeline', 'One pipeline, end to end',
    'Grey, Otsu, an open that has to be rejected, a close that is kept, connected components, a text line grouping built from those boxes, Canny checked against the same boxes, and the measured cost of every stage.');
end;
procedure TCV616Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
  K: Integer;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'KSIZE') then
    begin
      K := EnsureRange(StrToIntDef(V, 3), 3, 9);
      if (K mod 2) = 0 then
          Inc(K);
      FMorphK := K;
    end
  else if SameText(Name, 'MINAREA') then
      FMinGlyphArea := EnsureRange(StrToIntDef(V, MIN_GLYPH_AREA), 5, 400)
  else if SameText(Name, 'MAXH') then
      FMaxGlyphHeight := EnsureRange(StrToIntDef(V, MAX_GLYPH_HEIGHT), 10, 400)
  else if SameText(Name, 'OTSUOFF') then
      FOtsuOff := EnsureRange(StrToIntDef(V, 0), -80, 80)
  else if SameText(Name, 'CANLO') then
      FCanLo := EnsureRange(StrToIntDef(V, 40), 5, 200)
  else if SameText(Name, 'CANHI') then
      FCanHi := EnsureRange(StrToIntDef(V, 110), 20, 400);
end;

{ Otsu over a 256 bin histogram. The between class term is kept in Double because
  it reaches 10^10 on a full page and would overflow a 32 bit multiply. }
function OtsuLevel(const Src: TRasterPlane8): Integer;
var
  Hist: array [0 .. 255] of Int64;
  I, T, Best: Integer;
  Total, SumAll, W0, Sum0: Int64;
  Mu0, Mu1, Between, BestBetween: Double;
begin
  Result := 128;
  if (Src = nil) or Src.IsEmpty then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  for I := 0 to Src.Width * Src.Height - 1 do
      Inc(Hist[Src.Bits[I]]);
  Total := Src.Width * Src.Height;
  SumAll := 0;
  for T := 0 to 255 do
      SumAll := SumAll + Int64(T) * Hist[T];
  W0 := 0;
  Sum0 := 0;
  BestBetween := -1;
  Best := 128;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      if W0 = 0 then
          Continue;
      if W0 >= Total then
          Break;
      Sum0 := Sum0 + Int64(T) * Hist[T];
      Mu0 := Sum0 / W0;
      Mu1 := (SumAll - Sum0) / (Total - W0);
      { FPC note: on x86_64-win64 `Double(W0)` is a hard cast, not a value
        conversion, so it reinterprets the integer bits as a denormal and the
        product underflows to exactly zero at every level. That pinned the level
        at the first dark bin (68) and left the binarised page empty. Multiply in
        Int64 instead: W0 * (Total - W0) peaks near 2.2e11 here, well inside the
        64 bit range, and the assignment to Double does the conversion. }
      Between := W0 * (Total - W0);
      Between := Between * Sqr(Mu0 - Mu1);
      if Between > BestBetween then
        begin
          BestBetween := Between;
          Best := T;
        end;
    end;
  Result := Best;
end;

{ Foreground becomes 1 and background 0, the convention ConnectedComponentsPlane
  and the rest of the family expect. This page runs on a scanned document, so ink
  is everything DARKER than the level - the opposite of the bright-blob convention
  used by the blob detector, and the reason the polarity is spelled out here. }
function Binarize(const Src: TRasterPlane8; const Level: Integer): TRasterPlane8;
var
  X, Y: Integer;
  Line: PByte;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    begin
      Line := Src.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
        if Line[X] < Level then
            Result.Pixel[X, Y] := 1;
    end;
end;

function CountForeground(const Src: TRasterPlane8): Integer;
var
  I: Integer;
begin
  Result := 0;
  if Src = nil then
      Exit;
  for I := 0 to Src.Width * Src.Height - 1 do
      if Src.Bits[I] <> 0 then
          Inc(Result);
end;

{ A binary plane stores 1 for foreground, which would paint as almost black next
  to a real image. Display copy maps every non zero pixel to 255 so the mask can
  be inspected without lying about coverage. }
function BinaryToRaster(const Src: TRasterPlane8): TMRaster;
var
  X, Y: Integer;
  Line: PByte;
begin
  Result := TMRaster.Create;
  Result.SetSize(Src.Width, Src.Height);
  Result.Clear(RColor(0, 0, 0));
  for Y := 0 to Src.Height - 1 do
    begin
      Line := Src.ScanLine[Y];
      for X := 0 to Src.Width - 1 do
        if Line[X] <> 0 then
            Result.Pixel[X, Y] := RColor(255, 255, 255);
    end;
end;

{ Copy of Base with the boxes outlined, so the rectangles can be checked against
  the pixels underneath them. Base is never modified. }
function BoxesOnRaster(const Base: TMRaster; const Boxes: TCV616BoxArray;
  const Color: TRColor; const LineWidth: Double): TMRaster;
var
  I: Integer;
  Pen: TCvPen;
begin
  Result := Base.Clone;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to Length(Boxes) - 1 do
        Pen.Box(Boxes[I].L - 1, Boxes[I].T - 1, Boxes[I].R + 1, Boxes[I].B + 1,
          Color, LineWidth);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ Groups component boxes into text lines with the rule a reader would apply by
  eye: sort by top edge, and keep adding a box to the current line while its
  vertical centre still falls inside that line's band. A box that falls outside
  starts a new line. There is no horizontal gap test, so two columns sharing a
  baseline merge - stated in the caption, and visible on the page. }
function GroupIntoLines(const Boxes: TCV616BoxArray; out Lines: TCV616BoxArray): Integer;
var
  I, J: Integer;
  Sorted: TCV616BoxArray;
  Tmp, Cur: TCV616Box;
  CentreY: Double;
begin
  Result := 0;
  if Length(Boxes) = 0 then
      Exit;
  { Insertion sort by top edge: the box count is in the hundreds, so a general
    sort would be more code than the problem deserves. }
  Sorted := Copy(Boxes, 0, Length(Boxes));
  for I := 1 to Length(Sorted) - 1 do
    begin
      Tmp := Sorted[I];
      J := I - 1;
      while (J >= 0) and (Sorted[J].T > Tmp.T) do
        begin
          Sorted[J + 1] := Sorted[J];
          Dec(J);
        end;
      Sorted[J + 1] := Tmp;
    end;
  SetLength(Lines, 8);
  for I := 0 to Length(Sorted) - 1 do
    begin
      CentreY := (Sorted[I].T + Sorted[I].B) / 2;
      if (Result > 0) and (CentreY >= Lines[Result - 1].T) and
        (CentreY <= Lines[Result - 1].B) then
        begin
          Cur := Lines[Result - 1];
          Cur.L := Min(Cur.L, Sorted[I].L);
          Cur.T := Min(Cur.T, Sorted[I].T);
          Cur.R := Max(Cur.R, Sorted[I].R);
          Cur.B := Max(Cur.B, Sorted[I].B);
          Cur.Area := Cur.Area + Sorted[I].Area;
          Lines[Result - 1] := Cur;
        end
      else
        begin
          if Result >= Length(Lines) then
              SetLength(Lines, Result * 2);
          Lines[Result] := Sorted[I];
          Inc(Result);
        end;
    end;
  SetLength(Lines, Result);
end;

{ Six area buckets as bars. The bucket edges are printed in the caption, so the
  picture cannot be read without its definition. }
function AreaHistogramCard(const Boxes: TCV616BoxArray; out BucketText: string): TMRaster;
const
  EDGES: array [0 .. 6] of Integer = (40, 80, 160, 320, 640, 2000, MaxInt);
  WIDTH = 560;
  HEIGHT = 200;
var
  Counts: array [0 .. 5] of Integer;
  Colors: array [0 .. 5] of TRColor;
  I, B, MaxCount, BarW, X, Top: Integer;
  Pen: TCvPen;
  Str: string;
begin
  { The accents are functions, not constants, so they are resolved here rather
    than in a typed constant array. }
  Colors[0] := CvAccentCyan;
  Colors[1] := CvAccentBlue;
  Colors[2] := CvAccent;
  Colors[3] := CvAccentGreen;
  Colors[4] := CvAccentViolet;
  Colors[5] := CvAccentRose;
  FillChar(Counts, SizeOf(Counts), 0);
  for I := 0 to Length(Boxes) - 1 do
    for B := 0 to 5 do
        if (Boxes[I].Area >= EDGES[B]) and (Boxes[I].Area < EDGES[B + 1]) then
          begin
            Inc(Counts[B]);
            Break;
          end;
  MaxCount := 1;
  for B := 0 to 5 do
      MaxCount := Max(MaxCount, Counts[B]);
  Result := TMRaster.Create;
  Result.SetSize(WIDTH, HEIGHT);
  Result.Clear(RColor(14, 16, 22));
  Pen := TCvPen.Create(Result);
  try
    BarW := WIDTH div 7;
    for B := 0 to 5 do
      begin
        Top := HEIGHT - 20 - Round((HEIGHT - 40) * Counts[B] / MaxCount);
        for X := B * BarW + 8 to (B + 1) * BarW - 8 do
            Pen.Line(X, Top, X, HEIGHT - 20, Colors[B], 2);
      end;
    Pen.Line(0, HEIGHT - 20, WIDTH - 1, HEIGHT - 20, CvAccent, 1);
    Pen.Finish;
  finally
    Pen.Free;
  end;
  Str := '';
  for B := 0 to 5 do
    begin
      if B > 0 then
          Str := Str + ', ';
      if EDGES[B + 1] = MaxInt then
          Str := Str + IntToStr(EDGES[B]) + '+'
      else
          Str := Str + IntToStr(EDGES[B]) + '-' + IntToStr(EDGES[B + 1] - 1);
      Str := Str + ': ' + IntToStr(Counts[B]);
    end;
  BucketText := Str;
end;

{ One horizontal bar per stage, in the order the stages ran, scaled against the
  slowest stage. Every number is repeated in the caption, so the chart reads as
  a share of the cost rather than as an axis. }
function CostChart(const MS: array of Double; const Colors: array of TRColor;
  const Count: Integer): TMRaster;
const
  WIDTH = 560;
  HEIGHT = 200;
var
  I, Rows, RowH, Y, Right, MaxMS: Integer;
  Pen: TCvPen;
begin
  MaxMS := 1;
  for I := 0 to Count - 1 do
      MaxMS := Max(MaxMS, Round(MS[I]));
  Result := TMRaster.Create;
  Result.SetSize(WIDTH, HEIGHT);
  Result.Clear(RColor(14, 16, 22));
  Rows := Max(1, Count);
  RowH := (HEIGHT - 20) div Rows;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to Count - 1 do
      begin
        Y := 6 + I * RowH;
        Right := 10 + Round((WIDTH - 20) * CvRatio(MS[I], MaxMS));
        Pen.Line(10, Y, Right, Y, Colors[I mod Length(Colors)], RowH - 4);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

procedure TCV616Page.Build;
var
  Doc, EdgeRaster: TMRaster;
  Grey, Bin, Opened, Closed, EdgePlane: TRasterPlane8;
  Can: TMorphologyBinaryzation;
  CC: TCVTOOLConnectedComponents;
  Glyphs, Lines: TCV616BoxArray;
  StageMS: array [0 .. 6] of Double;
  StageColors: array [0 .. 6] of TRColor;
  Perf: TCvPerfLog;
  Level, GlyphCount, LineCount, FgBefore, FgOpen, FgAfter, EdgeCount, I: Integer;
  Stat: TCVTOOLComponentStat;
  BucketText, GlyphsPerLine, StageText: string;
begin
  Doc := nil;
  EdgeRaster := nil;
  Grey := nil;
  Bin := nil;
  Opened := nil;
  Closed := nil;
  EdgePlane := nil;
  Can := nil;
  CC := nil;
  Perf := nil;
  try
    { TCvPerfLog is a class, not a record: it has to be created before any
      stage can call Start or Stop. }
    Perf := TCvPerfLog.Create;
    Doc := CvLoadImage('cvtool_doc.png');
    AddCard('Pipeline input',
      'cvtool_doc.png. One page, six stages, and every stage is drawn on the image it produced rather than on a synthetic grid.',
      IntToStr(Doc.Width) + ' x ' + IntToStr(Doc.Height), Doc.Clone, CvAccent);

    Perf.Start;
    Grey := TRasterPlane8.Create;
    Grey.BuildFromRaster(Doc, gmLuma);
    Perf.Stop('grey', 'gmLuma');
    StageMS[0] := Perf.Item(0).Milliseconds;
    StageColors[0] := CvAccentCyan;
    AddCard('Stage 1, grey',
      'BT.601 luma, the same weights cv::cvtColor uses. Every later stage works on one channel, so the page has a single number to reason about instead of three.',
      IntToStr(Grey.Width) + ' x ' + IntToStr(Grey.Height), Grey.ToRaster, CvAccentCyan);

    Perf.Start;
    Level := EnsureRange(OtsuLevel(Grey) + FOtsuOff, 1, 254);
    Bin := Binarize(Grey, Level);
    Perf.Stop('otsu+binarize', 'level ' + IntToStr(Level));
    StageMS[1] := Perf.Item(1).Milliseconds;
    StageColors[1] := CvAccentBlue;
    FgBefore := CountForeground(Bin);
    AddCard('Stage 2, Otsu at ' + IntToStr(Level),
      'The level maximises between class variance over a 256 bin histogram, then the ' +
      'trim below shifts it. This is a white page with dark text, so ink is ' +
      'everything DARKER than the level: ' +
      IntToStr(FgBefore) + ' of ' + IntToStr(Grey.Width * Grey.Height) +
      ' pixels survive. The family has no public Otsu - Threshold exposes adaptive thresholding only - so this page computes the level itself.',
      'level ' + IntToStr(Level) + '  ' +
      CvFmtFloat(100.0 * FgBefore / Max(1, Grey.Width * Grey.Height), 1) + '% ink',
      BinaryToRaster(Bin), CvAccentBlue, True);

    Perf.Start;
    Opened := MorphologyExPlane(Bin, moOpen, StructElementRect(FMorphK, FMorphK, -1, -1), 1, bmConstant);
    Perf.Stop('open 3x3', 'remove specks');
    StageMS[2] := Perf.Item(2).Milliseconds;
    StageColors[2] := CvAccentGreen;
    FgOpen := CountForeground(Opened);
    AddCard('Stage 3a, open ' + IntToStr(FMorphK) + ' x ' + IntToStr(FMorphK) + ', and why it is rejected',
      'Erode then dilate with a square element. The textbook move, and on this page it destroys the document: ink goes from ' +
      IntToStr(FgBefore) + ' to ' + IntToStr(FgOpen) + ' pixels, because the strokes here are about two pixels wide and a 3 x 3 erosion eats them whole. The card is kept so the failure is measured rather than assumed, and the pipeline continues with a close instead.',
      IntToStr(FgBefore - FgOpen) + ' px lost', BinaryToRaster(Opened), CvAccentRose, True);

    Perf.Start;
    Closed := MorphologyExPlane(Bin, moClose, StructElementRect(FMorphK, FMorphK, -1, -1), 1, bmConstant);
    Perf.Stop('close 3x3', 'join broken strokes');
    StageMS[3] := Perf.Item(3).Milliseconds;
    StageColors[3] := CvAccentGreen;
    FgAfter := CountForeground(Closed);
    AddCard('Stage 3b, close ' + IntToStr(FMorphK) + ' x ' + IntToStr(FMorphK) + ', the one that is used',
      'Dilate then erode: it fills one pixel gaps between strokes and drops nothing, so ink goes from ' +
      IntToStr(FgBefore) + ' to ' + IntToStr(FgAfter) + ' pixels. For thin scanned text this is the correct direction, and the two cards together are the whole argument about matching a structuring element to stroke width.',
      '+' + IntToStr(FgAfter - FgBefore) + ' px', BinaryToRaster(Closed), CvAccentGreen, True);

    Perf.Start;
    CC := ConnectedComponentsPlane(Closed, True);
    Perf.Stop('components', IntToStr(CC.Count) + ' labels');
    StageMS[4] := Perf.Item(4).Milliseconds;
    StageColors[4] := CvAccentViolet;
    GlyphCount := 0;
    SetLength(Glyphs, CC.Count);
    for I := 1 to CC.Count do
      begin
        Stat := CC.Stat(I);
        if (Stat.Area < FMinGlyphArea) or (Stat.Height > FMaxGlyphHeight) then
            Continue;
        Glyphs[GlyphCount].L := Stat.Left;
        Glyphs[GlyphCount].T := Stat.Top;
        Glyphs[GlyphCount].R := Stat.Left + Stat.Width - 1;
        Glyphs[GlyphCount].B := Stat.Top + Stat.Height - 1;
        Glyphs[GlyphCount].Area := Stat.Area;
        Inc(GlyphCount);
      end;
    SetLength(Glyphs, GlyphCount);
    AddCard('Stage 4, components kept as glyphs',
      IntToStr(CC.Count) + ' labels on the closed plane, of which ' + IntToStr(GlyphCount) +
      ' pass the glyph test (area >= ' + IntToStr(FMinGlyphArea) + ' px and height <= ' +
      IntToStr(FMaxGlyphHeight) +
      ' px). Those two filters are stated as numbers because they are the only decisions this stage makes.',
      IntToStr(GlyphCount) + ' boxes',
      BoxesOnRaster(Grey.ToRaster, Glyphs, CvAccentRose, 1.4), CvAccentViolet);

    Perf.Start;
    LineCount := GroupIntoLines(Glyphs, Lines);
    Perf.Stop('group lines', IntToStr(LineCount) + ' lines');
    StageMS[5] := Perf.Item(5).Milliseconds;
    StageColors[5] := CvAccentRose;
    GlyphsPerLine := CvFmtFloat(GlyphCount / Max(1, LineCount), 1);
    AddCard('Stage 5, text lines',
      IntToStr(LineCount) + ' lines from ' + IntToStr(GlyphCount) + ' glyphs, ' + GlyphsPerLine +
      ' glyphs per line. The grouping is this page''s rule, not a library call: boxes are sorted by top edge and a box joins the current line while its centre sits inside that line''s vertical band. Rows come out right; two columns on one baseline would merge, which is the known limit of a one dimensional rule.',
      IntToStr(LineCount) + ' lines',
      BoxesOnRaster(Grey.ToRaster, Lines, CvAccent, 2.2), CvAccentRose);

    AddCard('Glyph area distribution',
      'Area buckets of the ' + IntToStr(GlyphCount) + ' kept components: ' + BucketText +
      '. Strokes pile up in the middle buckets and the tail is punctuation and thin radicals. Bar height is relative to the fullest bucket.',
      IntToStr(GlyphCount) + ' glyphs', AreaHistogramCard(Glyphs, BucketText), CvAccentBlue);

    Perf.Start;
    Can := TMorphologyBinaryzation.Create;
    CannyEdgePlane(Grey, Can, FCanLo, FCanHi, 3, False);
    Perf.Stop('canny ' + IntToStr(FCanLo) + '/' + IntToStr(FCanHi), 'aperture 3');
    StageMS[6] := Perf.Item(6).Milliseconds;
    StageColors[6] := CvAccentLime;
    EdgePlane := TRasterPlane8.Create;
    EdgePlane.BuildFromBinaryzation(Can);
    EdgeCount := CountForeground(EdgePlane);
    EdgeRaster := EdgePlane.ToRaster;
    AddCard('Stage 6, Canny checked against the boxes',
      IntToStr(EdgeCount) +
      ' edge pixels over the same grey plane at ' + IntToStr(FCanLo) + '/' +
      IntToStr(FCanHi) +
      ', with the line boxes drawn on top of the edge image. This card is a ' +
      'disagreement test: boxes on empty paper, or edges that ignore the glyphs, ' +
      'would show here without any metric to argue about.',
      IntToStr(EdgeCount) + ' edge px',
      BoxesOnRaster(EdgeRaster, Lines, CvAccentRose, 2.0), CvAccentLime);

    StageText := '';
    for I := 0 to 6 do
      begin
        if I > 0 then
            StageText := StageText + ', ';
        StageText := StageText + Perf.Item(I).Name + ' ' + CvFmtFloat(Perf.Item(I).Milliseconds, 1) + ' ms';
      end;
    AddCard('Where the time went',
      'One bar per stage, top to bottom in the order they ran. ' + StageText + '. Measured ' +
      CvFmtMS(Perf.TotalMS) + ' for the whole page at ' + IntToStr(Grey.Width) + ' x ' +
      IntToStr(Grey.Height) +
      '. Bars are scaled against the slowest stage, so the picture shows where the time went rather than an absolute axis. The open stage is computed only to be measured and then thrown away, so it still appears in the total.',
      CvFmtMS(Perf.TotalMS) + ' total', CostChart(StageMS, StageColors, 7), CvAccent);

    AddMetric('PIPELINE_LEVEL', IntToStr(Level));
    AddMetric('PIPELINE_INK_PCT', CvFmtFloat(100.0 * FgBefore / Max(1, Grey.Width * Grey.Height), 2));
    AddMetric('PIPELINE_OPEN_LOST', IntToStr(FgBefore - FgOpen));
    AddMetric('PIPELINE_CLOSE_ADDED', IntToStr(FgAfter - FgBefore));
    AddMetric('PIPELINE_LABELS', IntToStr(CC.Count));
    AddMetric('PIPELINE_GLYPHS', IntToStr(GlyphCount));
    AddMetric('PIPELINE_LINES', IntToStr(LineCount));
    AddMetric('PIPELINE_GLYPHS_PER_LINE', GlyphsPerLine);
    AddMetric('PIPELINE_EDGE_PX', IntToStr(EdgeCount));
    AddMetric('PIPELINE_TOTAL_MS', CvFmtFloat(Perf.TotalMS, 1));
    for I := 0 to 6 do
        AddMetric('PIPELINE_STAGE_' + IntToStr(I + 1),
          Perf.Item(I).Name + '=' + CvFmtFloat(Perf.Item(I).Milliseconds, 1) + ' ms');


    AddNote('Otsu is computed by this page: Threshold only exposes AdaptiveThresholdPlane, and the Otsu helper inside Barcode and QRCode is private. A public ThresholdPlane or OtsuLevel would remove the duplication.');
    AddNote('A 3 x 3 open erased ' + IntToStr(FgBefore - FgOpen) + ' of ' + IntToStr(FgBefore) + ' ink pixels on this page because the strokes are about two pixels wide; the close direction is the one that survives thin scanned text. This is measured on the page, not quoted from a textbook.');
    AddNote('Two constants decide every later number here: component area >= 40 px and height <= 90 px. They sit at the top of the unit rather than inside the library, so they can be changed and re-measured.');
    AddNote('The line grouping is a one dimensional centre rule, so two columns sharing a baseline would merge into one box. It demonstrates how boxes compose; it is not a layout analysis engine.');
  finally
    if Perf <> nil then Perf.Free;
    if EdgeRaster <> nil then DisposeObject(EdgeRaster);
    if EdgePlane <> nil then DisposeObject(EdgePlane);
    if CC <> nil then DisposeObject(CC);
    if Can <> nil then DisposeObject(Can);
    if Closed <> nil then DisposeObject(Closed);
    if Opened <> nil then DisposeObject(Opened);
    if Bin <> nil then DisposeObject(Bin);
    if Grey <> nil then DisposeObject(Grey);
    if Doc <> nil then DisposeObject(Doc);
  end;
    AddCardParam(2, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(3, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(4, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(5, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(6, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(7, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(8, 'OTSUOFF', IntToStr(FOtsuOff));
    AddCardParam(3, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(4, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(5, 'MINAREA', IntToStr(FMinGlyphArea));
    AddCardParam(5, 'MAXH', IntToStr(FMaxGlyphHeight));
    AddCardParam(8, 'CANLO', IntToStr(FCanLo));
    AddCardParam(8, 'CANHI', IntToStr(FCanHi));

end;

function CreatePage: TCVPage;
begin
  Result := TCV616Page.Create;
end;

end.





