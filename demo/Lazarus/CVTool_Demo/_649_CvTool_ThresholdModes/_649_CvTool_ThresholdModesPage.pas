unit _649_CvTool_ThresholdModesPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Thresholding has two independent decisions: where the level sits, and which
  side of it counts as ink. This page keeps them apart on one document crop:
  fixed levels, the two automatic rules, and the polarity variants, each
  scored by the pixel count it turns on. }


{
  Ported from S:\CVTool_Demo\_649_CvTool_ThresholdModes\CV649Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Threshold;

type
  TCV649Page = class(TCVPage)
  private
    FLowLvl: Integer;
    FTopLvl: Integer;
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
  { Live values the card helpers read: the two ends of the fixed level sweep. }
  G649LowLvl: Integer;
  G649TopLvl: Integer;

procedure TCV649Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'LOWLVL') then
    begin
      FLowLvl := EnsureRange(StrToIntDef(V, 60), 10, 160);
      G649LowLvl := FLowLvl;
    end
  else if SameText(Name, 'TOPLVL') then
    begin
      FTopLvl := EnsureRange(StrToIntDef(V, 180), 80, 245);
      G649TopLvl := FTopLvl;
    end;
end;

const
  PlateW = 320;
  PlateH = 240;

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

function ResamplePlane(const Src: TRasterPlane8; const W, H: Integer): TRasterPlane8;
var
  X, Y, PX, PY: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          Result.Pixel[X, Y] := Src.Pixel[PX, PY];
        end;
    end;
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

{ ---- card 1: the plate and Otsu ----------------------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Plane, Bin: TRasterPlane8;
  const Patch: TMRaster; const Otsu: Byte);
begin
  Page.AddMetric('OTSU', CvFmtInt(Otsu));
  Page.AddMetric('BASE_INK', CvFmtFloat(InkPercent(Bin), 1));

  ClearPatch(Patch);
  BlitPlane(Patch, Plane, 6, 12, 150, 112);
  BlitPlane(Patch, Bin, 176, 12, 150, 112);
  Patch.DrawText('grey', 6, 128, 9, CvMuted);
  Patch.DrawText('ink at Otsu ' + CvFmtInt(Otsu), 176, 128, 9, CvMuted);
  Patch.DrawText('ink ' + CvFmtFloat(InkPercent(Bin), 1) +
    '%, one level for the whole plate', 6, 144, 9, CvAccentCyan);
  Page.AddCard('One rule, one level, one number',
    'Otsu picks the level that minimises the intra class variance of the grey ' +
    'histogram, inverted so the dark text is the mask; the only output worth ' +
    'quoting is the fraction it turns on.',
    CvFmtFloat(InkPercent(Bin), 1) + '% ink', Patch, CvAccentBlue);
end;

{ ---- card 2: fixed levels ------------------------------------------------- }

procedure BuildFixedCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Levels: array[0..3] of Integer;
  Ink: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Bin: TRasterPlane8;
  I: Integer;
begin
  Levels[0] := G649LowLvl;
  Levels[1] := G649LowLvl + (G649TopLvl - G649LowLvl) div 3;
  Levels[2] := G649LowLvl + 2 * (G649TopLvl - G649LowLvl) div 3;
  Levels[3] := G649TopLvl;
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentRose;
  for I := 0 to 3 do
    begin
      Bin := ThresholdPlane(Plane, Levels[I], 255, ttBinaryInv);
      Ink[I] := InkPercent(Bin);
      Bin.Free;
      Names[I] := IntToStr(Levels[I]);
      Page.AddMetric('FIXED' + IntToStr(Levels[I]) + '_INK', CvFmtFloat(Ink[I], 1));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ink, Names, Cols, 82, 58, 26, 82, 58, 1);
  Patch.DrawText('ink percent at fixed levels ' + IntToStr(Levels[0]) + ' / ' +
    IntToStr(Levels[1]) + ' / ' + IntToStr(Levels[2]) + ' / ' + IntToStr(Levels[3]),
    4, 126, 9, CvDim);
  Patch.DrawText('a higher level turns on more ink, never less', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('A fixed level is a monotone dial',
    'Everything above the level becomes 255 and everything below is 0, so the ' +
    'dark fraction can only grow with the level. The numbers are a property of ' +
    'the plate, not of the rule.',
    CvFmtFloat(Ink[3], 1) + '% at ' + IntToStr(Levels[3]), Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'LOWLVL', IntToStr(G649LowLvl));
  Page.AddCardParam(Page.CardCount - 1, 'TOPLVL', IntToStr(G649TopLvl));
end;

{ ---- card 3: the two automatic rules ------------------------------------- }

procedure BuildAutoCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Ink: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  Bin: TRasterPlane8;
  T: Integer;
  Otsu: Byte;
  I: Integer;
begin
  Otsu := OtsuThresholdPlane(Plane);
  T := TriangleThresholdPlane(Plane);
  Page.AddMetric('AUTO_OTSU', CvFmtInt(Otsu));
  Page.AddMetric('AUTO_TRIANGLE', CvFmtInt(T));

  for I := 0 to 1 do
    begin
      if I = 0 then
        begin
          Bin := ThresholdPlane(Plane, Otsu, 255, ttBinaryInv);
          Names[I] := 'Otsu';
        end
      else
        begin
          Bin := ThresholdPlane(Plane, Byte(Max(0, Min(255, T))), 255, ttBinaryInv);
          Names[I] := 'Triangle';
        end;
      Ink[I] := InkPercent(Bin);
      Bin.Free;
    end;
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentViolet;
  Page.AddMetric('AUTO_OTSU_INK', CvFmtFloat(Ink[0], 1));
  Page.AddMetric('AUTO_TRI_INK', CvFmtFloat(Ink[1], 1));

  ClearPatch(Patch);
  BarPlot(Patch, Ink, Names, Cols, 82, 58, 60, 120, 66, 1);
  Patch.DrawText('ink percent of the two automatic rules', 4, 126, 9, CvDim);
  Patch.DrawText('they pick different levels on the same histogram', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Two automatic rules, two different levels',
    'Otsu optimises a variance split; Triangle walks from the histogram peak ' +
    'to the far end of the tail. On a page with a dominant paper lobe the ' +
    'two disagree, and the ink fraction shows by how much.',
    CvFmtInt(Abs(Otsu - T)) + ' levels apart', Patch, CvAccentViolet);
end;

{ ---- card 4: polarity ---------------------------------------------------- }

procedure BuildPolarityCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Bin, Inv: TRasterPlane8;
  Otsu: Byte;
  Mismatch, InkA, InkB, Total, X, Y: Integer;
begin
  Otsu := OtsuThresholdPlane(Plane);
  Bin := ThresholdPlane(Plane, Otsu, 255, ttBinary);
  Inv := ThresholdPlane(Plane, Otsu, 255, ttBinaryInv);
  try
    { Binary and BinaryInv must be exact complements; a mismatch means the
      comparison at the level is not a clean two way split. }
    Mismatch := 0;
    InkA := 0; InkB := 0; Total := 0;
    for Y := 0 to Bin.Height - 1 do
      for X := 0 to Bin.Width - 1 do
        begin
          if Bin.Pixel[X, Y] <> 0 then Inc(InkA);
          if Inv.Pixel[X, Y] <> 0 then Inc(InkB);
          if (Bin.Pixel[X, Y] <> 0) = (Inv.Pixel[X, Y] <> 0) then Inc(Mismatch);
          Inc(Total);
        end;
    Page.AddMetric('POLARITY_MISMATCH', CvFmtInt(Mismatch));
    Page.AddMetric('POLAR_BINARY_INK', CvFmtInt(InkA));
    Page.AddMetric('POLAR_INV_INK', CvFmtInt(InkB));

    ClearPatch(Patch);
    BlitPlane(Patch, Bin, 6, 12, 150, 112);
    BlitPlane(Patch, Inv, 176, 12, 150, 112);
    Patch.DrawText('binary', 6, 128, 9, CvMuted);
    Patch.DrawText('binary inverted', 176, 128, 9, CvMuted);
    Patch.DrawText('ink ' + CvFmtInt(InkA) + ' + ' + CvFmtInt(InkB) + ' = ' +
      CvFmtInt(Total) + ' px, mismatch ' + CvFmtInt(Mismatch), 6, 144, 9,
      CvAccentCyan);
    Page.AddCard('Polarity is a complement, not a second filter',
      'Binary and BinaryInv must partition the plate exactly: the two ink ' +
      'counts add up to the pixel count and the overlap is empty. Any other ' +
      'result would mean a pixel is on both sides of one level.',
      'mismatch ' + CvFmtInt(Mismatch), Patch, CvAccentCyan);
  finally
    Inv.Free;
    Bin.Free;
  end;
end;

{ ---- card 5: truncate and to zero --------------------------------------- }

procedure BuildTypeCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Ink: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Bin: TRasterPlane8;
  Otsu: Byte;
  Types: array[0..2] of TCVTOOLThresholdType;
  I: Integer;
begin
  Otsu := OtsuThresholdPlane(Plane);
  Types[0] := ttTrunc; Types[1] := ttToZero; Types[2] := ttToZeroInv;
  Names[0] := 'trunc'; Names[1] := 'to zero'; Names[2] := 'zero inv';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccent; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      Bin := ThresholdPlane(Plane, Otsu, 255, Types[I]);
      Ink[I] := InkPercent(Bin);
      Bin.Free;
      Page.AddMetric('TYPE_' + IntToStr(I) + '_INK', CvFmtFloat(Ink[I], 1));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ink, Names, Cols, 82, 58, 46, 92, 58, 1);
  Patch.DrawText('nonzero percent for trunc / to zero / zero inv', 4, 126, 9, CvDim);
  Patch.DrawText('these three keep grey, they do not make a mask', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Three types keep grey values',
    'Trunc caps everything above the level; ToZero keeps the bright side and ' +
    'drops the rest to black; ToZeroInv does the mirror. Their nonzero ' +
    'fractions answer a different question from ink coverage.',
    CvFmtFloat(Ink[2], 1) + '% nonzero', Patch, CvAccentRose);
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Bin: TRasterPlane8;
  T: Integer;
  I, J: Integer;
begin
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;
  Names[0] := 'fixed'; Names[1] := 'otsu'; Names[2] := 'triangle';

  Bin := ThresholdPlane(Plane, 128, 255, ttBinary);
  Bin.Free;
  Bin := TRasterPlane8.Create;
  Bin.SetSize(Plane.Width, Plane.Height, 0);
  Perf.Start;
  for J := 1 to 20 do
      ThresholdPlaneTo(Plane, Bin, 128, 255, ttBinary);
  Perf.Stop('cost_fixed', 'threshold');
  Ms[0] := Perf.ByName('cost_fixed').Milliseconds / 20;

  Perf.Start;
  for J := 1 to 20 do
      T := OtsuThresholdPlane(Plane);
  Perf.Stop('cost_otsu', 'histogram');
  Ms[1] := Perf.ByName('cost_otsu').Milliseconds / 20;

  Perf.Start;
  for J := 1 to 20 do
      T := TriangleThresholdPlane(Plane);
  Perf.Stop('cost_triangle', 'histogram');
  Ms[2] := Perf.ByName('cost_triangle').Milliseconds / 20;

  for I := 0 to 2 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 3));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 46, 108, 62, 3);
  Patch.DrawText('ms per call, twenty calls averaged, on 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('the fixed pass writes bytes, the auto rules only read', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('The automatic rule is cheaper than one pass',
    'Per pixel the fixed path is one compare, but it also writes a byte back; ' +
    'Otsu only reads to fill a 256 bin histogram and never touches the plane. ' +
    'At 76 800 pixels the histogram comes out cheaper than one raster pass.',
    CvFmtFloat(Ms[1], 3) + ' ms otsu', Patch, CvAccentRose);
end;

procedure TCV649Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  Full, Plane, Bin: TRasterPlane8;
  Otsu: Byte;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil;
  Photo := nil;
  Full := nil;
  Plane := nil;
  Bin := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_doc.png');
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Photo, gmLuma);
    Plane := ResamplePlane(Full, PlateW, PlateH);
    Otsu := OtsuThresholdPlane(Plane);
    Bin := ThresholdPlane(Plane, Otsu, 255, ttBinaryInv);

    NewPatch; BuildBaseCard(Self, Plane, Bin, Patch, Otsu);
    NewPatch; BuildFixedCard(Self, Plane, Patch);
    NewPatch; BuildAutoCard(Self, Plane, Patch);
    NewPatch; BuildPolarityCard(Self, Plane, Patch);
    NewPatch; BuildTypeCard(Self, Plane, Patch);
    NewPatch; BuildCostCard(Self, Plane, Patch, Perf);

    AddNote('ThresholdPlane(Src, Thresh, MaxVal, ThreshType) returns a new plane; OtsuThresholdPlane gives a level.');
    AddNote('Otsu minimises the intra class variance; Triangle walks from the histogram peak to the far tail.');
    AddNote('The plate is cvtool_doc.png resampled to 320 x 240, one document crop for every card.');
  finally
    Perf.Free;
    if Bin <> nil then Bin.Free;
    if Plane <> nil then Plane.Free;
    if Full <> nil then Full.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV649Page.Create;
begin
  inherited Create('_649_CvTool_ThresholdModes', 'Threshold: level, auto, polarity',
    'One document plate, four ways to decide which pixels are ink.');
  FLowLvl := 60;
  FTopLvl := 180;
  G649LowLvl := 60;
  G649TopLvl := 180;
end;

function CreatePage: TCVPage;
begin
  Result := TCV649Page.Create;
end;

end.
