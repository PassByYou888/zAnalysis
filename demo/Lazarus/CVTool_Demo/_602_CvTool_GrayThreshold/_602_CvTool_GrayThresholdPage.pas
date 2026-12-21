unit _602_CvTool_GrayThresholdPage;

{
  _602 - grey ingest, colour space and thresholding.

  The page answers the two questions every later family depends on:
    1. which grey conversion is in use, and does the choice matter here?
    2. which threshold policy turns a scan into a usable mask?

  Cards 1..2 use the colour sample, because mean and luma differ by about 5.8
  grey levels there; the document scan is monochrome, so it would hide the
  difference.  Cards 3..5 use the document scan: global Otsu against the two
  ported adaptive policies.  Card 6 shows the colour unit through an HSV range
  mask that isolates one object.

  Ported from S:\CVTool_Demo\_602_CvTool_GrayThreshold\CV602Page.pas.  What
  changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder _602_CvTool_GrayThreshold -> _602_CvTool_GrayThresholdPage.pas);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithm order, knobs, clamps, captions and metrics are unchanged.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Threshold,
  Z.MemoryRaster.CVTOOL.Color,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV602Page = class(TCVPage)
  private
    { Adaptive block and delta: both adaptive cards share them, because the page
      exists to compare the two weighting policies, not two block sizes. }
    FBlock: Integer;
    FDelta: Integer;
    { The warm hue window. Its upper end sits on the 180 wrap point, so the pair
      is what the "one range misses half the fabric" story is about. }
    FHueLo: Integer;
    FHueHi: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV602Page.Create;
begin
  inherited Create('_602_CvTool_GrayThreshold', 'Grey, colour and threshold',
    'Two ingest policies, three threshold policies and one HSV range mask on real data.');
  FBlock := 31;
  FDelta := 4;
  FHueLo := 166;
  FHueHi := 179;
end;

{ The knob sits under card 1, so the value has to reach the page level variable
  that Build reads: the surface rebuilds right after this returns. }
procedure TCV602Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  { Only a card can mirror its value into the page store; the page level chip is
    written by the surface itself and has no card behind it. }
  if (Index >= 0) and SameText(Name, 'THRESH') then
      SetParam('THRESH', CardParamByName(Index, 'THRESH'))
  else if SameText(Name, 'BLOCK') then
    begin
      FBlock := EnsureRange(StrToIntDef(CardParamByName(Index, 'BLOCK'), 31), 3, 61);
      if not Odd(FBlock) then Inc(FBlock);
    end
  else if SameText(Name, 'DELTA') then
      FDelta := EnsureRange(StrToIntDef(CardParamByName(Index, 'DELTA'), 4), 0, 30)
  else if SameText(Name, 'HUELO') then
      FHueLo := EnsureRange(StrToIntDef(CardParamByName(Index, 'HUELO'), 166), 0, 170)
  else if SameText(Name, 'HUEHI') then
      FHueHi := EnsureRange(StrToIntDef(CardParamByName(Index, 'HUEHI'), 179), 10, 179);
  if FHueHi <= FHueLo then FHueHi := FHueLo + 1;
end;

{ Otsu threshold from the 256 bin histogram of a plane.

  Kept in the page on purpose: the CVTOOL port covers the adaptive policies and
  a global reference is what makes the comparison readable.  Returns 0 for an
  empty plane. }
function OtsuThreshold(const Plane: TRasterPlane8): Byte;
var
  Hist: array[0..255] of Int64;
  I, T, BestT: Integer;
  Total, SumAll, W0, W1, SumB: Int64;
  Mu0, Mu1, Between, Best: Double;
  P: PByte;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  P := Plane.Bits;
  for I := 0 to Plane.PixelCount - 1 do
      Inc(Hist[PByteArray(P)^[I]]);

  Total := Plane.PixelCount;
  SumAll := 0;
  for I := 0 to 255 do
      SumAll := SumAll + Int64(I) * Hist[I];

  W0 := 0;
  SumB := 0;
  Best := -1;
  BestT := 0;
  for T := 0 to 255 do
    begin
      W0 := W0 + Hist[T];
      if W0 = 0 then
          Continue;
      W1 := Total - W0;
      if W1 = 0 then
          Break;
      SumB := SumB + Int64(T) * Hist[T];
      Mu0 := SumB / W0;
      Mu1 := (SumAll - SumB) / W1;
      Between := W0 * W1 * (Mu0 - Mu1) * (Mu0 - Mu1);
      if Between > Best then
        begin
          Best := Between;
          BestT := T;
        end;
    end;
  Result := Byte(BestT);
end;

{ Binary plane for "value >= Threshold", painted as 255/0 so the card shows a
  true black and white mask instead of a grey ramp. }
function ThresholdCard(const Plane: TRasterPlane8; const Threshold: Byte): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y: Integer;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(Plane.Width, Plane.Height, 0);
    for Y := 0 to Plane.Height - 1 do
      for X := 0 to Plane.Width - 1 do
        if Plane.Pixel[X, Y] >= Threshold then
            Dst.Pixel[X, Y] := 255;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

{ Returns the number of distinct byte values in a plane.  A binary mask must
  report exactly 2; anything else means the mask pipeline produced grey levels,
  which would be a defect to fix at the source, not to hide in a caption. }
function CountLevels(const Plane: TRasterPlane8): Integer;
var
  Seen: array[0..255] of Boolean;
  I: Integer;
  Q: PByte;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  FillChar(Seen, SizeOf(Seen), 0);
  Q := Plane.Bits;
  for I := 0 to Plane.PixelCount - 1 do
      Seen[PByteArray(Q)^[I]] := True;
  for I := 0 to 255 do
    if Seen[I] then
        Inc(Result);
end;

{ Pixel-wise union of two binary masks.  A hue range that crosses the 0/180
  wrap point has to be expressed as two ranges; merging them here keeps the
  wrap handling in one place instead of duplicating it per demo. }
function OrPlanes(const A, B: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
  RowA, RowB, RowD: PByteArray;
  V: Byte;
begin
  Result := nil;
  if (A = nil) or (B = nil) or A.IsEmpty or B.IsEmpty then
      Exit;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  Result := TRasterPlane8.Create;
  Result.SetSize(A.Width, A.Height, 0);
  for Y := 0 to A.Height - 1 do
  begin
    RowA := PByteArray(A.ScanLine[Y]);
    RowB := PByteArray(B.ScanLine[Y]);
    RowD := PByteArray(Result.ScanLine[Y]);
    for X := 0 to A.Width - 1 do
    begin
      if (RowA^[X] >= 128) or (RowB^[X] >= 128) then
          V := 255
      else
          V := 0;
      RowD^[X] := V;
    end;
  end;
end;

function CountMaskPixels(const Plane: TRasterPlane8): Integer;
var
  I: Integer;
  P: PByte;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  P := Plane.Bits;
  for I := 0 to Plane.PixelCount - 1 do
    if PByteArray(P)^[I] <> 0 then
        Inc(Result);
end;

{ Pixels at or above T.  The live threshold card uses it so the area number
  follows the strip instead of staying at the Otsu value. }
function CountAbove(const Plane: TRasterPlane8; const T: Integer): Integer;
var
  I: Integer;
  P: PByte;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  P := Plane.Bits;
  for I := 0 to Plane.PixelCount - 1 do
    if PByteArray(P)^[I] >= T then
        Inc(Result);
end;

{ Mean absolute grey difference of two same sized planes; shows that mean and
  luma conversion are not interchangeable on a colour image. }
function MeanAbsDiff(const A, B: TRasterPlane8): Double;
var
  I, N: Integer;
  PA, PB: PByte;
begin
  Result := 0;
  if (A = nil) or (B = nil) or (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  N := A.PixelCount;
  PA := A.Bits;
  PB := B.Bits;
  for I := 0 to N - 1 do
      Result := Result + Abs(Int64(PByteArray(PA)^[I]) - Int64(PByteArray(PB)^[I]));
  if N > 0 then
      Result := Result / N;
end;

{ Converts a binaryzation into a 0/255 grey card.  The plane is owned here so
  the card cannot keep a reference to a freed object. }
function BinaryCard(const Src: TMorphologyBinaryzation): TMRaster;
var
  Plane: TRasterPlane8;
begin
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromBinaryzation(Src);
    Result := Plane.ToRaster;
  finally
    DisposeObject(Plane);
  end;
end;

procedure TCV602Page.Build;
var
  Doc, Lena, HsvRaster: TMRaster;
  LenaMean, LenaLuma, DocGray, MaskPlane, MaskWarm, MaskCool: TRasterPlane8;
  AdaptiveMean, AdaptiveGauss: TMorphologyBinaryzation;
  Otsu: Byte;
  OtsuT, ThreshT, ThreshInk: Integer;
  MaskPixels, AdaptInk: Integer;
  GreyDiff: Double;
  DiagPlane: TRasterPlane8;
  Perf: TCvPerfLog;
begin
  Doc := nil;
  Lena := nil;
  HsvRaster := nil;
  LenaMean := nil;
  LenaLuma := nil;
  DocGray := nil;
  MaskPlane := nil;
  MaskWarm := nil;
  MaskCool := nil;
  AdaptiveMean := nil;
  AdaptiveGauss := nil;
  DiagPlane := nil;
  Perf := TCvPerfLog.Create;
  try
    Doc := CvLoadImage('cvtool_doc.png');
    Lena := CvLoadImage('cvtool_lena.png');

    { 1 + 2. the two grey policies, measured on the colour sample. }
    Perf.Start;
    LenaMean := TRasterPlane8.Create;
    LenaMean.BuildFromRaster(Lena, gmAverage);
    Perf.Stop('gray-average', '');
    Perf.Start;
    LenaLuma := TRasterPlane8.Create;
    LenaLuma.BuildFromRaster(Lena, gmLuma);
    Perf.Stop('gray-luma', '');
    GreyDiff := MeanAbsDiff(LenaMean, LenaLuma);

    AddCard('Grey mean',
      'gmAverage: (R+G+B) div 3, the host library policy every morphology entry point uses.',
      CvFmtMS(Perf.Item(0).Milliseconds), LenaMean.ToRaster, CvAccentCyan);
    AddCard('Grey luma',
      'gmLuma: BT.601 0.299 / 0.587 / 0.114 in fixed point (306/601/117 over 1024).',
      'mean abs diff ' + CvFmtFloat(GreyDiff, 2), LenaLuma.ToRaster, CvAccentCyan);

    { 3. global Otsu on the document scan.  The strip parameter THRESH overrides
      the derived value, so the same card can be dragged across the histogram
      and the ink area in the metric block follows it. }
    DocGray := TRasterPlane8.Create;
    DocGray.BuildFromRaster(Doc, gmLuma);
    OtsuT := OtsuThreshold(DocGray);
    Otsu := OtsuT;
    ThreshT := StrToIntDef(ParamValue('THRESH'), OtsuT);
    if (ThreshT < 1) or (ThreshT > 255) then ThreshT := OtsuT;
    ThreshInk := CountAbove(DocGray, ThreshT);
    AddCard('Global Otsu',
      'One threshold for the whole page, derived from the 256 bin histogram of the luma plane. ' +
      'Type another THRESH in the field under this card and press APPLY.',
      'T = ' + IntToStr(ThreshT) + '  above ' +
      CvFmtFloat(ThreshInk * 100 / DocGray.PixelCount, 1) + '%',
      ThresholdCard(DocGray, ThreshT), CvAccent, True);

    { 4 + 5. adaptive policies from the ported unit. }
    Perf.Start;
    AdaptiveMean := AdaptiveThresholdRaster(Doc, amMeanC, FBlock, FDelta, False, gmAverage);
    Perf.Stop('adaptive-mean', 'block ' + IntToStr(FBlock) + ' delta ' + IntToStr(FDelta));
    AddCard('Adaptive mean',
      'Local mean over a ' + IntToStr(FBlock) + ' px block, delta ' + IntToStr(FDelta) +
      ': uneven scan lighting stops dominating. The block and the delta are the two ' +
      'numbers this card exists to expose.',
      'block ' + IntToStr(FBlock) + '  delta ' + IntToStr(FDelta),
      BinaryCard(AdaptiveMean), CvAccentGreen, True);

    Perf.Start;
    AdaptiveGauss := AdaptiveThresholdRaster(Doc, amGaussianC, FBlock, FDelta, False, gmLuma);
    Perf.Stop('adaptive-gauss', 'block ' + IntToStr(FBlock) + ' delta ' + IntToStr(FDelta));
    AddCard('Adaptive gaussian',
      'Same block size and delta, gaussian weighted neighbourhood, luma ingest: ' +
      'block ' + IntToStr(FBlock) + ' delta ' + IntToStr(FDelta) + '.',
      'block ' + IntToStr(FBlock) + '  delta ' + IntToStr(FDelta),
      BinaryCard(AdaptiveGauss), CvAccentGreen, True);

    { 6. colour space + range mask.  The red/magenta tones of this sample sit
      across the hue wrap point (H = 0 == H = 180), so a single InRangeRaster
      call can only describe half of them: two ranges are intersected with the
      hue cylinder and then merged.  Doing it this way keeps the demo honest
      about why one range looked wrong instead of widening it until it passed. }
    Perf.Start;
    HsvRaster := RasterToHSV(Lena, 180);
    Perf.Stop('hsv', 'H in R, S in G, V in B');
    MaskWarm := InRangeRaster(HsvRaster, RColor(FHueLo, 80, 25), RColor(FHueHi, 255, 255));
    MaskCool := InRangeRaster(HsvRaster, RColor(0, 80, 25), RColor(8, 255, 255));
    MaskPlane := OrPlanes(MaskWarm, MaskCool);
    MaskPixels := CountMaskPixels(MaskPlane);
    AddCard('HSV range mask',
      'RasterToHSV then InRangeRaster twice: H ' + IntToStr(FHueLo) + '..' +
      IntToStr(FHueHi) + ' plus H 0..8 merged. The wrap explains why one range ' +
      'missed half the fabric; skin shares the hue, so this is a raw colour ' +
      'filter, not a segmenter. Move the window off the wrap and the mask empties.',
      IntToStr(MaskPixels) + ' px', MaskPlane.ToRaster, CvAccentViolet, True);

    DiagPlane := TRasterPlane8.Create;
    DiagPlane.BuildFromBinaryzation(AdaptiveMean);
    AddMetric('ADAPTIVE_MEAN_LEVELS', IntToStr(CountLevels(DiagPlane)));
    AdaptInk := CountAbove(DiagPlane, 127);
    AddMetric('ADAPT_MEAN_INK_PCT',
      CvFmtFloat(AdaptInk * 100 / DiagPlane.PixelCount, 2));
    DisposeObject(DiagPlane);
    DiagPlane := TRasterPlane8.Create;
    DiagPlane.BuildFromBinaryzation(AdaptiveGauss);
    AddMetric('ADAPTIVE_GAUSS_LEVELS', IntToStr(CountLevels(DiagPlane)));
    DisposeObject(DiagPlane);
    DiagPlane := nil;
    AddMetric('HSV_MASK_LEVELS', IntToStr(CountLevels(MaskPlane)));

    AddTag('Base');
    AddTag('Threshold');
    AddTag('Color');

    AddMetric('GREY_MEAN_LUMA_DIFF', CvFmtFloat(GreyDiff, 3));
    AddMetric('OTSU_THRESHOLD', IntToStr(Otsu));
    AddMetric('THRESH_T', IntToStr(ThreshT));
    AddMetric('THRESH_INK_PCT',
      CvFmtFloat(ThreshInk * 100 / DocGray.PixelCount, 2));
    AddMetric('ADAPT_BLOCK', IntToStr(FBlock));
    AddMetric('ADAPT_DELTA', IntToStr(FDelta));
    AddMetric('HUE_LO', IntToStr(FHueLo));
    AddMetric('HUE_HI', IntToStr(FHueHi));
    AddMetric('ADAPTIVE_MEAN_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('ADAPTIVE_GAUSS_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('MASK_PIXELS', IntToStr(MaskPixels));
    AddMetric('MASK_COVERAGE_PCT',
      CvFmtFloat(MaskPixels * 100 / (Lena.Width * Lena.Height), 2));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));


    AddNote('The ported Threshold unit ships adaptive mean and adaptive gaussian only; global Otsu is computed in this page from the histogram.');
    AddNote('Inputs: cvtool_doc.png (monochrome document scan) and cvtool_lena.png (colour sample), loaded from the cvtool_ data set.');
    AddNote('Masks are painted as 0/255, so a mis-tuned range is visible immediately instead of hiding inside a statistic.');

    { The value written back is the one this build actually used, so a rebuild
      never resets the strip to the default. }
    AddParam('THRESH', IntToStr(ThreshT));
  finally
    if DiagPlane <> nil then DisposeObject(DiagPlane);
    if MaskPlane <> nil then DisposeObject(MaskPlane);
    if MaskWarm <> nil then DisposeObject(MaskWarm);
    if MaskCool <> nil then DisposeObject(MaskCool);
    if AdaptiveGauss <> nil then DisposeObject(AdaptiveGauss);
    if AdaptiveMean <> nil then DisposeObject(AdaptiveMean);
    if DocGray <> nil then DisposeObject(DocGray);
    if LenaLuma <> nil then DisposeObject(LenaLuma);
    if LenaMean <> nil then DisposeObject(LenaMean);
    if HsvRaster <> nil then DisposeObject(HsvRaster);
    if Lena <> nil then DisposeObject(Lena);
    if Doc <> nil then DisposeObject(Doc);
    Perf.Free;
  end;
    AddCardParam(2, 'THRESH', IntToStr(ThreshT));
    AddCardParam(3, 'BLOCK', IntToStr(FBlock));
    AddCardParam(4, 'BLOCK', IntToStr(FBlock));
    AddCardParam(3, 'DELTA', IntToStr(FDelta));
    AddCardParam(4, 'DELTA', IntToStr(FDelta));
    AddCardParam(5, 'HUELO', IntToStr(FHueLo));
    AddCardParam(5, 'HUEHI', IntToStr(FHueHi));

end;

function CreatePage: TCVPage;
begin
  Result := TCV602Page.Create;
end;

end.
