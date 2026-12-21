unit _625_CvTool_HistogramPage;

{ _625 - histograms, population statistics and reductions.

  A histogram is the cheapest summary of an image and the easiest one to
  misread, so every card here pairs the plot with the numbers that produced it:

    Histogram   CalcHistPlane counts every pixel into 256 Int64 bins. The raw
                plot is dominated by one or two spikes, so the page draws the
                square root of the count against a linear axis: the shape
                becomes visible and the reference maximum is still the real one.
    Stats       MinMaxLocPlane returns the first hit in raster order; mean and
                standard deviation are population values (divide by N, not
                N-1). The min and max of a photograph are single pixels, so
                they describe the tail, not the picture.
    Equalize    a cumulative distribution mapped to 0..255. It spreads the
                occupied range over the whole byte range and therefore flattens
                the histogram. The before and after plots share one scale so
                the flattening is not hidden by rescaling.
    Mask        CalcHistMaskedPlane restricts the population. The same frame
                sampled inside a disc describes the object, not the scene.
    Compare     four metrics on one pair of histograms: correlation is scale
                free, intersection is a pixel count, chi-square and
                Bhattacharyya are distances where 0 means identical.
    BackProject maps luminance to frequency: a pixel is bright in the output
                when its grey level was common in the sample. It cannot know
                where the sample was, only what it looked like.
    Reduce      collapses a plane to one row or one column, turning an image
                into a profile.
    Accumulate  sums frames into a float map; averaging three shifted frames
                cuts the standard deviation of the noise. }


{
  Ported from S:\CVTool_Demo\_625_CvTool_Histogram\CV625Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Histogram,
  Z.MemoryRaster.CVTOOL.Stats,
  Z.MemoryRaster.CVTOOL.CoreExtra,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV625Page = class(TCVPage)
  private
    { Disc radius as a fraction of the width, the brightening gain, and the
      inter-frame shift used by the accumulation card. }
    FMaskFrac: Double;
    FGain: Double;
    FShift: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  PLATE_W = 340;
  PLATE_H = 300;
  IMG = 168;

constructor TCV625Page.Create;
begin
  inherited Create('_625_CvTool_Histogram', 'Histograms, statistics, reductions',
    'Counting pixels into 256 bins, what the mean hides, how equalisation flattens ' +
    'a histogram, masked populations, four comparison metrics, back projection, and ' +
    'reductions that turn an image into a profile.');
  FMaskFrac := 0.33;
  FGain := 1.10;
  FShift := 3;
end;

procedure TCV625Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'MASK') then
      FMaskFrac := EnsureRange(StrToFloatDef(V, 0.33), 0.10, 0.48)
  else if SameText(Name, 'GAIN') then
      FGain := EnsureRange(StrToFloatDef(V, 1.10), 0.60, 1.60)
  else if SameText(Name, 'SHIFT') then
      FShift := EnsureRange(StrToIntDef(V, 3), 0, 14);
end;

{ ---- raster helpers ---------------------------------------------------- }

procedure FillAll(const Dst: TMRaster; const C: TRColor);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := C;
end;

function Blank(const W, H: Integer; const C: TRColor): TMRaster;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  FillAll(Result, C);
end;

{ Nearest neighbour scale of a grey plane into a rectangle of the plate. }
procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  { A one pixel frame so two images placed side by side stay readable even
    when both are full of texture. }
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

function CropPlane(const Src: TRasterPlane8;
  const X1, Y1, X2, Y2: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(X2 - X1, Y2 - Y1, 0);
  for Y := Y1 to Y2 - 1 do
    for X := X1 to X2 - 1 do
        Result.Pixel[X - X1, Y - Y1] := Src.Pixel[X, Y];
end;

function ShiftPlane(const Src: TRasterPlane8;
  const DX, DY: Integer): TRasterPlane8;
var
  X, Y, SX, SY: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        SX := X + DX;
        SY := Y + DY;
        if (SX >= 0) and (SY >= 0) and (SX < Src.Width) and (SY < Src.Height) then
            Result.Pixel[X, Y] := Src.Pixel[SX, SY];
      end;
end;

function DiscPlane(const W, H, CX, CY, R: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if (X - CX) * (X - CX) + (Y - CY) * (Y - CY) <= R * R then
          Result.Pixel[X, Y] := 255;
end;

function HistMax(const H: TCVTOOLHistogram): Int64;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 255 do
    if H[I] > Result then
        Result := H[I];
end;

{ Square root of the count against the shared reference maximum. The axis stays
  linear; only the height is compressed, so one spike cannot flatten the other
  250 bins into the baseline while the numbers on the card still refer to raw
  counts. }
procedure PlotHist(const Dst: TMRaster; const H: TCVTOOLHistogram;
  const X0, Y0, W, HH: Integer; const RefMax: Int64; const C: TRColor;
  const LineWidth: Double);
var
  I, PX, PY, LastX, LastY: Integer;
  V: Double;
  Pen: TCvPen;
begin
  Pen := TCvPen.Create(Dst);
  try
    Pen.Line(X0, Y0 + HH, X0 + W, Y0 + HH, CvBorder, 1);
    LastX := -1;
    LastY := 0;
    for I := 0 to 255 do
      begin
        if RefMax > 0 then
            V := H[I] / RefMax
        else
            V := 0;
        PX := X0 + I * W div 255;
        PY := Y0 + HH - Round(Sqrt(V) * HH * 0.96);
        if LastX >= 0 then
            Pen.Line(LastX, LastY, PX, PY, C, LineWidth);
        LastX := PX;
        LastY := PY;
      end;
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

procedure TCV625Page.Build;
var
  Lena: TMRaster;
  Plate: TMRaster;
  A, Eq, B, BP, Noi, Avg, RoiS, Tmp: TRasterPlane8;
  Frames: array [0 .. 2] of TRasterPlane8;
  Mask: TMorphologyBinaryzation;
  HFull, HEq, HMask, HB, HR: TCVTOOLHistogram;
  LUT: TCVTOOLHistogramLUT;
  Loc, LocEq: TCVTOOLMinMaxLoc;
  Mean, StdDev, MeanNoi, StdNoi, MeanAvg, StdAvg: Double;
  Corr, Chi, Inter, Bhat, EMDVal: Double;
  ProfNoi, ProfAvg, Acc: TCVTOOLFloatMap;
  Perf: TCvPerfLog;
  Pen: TCvPen;
  I, X, Y, V, N, MaskPx, HotPx, Ref, OutSide: Integer;
  Percent: Double;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;

  Lena := CvLoadImage('cvtool_lena.png');
  try
    A := TRasterPlane8.Create;
    A.BuildFromRaster(Lena, gmAverage);

    { ---- card 1: the histogram and its statistics ---------------------- }

    Perf.Start;
    HFull := CalcHistPlane(A);
    MinMaxLocPlane(A, Loc);
    N := MeanStdDevPlane(A, Mean, StdDev);
    Perf.Stop('calc-hist', '512x512');

    Plate := Blank(PLATE_W, PLATE_H, CvBgDeep);
    BlitPlane(Plate, A, (PLATE_W - IMG) div 2, 6, IMG, IMG);
    PlotHist(Plate, HFull, 10, 182, 320, 108, HistMax(HFull), CvAccentCyan, 1.4);

    AddMetric('HIST_TOTAL', IntToStr(HistogramTotal(HFull)));
    AddMetric('HIST_SAMPLES', IntToStr(N));
    AddMetric('HIST_MEAN', CvFmtFloat(Mean, 2));
    AddMetric('HIST_STD', CvFmtFloat(StdDev, 2));
    AddMetric('HIST_MINMAX', IntToStr(Loc.MinValue) + '..' + IntToStr(Loc.MaxValue));
    AddCard('One spike, 250 quiet bins',
      'Mean ' + CvFmtFloat(Mean, 1) + ', sd ' + CvFmtFloat(StdDev, 1) + ': min ' +
      IntToStr(Loc.MinValue) + ', max ' + IntToStr(Loc.MaxValue) + ', one pixel each.',
      'mean ' + CvFmtFloat(Mean, 1) + ' sd ' + CvFmtFloat(StdDev, 1),
      Plate, CvAccentCyan);

    { ---- card 2: equalisation ------------------------------------------ }

    Perf.Start;
    Eq := EqualizeHistPlane(A);
    HEq := CalcHistPlane(Eq);
    MinMaxLocPlane(Eq, LocEq);
    Perf.Stop('equalize', 'cdf map');

    Plate := Blank(PLATE_W, PLATE_H, CvBgDeep);
    BlitPlane(Plate, A, 2, 4, IMG, IMG);
    BlitPlane(Plate, Eq, 170, 4, IMG, IMG);
    PlotHist(Plate, HFull, 10, 182, 320, 108, HistMax(HFull), CvMuted, 1.3);
    PlotHist(Plate, HEq, 10, 182, 320, 108, HistMax(HFull), CvAccentViolet, 1.1);

    AddMetric('EQ_BEFORE', IntToStr(Loc.MinValue) + '..' + IntToStr(Loc.MaxValue));
    AddMetric('EQ_AFTER', IntToStr(LocEq.MinValue) + '..' + IntToStr(LocEq.MaxValue));
    AddCard('Equalisation spreads the occupied range',
      'Range ' + IntToStr(Loc.MinValue) + '..' + IntToStr(Loc.MaxValue) +
      ' becomes 0..255 and the tall spike splits apart.',
      'range 0..255', Plate, CvAccentViolet);

    { ---- card 3: masked population ------------------------------------- }

    Perf.Start;
    Tmp := DiscPlane(A.Width, A.Height, A.Width div 2, A.Height div 2,
      Round(A.Width * FMaskFrac));
    Mask := Tmp.ToBinaryzation(1);
    HMask := CalcHistMaskedPlane(A, Mask);
    { Count the set pixels, not their mean: the disc is a 0/255 plane and its
      average is 141, which is a brightness, not a population. }
    MaskPx := CountNonZeroPlane(Tmp);
    Perf.Stop('masked-hist', 'disc');

    Plate := Blank(PLATE_W, PLATE_H, CvBgDeep);
    BlitPlane(Plate, A, 2, 4, IMG, IMG);
    Pen := TCvPen.Create(Plate);
    try
      Pen.Circle(2 + IMG / 2, 4 + IMG / 2, IMG * FMaskFrac, CvAccentRose, 1.6);
    finally
      Pen.Finish;
    Pen.Free;
    end;
    PlotHist(Plate, HFull, 172, 8, 166, 128, HistMax(HFull), CvMuted, 1.2);
    PlotHist(Plate, HMask, 172, 158, 166, 128, HistMax(HFull), CvAccentRose, 1.4);

    Percent := MaskPx / (A.Width * A.Height) * 100;
    AddMetric('MASK_PX', IntToStr(MaskPx));
    AddMetric('MASK_PCT', CvFmtFloat(Percent, 1) + '%');
    AddCard('A mask selects the population',
      'Grey is the frame, red the disc: ' + CvFmtFloat(Percent, 1) +
      '% of pixels in a new shape. Both curves share one height scale.',
      'disc ' + CvFmtFloat(Percent, 1) + '%', Plate, CvAccentRose);
    AddCardParam(CardCount - 1, 'MASK', CvFmtFloat(FMaskFrac, 2));

    { ---- card 4: four comparison metrics ------------------------------- }

    Perf.Start;
    B := ConvertScaleAbsPlane(A, FGain, 0);
    HB := CalcHistPlane(B);
    Corr := CompareHist(HFull, HB, hcmCorrelation);
    Chi := CompareHist(HFull, HB, hcmChiSquare);
    Inter := CompareHist(HFull, HB, hcmIntersection);
    Bhat := CompareHist(HFull, HB, hcmBhattacharyya);
    EMDVal := HistogramEMD(HFull, HB);
    Perf.Stop('compare-hist', 'x1.35');

    Plate := Blank(PLATE_W, PLATE_H, CvBgDeep);
    BlitPlane(Plate, A, 2, 4, IMG, IMG);
    BlitPlane(Plate, B, 170, 4, IMG, IMG);
    Ref := HistMax(HFull);
    PlotHist(Plate, HFull, 10, 182, 320, 108, Ref, CvMuted, 1.3);
    PlotHist(Plate, HB, 10, 182, 320, 108, Ref, CvAccentCyan, 1.3);

    AddMetric('CMP_CORR', CvFmtFloat(Corr, 4));
    AddMetric('CMP_CHI', CvFmtFloat(Chi, 2));
    AddMetric('CMP_INTER', CvFmtFloat(Inter, 0));
    AddMetric('CMP_BHATT', CvFmtFloat(Bhat, 4));
    AddMetric('CMP_EMD', CvFmtFloat(EMDVal, 2));
    AddCard('Four ways to say how alike',
      'Brightened ' + CvFmtFloat(FGain, 2) + ': corr ' + CvFmtFloat(Corr, 3) +
      ', chi ' +
      CvFmtFloat(Chi, 0) + ', EMD ' + CvFmtFloat(EMDVal, 1) +
      ', cross ' + CvFmtFloat(Inter, 0) + ' px.',
      'corr ' + CvFmtFloat(Corr, 3), Plate, CvAccentGreen);
    AddCardParam(CardCount - 1, 'GAIN', CvFmtFloat(FGain, 2));

    { ---- card 5: back projection --------------------------------------- }

    Perf.Start;
    RoiS := CropPlane(A, 150, 120, 350, 320);
    HR := CalcHistPlane(RoiS);
    LUT := NormalizeHistLUT(HR, 255);
    BP := CalcBackProjectPlane(A, LUT);
    Perf.Stop('back-project', 'face sample');

    HotPx := 0;
    for Y := 0 to BP.Height - 1 do
      for X := 0 to BP.Width - 1 do
        if BP.Pixel[X, Y] >= 200 then
            Inc(HotPx);

    Plate := Blank(PLATE_W, PLATE_H, CvBgDeep);
    BlitPlane(Plate, A, 2, 4, IMG, IMG);
    Pen := TCvPen.Create(Plate);
    try
      Pen.Box(2 + 150 * IMG / A.Width, 4 + 120 * IMG / A.Height,
        2 + 350 * IMG / A.Width, 4 + 320 * IMG / A.Height, CvAccentLime, 1.6);
    finally
      Pen.Finish;
    Pen.Free;
    end;
    BlitPlane(Plate, BP, 170, 4, IMG, IMG);

    Percent := HotPx / (BP.Width * BP.Height) * 100;
    AddMetric('BP_HOT_PCT', CvFmtFloat(Percent, 1) + '%');
    AddMetric('BP_HOT_PX', IntToStr(HotPx));
    AddCard('Back projection knows what, not where',
      'The sample lights ' + CvFmtFloat(Percent, 1) +
      '% of the frame: anything with those grey levels lights too.',
      'hot ' + CvFmtFloat(Percent, 1) + '%', Plate, CvAccentLime);

    { ---- card 6: reduction and accumulation ----------------------------- }

    Perf.Start;
    Noi := TRasterPlane8.Create;
    Noi.BuildFromRaster(CvLoadImage('cvtool_noisy.png'), gmAverage);
    Frames[0] := Noi;
    Frames[1] := ShiftPlane(Noi, FShift, Round(FShift * 0.7));
    Frames[2] := ShiftPlane(Noi, -Round(FShift * 0.7), FShift);

    Acc := TCVTOOLFloatMap.Create;
    try
      Acc.SetSize(Noi.Width, Noi.Height, 0);
      for I := 0 to 2 do
          AccumulatePlaneTo(Frames[I], Acc);
      Avg := TRasterPlane8.Create;
      Avg.SetSize(Noi.Width, Noi.Height, 0);
      for Y := 0 to Noi.Height - 1 do
        for X := 0 to Noi.Width - 1 do
          begin
            V := Round(Acc.Value[X, Y] / 3);
            if V < 0 then
                V := 0
            else if V > 255 then
                V := 255;
            Avg.Pixel[X, Y] := Byte(V);
          end;
    finally
      Acc.Free;
    end;

    MeanStdDevPlane(Noi, MeanNoi, StdNoi);
    MeanStdDevPlane(Avg, MeanAvg, StdAvg);

    ProfNoi := ReducePlane(Noi, 1, rdoAvg);
    ProfAvg := ReducePlane(Avg, 1, rdoAvg);
    Perf.Stop('accumulate', 'three frames');

    Plate := Blank(PLATE_W, PLATE_H, CvBgDeep);
    BlitPlane(Plate, Noi, 3, 5, IMG - 4, IMG - 4);
    BlitPlane(Plate, Avg, 171, 5, IMG - 4, IMG - 4);

    { One row profile per image: the mean of every row plotted against y. The
      vertical extent is fixed to the known 0..255 range, not to the data, so
      the two curves are directly comparable. }
    Pen := TCvPen.Create(Plate);
    try
      Pen.Line(10, 290, 330, 290, CvBorder, 1);
      Pen.Line(10, 182, 10, 290, CvBorder, 1);
      for I := 0 to ProfNoi.Height - 1 do
        begin
          X := 10 + I * 320 div (ProfNoi.Height - 1);
          Y := 290 - Round(ProfNoi.Value[0, I] / 255 * 104);
          if Y < 182 then
              Y := 182;
          Plate.Pixel[X, Y] := CvMuted;
        end;
      for I := 0 to ProfAvg.Height - 1 do
        begin
          X := 10 + I * 320 div (ProfAvg.Height - 1);
          Y := 290 - Round(ProfAvg.Value[0, I] / 255 * 104);
          if Y < 182 then
              Y := 182;
          Plate.Pixel[X, Y] := CvAccentCyan;
        end;
    finally
      Pen.Finish;
    Pen.Free;
    end;

    ProfNoi.Free;
    ProfAvg.Free;
    Frames[1].Free;
    Frames[2].Free;
    Noi.Free;
    Avg.Free;

    AddMetric('ACC_STD_NOISY', CvFmtFloat(StdNoi, 2));
    AddMetric('ACC_STD_AVG', CvFmtFloat(StdAvg, 2));
    AddMetric('ACC_MEAN_NOISY', CvFmtFloat(MeanNoi, 2));
    AddMetric('ACC_MEAN_AVG', CvFmtFloat(MeanAvg, 2));
    AddCard('Three frames, one reduction',
      'Sd ' + CvFmtFloat(StdNoi, 1) + ' to ' + CvFmtFloat(StdAvg, 1) +
      ', mean ' + CvFmtFloat(MeanAvg, 1) +
      ': the frames are one noise shifted, so only what moves fades.',
      'sd ' + CvFmtFloat(StdNoi, 1) + ' to ' + CvFmtFloat(StdAvg, 1),
      Plate, CvAccentBlue);
    AddCardParam(CardCount - 1, 'SHIFT', IntToStr(FShift));

    { ---- notes --------------------------------------------------------- }

    AddNote('Equalisation uses the cumulative distribution, so a flat result is ' +
      'the expected shape, not a guarantee: bins cannot be split, only merged.');
    AddNote('Correlation is 1 only for identical shapes after mean removal; ' +
      'intersection is a raw count that scales with image size, which is why it ' +
      'is reported without decimals.');
    AddNote('MinMaxLoc returns the first extreme in raster order. On a photograph ' +
      'the extremes are isolated pixels: mean and deviation describe the picture, ' +
      'min and max describe only its tail.');

    OutSide := 0;

    A.Free;
    RoiS.Free;
    BP.Free;
    Eq.Free;
    Tmp.Free;
    Mask.Free;
    B.Free;
  finally
    Lena.Free;
  end;

  Perf.Stop('build', 'page');
  Perf.Free;
end;

function CreatePage: TCVPage;
begin
  Result := TCV625Page.Create;
end;

end.
