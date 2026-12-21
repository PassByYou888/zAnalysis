unit _603_CvTool_FiltersPage;

{
  _603 - linear and rank order denoise filters.

  All five filters run on the same salt and pepper sample and are scored against
  the clean plate, so the page answers "which filter actually recovers the
  picture" with numbers instead of taste:

    box 5x5        linear average, cheapest, smears impulses into grey blobs
    median 5       rank order, removes impulses and keeps edges
    gaussian k9    linear with a gaussian kernel, soft but impulse sensitive
    bilateral d9   edge aware range kernel, keeps edges while smoothing flats

  Card 6 is the residual |noisy - median|, amplified, because the surviving
  structure (edges the median could not touch) is the honest way to show what a
  rank order filter leaves behind.

  Ported from S:\CVTool_Demo\_603_CvTool_Filters\CV603Page.pas.  What changed:
    * the unit name carries the demo prefix;
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone, the page only needs {$MODE DELPHI};
    * the gaussian chip now keeps its tap count odd, see CardParamChanged.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Blur,
  Z.MemoryRaster.CVTOOL.Bilateral,
  Z.MemoryRaster.CVTOOL.Gaussian,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV603Page = class(TCVPage)
  private
    { Every number below is a knob on the card that uses it. }
    FBoxK: Integer;
    FMedK: Integer;
    FGaussSize: Integer;
    FGaussSigma: Double;
    FBilRadius: Integer;
    FBilColor: Integer;
    FBilSpace: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

constructor TCV603Page.Create;
begin
  inherited Create('_603_CvTool_Filters', 'Denoise filters',
    'Box, median, gaussian and bilateral on one impulse-noise sample, scored against the clean plate.');
  FBoxK := 5;
  FMedK := 5;
  FGaussSize := 9;
  FGaussSigma := 2.4;
  FBilRadius := 9;
  FBilColor := 75;
  FBilSpace := 75;
end;

{ Each knob belongs to exactly one card, so the card index decides which field
  it lands in.  The surface rebuilds the page right after this returns. }
procedure TCV603Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'K') then
    begin
      if Index = 1 then
          FBoxK := EnsureRange(StrToIntDef(V, 5), 3, 15)
      else if Index = 2 then
        begin
          { A median window has to stay odd: the 15 percent step from 5 lands on
            6 and MedianBlur raises.  The chip is a knob for a human, so the page
            keeps the value legal instead of letting the click fail. }
          FMedK := EnsureRange(StrToIntDef(V, 5), 3, 15);
          if not Odd(FMedK) then
            begin
              if FMedK < 15 then
                  Inc(FMedK)
              else
                  Dec(FMedK);
            end;
        end;
    end
  else if SameText(Name, 'SIZE') then
    begin
      { The gaussian kernel has to stay odd: a 15 percent step from 9 lands on
        10, which GaussianBlurPlaneSquare rejects.  Same original defect as the
        overview page, fixed the same way. }
      FGaussSize := EnsureRange(StrToIntDef(V, 9), 3, 15);
      if not Odd(FGaussSize) then
        begin
          if FGaussSize < 15 then
              Inc(FGaussSize)
          else
              Dec(FGaussSize);
        end;
    end
  else if SameText(Name, 'SIGMA') then
      FGaussSigma := EnsureRange(StrToFloatDef(V, 2.4), 0.4, 6.0)
  else if SameText(Name, 'RADIUS') then
      FBilRadius := EnsureRange(StrToIntDef(V, 9), 3, 15)
  else if SameText(Name, 'SIGCOL') then
      FBilColor := EnsureRange(StrToIntDef(V, 75), 5, 200)
  else if SameText(Name, 'SIGSPACE') then
      FBilSpace := EnsureRange(StrToIntDef(V, 75), 5, 200);
end;

{ Mean squared error between two planes of identical size, in grey levels. }
function MeanSquaredError(const A, B: TRasterPlane8): Double;
var
  X, Y, D: Integer;
  RowA, RowB: PByteArray;
  Sum: Int64;
begin
  Result := 0;
  if (A = nil) or (B = nil) or A.IsEmpty or B.IsEmpty then
      Exit;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  Sum := 0;
  for Y := 0 to A.Height - 1 do
  begin
    RowA := PByteArray(A.ScanLine[Y]);
    RowB := PByteArray(B.ScanLine[Y]);
    for X := 0 to A.Width - 1 do
    begin
      D := Integer(RowA^[X]) - Integer(RowB^[X]);
      Sum := Sum + Int64(D) * D;
    end;
  end;
  Result := Sum / (A.Width * A.Height);
end;

{ Peak signal to noise ratio in dB for an 8 bit plane.  An exact match is
  reported as 99 dB instead of infinity so the value stays printable. }
function PSNR(const A, B: TRasterPlane8): Double;
var
  Mse: Double;
begin
  Mse := MeanSquaredError(A, B);
  if Mse <= 0 then
      Exit(99);
  Result := 10 * Log10((255 * 255) / Mse);
end;

{ Absolute difference of two planes, scaled and saturated, used to visualise
  what a filter failed to remove. }
function ResidualCard(const A, B: TRasterPlane8; const Gain: Double): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y, D: Integer;
  RowA, RowB, RowD: PByteArray;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(A.Width, A.Height, 0);
    for Y := 0 to A.Height - 1 do
    begin
      RowA := PByteArray(A.ScanLine[Y]);
      RowB := PByteArray(B.ScanLine[Y]);
      RowD := PByteArray(Dst.ScanLine[Y]);
      for X := 0 to A.Width - 1 do
      begin
        D := Abs(Integer(RowA^[X]) - Integer(RowB^[X]));
        D := Round(D * Gain);
        if D > 255 then
            D := 255;
        RowD^[X] := Byte(D);
      end;
    end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

procedure TCV603Page.Build;
var
  Noisy: TMRaster;
  NoisyPlane, CleanPlane: TRasterPlane8;
  BoxP, MedianP, GaussP: TRasterPlane8;
  BilateralP: TRasterPlane8;
  Perf: TCvPerfLog;
  PsnrBox, PsnrMedian, PsnrGauss, PsnrBilateral: Double;
begin
  Noisy := nil;
  NoisyPlane := nil;
  CleanPlane := nil;
  BoxP := nil;
  MedianP := nil;
  GaussP := nil;
  BilateralP := nil;
  Perf := TCvPerfLog.Create;
  try
    Noisy := CvLoadImage('cvtool_noisy.png');
    NoisyPlane := TRasterPlane8.Create;
    NoisyPlane.BuildFromRaster(Noisy, gmAverage);

    { The clean plate is only used as a reference for the scores; it never
      enters the filtered pipeline. }
    CleanPlane := TRasterPlane8.Create;
    CleanPlane.BuildFromRaster(CvLoadImage('cvtool_lena.png'), gmAverage);

    AddCard('Impulse source',
      'cvtool_noisy.png: the colour sample with 6 percent salt and pepper impulses. Every filter below sees exactly this plane.',
      'clean PSNR ' + CvFmtFloat(PSNR(NoisyPlane, CleanPlane), 2) + ' dB',
      NoisyPlane.ToRaster, CvAccent, True);

    Perf.Start;
    BoxP := BoxFilterPlane(NoisyPlane, FBoxK, FBoxK, True);
    Perf.Stop('box', '');
    PsnrBox := PSNR(BoxP, CleanPlane);
    AddCard('Box ' + IntToStr(FBoxK) + 'x' + IntToStr(FBoxK),
      'Normalised box: the cheapest smoother. Impulses survive as grey blobs because every neighbour contributes equally.',
      CvFmtMS(Perf.Item(0).Milliseconds) + '  ' + CvFmtFloat(PsnrBox, 2) + ' dB',
      BoxP.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'K', IntToStr(FBoxK));

    Perf.Start;
    MedianP := MedianBlurPlane(NoisyPlane, FMedK);
    Perf.Stop('median', '');
    PsnrMedian := PSNR(MedianP, CleanPlane);
    AddCard('Median ' + IntToStr(FMedK),
      'Rank order: an impulse can never be the median of a 25 pixel window, so salt and pepper vanish while edges stay put.',
      CvFmtMS(Perf.Item(1).Milliseconds) + '  ' + CvFmtFloat(PsnrMedian, 2) + ' dB',
      MedianP.ToRaster, CvAccentGreen);
    AddCardParam(CardCount - 1, 'K', IntToStr(FMedK));

    Perf.Start;
    GaussP := GaussianBlurPlaneSquare(NoisyPlane, FGaussSize, FGaussSigma);
    Perf.Stop('gauss', 'sigma');
    PsnrGauss := PSNR(GaussP, CleanPlane);
    AddCard('Gaussian k' + IntToStr(FGaussSize),
      'Separable gaussian, sigma 2.4: the reference linear blur. Smooth, but a 6 percent impulse rate still leaks through.',
      CvFmtMS(Perf.Item(2).Milliseconds) + '  ' + CvFmtFloat(PsnrGauss, 2) + ' dB',
      GaussP.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'SIZE', IntToStr(FGaussSize));
    AddCardParam(CardCount - 1, 'SIGMA', CvFmtFloat(FGaussSigma, 2));

    Perf.Start;
    BilateralP := TRasterPlane8.Create;
    BilateralFilterPlane(NoisyPlane, BilateralP, FBilRadius, FBilColor, FBilSpace);
    Perf.Stop('bilateral', 'sigma');
    PsnrBilateral := PSNR(BilateralP, CleanPlane);
    AddCard('Bilateral d' + IntToStr(FBilRadius),
      'Edge aware: the range kernel rejects neighbours that differ by more than sigma colour, so flat areas smooth and edges hold.',
      CvFmtMS(Perf.Item(3).Milliseconds) + '  ' + CvFmtFloat(PsnrBilateral, 2) + ' dB',
      BilateralP.ToRaster, CvAccentRose);
    AddCardParam(CardCount - 1, 'RADIUS', IntToStr(FBilRadius));
    AddCardParam(CardCount - 1, 'SIGCOL', IntToStr(FBilColor));
    AddCardParam(CardCount - 1, 'SIGSPACE', IntToStr(FBilSpace));

    AddCard('Median residual',
      '|noisy - median| scaled by 3: the white specks are the impulses the rank order filter removed. What is left is edge energy.',
      'gain x3', ResidualCard(NoisyPlane, MedianP, 3), CvAccentViolet);

    AddTag('Family');
    AddTag('Blur');
    AddTag('Bilateral');
    AddTag('Gaussian');

    AddMetric('NOISY_PSNR_DB', CvFmtFloat(PSNR(NoisyPlane, CleanPlane), 2));
    AddMetric('BOX5_PSNR_DB', CvFmtFloat(PsnrBox, 2));
    AddMetric('MEDIAN5_PSNR_DB', CvFmtFloat(PsnrMedian, 2));
    AddMetric('GAUSS9_PSNR_DB', CvFmtFloat(PsnrGauss, 2));
    AddMetric('BILATERAL9_PSNR_DB', CvFmtFloat(PsnrBilateral, 2));
    AddMetric('BOX5_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('MEDIAN5_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('GAUSS9_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('BILATERAL9_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('PSNR is measured against cvtool_lena.png converted with the same gmAverage policy, 512x512 on both sides.');
    AddNote('Box and median are the Blur unit; gaussian is the Gaussian unit; bilateral is the Bilateral unit. All three ingest grey planes.');
    AddNote('The bilateral entry point writes into a caller owned plane, so the demo allocates the destination before the call.');
  finally
    if BilateralP <> nil then DisposeObject(BilateralP);
    if GaussP <> nil then DisposeObject(GaussP);
    if MedianP <> nil then DisposeObject(MedianP);
    if BoxP <> nil then DisposeObject(BoxP);
    if CleanPlane <> nil then DisposeObject(CleanPlane);
    if NoisyPlane <> nil then DisposeObject(NoisyPlane);
    if Noisy <> nil then DisposeObject(Noisy);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV603Page.Create;
end;

end.
