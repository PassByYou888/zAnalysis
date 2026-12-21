unit _618_CvTool_ResamplePage;

{ _618 - resampling: what a kernel does to a signal, and what it cannot undo.

  Two units, one question each.

    Resize  declares four methods and publishes the sampling plan it builds.
            The page first shows the kernels on a 4x enlargement of a hard
            edge, then measures the only property that really separates them:
            whether a pattern finer than the destination Nyquist survives
            downscaling or turns into a beat. A 1 px stripe field has its whole
            energy above Nyquist at 0.27x, so a correct area average must
            flatten it to a near constant while a two tap sampler keeps the
            beat. The numbers on the cards are standard deviations, not an
            opinion about which kernel looks nicer.
    Pyr     halves and doubles with a fixed Gaussian, so pyrUp is not the
            inverse of pyrDown. The round trip error is measured on a
            photograph and drawn as a field, because "lossy" is a number.

  Both units are addressed at plane level: a grey plane has one channel, so
  there is no alpha question to answer and the measurement stays about
  resampling. }


{
  Ported from S:\CVTool_Demo\_618_CvTool_Resample\CV618Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Resize,
  Z.MemoryRaster.CVTOOL.Pyr,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV618Page = class(TCVPage)
  private
    { Knobs: the disc radius, the destination size that sets the alias ratio,
      and the column the thin line sits on. }
    FRadius: Integer;
    FDst: Integer;
    FLineX: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  METHOD_COUNT = 4;
  METHOD_NAMES: array [0 .. METHOD_COUNT - 1] of string =
    ('nearest', 'linear', 'area', 'cubic');

  { The downscale ratio used by every measurement on this page. 3.737 is
    deliberately not an integer: an integer ratio gives every destination cell
    the same footprint and hides the phase behaviour that area averaging exists
    to control. }
  STRIPE_SRC = 512;

var
  { 512 / StripeDst is the minification ratio every card on this page tests. }
  StripeDst: Integer;

constructor TCV618Page.Create;
begin
  inherited Create('_618_CvTool_Resample', 'Resampling: kernels, aliasing, pyramids',
    'Four resize methods on a 4x enlargement, the Nyquist test at 0.27x, ' +
    'thin line survival, and the measured pyrDown/pyrUp round trip.');
  FRadius := 17;
  FDst := 137;
  FLineX := 256;
end;

procedure TCV618Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'RADIUS') then
      FRadius := EnsureRange(StrToIntDef(V, 17), 6, 22)
  else if SameText(Name, 'DST') then
      FDst := EnsureRange(StrToIntDef(V, 137), 64, 256)
  else if SameText(Name, 'LINEX') then
      FLineX := EnsureRange(StrToIntDef(V, 256), 64, 448);
end;
{ ---- helpers ------------------------------------------------------------ }

function SubPlane(const Src: TRasterPlane8; const X0, Y0, W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Result.Pixel[X, Y] := Src.Pixel[X0 + X, Y0 + Y];
end;

{ A hard edged disc with no antialiasing: inside the disc is 255, outside is 0,
  and the boundary steps by whole pixels. This is the only source on the page
  that isolates the kernel from the input: cvtool_shapes.png is antialiased,
  so the edge already carries a ramp and every method looks smooth on it. }
function MakeHardDisc(const Size, Radius: Integer): TRasterPlane8;
var
  X, Y, CX: Integer;
  D2, R2: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Size, Size, 0);
  CX := Size div 2;
  R2 := Radius * Radius;
  for Y := 0 to Size - 1 do
    for X := 0 to Size - 1 do
      begin
        D2 := (X - CX) * (X - CX) + (Y - CX) * (Y - CX);
        if D2 <= R2 then
            Result.Pixel[X, Y] := 255;
      end;
end;

{ A vertical stripe field: 255 on even columns, 0 on odd ones. At 0.27x every
  surviving detail of this pattern is aliasing, which is exactly the signal the
  area kernel is supposed to remove. }
function MakeStripes(const W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      if (X and 1) = 0 then
          Result.Pixel[X, Y] := 255;
end;

{ A flat field with one white column: the thinnest possible feature. Whether it
  survives a 3.7x reduction separates "integrates the source" from "picks one
  source pixel and hopes". }
function MakeThinLine(const W, H, Background, LineX: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, Background);
  for Y := 0 to H - 1 do
    Result.Pixel[LineX, Y] := 255;
end;

procedure MeanStdOf(const Plane: TRasterPlane8; out Mean, Std: Double);
var
  X, Y, N: Integer;
  Sum, SumSq, V: Double;
begin
  Sum := 0;
  SumSq := 0;
  N := 0;
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := Plane.Pixel[X, Y];
        Sum := Sum + V;
        SumSq := SumSq + V * V;
        Inc(N);
      end;
  if N = 0 then
    begin
      Mean := 0;
      Std := 0;
      Exit;
    end;
  Mean := Sum / N;
  Std := Sqrt(Max(0.0, SumSq / N - Mean * Mean));
end;

function PeakOf(const Plane: TRasterPlane8): Integer;
var
  X, Y, V, Best: Integer;
begin
  Best := 0;
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        V := Plane.Pixel[X, Y];
        if V > Best then Best := V;
      end;
  Result := Best;
end;

{ Tiles planes into one sheet. A tile that is not already the cell size is
  resampled by nearest neighbour: the cells exist to compare whole images, so
  their internal sampling must not add a second interpolation on top of the one
  the card is about. }
function TileSheet(const Tiles: array of TRasterPlane8;
  const Cols, Cell, Gap: Integer): TMRaster;
var
  Rows, I, X, Y, OX, OY, SX, SY, V: Integer;
  Sheet: TMRaster;
  T: TRasterPlane8;
begin
  Rows := (Length(Tiles) + Cols - 1) div Cols;
  Sheet := TMRaster.Create;
  Sheet.SetSize(Cols * Cell + (Cols + 1) * Gap,
    Rows * Cell + (Rows + 1) * Gap);
  for Y := 0 to Sheet.Height - 1 do
    for X := 0 to Sheet.Width - 1 do
      Sheet.Pixel[X, Y] := RColor(18, 21, 32);
  for I := 0 to High(Tiles) do
    begin
      T := Tiles[I];
      OX := Gap + (I mod Cols) * (Cell + Gap);
      OY := Gap + (I div Cols) * (Cell + Gap);
      for Y := 0 to Cell - 1 do
        begin
          SY := Y * T.Height div Cell;
          for X := 0 to Cell - 1 do
            begin
              SX := X * T.Width div Cell;
              V := T.Pixel[SX, SY];
              Sheet.Pixel[OX + X, OY + Y] := RColor(V, V, V);
            end;
        end;
    end;
  Result := Sheet;
end;

{ Absolute difference of two planes, painted on a square root scale so that a
  one level difference is already visible: the round trip residue of a good
  pyramid is small everywhere and would vanish on a linear ramp. }
function DiffField(const A, B: TRasterPlane8; out MaxD, MeanD: Double): TMRaster;
var
  X, Y, N, D: Integer;
  Sum, Show: Double;
begin
  Result := TMRaster.Create;
  Result.SetSize(A.Width, A.Height);
  MaxD := 0;
  Sum := 0;
  N := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := Abs(A.Pixel[X, Y] - B.Pixel[X, Y]);
        if D > MaxD then MaxD := D;
        Sum := Sum + D;
        Inc(N);
        if D = 0 then
            Result.Pixel[X, Y] := RColor(12, 16, 30)
        else
          begin
            Show := Sqrt(Min(1.0, D / 255));
            Result.Pixel[X, Y] := RColor(Round(255 * Show), Round(90 * Show),
              Round(30 * Show));
          end;
      end;
  if N > 0 then MeanD := Sum / N else MeanD := 0;
end;

function RmseOf(const A, B: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  Sum, D: Double;
begin
  Sum := 0;
  N := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := A.Pixel[X, Y] - B.Pixel[X, Y];
        Sum := Sum + D * D;
        Inc(N);
      end;
  if N = 0 then
      Result := 0
  else
      Result := Sqrt(Sum / N);
end;

function StdOfPlane(const P: TRasterPlane8): Double;
var
  M, S: Double;
begin
  MeanStdOf(P, M, S);
  Result := S;
end;

procedure TCV618Page.Build;
var
  Lena: TMRaster;
  Gray, Disc, Stripe, Thin: TRasterPlane8;
  Kernels, Aliasing, Lines, Levels, Pyr: array of TRasterPlane8;
  Base, Scaled, Back, Prev: TRasterPlane8;
  ErrorField: TMRaster;
  I, M: Integer;
  NMean, NStd, LMean, LStd, AMean, AStd: Double;
  NearestPeak, LinearPeak, AreaPeak: Integer;
  MaxD, MeanD, Rmse, Psnr, MaxCubicDelta: Double;
  LevelStd: array [0 .. 4] of Double;
  DiffL, DiffM: Double;
  Perf: TCvPerfLog;
begin
  Lena := nil;
  Gray := nil;
  Disc := nil;
  Stripe := nil;
  Thin := nil;
  Back := nil;
  Prev := nil;
  ErrorField := nil;
  Kernels := nil;
  Aliasing := nil;
  Lines := nil;
  Levels := nil;
  Pyr := nil;
  Perf := TCvPerfLog.Create;
  try
    Lena := CvLoadImage('cvtool_lena.png');
    Gray := TRasterPlane8.Create;
    Gray.BuildFromRaster(Lena, gmAverage);
    AddTag('Resize');
    AddTag('Pyr');

    { ---- card 1: the four kernels on a 4x enlargement ------------------- }

    { A 48 px hard edged disc grown four times. Four times is the smallest
      factor at which a nearest neighbour block reads as a square rather than as
      a one pixel shift in a screenshot that has itself been scaled. The
      antialiased edge of cvtool_shapes.png was tried first and is useless here:
      its ramp already smooths every kernel into the same soft arc. }
    StripeDst := FDst;
    Disc := MakeHardDisc(48, FRadius);
    SetLength(Kernels, METHOD_COUNT);
    for M := 0 to METHOD_COUNT - 1 do
      begin
        Perf.Start;
        Kernels[M] := ResizePlane(Disc, 192, 192, TCVTOOLResizeMethod(M));
        Perf.Stop('resize-up-' + METHOD_NAMES[M], '48 -> 192');
      end;
    { Cubic is not separable from its ringing on an 8 bit target: values that
      overshoot are clamped at 0 and 255, so the honest measure is how far cubic
      and linear disagree, not how far either exceeds the source range. }
    MaxCubicDelta := 0;
    for I := 0 to 192 * 192 - 1 do
      if Abs(Int64(Kernels[3].Pixel[I mod 192, I div 192]) -
        Kernels[1].Pixel[I mod 192, I div 192]) > MaxCubicDelta then
          MaxCubicDelta := Abs(Int64(Kernels[3].Pixel[I mod 192, I div 192]) -
            Kernels[1].Pixel[I mod 192, I div 192]);

    AddCard('Four kernels, 4x enlargement of a hard edge',
      'A 48 px hard edged disc grown to 192, no antialiasing in the source so ' +
      'the kernel is the only thing that can smooth it. nearest repeats whole ' +
      'pixels and the circle becomes a staircase of 4 px squares; linear ramps ' +
      'the step; cubic adds a wider lobe that the 8 bit clamp cuts off; area ' +
      'degenerates to nearest, because averaging has no meaning when a ' +
      'destination cell is smaller than a source pixel. cubic and linear differ ' +
      'by up to ' + CvFmtFloat(MaxCubicDelta, 0) + ' levels, which is the size ' +
      'of that lobe after clamping.',
      'cubic vs linear ' + CvFmtFloat(MaxCubicDelta / 255 * 100, 1) + '%',
      TileSheet(Kernels, 2, 192, 8), CvAccentCyan);
    AddCardParam(CardCount - 1, 'RADIUS', IntToStr(FRadius));

    { ---- card 2: the Nyquist test -------------------------------------- }

    Stripe := MakeStripes(STRIPE_SRC, STRIPE_SRC);
    SetLength(Aliasing, 4);
    { A 1:1 crop of the source so the reader sees what the pattern really is
      before seeing what each kernel claims it is. }
    Aliasing[0] := SubPlane(Stripe, 0, 0, StripeDst, StripeDst);
    for M := 0 to 2 do
      begin
        Perf.Start;
        Aliasing[M + 1] := ResizePlane(Stripe, StripeDst, StripeDst,
          TCVTOOLResizeMethod(M));
        Perf.Stop('resize-0.27-' + METHOD_NAMES[M], '512 -> 137');
      end;
    MeanStdOf(Aliasing[1], NMean, NStd);
    MeanStdOf(Aliasing[2], LMean, LStd);
    MeanStdOf(Aliasing[3], AMean, AStd);

    AddCard('Stripes at ' + CvFmtFloat(STRIPE_SRC / StripeDst, 2) + 'x: who averages',
      'Every feature of this source is finer than the destination Nyquist, so ' +
      'the correct answer is a flat grey of 127.5 and any residual contrast is ' +
      'alias. Top left is a 1:1 crop of the source, top right is nearest, ' +
      'bottom left is linear, bottom right is area. area returns sigma ' +
      CvFmtFloat(AStd, 2) + ' (the ' + CvFmtFloat(STRIPE_SRC / StripeDst, 3) + ' ratio still leaves a phase residue), ' +
      'linear keeps ' + CvFmtFloat(LStd, 2) + ' because two taps cannot cover a ' +
      CvFmtFloat(STRIPE_SRC / StripeDst, 1) + ' px cell, and nearest keeps ' + CvFmtFloat(NStd, 2) + ' by simply ' +
      'dropping seven of every eight columns.',
      'sigma  area ' + CvFmtFloat(AStd, 2) + ' / linear ' + CvFmtFloat(LStd, 2) +
      ' / nearest ' + CvFmtFloat(NStd, 2),
      TileSheet(Aliasing, 2, 160, 8), CvAccentGreen);
    AddCardParam(CardCount - 1, 'DST', IntToStr(FDst));

    { ---- card 3: thin line survival ------------------------------------ }

    { Background 60 rather than 30: the card background is already a dark navy,
      and a 30 level field against it reads as an empty cell. 60 is visibly grey
      and still leaves the 255 column four stops brighter. }
    Thin := MakeThinLine(STRIPE_SRC, STRIPE_SRC, 60, FLineX);
    SetLength(Lines, 3);
    for M := 0 to 2 do
      begin
        Perf.Start;
        Lines[M] := ResizePlane(Thin, StripeDst, StripeDst,
          TCVTOOLResizeMethod(M));
        Perf.Stop('resize-line-' + METHOD_NAMES[M], 'one column at 0.27x');
      end;
    NearestPeak := PeakOf(Lines[0]);
    LinearPeak := PeakOf(Lines[1]);
    AreaPeak := PeakOf(Lines[2]);

    AddCard('One bright column, reduced ' + CvFmtFloat(STRIPE_SRC / StripeDst, 2) + 'x',
      'Background is 60, the column is 255. Left to right: nearest, linear, ' +
      'area. A destination cell covers ' + CvFmtFloat(STRIPE_SRC / StripeDst, 1) + ' source columns, so only a kernel that ' +
      'integrates the source keeps the feature: area reads ' + IntToStr(AreaPeak) +
      ', close to ' + CvFmtFloat((255 + 60 * ((STRIPE_SRC / StripeDst) - 1)) / (STRIPE_SRC / StripeDst), 0) + '. nearest reads ' + IntToStr(NearestPeak) +
      ': the column is either sampled or lost, and at ' + CvFmtFloat(STRIPE_SRC / StripeDst, 3) + ' most destination ' +
      'columns miss it, so the line appears dotted or not at all. linear reads ' +
      'up to ' + IntToStr(LinearPeak) + ' when a tap falls near the column ' +
      'centre, and less when it does not, which is the inconsistency that makes ' +
      'it the wrong default for minification.',
      'peak  nearest ' + IntToStr(NearestPeak) + ' / linear ' + IntToStr(LinearPeak) +
      ' / area ' + IntToStr(AreaPeak),
      TileSheet(Lines, 3, 160, 8), CvAccentRose);
    AddCardParam(CardCount - 1, 'LINEX', IntToStr(FLineX));

    { ---- card 4: the pyramid ------------------------------------------- }

    SetLength(Pyr, 5);
    SetLength(Levels, 5);
    Pyr[0] := Gray;
    for I := 0 to 4 do
      begin
        Perf.Start;
        if I > 0 then
            Pyr[I] := PyrDownPlane(Pyr[I - 1]);
        Perf.Stop('pyr-down-' + IntToStr(I), IntToStr(Pyr[I].Width) + ' px');
        LevelStd[I] := StdOfPlane(Pyr[I]);
        Levels[I] := ResizePlane(Pyr[I], 170, 170, rmArea);
      end;

    AddCard('pyrDown, four levels, 512 to 32',
      'Each level is shown at a common 170 px cell, so the card compares content ' +
      'rather than size; the real sizes are 512, 256, 128, 64 and 32. The ' +
      'standard deviation falls only from ' + CvFmtFloat(LevelStd[0], 2) + ' to ' +
      CvFmtFloat(LevelStd[4], 2) + ', because almost all of a photograph''s ' +
      'variance is low frequency and every step keeps it. What each step removes ' +
      'is the top octave of detail, which is why the picture stays recognisable ' +
      'while its edges soften. That is a property of the fixed 5 tap kernel, not ' +
      'an accident of the resampler, and it is also why the sequence cannot be ' +
      'inverted.',
      'sigma ' + CvFmtFloat(LevelStd[0], 1) + ' -> ' + CvFmtFloat(LevelStd[4], 1),
      TileSheet(Levels, 3, 170, 8), CvAccentBlue);

    { ---- card 5: the round trip ---------------------------------------- }

    { The down chain already exists as Pyr[4]; only the up chain needs its own
      intermediate objects, and each of them is released as soon as the next
      level replaces it. }
    Back := Pyr[4];
    for I := 1 to 4 do
      begin
        Prev := Back;
        Back := PyrUpPlane(Prev);
        if Prev <> Pyr[4] then
            DisposeObject(Prev);
      end;
    Rmse := RmseOf(Gray, Back);
    if Rmse > 0 then
        Psnr := 20 * Log10(255 / Rmse)
    else
        Psnr := 99;

    Base := ResizePlane(Gray, 256, 256, rmArea);
    Scaled := ResizePlane(Back, 256, 256, rmArea);
    AddCard('pyrDown/pyrUp round trip',
      'The source returns at the right size but visibly softer: RMSE ' +
      CvFmtFloat(Rmse, 2) + ' levels, PSNR ' + CvFmtFloat(Psnr, 2) + ' dB. ' +
      'Left is the original at 256 px, right is the round trip. Four low pass ' +
      'steps throw away the detail that pyrUp can only interpolate, never ' +
      'reconstruct, which is why the price is paid on every edge in the picture. ' +
      'A tracker that matches across pyramid levels must compare two images that ' +
      'went through the same number of levels, not one that did and one that did ' +
      'not.',
      'RMSE ' + CvFmtFloat(Rmse, 2) + '  PSNR ' + CvFmtFloat(Psnr, 1) + 'dB',
      TileSheet([Base, Scaled], 2, 256, 8), CvAccentLime);

    { ---- card 6: the error field at full size -------------------------- }

    ErrorField := DiffField(Gray, Back, DiffL, DiffM);
    MaxD := DiffL;
    MeanD := DiffM;

    AddCard('Round trip error at full resolution',
      'The same residue as card 5, drawn at 512 px on a square root scale so its ' +
      'structure is readable: the low pass cannot be undone, and the error sits ' +
      'exactly on high frequency detail. Mean absolute error ' +
      CvFmtFloat(MeanD, 3) + ' levels, peak ' + CvFmtFloat(MaxD, 0) + '. A mean ' +
      'this small next to a peak this large is the signature of an error that is ' +
      'spatially sparse rather than uniformly wrong.',
      'mean ' + CvFmtFloat(MeanD, 2) + ' / peak ' + CvFmtFloat(MaxD, 0),
      ErrorField, CvAccentViolet);

    AddMetric('RESIZE_METHODS', IntToStr(METHOD_COUNT));
    AddMetric('ALIAS_RATIO', CvFmtFloat(STRIPE_SRC / StripeDst, 4));
    AddMetric('ALIAS_SIGMA_AREA', CvFmtFloat(AStd, 3));
    AddMetric('ALIAS_SIGMA_LINEAR', CvFmtFloat(LStd, 3));
    AddMetric('ALIAS_SIGMA_NEAREST', CvFmtFloat(NStd, 3));
    AddMetric('LINE_PEAK_AREA', IntToStr(AreaPeak));
    AddMetric('LINE_PEAK_LINEAR', IntToStr(LinearPeak));
    AddMetric('LINE_PEAK_NEAREST', IntToStr(NearestPeak));
    AddMetric('PYR_SIGMA_L0', CvFmtFloat(LevelStd[0], 3));
    AddMetric('PYR_SIGMA_L4', CvFmtFloat(LevelStd[4], 3));
    AddMetric('PYR_RMSE', CvFmtFloat(Rmse, 3));
    AddMetric('PYR_PSNR', CvFmtFloat(Psnr, 2));
    AddMetric('PYR_MAX_ERROR', CvFmtFloat(MaxD, 0));
    AddMetric('CUBIC_VS_LINEAR_PCT', CvFmtFloat(MaxCubicDelta / 255 * 100, 2));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('Every measurement is plane level: one grey channel, no alpha, so a ' +
      'number can only mean resampling.');
    AddNote('The 0.27x ratio is intentionally non integer; an integer ratio ' +
      'would give every destination cell the same footprint and hide the phase ' +
      'behaviour area averaging exists to control.');

    { Cards own their rasters, so the arrays that fed them are released here. }
    ErrorField := nil;
  finally
    DisposeObject(Lena);
    DisposeObject(Gray);
    DisposeObject(Disc);
    DisposeObject(Stripe);
    DisposeObject(Thin);
    if ErrorField <> nil then DisposeObject(ErrorField);
    for I := 0 to High(Kernels) do DisposeObject(Kernels[I]);
    for I := 0 to High(Aliasing) do DisposeObject(Aliasing[I]);
    for I := 0 to High(Lines) do DisposeObject(Lines[I]);
    for I := 0 to High(Levels) do DisposeObject(Levels[I]);
    for I := 1 to High(Pyr) do
      if Pyr[I] <> nil then DisposeObject(Pyr[I]);
    if Back <> Pyr[4] then DisposeObject(Back);
    DisposeObject(Base);
    DisposeObject(Scaled);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV618Page.Create;
end;

end.
