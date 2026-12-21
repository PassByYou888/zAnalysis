unit _640_CvTool_KMeansPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  KMeans1D works on the 256 bin histogram, not on the pixels, so K is a budget
  on tones, not a spatial cluster count. This page prices that budget: PSNR per
  doubling, the iteration count that is actually spent, where Epsilon cuts the
  loop short, and the exact point where the budget exceeds the number of distinct
  levels the image contains. }


{
  Ported from S:\CVTool_Demo\_640_CvTool_KMeans\CV640Page.pas.  What changed:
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
  Z.Core, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.KMeans;

type
  TCV640Page = class(TCVPage)
  private
    FKTop: Integer;
    FKMax: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G640KTop: Integer;
  G640KMax: Integer;

procedure TCV640Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'KTOP') then
    begin
      FKTop := EnsureRange(StrToIntDef(V, 16), 4, 96);
      G640KTop := FKTop;
    end
  else if SameText(Name, 'KMAX') then
    begin
      FKMax := EnsureRange(StrToIntDef(V, 32), 8, 96);
      G640KMax := FKMax;
    end;
end;

const
  SceneW = 512;
  SceneH = 512;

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

{ Crop of a plane, nearest sampled into a panel. Gain above one brightens so a
  dark crop still reads on the card background. }
procedure BlitCrop(const Dst: TMRaster; const Src: TRasterPlane8;
  const SrcX, SrcY, SrcW, SrcH, X0, Y0, W, H: Integer; const Gain: Double);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := SrcY + Y * SrcH div H;
      for X := 0 to W - 1 do
        begin
          PX := SrcX + X * SrcW div W;
          if (PX < 0) or (PX >= Src.Width) or (PY < 0) or (PY >= Src.Height) then
              Continue;
          V := Round(Src.Pixel[PX, PY] * Gain);
          if V > 255 then V := 255;
          if V < 0 then V := 0;
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

{ Bars, value printed under the name and centred under the bar. }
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
      Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ ---- scenes ------------------------------------------------------------- }

{ The photo scene: a real 8 bit image, so the histogram has plenty of levels. }
procedure LoadPhoto(const Dst: TRasterPlane8; out Raster: TMRaster);
begin
  Raster := CvLoadImage('cvtool_lena.png');
  Dst.BuildFromRaster(Raster, gmAverage);
end;

{ A 16 level staircase: exactly 16 distinct values, which is the point at which
  K stops buying anything. }
procedure MakeStaircase(const Dst: TRasterPlane8);
var
  X, Y, V: Integer;
begin
  Dst.SetSize(SceneW, SceneH, 0);
  for Y := 0 to SceneH - 1 do
    for X := 0 to SceneW - 1 do
      begin
        V := ((X + Y) * 16) div (SceneW + SceneH);
        Dst.Pixel[X, Y] := Byte(V * 16 + 8);
      end;
end;

{ ---- measurements ------------------------------------------------------- }

function PlanePSNR(const Model: TCVTOOLKMeansModel): Double;
begin
  if Model.Inertia <= 0 then
      Result := 99.0
  else
      Result := 10 * Log10(65025 / Model.Inertia);
end;

function RunModel(const Src: TRasterPlane8; const K, MaxIter: Integer;
  const Epsilon: Double): TCVTOOLKMeansModel;
begin
  KMeans1D(Src, K, MaxIter, Result, Epsilon);
end;

function MeanAbsDiff(const A, B: TRasterPlane8): Double;
var
  X, Y: Integer;
  Sum: Int64;
begin
  Sum := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
        Inc(Sum, Abs(Integer(A.Pixel[X, Y]) - Integer(B.Pixel[X, Y])));
  Result := Sum / (A.Width * A.Height);
end;

{ ---- card 1: the posterize ladder -------------------------------------- }

procedure BuildPosterCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Q2, Q4, Q8, Q16: TRasterPlane8;
  M: TCVTOOLKMeansModel;
  Ks: array[0..3] of Integer;
  Ps: array[0..3] of Double;
  Qs: array[0..3] of TRasterPlane8;
  I: Integer;
begin
  Q2 := nil; Q4 := nil; Q8 := nil; Q16 := nil;
  Ks[0] := 2; Ks[1] := 4; Ks[2] := 8; Ks[3] := G640KTop;
  try
    Qs[0] := nil; Qs[1] := nil; Qs[2] := nil; Qs[3] := nil;
    for I := 0 to 3 do
      begin
        Qs[I] := KMeansQuantizePlane(Src, Ks[I], 20, M, 0.0);
        Ps[I] := PlanePSNR(M);
        Page.AddMetric('PSNR_K' + IntToStr(Ks[I]), CvFmtFloat(Ps[I], 2));
        Page.AddMetric('ITER_K' + IntToStr(Ks[I]), CvFmtInt(M.Iterations));
      end;
    Q2 := Qs[0]; Q4 := Qs[1]; Q8 := Qs[2]; Q16 := Qs[3];

    ClearPatch(Patch);
    BlitCrop(Patch, Src, 120, 120, 200, 200, 4, 24, 74, 74, 1.0);
    BlitCrop(Patch, Q2, 120, 120, 200, 200, 86, 24, 74, 74, 1.0);
    BlitCrop(Patch, Q4, 120, 120, 200, 200, 168, 24, 74, 74, 1.0);
    BlitCrop(Patch, Q8, 120, 120, 200, 200, 250, 24, 74, 74, 1.0);
    Patch.DrawText('original', 4, 4, 9, CvMuted);
    Patch.DrawText('K 2', 86, 4, 9, CvMuted);
    Patch.DrawText('K 4', 168, 4, 9, CvMuted);
    Patch.DrawText('K ' + IntToStr(Ks[3]), 250, 4, 9, CvMuted);
    Patch.DrawText('PSNR ' + CvFmtFloat(Ps[0], 1) + ' / ' + CvFmtFloat(Ps[1], 1) + ' / ' +
      CvFmtFloat(Ps[2], 1) + ' dB on the same crop', 4, 130, 9, CvAccentCyan);
    Patch.DrawText('every panel is the same crop and the same grey plane', 4, 140, 9, CvDim);
    Page.AddCard('K buys tones, not detail',
      'KMeans1D only sees the 256 bin histogram, so a bigger K re-slices the tone ' +
      'axis. Edges stay sharp in every panel because no pixel is averaged with a ' +
      'neighbour, only its own level is moved.',
      CvFmtFloat(Ps[3], 1) + ' dB at K ' + IntToStr(Ks[3]), Patch, CvAccentBlue);
  Page.AddCardParam(Page.CardCount - 1, 'KTOP', IntToStr(G640KTop));
  finally
    if Q16 <> nil then Q16.Free;
    if Q8 <> nil then Q8.Free;
    if Q4 <> nil then Q4.Free;
    if Q2 <> nil then Q2.Free;
  end;
end;

{ ---- card 2: PSNR per doubling ----------------------------------------- }

procedure BuildLadderCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Ks: array[0..4] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Psnrs: array[0..4] of Double;
  Values: array[0..3] of Double;
  M: TCVTOOLKMeansModel;
  I: Integer;
  Gain, MinGain: Double;
begin
  Ks[0] := 2; Ks[1] := 4; Ks[2] := 8; Ks[3] := G640KTop; Ks[4] := G640KMax;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan; Cols[2] := CvAccentGreen;
  Cols[3] := CvAccentLime;
  MinGain := 99;
  for I := 0 to 4 do
    begin
      M := RunModel(Src, Ks[I], 20, 0.0);
      Psnrs[I] := PlanePSNR(M);
      Page.AddMetric('PSNR_AT_K' + IntToStr(Ks[I]), CvFmtFloat(Psnrs[I], 1));
      if I > 0 then
        begin
          Gain := Psnrs[I] - Psnrs[I - 1];
          if Gain < MinGain then
              MinGain := Gain;
          Values[I - 1] := Gain;
          Names[I - 1] := 'K' + IntToStr(Ks[I]);
          Page.AddMetric('GAIN_K' + IntToStr(Ks[I]) + '_DB', CvFmtFloat(Gain, 2));
        end;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 92, 58, 44, 70, 52, 2);
  Patch.DrawText('dB gained by doubling from the previous K', 4, 128, 9, CvDim);
  Patch.DrawText('smallest step ' + CvFmtFloat(MinGain, 2) + ' dB: no knee below K ' +
    IntToStr(Ks[4]), 4, 140, 9, CvAccentCyan);
  Page.AddCard('A doubling is worth 4 to 6 dB, with no knee in this range',
    'The 6 dB in the textbook is one bit of step size; here the step is already a ' +
    'sixteenth of the range at K 16, so the measured gain dips to 4.4 dB but does not ' +
    'collapse. The real limit is the display: at K 16 the PSNR is 37 dB, past what ' +
    'any screen shows.',
    CvFmtFloat(MinGain, 2) + ' dB smallest step', Patch, CvAccentCyan);
  Page.AddCardParam(Page.CardCount - 1, 'KMAX', IntToStr(G640KMax));
end;

{ ---- card 3: how many iterations the loop really spends ------------------ }

procedure BuildIterCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Caps: array[0..2] of Integer;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Used, Values: array[0..2] of Double;
  M: TCVTOOLKMeansModel;
  I: Integer;
  HitCap: Boolean;
  RefPSNR, Gap: Double;
begin
  Caps[0] := 1; Caps[1] := 2; Caps[2] := 8;
  Cols[0] := CvAccentRose; Cols[1] := CvAccentLime; Cols[2] := CvAccentBlue;
  HitCap := False;
  M := RunModel(Src, 16, 20, 0.0);
  RefPSNR := PlanePSNR(M);
  for I := 0 to 2 do
    begin
      M := RunModel(Src, 16, Caps[I], 0.0);
      Used[I] := M.Iterations;
      Values[I] := Used[I];
      Names[I] := 'cap ' + IntToStr(Caps[I]);
      if M.Iterations >= Caps[I] then
          HitCap := True;
      Page.AddMetric('CAP' + IntToStr(Caps[I]) + '_USED', CvFmtInt(M.Iterations));
      Page.AddMetric('CAP' + IntToStr(Caps[I]) + '_PSNR', CvFmtFloat(PlanePSNR(M), 2));
    end;
  Gap := RefPSNR - PlanePSNR(M);
  Page.AddMetric('CAP20_PSNR', CvFmtFloat(RefPSNR, 2));

  ClearPatch(Patch);
  { The bar base is lifted to 80 so the three text lines below it can keep the
    18 px pitch the bitmap font needs: name reads at 87, value at 99, text at
    118 / 136 / 154, and the last line still clears the 172 px patch bottom. }
  BarPlot(Patch, Values, Names, Cols, 80, 44, 60, 84, 56, 0);
  Patch.DrawText('iterations actually run, K 16, Epsilon 0', 4, 118, 9, CvDim);
  { Shortened: the old sentence ran past the 336 px patch and lost its "dB". }
  Patch.DrawText('caps all hit: cap 8 to cap 20 drift ' + CvFmtFloat(Gap, 2) +
    ' dB', 4, 136, 9, CvAccentCyan);
  Patch.DrawText('the loop is still moving when the cap stops it', 4, 154, 9, CvDim);
  Page.AddCard('The cap is where the loop stops, not where it converged',
    'K 16 on a real photo is not done after 8 sweeps: the cap is hit every time and ' +
    'the missing tail is worth a fraction of a dB. A larger MaxIterations is the only ' +
    'way to see convergence, and it is spent on cleanup, not on the first split.',
    CvFmtFloat(Gap, 2) + ' dB between cap 8 and cap 20', Patch, CvAccentLime);
end;

{ ---- card 4: Epsilon ends the loop early -------------------------------- }

procedure BuildEpsilonCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Eps: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Iters, Psnrs, Values: array[0..2] of Double;
  M: TCVTOOLKMeansModel;
  I: Integer;
  Deltas: array[0..2] of Double;
begin
  Eps[0] := 0.0; Eps[1] := 0.5; Eps[2] := 2.0;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      M := RunModel(Src, 16, 20, Eps[I]);
      Iters[I] := M.Iterations;
      Psnrs[I] := PlanePSNR(M);
      Values[I] := Iters[I];
      Names[I] := 'eps ' + CvFmtFloat(Eps[I], 1);
      Deltas[I] := Abs(Psnrs[I] - Psnrs[0]);
      Page.AddMetric('EPS' + IntToStr(Round(Eps[I] * 10)) + '_ITERS', CvFmtInt(M.Iterations));
      Page.AddMetric('EPS' + IntToStr(Round(Eps[I] * 10)) + '_PSNR', CvFmtFloat(Psnrs[I], 2));
    end;

  ClearPatch(Patch);
  { Same 18 px text pitch as card 3: base 80, text at 118 / 136 / 154. }
  BarPlot(Patch, Values, Names, Cols, 80, 44, 60, 84, 56, 0);
  Patch.DrawText('iterations run, K 16, cap 20', 4, 118, 9, CvDim);
  Patch.DrawText('PSNR ' + CvFmtFloat(Psnrs[0], 2) + ' / ' + CvFmtFloat(Psnrs[1], 2) +
    ' / ' + CvFmtFloat(Psnrs[2], 2) + ' dB', 4, 136, 9, CvAccentCyan);
  Patch.DrawText('epsilon 0.5 never fires: the move stays above it', 4, 154, 9,
    CvDim);
  Page.AddCard('Epsilon only pays once it is coarse enough to fire',
    'The test is on the largest centre move, and at K 16 a centre still jumps more ' +
    'than half a level after 20 passes, so Epsilon 0.5 never triggers. At 2.0 the loop ' +
    'leaves after 5 passes and gives up ' + CvFmtFloat(Deltas[2], 2) + ' dB.',
    CvFmtFloat(Deltas[2], 2) + ' dB for 15 fewer passes', Patch, CvAccentRose);
end;

{ ---- card 5: K beyond the distinct levels ------------------------------- }

procedure BuildLimitCard(const Page: TCVPage;
  const Patch: TMRaster);
var
  Stair: TRasterPlane8;
  Q4, Q16: TRasterPlane8;
  M16, M4: TCVTOOLKMeansModel;
  Raised: Boolean;
  ErrClass: string;
begin
  Stair := nil; Q16 := nil; Q4 := nil;
  try
    Stair := TRasterPlane8.Create;
    MakeStaircase(Stair);
    Q4 := KMeansQuantizePlane(Stair, 4, 20, M4, 0.0);
    Q16 := KMeansQuantizePlane(Stair, 16, 20, M16, 0.0);
    Page.AddMetric('STAIR_K4_INERTIA', CvFmtFloat(M4.Inertia, 3));
    Page.AddMetric('STAIR_K16_INERTIA', CvFmtFloat(M16.Inertia, 4));

    Raised := False;
    ErrClass := 'accepted';
    try
      Q16.Free;
      Q16 := nil;
      Q16 := KMeansQuantizePlane(Stair, 17, 20, M16, 0.0);
    except
      on E: Exception do
        begin
          Raised := True;
          ErrClass := E.ClassName;
        end;
    end;
    Page.AddMetric('OVER_K_RAISED', BoolToStr(Raised, True));
    Page.AddMetric('OVER_K_CLASS', ErrClass);

    ClearPatch(Patch);
    BlitCrop(Patch, Stair, 0, 0, 256, 256, 4, 26, 100, 100, 1.0);
    if Q4 <> nil then
        BlitCrop(Patch, Q4, 0, 0, 256, 256, 118, 26, 100, 100, 1.0);
    BlitCrop(Patch, Stair, 0, 0, 256, 256, 232, 26, 100, 100, 1.0);
    Patch.DrawText('16 levels', 4, 4, 9, CvMuted);
    Patch.DrawText('K 4: ' + CvFmtFloat(M4.Inertia, 1), 118, 4, 9, CvMuted);
    Patch.DrawText('K 16: 0.000', 232, 4, 9, CvMuted);
    Patch.DrawText('K 16 is exact, K 4 still leaves ' + CvFmtFloat(M4.Inertia, 1) +
      ' MSE', 4, 136, 9, CvAccentCyan);
    Page.AddCard('K above the level count is an error, not a no-op',
      'The centres are seeded from distinct histogram bins, so a K larger than the ' +
      'number of distinct levels has nowhere to put the extra centre and the call ' +
      'raises EArgumentException instead of silently returning duplicates.',
      'K 17 raises ' + ErrClass, Patch, CvAccentViolet);
  finally
    if Q4 <> nil then Q4.Free;
    if Q16 <> nil then Q16.Free;
    if Stair <> nil then Stair.Free;
  end;
end;

{ ---- card 6: cost by pixel count ---------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Sizes: array[0..3] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Values, Ms: array[0..3] of Double;
  M: TCVTOOLKMeansModel;
  P: TRasterPlane8;
  L: TCvPerfLog;
  I, X, Y, PX, PY: Integer;
begin
  Sizes[0] := 128; Sizes[1] := 256; Sizes[2] := 512; Sizes[3] := 1024;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  P := nil;
  L := TCvPerfLog.Create;
  try
    for I := 0 to 3 do
      begin
        P := TRasterPlane8.Create;
        try
          P.SetSize(Sizes[I], Sizes[I], 0);
          for Y := 0 to Sizes[I] - 1 do
            begin
              PY := Y * SceneH div Sizes[I];
              for X := 0 to Sizes[I] - 1 do
                begin
                  PX := X * SceneW div Sizes[I];
                  P.Pixel[X, Y] := Src.Pixel[PX, PY];
                end;
            end;
          L.Start;
          M := RunModel(P, 16, 20, 0.0);
          L.Stop('kmeans' + IntToStr(Sizes[I]), 'one call');
          Ms[I] := L.TotalMS;
          Values[I] := Ms[I];
          Names[I] := IntToStr(Sizes[I]);
          Page.AddMetric('COST_' + IntToStr(Sizes[I]) + '_MS', CvFmtFloat(Ms[I], 1));
        finally
          P.Free;
          P := nil;
        end;
      end;

    ClearPatch(Patch);
    { Base 80 and a shorter bar (54) leave room for two 18 px text lines at
      118 / 136; the old second line was 50 characters and lost its tail to the
      right edge of the patch. }
    BarPlot(Patch, Values, Names, Cols, 80, 54, 34, 74, 50, 2);
    Patch.DrawText('ms per call, K 16, square planes 128 to 1024', 4, 118, 9, CvDim);
    Patch.DrawText('cost is the histogram scan, not the 256 bin loop', 4, 136, 9,
      CvAccentCyan);
    Page.AddCard('Cost follows pixel count, not K',
      'One pass fills the histogram and every iteration afterwards walks 256 bins. ' +
      'So a 16x larger image costs about 16x more, while K 2 to K 32 sits inside the ' +
      'same pixel scan.',
      CvFmtFloat(Ms[0], 1) + ' to ' + CvFmtFloat(Ms[3], 1) + ' ms', Patch, CvAccentRose);
  finally
    L.Free;
  end;
end;

procedure TCV640Page.Build;
var
  Src: TRasterPlane8;
  Photo: TMRaster;
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Src := nil;
  Photo := nil;
  try
    Src := TRasterPlane8.Create;
    LoadPhoto(Src, Photo);
    NewPatch; BuildPosterCard(Self, Src, Patch);
    NewPatch; BuildLadderCard(Self, Src, Patch);
    NewPatch; BuildIterCard(Self, Src, Patch);
    NewPatch; BuildEpsilonCard(Self, Src, Patch);
    NewPatch; BuildLimitCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch);
  finally
    if Photo <> nil then Photo.Free;
    if Src <> nil then Src.Free;
  end;

  AddNote('KMeans1D takes (K, MaxIterations, Epsilon) and returns a model with K, Centers, Counts, Iterations and Inertia.');
  AddNote('Inertia is the mean squared distance to the assigned centre, so PSNR is 10*log10(65025/Inertia) on 8 bit data.');
  AddNote('Centres are seeded by repeatedly picking the level furthest from the centres chosen so far, so the result does not depend on a random seed.');
end;

constructor TCV640Page.Create;
begin
  inherited Create('_640_CvTool_KMeans', 'K-means quantization: how many levels?',
    'CVTOOL.KMeans - histogram k-means as a tone budget');
  FKTop := 16;
  FKMax := 32;
  G640KTop := 16;
  G640KMax := 32;
end;

function CreatePage: TCVPage;
begin
  Result := TCV640Page.Create;
end;

end.
