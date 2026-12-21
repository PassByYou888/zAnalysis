unit _654_CvTool_BlurKernelsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Four blurs are sold as "smoothing", but they answer different questions.
  One synthetic plate carries a hard vertical edge, isolated single pixel
  impulses and, for the bilateral card, a noisy step, so each filter is
  scored on what it does to the edge, to the impulse and to the noise,
  plus what it costs. }


{
  Ported from S:\CVTool_Demo\_654_CvTool_BlurKernels\CV654Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Blur,
  Z.MemoryRaster.CVTOOL.Gaussian,
  Z.MemoryRaster.CVTOOL.Bilateral;

type
  TCV654Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

const
  PlateW = 320;
  PlateH = 240;
  EdgeX = 160;
  LoLevel = 45;
  HiLevel = 205;
  ImpX = 44;
  ImpY = 44;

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

function RandByte(var Seed: Cardinal): Integer;
begin
  Seed := Seed * 1103515245 + 12345;
  Result := (Seed shr 16) and $7FFF;
end;

{ Builds the working plate: a hard vertical edge, an isolated impulse and
  single pixel dark dots on both halves. }
function BuildPlate: TRasterPlane8;
var
  X, Y, DX, DY: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, LoLevel);
  for Y := 0 to PlateH - 1 do
    for X := EdgeX to PlateW - 1 do
        Result.Pixel[X, Y] := HiLevel;
  for DY := 0 to 7 do
    for DX := 0 to 4 do
      begin
        if (DX = 0) and (DY = 0) then
            Continue;
        Result.Pixel[20 + DX * 24, 40 + DY * 24] := 255;
        Result.Pixel[228 + DX * 20, 40 + DY * 24] := 0;
      end;
  Result.Pixel[ImpX, ImpY] := 255;
end;

{ 10 to 90 percent rise of a vertical edge centred on EdgeX, measured on one
  row. Returns pixels; a one pixel step reports about 1.0. }
function EdgeRise(const Plane: TRasterPlane8; const Row, EdgeAt: Integer): Double;
var
  X, L, H, X10, X90, N: Integer;
  T10, T90, V0, V1, P10, P90: Double;

  function FirstCross(const T: Double): Integer;
  var
    K: Integer;
  begin
    Result := -1;
    for K := EdgeAt - 20 to EdgeAt + 45 do
      if (Plane.Pixel[K, Row] >= T) and (Plane.Pixel[K + 1, Row] >= T) then
        begin
          Result := K;
          Exit;
        end;
  end;

begin
  { The plateaus are averaged, not min/max: on a noisy row the extremes are
    noise spikes and the thresholds would be placed by accident. }
  L := 0; H := 0; N := 0;
  for X := EdgeAt - 50 to EdgeAt - 20 do
    begin
      L := L + Plane.Pixel[X, Row];
      Inc(N);
    end;
  L := L div N;
  N := 0;
  for X := EdgeAt + 20 to EdgeAt + 50 do
    begin
      H := H + Plane.Pixel[X, Row];
      Inc(N);
    end;
  H := H div N;
  if H <= L then
    begin
      Result := 0;
      Exit;
    end;
  T10 := L + 0.1 * (H - L);
  T90 := L + 0.9 * (H - L);
  X10 := FirstCross(T10);
  X90 := FirstCross(T90);
  if (X10 < 0) or (X90 < 0) then
    begin
      Result := 0;
      Exit;
    end;
  V0 := Plane.Pixel[X10 - 1, Row];
  V1 := Plane.Pixel[X10, Row];
  if V1 > V0 then
      P10 := X10 - 1 + (T10 - V0) / (V1 - V0)
  else
      P10 := X10;
  V0 := Plane.Pixel[X90 - 1, Row];
  V1 := Plane.Pixel[X90, Row];
  if V1 > V0 then
      P90 := X90 - 1 + (T90 - V0) / (V1 - V0)
  else
      P90 := X90;
  Result := P90 - P10;
end;

{ How much of the impulse survived: 0 means the dot is gone, 100 means
  the filter returned the original peak. }
function ImpulseKeep(const Plane: TRasterPlane8): Double;
var
  Peak: Integer;
begin
  Peak := Plane.Pixel[ImpX, ImpY];
  Result := (Peak - LoLevel) * 100 / (255 - LoLevel);
  if Result < 0 then
      Result := 0;
end;

function StdDev(const Plane: TRasterPlane8; const X0, Y0, X1, Y1: Integer): Double;
var
  X, Y, N: Integer;
  Sum, SumSq, V: Double;
begin
  Sum := 0; SumSq := 0; N := 0;
  for Y := Y0 to Y1 do
    for X := X0 to X1 do
      begin
        V := Plane.Pixel[X, Y];
        Sum := Sum + V;
        SumSq := SumSq + V * V;
        Inc(N);
      end;
  if N = 0 then
    begin
      Result := 0;
      Exit;
    end;
  Result := Sqrt(Max(0, SumSq / N - Sqr(Sum / N)));
end;

{ ---- card 1: the plate and four filters --------------------------------- }

procedure BuildPlateCard(const Page: TCVPage; const Plate, Box5, Gaus5,
  Med5: TRasterPlane8; const Patch: TMRaster);
begin
  Page.AddMetric('EDGE_LEVELS', IntToStr(LoLevel) + '/' + IntToStr(HiLevel));
  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 10, 78, 58);
  BlitPlane(Patch, Box5, 86, 10, 78, 58);
  BlitPlane(Patch, Gaus5, 166, 10, 78, 58);
  BlitPlane(Patch, Med5, 246, 10, 78, 58);
  Patch.DrawText('source', 6, 74, 9, CvMuted);
  Patch.DrawText('box 5', 86, 74, 9, CvMuted);
  Patch.DrawText('gauss 5', 166, 74, 9, CvMuted);
  Patch.DrawText('median 5', 246, 74, 9, CvMuted);
  Patch.DrawText('one edge, one impulse column, no noise', 6, 92, 9, CvDim);
  Patch.DrawText('box and gauss spread the edge, median keeps it', 6, 106, 9,
    CvAccentCyan);
  Patch.DrawText('median also erases the single pixel dots', 6, 120, 9,
    CvAccentGreen);
  Page.AddCard('Four filters, one plate',
    'The plate is a hard step at x = 160, bright 255 impulses on a 45 field ' +
    'and 0 dots on the 205 half. Every output below runs a 5 x 5 window, so ' +
    'the only differences left are the kernel shape and the reduction.',
    '5x5 window', Patch, CvAccentBlue);
end;

{ ---- card 2: the edge --------------------------------------------------- }

procedure BuildEdgeCard(const Page: TCVPage; const Values: array of Double;
  const Names: array of string; const Patch: TMRaster);
var
  Cols: array[0..3] of TRColor;
begin
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentViolet;
  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 82, 58, 26, 82, 58, 2);
  Patch.DrawText('10 to 90 percent rise, pixels, row 121', 4, 126, 9, CvDim);
  Patch.DrawText('a wider kernel smears a step over its own width', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('The edge measures the kernel width',
    'A step is the easiest thing for any linear filter to ruin: the output ' +
    'crosses the 10 to 90 band over exactly as many pixels as the kernel ' +
    'reaches. The rank filter does not average, it picks a member, so the ' +
    'step stays where it was.',
    CvFmtFloat(Values[0], 2) + ' px box', Patch, CvAccentCyan);
end;

{ ---- card 3: the impulse ------------------------------------------------- }

procedure BuildImpulseCard(const Page: TCVPage; const Values: array of Double;
  const Names: array of string; const Patch: TMRaster);
var
  Cols: array[0..3] of TRColor;
begin
  Cols[0] := CvAccentRose; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentViolet;
  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 82, 58, 26, 82, 58, 1);
  Patch.DrawText('percent of a 210 level impulse that survives', 4, 126, 9, CvDim);
  Patch.DrawText('averaging divides it, ranking deletes it', 4, 140, 9,
    CvAccentRose);
  Page.AddCard('An impulse is a vote, not a value',
    'A single bright pixel inside a 5 x 5 window is one sample out of 25: a ' +
    'box divides it by 25, a gaussian weights it by the centre tap, a median ' +
    'drops it because it is not the middle member. Everything between 0 and ' +
    '100 percent is a different answer to "what is a dot worth".',
    CvFmtFloat(Values[2], 1) + '% kept by median', Patch, CvAccentRose);
end;

{ ---- card 4: sigma and kernel size --------------------------------------- }

procedure BuildSigmaCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster);
var
  Sizes: array[0..4] of Integer;
  Sigmas: array[0..4] of Double;
  Rises: array[0..4] of Double;
  Names: array[0..4] of string;
  Cols: array[0..4] of TRColor;
  P: TRasterPlane8;
  Taps: TCVTOOLTaps;
  I, Sz: Integer;
  Sg: Double;
begin
  Sizes[0] := 5; Sizes[1] := 7; Sizes[2] := 9; Sizes[3] := 11;
  Sigmas[0] := 1.0; Sigmas[1] := 1.6; Sigmas[2] := 2.2; Sigmas[3] := 3.0;
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue;
  Cols[2] := CvAccentViolet; Cols[3] := CvAccentRose;
  for I := 0 to 3 do
    begin
      P := GaussianBlurPlane(Plate, Sizes[I], Sizes[I], Sigmas[I], Sigmas[I]);
      Rises[I] := EdgeRise(P, 121, EdgeX);
      P.Free;
      Names[I] := IntToStr(Sizes[I]) + '/' + CvFmtFloat(Sigmas[I], 1);
      Page.AddMetric('GAUSS_' + IntToStr(Sizes[I]) + '_RISE', CvFmtFloat(Rises[I], 2));
    end;
  Taps := CVTOOLGaussianTaps(11, 3.0);
  Page.AddMetric('TAPS_11_3', IntToStr(Length(Taps)));
  Taps := nil;

  { the strip value, blurred for real: odd kernel wide enough for 3 sigma }
  Sg := StrToFloatDef(Page.ParamValue('SIGMA'), 2.2);
  if Sg < 0.4 then Sg := 0.4;
  if Sg > 8 then Sg := 8;
  Sz := Round(Sg * 3);
  if Sz < 3 then Sz := 3;
  if Sz > 31 then Sz := 31;
  if not Odd(Sz) then Inc(Sz);
  P := GaussianBlurPlane(Plate, Sz, Sz, Sg, Sg);
  Rises[4] := EdgeRise(P, 121, EdgeX);
  P.Free;
  Sizes[4] := Sz; Sigmas[4] := Sg;
  Names[4] := IntToStr(Sz) + '/' + CvFmtFloat(Sg, 1);
  Cols[4] := CvAccentLime;
  Page.AddMetric('LIVE_SIGMA', CvFmtFloat(Sg, 2));
  Page.AddMetric('LIVE_SIZE', IntToStr(Sz));
  Page.AddMetric('LIVE_RISE', CvFmtFloat(Rises[4], 2));
  { The SIGMA knob now lives under this card, not in the top strip. }

  ClearPatch(Patch);
  BarPlot(Patch, Rises, Names, Cols, 82, 58, 22, 64, 42, 2);
  Patch.DrawText('kernel / sigma against the same edge rise', 4, 126, 9, CvDim);
  Patch.DrawText('live sigma ' + CvFmtFloat(Sg, 1) + ' -> rise ' +
    CvFmtFloat(Rises[4], 2) + ' px (strip SIGMA)', 4, 140, 9, CvAccentLime);
  Page.AddCard('Sigma decides, the kernel only carries it',
    'Doubling sigma doubles the 10 to 90 rise almost exactly; the integer ' +
    'kernel must be wide enough to hold three sigmas or the taps get cut and ' +
    'the blur turns into a box. The tap count is the real cost driver.',
    CvFmtFloat(Rises[3], 2) + ' px at sigma 3  live ' + CvFmtFloat(Rises[4], 2),
    Patch, CvAccentViolet);
end;

{ ---- card 5: bilateral keeps the edge, drops the noise ------------------- }

procedure BuildBilateralCard(const Page: TCVPage; const Patch: TMRaster);
const
  SW = 160;
  SH = 120;
  SE = 80;
var
  Noisy, OutP: TRasterPlane8;
  Seed: Cardinal;
  X, Y, V: Integer;
  Before: Double;
  Sc: array[0..2] of Double;
  Vals: array[0..2] of Double;
  Edges: array[0..2] of Double;
  Cols: array[0..2] of TRColor;
  I: Integer;
begin
  Noisy := TRasterPlane8.Create;
  OutP := TRasterPlane8.Create;
  try
    Noisy.SetSize(SW, SH, 0);
    OutP.SetSize(SW, SH, 0);
    Seed := 20261129;
    for Y := 0 to SH - 1 do
      for X := 0 to SW - 1 do
        begin
          V := 60;
          if X >= SE then
              V := 180;
          V := V + RandByte(Seed) mod 41 - 20;
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          Noisy.Pixel[X, Y] := V;
        end;
    Before := StdDev(Noisy, 20, 20, 60, 100);
    Page.AddMetric('NOISE_BEFORE', CvFmtFloat(Before, 2));
    Page.AddMetric('EDGE_NOISY', CvFmtFloat(EdgeRise(Noisy, 60, SE), 2));
    Sc[0] := 10; Sc[1] := 40; Sc[2] := 120;
    Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen; Cols[2] := CvAccentViolet;
    for I := 0 to 2 do
      begin
        BilateralFilterPlane(Noisy, OutP, 5, Sc[I], 2);
        Vals[I] := StdDev(OutP, 20, 20, 60, 100);
        Edges[I] := EdgeRise(OutP, 60, SE);
        Page.AddMetric('NOISE_SC' + IntToStr(Round(Sc[I])), CvFmtFloat(Vals[I], 2));
        Page.AddMetric('EDGE_SC' + IntToStr(Round(Sc[I])), CvFmtFloat(Edges[I], 2));
      end;

    ClearPatch(Patch);
    BlitPlane(Patch, Noisy, 6, 10, 150, 100);
    BlitPlane(Patch, OutP, 176, 10, 150, 100);
    Patch.DrawText('noisy step at x = 80', 6, 116, 9, CvMuted);
    { "colour 120" ran the last glyph onto the plate edge; the sigma is the
      parameter chip below, so the label can be short. }
    Patch.DrawText('bilateral, sigma 120', 176, 116, 9, CvMuted);
    Patch.DrawText('flat std ' + CvFmtFloat(Before, 1) + ' -> ' +
      CvFmtFloat(Vals[2], 1) + ', edge rise ' +
      CvFmtFloat(Edges[2], 1) + ' px', 6, 132, 9, CvAccentCyan);
    Patch.DrawText('sigma colour 10 keeps the edge at ' +
      CvFmtFloat(Edges[0], 1) + ' px', 6, 146, 9, CvAccentGreen);
    Page.AddCard('Sigma colour is a gate, and it can open too wide',
      'The spatial part is an ordinary 5 x 5, but every neighbour is also ' +
      'weighted by how far its value is from the centre. At sigma colour 10 ' +
      'the 120 level jump is rejected and the step keeps its width; at 120 ' +
      'the jump passes and the filter collapses into a box blur.',
      'edge ' + CvFmtFloat(Edges[0], 1) + ' vs ' + CvFmtFloat(Edges[2], 1) +
      ' px', Patch, CvAccentGreen);
  finally
    OutP.Free;
    Noisy.Free;
  end;
end;

{ ---- card 6: cost -------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  P: TRasterPlane8;
  Dst: TRasterPlane8;
  I, J: Integer;
begin
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentViolet;
  Names[0] := 'box 5'; Names[1] := 'gauss 5'; Names[2] := 'median 5';
  Names[3] := 'bilateral';

  Perf.Start;
  for J := 1 to 20 do
    begin
      P := BoxFilterPlane(Plate, 5, 5, True, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_box', 'separable');
  Ms[0] := Perf.ByName('cost_box').Milliseconds / 20;

  Perf.Start;
  for J := 1 to 20 do
    begin
      P := GaussianBlurPlane(Plate, 5, 5, 1.0, 1.0, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_gauss', 'separable taps');
  Ms[1] := Perf.ByName('cost_gauss').Milliseconds / 20;

  Perf.Start;
  for J := 1 to 10 do
    begin
      P := MedianBlurPlane(Plate, 5);
      P.Free;
    end;
  Perf.Stop('cost_median', '25 samples sorted');
  Ms[2] := Perf.ByName('cost_median').Milliseconds / 10;

  Dst := TRasterPlane8.Create;
  Dst.SetSize(PlateW, PlateH, 0);
  Perf.Start;
  for J := 1 to 10 do
      BilateralFilterPlane(Plate, Dst, 5, 60, 2);
  Perf.Stop('cost_bilateral', 'product of two windows');
  Ms[3] := Perf.ByName('cost_bilateral').Milliseconds / 10;
  Dst.Free;

  for I := 0 to 3 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 22, 82, 54, 2);
  Patch.DrawText('ms per call on 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('separable passes beat the exact rank filter', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Two passes beat one exact window',
    'Box and gaussian are separable: two 1-D passes cost 2K taps per pixel, ' +
    'while an exact 5 x 5 median sorts 25 values per pixel and a bilateral ' +
    'multiplies two windows. The rank filter is the one you pay for.',
    CvFmtFloat(Ms[2], 1) + ' ms median', Patch, CvAccentRose);
end;

procedure TCV654Page.Build;
var
  Patch: TMRaster;
  Plate, Box5, Gaus5, Med5, Bil5: TRasterPlane8;
  Edge: array[0..3] of Double;
  Keep: array[0..3] of Double;
  Names: array[0..3] of string;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Plate := nil; Box5 := nil; Gaus5 := nil;
  Med5 := nil; Bil5 := nil;
  Perf := TCvPerfLog.Create;
  try
    Plate := BuildPlate;
    Box5 := BoxFilterPlane(Plate, 5, 5, True, bmReflect101);
    Gaus5 := GaussianBlurPlane(Plate, 5, 5, 1.0, 1.0, bmReflect101);
    Med5 := MedianBlurPlane(Plate, 5);
    Bil5 := TRasterPlane8.Create;
    Bil5.SetSize(PlateW, PlateH, 0);
    BilateralFilterPlane(Plate, Bil5, 5, 60, 2);

    Edge[0] := EdgeRise(Box5, 121, EdgeX);
    Edge[1] := EdgeRise(Gaus5, 121, EdgeX);
    Edge[2] := EdgeRise(Med5, 121, EdgeX);
    Edge[3] := EdgeRise(Bil5, 121, EdgeX);
    Keep[0] := ImpulseKeep(Box5);
    Keep[1] := ImpulseKeep(Gaus5);
    Keep[2] := ImpulseKeep(Med5);
    Keep[3] := ImpulseKeep(Bil5);
    Names[0] := 'box 5'; Names[1] := 'gauss 5';
    Names[2] := 'median 5'; Names[3] := 'bilateral';
    AddMetric('EDGE_BOX5', CvFmtFloat(Edge[0], 2));
    AddMetric('EDGE_GAUSS5', CvFmtFloat(Edge[1], 2));
    AddMetric('EDGE_MED5', CvFmtFloat(Edge[2], 2));
    AddMetric('EDGE_BIL5', CvFmtFloat(Edge[3], 2));
    AddMetric('IMP_BOX5', CvFmtFloat(Keep[0], 1));
    AddMetric('IMP_GAUSS5', CvFmtFloat(Keep[1], 1));
    AddMetric('IMP_MED5', CvFmtFloat(Keep[2], 1));
    AddMetric('IMP_BIL5', CvFmtFloat(Keep[3], 1));

    NewPatch; BuildPlateCard(Self, Plate, Box5, Gaus5, Med5, Patch);
    NewPatch; BuildEdgeCard(Self, Edge, Names, Patch);
    NewPatch; BuildImpulseCard(Self, Keep, Names, Patch);
    NewPatch; BuildSigmaCard(Self, Plate, Patch);
    NewPatch; BuildBilateralCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Plate, Patch, Perf);

    AddCardParam(0, 'SIGMA', CvFmtFloat(EnsureRange(StrToFloatDef(ParamValue('SIGMA'), 2.2), 0.4, 8.0), 2));
    AddCardParam(1, 'SIGMA', CvFmtFloat(EnsureRange(StrToFloatDef(ParamValue('SIGMA'), 2.2), 0.4, 8.0), 2));
    AddCardParam(2, 'SIGMA', CvFmtFloat(EnsureRange(StrToFloatDef(ParamValue('SIGMA'), 2.2), 0.4, 8.0), 2));
    AddCardParam(3, 'SIGMA', CvFmtFloat(EnsureRange(StrToFloatDef(ParamValue('SIGMA'), 2.2), 0.4, 8.0), 2));
    AddCardParam(4, 'SIGMA', CvFmtFloat(EnsureRange(StrToFloatDef(ParamValue('SIGMA'), 2.2), 0.4, 8.0), 2));
    AddCardParam(5, 'SIGMA', CvFmtFloat(EnsureRange(StrToFloatDef(ParamValue('SIGMA'), 2.2), 0.4, 8.0), 2));

    AddNote('BoxFilterPlane / GaussianBlurPlane / MedianBlurPlane return a new plane; BilateralFilterPlane writes into a pre allocated Dst.');
    AddNote('All windows are 5 x 5 except the sigma sweep; the plate is synthetic so the truth is known.');
    AddNote('Edge rise is the 10 to 90 percent distance on row 121; impulse keep is (peak - 45) / 210.');
  finally
    Perf.Free;
    if Bil5 <> nil then Bil5.Free;
    if Med5 <> nil then Med5.Free;
    if Gaus5 <> nil then Gaus5.Free;
    if Box5 <> nil then Box5.Free;
    if Plate <> nil then Plate.Free;
  end;
end;

procedure TCV654Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if SameText(Name, 'SIGMA') then
      SetParam(Name, CardParamByName(Index, Name));
end;

constructor TCV654Page.Create;
begin
  inherited Create('_654_CvTool_BlurKernels', 'Blur: box, gaussian, median, bilateral',
    'Same 5 x 5 window, four different answers.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV654Page.Create;
end;

end.
