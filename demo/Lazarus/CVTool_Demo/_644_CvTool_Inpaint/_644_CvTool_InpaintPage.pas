unit _644_CvTool_InpaintPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Inpainting is the one CVTOOL unit whose parameter has no scale: the radius is
  in pixels, but what it means is "how far a hole may look for evidence". This
  page measures that on a known ground truth instead of describing it:

    - the same hole is filled by Telea and by Navier-Stokes, and the error
      against the untouched original is reported inside the hole only,
    - the radius is swept on a wide hole until the fill stops improving,
    - thin and wide holes are compared at one radius,
    - a synthetic stripe checks whether diffusion ever invents a structure. }


{
  Ported from S:\CVTool_Demo\_644_CvTool_Inpaint\CV644Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Inpaint;

type
  TCV644Page = class(TCVPage)
  private
    { Interactive card: the crop, a mask the mouse paints into, and the fill
      that follows every stroke. }
    FOrig: TRasterPlane8;
    FMask: TRasterPlane8;
    FFill: TRasterPlane8;
    FRaster: TMRaster;
    FCard: Integer;
    FRadius: Integer;
    FDabs: Integer;
    FLastFillMS: Double;
    procedure RedrawInteractive;
    procedure Dab(const X, Y: Integer);
    procedure BuildBrushCard;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
    function PaintCard(const Index, CX, CY: Integer;
      const Phase: string): Boolean; override;
  public
    constructor Create;
    destructor Destroy; override;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

{ Delphi measures the single brush interval with System.Diagnostics.TStopwatch,
  which FPC does not ship. The call shape is kept - StartNew, then
  Elapsed.TotalMilliseconds - and backed by the Windows tick counter, so the code
  below still reads exactly like the original page. }
type
  TStopwatchElapsed = record
    TotalMilliseconds: Double;
  end;

  TStopwatch = record
  private
    FStart: QWord;
    FStop: QWord;
  public
    class function StartNew: TStopwatch; static;
    procedure Stop;
    function Elapsed: TStopwatchElapsed;
  end;

class function TStopwatch.StartNew: TStopwatch;
begin
  Result.FStart := GetTickCount64;
  Result.FStop := 0;
end;

procedure TStopwatch.Stop;
begin
  FStop := GetTickCount64;
end;

function TStopwatch.Elapsed: TStopwatchElapsed;
var
  Fin: QWord;
begin
  Fin := FStop;
  if Fin = 0 then
      Fin := GetTickCount64;
  Result.TotalMilliseconds := Fin - FStart;
end;

const
  CropW = 200;
  CropH = 200;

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

{ Square crop of a grey plane, nearest sampled. The demo works on 200 square
  so a sweep of ten inpainting calls still fits in a couple of seconds. }
function CropPlane(const Src: TRasterPlane8; const X0, Y0, W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X0 + X, Y0 + Y];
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
      Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ Paints a mask value into a plane: the inpainting entry point wants a plane
  whose non zero bytes mark the hole. }
procedure MaskRect(const Mask: TRasterPlane8; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
        Mask.Pixel[X, Y] := 255;
end;

{ RMSE over the hole only. Comparing the whole frame would let the untouched
  pixels hide a bad fill. }
function RMSEInHole(const A, B, Mask: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  Sum: Double;
begin
  Sum := 0; N := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          Sum := Sum + Sqr(A.Pixel[X, Y] - B.Pixel[X, Y]);
          Inc(N);
        end;
  if N = 0 then
      Result := 0
  else
      Result := Sqrt(Sum / N);
end;

{ Mean value inside the hole: tells "did it keep the local level" apart from
  "did it invent the structure". }
function MeanInHole(const A, Mask: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  Sum: Double;
begin
  Sum := 0; N := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          Sum := Sum + A.Pixel[X, Y];
          Inc(N);
        end;
  if N = 0 then
      Result := 0
  else
      Result := Sum / N;
end;

{ ---- card 1: Telea against Navier-Stokes --------------------------------- }

procedure BuildMethodCard(const Page: TCVPage; const Orig, Mask: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  T1, N1: TRasterPlane8;
  RM1, RM2, MS1, MS2: Double;
  Named, Result2: TMRaster;
begin
  Perf.Start;
  T1 := InpaintPlane(Orig, Mask, 5, imTelea);
  Perf.Stop('telea', 'r5');
  Perf.Start;
  N1 := InpaintPlane(Orig, Mask, 5, imNS);
  Perf.Stop('ns', 'r5');
  RM1 := RMSEInHole(T1, Orig, Mask);
  RM2 := RMSEInHole(N1, Orig, Mask);
  MS1 := Perf.ByName('telea').Milliseconds;
  MS2 := Perf.ByName('ns').Milliseconds;
  Page.AddMetric('RMSE_TELEA', CvFmtFloat(RM1, 2));
  Page.AddMetric('RMSE_NS', CvFmtFloat(RM2, 2));
  Page.AddMetric('TELEA_MS', CvFmtFloat(MS1, 1));
  Page.AddMetric('NS_MS', CvFmtFloat(MS2, 1));

  Named := Orig.ToRaster;
  Result2 := T1.ToRaster;
  try
    ClearPatch(Patch);
    BlitPlane(Patch, Orig, 6, 20, 84, 84);
    Patch.DrawText('hole', 6, 4, 9, CvMuted);
    BlitPlane(Patch, T1, 126, 20, 84, 84);
    Patch.DrawText('Telea', 126, 4, 9, CvMuted);
    BlitPlane(Patch, N1, 246, 20, 84, 84);
    Patch.DrawText('NS', 246, 4, 9, CvMuted);
    Patch.DrawText('RMSE in hole ' + CvFmtFloat(RM1, 2) + ' / ' + CvFmtFloat(RM2, 2),
      6, 116, 9, CvAccentCyan);
    Patch.DrawText('cost ' + CvFmtFloat(MS1, 0) + ' / ' + CvFmtFloat(MS2, 0) + ' ms',
      6, 130, 9, CvDim);
  finally
    Result2.Free;
    Named.Free;
  end;

  Page.AddCard('Two fills, one radius, the same hole',
    'Telea fills along the isophotes, NS solves the band as a PDE. On a 200 ' +
    'square crop the two differ in how far the rim is trusted.',
    CvFmtFloat(RM1, 2) + ' vs ' + CvFmtFloat(RM2, 2) + ' RMSE', Patch, CvAccentBlue);
  N1.Free;
  T1.Free;
end;

{ ---- card 2: radius sweep ------------------------------------------------ }

procedure BuildRadiusCard(const Page: TCVPage; const Orig: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Mask, R: TRasterPlane8;
  Rads: array[0..3] of Double;
  Errs, Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I: Integer;
begin
  Rads[0] := 1; Rads[1] := 3; Rads[2] := 10; Rads[3] := 25;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  Mask := TRasterPlane8.Create;
  Mask.SetSize(CropW, CropH, 0);
  try
    MaskRect(Mask, 90, 70, 21, 60);
    for I := 0 to 3 do
      begin
        Perf.Start;
        R := InpaintPlane(Orig, Mask, Rads[I], imTelea);
        Perf.Stop('rad' + IntToStr(Round(Rads[I])), 'r');
        Errs[I] := RMSEInHole(R, Orig, Mask);
        Ms[I] := Perf.ByName('rad' + IntToStr(Round(Rads[I]))).Milliseconds;
        Names[I] := CvFmtFloat(Rads[I], 0);
        Page.AddMetric('RMSE_R' + IntToStr(Round(Rads[I])), CvFmtFloat(Errs[I], 2));
        Page.AddMetric('R' + IntToStr(Round(Rads[I])) + '_MS', CvFmtFloat(Ms[I], 1));
        R.Free;
      end;

    ClearPatch(Patch);
    { Base 74 lifts the value row to 93, so the two sentences at 122 / 140 clear
      it.  At Base 84 the value row sat at 103 and the first sentence at 116 cut
      through the numbers. }
    BarPlot(Patch, Errs, Names, Cols, 74, 42, 52, 80, 50, 2);
    Patch.DrawText('RMSE inside a 21 x 60 hole, Telea, ground truth known', 6, 122, 9,
      CvDim);
    Patch.DrawText('cost ' + CvFmtFloat(Ms[0], 0) + ' / ' + CvFmtFloat(Ms[1], 0) + ' / ' +
      CvFmtFloat(Ms[2], 0) + ' / ' + CvFmtFloat(Ms[3], 0) + ' ms', 6, 140, 9,
      CvAccentCyan);
  finally
    Mask.Free;
  end;

  Page.AddCard('The radius is the reach of the evidence',
    'Past the rim width, the extra ring of known pixels says nothing new; the ' +
    'error sits at the extrapolated rim.',
    CvFmtFloat(Errs[0], 2) + ' to ' + CvFmtFloat(Errs[3], 2) + ' RMSE', Patch,
    CvAccentCyan);
end;

{ ---- card 3: hole width at one radius ------------------------------------ }

procedure BuildWidthCard(const Page: TCVPage; const Orig: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Masks: array[0..2] of TRasterPlane8;
  Widths: array[0..2] of Integer;
  Errs: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  R, Thin: TRasterPlane8;
  I: Integer;
  Panel: TMRaster;
begin
  Widths[0] := 1; Widths[1] := 9; Widths[2] := 25;
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      Masks[I] := TRasterPlane8.Create;
      Masks[I].SetSize(CropW, CropH, 0);
      MaskRect(Masks[I], CropW div 2 - Widths[I] div 2, 60, Widths[I], 80);
      Perf.Start;
      R := InpaintPlane(Orig, Masks[I], 3, imTelea);
      Perf.Stop('w' + IntToStr(Widths[I]), 'r3');
      Errs[I] := RMSEInHole(R, Orig, Masks[I]);
      Names[I] := IntToStr(Widths[I]);
      Page.AddMetric('RMSE_W' + IntToStr(Widths[I]), CvFmtFloat(Errs[I], 2));
      if I = 1 then
          Thin := R
      else
          R.Free;
    end;

  ClearPatch(Patch);
  { Base 86 / height 50 keeps the bar top at 36 and the value row at 105, so the
    sentence at 134 no longer sits 6 px under the numbers. }
  BarPlot(Patch, Errs, Names, Cols, 86, 50, 44, 84, 60, 2);
  Patch.DrawText('RMSE at radius 3, ground truth known', 6, 134, 9, CvAccentCyan);
  Page.AddCard('A one pixel scratch is not the same problem',
    'Fixed radius: a 1 px line is nearly free, a 25 px block only looks right ' +
    'on flat ground.',
    CvFmtFloat(Errs[2], 1) + ' RMSE at 25 px', Patch, CvAccentViolet);
  Thin.Free;
end;

{ ---- card 4: a structure that will not come back ------------------------- }

procedure BuildStripeCard(const Page: TCVPage; const Patch: TMRaster;
  const Perf: TCvPerfLog);
var
  Scene, Hole, Filled: TRasterPlane8;
  X, Y: Integer;
  CenterMean, EdgeMean, Truth: Double;
  Panel: TMRaster;
begin
  Scene := TRasterPlane8.Create;
  Scene.SetSize(CropW, CropH, 60);
  try
    { A dark field with one bright 8 pixel stripe: any honest fill must either
      rebuild the stripe or admit that the level inside the hole stays between
      the two sides. }
    for Y := 0 to CropH - 1 do
      for X := 0 to CropW - 1 do
        begin
          Scene.Pixel[X, Y] := 60;
          if (X >= 96) and (X <= 103) then
              Scene.Pixel[X, Y] := 230;
        end;
    Hole := TRasterPlane8.Create;
    Hole.SetSize(CropW, CropH, 0);
    MaskRect(Hole, 88, 40, 24, 120);
    Perf.Start;
    Filled := InpaintPlane(Scene, Hole, 5, imTelea);
    Perf.Stop('stripe', 'r5');
    Truth := 230;
    CenterMean := 0; EdgeMean := 0;
    for Y := 40 to 159 do
      begin
        CenterMean := CenterMean + Filled.Pixel[100, Y] / 120;
        EdgeMean := EdgeMean + Filled.Pixel[92, Y] / 120;
      end;
    Page.AddMetric('STRIPE_TRUTH', CvFmtFloat(Truth, 0));
    Page.AddMetric('STRIPE_CENTER', CvFmtFloat(CenterMean, 1));
    Page.AddMetric('STRIPE_EDGE', CvFmtFloat(EdgeMean, 1));
    Page.AddMetric('STRIPE_CENTER_PCT', CvFmtFloat(CenterMean * 100 / Truth, 1));

    ClearPatch(Patch);
    BlitPlane(Patch, Scene, 6, 20, 84, 84);
    Patch.DrawText('truth', 6, 4, 9, CvMuted);
    BlitPlane(Patch, Filled, 126, 20, 84, 84);
    Patch.DrawText('filled', 126, 4, 9, CvMuted);
    Patch.DrawText('centre ' + CvFmtFloat(CenterMean, 0) + ' of ' + CvFmtFloat(Truth, 0) +
      '; rim ' + CvFmtFloat(EdgeMean, 0), 6, 116, 9, CvAccentCyan);
    Patch.DrawText('the stripe does not come back', 6, 130, 9, CvDim);
  finally
    Filled.Free;
    Hole.Free;
    Scene.Free;
  end;

  Page.AddCard('Diffusion never invents a structure',
    'An 8 px stripe under a 24 px hole comes back at field level, not 230: a ' +
    'fill removes a defect, it does not restore missing information.',
    CvFmtFloat(CenterMean, 0) + ' of 230', Patch, CvAccentRose);
end;

{ ---- card 5: noise field ------------------------------------------------- }

procedure BuildNoiseCard(const Page: TCVPage; const Patch: TMRaster;
  const Perf: TCvPerfLog);
var
  Scene, Hole, T1, N1: TRasterPlane8;
  X, Y, I: Integer;
  Seed: Integer;
  RT, RN, MT, MN: Double;
  Values: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  Scene := TRasterPlane8.Create;
  Scene.SetSize(CropW, CropH, 128);
  try
    Seed := 12345;
    for Y := 0 to CropH - 1 do
      for X := 0 to CropW - 1 do
        begin
          Seed := (Seed * 1103515245 + 12345) and $7FFFFFFF;
          I := 128 + ((Seed shr 16) mod 61) - 30;
          if I < 0 then I := 0;
          if I > 255 then I := 255;
          Scene.Pixel[X, Y] := Byte(I);
        end;
    Hole := TRasterPlane8.Create;
    Hole.SetSize(CropW, CropH, 0);
    MaskRect(Hole, 80, 80, 40, 40);
    Perf.Start;
    T1 := InpaintPlane(Scene, Hole, 5, imTelea);
    Perf.Stop('noise-telea', 'r5');
    Perf.Start;
    N1 := InpaintPlane(Scene, Hole, 5, imNS);
    Perf.Stop('noise-ns', 'r5');
    RT := RMSEInHole(T1, Scene, Hole);
    RN := RMSEInHole(N1, Scene, Hole);
    MT := MeanInHole(T1, Hole);
    MN := MeanInHole(N1, Hole);
    Page.AddMetric('NOISE_RMSE_TELEA', CvFmtFloat(RT, 2));
    Page.AddMetric('NOISE_RMSE_NS', CvFmtFloat(RN, 2));
    Page.AddMetric('NOISE_MEAN_TELEA', CvFmtFloat(MT, 1));
    Page.AddMetric('NOISE_MEAN_NS', CvFmtFloat(MN, 1));

    Values[0] := RT;
    Values[1] := RN;
    Names[0] := 'Telea';
    Names[1] := 'NS';
    Cols[0] := CvAccentCyan;
    Cols[1] := CvAccentGreen;
    ClearPatch(Patch);
    BarPlot(Patch, Values, Names, Cols, 78, 46, 66, 110, 56, 2);
    Patch.DrawText('RMSE inside a 40 x 40 hole on uniform noise', 4, 112, 9, CvDim);
    Patch.DrawText('mean level ' + CvFmtFloat(MT, 1) + ' / ' + CvFmtFloat(MN, 1) +
      ' against a true 128', 4, 126, 9, CvAccentCyan);
    Patch.DrawText('level survives, texture does not', 4, 140, 9, CvDim);
  finally
    N1.Free;
    T1.Free;
    Hole.Free;
    Scene.Free;
  end;

  Page.AddCard('Flat noise: level in, texture out',
    'Both methods recover the mean and neither recovers the grain: ' +
    'smoothness is cheap, variance is not.',
    CvFmtFloat(RT, 1) + ' vs ' + CvFmtFloat(RN, 1) + ' RMSE', Patch, CvAccentGreen);
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Orig: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Rads: array[0..2] of Double;
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Mask, R: TRasterPlane8;
  I: Integer;
begin
  Rads[0] := 1; Rads[1] := 5; Rads[2] := 25;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  Mask := TRasterPlane8.Create;
  Mask.SetSize(CropW, CropH, 0);
  try
    MaskRect(Mask, 60, 60, 60, 60);
    for I := 0 to 2 do
      begin
        Perf.Start;
        R := InpaintPlane(Orig, Mask, Rads[I], imTelea);
        Perf.Stop('cost' + IntToStr(Round(Rads[I])), 'r');
        Ms[I] := Perf.ByName('cost' + IntToStr(Round(Rads[I]))).Milliseconds;
        Names[I] := CvFmtFloat(Rads[I], 0);
        Page.AddMetric('COST_R' + IntToStr(Round(Rads[I])), CvFmtFloat(Ms[I], 1));
        R.Free;
      end;

    ClearPatch(Patch);
    { The value row sits at Base + 19 = 103, so the two sentences start at 120
      and 138.  At Base 88 the value row fell at 107 and the first sentence at
      116 printed over the numbers. }
    BarPlot(Patch, Ms, Names, Cols, 84, 44, 52, 86, 56, 0);
    Patch.DrawText('ms for a 60 x 60 hole on a 200 square crop', 6, 120, 9, CvDim);
    Patch.DrawText('the radius multiplies the band, not the hole', 6, 138, 9,
      CvAccentCyan);
    Page.AddCard('Cost is the band area, not the hole area',
      'Only rim pixels within Radius are visited, so cost is perimeter times ' +
      'radius, not hole area.',
      CvFmtFloat(Ms[0], 0) + ' to ' + CvFmtFloat(Ms[2], 0) + ' ms', Patch, CvAccentRose);
  finally
    Mask.Free;
  end;
end;

{ ---- card 7: the mouse is the mask --------------------------------------- }

procedure TCV644Page.Dab(const X, Y: Integer);
var
  DX, DY, R: Integer;
begin
  if FMask = nil then
      Exit;
  if (X < 0) or (Y < 0) or (X >= FMask.Width) or (Y >= FMask.Height) then
      Exit;
  R := Brush;
  for DY := -R to R do
    for DX := -R to R do
      if (DX * DX + DY * DY <= R * R) and (X + DX >= 0) and (Y + DY >= 0) and
        (X + DX < FMask.Width) and (Y + DY < FMask.Height) then
          FMask.Pixel[X + DX, Y + DY] := 255;
  Inc(FDabs);
end;

{ Left panel: the crop with the painted hole in red.  Right panel: what the
  fill makes of that hole at the current radius. }
procedure TCV644Page.RedrawInteractive;
const
  Panel = 128;
  LeftX = 8;
  RightX = 150;
  Top = 26;
var
  X, Y, PX, PY, V, M, Masked: Integer;
begin
  if FRaster = nil then
      Exit;
  ClearPatch(FRaster);
  Masked := 0;
  for Y := 0 to Panel - 1 do
    for X := 0 to Panel - 1 do
      begin
        PX := X * CropW div Panel;
        PY := Y * CropH div Panel;
        M := 0;
        if FMask <> nil then
            M := FMask.Pixel[PX, PY];
        if M <> 0 then
          begin
            Inc(Masked);
            FRaster.Pixel[LeftX + X, Top + Y] := RColor(236, 64, 96);
            { A 200 px crop inside a 128 px panel loses the stroke at 1 px, so
              every masked pixel also tints its right and lower neighbour. }
            if X + 1 < Panel then
                FRaster.Pixel[LeftX + X + 1, Top + Y] := RColor(236, 64, 96);
            if Y + 1 < Panel then
                FRaster.Pixel[LeftX + X, Top + Y + 1] := RColor(236, 64, 96);
          end
        else
          begin
            V := FOrig.Pixel[PX, PY];
            FRaster.Pixel[LeftX + X, Top + Y] := RColor(V, V, V);
          end;
      end;
  Frame(FRaster, LeftX, Top, Panel, Panel);
  FRaster.DrawText('your mask', LeftX, 8, 9, CvAccentRose);
  if FFill <> nil then
      BlitPlane(FRaster, FFill, RightX, Top, Panel, Panel)
  else
      Frame(FRaster, RightX, Top, Panel, Panel);
  FRaster.DrawText('fill', RightX, 8, 9, CvAccentCyan);
  FRaster.DrawText('drag the left panel', 6, 162, 9, CvDim);
  FRaster.DrawText('mask ' + IntToStr(Masked) + ' px   radius ' + IntToStr(FRadius) +
    '   ' + CvFmtFloat(FLastFillMS, 1) + ' ms', 6, 178, 9, CvAccentCyan);
end;

function TCV644Page.PaintCard(const Index, CX, CY: Integer;
  const Phase: string): Boolean;
var
  X, Y: Integer;
  Watch: TStopwatch;
begin
  Result := False;
  if (Index <> FCard) or (FOrig = nil) or (FMask = nil) then
      Exit;
  { Only the left panel is a brush: the right one is a result, and painting it
    would have no meaning. }
  if (CX < 8) or (CX >= 8 + 128) or (CY < 26) or (CY >= 26 + 128) then
      Exit;
  if Phase = 'down' then
    begin
      FMask.SetSize(CropW, CropH, 0);
      FDabs := 0;
    end;
  X := (CX - 8) * CropW div 128;
  Y := (CY - 26) * CropH div 128;
  Dab(X, Y);
  { During a drag the mask is redrawn on every dab but the fill only every third
    one: a full page repaint is the expensive half, not the algorithm. }
  if (Phase <> 'move') or (FDabs mod 3 = 0) then
    begin
      Watch := TStopwatch.StartNew;
      if FFill <> nil then
          FFill.Free;
      FFill := InpaintPlane(FOrig, FMask, FRadius, imTelea);
      Watch.Stop;
      FLastFillMS := Watch.Elapsed.TotalMilliseconds;
    end;
  RedrawInteractive;
  CvTrace('page', Format('paint card %d at %d,%d %s mask %d',
    [Index + 1, X, Y, Phase, FDabs]));
  Result := True;
end;

procedure TCV644Page.BuildBrushCard;
var
  K: Integer;
begin
  if FMask = nil then
      FMask := TRasterPlane8.Create;
  FMask.SetSize(CropW, CropH, 0);
  if FFill <> nil then
      FreeAndNil(FFill);
  FRaster := TMRaster.Create;
  FRaster.SetSize(360, 200);
  { Open with a hole already drawn: an empty right panel would look like a
    broken card instead of "draw here to see the fill". }
  for K := 40 to 150 do
      Dab(96, K);
  FFill := InpaintPlane(FOrig, FMask, FRadius, imTelea);
  RedrawInteractive;
  AddCard('Paint the hole, watch the fill follow',
    'The mask under the pointer is the only input: every pointer move refills ' +
    'the right panel, so the radius can be judged by drawing, not by reading.',
    'paint the left panel', FRaster, CvAccentRose);
  FCard := CardCount - 1;
  { The card owns the raster now; ask the page for it instead of holding a
    pointer that a rebuild would invalidate. }
  FRaster := CardRaster(FCard);
  SetCardPaintable(FCard, True);
  { The brush and the fill radius read the same field: a stroke that looked 4 px
    wide and got filled as 8 px would make the demo lie about its own knob. }
  Brush := FRadius;
  AddMetric('BRUSH_RADIUS', IntToStr(FRadius));
end;

procedure TCV644Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if (Index <> FCard) or not SameText(Name, 'RADIUS') then
      Exit;
  FRadius := EnsureRange(StrToIntDef(CardParamByName(Index, 'RADIUS'), 4), 1, 24);
  Brush := FRadius;
  AddMetric('BRUSH_RADIUS', IntToStr(FRadius));
end;

procedure TCV644Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  Full, Orig: TRasterPlane8;
  Mask: TRasterPlane8;
  Perf: TCvPerfLog;
  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil;
  Photo := nil;
  Full := nil;
  Orig := nil;
  Mask := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_lena.png');
    Full := TRasterPlane8.Create;
    Full.BuildFromRaster(Photo, gmLuma);
    Orig := CropPlane(Full, 150, 120, CropW, CropH);
    { The interactive card owns a copy of the crop: the local one is freed at
      the end of Build. }
    if FOrig <> nil then
        FOrig.Free;
    FOrig := CropPlane(Full, 150, 120, CropW, CropH);
    FRaster := nil;
    Mask := TRasterPlane8.Create;
    Mask.SetSize(CropW, CropH, 0);
    MaskRect(Mask, 80, 70, 18, 46);

    { The interactive card goes first: seven cards do not fit a 900 px canvas
      grid, and the one card you are meant to touch must never be the clipped
      one. }
    BuildBrushCard;
    NewPatch; BuildMethodCard(Self, Orig, Mask, Patch, Perf);
    NewPatch; BuildRadiusCard(Self, Orig, Patch, Perf);
    NewPatch; BuildWidthCard(Self, Orig, Patch, Perf);
    NewPatch; BuildStripeCard(Self, Patch, Perf);
    NewPatch; BuildCostCard(Self, Orig, Patch, Perf);

    AddCardParam(0, 'RADIUS', IntToStr(FRadius));
    AddCardParam(1, 'RADIUS', IntToStr(FRadius));
    AddCardParam(2, 'RADIUS', IntToStr(FRadius));
    AddCardParam(3, 'RADIUS', IntToStr(FRadius));
    AddCardParam(4, 'RADIUS', IntToStr(FRadius));
    AddCardParam(5, 'RADIUS', IntToStr(FRadius));

    AddNote('InpaintPlane(Src, Mask, InpaintRadius, Method) returns a new plane; the mask only needs non zero bytes in the hole.');
    AddNote('Every RMSE on this page is computed inside the hole only, against the untouched crop, so an untouched rim cannot hide a bad fill.');
    AddNote('The crop is 200 square taken from cvtool_lena.png at (150, 120); the same crop is reused by every card.');
  finally
    Perf.Free;
    if Mask <> nil then Mask.Free;
    if Orig <> nil then Orig.Free;
    if Full <> nil then Full.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV644Page.Create;
begin
  inherited Create('_644_CvTool_Inpaint', 'Inpaint: radius, hole width and method',
    'Telea against Navier-Stokes, the radius as reach of evidence, and the structures diffusion cannot invent.');
  FRadius := 4;
  FCard := -1;
  FDabs := 0;
  FLastFillMS := 0;
end;

destructor TCV644Page.Destroy;
begin
  FFill.Free;
  FMask.Free;
  FOrig.Free;
  inherited;
end;

function CreatePage: TCVPage;
begin
  Result := TCV644Page.Create;
end;

end.
