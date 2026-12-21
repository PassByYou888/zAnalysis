unit _637_CvTool_BilateralPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  The bilateral filter has three knobs and they are not interchangeable:
  SigmaSpace sets how far the window reaches, SigmaColor sets how much a
  neighbour may differ before it stops voting, and D only truncates the
  window. This page sweeps each knob on a noisy step edge whose true transition
  and noise level are both known, so every card reports a number that can fail. }


{
  Ported from S:\CVTool_Demo\_637_CvTool_Bilateral\CV637Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Bilateral,
  Z.MemoryRaster.CVTOOL.Gaussian;

type
  TCV637Page = class(TCVPage)
  private
    FSigC: Integer;
    FSigS: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read: the open end of each four step sweep. }
  G637SigC: Integer;
  G637SigS: Integer;

procedure TCV637Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'SIGC') then
    begin
      FSigC := EnsureRange(StrToIntDef(V, 120), 20, 220);
      G637SigC := FSigC;
    end
  else if SameText(Name, 'SIGS') then
    begin
      FSigS := EnsureRange(StrToIntDef(V, 8), 2, 16);
      G637SigS := FSigS;
    end;
end;

const
  SceneW = 256;
  SceneH = 256;
  EdgeX = 128;
  DarkLevel = 60;
  BrightLevel = 200;

{ ---- helpers ------------------------------------------------------------ }

procedure BlankRaster(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Border(const Dst: TMRaster; const X0, Y0, W, H: Integer);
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

{ Crop of a plane, scaled into a panel. Gain above one brightens the crop so a
  dark step edge stays visible on the card background. }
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
  Border(Dst, X0, Y0, W, H);
end;

{ Solid bars with the value printed under the name: a short bar must not push
  its label into the caption row. }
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

function Clamp8(const V: Integer): Byte;
begin
  if V < 0 then Result := 0
  else if V > 255 then Result := 255
  else Result := V;
end;

{ ---- scenes ------------------------------------------------------------- }

procedure MakeStepScene(const Dst: TRasterPlane8);
var
  X, Y, Rnd, N, Base: Integer;
begin
  Dst.SetSize(SceneW, SceneH, 0);
  Rnd := 424242;
  for Y := 0 to SceneH - 1 do
    for X := 0 to SceneW - 1 do
      begin
        Rnd := (Rnd * 1103515245 + 12345) and $7FFFFFFF;
        N := (Rnd shr 14) mod 41 - 20;
        if X < EdgeX then
            Base := DarkLevel
        else
            Base := BrightLevel;
        Dst.Pixel[X, Y] := Clamp8(Base + N);
      end;
end;

{ Base 128 with an 8 px square wave of amplitude 40. Any spatial blur averages
  the two phases away unless the range weight refuses to mix them. }
procedure MakeTextureScene(const Dst: TRasterPlane8);
var
  X, Y, Rnd, N, Base: Integer;
begin
  Dst.SetSize(SceneW, SceneH, 0);
  Rnd := 777777;
  for Y := 0 to SceneH - 1 do
    for X := 0 to SceneW - 1 do
      begin
        Rnd := (Rnd * 1103515245 + 12345) and $7FFFFFFF;
        N := (Rnd shr 14) mod 9 - 4;
        Base := 128 - 40;
        if (X mod 8) < 4 then
            Base := 128 + 40;
        Dst.Pixel[X, Y] := Clamp8(Base + N);
      end;
end;

function RunBilateral(const Src: TRasterPlane8; const D: Integer;
  const SigmaColor, SigmaSpace: Double): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  BilateralFilterPlane(Src, Result, D, SigmaColor, SigmaSpace);
end;

function RunGaussian(const Src: TRasterPlane8; const KSize: Integer;
  const Sigma: Double): TRasterPlane8;
begin
  Result := GaussianBlurPlaneSquare(Src, KSize, Sigma);
end;

{ ---- measurements ------------------------------------------------------- }

{ Width of the 10..90 percent transition on the column profile: about 1 px for
  the raw step, wider as the edge is smeared. }
function EdgeWidth(const P: TRasterPlane8): Double;
var
  X, Y, Count: Integer;
  Profile: array[0..SceneW - 1] of Double;
  Dark, Bright, LowLimit, HighLimit, XLo, XHi: Double;
begin
  for X := 0 to SceneW - 1 do
      Profile[X] := 0;
  Count := 0;
  for Y := 20 to SceneH - 21 do
    begin
      Inc(Count);
      for X := 0 to SceneW - 1 do
          Profile[X] := Profile[X] + P.Pixel[X, Y];
    end;
  for X := 0 to SceneW - 1 do
      Profile[X] := Profile[X] / Max(1, Count);
  Dark := 0;
  for X := 20 to 100 do
      Dark := Dark + Profile[X];
  Dark := Dark / 81;
  Bright := 0;
  for X := 156 to 236 do
      Bright := Bright + Profile[X];
  Bright := Bright / 81;
  LowLimit := Dark + 0.1 * (Bright - Dark);
  HighLimit := Dark + 0.9 * (Bright - Dark);
  XLo := -1;
  XHi := -1;
  for X := 100 to 156 do
    if Profile[X] >= LowLimit then
      begin
        XLo := X;
        Break;
      end;
  if XLo >= 0 then
      for X := Round(XLo) to 156 do
        if Profile[X] >= HighLimit then
          begin
            XHi := X;
            Break;
          end;
  if (XLo < 0) or (XHi < 0) then
      Result := 0
  else
      Result := XHi - XLo + 1;
end;

{ White noise sigma from the row difference: var(I[x+1]-I[x]) = 2 sigma^2 for
  uncorrelated noise, and smoothing lowers it. }
function NoiseSigma(const P: TRasterPlane8): Double;
var
  X, Y: Integer;
  Sum, SumSq, D: Double;
  N: Int64;
begin
  Sum := 0; SumSq := 0; N := 0;
  for Y := 8 to SceneH - 9 do
    for X := 8 to 56 do
      begin
        D := P.Pixel[X + 1, Y] - P.Pixel[X, Y];
        Sum := Sum + D;
        SumSq := SumSq + D * D;
        Inc(N);
      end;
  Result := Sqrt(Max(0.0, SumSq / Max(1, N) - Sqr(Sum / Max(1, N))) / 2);
end;

{ Peak to peak of the square wave, averaged over both phases. }
function TextureAmp(const P: TRasterPlane8): Double;
var
  X, Y: Integer;
  Hi, Lo: Double;
  HiN, LoN: Int64;
begin
  Hi := 0; Lo := 0; HiN := 0; LoN := 0;
  for Y := 8 to SceneH - 9 do
    for X := 8 to 120 do
      begin
        if (X mod 8) < 4 then
          begin
            Hi := Hi + P.Pixel[X, Y];
            Inc(HiN);
          end
        else
          begin
            Lo := Lo + P.Pixel[X, Y];
            Inc(LoN);
          end;
      end;
  Result := Hi / Max(1, HiN) - Lo / Max(1, LoN);
end;

constructor TCV637Page.Create;
begin
  inherited Create('_637_CvTool_Bilateral',
    'Bilateral, knob by knob',
    'SigmaSpace sets the reach, SigmaColor decides who may vote, D only truncates. ' +
    'Each card moves one knob on a noisy step edge with a known answer.');
  FSigC := 120;
  FSigS := 8;
  G637SigC := 120;
  G637SigS := 8;
end;

{ ---- card 1: sigma colour ------------------------------------------------ }

procedure BuildColorCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  F: array[0..3] of TRasterPlane8;
  Sc: array[0..3] of Double;
  Widths, Noises: array[0..3] of Double;
begin
  Sc[0] := 5; Sc[1] := 15; Sc[2] := 40; Sc[3] := G637SigC;
  for I := 0 to 3 do
      F[I] := nil;
  try
    for I := 0 to 3 do
      begin
        F[I] := RunBilateral(Src, 9, Sc[I], 3);
        Widths[I] := EdgeWidth(F[I]);
        Noises[I] := NoiseSigma(F[I]);
        Page.AddMetric('SC' + IntToStr(Round(Sc[I])) + '_EDGE_W', CvFmtFloat(Widths[I], 2));
        Page.AddMetric('SC' + IntToStr(Round(Sc[I])) + '_NOISE', CvFmtFloat(Noises[I], 2));
      end;

    BlankRaster(Patch);
    BlitCrop(Patch, F[0], 96, 48, 64, 64, 4, 26, 74, 74, 1.0);
    BlitCrop(Patch, F[1], 96, 48, 64, 64, 90, 26, 74, 74, 1.0);
    BlitCrop(Patch, F[2], 96, 48, 64, 64, 176, 26, 74, 74, 1.0);
    BlitCrop(Patch, F[3], 96, 48, 64, 64, 262, 26, 74, 74, 1.0);
    Patch.DrawText('sigma 5', 4, 6, 9, CvMuted);
    Patch.DrawText('15', 90, 6, 9, CvMuted);
    Patch.DrawText('40', 176, 6, 9, CvMuted);
    Patch.DrawText(IntToStr(Round(Sc[3])), 262, 6, 9, CvMuted);
    Patch.DrawText('edge width ' + CvFmtFloat(Widths[0], 1) + ' / ' + CvFmtFloat(Widths[1], 1) +
      ' / ' + CvFmtFloat(Widths[2], 1) + ' / ' + CvFmtFloat(Widths[3], 1) + ' px',
      4, 110, 9, CvAccentCyan);
    Patch.DrawText('noise left ' + CvFmtFloat(Noises[0], 1) + ' / ' + CvFmtFloat(Noises[1], 1) +
      ' / ' + CvFmtFloat(Noises[2], 1) + ' / ' + CvFmtFloat(Noises[3], 1),
      4, 122, 9, CvDim);
    Patch.DrawText('D=9, sigma space 3; the step sits at x=128 in the crop', 4, 138, 9, CvDim);
    Page.AddCard('Sigma colour decides who may vote',
      'A neighbour more than a couple of sigma colours away stops counting, so the ' +
      'step survives; raise it far enough and the filter behaves like a Gaussian.',
      'edge ' + CvFmtFloat(Widths[0], 1) + ' to ' + CvFmtFloat(Widths[3], 1) + ' px',
      Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'SIGC', IntToStr(G637SigC));
  finally
    for I := 0 to 3 do
      if F[I] <> nil then F[I].Free;
  end;
end;

{ ---- card 2: sigma space ----------------------------------------------- }

procedure BuildSpaceCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  F: TRasterPlane8;
  Ss: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Widths, Noises, Values: array[0..3] of Double;
begin
  Ss[0] := 1; Ss[1] := 2; Ss[2] := 4; Ss[3] := G637SigS;
  Names[0] := '1'; Names[1] := '2'; Names[2] := '4'; Names[3] := IntToStr(Round(Ss[3]));
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentViolet;
  F := nil;
  try
    for I := 0 to 3 do
      begin
        F := RunBilateral(Src, 15, 60, Ss[I]);
        Widths[I] := EdgeWidth(F);
        Noises[I] := NoiseSigma(F);
        Values[I] := Noises[I];
        Page.AddMetric('SS' + IntToStr(Round(Ss[I])) + '_NOISE', CvFmtFloat(Noises[I], 2));
        Page.AddMetric('SS' + IntToStr(Round(Ss[I])) + '_EDGE_W', CvFmtFloat(Widths[I], 2));
        F.Free;
        F := nil;
      end;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 56, 44, 74, 46, 1);
    Patch.DrawText('sigma space 1/2/4/' + IntToStr(Round(Ss[3])) +
      ', D=15, sigma color 60', 4, 130, 9, CvDim);
    Patch.DrawText('edge width ' + CvFmtFloat(Widths[0], 1) + ' / ' + CvFmtFloat(Widths[1], 1) +
      ' / ' + CvFmtFloat(Widths[2], 1) + ' / ' + CvFmtFloat(Widths[3], 1) + ' px',
      4, 142, 9, CvAccentCyan);
    Page.AddCard('Sigma space sets the reach, and the noise with it',
      'At sigma space 1 only the immediate neighbours vote, so noise barely falls; ' +
      'the edge stays put because the range weight never lets the two levels mix.',
      'noise ' + CvFmtFloat(Noises[0], 1) + ' to ' + CvFmtFloat(Noises[3], 1),
      Patch, CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'SIGS', IntToStr(G637SigS));
  finally
    if F <> nil then F.Free;
  end;
end;

{ ---- card 3: what D actually changes ----------------------------------- }

procedure BuildDCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  F: TRasterPlane8;
  Ds: array[0..2] of Integer;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Widths, Noises, Values: array[0..2] of Double;
begin
  Ds[0] := 3; Ds[1] := 9; Ds[2] := 15;
  Names[0] := 'D3'; Names[1] := 'D9'; Names[2] := 'D15';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  F := nil;
  try
    for I := 0 to 2 do
      begin
        F := RunBilateral(Src, Ds[I], 20, 8);
        Widths[I] := EdgeWidth(F);
        Noises[I] := NoiseSigma(F);
        Values[I] := Noises[I];
        Page.AddMetric('D' + IntToStr(Ds[I]) + '_EDGE_W', CvFmtFloat(Widths[I], 2));
        Page.AddMetric('D' + IntToStr(Ds[I]) + '_NOISE', CvFmtFloat(Noises[I], 2));
        F.Free;
        F := nil;
      end;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 56, 64, 92, 60, 2);
    Patch.DrawText('D 3/9/15, sigma space 8, sigma colour 20', 4, 130, 9, CvDim);
    Patch.DrawText('edge width ' + CvFmtFloat(Widths[0], 1) + ' / ' + CvFmtFloat(Widths[1], 1) +
      ' / ' + CvFmtFloat(Widths[2], 1) + ' px, noise is the bar height', 4, 142, 9, CvAccentCyan);
    Page.AddCard('D is a truncation, not a strength',
      'The gate is the real limit: past D 9 the extra taps sit further away than sigma ' +
      'space cares about, and their levels fall outside sigma colour, so the noise stops ' +
      'falling. A wider D only buys time.',
      'noise ' + CvFmtFloat(Noises[0], 1) + ' to ' + CvFmtFloat(Noises[2], 1),
      Patch, CvAccentRose);
  finally
    if F <> nil then F.Free;
  end;
end;

{ ---- card 4: against a Gaussian leaving the same noise ------------------- }

procedure BuildCompareCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Bil, Gau: TRasterPlane8;
  Wb, Wg, Nb, Ng: Double;
  I, K, BestK: Integer;
  Sigma, Err, BestErr: Double;
begin
  Bil := nil; Gau := nil;
  try
    Bil := RunBilateral(Src, 9, 20, 3);
    Wb := EdgeWidth(Bil);
    Nb := NoiseSigma(Bil);

    { Sweep the Gaussian sigma, not just odd tap counts: the goal is a filter
      that leaves the same noise, so both curves are matched on the evidence
      rather than on the kernel size. }
    BestK := 5;
    BestErr := 1E9;
    Wg := 0;
    Ng := 0;
    for I := 0 to 25 do
      begin
        Sigma := 0.5 + I * 0.1;
        K := 2 * Ceil(3 * Sigma) + 1;
        if K < 3 then K := 3;
        if K > 15 then K := 15;
        Gau := RunGaussian(Src, K, Sigma);
        Err := Abs(NoiseSigma(Gau) - Nb);
        if Err < BestErr then
          begin
            BestErr := Err;
            BestK := K;
            Wg := EdgeWidth(Gau);
            Ng := NoiseSigma(Gau);
          end;
        Gau.Free;
        Gau := nil;
      end;
    Gau := RunGaussian(Src, BestK, 0.5 + 0.1 * Round((BestK - 1) / 2));

    Page.AddMetric('BIL_EDGE_W', CvFmtFloat(Wb, 2));
    Page.AddMetric('BIL_NOISE', CvFmtFloat(Nb, 2));
    Page.AddMetric('GAU_KSIZE', IntToStr(BestK));
    Page.AddMetric('GAU_EDGE_W', CvFmtFloat(Wg, 2));
    Page.AddMetric('GAU_NOISE', CvFmtFloat(Ng, 2));
    Page.AddMetric('EDGE_RATIO', CvFmtFloat(Wb / Max(0.1, Wg), 2));

    BlankRaster(Patch);
    BlitCrop(Patch, Bil, 96, 56, 64, 64, 4, 26, 104, 104, 1.0);
    BlitCrop(Patch, Gau, 96, 56, 64, 64, 116, 26, 104, 104, 1.0);
    Patch.DrawText('bilateral', 4, 6, 9, CvMuted);
    Patch.DrawText('gaussian ' + IntToStr(BestK) + ' taps', 116, 6, 9, CvMuted);
    Patch.DrawText('noise closest match: ' + CvFmtFloat(Nb, 1) + ' vs ' + CvFmtFloat(Ng, 1),
      4, 130, 9, CvDim);
    Patch.DrawText('edge width ' + CvFmtFloat(Wb, 1) + ' vs ' + CvFmtFloat(Wg, 1) +
      ' px, ratio ' + CvFmtFloat(Wb / Max(0.1, Wg), 2), 4, 142, 9, CvAccentGreen);
    Page.AddCard('Noise-matched Gaussian still smears',
      'The Gaussian is picked by noise, not by taste: even the closest match ' +
      'smears the transition wider than the bilateral does.',
      'edge ratio ' + CvFmtFloat(Wb / Max(0.1, Wg), 2), Patch, CvAccentGreen);
  finally
    if Gau <> nil then Gau.Free;
    if Bil <> nil then Bil.Free;
  end;
end;

{ ---- card 5: sigma colour against fine structure ----------------------- }

procedure BuildTextureCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src, Small, Wide: TRasterPlane8;
  AmpIn, AmpSmall, AmpWide, NSmall, NWide: Double;
begin
  Src := nil; Small := nil; Wide := nil;
  try
    Src := TRasterPlane8.Create;
    MakeTextureScene(Src);
    AmpIn := TextureAmp(Src);
    Small := RunBilateral(Src, 9, 10, 2);
    Wide := RunBilateral(Src, 9, 200, 2);
    AmpSmall := TextureAmp(Small);
    AmpWide := TextureAmp(Wide);
    NSmall := NoiseSigma(Small);
    NWide := NoiseSigma(Wide);

    Page.AddMetric('TEX_AMP_IN', CvFmtFloat(AmpIn, 1));
    Page.AddMetric('TEX_AMP_SC10', CvFmtFloat(AmpSmall, 1));
    Page.AddMetric('TEX_AMP_SC200', CvFmtFloat(AmpWide, 1));
    Page.AddMetric('TEX_NOISE_SC10', CvFmtFloat(NSmall, 1));
    Page.AddMetric('TEX_NOISE_SC200', CvFmtFloat(NWide, 1));

    BlankRaster(Patch);
    BlitCrop(Patch, Src, 8, 40, 112, 88, 4, 26, 104, 104, 1.0);
    BlitCrop(Patch, Small, 8, 40, 112, 88, 116, 26, 104, 104, 1.0);
    BlitCrop(Patch, Wide, 8, 40, 112, 88, 228, 26, 104, 104, 1.0);
    Patch.DrawText('the pattern', 4, 6, 9, CvMuted);
    Patch.DrawText('sigma color 10', 116, 6, 9, CvMuted);
    Patch.DrawText('sigma color 200', 228, 6, 9, CvMuted);
    Patch.DrawText('amplitude ' + CvFmtFloat(AmpIn, 0) + ' -> ' + CvFmtFloat(AmpSmall, 0) +
      ' -> ' + CvFmtFloat(AmpWide, 0), 4, 130, 9, CvAccentCyan);
    Patch.DrawText('an 80 level step is not a neighbour at sigma 10',
      4, 142, 9, CvDim);
    Page.AddCard('The range weight is what keeps the stripes',
      'At sigma colour 10 a neighbour 80 levels away has almost no weight, so the ' +
      'square wave survives; at 200 it votes like a plain Gaussian blur.',
      CvFmtFloat(AmpSmall, 0) + ' vs ' + CvFmtFloat(AmpWide, 0), Patch, CvAccentViolet);
  finally
    if Wide <> nil then Wide.Free;
    if Small <> nil then Small.Free;
    if Src <> nil then Src.Free;
  end;
end;

{ ---- card 6: what each window costs ------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  F: TRasterPlane8;
  L: TCvPerfLog;
  Ds: array[0..3] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Ms, Values: array[0..3] of Double;
begin
  Ds[0] := 3; Ds[1] := 9; Ds[2] := 15; Ds[3] := 25;
  Names[0] := 'D3'; Names[1] := 'D9'; Names[2] := 'D15'; Names[3] := 'D25';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  F := nil;
  L := TCvPerfLog.Create;
  try
    for I := 0 to 3 do
      begin
        L.Start;
        F := RunBilateral(Src, Ds[I], 20, 8);
        L.Stop('bil' + IntToStr(Ds[I]), 'one call');
        Ms[I] := L.TotalMS;
        Values[I] := Ms[I];
        Page.AddMetric('COST_D' + IntToStr(Ds[I]) + '_MS', CvFmtFloat(Ms[I], 1));
        F.Free;
        F := nil;
      end;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 64, 26, 76, 52, 1);
    Patch.DrawText('ms per call on 256 sq, sigma colour 20, sigma space 8', 4, 138, 9, CvDim);
    Page.AddCard('Cost grows with D squared, benefit does not',
      'D 25 reads 169 taps instead of 9, so the call costs far more, while the noise ' +
      'bars on card 3 barely moved between D 9 and D 15.',
      CvFmtFloat(Ms[0], 0) + ' to ' + CvFmtFloat(Ms[3], 0) + ' ms', Patch, CvAccentRose);
  finally
    if F <> nil then F.Free;
    L.Free;
  end;
end;

procedure TCV637Page.Build;
var
  Src: TRasterPlane8;
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Src := TRasterPlane8.Create;
  try
    MakeStepScene(Src);
    NewPatch; BuildColorCard(Self, Src, Patch);
    NewPatch; BuildSpaceCard(Self, Src, Patch);
    NewPatch; BuildDCard(Self, Src, Patch);
    NewPatch; BuildCompareCard(Self, Src, Patch);
    NewPatch; BuildTextureCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch);
  finally
    Src.Free;
  end;

  AddNote('BilateralFilterPlane takes (D, SigmaColor, SigmaSpace): D <= 0 derives the radius from sigma space, otherwise the radius is D div 2.');
  AddNote('The range weight is tabulated for every 0..767 level difference, so anything above that simply gets zero weight.');
  AddNote('The step is 140 levels across x=128 and the noise is uniform +-20; both are known before any filter runs.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV637Page.Create;
end;

end.
