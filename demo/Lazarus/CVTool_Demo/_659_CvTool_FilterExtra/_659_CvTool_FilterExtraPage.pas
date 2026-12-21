unit _659_CvTool_FilterExtraPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Three things live in FilterExtra and each answers a different question.
  SepFilter2D rebuilds a kernel that has an outer product form, and the page
  proves it is the same filter for a fraction of the taps. SqrBoxFilter is the
  second moment, so subtracting the squared first moment gives a local
  variance map with a known truth. Gabor is one orientation and one period, so
  the page measures selectivity in both. }


{
  Ported from S:\CVTool_Demo\_659_CvTool_FilterExtra\CV659Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Filter2D,
  Z.MemoryRaster.CVTOOL.FilterExtra,
  Z.MemoryRaster.CVTOOL.Blur;

type
  { Delphi does not accept "array of Double" as a function result type, only a
    named dynamic array type. }
  TDoubleDynArray = array of Double;

  TCV659Page = class(TCVPage)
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
  { Live values: the variance window and the Gabor wave angle, both knob fed. }
  G659Win: Integer;
  G659The: Integer;

procedure TCV659Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'WIN') then
    begin
      { sepFilter2D rejects an even window, and the chip steps by a percentage,
        so the value is snapped back to odd before it reaches the filter. }
      G659Win := EnsureRange(StrToIntDef(V, 5), 3, 19);
      if not Odd(G659Win) then
        begin
          if G659Win < 19 then
              Inc(G659Win)
          else
              Dec(G659Win);
        end;
    end
  else if SameText(Name, 'THETA') then
    G659The := EnsureRange(StrToIntDef(V, 25), 0, 180);
end;

const
  PlateW = 320;
  PlateH = 240;
  GaussSigma = 2.0;
  StripePeriod = 8.0;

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

{ Blits a float map scaled from 0..High to 0..255, so a variance or sigma map
  becomes visible. }
procedure BlitMap(const Dst: TMRaster; const Map: TCVTOOLFloatMap;
  const X0, Y0, W, H: Integer; const Scale: Double; const Accent: TRColor);
var
  X, Y, PX, PY, V: Integer;
  F: Double;
begin
  if Scale <= 0 then
      Exit;
  for Y := 0 to H - 1 do
    begin
      PY := Y * Map.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Map.Width div W;
          F := Map.Value[PX, PY] / Scale;
          if F > 1 then
              F := 1;
          V := Round(F * 255);
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(
            Round(V * 0.35 + 20), Round(V * 0.85), Round(V * 0.95));
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
  Dst.DrawText('0', X0 + 2, Y0 + H + 2, 9, Accent);
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1: Integer;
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
      for Y := Base - HH to Base do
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

function StdDevRect(const Plane: TRasterPlane8;
  const X0, Y0, X1, Y1: Integer): Double;
var
  X, Y, N: Integer;
  S, S2, M: Double;
begin
  N := 0; S := 0; S2 := 0;
  for Y := Y0 to Y1 do
    for X := X0 to X1 do
      begin
        S := S + Plane.Pixel[X, Y];
        S2 := S2 + Sqr(Plane.Pixel[X, Y]);
        Inc(N);
      end;
  if N = 0 then
      Exit(0);
  M := S / N;
  Result := Sqrt(Max(0, S2 / N - M * M));
end;

{ ---- plates ------------------------------------------------------------- }

{ Mixed content: a gradient, a hard edge, 3 px stripes and one bright bar.
  Everything that a low pass can react to is present in a single plate. }
function BuildTexture: TRasterPlane8;
var
  X, Y, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  for Y := 0 to PlateH - 1 do
    for X := 0 to PlateW - 1 do
      begin
        V := 40 + (X * 55) div PlateW;
        if X >= 160 then
            Inc(V, 115);
        if ((X div 3) mod 2) = 0 then
            Inc(V, 30);
        if (Y >= 96) and (Y < 104) and (X >= 60) and (X < 260) then
            V := 235;
        if V > 255 then
            V := 255;
        Result.Pixel[X, Y] := V;
      end;
end;

{ Three vertical bands, all with mean 120 and noise sigma 0 / 8 / 16. }
function BuildNoisePlate: TRasterPlane8;
var
  X, Y, V, Sigma: Integer;
  Seed: Cardinal;
  D: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  Seed := 20261129;
  for Y := 0 to PlateH - 1 do
    for X := 0 to PlateW - 1 do
      begin
        if X < 100 then
            Sigma := 0
        else if X < 210 then
            Sigma := 8
        else
            Sigma := 16;
        if Sigma = 0 then
            V := 120
        else
          begin
            { One uniform draw, scaled so that its standard deviation is Sigma. }
            D := (RandByte(Seed) mod 1000) / 1000.0;
            V := 120 + Round(Sigma * (D - 0.5) * 3.46);
            if V < 0 then V := 0;
            if V > 255 then V := 255;
          end;
        Result.Pixel[X, Y] := V;
      end;
end;

function BuildStripePlate: TRasterPlane8;
var
  X, Y: Integer;
  A, T: Double;
  V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  A := 25.0 * Pi / 180;   { the plate keeps its own 25 degree stripes }
  for Y := 0 to PlateH - 1 do
    for X := 0 to PlateW - 1 do
      begin
        T := X * Cos(A) + Y * Sin(A);
        V := 128 + Round(60 * Cos(2 * Pi * T / StripePeriod));
        if V < 0 then V := 0;
        if V > 255 then V := 255;
        Result.Pixel[X, Y] := V;
      end;
end;

{ ---- kernels ------------------------------------------------------------ }

function Gauss1D(const N: Integer; const Sigma: Double): TDoubleDynArray;
var
  I, C: Integer;
  S: Double;
begin
  SetLength(Result, N);
  C := N div 2;
  S := 0;
  for I := 0 to N - 1 do
    begin
      Result[I] := Exp(-Sqr(I - C) / (2 * Sigma * Sigma));
      S := S + Result[I];
    end;
  for I := 0 to N - 1 do
      Result[I] := Result[I] / S;
end;

function Gauss2DKernel(const N: Integer; const Sigma: Double): TCVTOOLFilter2DKernel;
var
  X, Y: Integer;
  G, Vals: TDoubleDynArray;
begin
  G := Gauss1D(N, Sigma);
  SetLength(Vals, N * N);
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        Vals[Y * N + X] := G[X] * G[Y];
  Result := CVTOOLMakeFilter2DKernel(N, N, Vals);
end;

{ The stock Gabor kernel is divided by its own sum, and a Gabor kernel sums to
  almost nothing, so the effective gain is arbitrary. The page rebuilds the
  same kernel with an explicit L1 gain and injects 128 as Delta, which keeps
  the signed response instead of letting Filter2D clip its negative half. }
function GaborSigned(const KSize: Integer; const Theta: Double;
  const Lambda: Double): TCVTOOLFilter2DKernel;
var
  Base: TCVTOOLFilter2DKernel;
  Vals: array of Double;
  I, N: Integer;
  S: Double;
begin
  Base := GetGaborKernel(KSize, 4.0, Theta, Lambda, 0.5, 0);
  N := Base.Width * Base.Height;
  SetLength(Vals, N);
  S := 0;
  for I := 0 to N - 1 do
      S := S + Abs(Base.Data[I]);
  if S < 1e-12 then
      S := 1;
  for I := 0 to N - 1 do
      Vals[I] := Base.Data[I] / S;
  Result := CVTOOLMakeFilter2DKernel(Base.Width, Base.Height, Vals);
end;

{ Amplitude of a signed response map: the standard deviation of the pixels
  around the injected 128 level, measured in the interior only. }
function RespAmp(const Outp: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  S, S2, M: Double;
begin
  N := 0; S := 0; S2 := 0;
  for Y := 30 to Outp.Height - 31 do
    for X := 30 to Outp.Width - 31 do
      begin
        S := S + Outp.Pixel[X, Y];
        S2 := S2 + Sqr(Outp.Pixel[X, Y]);
        Inc(N);
      end;
  if N = 0 then
      Exit(0);
  M := S / N;
  Result := Sqrt(Max(0, S2 / N - M * M));
end;

{ ---- card 1: separable is the same filter ------------------------------- }

procedure BuildSepCard(const Page: TCVPage; const Src, Sep, Full: TRasterPlane8;
  const Patch: TMRaster; const MaxDiff, Counted: Integer);
begin
  Page.AddMetric('SEP_MAXDIFF', IntToStr(MaxDiff));
  Page.AddMetric('SEP_DIFF_PX', IntToStr(Counted));
  ClearPatch(Patch);
  BlitPlane(Patch, Sep, 6, 10, 150, 112);
  BlitPlane(Patch, Full, 176, 10, 150, 112);
  Patch.DrawText('row then column', 6, 128, 9, CvMuted);
  Patch.DrawText('one 9 x 9 kernel', 176, 128, 9, CvMuted);
  Patch.DrawText('largest difference ' + IntToStr(MaxDiff) + ' of 255, on ' +
    IntToStr(Counted) + ' pixels', 6, 144, 9, CvAccentCyan);
  Page.AddCard('Two passes are the same filter',
    'A gaussian of size 9 x 9 factors into one row vector and one column ' +
    'vector, so the 81 tap kernel can be applied as 18 taps in two passes. ' +
    'The two images below come from the two entry points on the same plate; ' +
    'the difference is rounding, not the operator.',
    'max diff ' + IntToStr(MaxDiff), Patch, CvAccentCyan);
end;

{ ---- card 2: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Row9, Col9, Row15, Col15: TDoubleDynArray;
  K9, K15: TCVTOOLFilter2DKernel;
  P: TRasterPlane8;
  I, J, Reps: Integer;
begin
  Row9 := Gauss1D(9, GaussSigma);
  Col9 := Gauss1D(9, GaussSigma);
  Row15 := Gauss1D(15, 3.0);
  Col15 := Gauss1D(15, 3.0);
  K9 := Gauss2DKernel(9, GaussSigma);
  K15 := Gauss2DKernel(15, 3.0);
  Names[0] := 'sep 9'; Names[1] := '2D 9'; Names[2] := 'sep 15'; Names[3] := '2D 15';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentRose;
  Cols[2] := CvAccentCyan; Cols[3] := CvAccentRose;

  Perf.Start;
  for J := 1 to 10 do
    begin
      P := SepFilter2DPlane(Src, Row9, Col9, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_sep9', '18 taps');
  Ms[0] := Perf.ByName('cost_sep9').Milliseconds / 10;

  Perf.Start;
  for J := 1 to 10 do
    begin
      P := Filter2DPlane(Src, K9, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_2d9', '81 taps');
  Ms[1] := Perf.ByName('cost_2d9').Milliseconds / 10;

  Perf.Start;
  for J := 1 to 10 do
    begin
      P := SepFilter2DPlane(Src, Row15, Col15, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_sep15', '30 taps');
  Ms[2] := Perf.ByName('cost_sep15').Milliseconds / 10;

  Reps := 5;
  Perf.Start;
  for J := 1 to Reps do
    begin
      P := Filter2DPlane(Src, K15, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_2d15', '225 taps');
  Ms[3] := Perf.ByName('cost_2d15').Milliseconds / Reps;

  for I := 0 to 3 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));
  Page.AddMetric('TAP_RATIO_9', CvFmtFloat(Ms[1] / Max(Ms[0], 0.01), 2));
  Page.AddMetric('TAP_RATIO_15', CvFmtFloat(Ms[3] / Max(Ms[2], 0.01), 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 26, 78, 54, 2);
  Patch.DrawText('ms per call on 320 x 240, ten calls averaged', 4, 126, 9, CvDim);
  Patch.DrawText('the same output, priced by tap count', 4, 140, 9, CvAccentRose);
  Page.AddCard('81 taps become 18',
    'The 2D kernel touches every pixel 81 times and the separable pair 18 ' +
    'times for the same answer; at 15 x 15 the gap is 225 against 30. At 9 ' +
    'the measured ratio stays well under the tap ratio because both paths pay ' +
    'the same fixed price for allocation and borders; at 15 the taps dominate ' +
    'and the gap widens to ' + CvFmtFloat(Ms[3] / Max(Ms[2], 0.01), 1) + 'x.',
    CvFmtFloat(Ms[3] / Max(Ms[2], 0.01), 1) + 'x at 15', Patch, CvAccentRose);
end;

{ ---- card 3: squared box is a variance meter ---------------------------- }

procedure BuildVarianceCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Sq, VarMap: TCVTOOLFloatMap;
  Mean: TRasterPlane8;
  X, Y, K, N: Integer;
  Sigma: array[0..2] of Double;
  Truth: array[0..2] of Double;
  Sum: Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  R: array[0..2] of Integer;
begin
  Sq := SqrBoxFilterPlane(Src, G659Win);
  Mean := BoxFilterPlane(Src, G659Win, G659Win, True, bmReflect101);
  VarMap := TCVTOOLFloatMap.Create;
  try
    VarMap.SetSize(PlateW, PlateH, 0);
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        VarMap.Value[X, Y] := Max(0, Sq.Value[X, Y] -
          Sqr(Mean.Pixel[X, Y]));
    R[0] := 40; R[1] := 140; R[2] := 240;
    Truth[0] := 0; Truth[1] := 8; Truth[2] := 16;
    for K := 0 to 2 do
      begin
        Sum := 0; N := 0;
        for Y := 20 to PlateH - 21 do
          for X := R[K] - 25 to R[K] + 25 do
            begin
              Sum := Sum + VarMap.Value[X, Y];
              Inc(N);
            end;
        Sigma[K] := Sqrt(Sum / N);
        Page.AddMetric('SIGMA_BAND' + IntToStr(K), CvFmtFloat(Sigma[K], 2));
      end;
    Names[0] := 'band 1'; Names[1] := 'band 2'; Names[2] := 'band 3';
    Cols[0] := CvDim; Cols[1] := CvAccentGreen; Cols[2] := CvAccentLime;
    Page.AddMetric('SIGMA_ERR_MAX', CvFmtFloat(Max(Abs(Sigma[0] - Truth[0]),
      Max(Abs(Sigma[1] - Truth[1]), Abs(Sigma[2] - Truth[2]))), 2));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 6, 10, 150, 100);
    BlitMap(Patch, VarMap, 176, 10, 150, 100, 400, CvAccentGreen);
    Patch.DrawText('sigma 0 / 8 / 16', 6, 120, 9, CvMuted);
    Patch.DrawText('local variance, scaled to 400', 176, 120, 9, CvMuted);
    Patch.DrawText('recovered ' + CvFmtFloat(Sigma[0], 1) + ' / ' +
      CvFmtFloat(Sigma[1], 1) + ' / ' + CvFmtFloat(Sigma[2], 1), 6, 136, 9,
      CvAccentGreen);
    Patch.DrawText('E[x^2] - E[x]^2 on a ' + IntToStr(G659Win) + ' x ' +
      IntToStr(G659Win) + ' window', 6, 148, 9, CvDim);
    Page.AddCard('A squared box plus a box is a variance',
      'SqrBoxFilter returns the mean of the squares; BoxFilter returns the ' +
      'mean. Subtracting one square from the other leaves the local second ' +
      'central moment, so three bands that differ only in noise come back as ' +
      'three different heights, and the flat band comes back as zero.',
      'sigma ' + CvFmtFloat(Sigma[2], 1) + ' of 16', Patch, CvAccentGreen);
    Page.AddCardParam(Page.CardCount - 1, 'WIN', IntToStr(G659Win));
  finally
    VarMap.Free;
    Mean.Free;
    Sq.Free;
  end;
end;

{ ---- card 4: gabor answers one orientation ------------------------------ }

procedure BuildOrientCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Aligned, Ortho, Raw: TRasterPlane8;
  Ka, Ko: TCVTOOLFilter2DKernel;
  AmpA, AmpO, RawMean: Double;
  X, Y, N, Sat: Integer;
begin
  Ka := GaborSigned(21, G659The * Pi / 180, StripePeriod);
  Ko := GaborSigned(21, (G659The + 90) * Pi / 180, StripePeriod);
  Aligned := Filter2DPlane(Src, Ka, bmReflect101, 0, 128);
  Ortho := Filter2DPlane(Src, Ko, bmReflect101, 0, 128);
  Raw := GaborFilterPlane(Src, 21, 4.0, G659The * Pi / 180, StripePeriod,
    0.5, 0);
  try
    AmpA := RespAmp(Aligned);
    AmpO := RespAmp(Ortho);
    Page.AddMetric('GABOR_AMP_ALIGNED', CvFmtFloat(AmpA, 2));
    Page.AddMetric('GABOR_AMP_ORTHO', CvFmtFloat(AmpO, 3));

    { The stock entry point normalises by a near zero sum and clips at both
      ends; the share of saturated pixels says how much of the map survives. }
    Sat := 0; N := 0; RawMean := 0;
    for Y := 30 to Raw.Height - 31 do
      for X := 30 to Raw.Width - 31 do
        begin
          if (Raw.Pixel[X, Y] = 0) or (Raw.Pixel[X, Y] = 255) then
              Inc(Sat);
          RawMean := RawMean + Raw.Pixel[X, Y];
          Inc(N);
        end;
    Page.AddMetric('GABOR_RAW_SAT_PCT', CvFmtFloat(100 * Sat / Max(N, 1), 1));
    Page.AddMetric('GABOR_RAW_MEAN', CvFmtFloat(RawMean / Max(N, 1), 1));

    ClearPatch(Patch);
    BlitPlane(Patch, Aligned, 6, 10, 150, 100);
    BlitPlane(Patch, Ortho, 176, 10, 150, 100);
    Patch.DrawText('theta ' + IntToStr(G659The) + ' (across the stripes)', 6, 120, 9, CvMuted);
    Patch.DrawText('theta ' + IntToStr(G659The + 90) + ' (along them)', 176, 120, 9, CvMuted);
    Patch.DrawText('amplitude ' + CvFmtFloat(AmpA, 1) + ' against ' +
      CvFmtFloat(AmpO, 2), 6, 136, 9, CvAccentViolet);
    Patch.DrawText('stock entry point: ' + CvFmtFloat(100 * Sat / Max(N, 1), 1) +
      '% of pixels clipped', 6, 148, 9, CvAccentRose);
    Page.AddCard('A Gabor answers one orientation',
      'The kernel is a cosine under a gaussian, so it responds to stripes ' +
      'parallel to its own wave vector and ignores the perpendicular ones. ' +
      'The two maps are the same plate seen by two kernels 90 degrees apart: ' +
      'one oscillates twice per stripe, the other crosses them and averages ' +
      'them out. Delta 128 keeps the sign; GaborFilterPlane itself normalises ' +
      'by a near zero kernel sum and clips, which is why almost every pixel ' +
      'of its output sits at 0 or 255.',
      CvFmtFloat(AmpA, 1) + ' vs ' + CvFmtFloat(AmpO, 2), Patch, CvAccentViolet);
    Page.AddCardParam(Page.CardCount - 1, 'THETA', IntToStr(G659The));
  finally
    Raw.Free;
    Ortho.Free;
    Aligned.Free;
  end;
end;

{ ---- card 5: lambda has to match the stripes ---------------------------- }

procedure BuildLambdaCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Lambdas: array[0..3] of Double;
  Amp: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  K: TCVTOOLFilter2DKernel;
  P: TRasterPlane8;
  I: Integer;
begin
  Lambdas[0] := 4; Lambdas[1] := 6; Lambdas[2] := 8; Lambdas[3] := 12;
  for I := 0 to 3 do
    begin
      K := GaborSigned(21, G659The * Pi / 180, Lambdas[I]);
      P := Filter2DPlane(Src, K, bmReflect101, 0, 128);
      try
        Amp[I] := RespAmp(P);
      finally
        P.Free;
      end;
      Names[I] := 'lambda ' + CvFmtFloat(Lambdas[I], 0);
      Cols[I] := CvAccentViolet;
      Page.AddMetric('GABOR_LAMBDA' + IntToStr(Round(Lambdas[I])),
        CvFmtFloat(Amp[I], 2));
    end;
  ClearPatch(Patch);
  BarPlot(Patch, Amp, Names, Cols, 82, 58, 22, 78, 54, 1);
  Patch.DrawText('response amplitude on 8 px stripes', 4, 126, 9, CvDim);
  Patch.DrawText('lambda 4 sees nothing at all', 4, 140, 9, CvAccentViolet);
  Page.AddCard('Lambda is the period, not a width',
    'The cosine sits inside the kernel, so lambda selects the stripe spacing ' +
    'the filter is tuned to, not how wide a structure it tolerates. At ' +
    'lambda 8 the cosine matches the stripes and the amplitude is highest; ' +
    'at 4 it fits two oscillations per stripe and cancels itself; at 12 it ' +
    'covers one and a half stripes, so half of its lobes land on the wrong ' +
    'phase and the response falls back to about 60 percent.',
    'lambda 8 peaks', Patch, CvAccentViolet);
end;

{ ---- card 6: cost of the gabor path ------------------------------------- }

procedure BuildGaborCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  K: TCVTOOLFilter2DKernel;
  Row, Col: TDoubleDynArray;
  P: TRasterPlane8;
  I, J: Integer;
begin
  Names[0] := 'gabor 21'; Names[1] := 'sep 9'; Names[2] := 'gabor 31';
  Cols[0] := CvAccentViolet; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;

  K := GaborSigned(21, G659The * Pi / 180, StripePeriod);
  Perf.Start;
  for J := 1 to 3 do
    begin
      P := Filter2DPlane(Src, K, bmReflect101, 0, 128);
      P.Free;
    end;
  Perf.Stop('cost_gabor21', '441 taps');
  Ms[0] := Perf.ByName('cost_gabor21').Milliseconds / 3;

  Row := Gauss1D(9, GaussSigma);
  Col := Gauss1D(9, GaussSigma);
  Perf.Start;
  for J := 1 to 10 do
    begin
      P := SepFilter2DPlane(Src, Row, Col, bmReflect101);
      P.Free;
    end;
  Perf.Stop('cost_sep9b', '18 taps');
  Ms[1] := Perf.ByName('cost_sep9b').Milliseconds / 10;

  K := GaborSigned(31, G659The * Pi / 180, StripePeriod);
  Perf.Start;
  for J := 1 to 2 do
    begin
      P := Filter2DPlane(Src, K, bmReflect101, 0, 128);
      P.Free;
    end;
  Perf.Stop('cost_gabor31', '961 taps');
  Ms[2] := Perf.ByName('cost_gabor31').Milliseconds / 2;

  for I := 0 to 2 do
      Page.AddMetric('COST_G' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 26, 78, 54, 1);
  Patch.DrawText('ms per call on 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('a gabor is not separable, so the taps are the price', 4, 140, 9,
    CvAccentRose);
  Page.AddCard('A Gabor cannot be split in two',
    'Nothing about a rotated cosine under an ellipse factors into a row ' +
    'vector times a column vector, so every tap is paid for: 441 taps at 21 ' +
    'and 961 at 31, against 18 for the separable pair that produced the same ' +
    'image on card 1. A bank of eight orientations multiplies the leftmost ' +
    'bar by eight, which is what decides the window size in practice.',
    CvFmtFloat(Ms[2], 1) + ' ms at 31', Patch, CvAccentRose);
end;

procedure TCV659Page.Build;
var
  Patch: TMRaster;
  Src, Sep9, Full9, Noise, Stripe: TRasterPlane8;
  Row9, Col9: TDoubleDynArray;
  K9: TCVTOOLFilter2DKernel;
  MaxDiff, Counted, X, Y: Integer;
  D: Integer;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Src := nil; Sep9 := nil; Full9 := nil; Noise := nil; Stripe := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildTexture;
    Row9 := Gauss1D(9, GaussSigma);
    Col9 := Gauss1D(9, GaussSigma);
    K9 := Gauss2DKernel(9, GaussSigma);
    Sep9 := SepFilter2DPlane(Src, Row9, Col9, bmReflect101);
    Full9 := Filter2DPlane(Src, K9, bmReflect101);

    MaxDiff := 0; Counted := 0;
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        begin
          D := Abs(Sep9.Pixel[X, Y] - Full9.Pixel[X, Y]);
          if D > MaxDiff then
              MaxDiff := D;
          if D <> 0 then
              Inc(Counted);
        end;

    NewPatch; BuildSepCard(Self, Src, Sep9, Full9, Patch, MaxDiff, Counted);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);
    Noise := BuildNoisePlate;
    NewPatch; BuildVarianceCard(Self, Noise, Patch);
    Stripe := BuildStripePlate;
    NewPatch; BuildOrientCard(Self, Stripe, Patch);
    NewPatch; BuildLambdaCard(Self, Stripe, Patch);
    NewPatch; BuildGaborCostCard(Self, Stripe, Patch, Perf);

    AddNote('SepFilter2DPlane takes row and column kernels; Filter2DPlane takes the full matrix. Both are correlation, both default to reflect101.');
    AddNote('SqrBoxFilterPlane returns a float map of E[x^2]; subtract the square of BoxFilterPlane to get the variance.');
    AddNote('GaborFilterPlane normalises by the kernel sum, which is near zero for a zero mean kernel, and clips at 0 and 255.');
  finally
    Perf.Free;
    if Stripe <> nil then Stripe.Free;
    if Noise <> nil then Noise.Free;
    if Full9 <> nil then Full9.Free;
    if Sep9 <> nil then Sep9.Free;
    if Src <> nil then Src.Free;
  end;
end;

constructor TCV659Page.Create;
begin
  inherited Create('_659_CvTool_FilterExtra', 'Separable, squared box, Gabor',
    'One kernel in two passes, one moment in two maps, one orientation.');
  G659Win := 5;
  G659The := 25;
end;

function CreatePage: TCVPage;
begin
  Result := TCV659Page.Create;
end;

end.
