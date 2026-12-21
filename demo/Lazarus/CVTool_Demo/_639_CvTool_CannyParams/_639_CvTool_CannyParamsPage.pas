unit _639_CvTool_CannyParamsPage;

{ Canny knobs: the Sobel aperture decides how much noise the gradient sees,
  the threshold pair decides how much of the chain survives, and L2 changes the
  measure the ratio is applied to.  Each card runs on the same plate. }


{
  Ported from S:\CVTool_Demo\_639_CvTool_CannyParams\CV639Page.pas.  What changed:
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
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Canny, Z.MemoryRaster.CVTOOL.Gaussian,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV639Page = class(TCVPage)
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
  { Aperture shared by the live pair card and the L1/L2 card. Unit level because
    both cards are drawn by standalone procedures without page fields. }
  G639Apert: Integer = 3;

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBg;
end;

function BlankRaster: TMRaster;
begin
  Result := TMRaster.Create;
  Result.SetSize(336, 172);
  Result.Pixel[0, 0] := CvBg;
end;

{ Nearest neighbour, so a 720 wide plate lands crisply in a 148 window. }
procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X, Y, W, H: Integer);
var
  SX, SY: Integer;
  V: Byte;
begin
  for SY := 0 to H - 1 do
    for SX := 0 to W - 1 do
      begin
        V := Src.Pixel[SX * Src.Width div W, SY * Src.Height div H];
        Dst.Pixel[X + SX, Y + SY] := RColor(V, V, V);
      end;
end;

procedure BlitMask(const Dst: TMRaster; const Mask: TMorphologyBinaryzation;
  const X, Y, W, H: Integer);
var
  SX, SY: Integer;
begin
  for SY := 0 to H - 1 do
    for SX := 0 to W - 1 do
      if Mask.Pixel[SX * Mask.Width div W, SY * Mask.Height div H] then
          Dst.Pixel[X + SX, Y + SY] := RColor(230, 240, 255)
      else
          Dst.Pixel[X + SX, Y + SY] := RColor(18, 20, 24);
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
    if (X >= 0) and (X < Dst.Width) then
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

function LoadLena: TRasterPlane8;
var
  Img: TMRaster;
begin
  Result := TRasterPlane8.Create;
  Img := CvLoadImage('cvtool_lena.png');
  try
    Result.BuildFromRaster(Img, gmAverage);
  finally
    Img.Free;
  end;
end;

function LoadShapes: TRasterPlane8;
var
  Img: TMRaster;
begin
  Result := TRasterPlane8.Create;
  Img := CvLoadImage('cvtool_shapes.png');
  try
    Result.BuildFromRaster(Img, gmAverage);
  finally
    Img.Free;
  end;
end;

{ A noisy copy: uniform +-Amp, which is the pattern the aperture test needs. }
function NoisyCopy(const Src: TRasterPlane8; const Amp: Integer): TRasterPlane8;
var
  X, Y, Rnd, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 0);
  Rnd := 987654321;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Rnd := Rnd * 1103515245 + 12345;
        V := Src.Pixel[X, Y] + ((Rnd shr 15) mod (2 * Amp + 1)) - Amp;
        if V < 0 then V := 0;
        if V > 255 then V := 255;
        Result.Pixel[X, Y] := Byte(V);
      end;
end;

procedure RunCanny(const Src: TRasterPlane8; const Low, High: Double;
  const Aperture: Integer; const L2: Boolean;
  const Dst: TMorphologyBinaryzation);
begin
  CannyEdgePlane(Src, Dst, Low, High, Aperture, L2);
end;

function EdgeCount(const Mask: TMorphologyBinaryzation): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Mask.Height - 1 do
    for X := 0 to Mask.Width - 1 do
      if Mask.Pixel[X, Y] then
          Inc(Result);
end;

function MaskDiff(const A, B: TMorphologyBinaryzation): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      if A.Pixel[X, Y] <> B.Pixel[X, Y] then
          Inc(Result);
end;

{ ---- card 1: the plate and a default edge map -------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Lo, Hi: Integer; const Aperture: Integer);
var
  Mask: TMorphologyBinaryzation;
  N: Integer;
  Tag: string;
begin
  Mask := TMorphologyBinaryzation.Create;
  try
    RunCanny(Src, Lo, Hi, Aperture, False, Mask);
    N := EdgeCount(Mask);
    Tag := Format('edges %d/%d a%d', [Lo, Hi, Aperture]);
    ClearPatch(Patch);
    BlitPlane(Patch, Src, 4, 22, 148, 148);
    BlitMask(Patch, Mask, 160, 22, 148, 148);
    Patch.DrawText('plate', 4, 4, 9, CvMuted);
    Patch.DrawText(Tag, 160, 4, 9, CvMuted);
    Page.AddMetric('BASE_EDGES', CvFmtInt(N));
    Page.AddMetric('BASE_PCT', CvFmtFloat(N * 100 / (Src.Width * Src.Height), 2));
    Page.AddCard('Two thresholds, one chain',
      'High marks the strong starts, low lets the chain continue into weaker ' +
      'neighbours; changing either one changes which chains survive, not the pixel ' +
      'test itself. Live pair: LO ' + IntToStr(Lo) + ' / HI ' + IntToStr(Hi) +
      ', aperture ' + IntToStr(Aperture) + '.',
      Tag, Patch, CvAccentBlue);
  finally
    Mask.Free;
  end;
end;

{ ---- card 2: aperture on a noisy plate --------------------------------- }

procedure BuildApertureCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I, N: Integer;
  Noisy: TRasterPlane8;
  Aps: array[0..3] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Cnts: array[0..3] of Double;
  Mask: TMorphologyBinaryzation;
begin
  Aps[0] := 3; Aps[1] := 5; Aps[2] := 7; Aps[3] := -1;
  Names[0] := '3'; Names[1] := '5'; Names[2] := '7'; Names[3] := 'scharr';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentViolet;
  Cols[2] := CvAccentCyan; Cols[3] := CvAccentGreen;
  Noisy := NoisyCopy(Src, 15);
  Mask := TMorphologyBinaryzation.Create;
  try
    for I := 0 to 3 do
      begin
        RunCanny(Noisy, 20, 60, Aps[I], False, Mask);
        N := EdgeCount(Mask);
        Cnts[I] := N;
        Page.AddMetric('AP' + Names[I] + '_NOISY', CvFmtInt(N));
        RunCanny(Src, 20, 60, Aps[I], False, Mask);
        Page.AddMetric('AP' + Names[I] + '_CLEAN', CvFmtInt(EdgeCount(Mask)));
      end;
    ClearPatch(Patch);
    BarPlot(Patch, Cnts, Names, Cols, 92, 60, 40, 72, 44, 0);
    Patch.DrawText('aperture 3/5/7/scharr, noise +-15, 20/60', 4, 130, 9, CvDim);
    Patch.DrawText('bar is the number of edge pixels', 4, 142, 9, CvAccentCyan);
    Page.AddCard('Aperture raises the gain',
      'The Sobel kernel is not normalised: a wider aperture smooths more but also ' +
      'raises the response gain, so at a fixed threshold pair the wider opening ' +
      'reports more noise edges, not fewer; the thresholds must move with the gain.',
      'noisy ' + CvFmtFloat(Cnts[0], 0) + ' / ' + CvFmtFloat(Cnts[1], 0) + ' / ' +
      CvFmtFloat(Cnts[2], 0) + ' / ' + CvFmtFloat(Cnts[3], 0), Patch, CvAccentViolet);
  finally
    Mask.Free;
    Noisy.Free;
  end;
end;

{ ---- card 3: the low threshold ----------------------------------------- }

procedure BuildHysteresisCard(const Page: TCVPage; const Src: TRasterPlane8;  { the blurred plate }
  const Patch: TMRaster);
var
  I, N: Integer;
  Lows: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Cnts: array[0..3] of Double;
  Mask: TMorphologyBinaryzation;
begin
  Lows[0] := 5; Lows[1] := 10; Lows[2] := 20; Lows[3] := 40;
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentBlue; Cols[3] := CvAccentRose;
  Mask := TMorphologyBinaryzation.Create;
  try
    for I := 0 to 3 do
      begin
        Names[I] := CvFmtFloat(Lows[I], 0);
        RunCanny(Src, Lows[I], 60, 3, False, Mask);
        N := EdgeCount(Mask);
        Cnts[I] := N;
        Page.AddMetric('LOW' + Names[I] + '_EDGES', CvFmtInt(N));
      end;
    ClearPatch(Patch);
    BarPlot(Patch, Cnts, Names, Cols, 92, 60, 40, 72, 44, 0);
    Patch.DrawText('low 5/10/20/40 at high 60 on the photo', 4, 130, 9, CvDim);
    Patch.DrawText('bar is the number of edge pixels', 4, 142, 9, CvAccentCyan);
    Page.AddCard('The low threshold keeps the chains alive',
      'A photo has plenty of pixels between the two limits, so the low threshold ' +
      'has work to do: raising it cuts the continuation pixels, chains shorten, and ' +
      'the strong starts stay because the high limit never moved.',
      CvFmtFloat(Cnts[0], 0) + ' to ' + CvFmtFloat(Cnts[3], 0), Patch, CvAccentBlue);
  finally
    Mask.Free;
  end;
end;

{ ---- card 4: L1 against L2 --------------------------------------------- }

procedure BuildGradientCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  M1, M2: TMorphologyBinaryzation;
  N1, N2, D: Integer;
begin
  M1 := TMorphologyBinaryzation.Create;
  M2 := TMorphologyBinaryzation.Create;
  try
    RunCanny(Src, 20, 60, G639Apert, False, M1);
    RunCanny(Src, 20, 60, G639Apert, True, M2);
    N1 := EdgeCount(M1);
    N2 := EdgeCount(M2);
    D := MaskDiff(M1, M2);
    ClearPatch(Patch);
    BlitMask(Patch, M1, 4, 22, 148, 148);
    BlitMask(Patch, M2, 160, 22, 148, 148);
    Patch.DrawText('L1 |gx| + |gy|  ' + CvFmtInt(N1), 4, 4, 9, CvMuted);
    Patch.DrawText('L2 sqrt of squares  ' + CvFmtInt(N2), 160, 4, 9, CvMuted);
    Page.AddMetric('L1_EDGES', CvFmtInt(N1));
    Page.AddMetric('L2_EDGES', CvFmtInt(N2));
    Page.AddMetric('L1L2_DIFF', CvFmtInt(D));

    Page.AddCard('L1 and L2 disagree at the corners',
      'L1 sums the two derivatives, L2 takes their length, so a diagonal edge reads ' +
      'about 1.41 times higher under L2; the same thresholds therefore admit ' +
      'different pixels although nothing else changed.',
      CvFmtFloat(D, 0) + ' pixels differ', Patch, CvAccentGreen);
  finally
    M1.Free;
    M2.Free;
  end;
end;

{ ---- card 5: noise against the thresholds ------------------------------ }

procedure BuildNoiseCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I, N: Integer;
  Noisy: TRasterPlane8;
  Amps: array[0..2] of Integer;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Cnts: array[0..2] of Double;
  Mask: TMorphologyBinaryzation;
begin
  Amps[0] := 0; Amps[1] := 10; Amps[2] := 25;
  Names[0] := 'clean'; Names[1] := '+10'; Names[2] := '+25';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentViolet; Cols[2] := CvAccentRose;
  Mask := TMorphologyBinaryzation.Create;
  try
    for I := 0 to 2 do
      begin
        if Amps[I] = 0 then
            Noisy := nil
        else
            Noisy := NoisyCopy(Src, Amps[I]);
        try
          if Noisy = nil then
              RunCanny(Src, 30, 90, 3, False, Mask)
          else
              RunCanny(Noisy, 30, 90, 3, False, Mask);
          N := EdgeCount(Mask);
          Cnts[I] := N;
          Page.AddMetric('NOISE' + Names[I] + '_EDGES', CvFmtInt(N));
        finally
          if Noisy <> nil then
              Noisy.Free;
        end;
      end;
    ClearPatch(Patch);
    BarPlot(Patch, Cnts, Names, Cols, 92, 60, 60, 110, 60, 0);
    Patch.DrawText('noise 0/10/25, thresholds 30/90, aperture 3', 4, 130, 9, CvDim);
    Patch.DrawText('bar is the number of edge pixels', 4, 142, 9, CvAccentCyan);
    Page.AddCard('Noise turns into edges above the low limit',
      'The thresholds are fixed here, so every noisy pixel that clears the high ' +
      'limit starts a new chain; a real pipeline raises the pair with the noise ' +
      'instead of keeping it.',
      CvFmtFloat(Cnts[0], 0) + ' to ' + CvFmtFloat(Cnts[2], 0), Patch, CvAccentRose);
  finally
    Mask.Free;
  end;
end;

{ ---- card 6: aperture cost --------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  I: Integer;
  Aps: array[0..3] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Ms: array[0..3] of Double;
  L: TCvPerfLog;
  Mask: TMorphologyBinaryzation;
begin
  Aps[0] := 3; Aps[1] := 5; Aps[2] := 7; Aps[3] := -1;
  Names[0] := '3'; Names[1] := '5'; Names[2] := '7'; Names[3] := 'scharr';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  L := TCvPerfLog.Create;
  Mask := TMorphologyBinaryzation.Create;
  try
    for I := 0 to 3 do
      begin
        L.Start;
        RunCanny(Src, 20, 60, Aps[I], False, Mask);
        L.Stop('canny' + Names[I], 'one call');
        Ms[I] := L.TotalMS;
        Page.AddMetric('COST_' + Names[I] + '_MS', CvFmtFloat(Ms[I], 1));
      end;
    ClearPatch(Patch);
    BarPlot(Patch, Ms, Names, Cols, 92, 60, 40, 72, 44, 1);
    Patch.DrawText('ms per call on the full plate, 20/60', 4, 132, 9, CvDim);
    Page.AddCard('The aperture also sets the bill',
      'The smoothing kernel runs over every pixel before the derivative, so a wider ' +
      'kernel costs more work; scharr is a fixed 3x3 and stays near the 3x3 price.',
      CvFmtFloat(Ms[0], 1) + ' to ' + CvFmtFloat(Ms[3], 1) + ' ms', Patch, CvAccentCyan);
  finally
    Mask.Free;
    L.Free;
  end;
end;

constructor TCV639Page.Create;
begin
  inherited Create('_639_CvTool_CannyParams', 'Canny: aperture, hysteresis, L1 or L2', '');
end;

{ LO and HI live under card 1, so the card knob has to land in the page level
  variables Build reads.  The surface rebuilds right after this returns. }
procedure TCV639Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if SameText(Name, 'LO') or SameText(Name, 'HI') then
      SetParam(Name, CardParamByName(Index, Name))
  else if SameText(Name, 'APERT') then
    begin
      G639Apert := EnsureRange(StrToIntDef(CardParamByName(Index, 'APERT'), 3), 3, 7);
      if not (G639Apert in [3, 5, 7]) then G639Apert := 3;
    end;
end;

procedure TCV639Page.Build;
var
  Src, Soft, Photo: TRasterPlane8;
  Patch: TMRaster;
  LoT, HiT: Integer;
begin
  Src := LoadShapes;
  Soft := nil;
  Photo := nil;
  LoT := StrToIntDef(ParamValue('LO'), 20);
  HiT := StrToIntDef(ParamValue('HI'), 60);
  if LoT < 1 then LoT := 1;
  if LoT > 200 then LoT := 200;
  if HiT <= LoT then HiT := LoT + 1;
  if HiT > 255 then HiT := 255;
  try
    Soft := GaussianBlurPlaneSquare(Src, 9, 2);
    Photo := LoadLena;
    Patch := BlankRaster; BuildBaseCard(Self, Src, Patch, LoT, HiT, G639Apert);
    Patch := BlankRaster; BuildApertureCard(Self, Src, Patch);
    Patch := BlankRaster; BuildHysteresisCard(Self, Photo, Patch);
    Patch := BlankRaster; BuildGradientCard(Self, Soft, Patch);
    Patch := BlankRaster; BuildNoiseCard(Self, Src, Patch);
    Patch := BlankRaster; BuildCostCard(Self, Src, Patch);

  finally
    if Photo <> nil then Photo.Free;
    if Soft <> nil then Soft.Free;
    Src.Free;
  end;

  AddNote('CannyEdgePlane takes (Low, High, ApertureSize, L2Gradient) on a grey plane; the aperture accepts 3, 5, 7 or -1 for the Scharr pair.');
  AddNote('The high limit seeds the chains and the low limit extends them, so lowering only the low one lengthens an existing edge instead of inventing a new one.');
  AddNote('Under L2 the library compares squared thresholds against gx2 + gy2, clamping the thresholds first so a huge high value cannot overflow.');

  { LO and HI are the pair this build used; they sit under card 1. }
    AddCardParam(0, 'LO', IntToStr(LoT));
    AddCardParam(1, 'LO', IntToStr(LoT));
    AddCardParam(2, 'LO', IntToStr(LoT));
    AddCardParam(3, 'LO', IntToStr(LoT));
    AddCardParam(4, 'LO', IntToStr(LoT));
    AddCardParam(5, 'LO', IntToStr(LoT));
    AddCardParam(0, 'HI', IntToStr(HiT));
    AddCardParam(1, 'HI', IntToStr(HiT));
    AddCardParam(2, 'HI', IntToStr(HiT));
    AddCardParam(3, 'HI', IntToStr(HiT));
    AddCardParam(4, 'HI', IntToStr(HiT));
    AddCardParam(5, 'HI', IntToStr(HiT));
    AddCardParam(0, 'APERT', IntToStr(G639Apert));
    AddCardParam(1, 'APERT', IntToStr(G639Apert));
    AddCardParam(2, 'APERT', IntToStr(G639Apert));
    AddCardParam(3, 'APERT', IntToStr(G639Apert));
    AddCardParam(4, 'APERT', IntToStr(G639Apert));
    AddCardParam(5, 'APERT', IntToStr(G639Apert));

end;

function CreatePage: TCVPage;
begin
  Result := TCV639Page.Create;
end;

end.
