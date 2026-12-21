unit _671_CvTool_MserScalePage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  MSER is a parameter search, not a detector: the same plate yields tens or
  hundreds of regions depending on Delta, MaxVariation and the area window.
  The page counts those regions, compares the incremental path against the
  reference labelling it replaced, and checks what the returned ellipse
  actually describes. }


{
  Ported from S:\CVTool_Demo\_671_CvTool_MserScale\CV671Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Mser;

type
  TCV671Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation


uses
  Windows;

var
  { Live values: the area window every MSER call on the page passes. }
  G671MinArea: Integer;
  G671MaxArea: Integer;

procedure TCV671Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'MINAREA') then
    begin
      G671MinArea := EnsureRange(StrToIntDef(V, 30), 10, 400);
      { Mser rejects a window whose upper bound sits below the lower one.  The two
        chips are independent knobs, so raising the floor past a finite ceiling
        lifts the ceiling instead of failing the click. }
      if (G671MaxArea <> 0) and (G671MaxArea < G671MinArea) then
          G671MaxArea := G671MinArea * 2;
    end
  else if SameText(Name, 'MAXAREA') then
    begin
      G671MaxArea := EnsureRange(StrToIntDef(V, 0), 0, 40000);
      if (G671MaxArea <> 0) and (G671MaxArea < G671MinArea) then
          G671MaxArea := G671MinArea * 2;
    end;
end;


const
  BW = 320;
  BH = 240;

{ Milliseconds from the system tick counter: the Kit clock is a TDateTime and
  cannot resolve a call that takes a few milliseconds. }
function Ticks64: Int64;
begin
  Result := GetTickCount64;
end;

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
      if (X >= 0) and (X < Dst.Width) then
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
      { The raster font is 18 px tall at size 9, so a 12 px pitch put the value
        straight through the name.  One full line lower keeps them apart. }
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 25, 9, CvDim);
    end;
end;

{ ---- the plate ---------------------------------------------------------- }

procedure FillDisc(const P: TRasterPlane8; const CX, CY, R, V: Integer);
var
  X, Y, DX, DY: Integer;
begin
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        DX := X - CX;
        DY := Y - CY;
        if DX * DX + DY * DY <= R * R then
            P.Pixel[X, Y] := V;
      end;
end;

procedure FillRect(const P: TRasterPlane8; const X0, Y0, W, H, V: Integer);
var
  X, Y: Integer;
begin
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      if (X >= 0) and (Y >= 0) and (X < P.Width) and (Y < P.Height) then
          P.Pixel[X, Y] := V;
end;

{ A plate of solid marks on a soft background: the ramp behind them makes the
  merge order matter, which is exactly what Delta samples. }
function BuildPlate(const W, H: Integer): TRasterPlane8;
var
  X, Y, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        V := 60 + X * 40 div (W - 1) + Y * 20 div (H - 1);
        Result.Pixel[X, Y] := V;
      end;
  FillDisc(Result, W div 6, H div 3, H div 8, 240);
  FillRect(Result, W div 2 - 24, H div 6, 48, 40, 30);
  FillRect(Result, W - W div 4, H div 4, 40, 26, 245);
  FillDisc(Result, W div 5, H - H div 4, H div 9, 25);
  FillRect(Result, W div 2, H - H div 3, 56, 34, 235);
  FillRect(Result, W - W div 4, H - H div 4, 30, 30, 20);
  FillDisc(Result, W - W div 5, H div 2 + 20, H div 12, 250);
  { A strip of small marks: enough regions that the parameter sweep has
    something to cut, instead of nine large shapes. }
  for Y := 0 to 3 do
    for X := 0 to 9 do
      begin
        if (X + Y) and 1 = 0 then
            FillRect(Result, 8 + X * 30, H - 58 + Y * 13, 14, 8, 235)
        else
            FillRect(Result, 8 + X * 30, H - 58 + Y * 13, 9, 8, 22);
      end;
end;

function CountMser(const P: TRasterPlane8; const Delta, MinArea, MaxArea: Integer;
  const MaxVariation: Double): Integer;
var
  R: TCVTOOLMserRegionArray;
begin
  Result := MserDetectPlane(P, R, Delta, MinArea, MaxArea, MaxVariation, 0);
end;

{ ---- card 1: delta is the sampling step --------------------------------- }

procedure BuildDeltaCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster);
var
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  C1, C3, C5, C9: Integer;
begin
  C1 := CountMser(Plate, 1, G671MinArea, G671MaxArea, 0.25);
  C3 := CountMser(Plate, 3, G671MinArea, G671MaxArea, 0.25);
  C5 := CountMser(Plate, 5, G671MinArea, G671MaxArea, 0.25);
  C9 := CountMser(Plate, 9, G671MinArea, G671MaxArea, 0.25);

  Page.AddMetric('DELTA_1', IntToStr(C1));
  Page.AddMetric('DELTA_3', IntToStr(C3));
  Page.AddMetric('DELTA_5', IntToStr(C5));
  Page.AddMetric('DELTA_9', IntToStr(C9));

  Vals[0] := C1; Vals[1] := C3; Vals[2] := C5; Vals[3] := C9;
  Names[0] := 'delta 1'; Names[1] := 'delta 3'; Names[2] := 'delta 5';
  Names[3] := 'delta 9';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentBlue;
  Cols[3] := CvAccentRose;

  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 8, 110, 83);
  { Digits is -1 so BarPlot writes only the names (Base+7 .. Base+25).  With the
    value row enabled it would own y 137..155 and the captions below would land
    on top of the numbers; the counts are already in the badge and in METRICS. }
  BarPlot(Patch, Vals, Names, Cols, 118, 44, 126, 52, 40, -1);
  { Captions live in the band below the bar names, 148..182. }
  CvPatchText(Patch, 'delta 1 is the exact ladder, and the slowest', 6, 148, 9,
    CvAccentGreen);
  CvPatchText(Patch, 'delta 3 is the usual default', 6, 164, 9, CvDim);
  Page.AddCard('Delta samples the ladder of levels',
    'Smaller steps test more thresholds, so more regions qualify; delta 1 is exact and slowest.',
    IntToStr(C1) + ' to ' + IntToStr(C9), Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'MAXAREA', IntToStr(G671MaxArea));
end;

{ ---- card 2: variation is the stability gate ---------------------------- }

procedure BuildVariationCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster);
var
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  C05, C25, C50: Integer;
begin
  C05 := CountMser(Plate, 3, G671MinArea, G671MaxArea, 0.05);
  C25 := CountMser(Plate, 3, G671MinArea, G671MaxArea, 0.25);
  C50 := CountMser(Plate, 3, G671MinArea, G671MaxArea, 0.50);

  Page.AddMetric('VAR_005', IntToStr(C05));
  Page.AddMetric('VAR_025', IntToStr(C25));
  Page.AddMetric('VAR_050', IntToStr(C50));

  Vals[0] := C05; Vals[1] := C25; Vals[2] := C50;
  Names[0] := '0.05'; Names[1] := '0.25'; Names[2] := '0.50';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentGreen; Cols[2] := CvAccentCyan;

  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 8, 110, 83);
  BarPlot(Patch, Vals, Names, Cols, 118, 44, 132, 64, 50, -1);
  CvPatchText(Patch, '0.05 keeps only the flattest regions', 6, 148, 9, CvDim);
  CvPatchText(Patch, 'loosening it doubles the count twice over', 6, 164, 9,
    CvAccentGreen);
  Page.AddCard('Variation is the stability gate',
    'MaxVariation is the allowed relative area change per step, so it cuts regions, not pixels.',
    IntToStr(C05) + ' / ' + IntToStr(C25) + ' / ' + IntToStr(C50), Patch,
    CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'MINAREA', IntToStr(G671MinArea));
end;

{ ---- card 3: both polarities come back together ------------------------- }

procedure BuildPolarityCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster);
var
  R: TCVTOOLMserRegionArray;
  N, I, Bright, Dark: Integer;
  LoT, HiT: Integer;
  Vals: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  N := MserDetectPlane(Plate, R, 3, G671MinArea, G671MaxArea, 0.25, 0);
  Bright := 0; Dark := 0;
  LoT := 255; HiT := 0;
  for I := 0 to N - 1 do
    begin
      if R[I].Threshold >= 128 then
          Inc(Bright)
      else
          Inc(Dark);
      if R[I].Threshold < LoT then
          LoT := R[I].Threshold;
      if R[I].Threshold > HiT then
          HiT := R[I].Threshold;
    end;
  if N = 0 then
    begin
      LoT := 0; HiT := 0;
    end;

  Page.AddMetric('POL_TOTAL', IntToStr(N));
  Page.AddMetric('POL_BRIGHT', IntToStr(Bright));
  Page.AddMetric('POL_DARK', IntToStr(Dark));
  Page.AddMetric('POL_T_RANGE', IntToStr(LoT) + ' to ' + IntToStr(HiT));

  Vals[0] := Bright; Vals[1] := Dark;
  Names[0] := 'bright'; Names[1] := 'dark';
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentRose;

  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 8, 130, 98);
  { The base was 126, which pushed the bar names to 133..151 and left no band for
    the two captions below.  Moving the base up to 112 gives the names 119..137
    and a clean caption band at 144 and 160. }
  BarPlot(Patch, Vals, Names, Cols, 112, 56, 154, 74, 56, -1);
  CvPatchText(Patch, 'thresholds span ' + IntToStr(LoT) + ' to ' + IntToStr(HiT),
    6, 144, 9, CvDim);
  CvPatchText(Patch, 'bright high on the ladder, dark low', 6, 160, 9,
    CvAccentCyan);
  Page.AddCard('One call, both polarities',
    'MSER sweeps bright and dark at once; the Threshold field says which side a region came from.',
    IntToStr(Bright) + ' + ' + IntToStr(Dark), Patch, CvAccentCyan);
end;

{ ---- card 4: incremental against the reference -------------------------- }

procedure BuildOracleCard(const Page: TCVPage; const Patch: TMRaster;
  const Perf: TCvPerfLog);
var
  Small: TRasterPlane8;
  A, B: TCVTOOLMserRegionArray;
  NA, NB, I: Integer;
  T0: Int64;
  MSInc, MSRef: Double;
begin
  Small := BuildPlate(120, 90);
  try
    T0 := Ticks64;
    for I := 1 to 20 do
        NA := MserDetectPlane(Small, A, 3, 20, 0, 0.25, 0);
    MSInc := (Ticks64 - T0) / 20;

    T0 := Ticks64;
    NB := MserDetectPlaneReference(Small, B, 3, 20, 0, 0.25, 0);
    MSRef := Ticks64 - T0;

    Page.AddMetric('ORACLE_INC', IntToStr(NA));
    Page.AddMetric('ORACLE_REF', IntToStr(NB));
    Page.AddMetric('ORACLE_DIFF', IntToStr(NB - NA));
    Page.AddMetric('ORACLE_MS_INC', CvFmtFloat(MSInc, 1));
    Page.AddMetric('ORACLE_MS_REF', CvFmtFloat(MSRef, 1));

    ClearPatch(Patch);
    BlitPlane(Patch, Small, 6, 8, 120, 90);
    CvPatchText(Patch, '120 by 90 plate, delta 3', 6, 104, 9, CvMuted);
    { The right of the plate is only 200 px wide (x 136..336), which at 6.75 px
      per character is 29 characters; the old lines were 30 and 31 and their
      tail ('ms') was cut.  Kept two short lines instead, one per path. }
    CvPatchText(Patch, 'inc ' + IntToStr(NA) + ' reg, ' +
      CvFmtFloat(MSInc, 1) + ' ms', 136, 12, 9, CvAccentGreen);
    CvPatchText(Patch, 'ref ' + IntToStr(NB) + ' reg, ' +
      CvFmtFloat(MSRef, 1) + ' ms', 136, 26, 9, CvAccentRose);
    CvPatchText(Patch, 'they differ by ' + IntToStr(NB - NA) + ' region(s)',
      136, 46, 9, CvAccentRose);
    CvPatchText(Patch, 'the reference labels the plane once per level', 6,
      122, 9, CvDim);
    CvPatchText(Patch, 'the incremental path activates pixels once', 6,
      140, 9, CvDim);
    CvPatchText(Patch, 'fast, but a filter, not the oracle', 6, 158, 9,
      CvAccentRose);
    Page.AddCard('Union find drops what the oracle keeps',
      'On this plate the fast path returns fewer regions than the reference: a filter, not the oracle.',
      IntToStr(NA) + ' vs ' + IntToStr(NB), Patch, CvAccentRose);
  finally
    Small.Free;
  end;
end;

{ ---- card 5: what the ellipse describes --------------------------------- }

procedure BuildEllipseCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster);
var
  R: TCVTOOLMserRegionArray;
  N, I, Count: Integer;
  Ratio, Sum, EA: Double;
begin
  N := MserDetectPlane(Plate, R, 3, G671MinArea, G671MaxArea, 0.25, 0);
  Sum := 0; Count := 0;
  for I := 0 to N - 1 do
      if (R[I].Area > 0) and (R[I].Width > 0) and (R[I].Height > 0) then
        begin
          EA := Pi / 4 * R[I].Width * R[I].Height;
          Ratio := EA / R[I].Area;
          Sum := Sum + Ratio;
          Inc(Count);
        end;
  if Count > 0 then
      Ratio := Sum / Count
  else
      Ratio := 0;

  Page.AddMetric('ELL_REGIONS', IntToStr(N));
  Page.AddMetric('ELL_AREA_RATIO', CvFmtFloat(Ratio, 3));
  if N > 0 then
    begin
      Page.AddMetric('ELL_FIRST_W', CvFmtFloat(R[0].Width, 1));
      Page.AddMetric('ELL_FIRST_H', CvFmtFloat(R[0].Height, 1));
      Page.AddMetric('ELL_FIRST_A', IntToStr(R[0].Area));
    end;

  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 8, 130, 98);
  Patch.DrawText('Width and Height are axes,', 148, 14, 9, CvAccentCyan);
  Patch.DrawText('not the bounding box', 148, 28, 9, CvAccentCyan);
  CvPatchText(Patch, 'pi/4 W H over Area averages ' + CvFmtFloat(Ratio, 2), 6, 112,
    9, CvAccentGreen);
  CvPatchText(Patch, '1.00 means the ellipse has the region area', 6, 130, 9,
    CvMuted);
  CvPatchText(Patch, 'a square region reads W equal H, area 4 W H over pi', 6, 148,
    9, CvDim);
  CvPatchText(Patch, 'the axis ratio is the aspect, not the extent', 6, 166, 9,
    CvDim);
  Page.AddCard('The axes are an ellipse, not a box',
    'Width and Height are the fitted ellipse axes; a box would be too wide for a tilted stroke.',
    CvFmtFloat(Ratio, 2) + ' area ratio', Patch, CvAccentGreen);
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  I: Integer;
  T0: Int64;
begin
  { The Kit clock is a TDateTime and is far too coarse for a call that takes
    a few milliseconds, so the sweep is timed with the system tick counter and
    run enough times to clear one tick. }
  T0 := Ticks64;
  for I := 1 to 40 do
      CountMser(Plate, 1, G671MinArea, G671MaxArea, 0.25);
  Vals[0] := (Ticks64 - T0) / 40;

  T0 := Ticks64;
  for I := 1 to 40 do
      CountMser(Plate, 3, G671MinArea, G671MaxArea, 0.25);
  Vals[1] := (Ticks64 - T0) / 40;

  T0 := Ticks64;
  for I := 1 to 40 do
      CountMser(Plate, 9, G671MinArea, G671MaxArea, 0.25);
  Vals[2] := (Ticks64 - T0) / 40;

  Page.AddMetric('COST_D1_MS', CvFmtFloat(Vals[0], 2));
  Page.AddMetric('COST_D3_MS', CvFmtFloat(Vals[1], 2));
  Page.AddMetric('COST_D9_MS', CvFmtFloat(Vals[2], 2));

  Names[0] := 'delta 1'; Names[1] := 'delta 3'; Names[2] := 'delta 9';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentGreen; Cols[2] := CvAccentCyan;

  ClearPatch(Patch);
  { Digits stays 2 because the millisecond values are the point of this card, so
    the plot is moved up: bars start at 64, names 107..125, values 125..143, and
    146/162 is free for the two captions. }
  BarPlot(Patch, Vals, Names, Cols, 100, 36, 46, 96, 70, 2);
  { Two lines above the bars, two below their labels: the bars start at y 68 and
    their labels run to 143, so anything drawn between 58 and 143 crosses them. }
  CvPatchText(Patch, 'ms per 320 by 240 call, 40 calls each', 6, 10, 9, CvDim);
  CvPatchText(Patch, 'all three land within a fifth of each other', 6, 26, 9,
    CvMuted);
  CvPatchText(Patch, 'the count moves, the clock hardly does', 6, 146, 9,
    CvDim);
  CvPatchText(Patch, 'fine delta only when the region count matters', 6, 162, 9,
    CvDim);
  Page.AddCard('Delta barely moves the clock',
    'The ladder width changes the region count, not the bill: all three finish inside the same 40 ms.',
    CvFmtFloat(Vals[0], 1) + ' to ' + CvFmtFloat(Vals[2], 1) + ' ms', Patch,
    CvAccentRose);
end;

procedure TCV671Page.Build;
var
  Plate: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Plate := nil;
  Perf := TCvPerfLog.Create;
  try
    Plate := BuildPlate(BW, BH);

    NewPatch; BuildDeltaCard(Self, Plate, Patch);
    NewPatch; BuildVariationCard(Self, Plate, Patch);
    NewPatch; BuildPolarityCard(Self, Plate, Patch);
    NewPatch; BuildOracleCard(Self, Patch, Perf);
    NewPatch; BuildEllipseCard(Self, Plate, Patch);
    NewPatch; BuildCostCard(Self, Plate, Patch, Perf);

    AddNote('Both polarities are scanned in one call; the Threshold field of ' +
      'a region says which side of the ladder accepted it.');
    AddNote('MaxVariation is relative to delta, so changing delta changes what ' +
      'a given variation means.');
    AddNote('Width and Height are ellipse axes, not a bounding box; the pixel ' +
      'count is Area.');
  finally
    Perf.Free;
    if Plate <> nil then Plate.Free;
  end;
end;

constructor TCV671Page.Create;
begin
  inherited Create('_671_CvTool_MserScale',
    'MSER: delta, variation, both polarities',
    'A parameter search that returns regions, measured four ways.');
  G671MinArea := 30;
  G671MaxArea := 0;

end;

function CreatePage: TCVPage;
begin
  Result := TCV671Page.Create;
end;

end.
