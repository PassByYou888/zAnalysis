unit _669_CvTool_NormalizeModesPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  NormalizePlane looks like one function with one meaning, and it is not: the
  four norm types do not share a formula, and only ntMinMax ever reads Beta.
  The page measures what each mode actually does to an eight bit plane, where
  the byte clamp bites, and why a whole image normalised by its L1 norm turns
  black instead of bright. }


{
  Ported from S:\CVTool_Demo\_669_CvTool_NormalizeModes\CV669Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Normalize;

type
  TCV669Page = class(TCVPage)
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
  BW = 320;
  BH = 240;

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
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

function PlaneMinP(const P: TRasterPlane8): Integer;
var
  X, Y: Integer;
begin
  Result := 255;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
        if P.Pixel[X, Y] < Result then
            Result := P.Pixel[X, Y];
end;

function PlaneMaxP(const P: TRasterPlane8): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
        if P.Pixel[X, Y] > Result then
            Result := P.Pixel[X, Y];
end;

function PlaneLevels(const P: TRasterPlane8): Integer;
var
  X, Y: Integer;
  Seen: array[0..255] of Boolean;
begin
  FillChar(Seen, SizeOf(Seen), 0);
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
        Seen[P.Pixel[X, Y]] := True;
  Result := 0;
  for X := 0 to 255 do
      if Seen[X] then
          Inc(Result);
end;

{ ---- synthetic boards --------------------------------------------------- }

{ A board with a ramp, a disc, a checker patch and a bright bar: enough
  variety that min, max, sum and peak are all non-trivial. }
function BuildBoard: TRasterPlane8;
var
  R: TRasterPlane8;
  X, Y, DX, DY, V: Integer;
begin
  R := TRasterPlane8.Create;
  R.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        V := 30 + X * 60 div (BW - 1);
        DX := X - 110;
        DY := Y - 120;
        if Sqrt(DX * DX + DY * DY) <= 55 then
            V := 230;
        if (X >= 210) and (Y >= 150) then
          begin
            if ((X div 6) + (Y div 6)) and 1 = 1 then
                V := 240
            else
                V := 0;
          end;
        if (Y >= 18) and (Y <= 34) and (X >= 18) and (X <= 150) then
            V := 200;
        R.Pixel[X, Y] := V;
      end;
  Result := R;
end;

{ A plane whose values span 100..110 only: eleven levels, stretched later. }
function BuildNarrowPlane: TRasterPlane8;
var
  R: TRasterPlane8;
  X, Y: Integer;
begin
  R := TRasterPlane8.Create;
  R.SetSize(BW, BH, 100);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
        R.Pixel[X, Y] := 100 + (X * 11) div BW;
  { One level carries most of the plane, so the stretched histogram is not a
    flat comb: the shape survives the stretch, only the spacing changes. }
  for Y := 40 to 200 do
    for X := 40 to 200 do
        R.Pixel[X, Y] := 105;
  Result := R;
end;

function FlatPlane(const W, H, Value: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, Value);
end;

{ ---- card 1: four modes on one plane ------------------------------------ }

procedure BuildModesCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  M1, M2, M3, M4: TRasterPlane8;
begin
  M1 := NormalizePlane(Src, 0, 255, ntMinMax);
  M2 := NormalizePlane(Src, 255, 0, ntL1);
  M3 := NormalizePlane(Src, 255, 0, ntL2);
  M4 := NormalizePlane(Src, 255, 0, ntInf);
  try
    Page.AddMetric('NMM_PEAK', IntToStr(PlaneMaxP(M1)));
    Page.AddMetric('NL1_PEAK', IntToStr(PlaneMaxP(M2)));
    Page.AddMetric('NL2_PEAK', IntToStr(PlaneMaxP(M3)));
    Page.AddMetric('NINF_PEAK', IntToStr(PlaneMaxP(M4)));

    ClearPatch(Patch);
    BlitPlane(Patch, M1, 6, 8, 78, 58);
    BlitPlane(Patch, M2, 88, 8, 78, 58);
    BlitPlane(Patch, M3, 170, 8, 78, 58);
    BlitPlane(Patch, M4, 252, 8, 78, 58);

    Patch.DrawText('minmax', 6, 70, 9, CvAccentGreen);
    Patch.DrawText('L1', 88, 70, 9, CvAccentCyan);
    Patch.DrawText('L2', 170, 70, 9, CvAccentBlue);
    Patch.DrawText('Inf', 252, 70, 9, CvAccentRose);

    Patch.DrawText('peak ' + IntToStr(PlaneMaxP(M1)), 6, 84, 9, CvDim);
    Patch.DrawText('peak ' + IntToStr(PlaneMaxP(M2)), 88, 84, 9, CvDim);
    Patch.DrawText('peak ' + IntToStr(PlaneMaxP(M3)), 170, 84, 9, CvDim);
    Patch.DrawText('peak ' + IntToStr(PlaneMaxP(M4)), 252, 84, 9, CvDim);

    { One caption per mode, stacked at the measured 18 px pitch: the old block
      used 14 px and the lines painted into each other.  The 'same plane, same
      Alpha' context line moved into the card subtitle, which had room. }
    { Below the peak row (84..102) and inside the patch: four lines at the 18 px
      pitch end at 176. }
    CvPatchText(Patch, 'minmax fills 0 to 255: the range is the scale', 6, 104,
      9, CvAccentGreen);
    CvPatchText(Patch, 'L1 divides by the sum of 76800 pixels: ' +
      IntToStr(PlaneMaxP(M2)) + ' left', 6, 122, 9, CvAccentCyan);
    CvPatchText(Patch, 'L2 divides by the Euclidean length: ' +
      IntToStr(PlaneMaxP(M3)) + ' left', 6, 140, 9, CvAccentBlue);
    CvPatchText(Patch, 'Inf divides by the peak, so brightness is kept', 6, 158,
      9, CvAccentRose);

    Page.AddCard('One Alpha, four different meanings',
      'Same plane, same Alpha 255, four readings; only minmax treats Alpha as a target, so 255 is not a ceiling.',
      'L1 peak ' + IntToStr(PlaneMaxP(M2)), Patch, CvAccentGreen);
  finally
    M1.Free; M2.Free; M3.Free; M4.Free;
  end;
end;

{ ---- card 2: alpha and beta are the two ends ---------------------------- }

procedure BuildWindowCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  A, B, C: TRasterPlane8;
  ALo, BHi, Tmp: Integer;
begin
  ALo := StrToIntDef(Page.ParamValue('ALPHA'), 60);
  BHi := StrToIntDef(Page.ParamValue('BETA'), 200);
  if ALo < 0 then ALo := 0;
  if ALo > 255 then ALo := 255;
  if BHi < 0 then BHi := 0;
  if BHi > 255 then BHi := 255;
  if ALo > BHi then
    begin
      Tmp := ALo; ALo := BHi; BHi := Tmp;
    end;
  A := NormalizePlane(Src, 0, 255, ntMinMax);
  B := NormalizePlane(Src, ALo, BHi, ntMinMax);
  C := NormalizePlane(Src, 100, 100, ntMinMax);
  try
    Page.AddMetric('WIN_LO', IntToStr(PlaneMinP(B)));
    Page.AddMetric('WIN_HI', IntToStr(PlaneMaxP(B)));
    Page.AddMetric('WIN_FLAT', IntToStr(PlaneMinP(C)));
    Page.AddMetric('LIVE_ALPHA', IntToStr(ALo));
    Page.AddMetric('LIVE_BETA', IntToStr(BHi));
    { ALPHA and BETA move under the card that shows them. }

    ClearPatch(Patch);
    BlitPlane(Patch, A, 6, 8, 100, 75);
    BlitPlane(Patch, B, 118, 8, 100, 75);
    BlitPlane(Patch, C, 230, 8, 100, 75);

    Patch.DrawText('0 to 255', 6, 88, 9, CvMuted);
    Patch.DrawText('live ' + IntToStr(ALo) + ' to ' + IntToStr(BHi), 118, 88, 9,
      CvAccentLime);
    Patch.DrawText('100 to 100', 230, 88, 9, CvMuted);

    { 18 px pitch from 106: five lines end at 178, inside the 184 px patch. }
    CvPatchText(Patch, 'out = (in - min) * (Beta - Alpha) / (max - min) + Alpha',
      6, 106, 9, CvDim);
    CvPatchText(Patch, 'ends ' + IntToStr(PlaneMinP(B)) + ' and ' +
      IntToStr(PlaneMaxP(B)) + ' for Alpha ' + IntToStr(ALo) + ', Beta ' +
      IntToStr(BHi), 6, 124, 9, CvAccentGreen);
    CvPatchText(Patch, 'Alpha = Beta collapses the plane: ' +
      IntToStr(PlaneMinP(C)), 6, 142, 9, CvAccentRose);
    CvPatchText(Patch, 'the third panel is flat at 100, not empty', 6, 160, 9,
      CvMuted);

    Page.AddCard('Alpha and Beta are the ends of the stretch',
      'MinMax maps the measured range onto Alpha and Beta exactly; pass the same value twice and the picture goes flat. The middle panel is live: ALPHA and BETA sit under this card.',
      'range ' + IntToStr(PlaneMinP(B)) + ' to ' + IntToStr(PlaneMaxP(B)),
      Patch, CvAccentGreen);
  finally
    A.Free; B.Free; C.Free;
  end;
end;

{ ---- card 3: Beta is ignored by the three norms ------------------------- }

procedure BuildBetaCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  X, Y, D, MaxD: Integer;
begin
  A := NormalizePlane(Src, 255, 0, ntInf);
  B := NormalizePlane(Src, 255, 120, ntInf);
  try
    MaxD := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          D := Abs(Integer(A.Pixel[X, Y]) - Integer(B.Pixel[X, Y]));
          if D > MaxD then
              MaxD := D;
        end;
    Page.AddMetric('BETA_DIFF_MAX', IntToStr(MaxD));

    ClearPatch(Patch);
    BlitPlane(Patch, A, 6, 8, 150, 112);
    BlitPlane(Patch, B, 180, 8, 150, 112);
    Patch.DrawText('Beta 0', 6, 126, 9, CvAccentCyan);
    Patch.DrawText('Beta 120', 180, 126, 9, CvAccentCyan);
    { Two captions, not three: at 18 px pitch the patch only holds two below the
      panel labels, and the third sentence repeated the second. }
    CvPatchText(Patch, 'ntInf ignores Beta: every pixel differs by ' +
      IntToStr(MaxD), 6, 146, 9, CvAccentRose);
    CvPatchText(Patch, 'the norms only scale; a shift would break them', 6, 164,
      9, CvMuted);

    Page.AddCard('Beta only exists for minmax',
      'The three norm modes scale by Alpha and drop Beta on the floor: identical output for 0 and 120.',
      'max diff ' + IntToStr(MaxD), Patch, CvAccentRose);
  finally
    A.Free; B.Free;
  end;
end;

{ ---- card 4: stretching a narrow band leaves gaps ----------------------- }

procedure BuildGapCard(const Page: TCVPage; const Patch: TMRaster);
var
  N, S: TRasterPlane8;
  Cnt: array[0..255] of Integer;
  Pos: array[0..255] of Integer;
  X, Y, Levels, Biggest, Gap, Prev: Integer;
  Vals: array[0..10] of Double;
  Names: array[0..10] of string;
  Cols: array[0..10] of TRColor;
begin
  N := BuildNarrowPlane;
  S := NormalizePlane(N, 0, 255, ntMinMax);
  try
    FillChar(Pos, SizeOf(Pos), 0);
    FillChar(Cnt, SizeOf(Cnt), 0);
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
          Inc(Cnt[S.Pixel[X, Y]]);
    Biggest := 0;
    for X := 0 to 255 do
      if Cnt[X] > Biggest then
          Biggest := Cnt[X];

    Prev := -1; Gap := 0; Levels := 0;
    for X := 0 to 255 do
      if Cnt[X] > 0 then
        begin
          if (Prev >= 0) and (X - Prev > Gap) then
              Gap := X - Prev;
          Prev := X;
          Pos[Levels] := X;
          Inc(Levels);
        end;

    Page.AddMetric('STRETCH_LEVELS', IntToStr(Levels));
    Page.AddMetric('STRETCH_GAP', IntToStr(Gap));
    Page.AddMetric('STRETCH_FULLEST', IntToStr(Biggest));

    for X := 0 to 10 do
      begin
        Names[X] := '';
        Cols[X] := CvAccentCyan;
        Vals[X] := 0;
      end;
    for X := 0 to High(Vals) do
      if X < Levels then
          Vals[X] := Cnt[Pos[X]];

    ClearPatch(Patch);
    BlitPlane(Patch, N, 6, 8, 128, 96);
    BarPlot(Patch, Vals, Names, Cols, 132, 44, 150, 16, 11, -1);
    { Four captions under the plate at the 18 px pitch; the plate ends at 104
      and the last caption ends at 182. }
    CvPatchText(Patch, 'input 100 to 110', 6, 110, 9, CvMuted);
    CvPatchText(Patch, 'stretched to 0 to 255', 6, 128, 9, CvAccentCyan);
    CvPatchText(Patch, 'stretching cannot invent the detail', 6, 146, 9,
      CvAccentRose);
    CvPatchText(Patch, 'an equaliser can, by moving levels', 6, 164, 9, CvDim);
    Patch.DrawText('output histogram', 150, 6, 9, CvAccentCyan);
    Patch.DrawText(IntToStr(Levels) + ' of 256 codes used', 150, 22, 9, CvMuted);
    Patch.DrawText(IntToStr(Gap) + ' codes between neighbours', 150, 38, 9,
      CvDim);
    Patch.DrawText('tallest code ' + IntToStr(Biggest) + ' px', 150, 54, 9,
      CvDim);

    Page.AddCard('A stretch cannot add levels',
      'Eleven levels in, eleven out, 26 codes apart: the gaps are the missing detail.',
      IntToStr(Levels) + ' levels used', Patch, CvAccentCyan);
  finally
    N.Free; S.Free;
  end;
end;

{ ---- card 5: a flat plane has no range to stretch ----------------------- }

procedure BuildFlatCard(const Page: TCVPage; const Patch: TMRaster);
var
  F, A, B: TRasterPlane8;
  Mean: Integer;
begin
  F := FlatPlane(BW, BH, 137);
  A := NormalizePlane(F, 0, 255, ntMinMax);
  B := NormalizePlane(F, 255, 0, ntL2);
  try
    Mean := Integer(A.Pixel[0, 0]);
    Page.AddMetric('FLAT_IN', '137');
    Page.AddMetric('FLAT_MINMAX', IntToStr(Mean));
    Page.AddMetric('FLAT_L2', IntToStr(B.Pixel[0, 0]));

    ClearPatch(Patch);
    BlitPlane(Patch, F, 6, 8, 100, 75);
    BlitPlane(Patch, A, 118, 8, 100, 75);
    BlitPlane(Patch, B, 230, 8, 100, 75);
    Patch.DrawText('flat 137', 6, 88, 9, CvMuted);
    Patch.DrawText('minmax: ' + IntToStr(Mean), 118, 88, 9, CvAccentRose);
    Patch.DrawText('L2: ' + IntToStr(B.Pixel[0, 0]), 230, 88, 9,
      CvAccentCyan);

    { Four captions at the 18 px pitch.  The old block ran 110/124/140/154/166
      and the 5th line was cut by the patch edge; the 'guard' sentence became
      part of the card subtitle instead of a 5th line. }
    CvPatchText(Patch, 'max equals min, so the scale is left at zero', 6, 110, 9,
      CvMuted);
    CvPatchText(Patch, 'the shift falls back to Alpha: a constant plane', 6, 128,
      9, CvDim);
    CvPatchText(Patch, 'Alpha 0 turns a mid grey plane black, not grey', 6, 146,
      9, CvAccentRose);
    CvPatchText(Patch, 'L2 still has a real norm here, so 137 becomes 1', 6, 164,
      9, CvAccentCyan);

    Page.AddCard('A flat plane loses its value',
      'When max equals min there is no range to stretch: minmax returns Alpha everywhere. Guard the flat case before normalising a mask.',
      'flat 137 to ' + IntToStr(Mean), Patch, CvAccentRose);
  finally
    F.Free; A.Free; B.Free;
  end;
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I: Integer;
  P: TRasterPlane8;
begin
  Perf.Start;
  for I := 1 to 100 do
    begin
      P := NormalizePlane(Src, 0, 255, ntMinMax);
      P.Free;
    end;
  Perf.Stop('c1', 'minmax');

  Perf.Start;
  for I := 1 to 100 do
    begin
      P := NormalizePlane(Src, 255, 0, ntL1);
      P.Free;
    end;
  Perf.Stop('c2', 'L1');

  Perf.Start;
  for I := 1 to 100 do
    begin
      P := NormalizePlane(Src, 255, 0, ntL2);
      P.Free;
    end;
  Perf.Stop('c3', 'L2');

  Perf.Start;
  for I := 1 to 100 do
    begin
      P := NormalizePlane(Src, 255, 0, ntInf);
      P.Free;
    end;
  Perf.Stop('c4', 'Inf');

  Vals[0] := Perf.ByName('c1').Milliseconds / 100;
  Vals[1] := Perf.ByName('c2').Milliseconds / 100;
  Vals[2] := Perf.ByName('c3').Milliseconds / 100;
  Vals[3] := Perf.ByName('c4').Milliseconds / 100;

  for I := 0 to 3 do
      Page.AddMetric('COST_C' + IntToStr(I), CvFmtFloat(Vals[I], 1));

  Names[0] := 'minmax'; Names[1] := 'L1'; Names[2] := 'L2'; Names[3] := 'Inf';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentBlue;
  Cols[3] := CvAccentRose;

  ClearPatch(Patch);
  { Digits -1: the value row would start at Base+19 and run into both the names
    above and the captions below, and the per mode cost is in METRICS anyway. }
  BarPlot(Patch, Vals, Names, Cols, 84, 50, 24, 74, 54, -1);
  CvPatchText(Patch, 'ms per 320 by 240 call, 100 calls each', 4, 110, 9,
    CvDim);
  CvPatchText(Patch, 'two passes: one to measure, one to write', 4, 128, 9,
    CvMuted);
  CvPatchText(Patch, 'and a temporary when Dst is not Src', 4, 146, 9,
    CvMuted);
  CvPatchText(Patch, 'in place when Dst is Src', 4, 164, 9, CvAccentLime);
  Page.AddCard('Two passes and one allocation',
    'The norm scan and the write pass are separate walks; the temporary keeps the in place form safe.',
    CvFmtFloat(Vals[0], 2) + ' ms', Patch, CvAccentGreen);
end;

procedure TCV669Page.Build;
var
  Src: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Src := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildBoard;

    NewPatch; BuildModesCard(Self, Src, Patch);
    NewPatch; BuildWindowCard(Self, Src, Patch);
    NewPatch; BuildBetaCard(Self, Src, Patch);
    NewPatch; BuildGapCard(Self, Patch);
    NewPatch; BuildFlatCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('ntMinMax maps the measured range onto Alpha to Beta; the three ' +
      'norm modes only multiply by Alpha and never read Beta.');
    AddNote('L1 and L2 are sums over the whole plane, so an Alpha of 255 ' +
      'drives an eight bit image to zero rather than to white.');
    AddNote('Rounding is half to even before the clamp, and the clamp runs ' +
      'per pixel, not on the scale.');
  finally
    Perf.Free;
    if Src <> nil then Src.Free;
  end;
    AddCardParam(0, 'ALPHA', IntToStr(StrToIntDef(ParamValue('ALPHA'), 60)));
    AddCardParam(1, 'ALPHA', IntToStr(StrToIntDef(ParamValue('ALPHA'), 60)));
    AddCardParam(2, 'ALPHA', IntToStr(StrToIntDef(ParamValue('ALPHA'), 60)));
    AddCardParam(3, 'ALPHA', IntToStr(StrToIntDef(ParamValue('ALPHA'), 60)));
    AddCardParam(4, 'ALPHA', IntToStr(StrToIntDef(ParamValue('ALPHA'), 60)));
    AddCardParam(0, 'BETA', IntToStr(StrToIntDef(ParamValue('BETA'), 200)));
    AddCardParam(1, 'BETA', IntToStr(StrToIntDef(ParamValue('BETA'), 200)));
    AddCardParam(2, 'BETA', IntToStr(StrToIntDef(ParamValue('BETA'), 200)));
    AddCardParam(3, 'BETA', IntToStr(StrToIntDef(ParamValue('BETA'), 200)));
    AddCardParam(4, 'BETA', IntToStr(StrToIntDef(ParamValue('BETA'), 200)));

end;

procedure TCV669Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if SameText(Name, 'ALPHA') or SameText(Name, 'BETA') then
      SetParam(Name, CardParamByName(Index, Name));
end;

constructor TCV669Page.Create;
begin
  inherited Create('_669_CvTool_NormalizeModes',
    'Normalize: Alpha, Beta and four norms',
    'One signature, four formulas, and a Beta that only one mode reads.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV669Page.Create;
end;

end.
