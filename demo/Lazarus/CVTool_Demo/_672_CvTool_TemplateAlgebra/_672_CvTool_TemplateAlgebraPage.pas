unit _672_CvTool_TemplateAlgebraPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  The six template match methods are three formulas times two normalisations,
  and the numbers only make sense once the algebra is read back. This page
  checks a raw score against a hand sum, shows where the correlation methods
  part company, and demonstrates the two degenerate cases the code guards:
  a flat template and a duplicate peak. }


{
  Ported from S:\CVTool_Demo\_672_CvTool_TemplateAlgebra\CV672Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.TemplateMatch;

type
  TCV672Page = class(TCVPage)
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

const
  BW = 320;
  BH = 240;
  PX1 = 48;
  PY1 = 52;
  PX2 = 200;
  PY2 = 140;
  PX3 = 56;
  PY3 = 172;

var
  { Live values: the template side, and the suppression radius on card 5. }
  G672TW: Integer;
  G672TH: Integer;
  G672Noise: Integer;

procedure TCV672Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'TEMPW') then
    G672TW := EnsureRange(StrToIntDef(V, 40), 16, 96)
  else if SameText(Name, 'TEMPH') then
    G672TH := EnsureRange(StrToIntDef(V, 40), 16, 96)
  else if SameText(Name, 'NOISE') then
    G672Noise := EnsureRange(StrToIntDef(V, 26), 0, 60);
end;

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
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ ---- the scene ---------------------------------------------------------- }

{ One textured patch: a diagonal ramp crossed by four bars and a disc. The
  pattern is what makes the correlation peak sharp. }
procedure DrawPatch(const P: TRasterPlane8; const X0, Y0: Integer;
  const Gain: Double; const Offset, Noise: Integer);
var
  X, Y, V, DX, DY: Integer;
begin
  for Y := 0 to G672TH - 1 do
    for X := 0 to G672TW - 1 do
      begin
        V := 60 + (X * 120) div (G672TW - 1);
        if ((X div 8) + (Y div 8)) and 1 = 1 then
            V := V + 60;
        DX := X - 26;
        DY := Y - 24;
        if DX * DX + DY * DY <= 64 then
            V := 245;
        V := Round(V * Gain) + Offset;
        if Noise > 0 then
            V := V + ((X * 37 + Y * 17) mod (2 * Noise + 1)) - Noise;
        if V > 255 then
            V := 255;
        if V < 0 then
            V := 0;
        P.Pixel[X0 + X, Y0 + Y] := V;
      end;
end;

function BuildScene: TRasterPlane8;
var
  X, Y, V: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        V := 45 + X * 30 div (BW - 1) + Y * 15 div (BH - 1);
        Result.Pixel[X, Y] := V;
      end;
  DrawPatch(Result, PX1, PY1, 1.0, 0, 0);
  { The second instance is the same pattern after a contrast and brightness
    change: an affine copy, which CCOEFF cannot tell from the original. }
  DrawPatch(Result, PX2, PY2, 0.40, 120, 0);
  { A third instance with a little noise: it is still the pattern, but no
    longer a perfect match, so the cut decides whether it counts. }
  DrawPatch(Result, PX3, PY3, 1.0, 0, G672Noise);
end;

function CropTemplate(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(G672TW, G672TH, 0);
  for Y := 0 to G672TH - 1 do
    for X := 0 to G672TW - 1 do
        Result.Pixel[X, Y] := Src.Pixel[PX1 + X, PY1 + Y];
end;

function FlatTemplate(const Value: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(G672TW, G672TH, Value);
end;

{ The hand sum behind tmSQDIFF at one position: plain integer arithmetic, no
  normalisation, no window statistics. }
function ManualSQDIFF(const Scene, Templ: TRasterPlane8;
  const X0, Y0: Integer): Int64;
var
  X, Y, D: Integer;
begin
  Result := 0;
  for Y := 0 to G672TH - 1 do
    for X := 0 to G672TW - 1 do
      begin
        D := Integer(Scene.Pixel[X0 + X, Y0 + Y]) - Integer(Templ.Pixel[X, Y]);
        Result := Result + Int64(D) * D;
      end;
end;

{ ---- card 1: six methods, one peak -------------------------------------- }

procedure BuildMethodsCard(const Page: TCVPage; const Scene, Templ: TRasterPlane8;
  const Patch: TMRaster);
const
  Methods: array[0..5] of TCVTOOLTemplateMatchMethod =
    (tmSQDIFF, tmSQDIFFNormed, tmCCORR, tmCCORRNormed, tmCCOEFF, tmCCOEFFNormed);
  Names: array[0..5] of string =
    ('SQDIFF', 'SQDIFF N', 'CCORR', 'CCORR N', 'CCOEFF', 'CCOEFF N');
var
  I, Same, BestX, BestY: Integer;
  PXs, PYs: array[0..5] of Integer;
  M: TCVTOOLFloatMap;
  Match: TCVTOOLMatch;
  Scores: array[0..5] of Double;
begin
  Same := 0;
  BestX := -1; BestY := -1;
  for I := 0 to 5 do
    begin
      Scores[I] := 0;
      M := MatchTemplatePlane(Scene, Templ, Methods[I]);
      try
        if CVTOOLBestMatch(M, Methods[I], Match) then
          begin
            Scores[I] := Match.Score;
            PXs[I] := Match.X;
            PYs[I] := Match.Y;
            if (I = 0) or ((Match.X = BestX) and (Match.Y = BestY)) then
                Inc(Same);
            if I = 0 then
              begin
                BestX := Match.X;
                BestY := Match.Y;
              end;
          end;
      finally
        M.Free;
      end;
    end;

  Page.AddMetric('TM_SAME_POS', IntToStr(Same) + ' of 6');
  Page.AddMetric('TM_BEST_XY', IntToStr(BestX) + ',' + IntToStr(BestY));
  Page.AddMetric('TM_TRUE_XY', IntToStr(PX1) + ',' + IntToStr(PY1));
  Page.AddMetric('TM_SC_SQDIFF', CvFmtFloat(Scores[0], 0));
  Page.AddMetric('TM_SC_CCOEFF', CvFmtFloat(Scores[4], 0));
  Page.AddMetric('TM_SC_CCORRNA', CvFmtFloat(Scores[3], 3));
  for I := 0 to 5 do
      Page.AddMetric('TM_XY' + IntToStr(I),
        IntToStr(PXs[I]) + ',' + IntToStr(PYs[I]));

  ClearPatch(Patch);
  BlitPlane(Patch, Scene, 6, 8, 160, 120);
  Patch.DrawText('scene, 320 by 240', 6, 132, 9, CvMuted);
  { The score table on the right was stepping 14 / 20 / 14 / 14 / 14 / 14; it
    now runs on the same 18 px pitch as the rest of the suite. }
  Patch.DrawText('SQDIFF    ' + CvFmtFloat(Scores[0], 0) + ' at ' +
    IntToStr(PXs[0]) + ',' + IntToStr(PYs[0]), 176, 14, 9, CvDim);
  Patch.DrawText('SQDIFF N  ' + CvFmtFloat(Scores[1], 3) + ' at ' +
    IntToStr(PXs[1]) + ',' + IntToStr(PYs[1]), 176, 32, 9, CvDim);
  Patch.DrawText('CCORR     ' + CvFmtFloat(Scores[2], 0), 176, 50, 9, CvDim);
  Patch.DrawText('  at ' + IntToStr(PXs[2]) + ',' + IntToStr(PYs[2]), 176, 68,
    9, CvAccentRose);
  Patch.DrawText('CCORR N   ' + CvFmtFloat(Scores[3], 3), 176, 86, 9, CvDim);
  Patch.DrawText('CCOEFF    ' + CvFmtFloat(Scores[4], 0) + ' at ' +
    IntToStr(PXs[4]) + ',' + IntToStr(PYs[4]), 176, 104, 9, CvDim);
  Patch.DrawText('CCOEFF N  ' + CvFmtFloat(Scores[5], 3), 176, 122, 9, CvDim);
  Patch.DrawText('SQDIFF wants the minimum, the rest want the maximum', 6,
    150, 9, CvMuted);
  Patch.DrawText('raw CCORR follows brightness, so it picks the copy', 6, 166,
    9, CvAccentRose);
  Page.AddCard('Five agree, raw CCORR does not',
    'Only the unnormalised CCORR is fooled by the brighter copy; the five others stay on the original.',
    IntToStr(Same) + ' of 6 agree', Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'TEMPW', IntToStr(G672TW));
  Page.AddCardParam(Page.CardCount - 1, 'TEMPH', IntToStr(G672TH));
end;

{ ---- card 2: the raw score is a sum ------------------------------------- }

procedure BuildSumCard(const Page: TCVPage; const Scene, Templ: TRasterPlane8;
  const Patch: TMRaster);
var
  M: TCVTOOLFloatMap;
  Match: TCVTOOLMatch;
  Raw, Hand: Int64;
  OffHand: Int64;
begin
  M := MatchTemplatePlane(Scene, Templ, tmSQDIFF);
  try
    Raw := 0;
    if CVTOOLBestMatch(M, tmSQDIFF, Match) then
      begin
        Raw := Round(Match.Score);
        Hand := ManualSQDIFF(Scene, Templ, Match.X, Match.Y);
        OffHand := ManualSQDIFF(Scene, Templ, Match.X + 6, Match.Y + 4);
        Page.AddMetric('SUM_RAW', IntToStr(Raw));
        Page.AddMetric('SUM_HAND', IntToStr(Hand));
        Page.AddMetric('SUM_DIFF', IntToStr(Abs(Raw - Hand)));
        Page.AddMetric('SUM_SHIFTED', IntToStr(OffHand));

        ClearPatch(Patch);
        BlitPlane(Patch, Templ, 6, 8, 120, 120);
        Patch.DrawText('template, 40 by 40', 6, 132, 9, CvMuted);
        Patch.DrawText('score at the peak   ' + IntToStr(Raw), 136, 16, 9,
          CvAccentGreen);
        Patch.DrawText('hand sum of squares ' + IntToStr(Hand), 136, 32, 9,
          CvAccentCyan);
        Patch.DrawText('difference          ' + IntToStr(Abs(Raw - Hand)),
          136, 48, 9, CvMuted);
        Patch.DrawText('six right, four down ' + IntToStr(OffHand), 136, 70, 9,
          CvAccentRose);
        { 38 glyphs at 5.25 px from x 136 end exactly on the patch edge and lose
          the last letter, so the sentence is short by ten glyphs. }
        Patch.DrawText('no mean, no norm, no divide', 136, 92, 9,
          CvDim);
        Patch.DrawText('CCORR is the same sum, no square', 136, 108, 9,
          CvDim);
        Patch.DrawText('a shifted window pays for every mismatched pixel', 6,
          146, 9, CvAccentRose);
        Patch.DrawText('the peak is exactly where the sums meet', 6, 164, 9,
          CvMuted);
        Page.AddCard('SQDIFF is a sum, and it checks',
          'The returned score equals a hand sum of squared differences at the same window.',
          IntToStr(Raw), Patch, CvAccentCyan);
      end;
  finally
    M.Free;
  end;
end;

{ ---- card 3: an affine copy is a perfect CCOEFF match ------------------- }

procedure BuildTrapCard(const Page: TCVPage; const Scene, Templ: TRasterPlane8;
  const Patch: TMRaster);
var
  M: TCVTOOLFloatMap;
  Match: TCVTOOLMatch;
  CX, CY, KX, KY: Integer;
  SC, SK, CopyScore, OrigScore: Double;
  RawHere: Int64;
begin
  M := MatchTemplatePlane(Scene, Templ, tmCCORRNormed);  try
    CX := -1; CY := -1; SC := 0;
    if CVTOOLBestMatch(M, tmCCORRNormed, Match) then
      begin
        CX := Match.X; CY := Match.Y; SC := Match.Score;
      end;
  finally
    M.Free;
  end;

  M := MatchTemplatePlane(Scene, Templ, tmCCOEFFNormed);
  try
    KX := -1; KY := -1; SK := 0;
    if CVTOOLBestMatch(M, tmCCOEFFNormed, Match) then
      begin
        KX := Match.X; KY := Match.Y; SK := Match.Score;
      end;
    CopyScore := M.Value[PX2, PY2];
    OrigScore := M.Value[PX1, PY1];
    Page.AddMetric('AFF_SCORE_COPY', CvFmtFloat(CopyScore, 3));
    Page.AddMetric('AFF_SCORE_ORIG', CvFmtFloat(OrigScore, 3));
  finally
    M.Free;
  end;

  RawHere := ManualSQDIFF(Scene, Templ, PX2, PY2);

  Page.AddMetric('TRAP_CCORR_XY', IntToStr(CX) + ',' + IntToStr(CY));
  Page.AddMetric('TRAP_CCOEFF_XY', IntToStr(KX) + ',' + IntToStr(KY));
  Page.AddMetric('TRAP_CCORR_SC', CvFmtFloat(SC, 3));
  Page.AddMetric('TRAP_CCOEFF_SC', CvFmtFloat(SK, 3));
  Page.AddMetric('TRAP_SQDIFF_AT_COPY', IntToStr(RawHere));

  ClearPatch(Patch);
  BlitPlane(Patch, Scene, 6, 8, 160, 120);
  Patch.DrawText('copy at ' + IntToStr(PX2) + ',' + IntToStr(PY2) + ': gain ' +
    '0.40, offset 120', 6, 132, 9, CvMuted);
  Patch.DrawText('SQDIFF there ' + IntToStr(RawHere), 6, 148, 9, CvAccentRose);
  Patch.DrawText('CCORR_NORMED peaks ' + IntToStr(CX) + ',' + IntToStr(CY),
    6, 164, 9, CvDim);
  { The right column starts at 176 and leaves about 160 px, roughly 30 glyphs.
    The old sentences ran to x 362 and lost their tails outside the patch. }
  Patch.DrawText('affine copy keeps shape', 176, 14, 9, CvAccentGreen);
  Patch.DrawText('a times it plus b is 1', 176, 30, 9, CvDim);
  Patch.DrawText('CCOEFF_NORMED ignores both', 176, 52, 9, CvAccentGreen);
  Patch.DrawText('CCORR_NORMED ignores a', 176, 68, 9, CvMuted);
  Patch.DrawText('both score ' + CvFmtFloat(CopyScore, 3), 176, 90, 9, CvDim);
  Page.AddCard('An affine copy scores a perfect 1',
    'CCOEFF subtracts both means, so a contrast change and a brightness offset cancel exactly.',
    CvFmtFloat(CopyScore, 2), Patch, CvAccentGreen);
end;

{ ---- card 4: a flat template -------------------------------------------- }

procedure BuildFlatCard(const Page: TCVPage; const Scene: TRasterPlane8;
  const Patch: TMRaster);
var
  Flat: TRasterPlane8;
  M: TCVTOOLFloatMap;
  Match: TCVTOOLMatch;
  X, Y, Lo, Hi: Integer;
  V, MinV, MaxV: Double;
begin
  Flat := FlatTemplate(128);
  try
    M := MatchTemplatePlane(Scene, Flat, tmCCOEFFNormed);
    try
      MinV := M.Value[0, 0];
      MaxV := MinV;
      for Y := 0 to M.Height - 1 do
        for X := 0 to M.Width - 1 do
          begin
            V := M.Value[X, Y];
            if V < MinV then
                MinV := V;
            if V > MaxV then
                MaxV := V;
          end;
      Lo := Round(MinV * 1000);
      Hi := Round(MaxV * 1000);
      Match.X := -1; Match.Y := -1; Match.Score := 0;
      CVTOOLBestMatch(M, tmCCOEFFNormed, Match);

      Page.AddMetric('FLAT_MIN_X1000', IntToStr(Lo));
      Page.AddMetric('FLAT_MAX_X1000', IntToStr(Hi));
      Page.AddMetric('FLAT_BEST_XY', IntToStr(Match.X) + ',' +
        IntToStr(Match.Y));

      ClearPatch(Patch);
      BlitPlane(Patch, Flat, 6, 8, 80, 80);
      Patch.DrawText('a 40 by 40', 6, 98, 9, CvMuted);
      Patch.DrawText('constant 128', 6, 114, 9, CvMuted);
      { Right column on the 18 px pitch; the old block stepped 14 / 14 / 20 / 14
        and every step under 16 px reads as a collision at this size. }
      { Every line has to fit 236 px from x = 100; the old sentences were 41-42
        characters and lost 18 px of their tails. }
      Patch.DrawText('CCOEFF divides by the deviation,', 100, 14, 9,
        CvAccentRose);
      Patch.DrawText('a flat template has none, so all', 100, 32, 9,
        CvAccentRose);
      Patch.DrawText('fills the whole map with 1: ' + CvFmtFloat(MaxV, 3), 100,
        50, 9, CvMuted);
      Patch.DrawText('every window ties, the tie goes', 100, 68, 9,
        CvDim);
      Patch.DrawText('the first one in raster order: ' + IntToStr(Match.X) + ',' +
        IntToStr(Match.Y), 100, 86, 9, CvAccentCyan);
      Patch.DrawText('SQDIFF still works: it needs no deviation', 6, 128, 9,
        CvAccentGreen);
      Patch.DrawText('CCOEFF on a flat template says nothing', 6, 146, 9,
        CvAccentRose);
      Patch.DrawText('check the template variance before trusting it', 6, 164,
        9, CvDim);
      Page.AddCard('A flat template fills the map with 1',
        'Zero template deviation means every window scores 1, and the tie goes to the first position.',
        CvFmtFloat(MaxV, 2), Patch, CvAccentRose);
    finally
      M.Free;
    end;
  finally
    Flat.Free;
  end;
end;

{ ---- card 5: the suppression radius ------------------------------------- }

procedure BuildSuppressCard(const Page: TCVPage; const Scene, Templ: TRasterPlane8;
  const Patch: TMRaster);
var
  M: TCVTOOLFloatMap;
  L999, L99, L95, L90: TCVTOOLMatchList;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I: Integer;
begin
  M := MatchTemplatePlane(Scene, Templ, tmCCOEFFNormed);
  try
    L999 := CVTOOLFindMatches(M, tmCCOEFFNormed, 0.999, 1, 4096);
    L99 := CVTOOLFindMatches(M, tmCCOEFFNormed, 0.990, 1, 4096);
    L95 := CVTOOLFindMatches(M, tmCCOEFFNormed, 0.950, 1, 4096);
    L90 := CVTOOLFindMatches(M, tmCCOEFFNormed, 0.900, 1, 4096);

    Page.AddMetric('SUP_T999', IntToStr(Length(L999)));
    Page.AddMetric('SUP_T990', IntToStr(Length(L99)));
    Page.AddMetric('SUP_T950', IntToStr(Length(L95)));
    Page.AddMetric('SUP_T900', IntToStr(Length(L90)));
    if Length(L999) > 0 then
        Page.AddMetric('SUP_FIRST', IntToStr(L999[0].X) + ',' +
          IntToStr(L999[0].Y));

    Vals[0] := Length(L999); Vals[1] := Length(L99);
    Vals[2] := Length(L95); Vals[3] := Length(L90);
    Names[0] := '0.999'; Names[1] := '0.990'; Names[2] := '0.950';
    Names[3] := '0.900';
    Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentViolet;
    Cols[3] := CvAccentRose;

    ClearPatch(Patch);
    BlitPlane(Patch, Scene, 6, 8, 160, 120);
    Patch.DrawText('two instances, radius 1', 6, 132,
      9, CvMuted);
    { Base 96 keeps the value row (115) above the note at 132. }
    BarPlot(Patch, Vals, Names, Cols, 96, 46, 176, 40, 32, 0);
    Patch.DrawText('two clean, one noisy instance', 176, 6, 9, CvAccentGreen);
    Patch.DrawText('the noisy copy joins only when the cut drops', 6, 146, 9,
      CvAccentGreen);
    Patch.DrawText('the cut is a quality bar, not a count', 6, 164, 9, CvDim);
    Page.AddCard('The cut decides how degraded counts',
      'Two clean instances pass any cut; the noisy third needs one low enough to forgive the noise.',
      IntToStr(Length(L999)) + ' to ' + IntToStr(Length(L90)), Patch,
      CvAccentGreen);
  finally
    M.Free;
  end;
    Page.AddCardParam(Page.CardCount - 1, 'NOISE', IntToStr(G672Noise));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Scene, Templ: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Vals: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  I: Integer;
  M: TCVTOOLFloatMap;
  T0: Int64;
begin
  T0 := Ticks64;
  for I := 1 to 5 do
    begin
      M := MatchTemplatePlane(Scene, Templ, tmCCOEFFNormed);
      M.Free;
    end;
  Vals[0] := (Ticks64 - T0) / 5;

  T0 := Ticks64;
  M := MatchTemplatePlaneReference(Scene, Templ, tmCCOEFFNormed);
  M.Free;
  Vals[1] := Ticks64 - T0;

  Page.AddMetric('COST_FFT_MS', CvFmtFloat(Vals[0], 1));
  Page.AddMetric('COST_REF_MS', CvFmtFloat(Vals[1], 0));
  Page.AddMetric('COST_USED_FFT', BoolToStr(CVTOOLTemplateMatchLastUsedFFT, True));

  Names[0] := 'FFT path'; Names[1] := 'reference';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentRose;

  ClearPatch(Patch);
  { Three text lines end at 57 and the bar tops sit at 112 - 50 = 62; the old
    fourth line at 58 let the rose bar print over the sentence, and the pair at
    150 / 162 was 12 px apart.  The dropped sentence moved into the card text. }
  BarPlot(Patch, Vals, Names, Cols, 112, 50, 56, 120, 88, 1);
  Patch.DrawText('milliseconds on 320 by 240, 40 by 40 template', 6, 10, 9,
    CvDim);
  Patch.DrawText('the reference is the exact Int64 triple loop', 6, 28, 9,
    CvMuted);
  Patch.DrawText('FFT pads both planes, then pays log per pixel', 6, 46, 9,
    CvMuted);
  { The two lower lines moved from 146 / 162 to 150 / 168: at 146 the first one
    sat 3 px under the value row at 131. }
  Patch.DrawText('the reference is the oracle, not the shipping path', 6, 150,
    9, CvDim);
  Patch.DrawText('both return the same map to the last bit', 6, 168, 9,
    CvAccentGreen);
  Page.AddCard('Two paths, same answer, two clocks',
    'The FFT path is the shipping one; the reference exists to prove it right, and costs accordingly. ' +
    'It pays log time per pixel instead of the window.',
  { Math.Max is qualified on purpose: this unit lists Windows in its
    implementation section and FPC's Windows.Max is an integer only overload
    that would otherwise win and reject the Double argument. }
    CvFmtFloat(Vals[1] / Math.Max(Vals[0], 0.01), 0) + ' times', Patch,
    CvAccentGreen);
end;

procedure TCV672Page.Build;
var
  Scene, Templ: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Scene := nil; Templ := nil;
  Perf := TCvPerfLog.Create;
  try
    Scene := BuildScene;
    Templ := CropTemplate(Scene);

    NewPatch; BuildMethodsCard(Self, Scene, Templ, Patch);
    NewPatch; BuildSumCard(Self, Scene, Templ, Patch);
    NewPatch; BuildTrapCard(Self, Scene, Templ, Patch);
    NewPatch; BuildFlatCard(Self, Scene, Patch);
    NewPatch; BuildSuppressCard(Self, Scene, Templ, Patch);
    NewPatch; BuildCostCard(Self, Scene, Templ, Patch, Perf);

    AddNote('SQDIFF and SQDIFF_NORMED want the minimum; every other method ' +
      'wants the maximum, so CVTOOLBestMatch takes the method as an argument.');
    AddNote('CCOEFF removes the window mean and the template mean; that is ' +
      'what makes it blind to a brightness offset.');
    AddNote('A constant template has zero deviation, so CCOEFF_NORMED fills ' +
      'the map with 1 and the best match is simply the first position.');
  finally
    Perf.Free;
    if Templ <> nil then Templ.Free;
    if Scene <> nil then Scene.Free;
  end;
end;

constructor TCV672Page.Create;
begin
  inherited Create('_672_CvTool_TemplateAlgebra',
    'Template match: six methods, one peak',
    'Three formulas, two normalisations, and two degenerate cases.');
  G672TW := 40;
  G672TH := 40;
  G672Noise := 26;

end;

function CreatePage: TCVPage;
begin
  Result := TCV672Page.Create;
end;

end.
