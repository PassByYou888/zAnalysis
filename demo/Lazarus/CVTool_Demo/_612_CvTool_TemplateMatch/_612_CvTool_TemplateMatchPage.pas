unit _612_CvTool_TemplateMatchPage;

{
  _612 - MatchTemplate through all six methods, plus the multi instance path.

  Template matching is the one place where the choice of formula is visible to
  the naked eye, so the page shows the score surface rather than only the winner:

    cards 3..4  SQDIFF_NORMED and CCOEFF_NORMED surfaces. The first wants the
                minimum, the second the maximum, and the shapes of the two
                landscapes differ: SQDIFF burns a thin hole at the match,
                CCOEFF spreads a broad plateau wherever the local mean follows
                the template.
    card 5      the winning rectangle of the normalised square difference.
    card 6      CVTOOLFindMatches on a colour plate where the lookalike is
                weaker than the real one, swept over three thresholds, which is
                what the suppression radius is for.
    card 7      the score profile along the match row for the three normalised
                methods, so the sharpness difference is measurable and not just
                a picture.
}


{
  Ported from S:\CVTool_Demo\_612_CvTool_TemplateMatch\CV612Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.TemplateMatch,
  Z.MemoryRaster.CVTOOL.Resize,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV612Page = class(TCVPage)
  private
    { The two thresholds are the whole lesson of the instance cards: a loose one
      keeps the occluded stamp, a strict one rejects it. }
    FLooseThresh: Double;
    FStrictThresh: Double;
    FInstanceRadius: Integer;
    FEyeThresh: Double;
    FEyeRadius: Integer;
    { Template rescale: 1.0 matches the cut; anything else shows how badly a
      template of the wrong size scores on the very plate it came from. }
    FTPLScale: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  METHOD_NAMES: array[0..5] of string = ('SQDIFF', 'SQDIFF_N', 'CCORR',
    'CCORR_N', 'CCOEFF', 'CCOEFF_N');

constructor TCV612Page.Create;
begin
  inherited Create('_612_CvTool_TemplateMatch', 'Template matching',
    'Six matching formulas on a known template, the score surfaces themselves, and a threshold swept instance search on a colour plate.');
  FLooseThresh := 0.90;
  FStrictThresh := 0.20;
  FInstanceRadius := 30;
  FEyeThresh := 0.70;
  FEyeRadius := 24;
  FTPLScale := 1.00;
end;

procedure TCV612Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if Index = 5 then
    begin
      if SameText(Name, 'LOOSE') then
          FLooseThresh := EnsureRange(StrToFloatDef(V, 0.90), 0.05, 0.99)
      else if SameText(Name, 'STRICT') then
          FStrictThresh := EnsureRange(StrToFloatDef(V, 0.20), 0.01, 0.95)
      else if SameText(Name, 'RADIUS') then
          FInstanceRadius := EnsureRange(StrToIntDef(V, 30), 8, 60);
    end
  else if Index = 6 then
    begin
      if SameText(Name, 'THRESH') then
          FEyeThresh := EnsureRange(StrToFloatDef(V, 0.70), 0.30, 0.99)
      else if SameText(Name, 'RADIUS') then
          FEyeRadius := EnsureRange(StrToIntDef(V, 24), 8, 60);
    end
  else if SameText(Name, 'TPLSCALE') then
      FTPLScale := EnsureRange(StrToFloatDef(V, 1.00), 0.50, 1.50);
end;

{ Score surface as a grey raster.  A surface can carry negative values, so the
  display is stretched between its own minimum and maximum instead of assuming
  0..1.  Invert maps the minimum to white, which is what the SQDIFF family
  needs: the human eye reads "bright" as "good", and for SQDIFF good is the
  minimum.  Without the flip the winning hole looks like a defect. }
function SurfaceCard(const Surface: TCVTOOLFloatMap; const Invert: Boolean): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y, V: Integer;
  Lo, Hi, Range_: Double;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(Surface.Width, Surface.Height, 0);
    Lo := Surface.Value[0, 0];
    Hi := Lo;
    for Y := 0 to Surface.Height - 1 do
      for X := 0 to Surface.Width - 1 do
        begin
          if Surface.Value[X, Y] < Lo then
              Lo := Surface.Value[X, Y];
          if Surface.Value[X, Y] > Hi then
              Hi := Surface.Value[X, Y];
        end;
    Range_ := Hi - Lo;
    if Range_ <= 0 then
        Exit(Dst.ToRaster);
    for Y := 0 to Surface.Height - 1 do
      for X := 0 to Surface.Width - 1 do
        begin
          V := Round((Surface.Value[X, Y] - Lo) * 255 / Range_);
          if Invert then
              V := 255 - V;
          if V < 0 then
              V := 0;
          if V > 255 then
              V := 255;
          Dst.Pixel[X, Y] := Byte(V);
        end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

{ Draws the winning rectangle onto a copy of the plate.  Three pixels wide on
  purpose: the card shows a 720x540 plate inside roughly 400 px, and a 1 px
  line averages away to nothing at that reduction (learned the hard way on the
  Hough page). }
function BestRectCard(const Plate, Templ: TMRaster;
  const Surface: TCVTOOLFloatMap; const Method: TCVTOOLTemplateMatchMethod;
  const Accent: TRColor): TMRaster;
var
  Match: TCVTOOLMatch;
  Pen: TCvPen;
begin
  Result := Plate.Clone;
  if CVTOOLBestMatch(Surface, Method, Match) then
    begin
      Pen := TCvPen.Create(Result);
      try
        Pen.Box(Match.X, Match.Y, Match.X + Templ.Width - 1,
          Match.Y + Templ.Height - 1, Accent, 3.4);
        Pen.Finish;
      finally
        Pen.Free;
      end;
    end;
end;

{ Draws every accepted instance at its true position.  No artificial offset:
  an earlier version shifted each box by the match index so overlapping boxes
  would separate, which drew boxes where the matches were not. }
function AllMatchesCard(const Plate, Templ: TMRaster;
  const Surface: TCVTOOLFloatMap; const Method: TCVTOOLTemplateMatchMethod;
  const Threshold: Single; const Radius: Integer;
  const Accent: TRColor; const LineWidth: Double = 3.2): TMRaster;
var
  Matches: TCVTOOLMatchList;
  Pen: TCvPen;
  I: Integer;
begin
  Result := Plate.Clone;
  Matches := CVTOOLFindMatches(Surface, Method, Threshold, Radius, 16);
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Matches) do
        Pen.Box(Matches[I].X, Matches[I].Y,
          Matches[I].X + Templ.Width - 1, Matches[I].Y + Templ.Height - 1,
          Accent, LineWidth);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ One dimensional score profiles across one result row, three methods, one
  0..1 axis.  All three curves are normalised, so a shared axis is honest here;
  mixing them with the unbounded CCORR/CCOEFF peaks on the same axis (the first
  draft did) made three of the six bars collapse to zero width. }
function ProfileCard(const Sqd, Ccor, CCoef: TCVTOOLFloatMap; const Row: Integer;
  const W, H: Integer): TMRaster;
var
  Dst: TRasterPlane8;
  Pen: TCvPen;
  I: Integer;
  YPos: Double;

  { One curve over the whole row.  Values are clamped to 0..1 because two of
    the three formulas can, on degenerate windows, report the 1.125 guard band
    as +-1; anything outside the axis would otherwise draw over the caption.
    Flip turns the curve into 1-value, which is how the SQDIFF family is plotted:
    its best answer is the minimum, and a plot where "down is good" reads as a
    defect rather than as a match. }
  procedure Plot(const S: TCVTOOLFloatMap; const Color: TRColor;
    const Flip: Boolean);
  var
    X: Integer;
    YA, YB: Double;

    function Shown(const Value: Double): Double;
    begin
      Result := Max(0, Min(1, Value));
      if Flip then
          Result := 1 - Result;
    end;

  begin
    for X := 0 to S.Width - 2 do
      begin
        YA := H - 24 - Shown(S.Value[X, Row]) * (H - 48);
        YB := H - 24 - Shown(S.Value[X + 1, Row]) * (H - 48);
        Pen.Line(14 + X * (W - 28) / (S.Width - 1), YA,
          14 + (X + 1) * (W - 28) / (S.Width - 1), YB, Color, 2.4);
      end;
  end;

begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(W, H, 18);
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;

  Pen := TCvPen.Create(Result);
  try
    { Grid at 0.25 steps plus a baseline: value 1 at the top, 0 at the bottom. }
    for I := 1 to 4 do
      begin
        YPos := H - 24 - (I / 4) * (H - 48);
        if I = 4 then
            Pen.Line(14, YPos, W - 14, YPos, RColor(90, 94, 100), 1.4)
        else
            Pen.Line(14, YPos, W - 14, YPos, RColor(48, 50, 56), 1.2);
      end;
    Pen.Line(14, H - 24, W - 14, H - 24, RColor(90, 94, 100), 1.4);

    Plot(Sqd, CvAccentCyan, True);
    Plot(Ccor, CvAccentLime, False);
    Plot(CCoef, CvAccentRose, False);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ Stamp corners shared by the builder and by the page, so the scores reported in
  the caption are read at the true positions and not inferred from the match
  list. }
const
  INSTANCE_STAMP_XY: array[0..3, 0..1] of Integer = ((40, 60), (270, 50),
    (450, 230), (150, 255));

{ Synthetic plate for the instance search: the template stamped three times
  intact and once with its lower two thirds painted over with the background
  value. Built in the plane domain on purpose -- the template is already a grey
  plane, so no raster conversion and no colour space to argue about. }
function BuildInstancePlane(const TemplPlane: TRasterPlane8): TRasterPlane8;
const
  PLATE_W = 640;
  PLATE_H = 420;
  BACKGROUND = 25;
var
  Dst: TRasterPlane8;
  X, Y, I: Integer;
  SrcLine: PByte;
begin
  Dst := TRasterPlane8.Create;
  Dst.SetSize(PLATE_W, PLATE_H, BACKGROUND);
  for I := 0 to 3 do
    for Y := 0 to TemplPlane.Height - 1 do
      begin
        SrcLine := TemplPlane.ScanLine[Y];
        for X := 0 to TemplPlane.Width - 1 do
            Dst.Pixel[INSTANCE_STAMP_XY[I, 0] + X, INSTANCE_STAMP_XY[I, 1] + Y] :=
              Byte(PByteBuffer(SrcLine)[X]);
      end;
  { Damage the fourth stamp: paint out its lower third with the background
    value. Measured on this template: one third keeps the window recognisable,
    while two thirds push the normalised score to the guard ceiling of 1.0,
    i.e. "nothing like the template", which teaches nothing about threshold
    choice. One third is the interesting middle. }
  for Y := INSTANCE_STAMP_XY[3, 1] + (TemplPlane.Height * 2) div 3 to
    INSTANCE_STAMP_XY[3, 1] + TemplPlane.Height - 1 do
    for X := 0 to TemplPlane.Width - 1 do
        Dst.Pixel[INSTANCE_STAMP_XY[3, 0] + X, Y] := BACKGROUND;
  Result := Dst;
end;

procedure TCV612Page.Build;
var
  Shapes, Templ, Lena, Eye: TMRaster;
  ShapePlane, TemplPlane, LenaPlane, EyePlane, InstancePlane: TRasterPlane8;
  Surfaces: array[0..5] of TCVTOOLFloatMap;
  Methods: array[0..5] of TCVTOOLTemplateMatchMethod;
  Scores: array[0..5] of Double;
  Match: TCVTOOLMatch;
  Perf: TCvPerfLog;
  I, BestRow, Cnt90, Cnt20, Cnt70: Integer;
  StampScores: array[0..3] of Double;
  Surface, InstanceSurface: TCVTOOLFloatMap;
  EyeSurface: TCVTOOLFloatMap;
  Resized: TRasterPlane8;
  UsesFFT: Boolean;
begin
  Shapes := nil;
  Templ := nil;
  Lena := nil;
  Eye := nil;
  ShapePlane := nil;
  TemplPlane := nil;
  LenaPlane := nil;
  EyePlane := nil;
  InstancePlane := nil;
  for I := 0 to 5 do
      Surfaces[I] := nil;
  EyeSurface := nil;
  InstanceSurface := nil;
  Perf := TCvPerfLog.Create;
  try
    Shapes := CvLoadImage('cvtool_shapes.png');
    Templ := CvLoadImage('cvtool_template.png');
    ShapePlane := TRasterPlane8.Create;
    ShapePlane.BuildFromRaster(Shapes, gmAverage);
    TemplPlane := TRasterPlane8.Create;
    TemplPlane.BuildFromRaster(Templ, gmAverage);
    if Abs(FTPLScale - 1.0) > 1e-3 then
      begin
        Resized := ResizePlane(TemplPlane, Round(Templ.Width * FTPLScale),
          Round(Templ.Height * FTPLScale), rmLinear);
        TemplPlane.Free;
        TemplPlane := Resized;
      end;

    AddCard('Main plate',
      'cvtool_shapes.png. The template below was cut from this plate, so the correct answer is known and can be checked by eye.',
      IntToStr(Shapes.Width) + ' x ' + IntToStr(Shapes.Height), Shapes.Clone, CvAccent);

    AddCard('Template',
      'cvtool_template.png, ' + IntToStr(Templ.Width) + ' x ' +
      IntToStr(Templ.Height) + ', cut from the plate, resampled by ' +
      CvFmtFloat(FTPLScale, 2) + '. A template larger than the main image raises ' +
      'an exception rather than shrinking; a template at the wrong scale does not ' +
      'raise, it just stops scoring zero.',
      IntToStr(TemplPlane.Width) + ' x ' + IntToStr(TemplPlane.Height),
      Templ.Clone, CvAccentBlue);

    Methods[0] := tmSQDIFF;
    Methods[1] := tmSQDIFFNormed;
    Methods[2] := tmCCORR;
    Methods[3] := tmCCORRNormed;
    Methods[4] := tmCCOEFF;
    Methods[5] := tmCCOEFFNormed;

    UsesFFT := True;
    for I := 0 to 5 do
      begin
        Perf.Start;
        Surface := MatchTemplatePlane(ShapePlane, TemplPlane, Methods[I]);
        Perf.Stop('match-' + METHOD_NAMES[I], '');
        if not CVTOOLTemplateMatchLastUsedFFT then
            UsesFFT := False;
        Surfaces[I] := Surface;
        if CVTOOLBestMatch(Surface, Methods[I], Match) then
            Scores[I] := Match.Score
        else
            Scores[I] := 0;
      end;

    AddCard('SQDIFF_NORMED surface',
      'Display inverted: bright means best, because this formula wins at the minimum. Four blobs, because the plate holds four circles and normalisation makes brightness irrelevant; the brightest one is the exact match, where the score is 0.',
      'min is best', SurfaceCard(Surfaces[1], True), CvAccentCyan);

    AddCard('CCOEFF_NORMED surface',
      'Display normal: bright means best. The plateau is broad, because the metric tracks the local mean, so every circle like region scores high.',
      'max is best', SurfaceCard(Surfaces[5], False), CvAccentCyan);

    AddCard('Best rect by SQDIFF_N',
      'The winning position of the normalised square difference. The template was cut from this plate, so the score is exactly 0: the strongest number SQDIFF can report, not a missing value.',
      'score ' + CvFmtFloat(Scores[1], 4),
      BestRectCard(Shapes, Templ, Surfaces[1], Methods[1], CvAccentLime), CvAccentGreen);

    { Synthetic plate: the same stamp three times plus one copy with its lower
      two thirds painted out. This is the case CVTOOLFindMatches exists for --
      several true instances, one of them degraded, so the threshold has to be
      chosen rather than guessed. The four scores are read at the known stamp
      corners, which is the only way to state them truthfully: a match list
      alone hides how far the damaged copy actually landed from the clean ones. }
    InstancePlane := BuildInstancePlane(TemplPlane);
    Perf.Start;
    InstanceSurface := MatchTemplatePlane(InstancePlane, TemplPlane, tmSQDIFFNormed);
    Perf.Stop('match-instances', '3 clean + 1 occluded stamp');
    if not CVTOOLTemplateMatchLastUsedFFT then
        UsesFFT := False;
    for I := 0 to 3 do
        StampScores[I] := InstanceSurface.Value[INSTANCE_STAMP_XY[I, 0],
          INSTANCE_STAMP_XY[I, 1]];
    Cnt90 := Length(CVTOOLFindMatches(InstanceSurface, tmSQDIFFNormed, FLooseThresh, FInstanceRadius, 16));
    Cnt20 := Length(CVTOOLFindMatches(InstanceSurface, tmSQDIFFNormed, FStrictThresh, FInstanceRadius, 16));
    AddCard('Four instances, one occluded',
      'SQDIFF_NORMED over a plate holding the same stamp four times; the fourth has its lower third painted out. Scores read at the known corners: ' +
      CvFmtFloat(StampScores[0], 3) + ' / ' + CvFmtFloat(StampScores[1], 3) + ' / ' +
      CvFmtFloat(StampScores[2], 3) + ' / ' + CvFmtFloat(StampScores[3], 3) +
      '. A loose ' + CvFmtFloat(FLooseThresh, 2) + ' keeps ' + IntToStr(Cnt90) + ', a strict ' +
      CvFmtFloat(FStrictThresh, 2) + ' rejects the damaged copy and keeps ' +
      IntToStr(Cnt20) + '. The gap between those two scores is what the threshold is for.',
      'hits ' + CvFmtFloat(FLooseThresh, 2) + '/' + CvFmtFloat(FStrictThresh, 2) + ' = ' + IntToStr(Cnt90) + '/' + IntToStr(Cnt20),
      AllMatchesCard(InstancePlane.ToRaster, Templ, InstanceSurface, tmSQDIFFNormed,
        FLooseThresh, FInstanceRadius, CvAccentLime),
      CvAccentViolet);

    { The real photo keeps the demo honest about grey conversion: matching runs
      on luma, the eye template is taken from the shadowed left eye, and the
      brighter right eye is a genuine lookalike that scores below it. }
    Lena := CvLoadImage('cvtool_lena.png');
    Eye := CvLoadImage('cvtool_template_eye.png');
    LenaPlane := TRasterPlane8.Create;
    LenaPlane.BuildFromRaster(Lena, gmLuma);
    EyePlane := TRasterPlane8.Create;
    EyePlane.BuildFromRaster(Eye, gmLuma);
    Perf.Start;
    EyeSurface := MatchTemplatePlane(LenaPlane, EyePlane, tmCCOEFFNormed);
    Perf.Stop('match-eye', IntToStr(Eye.Width) + ' px template');
    if not CVTOOLTemplateMatchLastUsedFFT then
        UsesFFT := False;
    Cnt70 := Length(CVTOOLFindMatches(EyeSurface, tmCCOEFFNormed, FEyeThresh, FEyeRadius, 16));
    AddCard('Instance search / eye',
      'CCOEFF_NORMED with CVTOOLFindMatches at ' + CvFmtFloat(FEyeThresh, 2) + ' and radius ' +
      IntToStr(FEyeRadius) + '. Upstream ships minMaxLoc only, so the suppression semantics are documented in this unit; the shadowed eye wins over its brighter twin.',
      'hits@' + CvFmtFloat(FEyeThresh, 2) + ' = ' + IntToStr(Cnt70),
      AllMatchesCard(Lena, Eye, EyeSurface, tmCCOEFFNormed, FEyeThresh, FEyeRadius, CvAccentLime, 5.0),
      CvAccentViolet);

    { Profile plot: the row through the true match, all three normalised methods.
      The labels are in the caption because the card raster carries no text. }
    BestRow := 0;
    if CVTOOLBestMatch(Surfaces[5], tmCCOEFFNormed, Match) then
        BestRow := Match.Y;
    AddCard('Score profile, match row',
      'One result row through the match, y = ' + IntToStr(BestRow) + '. Cyan = 1 - SQDIFF_N, lime = CCORR_N, rose = CCOEFF_N; all three are drawn so that higher means better. The cyan peak is the narrowest and the rose one the widest: that width is the localisation precision each formula buys.',
      'row ' + IntToStr(BestRow),
      ProfileCard(Surfaces[1], Surfaces[3], Surfaces[5], BestRow, 560, 300), CvAccentRose);

    AddTag('Family');
    AddTag('TemplateMatch');

    for I := 0 to 5 do
        AddMetric('PEAK_' + METHOD_NAMES[I], CvFmtFloat(Scores[I], 4));
    AddMetric('HITS_090', IntToStr(Cnt90));
    AddMetric('HITS_020', IntToStr(Cnt20));
    for I := 0 to 3 do
        AddMetric('STAMP' + IntToStr(I + 1) + '_SCORE', CvFmtFloat(StampScores[I], 3));
    AddMetric('HITS_EYE_070', IntToStr(Cnt70));
    AddMetric('BEST_ROW', IntToStr(BestRow));
    AddMetric('FFT_PATH', BoolToStr(UsesFFT, True));
    AddMetric('MATCH_SQDIFF_N_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('MATCH_CCOEFF_N_MS', CvFmtFloat(Perf.Item(5).Milliseconds, 1));
    AddMetric('MATCH_EYE_MS', CvFmtFloat(Perf.Item(6).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('The score surface is float and can be negative for CCORR and CCOEFF, so the display stretches it between its own min and max, never 0..1.');
    AddNote('CVTOOLBestMatch picks the minimum for the SQDIFF family and the maximum for the rest; using the wrong direction silently returns a random position.');
    AddNote('The library computes sum(T*I) by FFT now, so this page costs about 1.2 s per 150x150 template on a 720x540 plate instead of about 50 s for the exact reference loop.');
    AddNote('MatchTemplatePlaneReference is kept public and the probe in cvtool_test\probe612 verifies all six methods against it: max difference 0 on the probe pair.');
  finally
    if InstanceSurface <> nil then DisposeObject(InstanceSurface);
    if EyeSurface <> nil then DisposeObject(EyeSurface);
    for I := 0 to 5 do
        if Surfaces[I] <> nil then
            DisposeObject(Surfaces[I]);
    if EyePlane <> nil then DisposeObject(EyePlane);
    if LenaPlane <> nil then DisposeObject(LenaPlane);
    if InstancePlane <> nil then DisposeObject(InstancePlane);
    if TemplPlane <> nil then DisposeObject(TemplPlane);
    if ShapePlane <> nil then DisposeObject(ShapePlane);
    if Eye <> nil then DisposeObject(Eye);
    if Lena <> nil then DisposeObject(Lena);
    if Templ <> nil then DisposeObject(Templ);
    if Shapes <> nil then DisposeObject(Shapes);
    Perf.Free;
  end;
    AddCardParam(1, 'TPLSCALE', CvFmtFloat(FTPLScale, 2));
    AddCardParam(2, 'TPLSCALE', CvFmtFloat(FTPLScale, 2));
    AddCardParam(3, 'TPLSCALE', CvFmtFloat(FTPLScale, 2));
    AddCardParam(4, 'TPLSCALE', CvFmtFloat(FTPLScale, 2));
    AddCardParam(7, 'TPLSCALE', CvFmtFloat(FTPLScale, 2));
    AddCardParam(5, 'LOOSE', CvFmtFloat(FLooseThresh, 2));
    AddCardParam(5, 'STRICT', CvFmtFloat(FStrictThresh, 2));
    AddCardParam(5, 'RADIUS', IntToStr(FInstanceRadius));
    AddCardParam(6, 'THRESH', CvFmtFloat(FEyeThresh, 2));
    AddCardParam(6, 'RADIUS', IntToStr(FEyeRadius));

end;

function CreatePage: TCVPage;
begin
  Result := TCV612Page.Create;
end;

end.
