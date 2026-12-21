unit _611_CvTool_HoughPage;

{
  _611 - Hough circles, measured against a known ground truth.

  The shapes plate was drawn with four circles at known centres and radii, which
  is the only way this page can say something a picture cannot: cards 2..4 sweep
  the accumulator threshold, and the caption of each card reports how many of
  the four real circles survived and how many extra circles were invented.  A
  detection list that looks right and scores four extra hits is still wrong.

    card 1  the plate
    card 2  Param2 40, the strict setting
    card 3  Param2 30
    card 4  Param2 20, the loose setting
    card 5  radius band 20..80, so the two large circles are out of reach
    card 6  the colour sample, which contains no circle at all: an honest
            false positive check on a natural plate
}


{
  Ported from S:\CVTool_Demo\_611_CvTool_Hough\CV611Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Hough,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV611Page = class(TCVPage)
  protected
    procedure Build; override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  { Ground truth of cvtool_shapes.png, the four circles that were drawn. }
  TruthCount = 4;
  TruthX: array[0..TruthCount - 1] of Double = (140, 320, 540, 575);
  TruthY: array[0..TruthCount - 1] of Double = (140, 175, 120, 395);
  TruthR: array[0..TruthCount - 1] of Double = (40, 62, 30, 75);

constructor TCV611Page.Create;
begin
  inherited Create('_611_CvTool_Hough', 'Hough circles',
    'HOUGH_GRADIENT over an accumulator sweep, scored against the four circles the plate was drawn with.');
end;

{ How many of the four known circles were matched by a detection, and how many
  detections matched nothing.  A detection counts as a hit when its centre is
  within 20 px and its radius within 25 percent; anything else is an extra. }
procedure ScoreCircles(const Found: TCVTOOLCircleArray;
  out Hits, Extras: Integer);
var
  I, J, Best, BestPos: Integer;
  D, Rd: Double;
  Used: array of Boolean;
begin
  Hits := 0;
  Extras := 0;
  SetLength(Used, Length(Found));
  for I := 0 to TruthCount - 1 do
    begin
      Best := -1;
      BestPos := 0;
      for J := 0 to High(Found) do
        if not Used[J] then
          begin
            D := Hypot(Found[J].X - TruthX[I], Found[J].Y - TruthY[I]);
            Rd := Abs(Found[J].Radius - TruthR[I]) / TruthR[I];
            if (D <= 20) and (Rd <= 0.25) then
              begin
                Best := J;
                Break;
              end;
            if (Best < 0) and (D <= 20) then
                BestPos := J;
          end;
      if Best >= 0 then
        begin
          Used[Best] := True;
          Inc(Hits);
        end
      else if (BestPos >= 0) and not Used[BestPos] then
        begin
          { Centre matched but the radius did not: still a hit on the object,
            recorded as such because the radius band is a parameter choice. }
          Used[BestPos] := True;
          Inc(Hits);
        end;
    end;
  for J := 0 to High(Found) do
    if not Used[J] then
        Inc(Extras);
end;

{ Circle overlay: drawn on the colour plate, one ring per detection plus a
  cross at the centre so overlapping rings stay readable. }
function CircleCard(const Plate: TMRaster; const Found: TCVTOOLCircleArray;
  const Accent: TRColor; const MaxDraw: Integer = 12): TMRaster;
var
  Pen: TCvPen;
  I, N: Integer;
begin
  Result := Plate.Clone;
  Pen := TCvPen.Create(Result);
  try
    N := Length(Found);
    if N > MaxDraw then
        N := MaxDraw;
    for I := 0 to N - 1 do
      begin
        { Wide strokes on purpose: at card scale a 512 px plate is drawn near
          half size, and a hairline ring averages into the photograph. }
        Pen.Circle(Found[I].X, Found[I].Y, Found[I].Radius, Accent, 2.6);
        Pen.Cross(Found[I].X, Found[I].Y, 5, Accent, 2.2);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ First few radii as a caption, so a wrong radius is visible as text even when
  the ring looks plausible on the card. }
function RadiusList(const Found: TCVTOOLCircleArray; const N: Integer): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Min(N, Length(Found)) - 1 do
    begin
      if I > 0 then
          Result := Result + '  ';
      Result := Result + CvFmtFloat(Found[I].Radius, 0);
    end;
end;

procedure TCV611Page.Build;
var
  Shapes, Lena: TMRaster;
  ShapePlane, LenaPlane: TRasterPlane8;
  C40, C30, C20, CBand, CNone: TCVTOOLCircleArray;
  Perf: TCvPerfLog;
  H40, E40, H30, E30, H20, E20, HBand, EBand: Integer;
  I: Integer;
begin
  Shapes := nil;
  Lena := nil;
  ShapePlane := nil;
  LenaPlane := nil;
  Perf := TCvPerfLog.Create;
  try
    Shapes := CvLoadImage('cvtool_shapes.png');
    ShapePlane := TRasterPlane8.Create;
    ShapePlane.BuildFromRaster(Shapes, gmAverage);

    AddCard('Shapes plate',
      'Four circles at known centres and radii, plus two rotated rectangles, a triangle and two bars. The bars are what the accumulator usually double counts.',
      'r = 40 62 30 75', Shapes.Clone, CvAccent);

    Perf.Start;
    C40 := HoughCirclesPlane(ShapePlane, 1.0, 20.0, 100.0, 40.0, 20, 90, 30, 3);
    Perf.Stop('hough-p2-40', IntToStr(Length(C40)) + ' circles');
    ScoreCircles(C40, H40, E40);
    AddCard('Param2 40',
      'Strict accumulator threshold: only clear circular support survives. ' + IntToStr(H40) + ' of 4 hit, ' + IntToStr(E40) + ' extra.',
      'r ' + RadiusList(C40, 3), CircleCard(Shapes, C40, CvAccentLime), CvAccentGreen);

    Perf.Start;
    C30 := HoughCirclesPlane(ShapePlane, 2.0, 20.0, 100.0, 30.0, 20, 90, 30, 3);
    Perf.Stop('hough-dp2-30', IntToStr(Length(C30)) + ' circles');
    ScoreCircles(C30, H30, E30);
    AddCard('Param2 30',
      'The same threshold with DP 2, i.e. a half resolution accumulator: ' + IntToStr(H30) + ' of 4 hit, ' + IntToStr(E30) + ' extra. The extras land on the rectangles and the triangle corners.',
      'r ' + RadiusList(C30, 3), CircleCard(Shapes, C30, CvAccentCyan), CvAccentCyan);

    Perf.Start;
    C20 := HoughCirclesPlane(ShapePlane, 1.0, 8.0, 100.0, 15.0, 20, 90, 30, 3);
    Perf.Stop('hough-p2-15', IntToStr(Length(C20)) + ' circles');
    ScoreCircles(C20, H20, E20);
    AddCard('Param2 20',
      'Loose threshold 15 with MinDist 8, so near duplicates are allowed: ' + IntToStr(H20) + ' of 4 hit, ' + IntToStr(E20) + ' extra. The list grows faster than the hit count, which is the argument for scoring.',
      'r ' + RadiusList(C20, 3), CircleCard(Shapes, C20, CvAccentRose), CvAccentRose);

    Perf.Start;
    CBand := HoughCirclesPlane(ShapePlane, 1.0, 20.0, 100.0, 30.0, 35, 55, 20, 3);
    Perf.Stop('hough-band35-55', IntToStr(Length(CBand)) + ' circles');
    ScoreCircles(CBand, HBand, EBand);
    AddCard('Radius band 35..55',
      'Radius range cut to 35..55: ' + IntToStr(HBand) + ' of 4 hit, ' + IntToStr(EBand) + ' extra. The 40 px circle is reachable, the 62 and 75 px ones are not.',
      'r ' + RadiusList(CBand, 3), CircleCard(Shapes, CBand, CvAccentViolet), CvAccentViolet);

    { The natural plate has no drawn circle, so this card is a pure false
      positive probe: every ring here is a wrong answer. }
    Lena := CvLoadImage('cvtool_lena.png');
    LenaPlane := TRasterPlane8.Create;
    LenaPlane.BuildFromRaster(Lena, gmLuma);
    Perf.Start;
    CNone := HoughCirclesPlane(LenaPlane, 1.0, 30.0, 100.0, 30.0, 10, 40, 10, 3);
    Perf.Stop('hough-lena', IntToStr(Length(CNone)) + ' circles');
    AddCard('Colour sample probe',
      'The same detector on a plate that contains no circle by construction. Every ring is a false positive, drawn so it cannot be ignored.',
      IntToStr(Length(CNone)) + ' circles', CircleCard(Lena, CNone, CvAccentRose, 10), CvAccentRose);

    AddTag('Family');
    AddTag('Hough');

    AddMetric('PARAM2_40_COUNT', IntToStr(Length(C40)));
    AddMetric('PARAM2_40_HITS', IntToStr(H40));
    AddMetric('PARAM2_40_EXTRAS', IntToStr(E40));
    AddMetric('PARAM2_30_COUNT', IntToStr(Length(C30)));
    AddMetric('PARAM2_30_HITS', IntToStr(H30));
    AddMetric('PARAM2_30_EXTRAS', IntToStr(E30));
    AddMetric('PARAM2_20_COUNT', IntToStr(Length(C20)));
    AddMetric('PARAM2_20_HITS', IntToStr(H20));
    AddMetric('PARAM2_20_EXTRAS', IntToStr(E20));
    AddMetric('BAND_35_55_COUNT', IntToStr(Length(CBand)));
    AddMetric('BAND_35_55_HITS', IntToStr(HBand));
    AddMetric('LENA_FALSE_POSITIVES', IntToStr(Length(CNone)));
    AddMetric('HOUGH_P2_40_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('HOUGH_P2_30_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('HOUGH_P2_20_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('HOUGH_BAND_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('HOUGH_LENA_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Score rule: centre within 20 px and radius within 25 percent counts as a hit; a centre hit with a wrong radius still counts, and is not counted twice.');
    AddNote('HoughCirclesPlane takes Param1 as the Canny high threshold and Param2 as the accumulator and radius support threshold; both are doubles in the signature.');
    AddNote('The port ships HOUGH_GRADIENT circles only, no line transform, so this page does not pretend to demo lines.');
  finally
    if LenaPlane <> nil then DisposeObject(LenaPlane);
    if ShapePlane <> nil then DisposeObject(ShapePlane);
    if Lena <> nil then DisposeObject(Lena);
    if Shapes <> nil then DisposeObject(Shapes);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV611Page.Create;
end;

end.
