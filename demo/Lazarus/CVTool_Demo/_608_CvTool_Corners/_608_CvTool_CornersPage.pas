unit _608_CvTool_CornersPage;

{
  _608 - Harris, minimum eigenvalue, goodFeaturesToTrack and FAST.

  The page runs in two blocks:

    cards 2..3  the raw response maps.  Showing the map before the selection
                makes it obvious that a corner detector is a filter, not a list
                generator; the list is a thresholding plus non maximum step on
                top of this field.
    cards 4..8  the selected keypoints drawn back onto the colour plate, so the
                counts in the captions can be checked against what the picture
                shows.  FAST appears twice: with and without non maximum
                suppression, because that switch is the difference between a
                usable list and a clump.
}


{
  Ported from S:\CVTool_Demo\_608_CvTool_Corners\CV608Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Corner,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Fast,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV608Page = class(TCVPage)
  private
    { Block size and k shape the Harris field; the three goodFeatures numbers and
      the FAST threshold are the knobs a reader actually turns. }
    FBlock: Integer;
    FHarrisK: Double;
    FMaxCorners: Integer;
    FQuality: Double;
    FMinDist: Integer;
    FFastThresh: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV608Page.Create;
begin
  inherited Create('_608_CvTool_Corners', 'Corner detectors',
    'Harris and minimum eigenvalue response fields, goodFeaturesToTrack at both measures, and three FAST settings.');
  FBlock := 3;
  FHarrisK := 0.04;
  FMaxCorners := 250;
  FQuality := 0.01;
  FMinDist := 6;
  FFastThresh := 20;
end;

procedure TCV608Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'BLOCK') then
      FBlock := EnsureRange(StrToIntDef(V, 3), 3, 9)
  else if SameText(Name, 'K') then
      FHarrisK := EnsureRange(StrToFloatDef(V, 0.04), 0.01, 0.20)
  else if SameText(Name, 'MAX') then
      FMaxCorners := EnsureRange(StrToIntDef(V, 250), 10, 2000)
  else if SameText(Name, 'QUALITY') then
      FQuality := EnsureRange(StrToFloatDef(V, 0.01), 0.001, 0.30)
  else if SameText(Name, 'MINDIST') then
      FMinDist := EnsureRange(StrToIntDef(V, 6), 2, 24)
  else if SameText(Name, 'THRESH') then
      FFastThresh := EnsureRange(StrToIntDef(V, 20), 5, 80);
end;

{ Response map to a viewable plane.  The field is normalised against its own
  maximum and gamma lifted, because a raw Harris map is dominated by a handful
  of peaks and would render as black with white dots. }
function ResponseCard(const Map: TCVTOOLFloatMap): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y, V: Integer;
  MaxV: Double;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(Map.Width, Map.Height, 0);
    MaxV := 0;
    for Y := 0 to Map.Height - 1 do
      for X := 0 to Map.Width - 1 do
        if Map.Value[X, Y] > MaxV then
            MaxV := Map.Value[X, Y];
    if MaxV <= 0 then
        Exit(Dst.ToRaster);
    for Y := 0 to Map.Height - 1 do
      for X := 0 to Map.Width - 1 do
        begin
          { Fourth root of the normalised response.  A Harris map is a handful
            of peaks over a near zero field, so a linear or square root display
            still reads as almost black; the caption says the display is lifted. }
          V := Round(Sqrt(Sqrt(Map.Value[X, Y] / MaxV)) * 255);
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

{ Paints a selected corner list onto the colour plate.  Ring radius is fixed so
  the card shows density rather than a size hierarchy; the list itself carries
  no scale. }
function CornerOverlay(const Plate: TMRaster; const Corners: TCVTOOLCornerArray): TMRaster;
var
  Pen: TCvPen;
  I: Integer;
begin
  Result := Plate.Clone;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Corners) do
        Pen.Circle(Corners[I].X, Corners[I].Y, 7.0, CvAccentLime, 2.6);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ Same overlay for a FAST keypoint list. }
function KeyOverlay(const Plate: TMRaster; const Keys: TCVTOOLKeyPointArray): TMRaster;
var
  Pen: TCvPen;
  I: Integer;
begin
  Result := Plate.Clone;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Keys) do
        { Filled discs, not rings: a FAST list is dense and a one pixel ring
          averages into the photograph as soon as the card scales the plate
          down, which would make the switch invisible. }
        Pen.Disc(Keys[I].X, Keys[I].Y, 2.6, CvAccentLime);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

procedure TCV608Page.Build;
var
  Lena, Src: TMRaster;
  Plane: TRasterPlane8;
  Harris, MinEigen: TCVTOOLFloatMap;
  GfttHarris, GfttEigen: TCVTOOLCornerArray;
  FastNms, FastRaw, Fast58: TCVTOOLKeyPointArray;
  Perf: TCvPerfLog;
begin
  Lena := nil;
  Src := nil;
  Plane := nil;
  Harris := nil;
  MinEigen := nil;
  Perf := TCvPerfLog.Create;
  try
    Lena := CvLoadImage('cvtool_lena.png');
    Plane := TRasterPlane8.Create;
    Plane.BuildFromRaster(Lena, gmLuma);

    AddCard('Grey source',
      'cvtool_lena.png through gmLuma. All five detectors read this plane, so the only difference between the cards is the detector.',
      IntToStr(Plane.Width) + ' x ' + IntToStr(Plane.Height), Plane.ToRaster, CvAccent);

    Perf.Start;
    Harris := HarrisResponsePlane(Plane, FBlock, 3, FHarrisK, bmReflect101);
    Perf.Stop('harris-response', 'block ' + IntToStr(FBlock) + ' k ' + CvFmtFloat(FHarrisK, 3));
    AddCard('Harris response',
      'Trace minus k times determinant over a 3x3 window, normalised and heavily lifted for display. Bright means corner like.',
      CvFmtMS(Perf.Item(0).Milliseconds), ResponseCard(Harris), CvAccentCyan);
    AddCardParam(CardCount - 1, 'BLOCK', IntToStr(FBlock));
    AddCardParam(CardCount - 1, 'K', CvFmtFloat(FHarrisK, 3));

    Perf.Start;
    MinEigen := MinEigenValPlane(Plane, FBlock, 3, bmReflect101);
    Perf.Stop('mineigen-response', 'block ' + IntToStr(FBlock));
    AddCard('Min eigenvalue',
      'The smaller eigenvalue of the structure tensor, the measure goodFeaturesToTrack uses by default. It rejects edges harder than Harris.',
      CvFmtMS(Perf.Item(1).Milliseconds), ResponseCard(MinEigen), CvAccentCyan);
    AddCardParam(CardCount - 1, 'BLOCK', IntToStr(FBlock));

    Perf.Start;
    GfttHarris := GoodFeaturesToTrackPlane(Plane, FMaxCorners, FQuality, FMinDist, FBlock, 3, True, FHarrisK, bmReflect101);
    Perf.Stop('gftt-harris', IntToStr(Length(GfttHarris)) + ' corners');
    AddCard('Good features / Harris',
      'GoodFeaturesToTrackPlane with UseHarris: response threshold at 1 percent of the maximum, then a 6 px minimum distance between picks.',
      IntToStr(Length(GfttHarris)) + ' corners', CornerOverlay(Lena, GfttHarris), CvAccentGreen);
    AddCardParam(CardCount - 1, 'MAX', IntToStr(FMaxCorners));
    AddCardParam(CardCount - 1, 'QUALITY', CvFmtFloat(FQuality, 3));
    AddCardParam(CardCount - 1, 'MINDIST', IntToStr(FMinDist));

    Perf.Start;
    GfttEigen := GoodFeaturesToTrackPlane(Plane, FMaxCorners, FQuality, FMinDist, FBlock, 3, False, FHarrisK, bmReflect101);
    Perf.Stop('gftt-eigen', IntToStr(Length(GfttEigen)) + ' corners');
    AddCard('Good features / minEigen',
      'Same call with UseHarris=False. The two lists overlap on the strong corners and differ on the marginal ones, which is expected.',
      IntToStr(Length(GfttEigen)) + ' corners', CornerOverlay(Lena, GfttEigen), CvAccentGreen);
    AddCardParam(CardCount - 1, 'MAX', IntToStr(FMaxCorners));
    AddCardParam(CardCount - 1, 'QUALITY', CvFmtFloat(FQuality, 3));
    AddCardParam(CardCount - 1, 'MINDIST', IntToStr(FMinDist));

    Perf.Start;
    FastNms := FastDetectPlane(Plane, FFastThresh, True, fpFast9_16);
    Perf.Stop('fast-9-16-nms', IntToStr(Length(FastNms)) + ' corners');
    AddCard('FAST 9_16 + NMS',
      'Segment test on a 16 pixel Bresenham circle with threshold 20, non maximum suppression on. One survivor per corner.',
      IntToStr(Length(FastNms)) + ' keys', KeyOverlay(Lena, FastNms), CvAccentViolet);
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FFastThresh));

    Perf.Start;
    FastRaw := FastDetectPlane(Plane, FFastThresh, False, fpFast9_16);
    Perf.Stop('fast-9-16-raw', IntToStr(Length(FastRaw)) + ' corners');
    AddCard('FAST 9_16 no NMS',
      'Same threshold with suppression off: every pixel that passes the test is reported, so a single corner arrives as a cluster.',
      IntToStr(Length(FastRaw)) + ' keys', KeyOverlay(Lena, FastRaw), CvAccentViolet);
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FFastThresh));

    Perf.Start;
    Fast58 := FastDetectPlane(Plane, FFastThresh, True, fpFast5_8);
    Perf.Stop('fast-5-8-nms', IntToStr(Length(Fast58)) + ' corners');
    AddCard('FAST 5_8 + NMS',
      'The cheaper 8 pixel pattern. Fewer candidates and less repeatability, which is the trade the pattern table makes.',
      IntToStr(Length(Fast58)) + ' keys', KeyOverlay(Lena, Fast58), CvAccentRose);
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FFastThresh));

    AddTag('Family');
    AddTag('Corner');
    AddTag('Fast');

    AddMetric('GFTT_HARRIS_COUNT', IntToStr(Length(GfttHarris)));
    if Length(GfttHarris) > 0 then
        AddMetric('GFTT_FIRST_XY', CvFmtFloat(GfttHarris[0].X, 1) + ' ' + CvFmtFloat(GfttHarris[0].Y, 1))
    else
        AddMetric('GFTT_FIRST_XY', 'none');
    if Length(FastNms) > 0 then
        AddMetric('FAST_FIRST_XY', CvFmtFloat(FastNms[0].X, 1) + ' ' + CvFmtFloat(FastNms[0].Y, 1))
    else
        AddMetric('FAST_FIRST_XY', 'none');
    AddMetric('GFTT_EIGEN_COUNT', IntToStr(Length(GfttEigen)));
    AddMetric('FAST_NMS_COUNT', IntToStr(Length(FastNms)));
    AddMetric('FAST_RAW_COUNT', IntToStr(Length(FastRaw)));
    AddMetric('FAST_5_8_COUNT', IntToStr(Length(Fast58)));
    AddMetric('FAST_NMS_RATIO', CvFmtFloat(Length(FastNms) * 100 / Max(1, Length(FastRaw)), 1));
    AddMetric('HARRIS_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('MINEIGEN_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('GFTT_HARRIS_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('GFTT_EIGEN_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('FAST_NMS_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('FAST_RAW_MS', CvFmtFloat(Perf.Item(5).Milliseconds, 1));
    AddMetric('FAST_5_8_MS', CvFmtFloat(Perf.Item(6).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Response cards are normalised against their own maximum and gamma lifted; the raw field is float, the values are not shown as grey levels.');
    AddNote('GoodFeaturesToTrackPlane takes MaxCorners 0 for unlimited and QualityLevel relative to the best response, as upstream does.');
    AddNote('GoodFeaturesToTrack corners are drawn as rings, FAST keys as small discs: dense lists only survive the card downscale as filled marks.');
  finally
    if MinEigen <> nil then DisposeObject(MinEigen);
    if Harris <> nil then DisposeObject(Harris);
    if Plane <> nil then DisposeObject(Plane);
    if Src <> nil then DisposeObject(Src);
    if Lena <> nil then DisposeObject(Lena);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV608Page.Create;
end;

end.
