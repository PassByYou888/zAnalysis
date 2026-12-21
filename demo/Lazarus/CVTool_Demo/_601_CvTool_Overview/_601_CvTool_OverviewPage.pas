unit _601_CvTool_OverviewPage;

{
  _601 - CVTOOL capability board.

  Ported from S:\CVTool_Demo\_601_CvTool_Overview\CV601Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder _601_CvTool_Overview -> _601_CvTool_OverviewPage.pas);
    * System.* RTL prefixes -> plain FPC units;
    * TCvPen / TCvPerfLog are spelled TCVPen / TCVPerfLog as declared.  Delphi
      did not care about the case difference; spelling it out keeps a reader
      from hunting for a second class.
  Algorithm order, knobs, clamps, captions and metrics are unchanged.

  The front door of the suite: one page that touches five different algorithm
  families (grey ingest, gaussian smoothing, canny edges, ORB features,
  connected components) and prints the ported unit inventory, so a reader sees
  the breadth first and the per-family pages afterwards.

  Detector output is drawn back onto the source raster rather than printed as
  numbers only; that is what proves the returned coordinates are usable.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Gaussian,
  Z.MemoryRaster.CVTOOL.Canny,
  Z.MemoryRaster.CVTOOL.Orb,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV601Page = class(TCVPage)
  private
    { One group of knobs per card that runs an algorithm. }
    FGaussSize: Integer;
    FGaussSigma: Double;
    FALo, FAHi: Integer;
    FMaxFeat, FLevels, FFast: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form; the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

constructor TCV601Page.Create;
begin
  inherited Create('_601_CvTool_Overview', 'CVTOOL capability board',
    'Five algorithm families in one page, plus the inventory of the ported library.');
  FGaussSize := 9;
  FGaussSigma := 2.4;
  FALo := 40;
  FAHi := 110;
  FMaxFeat := 220;
  FLevels := 8;
  FFast := 20;
end;

{ Index names the card, so three different algorithms can each keep their own
  knobs without a page wide parameter strip. }
procedure TCV601Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if Index = 2 then
    begin
      if SameText(Name, 'SIZE') then
        begin
          { A separable Gaussian needs an odd tap count, so an even value is
            pushed to the next odd one.  The original Delphi demo clamped the
            range only, which let a single chip step produce k=10 and the
            library then raised "kernel size must be odd". }
          FGaussSize := EnsureRange(StrToIntDef(V, 9), 3, 21);
          if not Odd(FGaussSize) then
            begin
              if FGaussSize < 21 then
                  Inc(FGaussSize)
              else
                  Dec(FGaussSize);
            end;
        end
      else if SameText(Name, 'SIGMA') then
          FGaussSigma := EnsureRange(StrToFloatDef(V, 2.4), 0.4, 8.0);
    end
  else if Index = 3 then
    begin
      if SameText(Name, 'LO') then
          FALo := EnsureRange(StrToIntDef(V, 40), 1, 250)
      else if SameText(Name, 'HI') then
          FAHi := EnsureRange(StrToIntDef(V, 110), 2, 255);
      if FAHi <= FALo then
          FAHi := FALo + 1;
    end
  else if Index = 4 then
    begin
      if SameText(Name, 'MAXFEAT') then
          FMaxFeat := EnsureRange(StrToIntDef(V, 220), 10, 800)
      else if SameText(Name, 'LEVELS') then
          FLevels := EnsureRange(StrToIntDef(V, 8), 1, 8)
      else if SameText(Name, 'FAST') then
          FFast := EnsureRange(StrToIntDef(V, 20), 1, 120);
    end;
end;

{ Allocates a raster and asks the component unit to paint its deterministic
  pseudo colours into it.  Keeping the allocation here makes the ownership
  obvious: the returned raster belongs to the caller and goes straight into a
  card, which then owns it. }
function ComponentLabelsCard(const CC: TCVTOOLConnectedComponents): TMRaster;
begin
  Result := NewRaster;
  DrawComponentLabels(CC, Result);
end;

{ Counts set pixels of a binary grey plane by scanning the contiguous buffer. }
function CountSetPixels(const Plane: TRasterPlane8): Integer;
var
  I, N: Integer;
  P: PByte;
begin
  Result := 0;
  N := Plane.Width * Plane.Height;
  P := Plane.Bits;
  if (P = nil) or (N <= 0) then
      Exit;
  for I := 0 to N - 1 do
    if PByteArray(P)^[I] <> 0 then
        Inc(Result);
end;

procedure TCV601Page.Build;
var
  Lena, Shapes, KeyCard: TMRaster;
  GrayPlane, BlurPlane, EdgePlane, ShapePlane: TRasterPlane8;
  Edges: TMorphologyBinaryzation;
  CC: TCVTOOLConnectedComponents;
  Keys: TCVTOOLKeyPointArray;
  Pen: TCVPen;
  Perf: TCVPerfLog;
  I, EdgePixels, BigCount, Oc, OctUsed: Integer;
  OcColors: array[0..4] of TRColor;
begin
  Lena := nil;
  Shapes := nil;
  KeyCard := nil;
  GrayPlane := nil;
  BlurPlane := nil;
  EdgePlane := nil;
  ShapePlane := nil;
  Edges := nil;
  CC := nil;
  Pen := nil;
  Perf := TCVPerfLog.Create;
  try
    Perf.Start;
    Lena := CvLoadImage('cvtool_lena.png');
    Perf.Stop('load', IntToStr(Lena.Width) + 'x' + IntToStr(Lena.Height));

    { 1. the input itself, so the reader knows what every later card started
      from.  The card takes a clone because Lena is annotated further down. }
    AddCard('Source raster',
      'Colour input loaded from cvtool_lena.png through the shared asset loader.',
      'RGB 512x512', Lena.Clone, CvAccent);

    { 2. grey ingest. }
    Perf.Start;
    GrayPlane := TRasterPlane8.Create;
    GrayPlane.BuildFromRaster(Lena, gmAverage);
    Perf.Stop('gray', IntToStr(GrayPlane.Width) + 'x' + IntToStr(GrayPlane.Height));
    AddCard('Grey plane',
      'TRasterPlane8.BuildFromRaster with the library mean policy, one contiguous byte per pixel.',
      CvFmtMS(Perf.Item(1).Milliseconds), GrayPlane.ToRaster, CvAccentCyan);

    { 3. gaussian smoothing of that plane. }
    Perf.Start;
    BlurPlane := GaussianBlurPlaneSquare(GrayPlane, FGaussSize, FGaussSigma);
    Perf.Stop('gaussian', 'k=9 sigma=2.4');
    AddCard('Gaussian blur',
      'Integer taps at 1/2^20, separable two pass, reflect-101 border.',
      'k=' + IntToStr(FGaussSize) + '  sigma ' + CvFmtFloat(FGaussSigma, 1), BlurPlane.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'SIZE', IntToStr(FGaussSize));
    AddCardParam(CardCount - 1, 'SIGMA', CvFmtFloat(FGaussSigma, 1));

    { 4. canny on the colour raster; the unit converts to grey internally. }
    Perf.Start;
    Edges := CannyEdgeRaster(Lena, FALo, FAHi, 3, True, gmAverage);
    Perf.Stop('canny', '40 / 110 aperture 3');
    EdgePlane := TRasterPlane8.Create;
    EdgePlane.BuildFromBinaryzation(Edges);
    EdgePixels := CountSetPixels(EdgePlane);
    AddCard('Canny edges',
      'Sobel gradient, non maximum suppression, L2 hysteresis 40 / 110, aperture 3.',
      IntToStr(EdgePixels) + ' px', EdgePlane.ToRaster, CvAccentRose);
    AddCardParam(CardCount - 1, 'LO', IntToStr(FALo));
    AddCardParam(CardCount - 1, 'HI', IntToStr(FAHi));

    { 5. ORB on the grey plane, annotated on a clone of the colour source so the
      drawn circles sit on top of the image the detector actually saw.  The ring
      colour encodes the pyramid octave, which is the cheapest way to show on one
      picture that the detector really ran multi scale. }
    Perf.Start;
    Keys := OrbDetectPlane(GrayPlane, FMaxFeat, 1.2, FLevels, FFast, 31, 31, 0.04);
    { The feature count saturates at MaxFeatures, so the level knob has to be
      evidenced by the octave span instead of the count. }
    OctUsed := 1;
    for I := 0 to High(Keys) do
      if Keys[I].Octave + 1 > OctUsed then
          OctUsed := Keys[I].Octave + 1;
    AddMetric('ORB_OCTAVES', IntToStr(OctUsed));
    Perf.Stop('orb', IntToStr(Length(Keys)) + ' keypoints');
    OcColors[0] := CvAccentViolet;
    OcColors[1] := CvAccentCyan;
    OcColors[2] := CvAccentLime;
    OcColors[3] := CvAccent;
    OcColors[4] := CvAccentBlue;
    KeyCard := Lena.Clone;
    Pen := TCVPen.Create(KeyCard);
    for I := 0 to High(Keys) do
      begin
        Oc := Keys[I].Octave;
        if Oc < 0 then
            Oc := 0;
        Pen.Circle(Keys[I].X, Keys[I].Y, 3.5 + (Oc mod 4) * 1.6,
          OcColors[Oc mod 5], 1.1);
      end;
    Pen.Finish;
    Pen.Free;
    Pen := nil;
    AddCard('ORB keypoints',
      'Oriented FAST plus rBRIEF, 8 levels, Harris ranking; ring colour is the octave.',
      IntToStr(Length(Keys)) + ' keys', KeyCard, CvAccentViolet);
    AddCardParam(CardCount - 1, 'MAXFEAT', IntToStr(FMaxFeat));
    AddCardParam(CardCount - 1, 'LEVELS', IntToStr(FLevels));
    AddCardParam(CardCount - 1, 'FAST', IntToStr(FFast));
    KeyCard := nil;

    { 6. connected components on the synthetic shape set: the labels card is the
      unit's own deterministic pseudo colour output. }
    Perf.Start;
    Shapes := CvLoadImage('cvtool_shapes.png');
    ShapePlane := TRasterPlane8.Create;
    ShapePlane.BuildFromRaster(Shapes, gmAverage);
    CC := ConnectedComponentsPlane(ShapePlane, True);
    Perf.Stop('components', IntToStr(CC.Count) + ' labels');
    BigCount := 0;
    for I := 1 to CC.Count do
      if CC.Stat(I).Area >= 200 then
          Inc(BigCount);
    AddCard('Connected components',
      'Eight connected labelling; each colour is one label, the background stays black.',
      IntToStr(CC.Count) + ' labels',
      ComponentLabelsCard(CC), CvAccentGreen);

    AddTag('Base');
    AddTag('Gaussian');
    AddTag('Canny');
    AddTag('ORB');
    AddTag('Components');

    AddMetric('GREY_PLANE', IntToStr(GrayPlane.Width) + 'x' + IntToStr(GrayPlane.Height));
    AddMetric('CANNY_EDGE_PIXELS', IntToStr(EdgePixels));
    AddMetric('ORB_KEYPOINTS', IntToStr(Length(Keys)));
    AddMetric('COMPONENTS', IntToStr(CC.Count));
    AddMetric('COMPONENTS_GE_200PX', IntToStr(BigCount));
    AddMetric('ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Ported units available in this build: Base, Gaussian, Blur, Bilateral, Threshold, Color, Deriv,');
    AddNote('Canny, Clahe, Morph, ConnectedComponents, DistanceTransform, Moments, BlobDetector, Mser, Corner, Fast,');
    AddNote('Orb, Brisk, Sift, Surf, Hough, TemplateMatch, Resize, Pyr, Remap, Warp, Inpaint, QRCode, Barcode, HOG.');
  finally
    Pen.Free;
    if CC <> nil then DisposeObject(CC);
    if Edges <> nil then DisposeObject(Edges);
    if ShapePlane <> nil then DisposeObject(ShapePlane);
    if EdgePlane <> nil then DisposeObject(EdgePlane);
    if BlurPlane <> nil then DisposeObject(BlurPlane);
    if GrayPlane <> nil then DisposeObject(GrayPlane);
    if Shapes <> nil then DisposeObject(Shapes);
    if KeyCard <> nil then DisposeObject(KeyCard);
    if Lena <> nil then DisposeObject(Lena);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV601Page.Create;
end;

end.
