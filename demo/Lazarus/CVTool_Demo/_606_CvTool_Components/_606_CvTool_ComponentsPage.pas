unit _606_CvTool_ComponentsPage;

{
  _606 - connected components, component statistics, distance transform and
  spatial moments.

  The shapes plate is the right input here because its ground truth is known:
  four circles, two rotated rectangles, a triangle and two thin bars, drawn so
  the pairs are unambiguous but not touching.  That makes it possible to read a
  labelling result instead of merely looking at colours:

    card 2  4 connected labelling, where a diagonal contact splits a shape
    card 3  8 connected labelling on the same mask
    card 4  area histogram, built here from the Stat() rows
    card 5  mask of the largest component, i.e. ComponentMask on the winning
            index, which is the usual "keep the biggest blob" step
    card 6  L2 distance transform, normalised into a grey raster
    card 7  L1 distance transform, so the metric change shows up as diamonds
    card 8  centroid and orientation from PlaneMoments, drawn back onto the
            component mask so the reader can check them by eye
}


{
  Ported from S:\CVTool_Demo\_606_CvTool_Components\CV606Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.ConnectedComponents,
  Z.MemoryRaster.CVTOOL.DistanceTransform,
  Z.MemoryRaster.CVTOOL.Moments,
  Z.MemoryRaster.CVTOOL.Threshold,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV606Page = class(TCVPage)
  private
    { The chamfer mask is the only tunable in a distance transform: mask 3 is
      exact along the axes only, mask 5 already approximates the diagonal. }
    FDtL2Mask: Integer;
    FDtL1Mask: Integer;
    { Foreground threshold for the plate, and the multiplier on the drawn major
      axis, which is otherwise a fixed two sigma and invisible to the reader. }
    FThr: Integer;
    FAxisScale: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV606Page.Create;
begin
  inherited Create('_606_CvTool_Components', 'Components and moments',
    'Labelling at two connectivities, component statistics, largest blob mask, distance transforms and moments.');
  FDtL2Mask := 5;
  FDtL1Mask := 3;
  FThr := 128;
  FAxisScale := 1.0;
end;

procedure TCV606Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
  K: Integer;
begin
  V := CardParamByName(Index, Name);
  { The transform itself only accepts 3 or 5; anything else raises, so the knob
    snaps instead of throwing away the rebuild. }
  if SameText(Name, 'MASK') then
    begin
      if StrToIntDef(V, 5) = 3 then
          K := 3
      else
          K := 5;
      if Index = 5 then
          FDtL2Mask := K
      else if Index = 6 then
          FDtL1Mask := K;
    end
  else if SameText(Name, 'THR') then
      FThr := EnsureRange(StrToIntDef(V, 128), 1, 254)
  else if SameText(Name, 'AXSCALE') then
      FAxisScale := EnsureRange(StrToFloatDef(V, 1.0), 0.25, 3.0);
end;

{ Sets one pixel with a bounds guard, the primitive every overlay here uses. }
procedure PutPixel(const Plane: TRasterPlane8; const X, Y: Integer; const Value: Byte);
begin
  if (X >= 0) and (X < Plane.Width) and (Y >= 0) and (Y < Plane.Height) then
      Plane.Pixel[X, Y] := Value;
end;

{ Bresenham line into a plane.  Drawn here instead of through the drawing
  engine because the coordinate space is the pixel grid of the plane: a centroid
  must land on the very pixel the moment maths reports, not on a scaled screen
  coordinate that happens to look right. }
procedure DrawLinePlane(const Plane: TRasterPlane8;
  X0, Y0, X1, Y1: Integer; const Value: Byte);
var
  Dx, Dy, Sx, Sy, Err, E2: Integer;
begin
  Dx := Abs(X1 - X0);
  Dy := -Abs(Y1 - Y0);
  if X0 < X1 then
      Sx := 1
  else
      Sx := -1;
  if Y0 < Y1 then
      Sy := 1
  else
      Sy := -1;
  Err := Dx + Dy;
  while True do
  begin
    PutPixel(Plane, X0, Y0, Value);
    if (X0 = X1) and (Y0 = Y1) then
        Break;
    E2 := 2 * Err;
    if E2 >= Dy then
      begin
        Inc(Err, Dy);
        Inc(X0, Sx);
      end;
    if E2 <= Dx then
      begin
        Inc(Err, Dx);
        Inc(Y0, Sy);
      end;
  end;
end;

{ Cross marker with five pixel arms. }
procedure DrawCrossPlane(const Plane: TRasterPlane8;
  const X, Y: Integer; const Value: Byte);
begin
  DrawLinePlane(Plane, X - 5, Y, X + 5, Y, Value);
  DrawLinePlane(Plane, X, Y - 5, X, Y + 5, Value);
end;

{ Label raster for a component set: the library paints a deterministic pseudo
  colour per label, which is a debug view rather than a curated palette. }
function LabelsCard(const CC: TCVTOOLConnectedComponents): TMRaster;
begin
  Result := NewRaster;
  DrawComponentLabels(CC, Result);
end;

{ Normalised distance map as a grey raster.  NormalizeDistanceToRaster with a
  max of 0 scales against the largest finite distance in the map. }
function DistanceCard(const Dist: TCVTOOLFloatMap): TMRaster;
begin
  Result := NewRaster;
  NormalizeDistanceToRaster(Dist, Result, 0);
end;

{ Areas sorted descending and drawn as one bar each, largest first.

  A binned histogram was tried first and it collapsed into a single bar: with
  a few thousand tiny fragments and nine real shapes, almost every component
  falls into the first linear bin.  Ranking instead of binning keeps both the
  head and the tail of the distribution readable at card size. }
function SortedAreaCard(const Areas: TCVTOOLIntArray; const W, H: Integer): TMRaster;
var
  Dst: TRasterPlane8;
  Sorted: TCVTOOLIntArray;
  I, J, Tmp, Count, MaxArea, BarW, BarH, X0, Y0: Integer;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(W, H, 26);
    Sorted := Copy(Areas);
    { Insertion sort: the list is a few hundred entries and the demo must not
      depend on anything outside the two units it documents. }
    for I := 1 to High(Sorted) do
      begin
        Tmp := Sorted[I];
        J := I - 1;
        while (J >= 0) and (Sorted[J] < Tmp) do
          begin
            Sorted[J + 1] := Sorted[J];
            Dec(J);
          end;
        Sorted[J + 1] := Tmp;
      end;
    Count := Length(Sorted);
    if Count > 34 then
        Count := 34;
    MaxArea := 1;
    if Count > 0 then
        MaxArea := Sorted[0];
    BarW := W div 40;
    if BarW < 4 then
        BarW := 4;
    for I := 0 to Count - 1 do
      begin
        BarH := Sorted[I] * (H - 40) div MaxArea;
        X0 := 14 + I * BarW;
        for Y0 := H - 20 - BarH to H - 20 do
          DrawLinePlane(Dst, X0, Y0, X0 + BarW - 3, Y0, 205);
      end;
    DrawLinePlane(Dst, 8, H - 20, W - 8, H - 20, 110);
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

{ Crops a window out of a distance map and normalises it against the largest
  distance inside that window.

  Normalising the full map first was measured to be the wrong choice: the
  largest shape owns the global maximum, so its interior saturates to white and
  every other shape turns pale.  Scaling per window keeps the dome or pyramid
  of the shape being examined fully inside the grey range. }
function CroppedDistanceCard(const Dist: TCVTOOLFloatMap;
  const X0, Y0, W, H: Integer): TMRaster;
const
  Infinite = 1.0e20;
var
  Values: array of Double;
  Dst: TRasterPlane8;
  X, Y, Sx, Sy, V, N: Integer;
  MaxV: Double;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(W, H, 0);
    SetLength(Values, W * H);
    MaxV := 0;
    N := 0;
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
        begin
          Sx := X0 + X;
          Sy := Y0 + Y;
          if (Sx >= 0) and (Sx < Dist.Width) and (Sy >= 0) and (Sy < Dist.Height) then
            begin
              { InfiniteDistance marks pixels with no zero pixel at all; they
                carry no gradient and must not drive the normalisation. }
              if Dist.Value[Sx, Sy] < Infinite then
                begin
                  Values[N] := Dist.Value[Sx, Sy];
                  if Values[N] > MaxV then
                      MaxV := Values[N];
                end
              else
                  Values[N] := 0;
            end
          else
              Values[N] := 0;
          Inc(N);
        end;
    if MaxV > 0 then
      for Y := 0 to H - 1 do
        for X := 0 to W - 1 do
          begin
            { Square root gamma: the field is linear in distance, so lifting the
              mid range is what makes the dome and the pyramid readable at card
              size.  The card caption says the display is gamma lifted. }
            V := Round(Sqrt(Values[Y * W + X] / MaxV) * 255);
            if V > 255 then
                V := 255;
            Dst.Pixel[X, Y] := Byte(V);
          end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

procedure TCV606Page.Build;
var
  Shapes: TMRaster;
  Bin, LargestPlane, MomentPlane: TRasterPlane8;
  CC4, CC8: TCVTOOLConnectedComponents;
  LargestMask: TMorphologyBinaryzation;
  Dist2, Dist1: TCVTOOLFloatMap;
  Areas: TCVTOOLIntArray;
  Moments: TCVTOOLMoments;
  Hu: TCVTOOLHuMoments;
  Perf: TCvPerfLog;
  I, LargestIndex, LargestArea, Px, Py: Integer;
  Orient, Angle, Len: Double;
  Count4, Count8: Integer;
begin
  Shapes := nil;
  Bin := nil;
  CC4 := nil;
  CC8 := nil;
  LargestMask := nil;
  LargestPlane := nil;
  MomentPlane := nil;
  Dist2 := nil;
  Dist1 := nil;
  Perf := TCvPerfLog.Create;
  try
    Shapes := CvLoadImage('cvtool_shapes.png');
    Bin := TRasterPlane8.Create;
    ThresholdRasterTo(Shapes, Bin, Byte(FThr), 255, ttBinary, gmAverage);

    AddCard('Binary source',
      'cvtool_shapes.png at threshold ' + IntToStr(FThr) +
      '. Shapes are deliberately separated; the two thin bars are the shapes most ' +
      'likely to break a connectivity test.',
      IntToStr(Bin.Width) + ' x ' + IntToStr(Bin.Height), Bin.ToRaster, CvAccent, True);
    AddCardParam(CardCount - 1, 'THR', IntToStr(FThr));

    Perf.Start;
    CC4 := ConnectedComponentsPlane(Bin, False);
    Perf.Stop('cc-4', '4 connected');
    Count4 := CC4.Count;
    AddCard('4 connected labels',
      'Four connected: a diagonal contact does not join two pixels, so a rotated rectangle can be split by its own stair steps.',
      IntToStr(Count4) + ' labels', LabelsCard(CC4), CvAccentCyan);

    Perf.Start;
    CC8 := ConnectedComponentsPlane(Bin, True);
    Perf.Stop('cc-8', '8 connected');
    Count8 := CC8.Count;
    AddCard('8 connected labels',
      'Eight connected: diagonals count as neighbours, so the plate labels into exactly the shapes that were drawn.',
      IntToStr(Count8) + ' labels', LabelsCard(CC8), CvAccentCyan);

    { Areas of the 4 connected run, so the difference between the two
      connectivities shows up as bars and not only as a label count. }
    SetLength(Areas, Count4);
    for I := 1 to Count4 do
        Areas[I - 1] := CC4.Stat(I).Area;
    AddCard('Area histogram',
      'Areas of the 4 connected components, sorted descending. The nine tall bars are the drawn shapes; everything to their right is staircase fragments.',
      'top ' + IntToStr(Min(34, Count4)) + ' of ' + IntToStr(Count4), SortedAreaCard(Areas, 640, 360), CvAccentRose);

    { Largest component, the standard "keep the biggest blob" reduction. }
    LargestIndex := 1;
    LargestArea := 0;
    if Count8 > 0 then
      for I := 1 to Count8 do
        if CC8.Stat(I).Area > LargestArea then
          begin
            LargestArea := CC8.Stat(I).Area;
            LargestIndex := I;
          end;
    LargestMask := TMorphologyBinaryzation.Create;
    if Count8 > 0 then
        ComponentMask(CC8, LargestIndex, LargestMask);
    LargestPlane := TRasterPlane8.Create;
    LargestPlane.BuildFromBinaryzation(LargestMask);
    AddCard('Largest component',
      'ComponentMask on the winning 8 connected index: this is how a noisy segmentation becomes one object without touching the threshold.',
      'label ' + IntToStr(LargestIndex) + '  ' + IntToStr(LargestArea) + ' px', LargestPlane.ToRaster, CvAccentGreen, True);

    { Distance transforms. Zero pixels are the sources, so the map measures the
      distance to the background and the interior peaks at the inradius. }
    Perf.Start;
    Dist2 := DistanceTransformPlane(Bin, dtL2, FDtL2Mask);
    Perf.Stop('dt-l2', 'mask ' + IntToStr(FDtL2Mask));
    AddCard('Distance L2',
      'Euclidean distance to the nearest background pixel, cropped around the second circle and scaled to its own maximum. The inradius appears as a smooth dome.',
      CvFmtMS(Perf.Item(2).Milliseconds), CroppedDistanceCard(Dist2, 235, 90, 170, 170), CvAccentViolet);
    AddCardParam(CardCount - 1, 'MASK', IntToStr(FDtL2Mask));

    Perf.Start;
    Dist1 := DistanceTransformPlane(Bin, dtL1, FDtL1Mask);
    Perf.Stop('dt-l1', 'mask ' + IntToStr(FDtL1Mask));
    AddCard('Distance L1',
      'The same crop under the city block metric: the dome becomes a four sided pyramid, which is the cheapest visible proof that the metric changed.',
      CvFmtMS(Perf.Item(3).Milliseconds), CroppedDistanceCard(Dist1, 235, 90, 170, 170), CvAccentViolet);
    AddCardParam(CardCount - 1, 'MASK', IntToStr(FDtL1Mask));

    { Moments of the largest component, then the centroid and the major axis
      drawn back into the mask so the numbers can be checked by eye. }
    Moments := PlaneMoments(LargestPlane, True);
    Hu := HuMomentsOf(Moments);
    MomentPlane := TRasterPlane8.Create;
    MomentPlane.Assign(LargestPlane);
    if Moments.M00 > 0 then
      begin
        if (Moments.Mu20 - Moments.Mu02) <> 0 then
            Angle := 0.5 * ArcTan2(2 * Moments.Mu11, Moments.Mu20 - Moments.Mu02)
        else
            Angle := 0;
        Px := Round(Moments.M10 / Moments.M00);
        Py := Round(Moments.M01 / Moments.M00);
        { Second moment along the major direction, i.e. the spread of the blob
          on that axis; doubling the square root gives a visible half axis. }
        Orient := Moments.Mu20 * Cos(Angle) * Cos(Angle)
          + 2 * Moments.Mu11 * Sin(Angle) * Cos(Angle)
          + Moments.Mu02 * Sin(Angle) * Sin(Angle);
        Len := FAxisScale * 2 * Sqrt(Max(Orient / Moments.M00, 0));
        if Len < 8 then
            Len := 8;
        { Drawn in black: the mask under it is white, so a white marker would vanish. }
        DrawCrossPlane(MomentPlane, Px, Py, 0);
        DrawLinePlane(MomentPlane,
          Round(Px - Len * Cos(Angle)), Round(Py - Len * Sin(Angle)),
          Round(Px + Len * Cos(Angle)), Round(Py + Len * Sin(Angle)), 0);
      end
    else
      begin
        Px := 0;
        Py := 0;
      end;
    AddCard('Centroid and axis',
      'M10/M00 and M01/M00 give the centroid, the second central moments give the major axis angle. Both are drawn on the mask they came from, and the bar is scaled by ' +
      CvFmtFloat(FAxisScale, 2) + ' so the axis can be made long enough to read.',
      'cx ' + IntToStr(Px) + '  cy ' + IntToStr(Py), MomentPlane.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'AXSCALE', CvFmtFloat(FAxisScale, 2));

    AddTag('Family');
    AddTag('Components');
    AddTag('Distance');
    AddTag('Moments');

    AddMetric('LABELS_4', IntToStr(Count4));
    AddMetric('LABELS_8', IntToStr(Count8));
    AddMetric('LARGEST_LABEL', IntToStr(LargestIndex));
    AddMetric('LARGEST_AREA', IntToStr(LargestArea));
    AddMetric('M00', CvFmtFloat(Moments.M00, 1));
    if Moments.M00 > 0 then
        AddMetric('CENTROID_X', CvFmtFloat(Moments.M10 / Moments.M00, 2))
    else
        AddMetric('CENTROID_X', '0');
    if Moments.M00 > 0 then
        AddMetric('CENTROID_Y', CvFmtFloat(Moments.M01 / Moments.M00, 2))
    else
        AddMetric('CENTROID_Y', '0');
    AddMetric('HU0', CvFmtFloat(Hu[0], 4));
    AddMetric('HU1', CvFmtFloat(Hu[1], 6));
    AddMetric('CC4_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('CC8_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('DT_L2_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('DT_L1_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Label rasters come from DrawComponentLabels, which paints a deterministic pseudo colour per label; it is a debug view, not a palette.');
    AddNote('DistanceTransformPlane treats zero pixels as sources, so the map is the distance to the background, not to the object interior.');
    AddNote('PlaneMoments with Binary=True counts non zero pixels as one, which is the correct policy for a mask; grey moments would weight edges.');
  finally
    if MomentPlane <> nil then DisposeObject(MomentPlane);
    if Dist1 <> nil then DisposeObject(Dist1);
    if Dist2 <> nil then DisposeObject(Dist2);
    if LargestPlane <> nil then DisposeObject(LargestPlane);
    if LargestMask <> nil then DisposeObject(LargestMask);
    if CC8 <> nil then DisposeObject(CC8);
    if CC4 <> nil then DisposeObject(CC4);
    if Bin <> nil then DisposeObject(Bin);
    if Shapes <> nil then DisposeObject(Shapes);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV606Page.Create;
end;

end.
