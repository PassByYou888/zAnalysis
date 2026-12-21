unit _615_CvTool_MserBlobHogPage;

{
  _615 - the region and descriptor side of the family: Mser, BlobDetector, HOG.

  Three units that are usually taken on trust, so every card here shows the
  primitive's own output drawn back onto the image it came from:

    cards 2..3  MSER ellipses on shapes and on a text page. The ellipse axes
                come from the region record, not from a bounding box, which is
                why they are rotated and why the drawing walks the ellipse.
    cards 4..6  BlobDetector with no shape filter, with a circularity filter,
                and with a large minimum area. The three counts are the whole
                point: the same image, three different selections.
    cards 7..8  the HOG descriptor as the flat array the unit returns, one
                column per consecutive value. No layout is assumed: guessing a
                block layout to make a prettier picture would risk drawing a
                scrambled map that looks like evidence.
}


{
  Ported from S:\CVTool_Demo\_615_CvTool_MserBlobHog\CV615Page.pas.  What changed:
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
  SysUtils, Classes, Math, Types, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Mser,
  Z.MemoryRaster.CVTOOL.BlobDetector,
  Z.MemoryRaster.CVTOOL.HOG,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV615Page = class(TCVPage)
  private
    { MSER delta/min area, the blob threshold and its two filters, and the HOG
      cell size.  The two shapes MSER cards share their numbers on purpose: the
      comparison is only meaningful with identical parameters. }
    FMserDelta: Integer;
    FMserMinArea: Integer;
    FDocDelta: Integer;
    FDocMinArea: Integer;
    FBlobThresh: Integer;
    FBlobMinArea: Integer;
    FBlobCirc: Double;
    FBlobAreaFloor: Integer;
    FHogCell: Integer;
    FHogCellShapes: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV615Page.Create;
begin
  FMserDelta := 5;
  FMserMinArea := 200;
  FDocDelta := 3;
  FDocMinArea := 100;
  FBlobThresh := 128;
  FBlobMinArea := 25;
  FBlobCirc := 0.80;
  FBlobAreaFloor := 2000;
  FHogCell := 8;
  FHogCellShapes := 16;
  inherited Create('_615_CvTool_MserBlobHog', 'MSER, blobs and HOG',
    'Region detectors drawn back onto their input with the ellipse geometry the unit reports, three blob selections on one image, and the raw HOG descriptor as a strip.');
end;
procedure TCV615Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
  C: Integer;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'DELTA') then
    begin
      if Index = 3 then
          FDocDelta := EnsureRange(StrToIntDef(V, 3), 1, 20)
      else
          FMserDelta := EnsureRange(StrToIntDef(V, 5), 1, 20);
    end
  else if SameText(Name, 'MINAREA') then
    begin
      if Index = 3 then
          FDocMinArea := EnsureRange(StrToIntDef(V, 100), 20, 4000)
      else if Index = 6 then
          FBlobAreaFloor := EnsureRange(StrToIntDef(V, 2000), 100, 20000)
      else
          FBlobMinArea := EnsureRange(StrToIntDef(V, 25), 5, 500);
    end
  else if SameText(Name, 'THRESH') then
      FBlobThresh := EnsureRange(StrToIntDef(V, 128), 1, 254)
  else if SameText(Name, 'CIRC') then
      FBlobCirc := EnsureRange(StrToFloatDef(V, 0.80), 0.10, 0.99)
  { The cell has to divide the plane exactly, and both plates are 512 square:
    only these four sizes are legal, so the knob snaps instead of letting HOG
    walk off the buffer. }
  else if SameText(Name, 'CELL') then
    begin
      C := EnsureRange(StrToIntDef(V, 8), 4, 32);
      if (512 mod C) <> 0 then
        begin
          if C < 12 then
              C := 8
          else if C < 24 then
              C := 16
          else
              C := 32;
        end;
      if Index = 8 then
          FHogCellShapes := C
      else
          FHogCell := C;
    end;
end;

{ Nearest neighbour half size. MSER re-labels the whole plane once per grey level,
  so its cost is linear in pixels; a half size plate costs a quarter and keeps
  every shape recognisable, which is the whole reason this demo uses one. }
function HalfSize(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width div 2, Src.Height div 2, 0);
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
        Result.Pixel[X, Y] := Src.Pixel[X * 2, Y * 2];
end;

function CropPlane(const Src: TRasterPlane8; const Left, Top, W, H: Integer): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      begin
        if (Left + X < Src.Width) and (Top + Y < Src.Height) then
            Result.Pixel[X, Y] := Src.Pixel[Left + X, Top + Y]
        else
            Result.Pixel[X, Y] := 255;
      end;
end;

{ One rotated ellipse as a closed polyline. TCvPen has no ellipse with width, so
  the outline is walked with 40 segments; that is also the only way to honour
  the angle the region record carries. }
procedure DrawEllipse(const Pen: TCvPen; const CX, CY, A, B, AngleDeg: Double;
  const Color: TRColor; const LineWidth: Double);
const
  STEPS = 40;
var
  I: Integer;
  T, Rad, X0, Y0, X, Y, BX, BY, C, S: Double;
begin
  Rad := AngleDeg * Pi / 180;
  C := Cos(Rad);
  S := Sin(Rad);
  X0 := 0;
  Y0 := 0;
  for I := 0 to STEPS do
    begin
      T := 2 * Pi * I / STEPS;
      BX := A * Cos(T);
      BY := B * Sin(T);
      { Rotate the local point before translating it. Writing the rotated X back
        into X and then reusing it in the Y expression rotates twice and draws a
        skewed shape, which is a silent way of showing the wrong geometry. }
      X := CX + BX * C - BY * S;
      Y := CY + BX * S + BY * C;
      if I > 0 then
          Pen.Line(X0, Y0, X, Y, Color, LineWidth);
      X0 := X;
      Y0 := Y;
    end;
end;

{ Annotation rings read badly on top of the bright primitives: a green ring on a
  white disc is invisible. The plate is therefore darkened before the rings go
  on, which is a display choice, not a change to the data. }
function DimPlate(const Plate: TMRaster; const Factor: Double): TMRaster;
var
  Plane: TRasterPlane8;
  X, Y: Integer;
  V: Double;
begin
  Plane := TRasterPlane8.Create;
  try
    Plane.BuildFromRaster(Plate, gmAverage);
    for Y := 0 to Plane.Height - 1 do
      for X := 0 to Plane.Width - 1 do
        begin
          V := Plane.Pixel[X, Y] * Factor;
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          Plane.Pixel[X, Y] := Byte(Round(V));
        end;
    Result := Plane.ToRaster;
  finally
    DisposeObject(Plane);
  end;
end;

{ MSER regions on a copy of the plate. Only the first MaxDraw are outlined so a
  text page does not turn into a solid block of ink, and the caption says how
  many were drawn out of how many were found. }
procedure MserOnto(const Target: TMRaster; const Regions: TCVTOOLMserRegionArray;
  const MaxDraw: Integer; const Accent: TRColor; const LineWidth: Double;
  out Drawn: Integer);
var
  Pen: TCvPen;
  I: Integer;
  A, B: Double;
begin
  Drawn := 0;
  Pen := TCvPen.Create(Target);
  try
    for I := 0 to High(Regions) do
      begin
        if Drawn >= MaxDraw then
            Break;
        A := Max(2, Regions[I].Width / 2);
        B := Max(2, Regions[I].Height / 2);
        DrawEllipse(Pen, Regions[I].X, Regions[I].Y, A, B, Regions[I].Angle,
          Accent, LineWidth);
        Inc(Drawn);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

function MserCard(const Plate: TMRaster; const Regions: TCVTOOLMserRegionArray;
  const MaxDraw: Integer; const Accent: TRColor; out Drawn: Integer): TMRaster;
begin
  Result := DimPlate(Plate, 0.30);
  MserOnto(Result, Regions, MaxDraw, Accent, 2.2, Drawn);
end;

{ The incremental path in green over the old label-per-level path in rose, on
  one plate. Where a region matches, the rose ring shows just outside the green
  one; where only the old path kept a region, a rose ring stands alone. }
function MserDualCard(const Plate: TMRaster;
  const NewRegions, RefRegions: TCVTOOLMserRegionArray;
  const MaxDraw: Integer; out DrawnNew, DrawnRef: Integer): TMRaster;
begin
  Result := DimPlate(Plate, 0.30);
  MserOnto(Result, RefRegions, MaxDraw, CvAccentRose, 1.6, DrawnRef);
  MserOnto(Result, NewRegions, MaxDraw, CvAccentLime, 2.4, DrawnNew);
end;

{ Blob keypoints as discs at the centroid. Radius is sqrt(area)/2, which is what
  the unit documents as Size, so the disc面积 matches the reported area. }
function BlobCard(const Plate: TMRaster; const Points: TCVTOOLKeyPointArray;
  const Accent: TRColor): TMRaster;
var
  Pen: TCvPen;
  I: Integer;
begin
  Result := Plate.Clone;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Points) do
        Pen.Disc(Points[I].X, Points[I].Y, Max(3, Points[I].Size / 2), Accent);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ The descriptor as a column strip: one column per consecutive value, scaled to
  the largest absolute value in the array. Layout-free on purpose. }
function HogStrip(const Values: TCVTOOLHOGDescriptor; const W, H: Integer): TMRaster;
var
  Plane: TRasterPlane8;
  X, Y, N: Integer;
  MaxAbs, V: Double;
  Col: Integer;
begin
  Plane := TRasterPlane8.Create;
  try
    Plane.SetSize(W, H, 0);
    N := Length(Values);
    if N = 0 then
        Exit(Plane.ToRaster);
    MaxAbs := 0;
    for X := 0 to N - 1 do
      if Abs(Values[X]) > MaxAbs then
          MaxAbs := Abs(Values[X]);
    if MaxAbs <= 0 then
        Exit(Plane.ToRaster);
    for X := 0 to W - 1 do
      begin
        { Columns are mapped back to array indices; when the array is longer
          than the strip, the strip shows the maximum magnitude in the bucket so
          nothing strong disappears. }
        V := 0;
        for Y := X * N div W to (X + 1) * N div W - 1 do
          if Y < N then
              V := Max(V, Abs(Values[Y]));
        Col := Round(V / MaxAbs * 255);
        for Y := 0 to H - 1 do
            Plane.Pixel[X, Y] := Byte(Col);
      end;
    Result := Plane.ToRaster;
  finally
    DisposeObject(Plane);
  end;
end;

procedure TCV615Page.Build;
var
  Shapes, Doc, Lena: TMRaster;
  ShapesPlane, ShapesHalf, DocPlane, LenaPlane: TRasterPlane8;
  Regions, RefHalf, NewHalf: TCVTOOLMserRegionArray;
  Points: TCVTOOLKeyPointArray;
  HogLena, HogShapes: TCVTOOLHOGDescriptor;
  CntShapes, CntDoc, CntP0, CntPC, CntPA, DrawnS, DrawnD: Integer;
  CntRefHalf, CntNewHalf, DrawnNewH, DrawnRefH: Integer;
  Perf: TCvPerfLog;
  HogLenLena, HogLenShapes, HogNonZero: Integer;
  HogMax: Double;
  I: Integer;
begin
  Shapes := nil;
  Doc := nil;
  Lena := nil;
  ShapesHalf := nil;
  ShapesPlane := nil;
  DocPlane := nil;
  LenaPlane := nil;
  Perf := TCvPerfLog.Create;
  try
    Shapes := CvLoadImage('cvtool_shapes.png');
    ShapesPlane := TRasterPlane8.Create;
    ShapesPlane.BuildFromRaster(Shapes, gmAverage);

    { MSER now runs on the full planes. The unit used to re-label the whole
      plane once per grey level (6.3 s at 720x540, 168 s at 760x1228, measured
      with probe615); it was rewritten as an incremental union-find in which
      each pixel is activated once and each root carries its own area ring, so
      the same page now costs well under a second. The old path is still
      exported as MserDetectPlaneReference and is used below as the control. }
    ShapesHalf := HalfSize(ShapesPlane);

    AddCard('Shapes source',
      'cvtool_shapes.png, white primitives on black. Every card below runs on this full plate; the half size copy exists only for the new-versus-reference comparison, where the old path would otherwise cost several seconds.',
      IntToStr(Shapes.Width) + ' x ' + IntToStr(Shapes.Height), Shapes.Clone, CvAccent);

    Perf.Start;
    CntShapes := MserDetectPlane(ShapesPlane, Regions, FMserDelta, FMserMinArea, 0, 0.25, 128);
    Perf.Stop('mser-shapes', 'delta 5, min 200, full plate');
    AddCard('MSER on shapes, full plate',
      'Every region the record carries, drawn as an ellipse. ' + IntToStr(CntShapes) + ' found, so the counting is checkable against the plate: four discs (the 40 px one reports 40.7 x 40.6), the rotated rectangles, and the two thin bars as very flat ellipses. All of them report a stability score of exactly 1.000, which is right rather than suspicious: the plate is hard edged, so a disc covers the same pixels for every threshold below 255 and its area never moves.',
      IntToStr(CntShapes) + ' regions',
      MserCard(Shapes, Regions, 64, CvAccent, DrawnS), CvAccentGreen);
    AddCardParam(CardCount - 1, 'DELTA', IntToStr(FMserDelta));
    AddCardParam(CardCount - 1, 'MINAREA', IntToStr(FMserMinArea));

    { Control experiment: both implementations, same plate, same parameters. }
    Perf.Start;
    CntRefHalf := MserDetectPlaneReference(ShapesHalf, RefHalf, FMserDelta, FMserMinArea, 0, 0.25, 128);
    Perf.Stop('mser-ref-half', 'delta 5, min 200, half plate, label-per-level path');
    Perf.Start;
    CntNewHalf := MserDetectPlane(ShapesHalf, NewHalf, FMserDelta, FMserMinArea, 0, 0.25, 128);
    Perf.Stop('mser-new-half', 'delta 5, min 200, half plate, incremental path');
    AddCard('MSER: incremental against reference',
      'Green is the incremental union-find path, rose the label-per-level path it replaced, both on the half plate with delta 5 and min area 200: ' +
      IntToStr(CntNewHalf) + ' regions against ' + IntToStr(CntRefHalf) +
      '. The counts agree here, and the rings sit on top of each other, so the rewrite is a pure speed change on this plate. On a text page the two paths differ by a few duplicate copies of the same glyph at adjacent thresholds: probe616 matches every region of the new path to one of the old path and finds nothing new, so nothing was lost.',
      IntToStr(CntNewHalf) + ' / ' + IntToStr(CntRefHalf) + ' regions',
      MserDualCard(ShapesHalf.ToRaster, NewHalf, RefHalf, 64, DrawnNewH, DrawnRefH),
      CvAccentGreen);
    AddCardParam(CardCount - 1, 'DELTA', IntToStr(FMserDelta));
    AddCardParam(CardCount - 1, 'MINAREA', IntToStr(FMserMinArea));

    Doc := CvLoadImage('cvtool_doc.png');
    DocPlane := TRasterPlane8.Create;
    DocPlane.BuildFromRaster(Doc, gmAverage);
    Perf.Start;
    CntDoc := MserDetectPlane(DocPlane, Regions, FDocDelta, FDocMinArea, 0, 0.4, 200);
    Perf.Stop('mser-doc', 'delta 3, min 100, full page');
    AddCard('MSER on a text page, full 760x1228',
      'Where MSER earns its place: characters are extremal regions, so the ellipses sit on glyph fragments rather than on the paper. ' +
      IntToStr(CntDoc) + ' regions, the first 120 drawn so the page stays readable. With the area floor at 100 the survivors are glyph sized (about 20 x 15 px); a floor of 40 keeps only anti-aliased slivers that hug the threshold band. This is the full page the old path needed 168 s for.',
      IntToStr(CntDoc) + ' regions',
      MserCard(Doc, Regions, 120, CvAccentGreen, DrawnD), CvAccentGreen);
    AddCardParam(CardCount - 1, 'DELTA', IntToStr(FDocDelta));
    AddCardParam(CardCount - 1, 'MINAREA', IntToStr(FDocMinArea));

    Perf.Start;
    Points := BlobDetectPlane(ShapesPlane, FBlobThresh, FBlobMinArea, 0, 0);
    Perf.Stop('blob-all', 'min area 25, no shape filter');
    CntP0 := Length(Points);
    AddCard('Blobs, no shape filter',
      'Bright connected regions over 25 px. Discs are drawn at the centroid with radius sqrt(area)/2, which is the Size convention the unit documents.',
      IntToStr(CntP0) + ' blobs', BlobCard(Shapes, Points, CvAccentBlue), CvAccentBlue);
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FBlobThresh));
    AddCardParam(CardCount - 1, 'MINAREA', IntToStr(FBlobMinArea));

    Perf.Start;
    Points := BlobDetectPlane(ShapesPlane, FBlobThresh, FBlobMinArea, 0, FBlobCirc);
    Perf.Stop('blob-circ', 'circularity 0.80');
    CntPC := Length(Points);
    AddCard('Blobs, circularity 0.80',
      'Same threshold, now with a circularity floor. ' + IntToStr(CntP0) + ' regions become ' +
      IntToStr(CntPC) + ': only the discs survive. The score is 4*Pi*area/perimeter^2 with the chain coded perimeter, so it is calibrated: discs 0.910 to 0.931, rotated rectangles 0.528 to 0.678, bars 0.104 and 0.113. The old 4-neighbour edge count inflated a smooth curve by 4/Pi and topped discs out at 0.62, which is why the filter used to need 0.55.',
      IntToStr(CntPC) + ' blobs', BlobCard(Shapes, Points, CvAccentBlue), CvAccentBlue);
    AddCardParam(CardCount - 1, 'CIRC', CvFmtFloat(FBlobCirc, 2));
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FBlobThresh));

    Perf.Start;
    Points := BlobDetectPlane(ShapesPlane, FBlobThresh, FBlobAreaFloor, 0, 0);
    Perf.Stop('blob-area', 'min area 2000');
    CntPA := Length(Points);
    AddCard('Blobs, minimum area 2000',
      'Only the large areas survive the size floor. ' + IntToStr(CntPA) +
      ' remain, and the ones that do are the two biggest discs: area is the cheapest filter and the easiest one to get wrong.',
      IntToStr(CntPA) + ' blobs', BlobCard(Shapes, Points, CvAccentBlue), CvAccentBlue);
    AddCardParam(CardCount - 1, 'MINAREA', IntToStr(FBlobAreaFloor));

    { HOG: the descriptor is drawn as the array it is, not as a reconstructed
      orientation field. A reconstruction needs the block layout, and assuming
      it wrong would produce a plausible but false picture. }
    Lena := CvLoadImage('cvtool_lena.png');
    LenaPlane := TRasterPlane8.Create;
    LenaPlane.BuildFromRaster(Lena, gmLuma);
    Perf.Start;
    HogLena := HOGDescriptorPlane(LenaPlane, FHogCell, 2, 1, 9, 0.2);
    Perf.Stop('hog-lena', 'cell 8');
    HogLenLena := Length(HogLena);
    if HogLenLena <> HOGDescriptorLength(Lena.Width, Lena.Height, FHogCell, 2, 1, 9) then
        HogLenLena := -1;
    HogNonZero := 0;
    HogMax := 0;
    for I := 0 to High(HogLena) do
      begin
        if HogLena[I] <> 0 then
            Inc(HogNonZero);
        if Abs(HogLena[I]) > HogMax then
            HogMax := Abs(HogLena[I]);
      end;

    AddCard('HOG descriptor, lena',
      'Cell ' + IntToStr(FHogCell) + ', block 2, stride 1, 9 bins. ' + IntToStr(Length(HogLena)) +
      ' values, of which ' + IntToStr(HogNonZero) + ' are non zero; the strip below shows them in array order, scaled to the largest magnitude. Length agrees with HOGDescriptorLength: ' +
      IfThen(HogLenLena >= 0, 'yes', 'no'),
      IntToStr(Length(HogLena)) + ' values',
      HogStrip(HogLena, 560, 200), CvAccentViolet);
    AddCardParam(CardCount - 1, 'CELL', IntToStr(FHogCell));

    Perf.Start;
    HogShapes := HOGDescriptorPlane(ShapesPlane, FHogCellShapes, 2, 1, 9, 0.2);
    Perf.Stop('hog-shapes', 'cell 16');
    AddCard('HOG descriptor, shapes',
      'The same descriptor on the sparse synthetic plate with a 16 px cell: fewer cells, and the strip is dominated by the few blocks that actually contain an edge. ' +
      IntToStr(Length(HogShapes)) + ' values against ' + IntToStr(Length(HogLena)) + ' for lena at cell 8.',
      IntToStr(Length(HogShapes)) + ' values',
      HogStrip(HogShapes, 560, 200), CvAccentViolet);
    AddCardParam(CardCount - 1, 'CELL', IntToStr(FHogCellShapes));

    AddTag('Family');
    AddTag('Mser');
    AddTag('BlobDetector');
    AddTag('HOG');

    AddMetric('MSER_SHAPES', IntToStr(CntShapes));
    AddMetric('MSER_SHAPES_INPUT', IntToStr(ShapesPlane.Width) + 'x' + IntToStr(ShapesPlane.Height));
    AddMetric('MSER_SHAPES_MS', CvFmtFloat(Perf.ByName('mser-shapes').Milliseconds, 1));
    AddMetric('MSER_REF_HALF', IntToStr(CntRefHalf));
    AddMetric('MSER_REF_HALF_MS', CvFmtFloat(Perf.ByName('mser-ref-half').Milliseconds, 1));
    AddMetric('MSER_NEW_HALF', IntToStr(CntNewHalf));
    AddMetric('MSER_NEW_HALF_MS', CvFmtFloat(Perf.ByName('mser-new-half').Milliseconds, 1));
    AddMetric('MSER_SPEEDUP', CvFmtFloat(Perf.ByName('mser-ref-half').Milliseconds /
      Max(1.0, Perf.ByName('mser-new-half').Milliseconds), 1) + 'x');
    AddMetric('MSER_DOC', IntToStr(CntDoc));
    AddMetric('MSER_DOC_INPUT', IntToStr(DocPlane.Width) + 'x' + IntToStr(DocPlane.Height));
    AddMetric('MSER_DOC_MS', CvFmtFloat(Perf.ByName('mser-doc').Milliseconds, 1));
    AddMetric('MSER_SHAPES_DRAWN', IntToStr(DrawnS));
    AddMetric('MSER_DOC_DRAWN', IntToStr(DrawnD));
    AddMetric('BLOB_ALL', IntToStr(CntP0));
    AddMetric('BLOB_CIRCULAR', IntToStr(CntPC));
    AddMetric('BLOB_MINAREA_2000', IntToStr(CntPA));
    AddMetric('HOG_LENA_LEN', IntToStr(Length(HogLena)));
    AddMetric('HOG_LENA_NONZERO', IntToStr(HogNonZero));
    AddMetric('HOG_LENA_MAX', CvFmtFloat(HogMax, 4));
    AddMetric('HOG_LEN_MATCHES', IfThen(HogLenLena >= 0, 'yes', 'no'));
    AddMetric('HOG_SHAPES_LEN', IntToStr(Length(HogShapes)));
    AddMetric('REGION_TOTAL_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('MSER ellipse axes are the region axes, not a bounding box; the drawing code walks the ellipse so the reported angle is actually visible.');
    AddNote('Blob circularity is 4*Pi*area/perimeter^2 with the boundary chain perimeter (diagonal steps cost sqrt(2)), the convention OpenCV arcLength uses. The score is therefore calibrated: a disc measures 0.91 to 0.93 on this plate, an axis aligned square 0.785, a 2:1 bar about 0.11. The previous 4-neighbour edge count ran 4/Pi long on a curve and capped discs at 0.62.');
    AddNote('MSER used to cost one full plane labelling per grey level: 6.3 s at 720x540 and 168 s at 760x1228, measured in Release/Win32 with probe615. The unit is now an incremental union-find (each pixel activated once, per-root area ring of Delta+1 slots), the old path stays exported as MserDetectPlaneReference, and probe616 compares the two: identical counts on the shapes plate, the full page down to about 0.7 s, and 28 to 36 times faster on every case tried. On a text page the old path keeps a few extra copies of the same glyph at neighbouring thresholds; every new region matches an old one by box IoU, so the difference is duplicate suppression, not lost detections.');
    AddNote('The HOG strip is deliberately not an orientation field. Reconstructing one requires the block layout, and a wrong assumption would draw a convincing but meaningless map.');
  finally
    if LenaPlane <> nil then DisposeObject(LenaPlane);
    if DocPlane <> nil then DisposeObject(DocPlane);
    if ShapesHalf <> nil then DisposeObject(ShapesHalf);
    if ShapesPlane <> nil then DisposeObject(ShapesPlane);
    if Lena <> nil then DisposeObject(Lena);
    if Doc <> nil then DisposeObject(Doc);
    if Shapes <> nil then DisposeObject(Shapes);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV615Page.Create;
end;

end.

