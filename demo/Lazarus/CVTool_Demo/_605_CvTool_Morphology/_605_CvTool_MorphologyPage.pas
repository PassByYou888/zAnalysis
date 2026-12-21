unit _605_CvTool_MorphologyPage;

{
  _605 - the seven morphologyEx operators plus the two structural shapes.

  Cards 1..7 run on the synthetic shapes plate, thresholded to a binary mask, so
  every operator shows its geometric meaning on shapes whose ground truth is
  known: circles stay circles, the two thin bars are exactly what an opening
  removes, and the triangle corners are what a 3x3 square kernel shaves off.

  Card 7 switches to the colour sample and runs tophat on it: bright specular
  detail smaller than the element is what a top hat isolates.  Card 8 runs the
  dual operator, blackhat, on the document scan, where dark ink on a paper
  gradient is the same situation seen upside down.

  Ported from S:\CVTool_Demo\_605_CvTool_Morphology\CV605Page.pas.  What changed:
    * the unit name carries the demo prefix;
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone, the page only needs {$MODE DELPHI}.
  Element sizes, iterations, border modes, captions and metrics are unchanged.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Morph,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV605Page = class(TCVPage)
  private
    { Element geometry lives in fields, not in literals, so the knob strip under
      each card can rebuild the page with a different structuring element. }
    FMorphK: Integer;
    FMorphIter: Integer;
    FEllipseK: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV605Page.Create;
begin
  inherited Create('_605_CvTool_Morphology', 'Morphology operators',
    'Erode, dilate, open, close and gradient on a known shapes plate, then tophat and blackhat on two grey plates.');
  FMorphK := 5;
  FMorphIter := 1;
  FEllipseK := 21;
end;

{ Both knobs are odd-only: an even element has no centre cell, so anchor -1 would
  mean nothing.  Clamp first, then round to the next odd value. }
procedure TCV605Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
  K: Integer;
begin
  V := CardParamByName(Index, Name);
  if Index in [1..5] then
    begin
      if SameText(Name, 'KSIZE') then
        begin
          K := EnsureRange(StrToIntDef(V, 5), 3, 15);
          if (K mod 2) = 0 then
              Inc(K);
          FMorphK := K;
        end
      else if SameText(Name, 'ITER') then
          FMorphIter := EnsureRange(StrToIntDef(V, 1), 1, 5);
    end
  else if Index in [6..7] then
    begin
      if SameText(Name, 'ELLIPSE') then
        begin
          K := EnsureRange(StrToIntDef(V, 21), 3, 41);
          if (K mod 2) = 0 then
              Inc(K);
          FEllipseK := K;
        end;
    end;
end;

{ Counts non zero bytes, the metric every binary card reports. }
function CountSetPixels(const Plane: TRasterPlane8): Integer;
var
  I: Integer;
  P: PByte;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  P := Plane.Bits;
  for I := 0 to Plane.PixelCount - 1 do
    if PByteArray(P)^[I] <> 0 then
        Inc(Result);
end;

{ Contrast stretch for display only.  A tophat keeps a small fraction of the
  dynamic range, so showing the raw plane looks black even when the operator
  worked; the caption says the card is stretched so nobody reads it as data. }
function StretchCard(const Plane: TRasterPlane8): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y, Lo, Hi, V: Integer;
  P: PByte;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(Plane.Width, Plane.Height, 0);
    Lo := 255;
    Hi := 0;
    P := Plane.Bits;
    for X := 0 to Plane.PixelCount - 1 do
    begin
      V := PByteArray(P)^[X];
      if V < Lo then
          Lo := V;
      if V > Hi then
          Hi := V;
    end;
    if Hi <= Lo then
        Exit(Dst.ToRaster);
    for Y := 0 to Plane.Height - 1 do
      for X := 0 to Plane.Width - 1 do
        Dst.Pixel[X, Y] := Byte(Round((Plane.Pixel[X, Y] - Lo) * 255 / (Hi - Lo)));
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

{ Mean grey value of a plane, used to report the energy a tophat kept. }
function PlaneMean(const Plane: TRasterPlane8): Double;
var
  I: Integer;
  P: PByte;
  Sum: Int64;
begin
  Result := 0;
  if (Plane = nil) or Plane.IsEmpty then
      Exit;
  P := Plane.Bits;
  Sum := 0;
  for I := 0 to Plane.PixelCount - 1 do
      Inc(Sum, PByteArray(P)^[I]);
  Result := Sum / Plane.PixelCount;
end;

procedure TCV605Page.Build;
var
  Shapes: TMRaster;
  Doc: TMRaster;
  Lena: TMRaster;
  DocGray, LenaGray: TRasterPlane8;
  Bin, Ero, Dil, Opn, Cls, Grad: TRasterPlane8;
  TophatLena, BlackhatDoc: TRasterPlane8;
  Rect5: TCVTOOLStructElement;
  KS: string;
  Perf: TCvPerfLog;
begin
  Shapes := nil;
  Doc := nil;
  Lena := nil;
  DocGray := nil;
  LenaGray := nil;
  Bin := nil;
  Ero := nil;
  Dil := nil;
  Opn := nil;
  Cls := nil;
  Grad := nil;
  TophatLena := nil;
  BlackhatDoc := nil;
  Perf := TCvPerfLog.Create;
  try
    Shapes := CvLoadImage('cvtool_shapes.png');
    Bin := TRasterPlane8.Create;
    Bin.BuildFromRaster(Shapes, gmAverage);
    { A square element is the reference element: it is the cheapest to reason
      about and it matches the kernel most callers reach for by accident. }
    Rect5 := StructElementRect(FMorphK, FMorphK, -1, -1);
    KS := IntToStr(FMorphK) + 'x' + IntToStr(FMorphK);

    AddCard('Binary source',
      'cvtool_shapes.png thresholded at 128. Four circles, two rotated rectangles, a triangle and two thin bars, all pure 0/255.',
      IntToStr(CountSetPixels(Bin)) + ' px set', Bin.ToRaster, CvAccent, True);

    Perf.Start;
    Ero := ErodePlane(Bin, Rect5, FMorphIter, bmConstant);
    Perf.Stop('erode-' + KS, '');
    AddCard('Erode ' + KS,
      'Every set pixel must have all ' + IntToStr(FMorphK * FMorphK) + ' neighbours set, so shapes shrink by ' +
      IntToStr(FMorphK div 2) + ' pixels per side and thin bars disappear.',
      IntToStr(CountSetPixels(Ero)) + ' px left', Ero.ToRaster, CvAccentCyan, True);
    AddCardParam(CardCount - 1, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(CardCount - 1, 'ITER', IntToStr(FMorphIter));

    Perf.Start;
    Dil := DilatePlane(Bin, Rect5, FMorphIter, bmConstant);
    Perf.Stop('dilate-' + KS, '');
    AddCard('Dilate ' + KS,
      'The dual of card 2: shapes grow by ' + IntToStr(FMorphK div 2) +
      ' pixels per side and the two close circles start to merge.',
      IntToStr(CountSetPixels(Dil)) + ' px set', Dil.ToRaster, CvAccentCyan, True);
    AddCardParam(CardCount - 1, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(CardCount - 1, 'ITER', IntToStr(FMorphIter));

    Perf.Start;
    Opn := MorphologyExPlane(Bin, moOpen, Rect5, FMorphIter, bmConstant);
    Perf.Stop('open-' + KS, '');
    AddCard('Open ' + KS,
      'Erode then dilate: the thin bars are gone, the circles are the same size as in the source. This is the despeckle operator.',
      IntToStr(CountSetPixels(Opn)) + ' px left', Opn.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(CardCount - 1, 'ITER', IntToStr(FMorphIter));

    Perf.Start;
    Cls := MorphologyExPlane(Bin, moClose, Rect5, FMorphIter, bmConstant);
    Perf.Stop('close-' + KS, '');
    AddCard('Close ' + KS,
      'Dilate then erode: gaps narrower than the element are welded shut, and the outer outline returns to where it started.',
      IntToStr(CountSetPixels(Cls)) + ' px set', Cls.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(CardCount - 1, 'ITER', IntToStr(FMorphIter));

    Perf.Start;
    Grad := MorphologyExPlane(Bin, moGradient, Rect5, FMorphIter, bmConstant);
    Perf.Stop('gradient-' + KS, '');
    AddCard('Morph gradient',
      'Dilate minus erode: a ' + IntToStr(FMorphK - 1) + ' pixel wide outline, which is the cheapest boundary extractor available without Canny.',
      IntToStr(CountSetPixels(Grad)) + ' px', Grad.ToRaster, CvAccentRose, True);
    AddCardParam(CardCount - 1, 'KSIZE', IntToStr(FMorphK));
    AddCardParam(CardCount - 1, 'ITER', IntToStr(FMorphIter));

    { The grey branch.  White tophat and black tophat are duals, so each gets the
      plate whose polar opposite it is meant for: bright specular detail on the
      colour sample, dark ink on the scanned page.  Both use the same 21x21
      ellipse, which is why the two cards can be compared directly. }
    Lena := CvLoadImage('cvtool_lena.png');
    { A 21x21 grey ellipse costs 3.4 s on 512x512 and 12 s on the 720x1000 page,
      which turns every knob click into a freeze.  Morphology is scale invariant
      and the card shows 288 px, so both grey plates are shrunk first; the two
      timings in METRICS therefore describe the shrunk work. }
    Lena.Zoom(320, 320);
    LenaGray := TRasterPlane8.Create;
    LenaGray.BuildFromRaster(Lena, gmLuma);
    Perf.Start;
    TophatLena := MorphologyExPlane(LenaGray, moTophat, StructElementEllipse(FEllipseK, FEllipseK, -1, -1), 1, bmConstant);
    Perf.Stop('tophat-ellipse' + IntToStr(FEllipseK), 'grey plane in');
    AddCard('Tophat ellipse ' + IntToStr(FEllipseK),
      'Source minus its opening: bright detail smaller than the ' + IntToStr(FEllipseK) + 'x' + IntToStr(FEllipseK) + ' ellipse survives, the broad shading is removed. Contrast is stretched for display only.',
      'display stretched', StretchCard(TophatLena), CvAccentViolet);
    AddCardParam(CardCount - 1, 'ELLIPSE', IntToStr(FEllipseK));

    Doc := CvLoadImage('cvtool_doc.png');
    Doc.Zoom(300, Round(300 * Doc.Height / Doc.Width));
    DocGray := TRasterPlane8.Create;
    DocGray.BuildFromRaster(Doc, gmLuma);
    Perf.Start;
    BlackhatDoc := MorphologyExPlane(DocGray, moBlackhat, StructElementEllipse(FEllipseK, FEllipseK, -1, -1), 1, bmConstant);
    Perf.Stop('blackhat-ellipse' + IntToStr(FEllipseK), 'grey plane in');
    AddCard('Blackhat ellipse ' + IntToStr(FEllipseK),
      'Closing minus source on the scanned page: dark ink on bright paper becomes bright, so the strokes are isolated without inverting the plate first. Contrast is stretched for display only.',
      'display stretched', StretchCard(BlackhatDoc), CvAccentViolet);
    AddCardParam(CardCount - 1, 'ELLIPSE', IntToStr(FEllipseK));

    AddTag('Family');
    AddTag('Morph');

    AddMetric('SOURCE_PX', IntToStr(CountSetPixels(Bin)));
    AddMetric('ERODE_PX', IntToStr(CountSetPixels(Ero)));
    AddMetric('DILATE_PX', IntToStr(CountSetPixels(Dil)));
    AddMetric('OPEN_PX', IntToStr(CountSetPixels(Opn)));
    AddMetric('CLOSE_PX', IntToStr(CountSetPixels(Cls)));
    AddMetric('GRADIENT_PX', IntToStr(CountSetPixels(Grad)));
    AddMetric('TOPHAT_ELLIPSE_MEAN', CvFmtFloat(PlaneMean(TophatLena), 2));
    AddMetric('ERODE_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('DILATE_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('OPEN_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('CLOSE_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('GRADIENT_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('TOPHAT_ELLIPSE_MS', CvFmtFloat(Perf.Item(5).Milliseconds, 1));
    AddMetric('BLACKHAT_ELLIPSE_MS', CvFmtFloat(Perf.Item(6).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Elements come from StructElementRect / StructElementCross / StructElementEllipse; anchor -1 selects the centre cell, as upstream does.');
    AddNote('Erode and dilate default to bmConstant, upstream morphologyDefaultBorderValue: taps outside the image do not vote.');
    AddNote('The binary cards are 0/255 planes scaled with nearest neighbour; the two grey cards keep bilinear scaling.');
  finally
    if BlackhatDoc <> nil then DisposeObject(BlackhatDoc);
    if TophatLena <> nil then DisposeObject(TophatLena);
    if LenaGray <> nil then DisposeObject(LenaGray);
    if Grad <> nil then DisposeObject(Grad);
    if Cls <> nil then DisposeObject(Cls);
    if Opn <> nil then DisposeObject(Opn);
    if Dil <> nil then DisposeObject(Dil);
    if Ero <> nil then DisposeObject(Ero);
    if Bin <> nil then DisposeObject(Bin);
    if DocGray <> nil then DisposeObject(DocGray);
    if Doc <> nil then DisposeObject(Doc);
    if Lena <> nil then DisposeObject(Lena);
    if Shapes <> nil then DisposeObject(Shapes);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV605Page.Create;
end;

end.
