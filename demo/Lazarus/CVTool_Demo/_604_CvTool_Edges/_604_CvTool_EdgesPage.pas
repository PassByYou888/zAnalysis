unit _604_CvTool_EdgesPage;

{
  _604 - derivative kernels and Canny.

  The page separates the two things people usually mix up:

    cards 2..4  the raw derivative response. |Gx| alone keeps vertical edges,
                |Gy| alone keeps horizontal edges, and the magnitude combines
                both.  Cards 2 and 3 are there to make the separability visible.
    cards 5..7  Canny, i.e. non maximum suppression plus hysteresis.  Two
                threshold pairs and a Scharr/L2 variant, so the effect of the
                arguments is readable from the pictures and from the counts.

  Ported from S:\CVTool_Demo\_604_CvTool_Edges\CV604Page.pas.  What changed:
    * the unit name carries the demo prefix;
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone, the page only needs {$MODE DELPHI}.
  Kernels, apertures, threshold pairs, captions and metrics are unchanged.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Deriv,
  Z.MemoryRaster.CVTOOL.Canny,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV604Page = class(TCVPage)
  private
    { The three Canny pairs are knobs on the cards that draw them. }
    FALo, FAHi: Integer;
    FBLo, FBHi: Integer;
    FCLo, FCHi: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV604Page.Create;
begin
  inherited Create('_604_CvTool_Edges', 'Edge operators',
    'Sobel on both axes, the combined magnitude, then Canny over two threshold pairs and a Scharr variant.');
  FALo := 40; FAHi := 110;
  FBLo := 20; FBHi := 60;
  FCLo := 50; FCHi := 150;
end;

{ LO / HI of cards 5, 6 and 7 land here; the card index says which pair. }
procedure TCV604Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: Integer;
begin
  V := StrToIntDef(CardParamByName(Index, Name), 0);
  if Index = 4 then
    begin
      if SameText(Name, 'LO') then FALo := EnsureRange(V, 1, 250)
      else if SameText(Name, 'HI') then FAHi := EnsureRange(V, 2, 255);
    end
  else if Index = 5 then
    begin
      if SameText(Name, 'LO') then FBLo := EnsureRange(V, 1, 250)
      else if SameText(Name, 'HI') then FBHi := EnsureRange(V, 2, 255);
    end
  else if Index = 6 then
    begin
      if SameText(Name, 'LO') then FCLo := EnsureRange(V, 1, 250)
      else if SameText(Name, 'HI') then FCHi := EnsureRange(V, 2, 255);
    end;
  { The library expects Low < High, so a pair that crossed over is pushed back. }
  if FAHi <= FALo then FAHi := FALo + 1;
  if FBHi <= FBLo then FBHi := FBLo + 1;
  if FCHi <= FCLo then FCHi := FCLo + 1;
end;

{ Combines the horizontal and vertical integer responses into a display plane.
  Saturating the magnitude at 255 keeps the card comparable with the |Gx| and
  |Gy| cards, which are already clipped by SobelAbsPlane. }
function MagnitudeCard(const Dx, Dy: TCVTOOLLabelMap;
  const W, H: Integer): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y: Integer;
  Vx, Vy, M: Integer;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(W, H, 0);
    for Y := 0 to H - 1 do
      for X := 0 to W - 1 do
      begin
        Vx := Dx.Labels[X, Y];
        Vy := Dy.Labels[X, Y];
        { A 3x3 Sobel response is a 16 bit number; the squares stay inside
          Int64 on both 32 and 64 bit targets, so no overflow guard is needed. }
        M := Round(Sqrt(Int64(Vx) * Vx + Int64(Vy) * Vy));
        if M > 255 then
            M := 255;
        Dst.Pixel[X, Y] := Byte(M);
      end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

{ Counts non zero bytes of a plane, used for every Canny mask shown here. }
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

procedure TCV604Page.Build;
var
  Src: TMRaster;
  Plane, AbsX, AbsY: TRasterPlane8;
  Dx, Dy: TCVTOOLLabelMap;
  CannyA, CannyB, CannyC: TMorphologyBinaryzation;
  EdgeA, EdgeB, EdgeC: TRasterPlane8;
  Perf: TCvPerfLog;
  PxA, PxB, PxC, Pixels: Integer;
begin
  Src := nil;
  Plane := nil;
  AbsX := nil;
  AbsY := nil;
  Dx := nil;
  Dy := nil;
  CannyA := nil;
  CannyB := nil;
  CannyC := nil;
  EdgeA := nil;
  EdgeB := nil;
  EdgeC := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := CvLoadImage('cvtool_lena.png');
    Plane := TRasterPlane8.Create;
    Plane.BuildFromRaster(Src, gmLuma);
    Pixels := Plane.PixelCount;

    AddCard('Grey source',
      'cvtool_lena.png through gmLuma. Every derivative below is taken on this plane, never on the colour raster.',
      IntToStr(Plane.Width) + ' x ' + IntToStr(Plane.Height), Plane.ToRaster, CvAccent);

    Perf.Start;
    AbsX := SobelAbsPlane(Plane, 1, 0, 3, 1, 0);
    Perf.Stop('sobel-dx', 'ksize 3');
    AddCard('|Gx| vertical detail',
      'Sobel dx: only the change along x survives, so vertical structure is bright and horizontal structure fades.',
      CvFmtMS(Perf.Item(0).Milliseconds), AbsX.ToRaster, CvAccentCyan);

    Perf.Start;
    AbsY := SobelAbsPlane(Plane, 0, 1, 3, 1, 0);
    Perf.Stop('sobel-dy', 'ksize 3');
    AddCard('|Gy| horizontal detail',
      'Sobel dy: the twin of card 2. Comparing them is the cheapest proof that the kernel pair is separable.',
      CvFmtMS(Perf.Item(1).Milliseconds), AbsY.ToRaster, CvAccentCyan);

    Dx := SobelPlane(Plane, 1, 0, 3, 1, 0);
    Dy := SobelPlane(Plane, 0, 1, 3, 1, 0);
    AddCard('Gradient magnitude',
      'sqrt(Gx^2 + Gy^2) from the two signed responses, saturated to 8 bit. This is the unsigned field Canny consumes next.',
      'saturated 0..255', MagnitudeCard(Dx, Dy, Plane.Width, Plane.Height), CvAccentRose);

    Perf.Start;
    CannyA := TMorphologyBinaryzation.Create;
    CannyEdgePlane(Plane, CannyA, FALo, FAHi, 3, False);
    Perf.Stop('canny-a', 'aperture 3');
    EdgeA := TRasterPlane8.Create;
    EdgeA.BuildFromBinaryzation(CannyA);
    PxA := CountSetPixels(EdgeA);
    AddCard('Canny ' + IntToStr(FALo) + ' / ' + IntToStr(FAHi),
      'Aperture 3, L1 gradient. One pixel wide edges, because non maximum suppression already ran inside the operator.',
      CvFmtMS(Perf.Item(2).Milliseconds) + '  ' + IntToStr(PxA) + ' px', EdgeA.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'LO', IntToStr(FALo));
    AddCardParam(CardCount - 1, 'HI', IntToStr(FAHi));

    Perf.Start;
    CannyB := TMorphologyBinaryzation.Create;
    CannyEdgePlane(Plane, CannyB, FBLo, FBHi, 3, False);
    Perf.Stop('canny-b', 'aperture 3');
    EdgeB := TRasterPlane8.Create;
    EdgeB.BuildFromBinaryzation(CannyB);
    PxB := CountSetPixels(EdgeB);
    AddCard('Canny ' + IntToStr(FBLo) + ' / ' + IntToStr(FBHi),
      'Same aperture, lower hysteresis. Look at the texture inside the hat: low thresholds buy detail and pay in noise.',
      CvFmtMS(Perf.Item(3).Milliseconds) + '  ' + IntToStr(PxB) + ' px', EdgeB.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'LO', IntToStr(FBLo));
    AddCardParam(CardCount - 1, 'HI', IntToStr(FBHi));

    Perf.Start;
    CannyC := TMorphologyBinaryzation.Create;
    CannyEdgePlane(Plane, CannyC, FCLo, FCHi, -1, True);
    Perf.Stop('canny-c', 'scharr 3x3, L2');
    EdgeC := TRasterPlane8.Create;
    EdgeC.BuildFromBinaryzation(CannyC);
    PxC := CountSetPixels(EdgeC);
    AddCard('Scharr ' + IntToStr(FCLo) + ' / ' + IntToStr(FCHi) + ' L2',
      'Aperture -1 selects the 3x3 Scharr kernel; L2 compares squared magnitudes, which favours strong steps over weak ones.',
      CvFmtMS(Perf.Item(4).Milliseconds) + '  ' + IntToStr(PxC) + ' px', EdgeC.ToRaster, CvAccentViolet, True);
    AddCardParam(CardCount - 1, 'LO', IntToStr(FCLo));
    AddCardParam(CardCount - 1, 'HI', IntToStr(FCHi));

    AddTag('Family');
    AddTag('Deriv');
    AddTag('Canny');

    AddMetric('CANNY_40_110_PX', IntToStr(PxA));
    AddMetric('CANNY_20_60_PX', IntToStr(PxB));
    AddMetric('CANNY_SCHARR_L2_PX', IntToStr(PxC));
    AddMetric('CANNY_40_110_PCT', CvFmtFloat(PxA * 100 / Pixels, 2));
    AddMetric('CANNY_20_60_PCT', CvFmtFloat(PxB * 100 / Pixels, 2));
    AddMetric('CANNY_SCHARR_L2_PCT', CvFmtFloat(PxC * 100 / Pixels, 2));
    AddMetric('SOBEL_DX_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('SOBEL_DY_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('CANNY_40_110_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('CANNY_20_60_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('CANNY_SCHARR_L2_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('SobelAbsPlane returns the saturated absolute response; SobelPlane returns the signed label map used to build the magnitude card.');
    AddNote('Canny takes a grey plane at the plane level; the raster overload converts with the mode passed as its last argument.');
    AddNote('Canny masks are painted 0/255 and scaled with nearest neighbour, so a one pixel edge stays one pixel instead of blurring away.');
  finally
    if EdgeC <> nil then DisposeObject(EdgeC);
    if EdgeB <> nil then DisposeObject(EdgeB);
    if EdgeA <> nil then DisposeObject(EdgeA);
    if CannyC <> nil then DisposeObject(CannyC);
    if CannyB <> nil then DisposeObject(CannyB);
    if CannyA <> nil then DisposeObject(CannyA);
    if Dy <> nil then DisposeObject(Dy);
    if Dx <> nil then DisposeObject(Dx);
    if AbsY <> nil then DisposeObject(AbsY);
    if AbsX <> nil then DisposeObject(AbsX);
    if Plane <> nil then DisposeObject(Plane);
    if Src <> nil then DisposeObject(Src);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV604Page.Create;
end;

end.
