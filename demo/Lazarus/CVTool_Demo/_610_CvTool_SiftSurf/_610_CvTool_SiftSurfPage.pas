unit _610_CvTool_SiftSurfPage;

{
  _610 - SIFT and SURF, the two scale space gradient detectors of the port.

  Same controlled experiment as _609: plate B is plate A rotated twelve degrees
  and scaled 0.85, so a correct correspondence must follow that motion.  The
  difference between the two pages is what is being compared:

    SIFT   128 element float descriptors, L2 distance, Lowe ratio test: the
           best distance must beat the second best by a factor, which is what
           kills repetitive texture pairs.
    SURF   64 element descriptors by default, L2 distance with cross check.

  Cards 3 and 5 draw the keypoint sets as rings whose radius follows the
  detector's own Size, because both detectors publish a real scale and drawing
  every keypoint at one radius would throw that away.
}


{
  Ported from S:\CVTool_Demo\_610_CvTool_SiftSurf\CV610Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Sift,
  Z.MemoryRaster.CVTOOL.Surf,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV610Page = class(TCVPage)
  private
    FPlateAngle: Double;
    FPlateScale: Double;
    FSiftOctaves: Integer;
    FSiftContrast: Double;
    FLoweRatio: Double;
    FSurfHessian: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV610Page.Create;
begin  inherited Create('_610_CvTool_SiftSurf', 'SIFT and SURF',
    'Scale space keypoints on a rotated copy, SIFT with the Lowe ratio test, SURF with the descriptor matcher.');
  FPlateAngle := 12;
  FPlateScale := 0.85;
  FSiftOctaves := 3;
  FSiftContrast := 0.04;
  FLoweRatio := 0.75;
  FSurfHessian := 100;
end;

procedure TCV610Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if Index = 1 then
    begin
      if SameText(Name, 'ANGLE') then
          FPlateAngle := EnsureRange(StrToFloatDef(V, 12), -180, 180)
      else if SameText(Name, 'SCALE') then
          FPlateScale := EnsureRange(StrToFloatDef(V, 0.85), 0.5, 1.4);
    end
  else if Index = 2 then
    begin
      if SameText(Name, 'OCT') then
          FSiftOctaves := EnsureRange(StrToIntDef(V, 3), 1, 6)
      else if SameText(Name, 'CONTRAST') then
          FSiftContrast := EnsureRange(StrToFloatDef(V, 0.04), 0.004, 0.20);
    end
  else if (Index = 3) and SameText(Name, 'RATIO') then
      FLoweRatio := EnsureRange(StrToFloatDef(V, 0.75), 0.40, 0.95)
  else if (Index = 4) and SameText(Name, 'HESSIAN') then
      FSurfHessian := EnsureRange(StrToIntDef(V, 100), 10, 800);
end;

{ Keypoint plates with radius following the detector Size field.  The radius is
  clamped so one huge keypoint cannot cover the card. }
function ScaleKeyCard(const Plate: TMRaster; const Keys: TCVTOOLKeyPointArray;
  const Step: Integer = 1): TMRaster;
var
  Pen: TCvPen;
  Colors: array[0..2] of TRColor;
  I, Oc: Integer;
  R: Double;
begin
  Colors[0] := CvAccentCyan;
  Colors[1] := CvAccent;
  Colors[2] := CvAccentViolet;
  Result := Plate.Clone;
  Pen := TCvPen.Create(Result);
  try
    { Step > 1 draws a decimated sample: SURF returns well over a thousand keys,
      and a thousand overlapping rings is noise rather than information. }
    I := 0;
    while I <= High(Keys) do
      begin
        Oc := Keys[I].Octave;
        if Oc < 0 then
            Oc := 0;
        R := Keys[I].Size / 2;
        if R < 2 then
            R := 2;
        if R > 18 then
            R := 18;
        Pen.Circle(Keys[I].X, Keys[I].Y, R, Colors[Oc mod 3], 1.6);
        Inc(I, Step);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ Converts a descriptor match array into the two point arrays the shared canvas
  takes.  Only MaxPairs pairs are converted. }
procedure FillMatchPoints(const KeysA, KeysB: TCVTOOLKeyPointArray;
  const Matches: TCVTOOLDMatchArray; const MaxPairs: Integer;
  out QA, TA: TArray<TVec2>);
var
  I, N: Integer;
begin
  N := Length(Matches);
  if N > MaxPairs then
      N := MaxPairs;
  SetLength(QA, N);
  SetLength(TA, N);
  for I := 0 to N - 1 do
    begin
      QA[I] := Vec2(KeysA[Matches[I].QueryIndex].X, KeysA[Matches[I].QueryIndex].Y);
      TA[I] := Vec2(KeysB[Matches[I].TrainIndex].X, KeysB[Matches[I].TrainIndex].Y);
    end;
end;

{ Bar card for the four counts of this page. }
function CountBars(const Values: array of Integer; const W, H: Integer): TMRaster;
var
  Dst: TRasterPlane8;
  MaxV, I, X0, Y0, BarH, Step, J: Integer;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(W, H, 24);
    MaxV := 1;
    for I := 0 to High(Values) do
      if Values[I] > MaxV then
          MaxV := Values[I];
    Step := W div (Length(Values) + 1);
    for I := 0 to High(Values) do
      begin
        BarH := Values[I] * (H - 50) div MaxV;
        X0 := Step div 2 + I * Step;
        for Y0 := H - 24 - BarH to H - 24 do
          for J := 0 to 7 do
              Dst.Pixel[X0 + J, Y0] := 205;
      end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

procedure TCV610Page.Build;
var
  Lena, PlateB: TMRaster;
  PlaneA, PlaneB: TRasterPlane8;
  SiftA, SiftB, SurfA, SurfB: TCVTOOLKeyPointArray;
  SiftDescA, SiftDescB: TCVTOOLSiftDescriptorArray;
  SurfDescA, SurfDescB: TCVTOOLDescriptorArray;
  SiftL2, SiftLowe: TCVTOOLDMatchArray;
  SurfMatches: TCVTOOLDMatchArray;
  Qs, Ts, Ql, Tl, Qsurf, Tsurf: TArray<TVec2>;
  M: TCVTOOLAffineMatrix;
  Perf: TCvPerfLog;
begin
  Lena := nil;
  PlateB := nil;
  PlaneA := nil;
  PlaneB := nil;
  Perf := TCvPerfLog.Create;
  try
    Lena := CvLoadImage('cvtool_lena.png');
    M := CVTOOLRotationMatrix2D(Lena.Width / 2, Lena.Height / 2, FPlateAngle, FPlateScale);
    PlateB := WarpAffineRaster(Lena, M, Lena.Width, Lena.Height,
      rmLinear, bmConstant, RColor(0, 0, 0), True);
    PlaneA := TRasterPlane8.Create;
    PlaneA.BuildFromRaster(Lena, gmLuma);
    PlaneB := TRasterPlane8.Create;
    PlaneB.BuildFromRaster(PlateB, gmLuma);

    AddCard('Plate A',
      'cvtool_lena.png, the query plate for both detectors.',
      IntToStr(Lena.Width) + ' x ' + IntToStr(Lena.Height), Lena.Clone, CvAccent);

    AddCard('Plate B',
      'Rotated ' + CvFmtFloat(FPlateAngle, 1) + ' degrees and scaled ' + CvFmtFloat(FPlateScale, 2) +
      ' through WarpAffineRaster. The motion is the ground truth for every line drawn below.',
      'rotate ' + CvFmtFloat(FPlateAngle, 0) + '  scale ' + CvFmtFloat(FPlateScale, 2), PlateB.Clone, CvAccentBlue);
    AddCardParam(CardCount - 1, 'ANGLE', CvFmtFloat(FPlateAngle, 0));
    AddCardParam(CardCount - 1, 'SCALE', CvFmtFloat(FPlateScale, 2));

    Perf.Start;
    SiftDetectAndComputePlane(PlaneA, SiftA, SiftDescA, 0, FSiftOctaves, FSiftContrast, 10, 1.6, 0.5);
    Perf.Stop('sift-a', IntToStr(Length(SiftA)) + ' keys');
    AddCard('SIFT keys A',
      'Difference of gaussians across octaves, 128 element descriptors. Ring radius is the keypoint Size, halved, so scale is visible.',
      IntToStr(Length(SiftA)) + ' keys', ScaleKeyCard(Lena, SiftA), CvAccentCyan);
    AddCardParam(CardCount - 1, 'OCT', IntToStr(FSiftOctaves));
    AddCardParam(CardCount - 1, 'CONTRAST', CvFmtFloat(FSiftContrast, 3));

    Perf.Start;
    SiftDetectAndComputePlane(PlaneB, SiftB, SiftDescB, 0, FSiftOctaves, FSiftContrast, 10, 1.6, 0.5);
    Perf.Stop('sift-b', IntToStr(Length(SiftB)) + ' keys');
    Perf.Start;
    SiftLowe := MatchSiftDescriptorsLowe(SiftDescA, SiftDescB, FLoweRatio, True);
    Perf.Stop('sift-lowe', IntToStr(Length(SiftLowe)) + ' pairs');
    FillMatchPoints(SiftA, SiftB, SiftLowe, 110, Ql, Tl);
    AddCard('SIFT Lowe ratio',
      'Lowe ratio ' + CvFmtFloat(FLoweRatio, 2) + ' with cross check: the best match must be clearly better than the second best, which removes the ambiguous texture pairs.',
      IntToStr(Length(SiftLowe)) + ' pairs', CvMatchCanvas(Lena, PlateB, Ql, Tl, CvAccentLime, 110), CvAccentGreen);
    AddCardParam(CardCount - 1, 'RATIO', CvFmtFloat(FLoweRatio, 2));

    Perf.Start;
    SurfDetectAndComputePlane(PlaneA, FSurfHessian, 4, 2, False, False, SurfA, SurfDescA);
    Perf.Stop('surf-a', IntToStr(Length(SurfA)) + ' keys');
    AddCard('SURF keys A',
      'Hessian determinant keypoints from integral images; upright is off, so each keypoint carries an orientation. Ring radius is Size halved.',
      IntToStr(Length(SurfA)) + ' keys', ScaleKeyCard(Lena, SurfA, 4), CvAccentCyan);
    AddCardParam(CardCount - 1, 'HESSIAN', IntToStr(FSurfHessian));

    Perf.Start;
    SurfDetectAndComputePlane(PlaneB, FSurfHessian, 4, 2, False, False, SurfB, SurfDescB);
    Perf.Stop('surf-b', IntToStr(Length(SurfB)) + ' keys');
    Perf.Start;
    SurfMatches := MatchDescriptorsL2(SurfDescA, SurfDescB, True);
    Perf.Stop('surf-match', IntToStr(Length(SurfMatches)) + ' pairs');
    FillMatchPoints(SurfA, SurfB, SurfMatches, 110, Qsurf, Tsurf);
    AddCard('SURF match cross check',
      '64 element descriptors compared by L2 with cross check. No ratio test here, so the pair count sits above the SIFT line count.',
      IntToStr(Length(SurfMatches)) + ' pairs', CvMatchCanvas(Lena, PlateB, Qsurf, Tsurf, CvAccent, 110), CvAccentViolet);

    Perf.Start;
    SiftL2 := MatchSiftDescriptorsL2(SiftDescA, SiftDescB, True);
    Perf.Stop('sift-l2', IntToStr(Length(SiftL2)) + ' pairs');
    FillMatchPoints(SiftA, SiftB, SiftL2, 120, Qs, Ts);
    AddCard('SIFT L2 no ratio',
      'The same SIFT descriptors without the ratio test. Compare this bundle with card 4: the extra lines are exactly the ambiguous pairs the ratio test refused.',
      IntToStr(Length(SiftL2)) + ' pairs', CvMatchCanvas(Lena, PlateB, Qs, Ts, CvAccentRose, 120), CvAccentRose);

    AddCard('Count comparison',
      'Keys on plate A, then the two SIFT matchers and the SURF matcher. Bars are scaled to the largest value, so the shape of the comparison is readable.',
      'siftA / l2 / lowe / surf',
      CountBars([Length(SiftA), Length(SiftL2), Length(SiftLowe), Length(SurfMatches)], 480, 300), CvAccentViolet);

    AddTag('Family');
    AddTag('Sift');
    AddTag('Surf');

    AddMetric('SIFT_KEYS_A', IntToStr(Length(SiftA)));
    AddMetric('SIFT_KEYS_B', IntToStr(Length(SiftB)));
    AddMetric('SIFT_MATCH_L2', IntToStr(Length(SiftL2)));
    AddMetric('SIFT_MATCH_LOWE', IntToStr(Length(SiftLowe)));
    AddMetric('SURF_KEYS_A', IntToStr(Length(SurfA)));
    AddMetric('SURF_MATCH_CC', IntToStr(Length(SurfMatches)));
    AddMetric('LOWE_KEEP_PCT', CvFmtFloat(Length(SiftLowe) * 100 / Max(1, Length(SiftL2)), 1));
    AddMetric('SIFT_A_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('SIFT_B_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('SIFT_LOWE_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('SURF_A_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('SURF_B_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('SURF_MATCH_MS', CvFmtFloat(Perf.Item(5).Milliseconds, 1));
    AddMetric('SIFT_L2_MS', CvFmtFloat(Perf.Item(6).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('SIFT MaxFeatures 0 means keep everything the contrast and edge thresholds allow, which here is a few hundred keys per plate.');
    AddNote('SURF is called with Extended=False, so descriptors are 64 floats; Extended=True would double them and the counts would shift.');
    AddNote('Matching is brute force: SIFT compares 128 floats per pair, SURF 64, and both scans grow with the product of the key counts.');
  finally
    if PlaneB <> nil then DisposeObject(PlaneB);
    if PlaneA <> nil then DisposeObject(PlaneA);
    if PlateB <> nil then DisposeObject(PlateB);
    if Lena <> nil then DisposeObject(Lena);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV610Page.Create;
end;

end.
