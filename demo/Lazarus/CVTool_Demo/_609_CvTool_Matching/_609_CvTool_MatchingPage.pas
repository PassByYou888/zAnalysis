unit _609_CvTool_MatchingPage;

{
  _609 - ORB and BRISK keypoints, descriptors and binary matching.

  The experiment is a controlled one: plate B is plate A rotated 15 degrees and
  shrunk, so the true correspondence between every keypoint and its partner is
  the same rigid motion.  That makes the drawings checkable instead of
  decorative: a correct match line runs from the feather on A to the feather on
  B, and a wrong one crosses the plate.

    card 1  plate A, the plain colour sample
    card 2  plate B, A through CVTOOLRotationMatrix2D at 0.9 scale
    card 3  ORB keypoints on A, drawn as octave coloured rings
    card 4  ORB matches with CrossCheck, side by side
    card 5  the same query with CrossCheck off, so the false pairs are visible
    card 6  BRISK matches, 64 byte descriptors instead of 32
    card 7  the four counts as bars, so the two matchers can be compared at a
            glance instead of by reading four numbers from four captions
}


{
  Ported from S:\CVTool_Demo\_609_CvTool_Matching\CV609Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Orb,
  Z.MemoryRaster.CVTOOL.Brisk,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV609Page = class(TCVPage)
  private
    { The rigid motion of plate B is the ground truth of the whole page, so it is
      a knob: turning it up is how the reader sees a matcher start to fail. }
    FPlateAngle: Double;
    FPlateScale: Double;
    FOrbMax: Integer;
    FOrbDist: Integer;
    FBriskDist: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV609Page.Create;
begin
  inherited Create('_609_CvTool_Matching', 'ORB and BRISK matching',
    'A rotated copy of one plate, matched by ORB with and without cross check, then by BRISK.');
  FPlateAngle := 15;
  FPlateScale := 0.9;
  FOrbMax := 500;
  FOrbDist := 64;
  FBriskDist := 512;
end;

{ Every knob writes its field, and Build reads the field, so a rebuild after
  APPLY keeps the value instead of falling back to the literal in Build. }
procedure TCV609Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if Index = 1 then
    begin
      if SameText(Name, 'ANGLE') then
          FPlateAngle := EnsureRange(StrToFloatDef(V, 15), -180, 180)
      else if SameText(Name, 'SCALE') then
          FPlateScale := EnsureRange(StrToFloatDef(V, 0.9), 0.5, 1.4);
    end
  else if SameText(Name, 'MAXFEAT') then
      FOrbMax := EnsureRange(StrToIntDef(V, 500), 50, 2000)
  else if SameText(Name, 'MAXDIST') then
    begin
      if Index = 5 then
          FBriskDist := EnsureRange(StrToIntDef(V, 512), 32, 512)
      else
          FOrbDist := EnsureRange(StrToIntDef(V, 64), 16, 256);
    end;
end;

{ Draws keypoints as rings on a plate, coloured by octave. }
function KeyCard(const Plate: TMRaster; const Keys: TCVTOOLKeyPointArray): TMRaster;
var
  Pen: TCvPen;
  Colors: array[0..4] of TRColor;
  I, Oc: Integer;
begin
  Colors[0] := CvAccentViolet;
  Colors[1] := CvAccentCyan;
  Colors[2] := CvAccentLime;
  Colors[3] := CvAccent;
  Colors[4] := CvAccentBlue;
  Result := Plate.Clone;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Keys) do
      begin
        Oc := Keys[I].Octave;
        if Oc < 0 then
            Oc := 0;
        Pen.Circle(Keys[I].X, Keys[I].Y, 4.0 + (Oc mod 3) * 1.5,
          Colors[Oc mod 5], 1.8);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ Compact bar card for four counts.  Drawn in the page because the framework
  deliberately has no chart type: a bar card here is one loop, and keeping it
  local means the demo does not grow a charting dependency for one figure. }
function BarsCard(const Values: array of Integer;
  const Names: array of string; const W, H: Integer): TMRaster;
var
  Dst: TRasterPlane8;
  Pen: TCvPen;
  MaxV, I, X0, Y0, BarH, Step: Integer;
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
          begin
            Dst.Pixel[X0, Y0] := 220;
            Dst.Pixel[X0 + 1, Y0] := 220;
            Dst.Pixel[X0 + 2, Y0] := 220;
            Dst.Pixel[X0 + 3, Y0] := 220;
            Dst.Pixel[X0 + 4, Y0] := 220;
            Dst.Pixel[X0 + 5, Y0] := 220;
          end;
      end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

{ Fills the two point arrays the shared match canvas needs.  Only the first
  MaxPairs pairs are converted, because a card can show roughly a hundred
  readable lines and the rest would only darken the plate. }
procedure FillOrbPoints(const KeysA, KeysB: TCVTOOLKeyPointArray;
  const Matches: TCVTOOLOrbMatchArray; const MaxPairs: Integer;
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

procedure FillBriskPoints(const KeysA, KeysB: TCVTOOLKeyPointArray;
  const Matches: TCVTOOLBriskMatchArray; const MaxPairs: Integer;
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
procedure TCV609Page.Build;
var
  Lena, PlateB: TMRaster;
  PlaneA, PlaneB: TRasterPlane8;
  KeysA, KeysB, BriskA, BriskB: TCVTOOLKeyPointArray;
  DescA, DescB: TCVTOOLOrbDescriptorArray;
  BDescA, BDescB: TCVTOOLBriskDescriptorArray;
  MatchesCC, MatchesRaw: TCVTOOLOrbMatchArray;
  BriskMatches: TCVTOOLBriskMatchArray;
  Qcc, Tcc, Qraw, Traw, Qbrisk, Tbrisk: TArray<TVec2>;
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

    { Plate B is a rigid transform of plate A, so the ground truth is known: no
      correspondence can be better than the motion that produced it. }
    M := CVTOOLRotationMatrix2D(Lena.Width / 2, Lena.Height / 2, FPlateAngle, FPlateScale);
    PlateB := WarpAffineRaster(Lena, M, Lena.Width, Lena.Height,
      rmLinear, bmConstant,
      RColor(0, 0, 0), True);

    AddCard('Plate A',
      'cvtool_lena.png, the query plate. Every match drawn later starts on a keypoint of this image.',
      IntToStr(Lena.Width) + ' x ' + IntToStr(Lena.Height), Lena.Clone, CvAccent);

    AddCard('Plate B',
      'The same plate rotated ' + CvFmtFloat(FPlateAngle, 1) + ' degrees and scaled ' + CvFmtFloat(FPlateScale, 2) +
      ' by WarpAffineRaster. This is the only difference the matcher has to cope with.',
      'rotate ' + CvFmtFloat(FPlateAngle, 0) + '  scale ' + CvFmtFloat(FPlateScale, 2), PlateB.Clone, CvAccentBlue);
    AddCardParam(CardCount - 1, 'ANGLE', CvFmtFloat(FPlateAngle, 0));
    AddCardParam(CardCount - 1, 'SCALE', CvFmtFloat(FPlateScale, 2));

    PlaneA := TRasterPlane8.Create;
    PlaneA.BuildFromRaster(Lena, gmLuma);
    PlaneB := TRasterPlane8.Create;
    PlaneB.BuildFromRaster(PlateB, gmLuma);

    Perf.Start;
    OrbDetectAndComputePlane(PlaneA, KeysA, DescA, FOrbMax, 1.2, 8, 20, 31, 31, 0.04);
    Perf.Stop('orb-a', IntToStr(Length(KeysA)) + ' keys');
    AddCard('ORB keys A',
      'Oriented FAST plus rBRIEF, 8 pyramid levels, 500 features. Ring colour is the octave, so multi scale is visible.',
      IntToStr(Length(KeysA)) + ' keys', KeyCard(Lena, KeysA), CvAccentViolet);
    AddCardParam(CardCount - 1, 'MAXFEAT', IntToStr(FOrbMax));

    Perf.Start;
    OrbDetectAndComputePlane(PlaneB, KeysB, DescB, FOrbMax, 1.2, 8, 20, 31, 31, 0.04);
    Perf.Stop('orb-b', IntToStr(Length(KeysB)) + ' keys');

    Perf.Start;
    MatchesCC := MatchOrbDescriptorsHamming(DescA, DescB, True, FOrbDist);
    Perf.Stop('orb-match-cc', IntToStr(Length(MatchesCC)) + ' pairs');
    FillOrbPoints(KeysA, KeysB, MatchesCC, 120, Qcc, Tcc);
    AddCard('ORB match cross check',
      'Hamming nearest neighbour with CrossCheck: a pair survives only when both endpoints agree. Fewer pairs, almost no false ones.',
      IntToStr(Length(MatchesCC)) + ' pairs', CvMatchCanvas(Lena, PlateB, Qcc, Tcc, CvAccentLime, 120), CvAccentGreen);
    AddCardParam(CardCount - 1, 'MAXDIST', IntToStr(FOrbDist));

    Perf.Start;
    MatchesRaw := MatchOrbDescriptorsHamming(DescA, DescB, False, FOrbDist);
    Perf.Stop('orb-match-raw', IntToStr(Length(MatchesRaw)) + ' pairs');
    FillOrbPoints(KeysA, KeysB, MatchesRaw, 160, Qraw, Traw);
    AddCard('ORB match no cross check',
      'The same scan without the reverse test. More pairs, and the line bundle shows that many of them leave the object they started on.',
      IntToStr(Length(MatchesRaw)) + ' pairs', CvMatchCanvas(Lena, PlateB, Qraw, Traw, CvAccentRose, 160), CvAccentRose);
    AddCardParam(CardCount - 1, 'MAXDIST', IntToStr(FOrbDist));

    Perf.Start;
    BriskDetectAndComputePlane(PlaneA, BriskA, BDescA, 400, 4, 20, 15);
    BriskDetectAndComputePlane(PlaneB, BriskB, BDescB, 400, 4, 20, 15);
    Perf.Stop('brisk-both', IntToStr(Length(BriskA)) + '/' + IntToStr(Length(BriskB)) + ' keys');
    Perf.Start;
    BriskMatches := MatchBriskDescriptorsHamming(BDescA, BDescB, True, FBriskDist);
    Perf.Stop('brisk-match', IntToStr(Length(BriskMatches)) + ' pairs');
    FillBriskPoints(BriskA, BriskB, BriskMatches, 100, Qbrisk, Tbrisk);
    AddCard('BRISK match cross check',
      'BRISK instead of ORB: 64 byte descriptors built from a fixed sampling pattern, 4 levels, cross checked as well.',
      IntToStr(Length(BriskMatches)) + ' pairs', CvMatchCanvas(Lena, PlateB, Qbrisk, Tbrisk, CvAccentCyan, 100), CvAccentViolet);
    AddCardParam(CardCount - 1, 'MAXDIST', IntToStr(FBriskDist));

    AddCard('Count comparison',
      'Keys and surviving pairs. Cross check removes roughly half of the raw ORB list, which is the number to remember before trusting a matcher.',
      'bars scaled to the largest value',
      BarsCard([Length(KeysA), Length(MatchesRaw), Length(MatchesCC), Length(BriskMatches)],
        ['orbA', 'raw', 'cc', 'brisk'], 480, 300), CvAccentRose);

    AddTag('Family');
    AddTag('Orb');
    AddTag('Brisk');

    AddMetric('ORB_KEYS_A', IntToStr(Length(KeysA)));
    AddMetric('ORB_KEYS_B', IntToStr(Length(KeysB)));
    AddMetric('ORB_MATCH_RAW', IntToStr(Length(MatchesRaw)));
    AddMetric('ORB_MATCH_CC', IntToStr(Length(MatchesCC)));
    AddMetric('BRISK_KEYS_A', IntToStr(Length(BriskA)));
    AddMetric('BRISK_MATCH_CC', IntToStr(Length(BriskMatches)));
    AddMetric('CC_RATIO_PCT', CvFmtFloat(Length(MatchesCC) * 100 / Max(1, Length(MatchesRaw)), 1));
    AddMetric('ORB_A_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('ORB_B_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('ORB_MATCH_CC_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('ORB_MATCH_RAW_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('BRISK_BOTH_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('BRISK_MATCH_MS', CvFmtFloat(Perf.Item(5).Milliseconds, 1));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Matching is a brute force Hamming scan over every descriptor pair; the units scale quadratically, which is why the counts here stay in the hundreds.');
    AddNote('This page imports Remap but not Resize, so rmLinear and bmConstant resolve to the Remap enum without any name clash.');
    AddNote('Ground truth is the rigid motion itself: the 15 degree rotation and 0.9 scale is what plate B was built from, not a hand labelled set.');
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
  Result := TCV609Page.Create;
end;

end.
