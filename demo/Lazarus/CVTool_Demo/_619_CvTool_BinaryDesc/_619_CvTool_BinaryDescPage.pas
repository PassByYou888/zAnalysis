unit _619_CvTool_BinaryDescPage;

{ _619 - Brisk and Orb: two binary descriptor families, measured the same way.

  A binary descriptor is a string of bits produced by comparing pixel
  intensities at fixed offset pairs. Two claims follow from that, and neither is
  visible in a screenshot:

    1. every bit should be set about half the time across a real keypoint set.
       A bit that is nearly always 0 or nearly always 1 carries no information
       and, worse, contributes a fixed bias to every Hamming distance. The page
       counts, per byte, how many bits actually flip.
    2. the Hamming distance of a true correspondence must be measurably smaller
       than the distance of two unrelated descriptors. That gap is the whole
       reason the matcher works, so the page measures both populations on the
       same image and draws them over one axis.

  Brisk produces 64 bytes per keypoint; Orb produces 32 bytes from an oriented
  BRIEF pattern on a scale pyramid. Both use FAST as their detector, so the
  threshold sweep at the end answers the same question for both: how many
  keypoints survive as contrast rises. }


{
  Ported from S:\CVTool_Demo\_619_CvTool_BinaryDesc\CV619Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Brisk,
  Z.MemoryRaster.CVTOOL.Orb,
  Z.MemoryRaster.CVTOOL.Pyr,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Remap,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV619Page = class(TCVPage)
  private
    { Detector caps and the rotation the last two cards test against. }
    FMaxKeyB: Integer;
    FLevelsB: Integer;
    FThreshB: Integer;
    FMaxKeyO: Integer;
    FLevelsO: Integer;
    FThreshO: Integer;
    FMatchPct: Integer;
    FRotDeg: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  SWEEP_COUNT = 4;
  SWEEP_THRESHOLDS: array [0 .. SWEEP_COUNT - 1] of Integer = (10, 20, 30, 40);
  ROT_DEGREES = 15;
  INLIER_PX = 8.0;
  HIST_BINS = 32;
  HIST_MAX = 256;

constructor TCV619Page.Create;
begin
  inherited Create('_619_CvTool_BinaryDesc', 'Binary descriptors: Brisk and Orb',
    'Keypoint maps for both families, per byte bit occupancy, the measured ' +
    'Hamming gap between true and random pairs, and a 15 degree rotation.');
  FMaxKeyB := 500;
  FLevelsB := 4;
  FThreshB := 20;
  FMaxKeyO := 500;
  FLevelsO := 8;
  FThreshO := 20;
  FMatchPct := 64;
  FRotDeg := 15;
end;

procedure TCV619Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'MAXKEY') then
      FMaxKeyB := EnsureRange(StrToIntDef(V, 500), 50, 900)
  else if SameText(Name, 'LEVELS') then
      FLevelsB := EnsureRange(StrToIntDef(V, 4), 1, 6)
  else if SameText(Name, 'THRESH') then
      FThreshB := EnsureRange(StrToIntDef(V, 20), 4, 60)
  else if SameText(Name, 'OMAXKEY') then
      FMaxKeyO := EnsureRange(StrToIntDef(V, 500), 50, 900)
  else if SameText(Name, 'OLEVELS') then
      FLevelsO := EnsureRange(StrToIntDef(V, 8), 3, 10)
  else if SameText(Name, 'OTHRESH') then
      FThreshO := EnsureRange(StrToIntDef(V, 20), 4, 60)
  else if SameText(Name, 'MATCHPCT') then
      FMatchPct := EnsureRange(StrToIntDef(V, 64), 40, 100)
  else if SameText(Name, 'ANGLE') then
      FRotDeg := EnsureRange(StrToFloatDef(V, 15), 0, 180);
end;

{ ---- helpers ------------------------------------------------------------ }

{ Draws keypoints over the source: a circle sized from the descriptor scale and
  a radius line in the keypoint orientation. Both units publish an angle in
  degrees, so a keypoint that has an orientation must show one. }
function KeyView(const Plane: TRasterPlane8; const Keys: TCVTOOLKeyPointArray;
  const Accent: TRColor): TMRaster;
var
  I: Integer;
  Pen: TCvPen;
  A, Len, Rad: Double;
begin
  Result := Plane.ToRaster;
  Pen := TCvPen.Create(Result);
  try
    for I := 0 to High(Keys) do
      begin
        Rad := Max(2.0, Keys[I].Size * 0.35);
        { FAST reports a fixed small size, so the floor above is what keeps the
          marker visible on a 620 px image; Orb keypoints scale with the level
          and get their real radius. }
        Pen.Circle(Keys[I].X, Keys[I].Y, Rad, Accent, 1.4);
        A := DegToRad(Keys[I].Angle);
        Len := Max(Rad + 2, Keys[I].Size * 0.5);
        Pen.Line(Keys[I].X, Keys[I].Y, Keys[I].X + Cos(A) * Len,
          Keys[I].Y + Sin(A) * Len, Accent, 1.2);
      end;
  finally
    Pen.Finish;
    Pen.Free;
  end;
end;

{ One bar per value, split into two colour runs so a chart can hold two series
  side by side without a second axis. Values are normalised by MaxV, which the
  caller fixes so that a comparison shares a scale only when it should. }
function BarsChart(const Values: array of Double; const SplitAt: Integer;
  const ColorA, ColorB: TRColor; const MaxV: Double): TMRaster;
const
  W = 660;
  H = 280;
  LEFT = 34;
  RIGHT = 12;
  TOP = 18;
  BASE = 244;
var
  Out_: TMRaster;
  I, K, X, Y, N, BW, TopY: Integer;
  C: TRColor;
begin
  N := Length(Values);
  Out_ := TMRaster.Create;
  Out_.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Out_.Pixel[X, Y] := RColor(11, 14, 26);
  for X := LEFT to W - RIGHT - 1 do
    Out_.Pixel[X, BASE] := RColor(58, 64, 82);
  if N > 0 then
    begin
      BW := (W - LEFT - RIGHT) div N;
      if BW < 1 then BW := 1;
      for I := 0 to N - 1 do
        begin
          if I < SplitAt then C := ColorA else C := ColorB;
          TopY := BASE - Round((BASE - TOP) * Values[I] / MaxV);
          if TopY > BASE then TopY := BASE;
          if TopY < TOP then TopY := TOP;
          for Y := TopY to BASE - 1 do
            for K := LEFT + I * BW + 1 to LEFT + (I + 1) * BW - 2 do
              if (K >= 0) and (K < W) then
                  Out_.Pixel[K, Y] := C;
        end;
    end;
  Result := Out_;
end;

{ Two histograms over one axis, one bar each per bin, so the separation between
  the true and the random distribution is readable as geometry rather than as
  two numbers the reader has to compare in their head. }
function TwoSeriesChart(const A, B: array of Integer;
  const ColorA, ColorB: TRColor): TMRaster;
const
  W = 660;
  H = 280;
  LEFT = 34;
  RIGHT = 12;
  TOP = 18;
  BASE = 244;
var
  Out_: TMRaster;
  I, K, X, Y, N, BW, TopA, TopB, MaxV: Integer;
begin
  N := Length(A);
  Out_ := TMRaster.Create;
  Out_.SetSize(W, H);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
      Out_.Pixel[X, Y] := RColor(11, 14, 26);
  for X := LEFT to W - RIGHT - 1 do
    Out_.Pixel[X, BASE] := RColor(58, 64, 82);
  MaxV := 1;
  for I := 0 to N - 1 do
    begin
      if A[I] > MaxV then MaxV := A[I];
      if B[I] > MaxV then MaxV := B[I];
    end;
  if N > 0 then
    begin
      BW := (W - LEFT - RIGHT) div N;
      if BW < 3 then BW := 3;
      for I := 0 to N - 1 do
        begin
          TopA := BASE - Round((BASE - TOP) * A[I] / MaxV);
          TopB := BASE - Round((BASE - TOP) * B[I] / MaxV);
          for Y := TopA to BASE - 1 do
            for K := LEFT + I * BW to LEFT + I * BW + BW div 2 - 1 do
              if (K >= 0) and (K < W) then
                  Out_.Pixel[K, Y] := ColorA;
          for Y := TopB to BASE - 1 do
            for K := LEFT + I * BW + BW div 2 to LEFT + (I + 1) * BW - 1 do
              if (K >= 0) and (K < W) then
                  Out_.Pixel[K, Y] := ColorB;
        end;
    end;
  Result := Out_;
end;

procedure FillHistogram(const Distances: array of Integer;
  var Bins: array of Integer);
var
  I, B: Integer;
begin
  for I := 0 to High(Bins) do
      Bins[I] := 0;
  for I := 0 to High(Distances) do
    begin
      B := Distances[I] * Length(Bins) div (HIST_MAX + 1);
      if B >= Length(Bins) then B := High(Bins);
      if B < 0 then B := 0;
      Inc(Bins[B]);
    end;
end;

{ Mean number of set bits per byte position, and the overall set rate. A bit
  position that reads 8 or 0 almost always is dead weight in a descriptor. }
procedure BriskOccupancy(const Desc: TCVTOOLBriskDescriptorArray;
  var Rates: array of Double; out BitRate: Double);
var
  I, B, K, Bits, Total, Ones, Count: Integer;
  V: Byte;
begin
  for I := 0 to High(Rates) do
      Rates[I] := 0;
  Total := 0;
  Ones := 0;
  Count := 0;
  for I := 0 to High(Desc) do
    begin
      if Length(Desc[I]) <> Length(Rates) then
          Continue;
      for B := 0 to High(Rates) do
        begin
          V := Desc[I][B];
          Bits := 0;
          for K := 0 to 7 do
            if (V and (1 shl K)) <> 0 then Inc(Bits);
          Rates[B] := Rates[B] + Bits;
          Inc(Total, 8);
          Inc(Ones, Bits);
        end;
      Inc(Count);
    end;
  if Count > 0 then
    for I := 0 to High(Rates) do
        Rates[I] := Rates[I] / Count;
  if Total > 0 then
      BitRate := Ones / Total
  else
      BitRate := 0;
end;

procedure OrbOccupancy(const Desc: TCVTOOLOrbDescriptorArray;
  var Rates: array of Double; out BitRate: Double);
var
  I, B, K, Bits, Total, Ones, Count: Integer;
  V: Byte;
begin
  for I := 0 to High(Rates) do
      Rates[I] := 0;
  Total := 0;
  Ones := 0;
  Count := 0;
  for I := 0 to High(Desc) do
    begin
      if Length(Desc[I]) <> Length(Rates) then
          Continue;
      for B := 0 to High(Rates) do
        begin
          V := Desc[I][B];
          Bits := 0;
          for K := 0 to 7 do
            if (V and (1 shl K)) <> 0 then Inc(Bits);
          Rates[B] := Rates[B] + Bits;
          Inc(Total, 8);
          Inc(Ones, Bits);
        end;
      Inc(Count);
    end;
  if Count > 0 then
    for I := 0 to High(Rates) do
        Rates[I] := Rates[I] / Count;
  if Total > 0 then
      BitRate := Ones / Total
  else
      BitRate := 0;
end;

procedure ApplyAffine(const M: TCVTOOLAffineMatrix;
  const X, Y: Double; out OX, OY: Double);
begin
  OX := M.M11 * X + M.M12 * Y + M.M13;
  OY := M.M21 * X + M.M22 * Y + M.M23;
end;

procedure TCV619Page.Build;
var
  Img, BView, OView, MatchImg, PlaneR, RotR: TMRaster;
  Plane, Rot, Small: TRasterPlane8;
  BKeys, QueryKeys, RotKeys: TCVTOOLKeyPointArray;
  BDesc: TCVTOOLBriskDescriptorArray;
  ODesc, RotDesc: TCVTOOLOrbDescriptorArray;
  Matches: TCVTOOLOrbMatchArray;
  M: TCVTOOLAffineMatrix;
  SweepVals: array of Double;
  Occ, BRate, ORate: array of Double;
  RealBins, RandBins: array [0 .. HIST_BINS - 1] of Integer;
  RandDists, RealDists: array of Integer;
  QPts, TPts: TArray<TVec2>;
  BCount, OCount, Inliers, I, N, K: Integer;
  BBitRate, OBitRate, MeanReal, MeanRand, Sep: Double;
  QX, QY, TX, TY, OX, OY, DX, DY: Double;
  Perf: TCvPerfLog;
begin
  Img := nil;
  Plane := nil;
  Rot := nil;
  Small := nil;
  BView := nil;
  OView := nil;
  MatchImg := nil;
  PlaneR := nil;
  RotR := nil;
  BKeys := nil;
  QueryKeys := nil;
  RotKeys := nil;
  BDesc := nil;
  ODesc := nil;
  RotDesc := nil;
  Matches := nil;
  SweepVals := nil;
  Occ := nil;
  BRate := nil;
  ORate := nil;
  RandDists := nil;
  RealDists := nil;
  QPts := nil;
  TPts := nil;
  Perf := TCvPerfLog.Create;
  try
    Img := CvLoadImage('cvtool_surf_a.png');
    Plane := TRasterPlane8.Create;
    Plane.BuildFromRaster(Img, gmAverage);
    AddTag('Brisk');
    AddTag('Orb');

    { ---- card 1: Brisk keypoints --------------------------------------- }

    Perf.Start;
    BCount := BriskDetectAndComputePlane(Plane, BKeys, BDesc, FMaxKeyB, FLevelsB,
      FThreshB, 15);
    Perf.Stop('brisk', IntToStr(BCount) + ' keypoints');
    BView := KeyView(Plane, BKeys, CvAccentViolet);

    AddCard('Brisk: 64 byte descriptors on a FAST pyramid',
      'Keypoints on cvtool_surf_a.png at MaxFeatures ' + IntToStr(FMaxKeyB) +
      ', ' + IntToStr(FLevelsB) + ' levels, FAST threshold ' +
      IntToStr(FThreshB) + '. ' + IntToStr(BCount) + ' keypoints survived and each got a ' +
      '64 byte descriptor: 512 bit tests over offset pairs normalised by keypoint ' +
      'scale and orientation, which is why the marker circles differ in size ' +
      'across the image. Brisk aggregates a keypoint across levels instead of ' +
      'emitting one entry per level, so the count here is keypoints, not level ' +
      'duplicates.',
      IntToStr(BCount) + ' keys / 64 B',
      BView, CvAccentViolet);
    AddCardParam(CardCount - 1, 'MAXKEY', IntToStr(FMaxKeyB));
    AddCardParam(CardCount - 1, 'LEVELS', IntToStr(FLevelsB));
    AddCardParam(CardCount - 1, 'THRESH', IntToStr(FThreshB));

    { ---- card 2: Orb keypoints ----------------------------------------- }

    Perf.Start;
    OCount := OrbDetectAndComputePlane(Plane, QueryKeys, ODesc, FMaxKeyO, 1.2,
      FLevelsO, FThreshO, 31, 31, 0.04);
    Perf.Stop('orb', IntToStr(OCount) + ' keypoints');
    OView := KeyView(Plane, QueryKeys, CvAccentCyan);

    AddCard('Orb: 32 byte rBRIEF on 8 levels',
      'Same image, same FAST threshold, but Orb runs ' + IntToStr(FLevelsO) +
      ' levels at scale factor 1.2 and keeps ' + IntToStr(FMaxKeyO) +
      ' features after Harris ranking. ' + IntToStr(OCount) +
      ' keypoints, 32 bytes each. The orientation comes from the intensity ' +
      'centroid and the BRIEF pattern is rotated by it, which is where the ' +
      'direction line on every marker comes from. Half the bytes of Brisk is ' +
      'half the Hamming resolution, and the next cards measure what that costs.',
      IntToStr(OCount) + ' keys / 32 B',
      OView, CvAccentCyan);
    AddCardParam(CardCount - 1, 'OMAXKEY', IntToStr(FMaxKeyO));
    AddCardParam(CardCount - 1, 'OLEVELS', IntToStr(FLevelsO));
    AddCardParam(CardCount - 1, 'OTHRESH', IntToStr(FThreshO));

    { ---- card 3: FAST threshold sweep ---------------------------------- }

    { The full image saturates any sane cap: at 400 keypoints every threshold
      from 10 to 40 still returns the maximum, so the sweep says nothing about
      contrast. The sweep therefore runs on one pyramid level down (310 px wide,
      one quarter of the pixels) with a cap high enough that no threshold
      reaches it; then the bars measure the detector, not the cap. }
    Small := PyrDownPlane(Plane);
    SetLength(SweepVals, SWEEP_COUNT * 2);
    for I := 0 to SWEEP_COUNT - 1 do
      begin
        Perf.Start;
        SweepVals[I] := Length(BriskDetectPlane(Small, 600, 4,
          SWEEP_THRESHOLDS[I], 15));
        Perf.Stop('sweep-brisk-' + IntToStr(SWEEP_THRESHOLDS[I]),
          CvFmtInt(Round(SweepVals[I])) + ' keys');
      end;
    for I := 0 to SWEEP_COUNT - 1 do
      begin
        Perf.Start;
        SweepVals[SWEEP_COUNT + I] := Length(OrbDetectPlane(Small, 600, 1.2, 8,
          SWEEP_THRESHOLDS[I], 31, 31, 0.04));
        Perf.Stop('sweep-orb-' + IntToStr(SWEEP_THRESHOLDS[I]),
          CvFmtInt(Round(SweepVals[SWEEP_COUNT + I])) + ' keys');
      end;
    K := Round(Max(Max(SweepVals[0], SweepVals[SWEEP_COUNT - 1]),
      Max(SweepVals[SWEEP_COUNT], SweepVals[SWEEP_COUNT * 2 - 1])));

    AddCard('FAST threshold sweep at half resolution',
      'Both detectors share FAST, so one parameter drives both. The left run is ' +
      'Brisk, the right run is Orb, thresholds 10, 20, 30 and 40 from left to ' +
      'right, cap 600. Brisk: ' +
      CvFmtInt(Round(SweepVals[0])) + ', ' + CvFmtInt(Round(SweepVals[1])) + ', ' +
      CvFmtInt(Round(SweepVals[2])) + ', ' + CvFmtInt(Round(SweepVals[3])) + '. ' +
      'Orb: ' + CvFmtInt(Round(SweepVals[4])) + ', ' +
      CvFmtInt(Round(SweepVals[5])) + ', ' + CvFmtInt(Round(SweepVals[6])) + ', ' +
      CvFmtInt(Round(SweepVals[7])) + '. The run is on the pyrDown level ' +
      '(' + IntToStr(Small.Width) + ' x ' + IntToStr(Small.Height) + '), because ' +
      'at full size every threshold saturated. Even at half size this texture ' +
      'is dense enough that the two lowest thresholds still hit the cap: the ' +
      'bars only become informative from threshold 30 up, which is itself the ' +
      'answer to how much structure this photograph carries.',
      'b ' + CvFmtInt(Round(SweepVals[1])) + ' / o ' +
      CvFmtInt(Round(SweepVals[5])) + ' at T20',
      BarsChart(SweepVals, SWEEP_COUNT, CvAccentViolet, CvAccentCyan,
        Max(1.0, K * 1.05)), CvAccentLime);

    { ---- rotation setup, needed by cards 5 and 6 ----------------------- }

    M := CVTOOLRotationMatrix2D(Plane.Width / 2, Plane.Height / 2, FRotDeg, 1.0);
    Rot := WarpAffinePlane(Plane, M, Plane.Width, Plane.Height, rmNearest,
      bmConstant, 0, False);
    Perf.Start;
    OrbDetectAndComputePlane(Rot, RotKeys, RotDesc, FMaxKeyO, 1.2, FLevelsO,
      FThreshO, 31, 31, 0.04);
    Perf.Stop('orb-rotated', IntToStr(Length(RotKeys)) + ' keys');
    Perf.Start;
    Matches := MatchOrbDescriptorsHamming(ODesc, RotDesc, True, FMatchPct);
    Perf.Stop('hamming-match', IntToStr(Length(Matches)) + ' pairs');

    { ---- card 4: bit occupancy ----------------------------------------- }

    SetLength(BRate, 64);
    SetLength(ORate, 32);
    BriskOccupancy(BDesc, BRate, BBitRate);
    OrbOccupancy(ODesc, ORate, OBitRate);
    SetLength(Occ, 64 + 32);
    for I := 0 to 63 do Occ[I] := BRate[I];
    for I := 0 to 31 do Occ[64 + I] := ORate[I];

    AddCard('Bit occupancy per byte: is every bit doing work?',
      'Average number of set bits per byte position across all descriptors, on a ' +
      '0..8 axis where 4 is the ideal. The left 64 bars are Brisk, the right 32 ' +
      'are Orb. Overall set rate: Brisk ' + CvFmtFloat(BBitRate * 100, 1) +
      ' percent, Orb ' + CvFmtFloat(OBitRate * 100, 1) + ' percent. A position ' +
      'pinned near 0 or near 8 would add the same constant to every Hamming ' +
      'distance and waste one of the 512 or 256 comparisons.',
      'bits set  ' + CvFmtFloat(BBitRate * 100, 0) + '% / ' +
      CvFmtFloat(OBitRate * 100, 0) + '%',
      BarsChart(Occ, 64, CvAccentViolet, CvAccentCyan, 8.0), CvAccentBlue);

    { ---- card 5: the Hamming gap --------------------------------------- }

    { Random pairs are built by offsetting the descriptor list by half its
      length: every descriptor is compared with a keypoint from the other side of
      the image, which is the definition of an unrelated pair. Using the same
      64 bit threshold as the matcher keeps both populations on one axis. }
    N := Length(ODesc);
    SetLength(RandDists, N);
    MeanRand := 0;
    for I := 0 to N - 1 do
      begin
        RandDists[I] := OrbDescriptorDistance(ODesc[I],
          ODesc[(I + N div 2) mod N]);
        MeanRand := MeanRand + RandDists[I];
      end;
    if N > 0 then MeanRand := MeanRand / N;
    FillHistogram(RandDists, RandBins);

    SetLength(RealDists, Length(Matches));
    MeanReal := 0;
    for I := 0 to High(Matches) do
      begin
        RealDists[I] := Matches[I].Distance;
        MeanReal := MeanReal + RealDists[I];
      end;
    if Length(Matches) > 0 then
        MeanReal := MeanReal / Length(Matches);
    FillHistogram(RealDists, RealBins);
    if MeanRand > 0 then Sep := 1 - MeanReal / MeanRand else Sep := 0;

    AddCard('Hamming distance: true pairs against random pairs',
      'One Orb descriptor set, two populations, 256 bit vectors on a 0..256 ' +
      'axis. In each bin the left bar is the ' + CvFmtFloat(FRotDeg, 0) +
      ' degree rotation matches and the ' +
      'right bar is every descriptor against one from the other side of the ' +
      'image. Mean true distance ' + CvFmtFloat(MeanReal, 1) + ', mean random ' +
      CvFmtFloat(MeanRand, 1) + ', separation ' + CvFmtFloat(Sep * 100, 1) +
      ' percent. If the two bells overlapped, MaxDistance ' +
      IntToStr(FMatchPct) + ' would be a guess ' +
      'and the matcher would be noise.',
      'true ' + CvFmtFloat(MeanReal, 0) + ' vs rand ' + CvFmtFloat(MeanRand, 0),
      TwoSeriesChart(RealBins, RandBins, CvAccentLime, CvAccentRose),
      CvAccentLime);
    AddCardParam(CardCount - 1, 'MATCHPCT', IntToStr(FMatchPct));

    { ---- card 6: rotation 15 degrees ----------------------------------- }

    SetLength(QPts, Length(Matches));
    SetLength(TPts, Length(Matches));
    Inliers := 0;
    for I := 0 to High(Matches) do
      begin
        QX := QueryKeys[Matches[I].QueryIndex].X;
        QY := QueryKeys[Matches[I].QueryIndex].Y;
        TX := RotKeys[Matches[I].TrainIndex].X;
        TY := RotKeys[Matches[I].TrainIndex].Y;
        QPts[I] := Vec2(QX, QY);
        TPts[I] := Vec2(TX, TY);
        { The rotation was applied to the whole plane about its centre, so the
          same matrix predicts where each query keypoint must land; a match that
          does not land there is wrong no matter how small its Hamming distance. }
        ApplyAffine(M, QX, QY, OX, OY);
        DX := OX - TX;
        DY := OY - TY;
        if Sqrt(DX * DX + DY * DY) <= INLIER_PX then
            Inc(Inliers);
      end;

    PlaneR := Plane.ToRaster;
    RotR := Rot.ToRaster;
    MatchImg := CvMatchCanvas(PlaneR, RotR, QPts, TPts, CvAccentLime, 120);

    { The title budget is about 40 characters at 16 pt; a longer line is
      ellipsised by the layout, so the claim is kept short and the detail moved
      into the body. }
    AddCard('Rotated ' + CvFmtFloat(FRotDeg, 0) + ' degrees: inliers, not pairs',
      'The query is cvtool_surf_a.png, the train is the same picture rotated ' +
      CvFmtFloat(FRotDeg, 0) + ' degrees about its centre. Cross checked ' +
      'matching gives ' +
      IntToStr(Length(Matches)) + ' pairs, and ' + IntToStr(Inliers) + ' of them ' +
      '(' + CvFmtFloat(Inliers / Max(1, Length(Matches)) * 100, 1) + ' percent) ' +
      'land within ' + CvFmtFloat(INLIER_PX, 0) + ' px of the position the ' +
      'rotation predicts, which is the real test of an oriented descriptor. The ' +
      'rest are the usual repetitive texture mistakes; a RANSAC stage would ' +
      'remove them, and this count is what tells you how much work is left for ' +
      'it.',
      IntToStr(Inliers) + '/' + IntToStr(Length(Matches)) + ' inliers',
      MatchImg, CvAccentRose);
    AddCardParam(CardCount - 1, 'ANGLE', CvFmtFloat(FRotDeg, 0));

    AddMetric('BRISK_KEYS', IntToStr(BCount));
    AddMetric('ORB_KEYS', IntToStr(OCount));
    AddMetric('BRISK_BYTES', '64');
    AddMetric('ORB_BYTES', '32');
    AddMetric('BRISK_BIT_RATE_PCT', CvFmtFloat(BBitRate * 100, 2));
    AddMetric('ORB_BIT_RATE_PCT', CvFmtFloat(OBitRate * 100, 2));
    AddMetric('HAMMING_TRUE_MEAN', CvFmtFloat(MeanReal, 2));
    AddMetric('HAMMING_RAND_MEAN', CvFmtFloat(MeanRand, 2));
    AddMetric('HAMMING_SEPARATION_PCT', CvFmtFloat(Sep * 100, 2));
    AddMetric('ROT_MATCHES', IntToStr(Length(Matches)));
    AddMetric('ROT_INLIERS', IntToStr(Inliers));
    AddMetric('ROT_INLIER_PCT', CvFmtFloat(Inliers / Max(1, Length(Matches)) * 100, 1));
    AddMetric('SWEEP_BRISK', CvFmtInt(Round(SweepVals[0])) + ',' +
      CvFmtInt(Round(SweepVals[1])) + ',' + CvFmtInt(Round(SweepVals[2])) + ',' +
      CvFmtInt(Round(SweepVals[3])));
    AddMetric('SWEEP_ORB', CvFmtInt(Round(SweepVals[4])) + ',' +
      CvFmtInt(Round(SweepVals[5])) + ',' + CvFmtInt(Round(SweepVals[6])) + ',' +
      CvFmtInt(Round(SweepVals[7])));
    AddMetric('ROT_DEGREES', IntToStr(ROT_DEGREES));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));

    AddNote('Both families are FAST based, so the sweep compares descriptor ' +
      'pipelines, not detectors: the keypoint sets differ only in how each unit ' +
      'ranks and caps them.');
    AddNote('Bit occupancy is measured on every descriptor byte rather than ' +
      'inferred from the mean Hamming distance, because a dead bit is invisible ' +
      'in a distance histogram.');
  finally
    DisposeObject(Img);
    DisposeObject(Plane);
    DisposeObject(Rot);
    DisposeObject(Small);
    if PlaneR <> nil then DisposeObject(PlaneR);
    if RotR <> nil then DisposeObject(RotR);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV619Page.Create;
end;

end.
