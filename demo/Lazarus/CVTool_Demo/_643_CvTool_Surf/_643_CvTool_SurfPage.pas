unit _643_CvTool_SurfPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  SURF is controlled by four knobs that are rarely documented together: the
  Hessian threshold, the octave count, the layers per octave and the Upright
  flag. This page sweeps each one on a fixed plate, then measures what the
  orientation model and the extended descriptor actually buy under a 20 degree
  rotation. }


{
  Ported from S:\CVTool_Demo\_643_CvTool_Surf\CV643Page.pas.  What changed:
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
  Z.Core, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Surf;

type
  TCV643Page = class(TCVPage)
  private
    FThrMax: Integer;
    FOctMax: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G643ThrMax: Integer;
  G643OctMax: Integer;

procedure TCV643Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'THRMAX') then
    begin
      FThrMax := EnsureRange(StrToIntDef(V, 400), 120, 900);
      G643ThrMax := FThrMax;
    end
  else if SameText(Name, 'OCTMAX') then
    begin
      FOctMax := EnsureRange(StrToIntDef(V, 4), 2, 6);
      G643OctMax := FOctMax;
    end;
end;

{ ---- helpers ------------------------------------------------------------ }

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Frame(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

{ Nearest copy of a plane into a card panel. The keypoint rings are drawn
  afterwards in panel space, so the pixels only need to be recognisable. }
procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1, Y1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      Y1 := Base - HH;
      for Y := Y1 to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ Keypoint rings in panel space: radius follows Size halved and clamped, so a
  detector that reports scale is seen to report it. Step decimates the set
  because hundreds of overlapping rings read as noise. }
procedure DrawKeys(const Patch: TMRaster; const Plane: TRasterPlane8;
  const X0, Y0, W, H: Integer; const Keys: TCVTOOLKeyPointArray;
  const Step: Integer);
var
  Pen: TCvPen;
  I, Oc: Integer;
  R, SX, SY: Double;
  Cols: array[0..2] of TRColor;
begin
  Cols[0] := CvAccentCyan;
  Cols[1] := CvAccent;
  Cols[2] := CvAccentViolet;
  BlitPlane(Patch, Plane, X0, Y0, W, H);
  SX := W / Plane.Width;
  SY := H / Plane.Height;
  Pen := TCvPen.Create(Patch);
  try
    I := 0;
    while I <= High(Keys) do
      begin
        Oc := Keys[I].Octave;
        if Oc < 0 then
            Oc := 0;
        R := Keys[I].Size / 2;
        if R < 1.5 then
            R := 1.5;
        if R > 8 then
            R := 8;
        Pen.Circle(X0 + Keys[I].X * SX, Y0 + Keys[I].Y * SY, R, Cols[Oc mod 3], 1.4);
        Inc(I, Step);
      end;
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ SURF returns its keypoints sorted by response, so the first N are the
  strongest ones. Brute force matching on a thousand descriptors is a second
  per call; the strongest four hundred carry the same geometry story. }
procedure TopSet(const Keys: TCVTOOLKeyPointArray; const Desc: TCVTOOLDescriptorArray;
  const N: Integer; out TopKeys: TCVTOOLKeyPointArray;
  out TopDesc: TCVTOOLDescriptorArray);
var
  I, M: Integer;
begin
  M := Length(Keys);
  if N < M then
      M := N;
  if Length(Desc) < M then
      M := Length(Desc);
  SetLength(TopKeys, M);
  SetLength(TopDesc, M);
  for I := 0 to M - 1 do
    begin
      TopKeys[I] := Keys[I];
      TopDesc[I] := Desc[I];
    end;
end;

{ Counts the L2 pairs that are geometrically right: rotate the query point by
  the known motion about the plate centre and require the train point to land
  within Tol pixels. This is the only honest way to call a match correct. }
function InlierPairs(const KeysA, KeysB: TCVTOOLKeyPointArray;
  const Matches: TCVTOOLDMatchArray; const AngleDeg, Scale, Tol: Double;
  const CX, CY: Double): Integer;
var
  I: Integer;
  CA, SA, AX, AY, EX, EY: Double;
begin
  Result := 0;
  CA := Cos(AngleDeg * Pi / 180);
  SA := Sin(AngleDeg * Pi / 180);
  for I := 0 to High(Matches) do
    begin
      AX := (KeysA[Matches[I].QueryIndex].X - CX) * Scale;
      AY := (KeysA[Matches[I].QueryIndex].Y - CY) * Scale;
      EX := CX + AX * CA - AY * SA;
      EY := CY + AX * SA + AY * CA;
      if Sqr(EX - KeysB[Matches[I].TrainIndex].X) +
        Sqr(EY - KeysB[Matches[I].TrainIndex].Y) <= Sqr(Tol) then
          Inc(Result);
    end;
end;

{ ---- card 1: Hessian threshold ------------------------------------------ }

procedure BuildThresholdCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Th: array[0..3] of Double;
  Counts: array[0..3] of Double;
  Keys: array[0..3] of TCVTOOLKeyPointArray;
  Names: array[0..3] of string;
  I, Index: Integer;
begin
  Th[0] := 50; Th[1] := 100; Th[2] := 200; Th[3] := G643ThrMax;
  for Index := 0 to 3 do
    begin
      Perf.Start;
      Keys[Index] := SurfDetectPlane(Plane, Th[Index], 4, 2, False);
      Perf.Stop('th' + IntToStr(Round(Th[Index])),
        IntToStr(Length(Keys[Index])) + ' keys');
      Counts[Index] := Length(Keys[Index]);
      Names[Index] := IntToStr(Round(Th[Index]));
      Page.AddMetric('KEYS_H' + IntToStr(Round(Th[Index])), CvFmtFloat(Counts[Index], 0));
    end;

  ClearPatch(Patch);
  DrawKeys(Patch, Plane, 4, 22, 100, 100, Keys[1], 8);
  DrawKeys(Patch, Plane, 110, 22, 100, 100, Keys[2], 6);
  DrawKeys(Patch, Plane, 216, 22, 100, 100, Keys[3], 4);
  Patch.DrawText('100', 4, 4, 9, CvMuted);
  Patch.DrawText('200', 110, 4, 9, CvMuted);
  Patch.DrawText(IntToStr(Round(Th[3])), 216, 4, 9, CvMuted);
  Patch.DrawText('keys ' + CvFmtFloat(Counts[1], 0) + ' / ' + CvFmtFloat(Counts[2], 0) +
    ' / ' + CvFmtFloat(Counts[3], 0), 4, 132, 9, CvAccentCyan);
  Patch.DrawText('threshold 50 already gives ' + CvFmtFloat(Counts[0], 0) + ' keys', 4,
    144, 9, CvDim);
  Page.AddCard('The threshold is a response floor, not a count',
    'SURF keeps a point when the scale normalised Hessian determinant beats the ' +
    'threshold. Doubling it does not halve the set: 50/100/200/400 gives ' +
    CvFmtFloat(Counts[0], 0) + '/' + CvFmtFloat(Counts[1], 0) + '/' +
    CvFmtFloat(Counts[2], 0) + '/' + CvFmtFloat(Counts[3], 0) +
    ', so the survivors sit on the strongest blobs.',
    CvFmtFloat(Counts[1], 0) + ' at 100', Patch, CvAccentBlue);
  Page.AddCardParam(Page.CardCount - 1, 'THRMAX', IntToStr(G643ThrMax));
end;

{ ---- card 2: octaves ---------------------------------------------------- }

procedure BuildOctaveCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Octs: array[0..2] of Integer;
  Counts, Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Keys: TCVTOOLKeyPointArray;
  I: Integer;
begin
  Octs[0] := 2; Octs[1] := 3; Octs[2] := G643OctMax;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      Perf.Start;
      Keys := SurfDetectPlane(Plane, 100, Octs[I], 2, False);
      Perf.Stop('oct' + IntToStr(Octs[I]), IntToStr(Length(Keys)) + ' keys');
      Counts[I] := Length(Keys);
      Ms[I] := Perf.ByName('oct' + IntToStr(Octs[I])).Milliseconds;
      Names[I] := IntToStr(Octs[I]);
      Page.AddMetric('KEYS_OCT' + IntToStr(Octs[I]), CvFmtFloat(Counts[I], 0));
      Page.AddMetric('OCT' + IntToStr(Octs[I]) + '_MS', CvFmtFloat(Ms[I], 1));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Counts, Names, Cols, 92, 58, 52, 86, 56, 0);
  Patch.DrawText('keys at threshold 100, two layers per octave', 4, 130, 9, CvDim);
  Patch.DrawText('cost ' + CvFmtFloat(Ms[0], 0) + ' / ' + CvFmtFloat(Ms[1], 0) + ' / ' +
    CvFmtFloat(Ms[2], 0) + ' ms', 4, 142, 9, CvAccentCyan);
  Page.AddCard('Each octave adds a scale band, not a retry',
    'One octave spans a factor two in blob size, so 2 -> 4 octaves adds the large ' +
    'blobs a 512 pixel plate can still hold. The cost stays ' +
    'close to a second because the top octaves see a quarter of the pixels each.',
    CvFmtFloat(Counts[2], 0) + ' at ' + IntToStr(Octs[2]) + ' octaves', Patch,
    CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'OCTMAX', IntToStr(G643OctMax));
end;

{ ---- card 3: layers per octave ------------------------------------------ }

procedure BuildLayerCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Layers: array[0..2] of Integer;
  Counts, Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Keys: TCVTOOLKeyPointArray;
  I: Integer;
begin
  Layers[0] := 1; Layers[1] := 2; Layers[2] := 3;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan; Cols[2] := CvAccentViolet;
  for I := 0 to 2 do
    begin
      Perf.Start;
      Keys := SurfDetectPlane(Plane, 100, 4, Layers[I], False);
      Perf.Stop('lay' + IntToStr(Layers[I]), IntToStr(Length(Keys)) + ' keys');
      Counts[I] := Length(Keys);
      Ms[I] := Perf.ByName('lay' + IntToStr(Layers[I])).Milliseconds;
      Names[I] := IntToStr(Layers[I]);
      Page.AddMetric('KEYS_LAY' + IntToStr(Layers[I]), CvFmtFloat(Counts[I], 0));
      Page.AddMetric('LAY' + IntToStr(Layers[I]) + '_MS', CvFmtFloat(Ms[I], 1));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Counts, Names, Cols, 92, 58, 52, 86, 56, 0);
  Patch.DrawText('keys at threshold 100, four octaves', 4, 130, 9, CvDim);
  Patch.DrawText('cost ' + CvFmtFloat(Ms[0], 0) + ' / ' + CvFmtFloat(Ms[1], 0) + ' / ' +
    CvFmtFloat(Ms[2], 0) + ' ms', 4, 142, 9, CvAccentCyan);
  Page.AddCard('Layers sample the scale axis more finely',
    'More layers per octave means the determinant is probed at closer scales, so ' +
    'blobs that fall between two layers stop being missed. The count moves a few ' +
    'percent per layer while the cost moves by one layer share.',
    CvFmtFloat(Counts[2], 0) + ' at 3 layers', Patch, CvAccentViolet);
end;

{ ---- card 4: orientation ------------------------------------------------ }

procedure BuildOrientationCard(const Page: TCVPage; const PlaneA, PlaneB: TRasterPlane8;
  const Patch: TMRaster);
var
  KeysA, KeysB, KeysAU, KeysBU: TCVTOOLKeyPointArray;
  DescA, DescB, DescAU, DescBU: TCVTOOLDescriptorArray;
  KA, KB, KAU, KBU: TCVTOOLKeyPointArray;
  DA, DB, DAU, DBU: TCVTOOLDescriptorArray;
  Matches, MatchesU: TCVTOOLDMatchArray;
  Oriented, Upright, OrientedIn, UprightIn: Integer;
  Values: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  CX, CY: Double;
begin
  CX := PlaneA.Width / 2;
  CY := PlaneA.Height / 2;
  SurfDetectAndComputePlane(PlaneA, 100, 4, 2, False, False, KeysA, DescA);
  SurfDetectAndComputePlane(PlaneB, 100, 4, 2, False, False, KeysB, DescB);
  SurfDetectAndComputePlane(PlaneA, 100, 4, 2, False, True, KeysAU, DescAU);
  SurfDetectAndComputePlane(PlaneB, 100, 4, 2, False, True, KeysBU, DescBU);

  TopSet(KeysA, DescA, 400, KA, DA);
  TopSet(KeysB, DescB, 400, KB, DB);
  TopSet(KeysAU, DescAU, 400, KAU, DAU);
  TopSet(KeysBU, DescBU, 400, KBU, DBU);

  Matches := MatchDescriptorsL2(DA, DB, True);
  MatchesU := MatchDescriptorsL2(DAU, DBU, True);
  Oriented := Length(Matches);
  Upright := Length(MatchesU);
  OrientedIn := InlierPairs(KA, KB, Matches, 20, 1.0, 3, CX, CY);
  UprightIn := InlierPairs(KAU, KBU, MatchesU, 20, 1.0, 3, CX, CY);

  Page.AddMetric('MATCH_ORIENTED', IntToStr(Oriented));
  Page.AddMetric('MATCH_UPRIGHT', IntToStr(Upright));
  Page.AddMetric('INLIER_ORIENTED', IntToStr(OrientedIn));
  Page.AddMetric('INLIER_UPRIGHT', IntToStr(UprightIn));
  Page.AddMetric('INLIER_PCT_ORIENTED', CvFmtFloat(OrientedIn * 100 / Max(1, Oriented), 1));
  Page.AddMetric('INLIER_PCT_UPRIGHT', CvFmtFloat(UprightIn * 100 / Max(1, Upright), 1));

  Values[0] := OrientedIn * 100 / Max(1, Oriented);
  Values[1] := UprightIn * 100 / Max(1, Upright);
  Names[0] := 'oriented';
  Names[1] := 'upright';
  Cols[0] := CvAccentGreen;
  Cols[1] := CvAccentRose;

  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 92, 58, 66, 120, 58, 1);
  Patch.DrawText('pairs landing within 3 px of the truth, percent', 4, 130,
    9, CvDim);
  Patch.DrawText(IntToStr(OrientedIn) + ' of ' + IntToStr(Oriented) + ' vs ' +
    IntToStr(UprightIn) + ' of ' + IntToStr(Upright) + ' pairs', 4, 142, 9,
    CvAccentCyan);
  Page.AddCard('Upright is cheaper and rotation blind',
    'Upright=True skips the orientation histogram and builds the descriptor in ' +
    'the image frame. Under a 20 degree rotation the same patch produces a ' +
    'different vector, so the correct pairs are outvoted by wrong ones.',
    CvFmtFloat(Values[1], 1) + ' % upright', Patch, CvAccentRose);
end;

{ ---- card 5: extended descriptor ---------------------------------------- }

procedure BuildExtendedCard(const Page: TCVPage; const PlaneA, PlaneB: TRasterPlane8;
  const Patch: TMRaster);
var
  Keys, KA, KB: TCVTOOLKeyPointArray;
  Desc64, Desc128, DescB64, DescB128: TCVTOOLDescriptorArray;
  DA, DB: TCVTOOLDescriptorArray;
  M64, M128: TCVTOOLDMatchArray;
  N64, N128, I: Integer;
  NormLo, NormHi, V: Double;
  Values: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  SurfDetectAndComputePlane(PlaneA, 100, 4, 2, False, False, Keys, Desc64);
  SurfDetectAndComputePlane(PlaneB, 100, 4, 2, False, False, Keys, DescB64);
  SurfDetectAndComputePlane(PlaneA, 100, 4, 2, True, False, Keys, Desc128);
  SurfDetectAndComputePlane(PlaneB, 100, 4, 2, True, False, Keys, DescB128);

  TopSet(Keys, Desc64, 400, KA, DA);
  TopSet(Keys, DescB64, 400, KB, DB);
  M64 := MatchDescriptorsL2(DA, DB, True);
  TopSet(Keys, Desc128, 400, KA, DA);
  TopSet(Keys, DescB128, 400, KB, DB);
  M128 := MatchDescriptorsL2(DA, DB, True);
  N64 := Length(Desc64);
  N128 := Length(Desc128);

  NormLo := 1E9; NormHi := 0;
  for I := 0 to High(Desc128) do
    begin
      V := DescriptorNorm(Desc128[I]);
      if V < NormLo then
          NormLo := V;
      if V > NormHi then
          NormHi := V;
    end;

  Page.AddMetric('DESC64_PAIRS', IntToStr(Length(M64)));
  Page.AddMetric('DESC128_PAIRS', IntToStr(Length(M128)));
  Page.AddMetric('DESC64_COUNT', IntToStr(N64));
  Page.AddMetric('DESC128_COUNT', IntToStr(N128));
  Page.AddMetric('DESC128_NORM_LO', CvFmtFloat(NormLo, 4));
  Page.AddMetric('DESC128_NORM_HI', CvFmtFloat(NormHi, 4));

  Values[0] := Length(M64);
  Values[1] := Length(M128);
  Names[0] := '64 bin';
  Names[1] := '128 bin';
  Cols[0] := CvAccentCyan;
  Cols[1] := CvAccentGreen;

  ClearPatch(Patch);
  BarPlot(Patch, Values, Names, Cols, 84, 50, 74, 110, 54, 0);
  Patch.DrawText('cross checked L2 pairs, identical keypoint set', 4, 126, 9, CvDim);
  Patch.DrawText('unit length check on the 128 bin set: ' + CvFmtFloat(NormLo, 3) + '..' +
    CvFmtFloat(NormHi, 3), 4, 138, 9, CvAccentCyan);
  Patch.DrawText('both descriptor lengths are contractually unit vectors', 4, 150, 9,
    CvDim);
  Page.AddCard('Extended doubles the bins and the price',
    'Extended=True splits each of the 64 cells into sign pairs, so a descriptor ' +
    'holds 128 floats and every comparison costs twice as much. The keypoint ' +
    'set does not change; only the descriptor does.',
    IntToStr(N128) + ' floats per key', Patch, CvAccentGreen);
end;

{ ---- card 6: cost ------------------------------------------------------- }

{ Reuses the three detections already timed by card 1: measuring the same call
  twice in one page produces two different numbers, which is worse than no
  number. }
procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster;
  const Perf: TCvPerfLog);
var
  Ths: array[0..2] of Double;
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  I: Integer;
begin
  Ths[0] := 50; Ths[1] := 100; Ths[2] := 400;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      Ms[I] := Perf.ByName('th' + IntToStr(Round(Ths[I]))).Milliseconds;
      Names[I] := IntToStr(Round(Ths[I]));
      Page.AddMetric('DETECT_MS_H' + IntToStr(Round(Ths[I])), CvFmtFloat(Ms[I], 1));
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 92, 58, 52, 86, 56, 0);
  Patch.DrawText('ms per detect, 512 square, four octaves', 4, 132, 9, CvDim);
  Patch.DrawText('threshold trims keypoints, it does not trim the pyramid', 4, 144,
    9, CvAccentCyan);
  Page.AddCard('A high threshold saves keypoints, not time',
    'Detection builds the whole scale space before the threshold is applied, so ' +
    'raising it from 50 to 400 removes most of the keypoints while the clock ' +
    'moves from ' + CvFmtFloat(Ms[0], 0) + ' to ' + CvFmtFloat(Ms[2], 0) +
    ' ms. Only the descriptor half of the pass gets cheaper.',
    CvFmtFloat(Ms[0], 0) + ' to ' + CvFmtFloat(Ms[2], 0) + ' ms', Patch, CvAccentRose);
end;

procedure TCV643Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  PlaneA, PlaneB: TRasterPlane8;
  M: TCVTOOLAffineMatrix;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil;
  Photo := nil;
  PlaneA := nil;
  PlaneB := nil;
  Perf := TCvPerfLog.Create;
  try
    { Lena is the fixed reference plate of the suite: 512 square, enough texture
      for a few hundred SURF keys, and small enough that a dozen sweeps of the
      detector still fit in a demo run. }
    Photo := CvLoadImage('cvtool_lena.png');
    PlaneA := TRasterPlane8.Create;
    PlaneA.BuildFromRaster(Photo, gmLuma);

    M := CVTOOLRotationMatrix2D(PlaneA.Width / 2, PlaneA.Height / 2, 20, 1.0);
    Photo := WarpAffineRaster(Photo, M, PlaneA.Width, PlaneA.Height, rmLinear,
      bmConstant, RColor(0, 0, 0), True);
    PlaneB := TRasterPlane8.Create;
    PlaneB.BuildFromRaster(Photo, gmLuma);

    NewPatch; BuildThresholdCard(Self, PlaneA, Patch, Perf);
    NewPatch; BuildOctaveCard(Self, PlaneA, Patch, Perf);
    NewPatch; BuildLayerCard(Self, PlaneA, Patch, Perf);
    NewPatch; BuildOrientationCard(Self, PlaneA, PlaneB, Patch);
    NewPatch; BuildExtendedCard(Self, PlaneA, PlaneB, Patch);
    NewPatch; BuildCostCard(Self, Patch, Perf);

    AddNote('SurfDetectPlane(Src, HessianThreshold, Octaves, OctaveLayers, Upright) returns keypoints; SurfDetectAndComputePlane adds the descriptors.');
    AddNote('Ring radius on card 1 is the keypoint Size halved and clamped, so the octave is visible instead of implied.');
    AddNote('The motion used by cards 4 and 5 is a 20 degree rotation about the plate centre through WarpAffineRaster.');
  finally
    Perf.Free;
    if PlaneB <> nil then PlaneB.Free;
    if PlaneA <> nil then PlaneA.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV643Page.Create;
begin
  inherited Create('_643_CvTool_Surf', 'SURF: threshold, octaves and invariance',
    'Hessian threshold, octave ladder, Upright rotation blindness and the extended descriptor, all measured.');
  FThrMax := 400;
  FOctMax := 4;
  G643ThrMax := 400;
  G643OctMax := 4;
end;

function CreatePage: TCVPage;
begin
  Result := TCV643Page.Create;
end;

end.
