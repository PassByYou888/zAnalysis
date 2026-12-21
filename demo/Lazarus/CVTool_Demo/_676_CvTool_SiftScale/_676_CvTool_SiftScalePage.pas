unit _676_CvTool_SiftScalePage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  SIFT is a detector and a descriptor bolted together. The detector answers
  three questions per key - where, at what scale, at what orientation - and
  the descriptor turns the answer into 128 numbers that survive scale and
  rotation. This page measures each of those claims on synthetic shapes. }


{
  Ported from S:\CVTool_Demo\_676_CvTool_SiftScale\CV676Page.pas.  What changed:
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
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Features,
  Z.MemoryRaster.CVTOOL.Sift;

type
  TCV676Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

uses
  Windows;

var
  { Live values: the scale of card 1's large scene, and card 3's feature cap. }
  G676Big: Integer;
  G676MaxFeat: Integer;

procedure TCV676Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'BIGSCALE') then
    G676Big := EnsureRange(StrToIntDef(V, 4), 1, 6)
  else if SameText(Name, 'MAXFEAT') then
    G676MaxFeat := EnsureRange(StrToIntDef(V, 3), 1, 40);
end;

function Qpc: Int64;
begin
  QueryPerformanceCounter(Result);
end;

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      if (X >= 0) and (X < Dst.Width) then
          Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      for Y := Base - HH to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ ---- the synthetic scene ------------------------------------------------ }

procedure FillBox(const P: TRasterPlane8; const X0, Y0, W, H: Integer;
  const V: Byte);
var
  X, Y: Integer;
begin
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      if (X >= 0) and (Y >= 0) and (X < P.Width) and (Y < P.Height) then
          P.Pixel[X, Y] := V;
end;

procedure FillDisc(const P: TRasterPlane8; const CX, CY, R: Integer;
  const V: Byte);
var
  X, Y: Integer;
begin
  for Y := CY - R to CY + R do
    for X := CX - R to CX + R do
      if (X >= 0) and (Y >= 0) and (X < P.Width) and (Y < P.Height) then
        if Sqr(X - CX) + Sqr(Y - CY) <= R * R then
            P.Pixel[X, Y] := V;
end;

{ The same scene at two sizes: a 20 px square, a 9 px disc and a bar, all
  multiplied by Scale. }
function Scene(const Scale: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(80 * Scale, 60 * Scale, 20);
  FillBox(Result, 10 * Scale, 8 * Scale, 20 * Scale, 20 * Scale, 235);
  FillDisc(Result, 56 * Scale, 42 * Scale, 9 * Scale, 210);
  FillBox(Result, 30 * Scale, 44 * Scale, 14 * Scale, 6 * Scale, 170);
end;

{ The key that sits closest to the square's centre and answers strongest. }
function BestKey(const Keys: TCVTOOLKeyPointArray; const X, Y: Double;
  const Radius: Double): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(Keys) do
    if (Abs(Keys[I].X - X) <= Radius) and (Abs(Keys[I].Y - Y) <= Radius) then
      if (Result < 0) or (Keys[I].Size > Keys[Result].Size) then
          Result := I;
end;

{ ---- card 1: the key reports its scale ---------------------------------- }

function DistinctSizes(const Keys: TCVTOOLKeyPointArray): Integer;
var
  I, J: Integer;
  S: Double;
  Seen: Boolean;
begin
  Result := 0;
  for I := 0 to High(Keys) do
    begin
      S := Round(Keys[I].Size * 10) / 10;
      Seen := False;
      for J := 0 to I - 1 do
        if Round(Keys[J].Size * 10) / 10 = S then
            Seen := True;
      if not Seen then
          Inc(Result);
    end;
end;

procedure BuildScaleCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  KA, KB: TCVTOOLKeyPointArray;
  DA, DB: TCVTOOLSiftDescriptorArray;
  I, NDistinct: Integer;
  SMin, SMax: Double;
begin
  A := Scene(1);
  B := Scene(G676Big);
  SiftDetectAndComputePlane(A, KA, DA);
  SiftDetectAndComputePlane(B, KB, DB);

  SMin := 0; SMax := 0;
  NDistinct := DistinctSizes(KB);
  for I := 0 to High(KB) do
    begin
      if (I = 0) or (KB[I].Size < SMin) then
          SMin := KB[I].Size;
      if KB[I].Size > SMax then
          SMax := KB[I].Size;
    end;

  Page.AddMetric('KEYS_80X60', CvFmtInt(Length(KA)));
  Page.AddMetric('SIZES_80X60', CvFmtInt(DistinctSizes(KA)));
  Page.AddMetric('KEYS_320X240', CvFmtInt(Length(KB)));
  Page.AddMetric('SIZES_320X240', CvFmtInt(NDistinct));
  Page.AddMetric('SIZE_MIN_LARGE', CvFmtFloat(SMin, 2));
  Page.AddMetric('SIZE_MAX_LARGE', CvFmtFloat(SMax, 2));

  ClearPatch(Patch);
  Patch.DrawText('the same scene at 80x60 and 320x240', 6, 10, 9, CvMuted);
  Patch.DrawText('small frame: ' + CvFmtInt(Length(KA)) + ' keys, ' +
    CvFmtInt(DistinctSizes(KA)) + ' distinct sizes', 6, 30, 9, CvAccentRose);
  Patch.DrawText('large frame: ' + CvFmtInt(Length(KB)) + ' keys, ' +
    CvFmtInt(NDistinct) + ' distinct sizes', 6, 44, 9, CvAccentGreen);
  Patch.DrawText('size is the level the peak was found', 6, 66, 9, CvDim);
  Patch.DrawText('at, so the big frame reaches features', 6, 80, 9, CvDim);
  Patch.DrawText('a small frame cannot resolve', 6, 94, 9, CvDim);
  Patch.DrawText('largest frame: ' + CvFmtFloat(SMin, 1) + ' to ' +
    CvFmtFloat(SMax, 1) + ' px', 6, 118, 9, CvAccentCyan);
  Patch.DrawText('so a scale gate needs enough pixels', 6, 140, 9, CvMuted);
  Page.AddCard('The key reports the scale it found',
    'Size is a real measurement; how many levels exist depends on the frame.',
    CvFmtInt(NDistinct) + ' sizes', Patch, CvAccentCyan);
end;
{ ---- card 2: the descriptor survives the scale --------------------------- }

procedure BuildDescCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  KA, KB: TCVTOOLKeyPointArray;
  DA, DB: TCVTOOLSiftDescriptorArray;
  IA, IB, Other, I, J: Integer;
  Same, Elsewhere, NMin, NMax, N, Best, D: Double;
begin
  A := Scene(1);
  B := Scene(2);
  SiftDetectAndComputePlane(A, KA, DA);
  SiftDetectAndComputePlane(B, KB, DB);

  Same := -1; Elsewhere := 0; NMin := 1E9; NMax := 0;
  for I := 0 to High(DA) do
    begin
      N := 0;
      for J := 0 to High(DA[I]) do
          N := N + Sqr(DA[I][J]);
      N := Sqrt(N);
      NMin := Math.Min(NMin, N);
      NMax := Math.Max(NMax, N);
    end;
  if Length(DA) = 0 then
      NMin := 0;

  IA := BestKey(KA, 20, 18, 14);
  IB := BestKey(KB, 40, 36, 28);
  if (IA >= 0) and (IB >= 0) then
      Same := SiftDescriptorDistance(DA[IA], DB[IB]);

  { The key furthest from the square stands in for a different feature. }
  Other := -1;
  if IA >= 0 then
    begin
      Best := -1;
      for I := 0 to High(KA) do
        begin
          D := Sqr(KA[I].X - 20) + Sqr(KA[I].Y - 18);
          if D > Best then
            begin
              Best := D;
              Other := I;
            end;
        end;
      if Other >= 0 then
          Elsewhere := SiftDescriptorDistance(DA[IA], DA[Other]);
    end;

  Page.AddMetric('D_SAME_SCALE', CvFmtFloat(Same, 6));
  Page.AddMetric('D_OTHER_KEY', CvFmtFloat(Elsewhere, 4));
  Page.AddMetric('DESC_NORM_MIN', CvFmtFloat(NMin, 6));
  Page.AddMetric('DESC_NORM_MAX', CvFmtFloat(NMax, 6));

  ClearPatch(Patch);
  Patch.DrawText('square key, 1x versus 2x image', 6, 10, 9, CvMuted);
  Patch.DrawText('same feature   ' + CvFmtFloat(Same, 4) + ' away', 6, 30, 9,
    CvAccentGreen);
  Patch.DrawText('other feature  ' + CvFmtFloat(Elsewhere, 3) + ' away', 6, 44, 9,
    CvAccentRose);
  Patch.DrawText('every descriptor is a unit vector:', 6, 68, 9, CvDim);
  Patch.DrawText('length ' + CvFmtFloat(NMin, 4) + ' to ' + CvFmtFloat(NMax, 4),
    6, 82, 9, CvAccentCyan);
  Patch.DrawText('so the distance is a cosine, and no', 6, 104, 9, CvDim);
  Patch.DrawText('pair is further apart than 1.414', 6, 118, 9, CvDim);
  Patch.DrawText('a 0.3 gate means cosine above 0.955', 6, 138, 9, CvMuted);
  Page.AddCard('The descriptor ignores the scale',
    'The same corner at twice the size lands almost on itself in 128 dimensions.',
    CvFmtFloat(Same, 3), Patch, CvAccentGreen);
end;
{ ---- card 3: MaxFeatures is a global cut -------------------------------- }

function OctaveCount(const Keys: TCVTOOLKeyPointArray; const Octave: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Keys) do
    if Keys[I].Octave = Octave then
        Inc(Result);
end;

function OctaveSpan(const Keys: TCVTOOLKeyPointArray): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Keys) do
    if Keys[I].Octave + 1 > Result then
        Result := Keys[I].Octave + 1;
end;

procedure BuildCutCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  KAll, KTop: TCVTOOLKeyPointArray;
  DAll, DTop: TCVTOOLSiftDescriptorArray;
begin
  A := Scene(4);
  SiftDetectAndComputePlane(A, KAll, DAll);
  SiftDetectAndComputePlane(A, KTop, DTop, G676MaxFeat);

  Page.AddMetric('FULL_KEYS', CvFmtInt(Length(KAll)));
  Page.AddMetric('CAP_KEYS', CvFmtInt(Length(KTop)));
  Page.AddMetric('OCTAVES_FULL', CvFmtInt(OctaveSpan(KAll)));
  Page.AddMetric('OCTAVES_CAP', CvFmtInt(OctaveSpan(KTop)));
  Page.AddMetric('OCT0_FULL', CvFmtInt(OctaveCount(KAll, 0)));
  Page.AddMetric('OCT0_CAP', CvFmtInt(OctaveCount(KTop, 0)));

  ClearPatch(Patch);
  Patch.DrawText('320x240 scene, MaxFeatures ' + IntToStr(G676MaxFeat), 6, 10,
    9, CvMuted);
  Patch.DrawText('full run     ' + CvFmtInt(Length(KAll)) + ' keys over ' +
    CvFmtInt(OctaveSpan(KAll)) + ' octaves', 6, 30, 9, CvDim);
  Patch.DrawText('capped run   ' + CvFmtInt(Length(KTop)) + ' keys over ' +
    CvFmtInt(OctaveSpan(KTop)), 6, 44, 9, CvAccentCyan);
  Patch.DrawText('the cut is global: responses are', 6, 66, 9, CvDim);
  Patch.DrawText('sorted and the tail is dropped, not', 6, 80, 9, CvDim);
  Patch.DrawText('one key per octave or per cell', 6, 94, 9, CvDim);
  Patch.DrawText('octave 0 holds ' + CvFmtInt(OctaveCount(KAll, 0)) + ' of ' +
    CvFmtInt(Length(KAll)) + ' keys', 6, 116, 9, CvAccentCyan);
  Patch.DrawText('a small cap keeps only that octave', 6, 130, 9, CvDim);
  Patch.DrawText('so the coarse levels vanish first', 6, 144, 9, CvAccentRose);
  Page.AddCard('The feature cap is a global sort',
    IntToStr(G676MaxFeat) + ' means the strongest that many anywhere: a whole ' +
    'octave can be dropped.',
    CvFmtInt(OctaveSpan(KTop)) + ' of ' + CvFmtInt(OctaveSpan(KAll)), Patch,
    CvAccentCyan);
end;
{ ---- card 4: one spot, more than one key -------------------------------- }

procedure BuildSpotCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  K: TCVTOOLKeyPointArray;
  D: TCVTOOLSiftDescriptorArray;
  I, J, Same, MaxSame, Dup, BestI, BestJ, Run: Integer;
  Dist: Double;
begin
  A := Scene(1);
  SiftDetectAndComputePlane(A, K, D);

  { Keys that sit on top of an earlier key, to within a pixel and a half. }
  MaxSame := 0; Dup := 0; BestI := -1; BestJ := -1;
  for I := 0 to High(K) do
    begin
      Same := 1;
      for J := 0 to High(K) do
        if (J <> I) and (Abs(K[J].X - K[I].X) <= 1.5) and
           (Abs(K[J].Y - K[I].Y) <= 1.5) then
            Inc(Same);
      if Same > 1 then
          Inc(Dup);
      if Same > MaxSame then
        begin
          MaxSame := Same;
          BestI := I;
        end;
    end;
  Dup := Dup div Math.Max(1, MaxSame);

  Dist := 0;
  if BestI >= 0 then
    begin
      Run := 0;
      for J := 0 to High(K) do
        if (J <> BestI) and (Abs(K[J].X - K[BestI].X) <= 1.5) and
           (Abs(K[J].Y - K[BestI].Y) <= 1.5) then
          begin
            if Run = 0 then
                Dist := SiftDescriptorDistance(D[BestI], D[J]);
            BestJ := J;
            Inc(Run);
          end;
    end;

  Page.AddMetric('SPOT_KEYS', CvFmtInt(Length(K)));
  Page.AddMetric('DUP_SPOTS', CvFmtInt(Dup));
  Page.AddMetric('MAX_SAME_SPOT', CvFmtInt(MaxSame));
  Page.AddMetric('SPOT_X_Y', CvFmtFloat(K[BestI].X, 1) + ' ' +
    CvFmtFloat(K[BestI].Y, 1));
  Page.AddMetric('SAME_SPOT_DIST', CvFmtFloat(Dist, 3));
  Page.AddMetric('ANGLE_0', CvFmtFloat(K[BestI].Angle, 1) + ' ' +
    CvFmtFloat(K[BestJ].Angle, 1));

  ClearPatch(Patch);
  Patch.DrawText('80x60 scene, ' + CvFmtInt(Length(K)) + ' keys', 6, 10, 9, CvMuted);
  Patch.DrawText('spots holding two keys: ' + CvFmtInt(Dup), 6, 32, 9, CvDim);
  Patch.DrawText('busiest spot (' + CvFmtFloat(K[BestI].X, 0) + ', ' +
    CvFmtFloat(K[BestI].Y, 0) + ') holds ' + CvFmtInt(MaxSame), 6, 46, 9,
    CvAccentCyan);
  Patch.DrawText('their angles: ' + CvFmtFloat(K[BestI].Angle, 0) + ' and ' +
    CvFmtFloat(K[BestJ].Angle, 0), 6, 60, 9, CvDim);
  Patch.DrawText('the orientation histogram has more', 6, 82, 9, CvMuted);
  Patch.DrawText('than one peak at a corner with two', 6, 96, 9, CvMuted);
  Patch.DrawText('strong directions, so the detector', 6, 110, 9, CvMuted);
  Patch.DrawText('reports the corner once per peak', 6, 124, 9, CvMuted);
  Patch.DrawText('same place, descriptors ' + CvFmtFloat(Dist, 2) + ' apart', 6,
    146, 9, CvAccentRose);
  Page.AddCard('One corner, several keys',
    'Each orientation peak becomes its own key, so a spot can be matched twice.',
    CvFmtInt(MaxSame) + ' at one', Patch, CvAccentCyan);
end;
{ ---- card 5: 128 numbers, unit length ----------------------------------- }

procedure BuildNormCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TRasterPlane8;
  K: TCVTOOLKeyPointArray;
  D: TCVTOOLSiftDescriptorArray;
  I, J, Zero, Dims: Integer;
  N, DMin, DMax, Mean: Double;
begin
  A := Scene(1);
  SiftDetectAndComputePlane(A, K, D);

  N := 0; DMin := 1; DMax := 0; Mean := 0; Zero := 0; Dims := 0;
  for I := 0 to High(D) do
    begin
      Dims := Length(D[I]);
      N := 0;
      for J := 0 to High(D[I]) do
        begin
          N := N + Sqr(D[I][J]);
          DMin := Math.Min(DMin, D[I][J]);
          DMax := Math.Max(DMax, D[I][J]);
          if D[I][J] = 0 then
              Inc(Zero);
        end;
      Mean := Mean + Sqrt(N);
    end;
  if Length(D) > 0 then
      Mean := Mean / Length(D);

  Page.AddMetric('DESC_COUNT', CvFmtInt(Length(D)));
  Page.AddMetric('DESC_DIM', CvFmtInt(Dims));
  Page.AddMetric('NORM_MEAN', CvFmtFloat(Mean, 6));
  Page.AddMetric('ELEM_MIN', CvFmtFloat(DMin, 3));
  Page.AddMetric('ELEM_MAX', CvFmtFloat(DMax, 3));
  Page.AddMetric('ELEM_ZERO', CvFmtInt(Zero));

  ClearPatch(Patch);
  Patch.DrawText('one descriptor is 128 single numbers', 6, 10, 9, CvMuted);
  Patch.DrawText('keys ' + CvFmtInt(Length(K)) + ', descriptors ' +
    CvFmtInt(Length(D)), 6, 30, 9, CvDim);
  Patch.DrawText('mean length ' + CvFmtFloat(Mean, 4), 6, 44, 9, CvAccentGreen);
  Patch.DrawText('4 by 4 cells, 8 orientation bins,', 6, 66, 9, CvDim);
  Patch.DrawText('each weighted by gradient size', 6, 80, 9, CvDim);
  Patch.DrawText('the vector is divided by its own', 6, 102, 9, CvMuted);
  Patch.DrawText('length, so a brightness scale on the', 6, 116, 9, CvMuted);
  Patch.DrawText('image cannot move it at all', 6, 130, 9, CvMuted);
  Patch.DrawText('zeros: ' + CvFmtInt(Zero) + ' of ' +
    CvFmtInt(Length(D) * Dims), 6, 150, 9, CvAccentCyan);
  Page.AddCard('The descriptor is a unit vector',
    '128 bins divided by their own length, so only the shape of the patch matters.',
    CvFmtFloat(Mean, 3), Patch, CvAccentGreen);
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  P: array[0..2] of TRasterPlane8;
  K: TCVTOOLKeyPointArray;
  D: TCVTOOLSiftDescriptorArray;
  I, R: Integer;
  T0, Freq: Int64;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  NS, PerKey: Double;
begin
  P[0] := Scene(1);
  P[1] := Scene(2);
  P[2] := Scene(3);
  QueryPerformanceFrequency(Freq);

  for I := 0 to 2 do
    begin
      SiftDetectAndComputePlane(P[I], K, D);
      Vals[I] := 1E9;
      for R := 1 to 3 do
        begin
          T0 := Qpc;
          SiftDetectAndComputePlane(P[I], K, D);
          T0 := Qpc - T0;
          Vals[I] := Math.Min(Vals[I], T0 * 1000 / Freq);
        end;
      Names[I] := CvFmtInt(P[I].Width) + 'x' + CvFmtInt(P[I].Height);
      if I = 2 then
          Cols[I] := CvAccentBlue
      else
          Cols[I] := CvAccentCyan;
    end;

  NS := Vals[2] * 1000000 / (P[2].Width * P[2].Height);
  PerKey := Vals[1] * 1000000 / Math.Max(1, Length(K));

  Page.AddMetric('MS_80X60', CvFmtFloat(Vals[0], 2));
  Page.AddMetric('MS_160X120', CvFmtFloat(Vals[1], 2));
  Page.AddMetric('MS_240X180', CvFmtFloat(Vals[2], 2));
  Page.AddMetric('NS_PER_PIXEL', CvFmtFloat(NS, 1));
  Page.AddMetric('US_PER_KEY', CvFmtFloat(PerKey, 1));
  Page.AddMetric('KEYS_160', CvFmtInt(Length(K)));

  ClearPatch(Patch);
  Patch.DrawText('milliseconds for one full detect', 6, 10, 9, CvMuted);
  Patch.DrawText('it builds a blur ladder per octave and', 6, 26, 9, CvDim);
  Patch.DrawText('walks every DoG pixel, so the bill', 6, 40, 9, CvDim);
  Patch.DrawText('follows the area, not the key count', 6, 54, 9, CvDim);
  Patch.DrawText(CvFmtFloat(NS, 0) + ' ns per pixel at 240x180', 6, 74, 9,
    CvAccentCyan);
  BarPlot(Patch, Vals, Names, Cols, 138, 32, 26, 96, 58, -1);
  Page.AddCard('SIFT pays for every pixel',
    'A blur ladder per octave over the whole frame: the cost tracks area, not keys.',
    CvFmtFloat(NS, 0) + ' ns/px', Patch, CvAccentBlue);
end;

procedure TCV676Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  NewPatch; BuildScaleCard(Self, Patch);
  NewPatch; BuildDescCard(Self, Patch);
  NewPatch; BuildCutCard(Self, Patch);
  NewPatch; BuildSpotCard(Self, Patch);
  NewPatch; BuildNormCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

    AddCardParam(0, 'BIGSCALE', IntToStr(G676Big));
    AddCardParam(1, 'BIGSCALE', IntToStr(G676Big));
    AddCardParam(2, 'BIGSCALE', IntToStr(G676Big));
    AddCardParam(3, 'BIGSCALE', IntToStr(G676Big));
    AddCardParam(4, 'BIGSCALE', IntToStr(G676Big));
    AddCardParam(5, 'BIGSCALE', IntToStr(G676Big));
    AddCardParam(0, 'MAXFEAT', IntToStr(G676MaxFeat));
    AddCardParam(1, 'MAXFEAT', IntToStr(G676MaxFeat));
    AddCardParam(2, 'MAXFEAT', IntToStr(G676MaxFeat));
    AddCardParam(3, 'MAXFEAT', IntToStr(G676MaxFeat));
    AddCardParam(4, 'MAXFEAT', IntToStr(G676MaxFeat));
    AddCardParam(5, 'MAXFEAT', IntToStr(G676MaxFeat));

  AddNote('SiftDetectAndComputePlane does not upsample the input, so key ' +
    'coordinates are source pixels and a small image loses its finest octave.');
  AddNote('Key.Size is twice the sigma of the level the peak was found at, and ' +
    'Key.Angle is in degrees, binned at ten degrees per orientation bin.');
  AddNote('MaxFeatures sorts the global response list and cuts the tail, so a ' +
    'small cap can remove a whole octave instead of thinning every octave.');
end;

constructor TCV676Page.Create;
begin
  inherited Create('_676_CvTool_SiftScale',
    'SIFT: scale, orientation, descriptor',
    'Where a key is, how big it is, and the 128 numbers that survive both.');
  G676Big := 4;
  G676MaxFeat := 3;

end;

function CreatePage: TCVPage;
begin
  Result := TCV676Page.Create;
end;

end.
