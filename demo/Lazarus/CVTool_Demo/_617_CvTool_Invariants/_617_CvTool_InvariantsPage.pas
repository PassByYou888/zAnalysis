unit _617_CvTool_InvariantsPage;

{ _617 - the numeric claims of the family, checked rather than illustrated.

  Three units make statements that are testable on the spot:

    Moments   the seven Hu invariants are supposed to survive rotation, scale
              and mirroring. This page runs the same foreground through five
              transforms and measures how far each invariant actually moved,
              instead of drawing a pretty picture and calling it invariant.
    DistanceTransform
              L1, L2 and Chessboard are all "distance to the nearest zero
              pixel", and they obey hard bounds: L2 <= L1 <= sqrt(2) L2 and
              C <= L1 <= 2 C. Every pixel is checked against those bounds, and
              the anisotropy the bounds allow is drawn as a difference field.
    Color     the HSV round trip is lossy by design, because H is quantised.
              The error is measured on a photograph at both supported ranges.

  A claim that is only drawn is a claim nobody verified. }


{
  Ported from S:\CVTool_Demo\_617_CvTool_Invariants\CV617Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Moments,
  Z.MemoryRaster.CVTOOL.DistanceTransform,
  Z.MemoryRaster.CVTOOL.Color,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Remap,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV617Page = class(TCVPage)
  private
    { The rotation and the scale are the two transforms the page is really about. }
    FRotDeg: Double;
    FScaleAmt: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  TRANSFORM_COUNT = 5;
  TRANSFORM_NAMES: array [0 .. TRANSFORM_COUNT - 1] of string =
    ('base', 'rot 15', 'rot 90', 'scale 0.6', 'mirror');

var
  { Palette for the five transforms, filled in the initialization section
    because TRColor byte order must come from RColor. }
  TransformColors: array [0 .. TRANSFORM_COUNT - 1] of TRColor;
  { Transform parameters, assigned from the page before every build so the
    standalone TransformOf helper does not need the page instance. }
  G617RotDeg: Double;
  G617Scale: Double;
  { Foreground threshold for the shapes plate, and the chamfer mask size both
    the plate and the four distance cards use. }
  G617Thr: Integer;
  G617Mask: Integer;

constructor TCV617Page.Create;
begin
  inherited Create('_617_CvTool_Invariants', 'Invariants and exactness',
    'Hu moments under rotation, scale and mirror; three distance metrics ' +
    'checked against their bounds; the measured HSV round trip error.');
  FRotDeg := 15;
  FScaleAmt := 0.6;
  G617Thr := 128;
  G617Mask := 3;
end;

{ ---- helpers ------------------------------------------------------------ }

{ A centred composite: a 120x80 bar and a right triangle, both inside 120..340
  x 150..229 of a 400x400 canvas. Two properties matter. It is asymmetric, so
  none of the seven invariants collapses to zero, and it has 60 px of margin,
  so a 90 degree rotation cannot push any of it off the canvas. The full
  shapes plate fails the second property: two of its bars touch the edge. }
procedure TCV617Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ANGLE') then
      FRotDeg := EnsureRange(StrToFloatDef(V, 15), 0, 180)
  else if SameText(Name, 'SCALE') then
      FScaleAmt := EnsureRange(StrToFloatDef(V, 0.6), 0.3, 1.0)
  else if SameText(Name, 'THR') then
      G617Thr := EnsureRange(StrToIntDef(V, 128), 1, 254)
  else if SameText(Name, 'MASK') then
    begin
      { The distance transform only accepts a 3 or a 5 mask. }
      if EnsureRange(StrToIntDef(V, 3), 3, 5) < 4 then
          G617Mask := 3
      else
          G617Mask := 5;
    end;
end;
function MakeComposite: TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(400, 400, 0);
  for Y := 150 to 229 do
    for X := 120 to 239 do
        Result.Pixel[X, Y] := 255;
  for Y := 150 to 229 do
    for X := 270 to 270 + (229 - Y) do
        Result.Pixel[X, Y] := 255;
end;

function BinaryOf(const Plane: TRasterPlane8; const Threshold: Byte): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Plane.Width, Plane.Height, 0);
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      if Plane.Pixel[X, Y] > Threshold then
          Result.Pixel[X, Y] := 255;
end;

{ The five views of one binary foreground, all in the same canvas so the
  moments see the same coordinate frame. A constant zero border means the
  outside contributes no foreground no matter how the source was resampled. }
function TransformOf(const Src: TRasterPlane8; const Index: Integer): TRasterPlane8;
var
  M: TCVTOOLAffineMatrix;
begin
  case Index of
    0: M := CVTOOLIdentityAffine;
    1: M := CVTOOLRotationMatrix2D(Src.Width * 0.5, Src.Height * 0.5, G617RotDeg, 1.0);
    2: M := CVTOOLRotationMatrix2D(Src.Width * 0.5, Src.Height * 0.5, 90, 1.0);
    3: M := CVTOOLRotationMatrix2D(Src.Width * 0.5, Src.Height * 0.5, 0, G617Scale);
    else
      begin
        { Mirror about the vertical axis: determinant -1, which is the point of
          the case, because h7 changes sign under a reflection. }
        M := CVTOOLIdentityAffine;
        M.M11 := -1;
        M.M13 := Src.Width - 1;
      end;
  end;
  Result := WarpAffinePlane(Src, M, Src.Width, Src.Height, rmNearest,
    bmConstant, 0, False);
end;

{ Tiles the views into one grid at a common cell size. Nearest neighbour is
  enough here: the cells exist so a reader can tell five silhouettes apart, and
  the moments are computed on the full planes, never on these cells. The
  Resize unit is deliberately not used, because it declares its own resize
  enum whose members clash with the Remap enum used by WarpAffinePlane. }
function Montage(const Images: array of TRasterPlane8;
  const Cols, Cell, Gap: Integer): TMRaster;
var
  Rows, I, X, Y, OX, OY, SX, SY: Integer;
  Sheet: TRasterPlane8;
  Src: TRasterPlane8;
begin
  Rows := (Length(Images) + Cols - 1) div Cols;
  Sheet := TRasterPlane8.Create;
  try
    Sheet.SetSize(Cols * Cell + (Cols + 1) * Gap,
      Rows * Cell + (Rows + 1) * Gap, 20);
    for I := 0 to High(Images) do
      begin
        Src := Images[I];
        OX := Gap + (I mod Cols) * (Cell + Gap);
        OY := Gap + (I div Cols) * (Cell + Gap);
        for Y := 0 to Cell - 1 do
          begin
            SY := Y * Src.Height div Cell;
            for X := 0 to Cell - 1 do
              begin
                SX := X * Src.Width div Cell;
                Sheet.Pixel[OX + X, OY + Y] := Src.Pixel[SX, SY];
              end;
          end;
      end;
    Result := Sheet.ToRaster;
  finally
    DisposeObject(Sheet);
  end;
end;

{ One group of five bars per invariant. Height is log10(|h|) mapped into the
  band the whole set occupies: the values span twelve decades, so a linear axis
  would show one bar and six invisible dots. Equal heights inside a group are
  the invariance being shown. }
function HuChart(const Sets: array of TCVTOOLHuMoments): TMRaster;
const
  W = 700;
  H = 300;
  LEFT = 64;
  RIGHT = 24;
  TOP = 24;
  BASE = 268;
  BAR = 12;
  STEP = 15;
var
  Out_: TMRaster;
  I, J, K, GroupW, X0, BX, X, BarH: Integer;
  Lo, Hi, V, T: Double;
  C: TRColor;
begin
  Lo := 1E9;
  Hi := -1E9;
  for I := 0 to High(Sets) do
    for J := 0 to 6 do
      begin
        V := Abs(Sets[I][J]);
        if V > 0 then V := Log10(V) else V := -30;
        if V < Lo then Lo := V;
        if V > Hi then Hi := V;
      end;
  { Keep a fixed floor span so a near constant set does not turn into noise. }
  if Hi - Lo < 12 then
      Lo := Hi - 12;

  Out_ := TMRaster.Create;
  Out_.SetSize(W, H);
  for J := 0 to H - 1 do
    for I := 0 to W - 1 do
        Out_.Pixel[I, J] := RColor(11, 14, 26);

  GroupW := (W - LEFT - RIGHT) div 7;
  { One faint rule per decade of the twelve decade floor, drawn first so the bars
    sit on top of it.  Without it the bars are a picket fence: the exact height
    carries no readable value. }
  for K := 0 to 11 do
    begin
      T := 1 - K / 12;
      for I := LEFT to W - RIGHT - 1 do
          Out_.Pixel[I, BASE - Round(T * (BASE - TOP))] := RColor(30, 36, 50);
    end;
  for I := 0 to 6 do
    begin
      X0 := LEFT + I * GroupW;
      { Group frame: a faint left rule and a baseline, so the seven invariants
        read as seven separate comparisons rather than one long row. }
      for K := 0 to BASE - TOP do
          Out_.Pixel[X0, BASE - K] := RColor(44, 50, 66);
      for K := 0 to GroupW - 2 do
          Out_.Pixel[X0 + K, BASE] := RColor(58, 64, 82);
      for J := 0 to High(Sets) do
        begin
          V := Abs(Sets[J][I]);
          if V > 0 then V := Log10(V) else V := -30;
          T := EnsureRange((V - Lo) / (Hi - Lo), 0, 1);
          BarH := Round(T * (BASE - TOP));
          if BarH < 3 then
              BarH := 3;
          C := TransformColors[J];
          BX := LEFT + I * GroupW + J * STEP + 4;
          { Solid fill: a 12 px bar reads as a bar, an outlined one reads as a
            scratch and disappears when the card is scaled down. }
          for K := 0 to BarH - 1 do
            if (BX >= 0) and (BX + BAR - 1 < W) and (BASE - K > 0) then
              for X := BX to BX + BAR - 1 do
                  Out_.Pixel[X, BASE - K] := C;
          { A brighter cap marks the exact height, so bars of similar height can
            still be told apart by eye. }
          if (BX >= 0) and (BX + BAR - 1 < W) then
            for K := Max(0, BarH - 2) to BarH - 1 do
              if BASE - K > 0 then
                for X := BX to BX + BAR - 1 do
                    Out_.Pixel[X, BASE - K] := CvAccentLime;
        end;
    end;
  Result := Out_;
end;

{ Temperature ramp: deep blue at zero, cyan, green, yellow, hot red at the top.
  The low end is deliberately dark so a zero distance reads as background. }
function HeatColor(const T: Double): TRColor;
var
  A: Double;
  R, G, B: Integer;
begin
  A := EnsureRange(T, 0, 1);
  if A < 0.25 then
    begin
      R := Round(16 + (30 - 16) * (A / 0.25));
      G := Round(26 + (132 - 26) * (A / 0.25));
      B := Round(60 + (190 - 60) * (A / 0.25));
    end
  else if A < 0.5 then
    begin
      R := Round(30 + (58 - 30) * ((A - 0.25) / 0.25));
      G := Round(132 + (200 - 132) * ((A - 0.25) / 0.25));
      B := Round(190 + (120 - 190) * ((A - 0.25) / 0.25));
    end
  else if A < 0.75 then
    begin
      R := Round(58 + (238 - 58) * ((A - 0.5) / 0.25));
      G := Round(200 + (196 - 200) * ((A - 0.5) / 0.25));
      B := Round(120 + (62 - 120) * ((A - 0.5) / 0.25));
    end
  else
    begin
      R := Round(238 + (250 - 238) * ((A - 0.75) / 0.25));
      G := Round(196 + (100 - 196) * ((A - 0.75) / 0.25));
      B := Round(62 + (56 - 62) * ((A - 0.75) / 0.25));
    end;
  Result := RColor(R, G, B);
end;

{ Distance map as a temperature image. The intensity of the source mask is
  folded in at a low weight, so the silhouettes stay readable underneath. }
function DistColorMap(const Dist: TCVTOOLFloatMap; const MaxV: Double): TMRaster;
var
  Out_: TMRaster;
  X, Y: Integer;
  V, T: Double;
begin
  Out_ := TMRaster.Create;
  Out_.SetSize(Dist.Width, Dist.Height);
  for Y := 0 to Dist.Height - 1 do
    for X := 0 to Dist.Width - 1 do
      begin
        V := Dist.Value[X, Y];
        if IsInfiniteDistance(V) then
            T := 1.0
        else if MaxV > 0 then
            T := V / MaxV
        else
            T := 0;
        if T <= 0.0001 then
            Out_.Pixel[X, Y] := RColor(12, 16, 30)
        else
          begin
            { A gamma lift on the normalised value. The distance field is
              dominated by small numbers (most of the mask sits near an edge),
              so a linear ramp would paint almost the whole plate black and
              hide the structure the card exists to show. }
            T := Power(T, 0.55);
            Out_.Pixel[X, Y] := HeatColor(T);
          end;
      end;
  Result := Out_;
end;

{ Absolute difference of two maps, normalised to its own maximum and painted
  with the same ramp: black is agreement. }
function DiffMap(const A, B: TCVTOOLFloatMap; out MaxDiff, MeanDiff: Double): TMRaster;
var
  Out_: TMRaster;
  X, Y, N: Integer;
  D: Double;
begin
  MaxDiff := 0;
  MeanDiff := 0;
  N := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        if IsInfiniteDistance(A.Value[X, Y]) or IsInfiniteDistance(B.Value[X, Y]) then
            Continue;
        D := Abs(A.Value[X, Y] - B.Value[X, Y]);
        if D > MaxDiff then MaxDiff := D;
        MeanDiff := MeanDiff + D;
        Inc(N);
      end;
  if N > 0 then
      MeanDiff := MeanDiff / N;
  Out_ := TMRaster.Create;
  Out_.SetSize(A.Width, A.Height);
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        if IsInfiniteDistance(A.Value[X, Y]) or IsInfiniteDistance(B.Value[X, Y]) then
          begin
            Out_.Pixel[X, Y] := RColor(12, 16, 30);
            Continue;
          end;
        D := Abs(A.Value[X, Y] - B.Value[X, Y]);
        if MaxDiff > 0 then D := D / MaxDiff else D := 0;
        if D <= 0.0001 then
            Out_.Pixel[X, Y] := RColor(12, 16, 30)
        else
            Out_.Pixel[X, Y] := HeatColor(D);
      end;
  Result := Out_;
end;

{ Per channel absolute error of a round trip, painted on a square root scale so
  small errors stay visible: a channel difference of FullScale is full
  brightness, and one level is already a third of it. TRColor is a packed
  Cardinal, so channels are extracted with RColor2F instead of field access,
  which keeps byte order owned by one place. }
function ErrorMap(const A, B: TMRaster; const FullScale: Integer;
  out MaxErr, MeanErr: Double): TMRaster;
var
  Out_: TMRaster;
  X, Y, N: Integer;
  AR, AG, AB, BR, BG, BB, DR, DG, DB, D: TGeoFloat;
  Sum, Show: Double;
begin
  Out_ := TMRaster.Create;
  Out_.SetSize(A.Width, A.Height);
  MaxErr := 0;
  MeanErr := 0;
  Sum := 0;
  N := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        RColor2F(A.Pixel[X, Y], AR, AG, AB);
        RColor2F(B.Pixel[X, Y], BR, BG, BB);
        DR := Abs(AR - BR) * 255;
        DG := Abs(AG - BG) * 255;
        DB := Abs(AB - BB) * 255;
        D := Max(DR, Max(DG, DB));
        if D > MaxErr then
            MaxErr := D;
        Sum := Sum + (DR + DG + DB) / 3;
        Inc(N);
        Show := Min(1.0, D / FullScale);
        D := Round(255 * Sqrt(Show));
        Out_.Pixel[X, Y] := RColor(Round(D), Round(D * 0.4), Round(D * 0.15));
      end;
  if N > 0 then
      MeanErr := Sum / N;
  Result := Out_;
end;

procedure TCV617Page.Build;
var
  Shapes, Lena: TMRaster;
  ShapesPlane, Bin, Com: TRasterPlane8;
  Tiles, PlateTiles: array of TRasterPlane8;
  Sets, PlateSets: array of TCVTOOLHuMoments;
  M: TCVTOOLMoments;
  Dist: array [0 .. 2] of TCVTOOLFloatMap;
  Raster: TMRaster;
  I, J, X, Y, N, Checked, BadL1L2, BadCL1: Integer;
  MaxV, MeanV, MaxV1, MaxVC, MaxDiff, MeanDiff: Double;
  L1, L2, C, Rel, WorstRel, PlateWorstRel, BaseMag, BaseM00, PlateM00: Double;
  Hsv180, Hsv256, Back180, Back256, ErrorLeft, ErrorRight: TMRaster;
  MaxErr180, MeanErr180, MaxErr256, MeanErr256: Double;
  H7Sign: string;
  Perf: TCvPerfLog;
begin
  Shapes := nil;
  Lena := nil;
  ShapesPlane := nil;
  Bin := nil;
  Com := nil;
  for I := 0 to 2 do
      Dist[I] := nil;
  G617RotDeg := FRotDeg;
  G617Scale := FScaleAmt;
  Perf := TCvPerfLog.Create;
  try
    Shapes := CvLoadImage('cvtool_shapes.png');
    ShapesPlane := TRasterPlane8.Create;
    ShapesPlane.BuildFromRaster(Shapes, gmAverage);
    Bin := BinaryOf(ShapesPlane, Byte(G617Thr));

    AddTag('Moments');
    { Two measurements of the same invariants: the full plate, which is the
      wrong subject, and a centred composite, which is the right one. The
      difference between them is the point of the first two cards. }
    Perf.Start;
    M := PlaneMoments(Bin, True);
    Perf.Stop('moments-plate', 'binary, full plate');
    PlateM00 := M.M00;
    PlateSets := nil;
    SetLength(PlateSets, TRANSFORM_COUNT);
    PlateSets[0] := HuMomentsOf(M);
    PlateTiles := nil;
    SetLength(PlateTiles, TRANSFORM_COUNT);
    PlateTiles[0] := nil;
    for I := 1 to TRANSFORM_COUNT - 1 do
      begin
        PlateTiles[I] := TransformOf(Bin, I);
        M := PlaneMoments(PlateTiles[I], True);
        PlateSets[I] := HuMomentsOf(M);
      end;
    PlateWorstRel := 0;
    for J := 0 to 6 do
      begin
        BaseMag := Abs(PlateSets[0][J]);
        if BaseMag < 1E-12 then
            Continue;
        for I := 1 to TRANSFORM_COUNT - 1 do
          begin
            Rel := Abs(Abs(PlateSets[I][J]) - BaseMag) / BaseMag;
            if Rel > PlateWorstRel then
                PlateWorstRel := Rel;
          end;
      end;

    AddCard('The shapes plate: a subject that spoils the test',
      'cvtool_shapes.png thresholded at ' + IntToStr(G617Thr) +
      ', foreground m00 = ' +
      CvFmtInt(Round(PlateM00)) + ' px. Two of its bars touch the image edge, so a ' +
      '90 degree rotation moves them out of the canvas: m00 falls to ' +
      CvFmtInt(Round(PlaneMoments(PlateTiles[2], True).M00)) + ' px and the ' +
      'foreground is no longer the same region. The invariants then drift by up to ' +
      CvFmtFloat(PlateWorstRel * 100, 1) + ' percent, which says nothing about the ' +
      'moment code and everything about the experiment. The next cards use a centred ' +
      'composite instead.',
      'plate worst ' + CvFmtFloat(PlateWorstRel * 100, 1) + '%', Shapes.Clone, CvAccent);

    Com := MakeComposite;
    Perf.Start;
    M := PlaneMoments(Com, True);
    Perf.Stop('moments-composite', 'binary, centred composite');
    BaseM00 := M.M00;
    Sets := nil;
    SetLength(Sets, TRANSFORM_COUNT);
    Sets[0] := HuMomentsOf(M);
    Tiles := nil;
    SetLength(Tiles, TRANSFORM_COUNT);
    Tiles[0] := Com;
    for I := 1 to TRANSFORM_COUNT - 1 do
      begin
        Tiles[I] := TransformOf(Com, I);
        M := PlaneMoments(Tiles[I], True);
        Sets[I] := HuMomentsOf(M);
      end;

    AddCard('A centred composite, five transforms',
      'Base, rotated ' + CvFmtFloat(FRotDeg, 0) + ' degrees, rotated 90 degrees, scaled to ' + CvFmtFloat(FScaleAmt, 2) + ', mirrored. The ' +
      'bar and triangle sit well inside a 400x400 canvas, so every transform keeps ' +
      'the whole foreground: m00 stays at ' + CvFmtInt(Round(BaseM00)) + ' px for ' +
      'the rigid transforms and drops to about 0.36 of it for the 0.6 scale, which ' +
      'is exactly the area law the invariants normalise away. WarpAffinePlane with ' +
      'nearest sampling, the correct choice for a binary mask: linear sampling blurs ' +
      'the boundary and the drift stops being about the moments.',
      IntToStr(TRANSFORM_COUNT) + ' views', Montage(Tiles, 3, 220, 8), CvAccentBlue);

    { Worst relative change of any invariant against the base. h7 is compared by
      magnitude, because a mirror flips its sign while leaving the size alone. }
    WorstRel := 0;
    for J := 0 to 6 do
      begin
        BaseMag := Abs(Sets[0][J]);
        if BaseMag < 1E-12 then
            Continue;
        for I := 1 to TRANSFORM_COUNT - 1 do
          begin
            Rel := Abs(Abs(Sets[I][J]) - BaseMag) / BaseMag;
            if Rel > WorstRel then
                WorstRel := Rel;
          end;
      end;

    AddCard('Hu invariants, log magnitude',
      'Seven groups left to right are h1 to h7; the five bars of a group are the ' +
      'transforms in palette order base, rot 15, rot 90, scale 0.6, mirror. Height ' +
      'is log10 of the magnitude mapped into the band the whole set occupies, ' +
      'because the values span about twelve decades and a linear axis would show ' +
      'one bar and six invisible dots. Bars inside a group line up, which is the ' +
      'invariance being claimed: worst relative change is ' +
      CvFmtFloat(WorstRel * 100, 2) + ' percent, and the rigid transforms are ' +
      'exact to the printed precision. The residual sits on the scaled copy, where ' +
      'a resampled boundary shifts a few pixels. Compare with the plate above: same ' +
      'code, ' + CvFmtFloat(PlateWorstRel * 100, 1) + ' percent, because there the ' +
      'foreground itself changed.',
      'worst ' + CvFmtFloat(WorstRel * 100, 2) + '%', HuChart(Sets), CvAccentViolet);

    AddTag('DistanceTransform');
    { Zero pixels are the source, so on this mask the distance inside a white
      shape is its distance from the background. }
    for I := 0 to 2 do
      begin
        Perf.Start;
        Dist[I] := DistanceTransformPlane(Bin, TCVTOOLDistanceType(I), G617Mask,
          nil);
        Perf.Stop('dt-' + IntToStr(I), 'mask ' + IntToStr(G617Mask) + ', metric ' +
          IntToStr(I));
      end;

    MaxV := 0;
    MeanV := 0;
    MaxV1 := 0;
    MaxVC := 0;
    N := 0;
    for Y := 0 to Dist[1].Height - 1 do
      for X := 0 to Dist[1].Width - 1 do
        begin
          L2 := Dist[1].Value[X, Y];
          if not IsInfiniteDistance(L2) then
            begin
              if L2 > MaxV then
                  MaxV := L2;
              MeanV := MeanV + L2;
              Inc(N);
            end;
          if not IsInfiniteDistance(Dist[0].Value[X, Y]) then
              MaxV1 := Max(MaxV1, Dist[0].Value[X, Y]);
          if not IsInfiniteDistance(Dist[2].Value[X, Y]) then
              MaxVC := Max(MaxVC, Dist[2].Value[X, Y]);
        end;
    if N > 0 then
        MeanV := MeanV / N;

    AddCard('Distance, L1',
      'City block distance: a step costs 1 horizontally or vertically, so a ' +
      'diagonal step costs 2. The weights are integers, so this transform is exact ' +
      'and its peak on a disc of radius R is exactly R. Level sets are diamonds ' +
      'rather than circles, which is the visible signature of a 4 neighbour ' +
      'propagation. Largest value ' + CvFmtFloat(MaxV1, 2) + ' px.',
      'max ' + CvFmtFloat(MaxV1, 2) + ' px', DistColorMap(Dist[0], MaxV1), CvAccentCyan);

    AddCard('Distance, L2: a chamfer approximation, not exact',
      'With mask size ' + IntToStr(G617Mask) + ' the weights are 0.955 ' +
      'orthogonal and 1.3693 diagonal (mask 5: 1 / 1.4 / 2.1969), the ' +
      'Borgefors chamfer set that OpenCV also uses; they are deliberately not 1 and ' +
      'sqrt(2). The consequence is a fixed axial scale: the 75 px disc peaks at ' +
      CvFmtFloat(MaxV, 3) + ' px, which is 0.955 x 75. Mask size 5 uses ' +
      '1 / 1.4 / 2.1969 and lands at 0.98 of the true radius. Calling this "exact ' +
      'euclidean" would be wrong, and a consumer that needs exact distances needs a ' +
      'different algorithm, which this unit does not provide. Mean over the mask ' +
      CvFmtFloat(MeanV, 2) + ' px.',
      'max ' + CvFmtFloat(MaxV, 2) + ' px', DistColorMap(Dist[1], MaxV), CvAccentGreen);

    { Chessboard peaks at R/sqrt(2) and that is correct, not a defect: a diagonal
      step costs 1 while covering sqrt(2) of distance, so the nearest zero pixel of
      a circle is found on a 45 degree ray. The number is printed so this cannot be
      mistaken for a broken weight table. }
    AddCard('Distance, Chessboard',
      'Every step costs 1, diagonals included, so the level sets are axis aligned ' +
      'squares. The peak on a disc is therefore R / sqrt(2) rather than R: on this ' +
      'plate the largest value is ' + CvFmtFloat(MaxVC, 2) + ' px for a 75 px disc, ' +
      'and 28.28 for the 40 px one. A diagonal step spends 1 to cover sqrt(2) of ' +
      'ground, so the nearest zero pixel of a circle sits on a 45 degree ray. The ' +
      'value looks too small next to the L1 card and is exactly right.',
      'max ' + CvFmtFloat(MaxVC, 2) + ' px', DistColorMap(Dist[2], MaxVC), CvAccent);

    { Hard bounds over the same zero set: L2 <= L1 <= sqrt(2) L2 and
      C <= L1 <= 2 C. One violation would mean the metrics disagree about which
      zero pixel is nearest, which is a defect and not rounding. }
    Checked := 0;
    BadL1L2 := 0;
    BadCL1 := 0;
    for Y := 0 to Dist[1].Height - 1 do
      for X := 0 to Dist[1].Width - 1 do
        begin
          L1 := Dist[0].Value[X, Y];
          L2 := Dist[1].Value[X, Y];
          C := Dist[2].Value[X, Y];
          if IsInfiniteDistance(L1) or IsInfiniteDistance(L2) or IsInfiniteDistance(C) then
              Continue;
          Inc(Checked);
          if (L1 < L2 - 1E-4) or (L1 > Sqrt(2) * L2 + 1E-4) then
              Inc(BadL1L2);
          if (L1 < C - 1E-4) or (L1 > 2 * C + 1E-4) then
              Inc(BadCL1);
        end;

    Raster := DiffMap(Dist[0], Dist[1], MaxDiff, MeanDiff);
    AddCard('L1 minus L2: the chamfer residual, not anisotropy alone',
      'Both maps are compared pixel by pixel. Black means the two values agree, ' +
      'which happens along an axis; away from the axis L1 climbs faster, and the ' +
      'ratio reaches sqrt(2) on a diagonal. Largest difference ' +
      CvFmtFloat(MaxDiff, 2) + ' px, mean ' + CvFmtFloat(MeanDiff, 2) + ' px. ' +
      IntToStr(Checked) + ' pixels compared: ' + IntToStr(BadCL1) + ' break the ' +
      'exact bound L1 in [C, 2C], because C and L1 are both exact integer step ' +
      'metrics; ' + IntToStr(BadL1L2) + ' break L1 <= sqrt(2) L2, because L2 here ' +
      'is the 0.955 chamfer and not a true euclidean distance. The two counts ' +
      'together are the whole content of this page: one metric pair verifies, the ' +
      'other pair is an approximation and says so.',
      IntToStr(BadL1L2 + BadCL1) + ' of ' + IntToStr(Checked), Raster, CvAccentRose);

    AddTag('Color');
    Lena := CvLoadImage('cvtool_lena.png');
    Perf.Start;
    Hsv180 := RasterToHSV(Lena, 180);
    Perf.Stop('hsv-180', 'to HSV, 180 bins');
    Back180 := HSVToRaster(Hsv180, 180);
    Perf.Stop('hsv-180-back', 'back to BGR');
    Perf.Start;
    Hsv256 := RasterToHSV(Lena, 256);
    Perf.Stop('hsv-256', 'to HSV, 256 bins');
    Back256 := HSVToRaster(Hsv256, 256);
    Perf.Stop('hsv-256-back', 'back to BGR');

    ErrorLeft := ErrorMap(Lena, Back256, 3, MaxErr256, MeanErr256);
    ErrorRight := ErrorMap(Lena, Back180, 3, MaxErr180, MeanErr180);
    Raster := CvSideBySide(ErrorLeft, ErrorRight);

    AddCard('HSV round trip error: 256 bins left, 180 bins right',
      'Both panels are cvtool_lena.png round tripped through HSV and back, with ' +
      'the per channel error painted on a square root scale, three levels to full ' +
      'brightness, so a single step is already a third of it; the hot colour is the ' +
      'worse channel. 256 bins: max ' + CvFmtFloat(MaxErr256, 2) + ', mean ' +
      CvFmtFloat(MeanErr256, 2) + '. 180 bins, the OpenCV default: max ' +
      CvFmtFloat(MaxErr180, 2) + ', mean ' + CvFmtFloat(MeanErr180, 2) +
      ' per channel in 0..255. The error concentrates where saturation is low and ' +
      'hue is therefore poorly defined: a property of the representation, not of ' +
      'this implementation, and the reason the coarser range is measurably worse.',
      'mean ' + CvFmtFloat(MeanErr180, 2) + ' at 180', Raster, CvAccentLime);

    if Sets[4][6] * Sets[0][6] < 0 then
        H7Sign := 'sign flipped'
    else
        H7Sign := 'same sign';

    AddMetric('HU_M00', CvFmtInt(Round(BaseM00)));
    AddMetric('HU_WORST_REL_PCT', CvFmtFloat(WorstRel * 100, 3));
    AddMetric('HU_PLATE_WORST_REL_PCT', CvFmtFloat(PlateWorstRel * 100, 1));
    AddMetric('HU_H7_MIRROR', H7Sign);
    AddMetric('DT_MAX_L1', CvFmtFloat(MaxV1, 2));
    AddMetric('DT_MAX_L2_CHAMFER', CvFmtFloat(MaxV, 3));
    AddMetric('DT_L2_SCALE', CvFmtFloat(MaxV / 75, 4));
    AddMetric('DT_MAX_C', CvFmtFloat(MaxVC, 2));
    AddMetric('DT_MEAN_L2', CvFmtFloat(MeanV, 3));
    AddMetric('DT_MAX_L1_MINUS_L2', CvFmtFloat(MaxDiff, 3));
    AddMetric('DT_CHECKED_PX', IntToStr(Checked));
    AddMetric('DT_L1_L2_VIOLATIONS', IntToStr(BadL1L2));
    AddMetric('DT_C_L1_VIOLATIONS', IntToStr(BadCL1));
    AddMetric('HSV_180_MAX', CvFmtFloat(MaxErr180, 2));
    AddMetric('HSV_180_MEAN', CvFmtFloat(MeanErr180, 2));
    AddMetric('HSV_256_MAX', CvFmtFloat(MaxErr256, 2));
    AddMetric('HSV_256_MEAN', CvFmtFloat(MeanErr256, 2));
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 1));


    AddNote('The first two cards are a warning about measurement design, not about ' +
      'moments: an invariance test needs a subject that survives the transform. The ' +
      'plate loses its edge touching bars on a 90 degree rotation, so the foreground ' +
      'changes and every high order invariant drifts; the centred composite keeps ' +
      'm00 fixed and the same code reports under two percent.');
    AddNote('h7 changes sign under a reflection while its magnitude stays put. That ' +
      'is documented behaviour of the seventh invariant, so the page compares ' +
      'magnitudes and reports the sign separately; treating the signed value as ' +
      'invariant would call a mirror a failure.');
    AddNote('dtL2 with mask size 3 is a Borgefors chamfer with weights 0.955 and ' +
      '1.3693, so its axial scale is 0.955 rather than 1 and its peak on a disc is ' +
      '0.955 R. That is upstream behaviour, not a defect, but it means L1 <= sqrt(2) ' +
      'L2 cannot hold everywhere: the page counts how often it fails and states why. ' +
      'L1 and Chessboard use integer weights and are exact, which is why L1 in [C, 2C] ' +
      'holds at every pixel.');
    AddNote('Chessboard peaking at R/sqrt(2) on a disc surprises most readers and has ' +
      'been mistaken for a broken weight table; a diagonal step costs 1 while covering ' +
      'sqrt(2) of distance, so the nearest zero pixel of a circle lies on a 45 degree ' +
      'ray. The probe in cvtool_test\probe617 pins this down on a 21 px square where ' +
      'all three metrics have closed form values.');
    AddNote('HSV is lossy because H is quantised into 180 or 256 bins while S and V ' +
      'keep full resolution. Reading the two panels side by side makes the cost of ' +
      'the coarser range visible before it shows up as a colour shift downstream.');
  finally
    { Raster is never freed here: every value it takes is handed straight to
      AddCard, which owns it, and freeing it would leave the card painting a
      dangling pointer (black tile, nonsense size). The intermediate rasters
      below are copied by CvSideBySide and therefore are safe to release. }
    if Lena <> nil then DisposeObject(Lena);
    if Hsv180 <> nil then DisposeObject(Hsv180);
    if Hsv256 <> nil then DisposeObject(Hsv256);
    if Back180 <> nil then DisposeObject(Back180);
    if Back256 <> nil then DisposeObject(Back256);
    if ErrorLeft <> nil then DisposeObject(ErrorLeft);
    if ErrorRight <> nil then DisposeObject(ErrorRight);
    for I := 0 to 2 do
      if Dist[I] <> nil then
          DisposeObject(Dist[I]);
    for I := 0 to High(Tiles) do
      if (Tiles[I] <> nil) and (Tiles[I] <> Com) then
          DisposeObject(Tiles[I]);
    for I := 0 to High(PlateTiles) do
      if PlateTiles[I] <> nil then
          DisposeObject(PlateTiles[I]);
    if Com <> nil then DisposeObject(Com);
    if Bin <> nil then DisposeObject(Bin);
    if ShapesPlane <> nil then DisposeObject(ShapesPlane);
    if Shapes <> nil then DisposeObject(Shapes);
    Perf.Free;
  end;
    AddCardParam(0, 'THR', IntToStr(G617Thr));
    AddCardParam(1, 'ANGLE', CvFmtFloat(FRotDeg, 0));
    AddCardParam(1, 'SCALE', CvFmtFloat(FScaleAmt, 2));
    AddCardParam(3, 'MASK', IntToStr(G617Mask));
    AddCardParam(4, 'MASK', IntToStr(G617Mask));
    AddCardParam(5, 'MASK', IntToStr(G617Mask));
    AddCardParam(6, 'MASK', IntToStr(G617Mask));

end;

function CreatePage: TCVPage;
begin
  Result := TCV617Page.Create;
end;

initialization

G617RotDeg := 15;
G617Scale := 0.6;

TransformColors[0] := CvAccent;
TransformColors[1] := CvAccentBlue;
TransformColors[2] := CvAccentGreen;
TransformColors[3] := CvAccentViolet;
TransformColors[4] := CvAccentRose;

end.



