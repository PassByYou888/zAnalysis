unit _656_CvTool_DistanceFieldsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  A distance field answers "how far am I from the background" and every
  consumer treats the number as Euclidean. This page measures the two
  chamfer masks against the closed form of a disc, so the approximation is
  quoted in pixels rather than in coefficients. }


{
  Ported from S:\CVTool_Demo\_656_CvTool_DistanceFields\CV656Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.DistanceTransform;

type
  TCV656Page = class(TCVPage)
  private
    FRadius: Integer;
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
  { Live disc radius, so the closed form on the cards can be re-checked. }
  DiscR: Integer;

procedure TCV656Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'RADIUS') then
    begin
      FRadius := EnsureRange(StrToIntDef(V, 60), 20, 100);
      DiscR := FRadius;
    end;
end;

const
  PlateW = 320;
  PlateH = 240;
  DiscX = 110;
  DiscY = 120;
  Level = 40.0;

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

procedure BlitRaster(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY: Integer;
  C: TRColor;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          C := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := C;
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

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
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ The plate: a filled disc plus a square, on a zero background. Zero is the
  source of every distance, so the disc reads 0..60 from centre to rim. }
function BuildPlate: TRasterPlane8;
var
  X, Y, DX, DY: Integer;
  D2: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  for Y := 0 to PlateH - 1 do
    for X := 0 to PlateW - 1 do
      begin
        DX := X - DiscX;
        DY := Y - DiscY;
        D2 := DX * DX + DY * DY;
        if D2 <= DiscR * DiscR then
            Result.Pixel[X, Y] := 255
        else if (X >= 204) and (X <= 274) and (Y >= 85) and (Y <= 155) then
            Result.Pixel[X, Y] := 255;
      end;
end;

{ Reach of a level along the axis (+X) or the diagonal (+X,-Y), from the
  centre. Used on the single dot field, where the answer is the distance
  metric itself and not the rim of a large shape. }
function ReachAxis(const Dist: TCVTOOLFloatMap; const Level: Double): Double;
var
  K: Integer;
begin
  Result := 0;
  for K := 0 to 70 do
    if (DiscX + K < Dist.Width) and (Dist.Value[DiscX + K, DiscY] >= Level) then
      begin
        Result := K;
        Exit;
      end;
end;

function ReachDiag(const Dist: TCVTOOLFloatMap; const Level: Double): Double;
var
  K: Integer;
begin
  Result := 0;
  for K := 0 to 70 do
    if (DiscX + K < Dist.Width) and (DiscY - K >= 0) and
       (Dist.Value[DiscX + K, DiscY - K] >= Level) then
      begin
        Result := K;
        Exit;
      end;
end;

{ Distinct quantised levels along the disc centre row, 0 to 70 px out. }
function DistinctValues(const Dist: TCVTOOLFloatMap): Integer;
var
  K, I, N, V: Integer;
  Prev: Single;
begin
  N := 0;
  Prev := Dist.Value[DiscX, DiscY];
  for K := 0 to 70 do
    begin
      V := Round(Dist.Value[DiscX + K, DiscY] * 100);
      if K > 0 then
        begin
          I := Round(Prev * 100);
          if V <> I then
              Inc(N);
        end;
      Prev := Dist.Value[DiscX + K, DiscY];
    end;
  Result := N;
end;

{ ---- card 1: the plate and two fields ----------------------------------- }

procedure BuildMapCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const M3, M5: TMRaster; const Patch: TMRaster);
begin
  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 10, 100, 75);
  BlitRaster(Patch, M3, 118, 10, 100, 75);
  BlitRaster(Patch, M5, 230, 10, 100, 75);
  Patch.DrawText('mask', 6, 91, 9, CvMuted);
  Patch.DrawText('L2 mask 3', 118, 91, 9, CvMuted);
  Patch.DrawText('L2 mask 5', 230, 91, 9, CvMuted);
  Patch.DrawText('zero is the source, so the rim is 0', 6, 108, 9, CvDim);
  Patch.DrawText('bright means far from the background', 6, 122, 9, CvAccentCyan);
  Page.AddCard('The field is a ramp, not a ring',
    'DistanceTransformPlane treats zero pixels as sources, the upstream ' +
    'convention, so a filled disc reads 0 at the rim and grows inward. The ' +
    'two maps below are the same disc through mask 3 and mask 5, normalised ' +
    'to 60 px: the differences are in the contour shape, not in the range.',
    'disc r = 60', Patch, CvAccentBlue);
end;

{ ---- card 2: the centre value ------------------------------------------- }

procedure BuildCentreCard(const Page: TCVPage; const M3, M5: TCVTOOLFloatMap;
  const Patch: TMRaster);
var
  V: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
begin
  V[0] := M3.Value[DiscX, DiscY];
  V[1] := M5.Value[DiscX, DiscY];
  V[2] := DiscR;
  Names[0] := 'L2 m3'; Names[1] := 'L2 m5'; Names[2] := 'exact';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentGreen; Cols[2] := CvAccentCyan;
  Page.AddMetric('DIST_M3_CENTRE', CvFmtFloat(V[0], 2));
  Page.AddMetric('DIST_M5_CENTRE', CvFmtFloat(V[1], 2));
  Page.AddMetric('DIST_TRUE_CENTRE', CvFmtFloat(DiscR, 2));

  ClearPatch(Patch);
  BarPlot(Patch, V, Names, Cols, 82, 58, 50, 88, 58, 2);
  Patch.DrawText('value at the disc centre, radius is ' + IntToStr(DiscR) + ' px',
    4, 126, 9, CvDim);
  Patch.DrawText('the 3x3 chamfer pays 0.955 per orthogonal step', 4, 140, 9,
    CvAccentRose);
  Page.AddCard('One radius, three answers',
    'The centre of the disc is 60 px from every rim pixel, so the honest ' +
    'number is 60. The 3x3 L2 chamfer multiplies each orthogonal step by ' +
    '0.955 and reports ' + CvFmtFloat(V[0], 1) + '; the 5x5 weights are much ' +
    'closer to 1 and land at ' + CvFmtFloat(V[1], 1) + '. Both are short of the ' +
    'truth, which is the price of a two pass approximation.',
    CvFmtFloat(DiscR - V[0], 1) + ' px short', Patch, CvAccentRose);
end;

{ The probe plate for the metric shape: a solid field with a single 3 x 3
  hole, so the distance grows outward from one source point and the level
  sets far from it are the metric itself, not the rim of a large object. }
function BuildDotPlate: TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 255);
  for Y := DiscY - 1 to DiscY + 1 do
    for X := DiscX - 1 to DiscX + 1 do
        Result.Pixel[X, Y] := 0;
end;

{ ---- card 3: L1 is a diamond --------------------------------------------- }

procedure BuildIsotropyCard(const Page: TCVPage; const DL1, DL2: TCVTOOLFloatMap;
  const Patch: TMRaster);
var
  V: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  V[0] := ReachAxis(DL1, 20);
  V[1] := ReachDiag(DL1, 20);
  V[2] := ReachAxis(DL2, 19);
  V[3] := ReachDiag(DL2, 19);
  Names[0] := 'L1 +x'; Names[1] := 'L1 diag'; Names[2] := 'L2 +x';
  Names[3] := 'L2 diag';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentViolet;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentCyan;
  Page.AddMetric('REACH_L1_AXIS', CvFmtFloat(V[0], 1));
  Page.AddMetric('REACH_L1_DIAG', CvFmtFloat(V[1], 1));
  Page.AddMetric('REACH_L2_AXIS', CvFmtFloat(V[2], 1));
  Page.AddMetric('REACH_L2_DIAG', CvFmtFloat(V[3], 1));

  ClearPatch(Patch);
  BarPlot(Patch, V, Names, Cols, 82, 58, 18, 80, 52, 1);
  Patch.DrawText('pixels still at level 20 and 19, from a 3 x 3 hole', 4, 126, 9, CvDim);
  Patch.DrawText('L1 reaches twice as far on the axis: that is a diamond', 4, 140, 9,
    CvAccentRose);
  Page.AddCard('L1 counts blocks, L2 counts steps',
    'Around a single hole an L1 field grows by 1 along an axis and by 2 on each ' +
    'diagonal step, so a level set reaches twice as far on the axes: a diamond. ' +
    'A true circle reaches sqrt 2 times as far, and the L2 chamfer lands close ' +
    'to that. The type chooses which shape the contour has.',
    CvFmtFloat(V[0] / Max(1, V[1]), 2) + ' vs ' + CvFmtFloat(V[2] / Max(1, V[3]), 2), Patch, CvAccentViolet);
end;

{ ---- card 4: mask 3 versus mask 5 --------------------------------------- }

procedure BuildMaskCard(const Page: TCVPage; const M3, M5: TCVTOOLFloatMap;
  const Patch: TMRaster);
var
  V: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  L3, L5: Integer;
begin
  L3 := DistinctValues(M3);
  L5 := DistinctValues(M5);
  V[0] := M3.Value[DiscX + 20, DiscY];
  V[1] := M5.Value[DiscX + 20, DiscY];
  V[2] := 40.0;
  Names[0] := 'm3'; Names[1] := 'm5'; Names[2] := 'exact';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentGreen; Cols[2] := CvAccentCyan;
  Page.AddMetric('M3_AT_R20', CvFmtFloat(V[0], 2));
  Page.AddMetric('M5_AT_R20', CvFmtFloat(V[1], 2));
  Page.AddMetric('M3_LEVELS', CvFmtInt(L3));
  Page.AddMetric('M5_LEVELS', CvFmtInt(L5));

  ClearPatch(Patch);
  BarPlot(Patch, V, Names, Cols, 82, 58, 50, 88, 58, 2);
  Patch.DrawText('value 20 px out, and the exact 40', 4, 126, 9, CvDim);
  Patch.DrawText('a bigger mask buys accuracy with more weights', 4, 140, 9,
    CvAccentGreen);
  Page.AddCard('Mask 5 is the one that is right on axes',
    'At 20 px out the true distance is 40; mask 3 reports ' + CvFmtFloat(V[0], 1) +
    ' because every orthogonal step is scaled by 0.955, mask 5 reports ' +
    CvFmtFloat(V[1], 1) + ' because its axis weight is 1.0. Mask 5 is not a ' +
    'refinement of the same answer, it is a different set of steps.',
    CvFmtFloat(V[1], 1) + ' at 20 px out', Patch, CvAccentGreen);
end;

{ ---- card 5: against the closed form ------------------------------------ }

procedure BuildExactCard(const Page: TCVPage; const M3, M5: TCVTOOLFloatMap;
  const Patch: TMRaster);
var
  Means: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  K, N: Integer;
  Exact, E, Max3, Max5, Sum3, Sum5: Double;
begin
  Max3 := 0; Max5 := 0; Sum3 := 0; Sum5 := 0; N := 0;
  for K := -55 to 55 do
    begin
      Exact := 60 - Abs(K);
      E := Abs(M3.Value[DiscX + K, DiscY] - Exact);
      if E > Max3 then Max3 := E;
      Sum3 := Sum3 + E;
      E := Abs(M5.Value[DiscX + K, DiscY] - Exact);
      if E > Max5 then Max5 := E;
      Sum5 := Sum5 + E;
      Inc(N);
    end;
  Means[0] := Sum3 / N; Means[1] := Max3;
  Means[2] := Sum5 / N; Means[3] := Max5;
  Names[0] := 'm3 mean'; Names[1] := 'm3 max'; Names[2] := 'm5 mean';
  Names[3] := 'm5 max';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentViolet;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentCyan;
  Page.AddMetric('EXACT_M3_MEAN', CvFmtFloat(Means[0], 2));
  Page.AddMetric('EXACT_M3_MAX', CvFmtFloat(Means[1], 2));
  Page.AddMetric('EXACT_M5_MEAN', CvFmtFloat(Means[2], 2));
  Page.AddMetric('EXACT_M5_MAX', CvFmtFloat(Means[3], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Means, Names, Cols, 82, 58, 18, 80, 52, 2);
  Patch.DrawText('error against 60 - |x - 110| on the centre row', 4, 126, 9, CvDim);
  Patch.DrawText('the closed form is exact for a disc, no sampling guess', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Chamfer is an approximation, and here is its size',
    'On the disc centre row the true distance is a straight line 60 - |dx|. ' +
    'The 3x3 mask is ' + CvFmtFloat(Means[1], 1) + ' px off at its worst; the 5x5 ' +
    'mask is ' + CvFmtFloat(Means[3], 1) + ' px off. Every consumer that treats ' +
    'this field as Euclidean inherits exactly this error.',
    CvFmtFloat(Means[1], 1) + ' px worst', Patch, CvAccentRose);
end;

{ ---- card 6: cost -------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  D: TCVTOOLFloatMap;
  I, J: Integer;
begin
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue; Cols[2] := CvAccentGreen;
  Names[0] := 'L1 m3'; Names[1] := 'L2 m3'; Names[2] := 'L2 m5';

  Perf.Start;
  for J := 1 to 10 do
    begin
      D := DistanceTransformPlane(Plate, dtL1, 3, nil);
      D.Free;
    end;
  Perf.Stop('cost_l1', 'two passes');
  Ms[0] := Perf.ByName('cost_l1').Milliseconds / 10;

  Perf.Start;
  for J := 1 to 10 do
    begin
      D := DistanceTransformPlane(Plate, dtL2, 3, nil);
      D.Free;
    end;
  Perf.Stop('cost_l2m3', 'two passes');
  Ms[1] := Perf.ByName('cost_l2m3').Milliseconds / 10;

  Perf.Start;
  for J := 1 to 10 do
    begin
      D := DistanceTransformPlane(Plate, dtL2, 5, nil);
      D.Free;
    end;
  Perf.Stop('cost_l2m5', 'two passes, more neighbours');
  Ms[2] := Perf.ByName('cost_l2m5').Milliseconds / 10;

  for I := 0 to 2 do
      Page.AddMetric('COST_' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 26, 92, 60, 2);
  Patch.DrawText('ms per call, ten calls averaged, 320 x 240', 4, 126, 9, CvDim);
  Patch.DrawText('both masks run the same two raster passes', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Two passes, whatever the mask',
    'Forward then backward raster sweep, so the cost is fixed by the pixel ' +
    'count and by how many neighbours each pass reads. Mask 5 reads more, and ' +
    'it is the only one exact along the axes; the type choice costs nothing ' +
    'because the same two passes serve every type.',
    CvFmtFloat(Ms[2], 1) + ' ms mask 5', Patch, CvAccentBlue);
end;

procedure TCV656Page.Build;
var
  Patch: TMRaster;
  Plate: TRasterPlane8;
  DL1, DL2M3, DL2M5, D1Dot, D2Dot: TCVTOOLFloatMap;
  DotPlate: TRasterPlane8;
  R3, R5: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Plate := nil;
  DL1 := nil; DL2M3 := nil; DL2M5 := nil; R3 := nil; R5 := nil;
  D1Dot := nil; D2Dot := nil; DotPlate := nil;
  Perf := TCvPerfLog.Create;
  try
    Plate := BuildPlate;
    DL1 := DistanceTransformPlane(Plate, dtL1, 3, nil);
    DL2M3 := DistanceTransformPlane(Plate, dtL2, 3, nil);
    DL2M5 := DistanceTransformPlane(Plate, dtL2, 5, nil);
    DotPlate := BuildDotPlate;
    D1Dot := DistanceTransformPlane(DotPlate, dtL1, 3, nil);
    D2Dot := DistanceTransformPlane(DotPlate, dtL2, 3, nil);
    R3 := TMRaster.Create;
    R3.SetSize(PlateW, PlateH, 0);
    NormalizeDistanceToRaster(DL2M3, R3, 60);
    R5 := TMRaster.Create;
    R5.SetSize(PlateW, PlateH, 0);
    NormalizeDistanceToRaster(DL2M5, R5, 60);

    NewPatch; BuildMapCard(Self, Plate, R3, R5, Patch);
    NewPatch; BuildCentreCard(Self, DL2M3, DL2M5, Patch);
    NewPatch; BuildIsotropyCard(Self, D1Dot, D2Dot, Patch);
    NewPatch; BuildMaskCard(Self, DL2M3, DL2M5, Patch);
    NewPatch; BuildExactCard(Self, DL2M3, DL2M5, Patch);
    NewPatch; BuildCostCard(Self, Plate, Patch, Perf);

    AddCardParam(0, 'RADIUS', IntToStr(DiscR));
    AddCardParam(1, 'RADIUS', IntToStr(DiscR));
    AddCardParam(2, 'RADIUS', IntToStr(DiscR));
    AddCardParam(3, 'RADIUS', IntToStr(DiscR));
    AddCardParam(4, 'RADIUS', IntToStr(DiscR));
    AddCardParam(5, 'RADIUS', IntToStr(DiscR));

    AddNote('DistanceTransformPlane(Src, DistanceType, MaskSize, Labels) returns a TCVTOOLFloatMap; zero pixels are the sources.');
    AddNote('Mask 3 L2 weights: 0.955 orthogonal, 1.3693 diagonal. Mask 5 L2 weights: 1, 1.4, 2.1969.');
    AddNote('The plate is a 60 px disc and a 70 px square on a zero background; the closed form 60 - |dx| holds on the centre row.');
  finally
    Perf.Free;
    if D2Dot <> nil then D2Dot.Free;
    if D1Dot <> nil then D1Dot.Free;
    if DotPlate <> nil then DotPlate.Free;
    if R5 <> nil then R5.Free;
    if R3 <> nil then R3.Free;
    if DL2M5 <> nil then DL2M5.Free;
    if DL2M3 <> nil then DL2M3.Free;
    if DL1 <> nil then DL1.Free;
    if Plate <> nil then Plate.Free;
  end;
end;

constructor TCV656Page.Create;
begin
  inherited Create('_656_CvTool_DistanceFields', 'Distance: L1, L2 and chamfer',
    'One disc, two chamfer masks, one closed form to check them.');
  FRadius := 60;
  DiscR := 60;
end;

function CreatePage: TCVPage;
begin
  Result := TCV656Page.Create;
end;

end.
