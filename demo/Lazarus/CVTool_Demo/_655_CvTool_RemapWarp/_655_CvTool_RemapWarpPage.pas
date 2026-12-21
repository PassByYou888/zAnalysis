unit _655_CvTool_RemapWarpPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  Rotation is the cheapest warp there is, which makes it the right probe for
  the resampler itself. This page rotates one synthetic spoke plate by 30
  degrees through WarpAffinePlane, rebuilds the same geometry by hand through
  RemapPlane, and then reads the differences: nearest vs linear grey levels,
  border policy, and the round trip back to zero degrees. }


{
  Ported from S:\CVTool_Demo\_655_CvTool_RemapWarp\CV655Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp;

type
  TCV655Page = class(TCVPage)
  private
    FAngle: Double;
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
  { Live rotation, shared by every card on the page. }
  Angle: Double;

procedure TCV655Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ANGLE') then
    begin
      FAngle := EnsureRange(StrToFloatDef(V, 30), -60, 60);
      Angle := FAngle;
    end;
end;

const
  PlateW = 320;
  PlateH = 240;
  CX = 160;
  CY = 120;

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

{ Spoke plate: 3 degree rays out to 115 px, two thin rings at 45 and 90,
  and a 4 px checker patch in the left corner, so both radial and
  rectangular detail exist to alias. }
function BuildPlate: TRasterPlane8;
var
  X, Y, A, R, X1, Y1: Integer;
  Rad: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  for A := 0 to 59 do
    begin
      Rad := A * 3 * Pi / 180;
      for R := 12 to 115 do
        begin
          X1 := CX + Round(R * Cos(Rad));
          Y1 := CY + Round(R * Sin(Rad));
          if (X1 >= 0) and (X1 < PlateW) and (Y1 >= 0) and (Y1 < PlateH) then
              Result.Pixel[X1, Y1] := 255;
        end;
    end;
  for R := 45 to 46 do
    for A := 0 to 359 do
      begin
        Rad := A * Pi / 180;
        X1 := CX + Round(R * Cos(Rad));
        Y1 := CY + Round(R * Sin(Rad));
        if (X1 >= 0) and (X1 < PlateW) and (Y1 >= 0) and (Y1 < PlateH) then
            Result.Pixel[X1, Y1] := 128;
      end;
  for Y := 164 to 216 do
    for X := 24 to 76 do
      begin
        if ((X div 4) + (Y div 4)) mod 2 = 0 then
            Result.Pixel[X, Y] := 235
        else
            Result.Pixel[X, Y] := 20;
      end;
  { A bright 2 px ring. Without it every border policy would copy the same
    black edge pixel and the frame mean could not tell them apart. }
  for Y := 0 to PlateH - 1 do
    for X := 0 to 1 do
      begin
        Result.Pixel[X, Y] := 190;
        Result.Pixel[PlateW - 1 - X, Y] := 190;
      end;
  for X := 0 to PlateW - 1 do
    for Y := 0 to 1 do
      begin
        Result.Pixel[X, Y] := 190;
        Result.Pixel[X, PlateH - 1 - Y] := 190;
      end;
end;

{ Number of distinct grey levels in the plane. Nearest keeps the original
  few levels, linear manufactures the in between ones. }
function UniqueLevels(const Plane: TRasterPlane8): Integer;
var
  X, Y, V, N: Integer;
  Seen: array[0..255] of Boolean;
begin
  for V := 0 to 255 do
      Seen[V] := False;
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
        Seen[Plane.Pixel[X, Y]] := True;
  N := 0;
  for V := 0 to 255 do
    if Seen[V] then
        Inc(N);
  Result := N;
end;

function MeanAbsDiff(const A, B: TRasterPlane8): Double;
var
  X, Y, D: Integer;
  Sum: Double;
begin
  Sum := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := Abs(A.Pixel[X, Y] - B.Pixel[X, Y]);
        Sum := Sum + D;
      end;
  Result := Sum / (A.Width * A.Height);
end;

{ Mean of the top left 36 px square, which a 30 degree turn drags entirely
  outside the source, so it holds only what the border policy wrote. }
function CornerMean(const Plane: TRasterPlane8): Double;
var
  X, Y, N: Integer;
  Sum: Double;
begin
  Sum := 0; N := 0;
  for Y := 0 to 35 do
    for X := 0 to 35 do
      begin
        Sum := Sum + Plane.Pixel[X, Y];
        Inc(N);
      end;
  Result := Sum / N;
end;

{ ---- card 1: the plate, nearest and linear ------------------------------ }

procedure BuildPlateCard(const Page: TCVPage; const Plate, Nearest, Linear: TRasterPlane8;
  const Patch: TMRaster);
begin
  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 10, 100, 66);
  BlitPlane(Patch, Nearest, 118, 10, 100, 66);
  BlitPlane(Patch, Linear, 230, 10, 100, 66);
  Patch.DrawText('source', 6, 82, 9, CvMuted);
  Patch.DrawText('nearest', 118, 82, 9, CvMuted);
  Patch.DrawText('linear', 230, 82, 9, CvMuted);
  Patch.DrawText(CvFmtFloat(Angle, 1) + ' degrees about the centre', 6, 100, 9,
    CvDim);
  Patch.DrawText('the spokes turn into steps under nearest', 6, 114, 9, CvAccentCyan);
  Patch.DrawText('rings and checker keep their edges under linear', 6, 128, 9,
    CvAccentGreen);
  Page.AddCard('One rotation, two samplers',
    'A 30 degree rotation asks every destination pixel for a source point that ' +
    'is almost never an integer. Nearest snaps it to the closest pixel, ' +
    'linear averages the four around it; on 1 px spokes the first answer is a ' +
    'staircase and the second is a grey ramp.',
    CvFmtFloat(Angle, 1) + ' deg, 320x240', Patch, CvAccentBlue);
end;

{ ---- card 2: the same geometry through Remap ---------------------------- }

procedure BuildRemapCard(const Page: TCVPage; const Warped, Remapped: TRasterPlane8;
  const Patch: TMRaster; const Mismatch: Integer);
begin
  ClearPatch(Patch);
  BlitPlane(Patch, Warped, 6, 10, 150, 112);
  BlitPlane(Patch, Remapped, 176, 10, 150, 112);
  Patch.DrawText('warpAffine, linear', 6, 128, 9, CvMuted);
  Patch.DrawText('remap, hand built maps', 176, 128, 9, CvMuted);
  Patch.DrawText('pixels over one level apart: ' + CvFmtInt(Mismatch), 6, 144, 9,
    CvAccentCyan);
  Page.AddCard('Remap is the warp without a matrix',
    'WarpAffinePlane inverts the matrix once and then samples; RemapPlane takes ' +
    'the maps you built. Feeding Remap the inverted matrix makes them agree ' +
    'almost everywhere, which is the strongest statement available: the ' +
    'matrix path is only a convenience over the map path.',
    'mismatch ' + CvFmtInt(Mismatch) + ' px', Patch, CvAccentCyan);
end;

{ ---- card 3: border policy ---------------------------------------------- }

procedure BuildBorderCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  M: TCVTOOLAffineMatrix;
  B: array[0..2] of TCVTOOLBorderMode;
  Means: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  P: TRasterPlane8;
  I: Integer;
begin
  M := CVTOOLRotationMatrix2D(CX, CY, Angle, 1.0);
  B[0] := bmConstant; B[1] := bmReplicate; B[2] := bmReflect101;
  Names[0] := 'constant'; Names[1] := 'replicate'; Names[2] := 'reflect101';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentCyan; Cols[2] := CvAccentViolet;
  for I := 0 to 2 do
    begin
      P := WarpAffinePlane(Src, M, PlateW, PlateH, rmLinear, B[I], 0, False);
      Means[I] := CornerMean(P);
      P.Free;
      Page.AddMetric('BORDER_' + IntToStr(I), CvFmtFloat(Means[I], 2));
    end;
  Page.AddMetric('BORDER_MODES', '0=const,1=repl,2=refl');

  ClearPatch(Patch);
  BarPlot(Patch, Means, Names, Cols, 82, 58, 26, 92, 60, 1);
  Patch.DrawText('mean of the top left 36 px square, 0..255', 4, 126, 9, CvDim);
  Patch.DrawText('that square is fully outside, so only the policy shows', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('The border is where the rotation leaves',
    'A 30 degree turn pulls the corners out of the source. Constant writes the ' +
    'value you passed, replicate repeats the edge pixel, reflect101 mirrors ' +
    'one pixel in. The plate carries a bright 2 px ring so replicate shows up; ' +
    'reflect101 mirrors coordinates up to 150 px away, lands back inside the ' +
    'dark interior and reads like constant on a corner this large.',
    CvFmtFloat(Means[1], 0) + ' vs ' + CvFmtFloat(Means[0], 0), Patch, CvAccentViolet);
end;

{ ---- card 4: the round trip --------------------------------------------- }

procedure BuildRoundTripCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  M1, M2: TCVTOOLAffineMatrix;
  A, B: TRasterPlane8;
  Err: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  X, Y, D: Integer;
  Sum: Double;
begin
  M1 := CVTOOLRotationMatrix2D(CX, CY, Angle, 1.0);
  M2 := CVTOOLRotationMatrix2D(CX, CY, -Angle, 1.0);
  A := WarpAffinePlane(Src, M1, PlateW, PlateH, rmNearest, bmConstant, 0, False);
  B := WarpAffinePlane(A, M2, PlateW, PlateH, rmNearest, bmConstant, 0, False);
  Sum := 0;
  for Y := 60 to 180 do
    for X := 100 to 220 do
        Sum := Sum + Abs(Src.Pixel[X, Y] - B.Pixel[X, Y]);
  Err[0] := Sum / (121 * 121);
  B.Free; A.Free;

  A := WarpAffinePlane(Src, M1, PlateW, PlateH, rmLinear, bmConstant, 0, False);
  B := WarpAffinePlane(A, M2, PlateW, PlateH, rmLinear, bmConstant, 0, False);
  Sum := 0;
  for Y := 60 to 180 do
    for X := 100 to 220 do
        Sum := Sum + Abs(Src.Pixel[X, Y] - B.Pixel[X, Y]);
  Err[1] := Sum / (121 * 121);
  B.Free; A.Free;

  Page.AddMetric('RT_NEAREST', CvFmtFloat(Err[0], 2));
  Page.AddMetric('RT_LINEAR', CvFmtFloat(Err[1], 2));
  Names[0] := 'nearest'; Names[1] := 'linear';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentGreen;

  ClearPatch(Patch);
  BarPlot(Patch, Err, Names, Cols, 82, 58, 60, 120, 66, 1);
  Patch.DrawText('mean abs error after +30 then -30 degrees', 4, 126, 9, CvDim);
  Patch.DrawText('linear smears on both passes, nearest snaps back', 4, 140, 9,
    CvAccentRose);
  Page.AddCard('The round trip punishes the smoother sampler',
    'Rotating out and back cannot restore a pixel that was never read. Nearest ' +
    'snaps every sample onto an original pixel, so the second pass can land on ' +
    'the same values it started from; linear blends four neighbours twice and ' +
    'the contrast never comes back. Blurring is the better sampler for one ' +
    'pass and the worse one for two.',
    CvFmtFloat(Err[0], 1) + ' vs ' + CvFmtFloat(Err[1], 1), Patch, CvAccentRose);
end;

{ ---- card 5: the inverse flag ------------------------------------------- }

procedure BuildInverseCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Mismatch: Integer; const A, B: TRasterPlane8);
begin
  ClearPatch(Patch);
  BlitPlane(Patch, A, 6, 10, 150, 112);
  BlitPlane(Patch, B, 176, 10, 150, 112);
  Patch.DrawText('M(+30), InverseMap true', 6, 128, 9, CvMuted);
  Patch.DrawText('M(-30), InverseMap false', 176, 128, 9, CvMuted);
  Patch.DrawText('pixels over one level apart: ' + CvFmtInt(Mismatch), 6, 144, 9,
    CvAccentCyan);
  Page.AddCard('The flag flips the direction',
    'The same forward matrix, once declared as an inverse map, produces the ' +
    'opposite turn: two calls that differ only in the flag agree pixel for ' +
    'pixel. Passing the wrong flag is not a small error, it is the other ' +
    'rotation.',
    'mismatch ' + CvFmtInt(Mismatch) + ' px', Patch, CvAccentCyan);
end;

{ ---- card 6: cost -------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  M: TCVTOOLAffineMatrix;
  MapX, MapY: TCVTOOLFloatMap;
  P: TRasterPlane8;
  Inv: TCVTOOLAffineMatrix;
  Pt: TCVTOOLPoint2F;
  X, Y, J: Integer;
begin
  M := CVTOOLRotationMatrix2D(CX, CY, Angle, 1.0);
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentBlue; Cols[2] := CvAccentGreen;
  Names[0] := 'warp near'; Names[1] := 'warp linear'; Names[2] := 'remap linear';

  Perf.Start;
  for J := 1 to 10 do
    begin
      P := WarpAffinePlane(Src, M, PlateW, PlateH, rmNearest, bmConstant, 0, False);
      P.Free;
    end;
  Perf.Stop('cost_warp_nearest', 'snap');
  Ms[0] := Perf.ByName('cost_warp_nearest').Milliseconds / 10;

  Perf.Start;
  for J := 1 to 10 do
    begin
      P := WarpAffinePlane(Src, M, PlateW, PlateH, rmLinear, bmConstant, 0, False);
      P.Free;
    end;
  Perf.Stop('cost_warp_linear', 'four taps');
  Ms[1] := Perf.ByName('cost_warp_linear').Milliseconds / 10;

  MapX := TCVTOOLFloatMap.Create;
  MapY := TCVTOOLFloatMap.Create;
  try
    MapX.SetSize(PlateW, PlateH, 0);
    MapY.SetSize(PlateW, PlateH, 0);
    Inv := CVTOOLInvertAffine(M);
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        begin
          Pt := CVTOOLAffineApply(Inv, X, Y);
          MapX.Value[X, Y] := Pt.X;
          MapY.Value[X, Y] := Pt.Y;
        end;
    Perf.Start;
    for J := 1 to 10 do
      begin
        P := RemapPlane(Src, MapX, MapY, rmLinear, bmConstant, 0);
        P.Free;
      end;
    Perf.Stop('cost_remap', 'maps prebuilt');
    Ms[2] := Perf.ByName('cost_remap').Milliseconds / 10;
  finally
    MapY.Free;
    MapX.Free;
  end;

  Page.AddMetric('COST_WARP_NEAR_MS', CvFmtFloat(Ms[0], 2));
  Page.AddMetric('COST_WARP_LIN_MS', CvFmtFloat(Ms[1], 2));
  Page.AddMetric('COST_REMAP_MS', CvFmtFloat(Ms[2], 2));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 26, 92, 60, 2);
  Patch.DrawText('ms per call, ten calls averaged, 320 x 240', 4, 126, 9, CvDim);
  { Short enough to end inside the 360 px patch: the caption is clipped by the
    raster edge, not wrapped. }
  CvPatchText(Patch, 'the matrix costs a build, the map is reusable', 4, 140, 9,
    CvAccentCyan);
  Page.AddCard('Sampling dominates the cost',
    'Both paths pay one comparison per pixel for nearest and four taps for ' +
    'linear; building the 76 800 map entries is outside the timed call. The ' +
    'matrix route is a convenience, not a speed trick.',
    CvFmtFloat(Ms[1], 2) + ' ms linear', Patch, CvAccentRose);
end;

procedure TCV655Page.Build;
var
  Patch: TMRaster;
  Src, Nearest, Linear, Remapped, InvA, InvB: TRasterPlane8;
  M1, M2: TCVTOOLAffineMatrix;
  MapX, MapY: TCVTOOLFloatMap;
  Inv: TCVTOOLAffineMatrix;
  Pt: TCVTOOLPoint2F;
  X, Y, Mismatch, FlipMismatch: Integer;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Src := nil; Nearest := nil; Linear := nil; Remapped := nil;
  InvA := nil; InvB := nil; MapX := nil; MapY := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildPlate;
    M1 := CVTOOLRotationMatrix2D(CX, CY, Angle, 1.0);
    M2 := CVTOOLRotationMatrix2D(CX, CY, -Angle, 1.0);
    Nearest := WarpAffinePlane(Src, M1, PlateW, PlateH, rmNearest, bmConstant, 0, False);
    Linear := WarpAffinePlane(Src, M1, PlateW, PlateH, rmLinear, bmConstant, 0, False);

    MapX := TCVTOOLFloatMap.Create;
    MapY := TCVTOOLFloatMap.Create;
    MapX.SetSize(PlateW, PlateH, 0);
    MapY.SetSize(PlateW, PlateH, 0);
    Inv := CVTOOLInvertAffine(M1);
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        begin
          Pt := CVTOOLAffineApply(Inv, X, Y);
          MapX.Value[X, Y] := Pt.X;
          MapY.Value[X, Y] := Pt.Y;
        end;
    Remapped := RemapPlane(Src, MapX, MapY, rmLinear, bmConstant, 0);

    Mismatch := 0;
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        if Abs(Linear.Pixel[X, Y] - Remapped.Pixel[X, Y]) > 1 then
            Inc(Mismatch);

    InvA := WarpAffinePlane(Src, M1, PlateW, PlateH, rmLinear, bmConstant, 0, True);
    InvB := WarpAffinePlane(Src, M2, PlateW, PlateH, rmLinear, bmConstant, 0, False);
    FlipMismatch := 0;
    for Y := 0 to PlateH - 1 do
      for X := 0 to PlateW - 1 do
        if Abs(InvA.Pixel[X, Y] - InvB.Pixel[X, Y]) > 1 then
            Inc(FlipMismatch);

    AddMetric('UNIQ_NEAREST', CvFmtInt(UniqueLevels(Nearest)));
    AddMetric('UNIQ_LINEAR', CvFmtInt(UniqueLevels(Linear)));
    AddMetric('REMAP_WARP_MISMATCH', CvFmtInt(Mismatch));
    AddMetric('INV_FLIP_MISMATCH', CvFmtInt(FlipMismatch));

    NewPatch; BuildPlateCard(Self, Src, Nearest, Linear, Patch);
    NewPatch; BuildRemapCard(Self, Linear, Remapped, Patch, Mismatch);
    NewPatch; BuildBorderCard(Self, Src, Patch);
    NewPatch; BuildRoundTripCard(Self, Src, Patch);
    NewPatch; BuildInverseCard(Self, Src, Patch, FlipMismatch, InvA, InvB);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddCardParam(0, 'ANGLE', CvFmtFloat(Angle, 1));
    AddCardParam(1, 'ANGLE', CvFmtFloat(Angle, 1));
    AddCardParam(2, 'ANGLE', CvFmtFloat(Angle, 1));
    AddCardParam(3, 'ANGLE', CvFmtFloat(Angle, 1));
    AddCardParam(4, 'ANGLE', CvFmtFloat(Angle, 1));
    AddCardParam(5, 'ANGLE', CvFmtFloat(Angle, 1));

    AddNote('WarpAffinePlane(Src, M, W, H, Method, Border, BorderValue, InverseMap); M maps source to destination unless InverseMap is true.');
    AddNote('RemapPlane takes the inverse maps, so it reproduces warpAffine when fed CVTOOLInvertAffine(M).');
    AddNote('Rotation is 30 degrees about (160,120); the plate is a 3 degree spoke fan plus a 4 px checker.');
  finally
    Perf.Free;
    if MapY <> nil then MapY.Free;
    if MapX <> nil then MapX.Free;
    if InvB <> nil then InvB.Free;
    if InvA <> nil then InvA.Free;
    if Remapped <> nil then Remapped.Free;
    if Linear <> nil then Linear.Free;
    if Nearest <> nil then Nearest.Free;
    if Src <> nil then Src.Free;
  end;
end;

constructor TCV655Page.Create;
begin
  inherited Create('_655_CvTool_RemapWarp', 'Remap vs warpAffine',
    'One 30 degree turn, three ways to resample it.');
  FAngle := 30;
  Angle := 30;
end;

function CreatePage: TCVPage;
begin
  Result := TCV655Page.Create;
end;

end.
