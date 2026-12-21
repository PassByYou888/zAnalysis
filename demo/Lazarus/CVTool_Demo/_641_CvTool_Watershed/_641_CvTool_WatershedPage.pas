unit _641_CvTool_WatershedPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  WatershedRaster is marker controlled: the seeds decide how many basins exist,
  the gradient only decides where the seam between them lands. This page plants
  seeds on three known discs, plants a second seed inside one of them, then adds
  gradient noise and a mean-shift pre-pass to separate "the map changed" from
  "the seam moved". }


{
  Ported from S:\CVTool_Demo\_641_CvTool_Watershed\CV641Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Segmentation;

type
  TCV641Page = class(TCVPage)
  private
    FNoise: Integer;
    FMsSr: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G641Noise: Integer;
  G641MsSr: Integer;

procedure TCV641Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'NOISE') then
    begin
      FNoise := EnsureRange(StrToIntDef(V, 25), 0, 60);
      G641Noise := FNoise;
    end
  else if SameText(Name, 'MSSR') then
    begin
      FMsSr := EnsureRange(StrToIntDef(V, 20), 6, 60);
      G641MsSr := FMsSr;
    end;
end;

const
  SceneW = 256;
  SceneH = 256;
  DiscAX = 72;
  DiscAY = 96;
  DiscBX = 150;
  DiscBY = 100;
  DiscCX = 118;
  DiscCY = 176;
  DiscAR = 38;
  DiscBR = 34;
  DiscCR = 30;
  SeedR = 7;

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

{ Nearest sampled copy of a raster into a panel. }
procedure BlitScene(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          Dst.Pixel[X0 + X, Y0 + Y] := Src.Pixel[PX, PY];
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

{ Label map as flat blocks: a split basin shows up as two colours, not as a
  number the reader has to trust. }
procedure BlitLabels(const Dst: TMRaster; const Map: TCVTOOLLabelMap;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, L: Integer;
  C: TRColor;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Map.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Map.Width div W;
          L := Map.Labels[PX, PY];
          case L of
            0: C := CvBg;
            1: C := RColor(70, 110, 200);
            2: C := RColor(70, 180, 120);
            3: C := RColor(210, 140, 60);
            4: C := RColor(190, 80, 150);
          else
            C := RColor(150, 150, 110);
          end;
          Dst.Pixel[X0 + X, Y0 + Y] := C;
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

function Clamp8(const V: Integer): Byte;
begin
  if V < 0 then Result := 0
  else if V > 255 then Result := 255
  else Result := V;
end;

{ ---- scene -------------------------------------------------------------- }

{ Three discs, the big one overlapping the top of the middle one, on a vertical
  ramp. Noise is uniform in all three channels so the gradient sees ridges and
  the colour scene stays readable. }
procedure MakeDiscScene(const Dst: TMRaster; const Noise: Integer);
var
  X, Y, Rnd, N, Ramp, DA, DB, DC, Drill: Integer;
  R, G, B: Integer;
begin
  Dst.SetSize(SceneW, SceneH);
  Rnd := 987654;
  for Y := 0 to SceneH - 1 do
    for X := 0 to SceneW - 1 do
      begin
        Rnd := (Rnd * 1103515245 + 12345) and $7FFFFFFF;
        N := 0;
        if Noise > 0 then
            N := (Rnd shr 13) mod (Noise * 2 + 1) - Noise;
        Ramp := 60 + Y * 60 div SceneH;
        R := Ramp;
        G := Ramp;
        B := Ramp + 10;
        { Y axis points down, so Pick Y up before the distance test. }
        Drill := Sqr(X - DiscAX) + Sqr(Y - DiscAY);
        if Drill <= Sqr(DiscAR) then
          begin
            R := 200; G := 90; B := 70;
          end;
        Drill := Sqr(X - DiscBX) + Sqr(Y - DiscBY);
        if Drill <= Sqr(DiscBR) then
          begin
            R := 80; G := 190; B := 110;
          end;
        Drill := Sqr(X - DiscCX) + Sqr(Y - DiscCY);
        if Drill <= Sqr(DiscCR) then
          begin
            R := 90; G := 110; B := 200;
          end;
        Dst.Pixel[X, Y] := RColor(Clamp8(R + N), Clamp8(G + N), Clamp8(B + N));
      end;
end;

procedure PlantSeed(const Map: TCVTOOLLabelMap;
  const Cx, Cy, R, LabelValue: Integer);
var
  X, Y: Integer;
begin
  for Y := Cy - R to Cy + R do
    for X := Cx - R to Cx + R do
      if (X >= 0) and (X < Map.Width) and (Y >= 0) and (Y < Map.Height) then
        if Sqr(X - Cx) + Sqr(Y - Cy) <= Sqr(R) then
            Map.Labels[X, Y] := LabelValue;
end;

{ Seeds = 3 plants one per disc; Seeds = 4 plants two inside the middle disc. }
function NewMarkers(const Seeds: Integer): TCVTOOLLabelMap;
begin
  Result := TCVTOOLLabelMap.Create;
  Result.SetSize(SceneW, SceneH, 0);
  if Seeds = 0 then
      Exit;
  PlantSeed(Result, DiscAX, DiscAY, SeedR, 1);
  PlantSeed(Result, DiscBX, DiscBY, SeedR, 2);
  if Seeds >= 4 then
    begin
      PlantSeed(Result, DiscBX - 16, DiscBY + 5, 5, 3);
      PlantSeed(Result, DiscCX, DiscCY, SeedR, 4);
    end
  else
      PlantSeed(Result, DiscCX, DiscCY, SeedR, 3);
end;

{ ---- measurements ------------------------------------------------------- }

function MaxLabel(const Map: TCVTOOLLabelMap): Integer;
var
  X, Y, L: Integer;
begin
  Result := 0;
  for Y := 0 to Map.Height - 1 do
    for X := 0 to Map.Width - 1 do
      begin
        L := Map.Labels[X, Y];
        if L > Result then
            Result := L;
      end;
end;

function Unlabelled(const Map: TCVTOOLLabelMap): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Map.Height - 1 do
    for X := 0 to Map.Width - 1 do
      if Map.Labels[X, Y] = 0 then
          Inc(Result);
end;

function BoundaryPixels(const Map: TCVTOOLLabelMap): Integer;
var
  X, Y, L: Integer;
begin
  Result := 0;
  for Y := 0 to Map.Height - 2 do
    for X := 0 to Map.Width - 2 do
      begin
        L := Map.Labels[X, Y];
        if (L <> Map.Labels[X + 1, Y]) or (L <> Map.Labels[X, Y + 1]) then
            Inc(Result);
      end;
end;

function Disagreement(const A, B: TCVTOOLLabelMap): Integer;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      if A.Labels[X, Y] <> B.Labels[X, Y] then
          Inc(Result);
end;

{ Grey mean and standard deviation inside a window; mean-shift claims a lower
  deviation while the disc edge keeps its contrast. }
procedure WindowStats(const Src: TRasterPlane8; const X0, Y0, W, H: Integer;
  out Mean, Std: Double);
var
  X, Y: Integer;
  Sum, SumSq, N, V: Double;
begin
  Sum := 0; SumSq := 0; N := 0;
  for Y := Y0 to Y0 + H - 1 do
    for X := X0 to X0 + W - 1 do
      begin
        V := Src.Pixel[X, Y];
        Sum := Sum + V;
        SumSq := SumSq + V * V;
        N := N + 1;
      end;
  Mean := Sum / N;
  Std := Sqrt(Max(0, SumSq / N - Mean * Mean));
end;

function GrayOf(const Src: TMRaster): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.BuildFromRaster(Src, gmAverage);
end;

{ Flood the same three seeds on a given raster and report the seam length. }
function FloodBoundary(const R: TMRaster): Integer;
var
  M: TCVTOOLLabelMap;
begin
  M := NewMarkers(3);
  try
    WatershedRaster(R, M);
    Result := BoundaryPixels(M);
  finally
    M.Free;
  end;
end;

{ ---- card 1: the seeds are the answer ----------------------------------- }

procedure BuildSeedCard(const Page: TCVPage; const Scene: TMRaster;
  const Patch: TMRaster);
var
  M3, M4: TCVTOOLLabelMap;
  Ok3, Ok4: Boolean;
  L3, L4, U3, U4: Integer;
begin
  M3 := nil; M4 := nil;
  try
    M3 := NewMarkers(3);
    Ok3 := WatershedRaster(Scene, M3);
    L3 := MaxLabel(M3);
    U3 := Unlabelled(M3);
    M4 := NewMarkers(4);
    Ok4 := WatershedRaster(Scene, M4);
    L4 := MaxLabel(M4);
    U4 := Unlabelled(M4);

    Page.AddMetric('SEEDS3_LABELS', CvFmtInt(L3));
    Page.AddMetric('SEEDS3_UNLABELED', CvFmtInt(U3));
    Page.AddMetric('SEEDS4_LABELS', CvFmtInt(L4));
    Page.AddMetric('SEEDS4_UNLABELED', CvFmtInt(U4));
    Page.AddMetric('SEEDS3_OK', BoolToStr(Ok3, True));
    Page.AddMetric('SEEDS4_OK', BoolToStr(Ok4, True));

    ClearPatch(Patch);
    BlitLabels(Patch, M3, 4, 24, 148, 148);
    BlitLabels(Patch, M4, 184, 24, 148, 148);
    Patch.DrawText('3 seeds: ' + CvFmtInt(L3) + ' basins', 4, 4, 9, CvMuted);
    Patch.DrawText('4 seeds: ' + CvFmtInt(L4) + ' basins', 184, 4, 9, CvMuted);
    Patch.DrawText('one extra seed inside the middle disc splits it in two, ' +
      CvFmtInt(U3) + ' px left unlabelled', 4, 130, 9, CvAccentCyan);
    Patch.DrawText('the discs are circles of 38/34/30 px on a known ramp', 4, 142, 9, CvDim);
    Page.AddCard('The seed count is the basin count',
      'Flooding starts from the labels that are already there and never merges ' +
      'two labels, so four seeds give four basins even when two of them sit on the ' +
      'same disc. The gradient decides only which side of the seam each pixel joins.',
      CvFmtInt(L3) + ' -> ' + CvFmtInt(L4) + ' basins', Patch, CvAccentBlue);
  finally
    if M4 <> nil then M4.Free;
    if M3 <> nil then M3.Free;
  end;
end;

{ ---- card 2: noise moves the seam, not the map -------------------------- }

procedure BuildNoiseCard(const Page: TCVPage;
  const Patch: TMRaster);
var
  Clean, Noisy: TMRaster;
  MC, MN: TCVTOOLLabelMap;
  Drift, BC, BN, LC, LN: Integer;
begin
  Clean := nil; Noisy := nil;
  MC := nil; MN := nil;
  try
    Clean := TMRaster.Create;
    MakeDiscScene(Clean, 0);
    Noisy := TMRaster.Create;
    MakeDiscScene(Noisy, G641Noise);

    MC := NewMarkers(3);
    WatershedRaster(Clean, MC);
    MC.Free;
    MC := NewMarkers(3);
    WatershedRaster(Clean, MC);
    BC := BoundaryPixels(MC);
    LC := MaxLabel(MC);

    MN := NewMarkers(3);
    WatershedRaster(Noisy, MN);
    BN := BoundaryPixels(MN);
    LN := MaxLabel(MN);
    Drift := Disagreement(MC, MN);

    Page.AddMetric('NOISE0_BOUNDARY', CvFmtInt(BC));
    Page.AddMetric('NOISE25_BOUNDARY', CvFmtInt(BN));
    Page.AddMetric('NOISE25_DRIFT', CvFmtInt(Drift));
    Page.AddMetric('NOISE0_LABELS', CvFmtInt(LC));
    Page.AddMetric('NOISE25_LABELS', CvFmtInt(LN));

    ClearPatch(Patch);
    BlitLabels(Patch, MC, 4, 24, 148, 148);
    BlitLabels(Patch, MN, 184, 24, 148, 148);
    Patch.DrawText('clean', 4, 4, 9, CvMuted);
    Patch.DrawText('noise +-' + IntToStr(G641Noise), 184, 4, 9, CvMuted);
    Patch.DrawText('seam ' + CvFmtInt(BC) + ' -> ' + CvFmtInt(BN) + ' px, map differs on ' +
      CvFmtInt(Drift), 4, 130, 9, CvAccentCyan);
    Patch.DrawText('basin count stays ' + CvFmtInt(LC) + ' on both', 4, 142, 9, CvDim);
    Page.AddCard('Noise buys a ragged seam, not a new basin',
      'The labels survive because they were planted, not detected. What noise does ' +
      'is move the seam by a few pixels and add boundary length: the count never ' +
      'changes, only the shape of the border.',
      CvFmtInt(Drift) + ' px changed', Patch, CvAccentGreen);
    Page.AddCardParam(Page.CardCount - 1, 'NOISE', IntToStr(G641Noise));
  finally
    if MN <> nil then MN.Free;
    if MC <> nil then MC.Free;
    if Noisy <> nil then Noisy.Free;
    if Clean <> nil then Clean.Free;
  end;
end;

{ ---- card 3: no seed, no flood ------------------------------------------ }

procedure BuildSeedlessCard(const Page: TCVPage; const Scene: TMRaster;
  const Patch: TMRaster);
var
  M: TCVTOOLLabelMap;
  Ok: Boolean;
  U, L: Integer;
begin
  M := nil;
  try
    M := NewMarkers(0);
    Ok := WatershedRaster(Scene, M);
    U := Unlabelled(M);
    L := MaxLabel(M);
    Page.AddMetric('ZERO_SEED_RESULT', BoolToStr(Ok, True));
    Page.AddMetric('ZERO_SEED_LABELS', CvFmtInt(L));
    Page.AddMetric('ZERO_SEED_UNLABELED', CvFmtInt(U));

    ClearPatch(Patch);
    BlitLabels(Patch, M, 94, 24, 148, 148);
    Patch.DrawText('markers all zero', 94, 4, 9, CvMuted);
    Patch.DrawText('returned ' + BoolToStr(Ok, True) + ', labels ' + CvFmtInt(L) +
      ', unlabelled ' + CvFmtInt(U), 4, 130, 9, CvAccentRose);
    Patch.DrawText('a zero seed is not a hint, it is a request for nothing', 4, 142, 9, CvDim);
    Page.AddCard('Without a seed the call returns False and touches nothing',
      'The flood seeds the priority queue from the labelled pixels. With none, the ' +
      'queue is empty from the first step, so the function reports False and leaves ' +
      'the map exactly as it was: every pixel still zero.',
      'False, ' + CvFmtInt(U) + ' px unlabelled', Patch, CvAccentRose);
  finally
    if M <> nil then M.Free;
  end;
end;

{ ---- card 4: mean-shift before the flood -------------------------------- }

procedure BuildMeanShiftCard(const Page: TCVPage;
  const Patch: TMRaster);
var
  Noisy, Small, Wide: TMRaster;
  G0, GS, GW: TRasterPlane8;
  Std0, StdS, StdW, Mi0, MiS, MiW, Mb0, MbS, MbW, C0, CS, CW: Double;
  B0, BS, BW: Integer;
begin
  Noisy := nil; Small := nil; Wide := nil;
  G0 := nil; GS := nil; GW := nil;
  try
    Noisy := TMRaster.Create;
    MakeDiscScene(Noisy, G641Noise);
    Small := PyrMeanShiftFilteringRaster(Noisy, 5, G641MsSr, 1);
    Wide := PyrMeanShiftFilteringRaster(Noisy, 9, G641MsSr * 2, 1);

    G0 := GrayOf(Noisy);
    GS := GrayOf(Small);
    GW := GrayOf(Wide);
    { Flat background window: noise lives here, so its deviation is the noise level. }
    WindowStats(G0, 20, 20, 24, 24, Mb0, Std0);
    WindowStats(GS, 20, 20, 24, 24, MbS, StdS);
    WindowStats(GW, 20, 20, 24, 24, MbW, StdW);
    { Disc interior window: contrast against the background is what must survive. }
    WindowStats(G0, DiscAX - 8, DiscAY - 8, 16, 16, Mi0, C0);
    WindowStats(GS, DiscAX - 8, DiscAY - 8, 16, 16, MiS, CS);
    WindowStats(GW, DiscAX - 8, DiscAY - 8, 16, 16, MiW, CW);
    C0 := Mi0 - Mb0;
    CS := MiS - MbS;
    CW := MiW - MbW;

    B0 := FloodBoundary(Noisy);
    BS := FloodBoundary(Small);
    BW := FloodBoundary(Wide);

    Page.AddMetric('MS_BG_STD_NOISY', CvFmtFloat(Std0, 2));
    Page.AddMetric('MS_BG_STD_SP5', CvFmtFloat(StdS, 2));
    Page.AddMetric('MS_BG_STD_SP9', CvFmtFloat(StdW, 2));
    Page.AddMetric('MS_CONTRAST_NOISY', CvFmtFloat(C0, 1));
    Page.AddMetric('MS_CONTRAST_SP5', CvFmtFloat(CS, 1));
    Page.AddMetric('MS_CONTRAST_SP9', CvFmtFloat(CW, 1));
    Page.AddMetric('MS_BOUNDARY_NOISY', CvFmtInt(B0));
    Page.AddMetric('MS_BOUNDARY_SP5', CvFmtInt(BS));
    Page.AddMetric('MS_BOUNDARY_SP9', CvFmtInt(BW));

    ClearPatch(Patch);
    BlitScene(Patch, Noisy, 4, 24, 100, 100);
    BlitScene(Patch, Small, 118, 24, 100, 100);
    BlitScene(Patch, Wide, 232, 24, 100, 100);
    Patch.DrawText('noisy', 4, 4, 9, CvMuted);
    Patch.DrawText('sp5 sr' + IntToStr(G641MsSr), 118, 4, 9, CvMuted);
    Patch.DrawText('sp9 sr' + IntToStr(G641MsSr * 2), 232, 4, 9, CvMuted);
    Patch.DrawText('flat block std ' + CvFmtFloat(Std0, 1) + ' / ' + CvFmtFloat(StdS, 1) +
      ' / ' + CvFmtFloat(StdW, 1), 4, 132, 9, CvAccentCyan);
    Patch.DrawText('disc contrast ' + CvFmtFloat(C0, 1) + ' / ' + CvFmtFloat(CS, 1) + ' / ' +
      CvFmtFloat(CW, 1), 4, 144, 9, CvDim);
    Page.AddCard('Mean-shift flattens noise and keeps the disc contrast',
      'A single pass averages every neighbourhood inside a colour radius, so the ' +
      'background noise falls. The disc keeps its contrast because its colour is ' +
      'further away than sr from the ramp: those neighbours never enter the mean.',
      CvFmtFloat(Std0, 1) + ' to ' + CvFmtFloat(StdW, 1) + ' std', Patch, CvAccentViolet);
    Page.AddCardParam(Page.CardCount - 1, 'MSSR', IntToStr(G641MsSr));
  finally
    if GW <> nil then GW.Free;
    if GS <> nil then GS.Free;
    if G0 <> nil then G0.Free;
    if Wide <> nil then Wide.Free;
    if Small <> nil then Small.Free;
    if Noisy <> nil then Noisy.Free;
  end;
end;

{ ---- card 5: how far a seam can move ------------------------------------ }

procedure BuildDriftCard(const Page: TCVPage; const Scene: TMRaster;
  const Patch: TMRaster);
var
  Noisy: TMRaster;
  MC, MN: TCVTOOLLabelMap;
  I, Drift: Integer;
  Noises: array[0..3] of Integer;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Values: array[0..3] of Double;
begin
  Noises[0] := 0; Noises[1] := 10; Noises[2] := 25; Noises[3] := 40;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan;
  Cols[2] := CvAccentGreen; Cols[3] := CvAccentRose;
  Noisy := nil;
  MC := nil; MN := nil;
  try
    MC := NewMarkers(3);
    WatershedRaster(Scene, MC);
    for I := 0 to 3 do
      begin
        Names[I] := 'n' + IntToStr(Noises[I]);
        if I = 0 then
          begin
            Values[I] := 0;
            Continue;
          end;
        Noisy := TMRaster.Create;
        MakeDiscScene(Noisy, Noises[I]);
        MN := NewMarkers(3);
        WatershedRaster(Noisy, MN);
        Drift := Disagreement(MC, MN);
        Values[I] := Drift;
        Page.AddMetric('DRIFT_N' + IntToStr(Noises[I]), CvFmtInt(Drift));
        MN.Free;
        MN := nil;
        Noisy.Free;
        Noisy := nil;
      end;

    ClearPatch(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 58, 44, 70, 52, 0);
    Patch.DrawText('pixels whose basin differs from the noise free run', 4, 128, 9, CvDim);
    Patch.DrawText('noise 0 / 10 / 25 / 40: the map moves by a thin band only',
      4, 140, 9, CvAccentCyan);
    Page.AddCard('Noise moves the seam by a band, not by a region',
      'Even at +-40 the disagreement stays a narrow strip along the borders: interior ' +
      'pixels stay with the seed that reached them first. That is the difference ' +
      'between a marker map and an edge detector.',
      CvFmtInt(Round(Values[3])) + ' px at noise 40', Patch, CvAccentCyan);
  finally
    if MN <> nil then MN.Free;
    if MC <> nil then MC.Free;
    if Noisy <> nil then Noisy.Free;
  end;
end;

{ ---- card 6: what the flood costs --------------------------------------- }

procedure BuildCostCard(const Page: TCVPage;
  const Patch: TMRaster);
var
  Sizes: array[0..2] of Integer;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Values, Ms: array[0..2] of Double;
  S, P: TMRaster;
  M: TCVTOOLLabelMap;
  L: TCvPerfLog;
  I, X, Y, PX, PY, X0, Y0: Integer;
begin
  Sizes[0] := 128; Sizes[1] := 256; Sizes[2] := 512;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  S := nil; P := nil; M := nil;
  L := TCvPerfLog.Create;
  try
    S := TMRaster.Create;
    MakeDiscScene(S, 0);
    for I := 0 to 2 do
      begin
        P := TMRaster.Create;
        P.SetSize(Sizes[I], Sizes[I]);
        for Y := 0 to Sizes[I] - 1 do
          begin
            PY := Y * SceneH div Sizes[I];
            for X := 0 to Sizes[I] - 1 do
              begin
                PX := X * SceneW div Sizes[I];
                P.Pixel[X, Y] := S.Pixel[PX, PY];
              end;
          end;
        M := TCVTOOLLabelMap.Create;
        M.SetSize(Sizes[I], Sizes[I], 0);
        X0 := Sizes[I] div 4;
        Y0 := Sizes[I] div 4;
        PlantSeed(M, X0, Y0, Sizes[I] div 32, 1);
        PlantSeed(M, Sizes[I] * 3 div 4, Sizes[I] * 3 div 4, Sizes[I] div 32, 2);
        L.Start;
        WatershedRaster(P, M);
        L.Stop('ws' + IntToStr(Sizes[I]), 'one call');
        Ms[I] := L.TotalMS;
        Values[I] := Ms[I];
        Names[I] := IntToStr(Sizes[I]);
        Page.AddMetric('COST_' + IntToStr(Sizes[I]) + '_MS', CvFmtFloat(Ms[I], 1));
        M.Free;
        M := nil;
        P.Free;
        P := nil;
      end;

    ClearPatch(Patch);
    BarPlot(Patch, Values, Names, Cols, 92, 62, 50, 84, 56, 1);
    Patch.DrawText('ms per flood, two seeds, square scenes', 4, 132, 9, CvDim);
    Patch.DrawText('the heap grows with the pixel count, so cost is quadratic',
      4, 144, 9, CvAccentCyan);
    Page.AddCard('The flood is the expensive one',
      'Every popped pixel pushes up to four neighbours into a heap ordered by gradient ' +
      'magnitude. The queue length grows with the scene, so a 4x larger scene costs ' +
      'far more than 4x.',
      CvFmtFloat(Ms[0], 1) + ' to ' + CvFmtFloat(Ms[2], 1) + ' ms', Patch, CvAccentRose);
  finally
    if M <> nil then M.Free;
    if P <> nil then P.Free;
    if S <> nil then S.Free;
    L.Free;
  end;
end;

procedure TCV641Page.Build;
var
  Scene: TMRaster;
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Scene := nil;
  try
    Scene := TMRaster.Create;
    MakeDiscScene(Scene, 0);
    NewPatch; BuildSeedCard(Self, Scene, Patch);
    NewPatch; BuildNoiseCard(Self, Patch);
    NewPatch; BuildSeedlessCard(Self, Scene, Patch);
    NewPatch; BuildMeanShiftCard(Self, Patch);
    NewPatch; BuildDriftCard(Self, Scene, Patch);
    NewPatch; BuildCostCard(Self, Patch);
  finally
    if Scene <> nil then Scene.Free;
  end;

  AddNote('WatershedRaster(Src, Markers) floods from the positive labels in place: 0 means unknown, and the result is written back into the same map.');
  AddNote('With no positive label the function returns False and leaves the map untouched; it never invents a seed.');
  AddNote('PyrMeanShiftFilteringRaster takes (Sp, Sr, MaxLevel); sp and sr are the spatial and colour radii, MaxLevel is compatibility only.');
end;

constructor TCV641Page.Create;
begin
  inherited Create('_641_CvTool_Watershed', 'Watershed: markers decide the basins',
    'CVTOOL.Segmentation - marker controlled flooding');
  FNoise := 25;
  FMsSr := 20;
  G641Noise := 25;
  G641MsSr := 20;
end;

function CreatePage: TCVPage;
begin
  Result := TCV641Page.Create;
end;

end.
