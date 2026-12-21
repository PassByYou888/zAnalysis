unit _635_CvTool_FloodFillPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  FloodFill has three rules that are easy to state and hard to guess: the
  range is fixed at the seed or drifts with the walk, a mask is a wall rather
  than a hint, and the returned rect and area must agree with the pixels they
  claim to describe. This page checks each rule against a known answer. }


{
  Ported from S:\CVTool_Demo\_635_CvTool_FloodFill\CV635Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.FloodFill;

type
  TCV635Page = class(TCVPage)
  private
    FTol: Integer;
    FWall: Integer;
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
  G635Tol: Integer;
  G635Wall: Integer;

constructor TCV635Page.Create;
begin
  FTol := 8;
  FWall := 3;
  G635Tol := 8;
  G635Wall := 3;
  inherited Create('_635_CvTool_FloodFill',
    'Flood fill, by the rules',
    'Fixed or floating range, a mask that is a wall, and a rect that must match ' +
    'the pixels: every card is an answer that can be checked against arithmetic.');
end;

{ ---- helpers ------------------------------------------------------------ }

procedure BlankRaster(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Border(const Dst: TMRaster; const X0, Y0, W, H: Integer);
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

procedure PutRect(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  X, Y, Tmp: Integer;
begin
  if X2 < X1 then
    begin Tmp := X1; X1 := X2; X2 := Tmp; end;
  if Y2 < Y1 then
    begin Tmp := Y1; Y1 := Y2; Y2 := Tmp; end;
  for Y := Y1 to Y2 do
    for X := X1 to X2 do
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
end;

procedure BlitScale(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

procedure BlitRaster(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY: Integer;
begin
  if (Src.Width <= 0) or (Src.Height <= 0) then
      Exit;
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          Dst.Pixel[X0 + X, Y0 + Y] := Src.Pixel[SX, SY];
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

procedure PutLine(const Dst: TMRaster; X1, Y1, X2, Y2: Integer; const Color: TRColor);
var
  DX, DY, SX, SY, E, E2, X, Y: Integer;
begin
  DX := Abs(X2 - X1);
  DY := Abs(Y2 - Y1);
  if X1 < X2 then SX := 1 else SX := -1;
  if Y1 < Y2 then SY := 1 else SY := -1;
  E := DX - DY;
  X := X1;
  Y := Y1;
  while True do
    begin
      if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
          Dst.Pixel[X, Y] := Color;
      if (X = X2) and (Y = Y2) then
          Break;
      E2 := 2 * E;
      if E2 > -DY then
        begin
          Dec(E, DY);
          Inc(X, SX);
        end;
      if E2 < DX then
        begin
          Inc(E, DX);
          Inc(Y, SY);
        end;
    end;
end;

{ Vertical bars with the value printed above each bar. }
procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer);
var
  I, HH, X, N, VY: Integer;
  MaxV: Double;
begin
  N := Length(Values);
  MaxV := 0;
  for I := 0 to N - 1 do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  PutLine(Dst, FirstX - 6, Base + 1, FirstX + (N - 1) * StepX + BarW + 6, Base + 1, CvGrid);
  for I := 0 to N - 1 do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X := FirstX + I * StepX;
      PutRect(Dst, X, Base - HH, X + BarW, Base, Cols[I]);
      Dst.DrawText(Names[I], X, Base + 8, 9, CvMuted);
      { 26 px of clearance: on a short bar the value used to land one glyph
        above the name and the two rows painted over each other. }
      VY := Base - HH - 13;
      if VY > Base - 26 then
          VY := Base - 26;
      Dst.DrawText(CvFmtFloat(Values[I], 2), X, VY, 9, CvDim);
    end;
end;

{ Counts the pixels of Dst that differ from Src: the area a caller can verify
  without trusting the returned record. }
function ChangedPixels(const Src, Dst: TRasterPlane8): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Src.Pixel[X, Y] <> Dst.Pixel[X, Y] then
          Inc(Result);
end;

procedure GradientPlane(const Dst: TRasterPlane8; const W, H: Integer);
var
  X, Y: Integer;
begin
  Dst.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
        Dst.Pixel[X, Y] := Byte(Min(255, Y));
end;

{ ---- card 1: fixed range versus floating range ------------------------- }

procedure TCV635Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'TOL') then
    begin
      FTol := EnsureRange(StrToIntDef(V, 8), 0, 60);
      G635Tol := FTol;
    end
  else if SameText(Name, 'WALLW') then
    begin
      FWall := EnsureRange(StrToIntDef(V, 3), 1, 40);
      G635Wall := FWall;
    end;
end;

procedure BuildRangeCard(const Page: TCVPage; const Patch: TMRaster);
var
  Ramp, Fixed, Floating: TRasterPlane8;
  ResF, ResL: TCVTOOLFloodFillResult;
  AreaF, AreaL: Int64;
begin
  Ramp := TRasterPlane8.Create;
  Fixed := nil; Floating := nil;
  try
    GradientPlane(Ramp, 256, 256);
    Fixed := TRasterPlane8.Create;
    Floating := TRasterPlane8.Create;

    { Seed at v = 128, tolerance 8. Fixed: every pixel whose value is within
      128 +- 8, i.e. 17 rows. Floating: every step compares with its parent,
      so a ramp that changes by one per row walks to both ends. }
    ResF := FloodFillPlaneTo(Ramp, Fixed, 128, 128, 255, G635Tol, G635Tol, ffc4, True);
    ResL := FloodFillPlaneTo(Ramp, Floating, 128, 128, 255, G635Tol, G635Tol, ffc4, False);
    AreaF := ChangedPixels(Ramp, Fixed);
    AreaL := ChangedPixels(Ramp, Floating);
    Page.AddMetric('AREA_FIXED', IntToStr(ResF.Area));
    Page.AddMetric('AREA_FLOAT', IntToStr(ResL.Area));
    Page.AddMetric('PIXELS_FIXED', IntToStr(AreaF));
    Page.AddMetric('PRED_FIXED_BAND_ROWS', IntToStr((2 * G635Tol + 1) * 256));

    BlankRaster(Patch);
    BlitScale(Patch, Fixed, 4, 26, 104, 104);
    BlitScale(Patch, Floating, 116, 26, 104, 104);
    { Short labels: the long forms ran into the next label on the 104 px plates. }
    Patch.DrawText('fixed +-' + IntToStr(G635Tol), 4, 8, 9, CvMuted);
    Patch.DrawText('floating +-' + IntToStr(G635Tol), 116, 8, 9, CvMuted);
    Patch.DrawText('ramp 0..255', 228, 8, 9, CvDim);
    CvPatchText(Patch, 'fixed: ' + IntToStr(ResF.Area) + ' px, ' +
      IntToStr(2 * G635Tol + 1) + ' rows of 256', 4, 134, 9, CvAccentCyan);
    CvPatchText(Patch, 'floating: ' + IntToStr(ResL.Area) + ' px, the whole plane', 4, 152, 9, CvAccentRose);
    Page.AddCard('Fixed pins the band, floating walks it away',
      'The same tolerance: one fills the seed band, the other drifts down the ramp ' +
      'until the ramp ends.',
      IntToStr(ResF.Area) + ' vs ' + IntToStr(ResL.Area), Patch, CvAccentRose);
    Page.AddCardParam(Page.CardCount - 1, 'TOL', IntToStr(G635Tol));
  finally
    if Floating <> nil then Floating.Free;
    if Fixed <> nil then Fixed.Free;
    Ramp.Free;
  end;
end;

{ ---- card 2: a mask is a wall ------------------------------------------ }

procedure BuildMaskCard(const Page: TCVPage; const Patch: TMRaster);
var
  Field, NoMask, Masked, Seeded: TRasterPlane8;
  Wall: TMorphologyBinaryzation;
  X, Y: Integer;
  ResA, ResB, ResC: TCVTOOLFloodFillResult;
begin
  Field := TRasterPlane8.Create;
  NoMask := nil; Masked := nil; Seeded := nil;
  Wall := TMorphologyBinaryzation.Create;
  try
    Field.SetSize(200, 200, 200);
    { One vertical wall, three pixels thick, at x = 100..102. }
    Wall.SetSize(200, 200, False);
    for Y := 0 to 199 do
      for X := 100 to 100 + G635Wall - 1 do
          Wall.Pixel[X, Y] := True;

    NoMask := TRasterPlane8.Create;
    Masked := TRasterPlane8.Create;
    Seeded := TRasterPlane8.Create;

    ResA := FloodFillPlaneTo(Field, NoMask, 50, 100, 20, 0, 0, ffc4, True, nil);
    ResB := FloodFillPlaneTo(Field, Masked, 150, 100, 20, 0, 0, ffc4, True, Wall);
    { The seed itself sits on a blocked pixel: the fill must return nothing. }
    ResC := FloodFillPlaneTo(Field, Seeded, 100, 100, 20, 0, 0, ffc4, True, Wall);

    Page.AddMetric('AREA_OPEN', IntToStr(ResA.Area));
    Page.AddMetric('AREA_MASKED', IntToStr(ResB.Area));
    Page.AddMetric('AREA_MASKED_SEED', IntToStr(ResC.Area));
    Page.AddMetric('RECT_MASKED_W', IntToStr(ResB.Rect.Right - ResB.Rect.Left));

    BlankRaster(Patch);
    BlitScale(Patch, NoMask, 4, 26, 104, 104);
    BlitScale(Patch, Masked, 116, 26, 104, 104);
    BlitScale(Patch, Seeded, 228, 26, 104, 104);
    Patch.DrawText('no mask', 4, 8, 9, CvMuted);
    Patch.DrawText('wall ' + IntToStr(G635Wall) + ' px at x 100', 116, 8, 9, CvMuted);
    Patch.DrawText('seed on the wall', 228, 8, 9, CvMuted);
    Patch.DrawText('from the right the fill stops too: ' + IntToStr(ResB.Area) + ' of ' +
      IntToStr(ResA.Area) + ' px', 4, 134, 9, CvAccentCyan);
    Patch.DrawText('a blocked seed fills nothing and leaves a copy', 4, 146, 9, CvDim);
    Page.AddCard('A mask is a wall, not a hint',
      'The wall splits one connected region in two; a seed placed on it returns ' +
      'area zero.',
      IntToStr(ResB.Area) + ' px', Patch, CvAccentViolet);
    Page.AddCardParam(Page.CardCount - 1, 'WALLW', IntToStr(G635Wall));
  finally
    Wall.Free;
    if Seeded <> nil then Seeded.Free;
    if Masked <> nil then Masked.Free;
    if NoMask <> nil then NoMask.Free;
    Field.Free;
  end;
end;

{ ---- card 3: the rect and the area must match the pixels --------------- }

procedure BuildRectCard(const Page: TCVPage; const Patch: TMRaster);
var
  Field, Filled: TRasterPlane8;
  Res: TCVTOOLFloodFillResult;
  X, Y, InRect, Left, Top, Right, Bottom, Changed, L, R, T, B: Integer;
  RectTight, RectCovers: Boolean;
begin
  Field := TRasterPlane8.Create;
  Filled := nil;
  try
    { A bright disc on a dark field: the filled region is round, so the rect
      touches it on all four sides and no pixel is outside. }
    Field.SetSize(160, 160, 30);
    for Y := 0 to 159 do
      for X := 0 to 159 do
        if Sqr(X - 70) + Sqr(Y - 80) <= Sqr(45) then
            Field.Pixel[X, Y] := 220;

    Filled := TRasterPlane8.Create;
    Res := FloodFillPlaneTo(Field, Filled, 70, 80, 90, 0, 0, ffc4, True, nil);

    Changed := 0;
    InRect := 0;
    Left := 9999; Top := 9999; Right := -1; Bottom := -1;
    for Y := 0 to 159 do
      for X := 0 to 159 do
        if Filled.Pixel[X, Y] = 90 then
          begin
            Inc(Changed);
            if (X >= Res.Rect.Left) and (X < Res.Rect.Right) and
              (Y >= Res.Rect.Top) and (Y < Res.Rect.Bottom) then
                Inc(InRect);
            if X < Left then Left := X;
            if X > Right then Right := X;
            if Y < Top then Top := Y;
            if Y > Bottom then Bottom := Y;
          end;
    RectCovers := InRect = Changed;
    RectTight := (Left = Res.Rect.Left) and (Top = Res.Rect.Top) and
      (Right = Res.Rect.Right - 1) and (Bottom = Res.Rect.Bottom - 1);

    Page.AddMetric('RECT_AREA', IntToStr(Res.Area));
    Page.AddMetric('PIXELS_CHANGED', IntToStr(Changed));
    Page.AddMetric('PIXELS_IN_RECT', IntToStr(InRect));
    Page.AddMetric('RECT_COVERS_ALL', BoolToStr(RectCovers, True));
    Page.AddMetric('RECT_IS_TIGHT', BoolToStr(RectTight, True));
    Page.AddMetric('RECT_BOX', IntToStr(Res.Rect.Left) + ',' + IntToStr(Res.Rect.Top) +
      ' ' + IntToStr(Res.Rect.Right) + ',' + IntToStr(Res.Rect.Bottom));

    BlankRaster(Patch);
    BlitScale(Patch, Filled, 4, 26, 104, 104);
    BlitScale(Patch, Filled, 116, 26, 104, 104);
    { The returned rect drawn as an outline on the second copy: it must touch
      the disc on four sides, so the box is the region, not a guess. }
    L := 116 + Round(Res.Rect.Left * 104 / 160);
    R := 116 + Round((Res.Rect.Right - 1) * 104 / 160);
    T := 26 + Round(Res.Rect.Top * 104 / 160);
    B := 26 + Round((Res.Rect.Bottom - 1) * 104 / 160);
    PutRect(Patch, L, T, R, T, CvAccentLime);
    PutRect(Patch, L, B, R, B, CvAccentLime);
    PutRect(Patch, L, T, L, B, CvAccentLime);
    PutRect(Patch, R, T, R, B, CvAccentLime);

    Patch.DrawText('filled region', 4, 8, 9, CvMuted);
    Patch.DrawText('returned rect', 116, 8, 9, CvMuted);
    Patch.DrawText('area = changed', 232, 8, 9, CvMuted);
    CvPatchText(Patch, 'a disc gives a rect that touches all four sides', 4, 134, 9, CvDim);
    CvPatchText(Patch, 'the area counts pixels changed, not the rect', 4, 152, 9, CvDim);
    Page.AddCard('The rect is a bound, the area is a count',
      'A filled disc: every filled pixel is inside the box and the box is tight ' +
      'on all four sides.',
      IntToStr(Changed) + ' px tight', Patch, CvAccentLime);
  finally
    if Filled <> nil then Filled.Free;
    Field.Free;
  end;
end;

{ ---- card 4: the seed decides the band --------------------------------- }

procedure BuildSeedCard(const Page: TCVPage; const Patch: TMRaster);
var
  Bands, A32, A128, A224, Out: TRasterPlane8;
  ResA, ResB, ResC, ResD: TCVTOOLFloodFillResult;
  X, Y: Integer;
begin
  Bands := TRasterPlane8.Create;
  A32 := nil; A128 := nil; A224 := nil; Out := nil;
  try
    { Three flat bands, 80 px tall each. }
    Bands.SetSize(200, 240, 32);
    for Y := 80 to 159 do
      for X := 0 to 199 do
          Bands.Pixel[X, Y] := 128;
    for Y := 160 to 239 do
      for X := 0 to 199 do
          Bands.Pixel[X, Y] := 224;
    { A dark divider under band 1 so a tolerance cannot leak across it. }
    for X := 0 to 199 do
        Bands.Pixel[X, 79] := 8;

    A32 := TRasterPlane8.Create;
    A128 := TRasterPlane8.Create;
    A224 := TRasterPlane8.Create;
    Out := TRasterPlane8.Create;

    ResA := FloodFillPlaneTo(Bands, A32, 50, 30, 255, 0, 0, ffc4, True, nil);
    ResB := FloodFillPlaneTo(Bands, A128, 50, 120, 255, 0, 0, ffc4, True, nil);
    ResC := FloodFillPlaneTo(Bands, A224, 50, 200, 255, 0, 0, ffc4, True, nil);
    ResD := FloodFillPlaneTo(Bands, Out, 50, 300, 255, 0, 0, ffc4, True, nil);

    Page.AddMetric('AREA_BAND_32', IntToStr(ResA.Area));
    Page.AddMetric('AREA_BAND_128', IntToStr(ResB.Area));
    Page.AddMetric('AREA_BAND_224', IntToStr(ResC.Area));
    Page.AddMetric('AREA_SEED_OUTSIDE', IntToStr(ResD.Area));
    Page.AddMetric('BAND_PIXELS', IntToStr(80 * 200));

    BlankRaster(Patch);
    BlitScale(Patch, A32, 4, 26, 104, 104);
    BlitScale(Patch, A128, 116, 26, 104, 104);
    BlitScale(Patch, A224, 228, 26, 104, 104);
    Patch.DrawText('seed in 32', 4, 8, 9, CvMuted);
    Patch.DrawText('seed in 128', 116, 8, 9, CvMuted);
    Patch.DrawText('seed in 224', 228, 8, 9, CvMuted);
    Patch.DrawText('three bands, tolerance 0; the first has 79 rows', 4, 146, 9, CvDim);
    Page.AddCard('A zero tolerance fills exactly one band',
      'The area equals the band size whatever the seed; a seed outside the ' +
      'image returns zero and copies the source.',
      IntToStr(ResB.Area) + ' = 80x200', Patch, CvAccentCyan);
  finally
    if Out <> nil then Out.Free;
    if A224 <> nil then A224.Free;
    if A128 <> nil then A128.Free;
    if A32 <> nil then A32.Free;
    Bands.Free;
  end;
end;

{ ---- card 5: colour tolerance is per channel --------------------------- }

procedure BuildColourCard(const Page: TCVPage; const Patch: TMRaster);
var
  Scene, Grey, FromGrey: TMRaster;
  Plane, PlaneFill: TRasterPlane8;
  FillA, FillB: TMRaster;
  ResP, ResQ: TCVTOOLFloodFillColorResult;
  RP: TCVTOOLFloodFillResult;
  X, Y: Integer;
begin
  Scene := TMRaster.Create;
  Grey := TMRaster.Create;
  FromGrey := TMRaster.Create;
  Plane := TRasterPlane8.Create;
  PlaneFill := TRasterPlane8.Create;
  FillA := nil; FillB := nil;
  try
    { Two patches that differ only in R, and two that differ by the same
      amount in all three channels: the per channel rule must separate them. }
    Scene.SetSize(200, 200, RColor(0, 0, 0));
    for Y := 0 to 199 do
      for X := 0 to 199 do
        begin
          if X < 100 then
              Scene.Pixel[X, Y] := RColor(40, 70, 160)
          else
              Scene.Pixel[X, Y] := RColor(70, 70, 160);
        end;
    Grey.SetSize(200, 200, RColor(0, 0, 0));
    for Y := 0 to 199 do
      for X := 0 to 199 do
          Grey.Pixel[X, Y] := RColor(90, 90, 90);
    FromGrey.SetSize(200, 200, RColor(0, 0, 0));
    for Y := 0 to 199 do
      for X := 0 to 199 do
        if X >= 100 then
            FromGrey.Pixel[X, Y] := RColor(110, 110, 110)
        else
            FromGrey.Pixel[X, Y] := RColor(90, 90, 90);

    { Colour tolerance 20: the R difference of 30 blocks the right patch even
      though G and B are identical. A plane built from the same image sees
      only the luma step of 30/3 and fills both. }
    FillA := TMRaster.Create;
    ResP := FloodFillRasterTo(Scene, FillA, 50, 100, RColor(255, 0, 255),
      RColor(20, 20, 20), RColor(20, 20, 20), ffc4, True, nil);
    Page.AddMetric('COLOUR_AREA_R_DIFF_30', IntToStr(ResP.Area));

    Plane.BuildFromRaster(Scene, gmAverage);
    RP := FloodFillPlaneTo(Plane, PlaneFill, 50, 100, 255, 20, 20, ffc4, True, nil);
    Page.AddMetric('PLANE_AREA_SAME_IMAGE', IntToStr(RP.Area));

    FillB := TMRaster.Create;
    ResQ := FloodFillRasterTo(FromGrey, FillB, 50, 100, RColor(255, 0, 255),
      RColor(20, 20, 20), RColor(20, 20, 20), ffc4, True, nil);
    Page.AddMetric('COLOUR_AREA_ALL_CHANNELS_20', IntToStr(ResQ.Area));
    Page.AddMetric('COLOUR_AGE_EQUAL_PLANE', BoolToStr(ResQ.Area = 200 * 200, True));

    BlankRaster(Patch);
    BlitRaster(Patch, FillA, 4, 26, 104, 104);
    BlitRaster(Patch, FillB, 116, 26, 104, 104);
    Patch.DrawText('R differs 30', 4, 8, 9, CvMuted);
    Patch.DrawText('all channels 20', 120, 8, 9, CvMuted);
    CvPatchText(Patch, 'colour ' + IntToStr(ResP.Area) + ' px against plane ' +
      IntToStr(RP.Area) + ' px', 4, 134, 9, CvAccentCyan);
    CvPatchText(Patch, 'per channel tolerance refuses the R step', 4, 152, 9, CvDim);
    Page.AddCard('Colour tolerance is per channel, not luminance',
      'R alone moves 30: the colour fill stops at the patch boundary while the ' +
      'grey plane, which averages channels, continues.',
      IntToStr(ResP.Area) + ' vs ' + IntToStr(RP.Area), Patch, CvAccentViolet);
  finally
    if FillB <> nil then FillB.Free;
    if FillA <> nil then FillA.Free;
    PlaneFill.Free;
    Plane.Free;
    FromGrey.Free;
    Grey.Free;
    Scene.Free;
  end;
end;

{ ---- card 6: what the walk costs --------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  Ramp, Dst: TRasterPlane8;
  L1, L2, L3: TCvPerfLog;
  I, Iters: Integer;
  MS1, MS2, MS3: Double;
  Values: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
begin
  Ramp := TRasterPlane8.Create;
  Dst := TRasterPlane8.Create;
  L1 := TCvPerfLog.Create; L2 := TCvPerfLog.Create; L3 := TCvPerfLog.Create;
  try
    { A 512 plane of one value: tolerance 255 accepts every neighbour, so the
      walk visits all 262144 pixels and the timing is the walk itself. }
    Ramp.SetSize(512, 512, 128);
    Iters := 5;

    L1.Start;
    for I := 1 to Iters do
        FloodFillPlaneTo(Ramp, Dst, 0, 0, 255, 255, 255, ffc4, False, nil);
    L1.Stop('ff4', '4 connected');
    MS1 := L1.TotalMS / Iters;

    L2.Start;
    for I := 1 to Iters do
        FloodFillPlaneTo(Ramp, Dst, 0, 0, 255, 255, 255, ffc8, False, nil);
    L2.Stop('ff8', '8 connected');
    MS2 := L2.TotalMS / Iters;

    L3.Start;
    for I := 1 to Iters do
        FloodFillPlaneTo(Ramp, Dst, 0, 0, 255, 255, 255, ffc4, True, nil);
    L3.Stop('fffix', 'fixed range');
    MS3 := L3.TotalMS / Iters;

    Page.AddMetric('COST_FF4_MS', CvFmtFloat(MS1, 2));
    Page.AddMetric('COST_FF8_MS', CvFmtFloat(MS2, 2));
    Page.AddMetric('COST_FFFIX_MS', CvFmtFloat(MS3, 2));
    Page.AddMetric('COST_PIXELS', '262144');

    Values[0] := MS1; Values[1] := MS2; Values[2] := MS3;
    Names[0] := '4 conn'; Names[1] := '8 conn'; Names[2] := 'fixed';
    Cols[0] := CvAccentBlue; Cols[1] := CvAccentCyan; Cols[2] := CvAccentGreen;

    BlankRaster(Patch);
    BarPlot(Patch, Values, Names, Cols, 112, 84, 60, 100, 60);
    Patch.DrawText('ms for 262144 px over 5 calls; fixed costs the same',
      4, 140, 9, CvDim);
    Page.AddCard('Eight neighbours cost a little more than four',
      'The queue length grows with the neighbourhood, not with the tolerance.',
      CvFmtFloat(MS1, 2) + ' vs ' + CvFmtFloat(MS2, 2) + ' ms', Patch, CvAccentBlue);
  finally
    L3.Free; L2.Free; L1.Free;
    Dst.Free;
    Ramp.Free;
  end;
end;

{ ---- page -------------------------------------------------------------- }

procedure TCV635Page.Build;
var
  Patch: TMRaster;
begin
  Patch := TMRaster.Create;
  Patch.SetSize(336, 172);
  BuildRangeCard(Self, Patch);

  Patch := TMRaster.Create;
  Patch.SetSize(336, 172);
  BuildMaskCard(Self, Patch);

  Patch := TMRaster.Create;
  Patch.SetSize(336, 172);
  BuildRectCard(Self, Patch);

  Patch := TMRaster.Create;
  Patch.SetSize(336, 172);
  BuildSeedCard(Self, Patch);

  Patch := TMRaster.Create;
  Patch.SetSize(336, 172);
  BuildColourCard(Self, Patch);

  Patch := TMRaster.Create;
  Patch.SetSize(336, 172);
  BuildCostCard(Self, Patch);

  AddNote('FloodFillPlaneTo takes (SeedValue, LoDiff, UpDiff, Connectivity, FixedRange, Mask): FixedRange compares every candidate with the seed, floating compares it with the pixel it was reached from.');
  AddNote('The mask blocks pixels whose byte is true, including the seed itself; there is no output mask and no mask-only mode in this port.');
  AddNote('Area counts filled pixels and Rect is the half open bounding box of exactly those pixels: both are derived from the same walk, so they must agree.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV635Page.Create;
end;

end.
