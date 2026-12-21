unit _249_NeonHorizonScene;

{
  Render_Demo 249 - Neon Horizon: the scene.

  Ported from S:\Render_Demo\_249_NeonHorizon\_249_NeonHorizonFrm.pas
  (TDemoNeonHorizon).

  Pure vector, painted back to front: a 260-band purple-to-orange sky with a
  sparse star field, a banded sun, the floor slab (which deliberately occludes
  the sun's lower half), four synthwave ridges, then the perspective grid and
  the hot horizon line that has to be repainted after the slab.

  Two source calls have no counterpart in this engine and are replaced:
    - DrawPolygon(P, ...) for the ridge outlines became
      DrawArrayLine(P, True, ...), which is the closed polyline.
    - the sky/floor were 55 and 28 bands; both are 260 and 190 here because a
      nine-pixel colour step reads as a stripe on a 1600 x 900 page.

  Live parameters: SUN, GRID, PULSE.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoNeonHorizon = class(TDemoScene)
  private
    FLiveSunR, FLiveSunY, FLiveGrid, FLivePulse: Single;
    FDrawMs: Double;
    procedure DrawSky(D: TDrawEngine);
    procedure DrawFloor(D: TDrawEngine);
    procedure DrawSun(D: TDrawEngine);
    procedure DrawRidges(D: TDrawEngine);
    procedure DrawGrid(D: TDrawEngine);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewNeonHorizonScene: TDemoScene;

implementation

const
  HORIZON_Y = 520.0;
  SUN_CX = 800.0;
  SUN_CY = 470.0;
  SUN_R = 180.0;

function EDC(const AC: TRGB; AAlpha: Single): TDEColor;
begin
  Result := C(AC.R / 255.0, AC.G / 255.0, AC.B / 255.0, AAlpha);
end;

constructor TDemoNeonHorizon.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '33_neon_horizon';
  Meta.Title := 'Neon Horizon';
  Meta.Subtitle := 'A banded sun over a perspective floor grid';
  Meta.Description := 'Synthwave ridges, a vanishing-point grid and a sparse star field.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SUN', 0.60, 1.40, 1.0, ' x');
  SetLiveParamSpec(1, 'GRID', 0.60, 1.40, 1.0, ' x');
  SetLiveParamSpec(2, 'PULSE', 0.50, 1.50, 1.0, ' x');
end;

procedure TDemoNeonHorizon.DrawSky(D: TDrawEngine);
const
  SKY_BANDS = 260;
  STAR_COUNT = 181;
var
  I: Integer;
  T: Single;
  Col: TRGB;
  SX, SY: Single;
begin
  { A fine ramp: each band is one FillBox, so 260 of them cost nothing
    measurable and the purple-to-orange climb stays smooth. }
  for I := 0 to SKY_BANDS - 1 do
    begin
      T := I / (SKY_BANDS - 1);
      Col := Ramp(T, [RGB(5, 4, 18), RGB(13, 8, 32), RGB(30, 12, 48),
        RGB(74, 20, 72), RGB(152, 38, 96)]);
      D.FillBox(RectV2(0, I * HORIZON_Y / (SKY_BANDS - 1),
        DEMO_WIDTH, (I + 1) * HORIZON_Y / (SKY_BANDS - 1) + 1), EDC(Col, 1.0));
    end;

  { Sparse stars, all above the horizon: two jittered hashes per axis keep them
    off the lattice that a single hash per index would produce. }
  for I := 0 to STAR_COUNT - 1 do
    begin
      T := Hash01(I, 0, 15001);
      if T > 0.52 then
        begin
          SX := 30 + Hash01(I, 0, 15013) * 1540;
          SY := 20 + Hash01(I, 0, 15017) * 440;
          D.FillEllipse(RectV2(SX, SY, SX + 1, SY + 1),
            EDC(RGB(190, 212, 255), 0.20 + T * 0.55));
        end;
    end;
end;

procedure TDemoNeonHorizon.DrawFloor(D: TDrawEngine);
const
  FLOOR_BANDS = 190;
var
  I: Integer;
  T: Single;
  Col: TRGB;
  Y0, Y1: Single;
begin
  for I := 0 to FLOOR_BANDS - 1 do
    begin
      T := I / (FLOOR_BANDS - 1);
      Col := Ramp(T, [RGB(20, 8, 30), RGB(12, 7, 24), RGB(6, 5, 16),
        RGB(3, 3, 10)]);
      Y0 := HORIZON_Y + I * (DEMO_HEIGHT - HORIZON_Y) / (FLOOR_BANDS - 1);
      Y1 := HORIZON_Y + (I + 1) * (DEMO_HEIGHT - HORIZON_Y) / (FLOOR_BANDS - 1);
      D.FillBox(RectV2(0, Y0, DEMO_WIDTH, Y1 + 1), EDC(Col, 1.0));
    end;
end;

procedure TDemoNeonHorizon.DrawSun(D: TDrawEngine);
var
  I: Integer;
  R, CY, BandY, BandH, BandCy, HalfW: Single;
begin
  R := SUN_R * FLiveSunR;
  CY := FLiveSunY;

  { Broad glow, flat hot disk, bright core, then the dark slices that make the
    sun read as the eighties decal rather than a ball. }
  D.FillEllipse(RectV2(SUN_CX - R * 1.55, CY - R * 1.44,
    SUN_CX + R * 1.55, CY + R * 1.44), EDC(RGB(255, 96, 96), 0.045 * FLivePulse));
  D.FillEllipse(RectV2(SUN_CX - R, CY - R, SUN_CX + R, CY + R),
    EDC(RGB(255, 196, 96), 0.96));
  D.FillEllipse(RectV2(SUN_CX - R * 0.72, CY - R * 0.72,
    SUN_CX + R * 0.72, CY + R * 0.72), EDC(RGB(255, 238, 174), 0.96));

  { Ten slices widening downwards: the lower ones cut deeper, which is what
    makes the disk look like it is sinking.

    The source drew every slice a fixed R + 4 wide, so the ones near the top of
    the disk hung up to 43 px of dark bar out over the sky on each side, where
    there is no disk to hide them.  Clamping each slice to the circle's chord at
    its own height keeps the decal inside the sun. }
  for I := 0 to 9 do
    begin
      BandY := CY - 112 * FLiveSunR + I * 25 * FLiveSunR;
      BandH := 6 + I * 0.7;
      BandCy := BandY + BandH * 0.5;
      HalfW := Sqr(R) - Sqr(BandCy - CY);
      if HalfW > 0 then
        begin
          HalfW := Sqrt(HalfW);
          D.FillBox(RectV2(SUN_CX - HalfW, BandY, SUN_CX + HalfW, BandY + BandH),
            EDC(RGB(54, 16, 62), 0.88));
        end;
    end;

  D.DrawLine(Vec2(0, HORIZON_Y), Vec2(DEMO_WIDTH, HORIZON_Y),
    EDC(RGB(255, 120, 184), 0.86 * FLivePulse), 2);
end;

procedure TDemoNeonHorizon.DrawRidges(D: TDrawEngine);
var
  P: TArrayVec2;

  procedure AddRidge(const A, B, Cv, Dv: TVec2);
  begin
    SetLength(P, 4);
    P[0] := A;
    P[1] := B;
    P[2] := Cv;
    P[3] := Dv;
    D.FillPolygon(P, EDC(RGB(12, 6, 26), 0.92));
    { The source called DrawPolygon, which this engine does not have; a closed
      polyline draws the same outline. }
    D.DrawArrayLine(P, True, EDC(RGB(132, 56, 150), 0.35), 1);
  end;

begin
  AddRidge(Vec2(0, HORIZON_Y), Vec2(0, 350), Vec2(310, 440), Vec2(430, HORIZON_Y));
  AddRidge(Vec2(0, HORIZON_Y), Vec2(0, 410), Vec2(180, 470), Vec2(260, HORIZON_Y));
  AddRidge(Vec2(DEMO_WIDTH, HORIZON_Y), Vec2(DEMO_WIDTH, 330),
    Vec2(1300, 430), Vec2(1160, HORIZON_Y));
  AddRidge(Vec2(DEMO_WIDTH, HORIZON_Y), Vec2(DEMO_WIDTH, 400),
    Vec2(1430, 468), Vec2(1350, HORIZON_Y));
end;

procedure TDemoNeonHorizon.DrawGrid(D: TDrawEngine);
var
  I, J, RayCount, HCount: Integer;
  X0, X1, Y, Z: Single;
begin
  RayCount := Round(25 * FLiveGrid);
  if RayCount < 9 then
      RayCount := 9;
  HCount := Round(16 * FLiveGrid);
  if HCount < 6 then
      HCount := 6;

  { The floor slab covers the sun's lower half, so the horizon line is painted
    again here, on top of everything. }
  D.DrawLine(Vec2(0, HORIZON_Y), Vec2(DEMO_WIDTH, HORIZON_Y),
    EDC(RGB(255, 120, 184), 0.86 * FLivePulse), 2);

  { Vertical rays converge on the vanishing point; alternate colours so the pair
    of families stays legible where they cross. }
  for I := 0 to RayCount - 1 do
    begin
      X1 := SUN_CX + (I / (RayCount - 1) - 0.5) * 3600.0;
      if I mod 2 = 0 then
          D.DrawLine(Vec2(SUN_CX, HORIZON_Y), Vec2(X1, DEMO_HEIGHT),
            EDC(RGB(50, 224, 220), 0.38 * FLivePulse), 2)
      else
          D.DrawLine(Vec2(SUN_CX, HORIZON_Y), Vec2(X1, DEMO_HEIGHT),
            EDC(RGB(210, 70, 180), 0.24 * FLivePulse), 1);
    end;

  { Horizontal floor lines follow y = horizon + depth / z, which is what packs
    them towards the horizon without a perspective matrix. }
  for J := 1 to HCount do
    begin
      Z := J / FLiveGrid;
      Y := HORIZON_Y + (DEMO_HEIGHT - HORIZON_Y) / Z;
      if Y > HORIZON_Y + 2 then
        begin
          X0 := 0;
          X1 := DEMO_WIDTH;
          D.DrawLine(Vec2(X0, Y), Vec2(X1, Y),
            EDC(RGB(70, 240, 228), 0.34 * FLivePulse), 1);
        end;
    end;

  { Warm reflected light beneath the sun: thirteen wide, very faint streaks
    instead of a gradient, because wide strokes survive the horizon crossing. }
  for I := 0 to 12 do
    D.DrawLine(Vec2(SUN_CX - 250 + I * 20, HORIZON_Y + 3),
      Vec2(SUN_CX - 100 + I * 20, DEMO_HEIGHT),
      EDC(RGB(255, 132, 110), 0.035 * FLivePulse), 18);
end;

procedure TDemoNeonHorizon.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveSunR := Ctx.LiveParam[0];
  FLiveSunY := SUN_CY + Sin(Ctx.Time * 0.30) * 12.0;
  FLiveGrid := Ctx.LiveParam[1];
  FLivePulse := Ctx.LiveParam[2] * (0.85 + 0.15 * Sin(Ctx.Time * 1.4));

  DrawSky(D);
  DrawSun(D);
  DrawFloor(D);
  DrawRidges(D);
  DrawGrid(D);

  FDrawMs := PerfMs - Watch;

  EffectChrome(D, Ctx, '33', 'Neon Horizon',
    'A banded sun over a perspective floor grid',
    { This scene does almost no per-primitive maths, so what is timed here is
      the enqueue alone: the engine rasterises on Flush, which happens after
      Render returns.  Labelled QUEUE rather than BUILD for that reason. }
    Format('LIVE HORIZON: sun / grid / pulse  /  %d RAYS  /  QUEUE %.2f ms  /  OUTPUT: ' + CanvasLabelLower,
    [Round(25 * FLiveGrid), FDrawMs]));
end;

procedure TDemoNeonHorizon.Report(const ALog: TStrings);
begin
  ALog.Add(Format('neonhorizon: sun=%.2f grid=%.2f pulse=%.2f horizon_y=%.0f queue_ms=%.2f',
    [FLiveSunR, FLiveGrid, FLivePulse, HORIZON_Y, FDrawMs]));
end;

function NewNeonHorizonScene: TDemoScene;
begin
  Result := TDemoNeonHorizon.Create;
end;

end.
