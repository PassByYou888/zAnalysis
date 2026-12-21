unit _242_ShatteredGlassScene;

{
  Render_Demo 242 - Shattered Glass: the scene.

  Ported from S:\Render_Demo\_242_ShatteredGlass\_242_ShatteredGlassFrm.pas
  (TDemoShatteredGlass).

  Pure vector, no texture.  Three impacts, each built from the same recipe:
  a fan of wedge shards filled with a low-alpha tint (the overlaps read as
  layered glass because the engine blends), radial cracks with one offset
  companion line, branching splinters, two jagged ring fractures and a hot core.

  Everything is deterministic: the per-ray angles, radii and tints come from
  Hash01 with fixed seeds, so a captured frame is reproducible.

  Live parameters: RADIUS, RAYS, PULSE.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoShatteredGlass = class(TDemoScene)
  private
    FLivePulse: Single;
    FRayTotal: Integer;
    FRadius: Single;
    procedure DrawBackdrop(D: TDrawEngine);
    procedure DrawImpact(D: TDrawEngine; CX, CY, Radius: Single;
      RayCount, Seed: Integer);
    procedure DrawSpecular(D: TDrawEngine);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewShatteredGlassScene: TDemoScene;

implementation

const
  MAX_RAYS = 32;

{ Byte-space colour to engine colour.  The array form (AC[0]) is a TVec4
  channel; TRGB is a record, so the channels are named. }
function EDC(const AC: TRGB; AAlpha: Single): TDEColor;
begin
  Result := C(AC.R / 255.0, AC.G / 255.0, AC.B / 255.0, AAlpha);
end;

constructor TDemoShatteredGlass.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '26_shattered_glass';
  Meta.Title := 'Shattered Glass';
  Meta.Subtitle := 'Translucent shards and deterministic impact fracture webs';
  Meta.Description := 'Three impacts, layered wedge shards and jagged ring cracks.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'RADIUS', 0.60, 1.40, 1.0, ' x');
  SetLiveParamSpec(1, 'RAYS', 0.70, 1.14, 1.0, ' x');
  SetLiveParamSpec(2, 'PULSE', 0.30, 1.50, 1.0, ' x');
end;

procedure TDemoShatteredGlass.DrawBackdrop(D: TDrawEngine);
const
  BANDS = 54;
  DIAG = 16;
  POOL = 9;
var
  I, Y0, Y1: Integer;
  T: Single;
  Col: TRGB;
begin
  { The backdrop is a vertical ramp of 54 slabs plus two soft lights.  The slabs
    overlap by one pixel ((I + 1) * H div BANDS + 1) because a FillBox that ends
    exactly on a fractional coordinate leaves a hairline of the page background. }
  for I := 0 to BANDS - 1 do
    begin
      Y0 := I * DEMO_HEIGHT div BANDS;
      Y1 := (I + 1) * DEMO_HEIGHT div BANDS + 1;
      T := I / (BANDS - 1);
      Col := Ramp(T, [RGB(4, 8, 16), RGB(8, 16, 28), RGB(14, 28, 42),
        RGB(26, 44, 56), RGB(38, 54, 62)]);
      D.FillBox(RectV2(0, Y0, DEMO_WIDTH, Y1), EDC(Col, 1.0));
    end;

  { Broad diagonal cold light and a warm reflection near the lower left. }
  for I := 0 to DIAG do
      D.DrawLine(Vec2(-160 + I * 58, 820), Vec2(420 + I * 58, -80),
        EDC(RGB(140, 206, 222), 0.035), 26);
  for I := 0 to POOL do
      D.FillEllipse(RectV2(190 - I * 40, 760 - I * 26, 470 + I * 40, 940 + I * 26),
        EDC(RGB(196, 128, 92), 0.018));
end;

procedure TDemoShatteredGlass.DrawImpact(D: TDrawEngine; CX, CY, Radius: Single;
  RayCount, Seed: Integer);
var
  I, J, N: Integer;
  Angles, Radii, Inner, Outer: array[0..MAX_RAYS] of Single;
  P0, P1, P2, PM: TVec2;
  Tri: TArrayVec2;
  ShardTint, Crack: TRGB;
  Alpha, R: Single;
begin
  { The four per-ray tables are shared by every pass of this impact: shards need
    the two radii, cracks need the outer one, rings need the inner pair.  A ray
    count above MAX_RAYS would overflow the fixed arrays, so it is clamped here
    rather than trusted from the live parameter. }
  N := RayCount;
  if N > MAX_RAYS then
      N := MAX_RAYS;
  if N < 3 then
      N := 3;

  for I := 0 to N - 1 do
    begin
      Angles[I] := (I + 0.30 * (Hash01(I, Seed, 3001) - 0.5)) * 2 * Pi / N;
      Radii[I] := Radius * (0.58 + 0.42 * Hash01(I, Seed, 3023));
      Inner[I] := 0.34 + 0.12 * Hash01(I, Seed, 3041);
      Outer[I] := 0.72 + 0.22 * Hash01(I, Seed, 3067);
    end;

  { Layered wedge shards.  Alpha accumulation makes the overlaps read as glass. }
  for I := 0 to N - 1 do
    begin
      J := (I + 1) mod N;
      P0 := Vec2(CX, CY);
      P1 := Vec2(CX + Cos(Angles[I]) * Radii[I],
                 CY + Sin(Angles[I]) * Radii[I]);
      P2 := Vec2(CX + Cos(Angles[J]) * Radii[J],
                 CY + Sin(Angles[J]) * Radii[J]);
      ShardTint := Ramp(Hash01(I, Seed, 3109),
        [RGB(82, 142, 166), RGB(126, 186, 200), RGB(196, 214, 220),
         RGB(214, 174, 148)]);
      Alpha := (0.055 + 0.075 * Hash01(I, Seed, 3121)) * FLivePulse;

      SetLength(Tri, 3);
      Tri[0] := P0;
      Tri[1] := P1;
      Tri[2] := P2;
      D.FillPolygon(Tri, EDC(ShardTint, Alpha));

      { A brighter inner wedge adds depth without hiding the cracks. }
      PM := Vec2(CX + Cos((Angles[I] + Angles[J]) * 0.5) * Radii[I] * 0.52,
                 CY + Sin((Angles[I] + Angles[J]) * 0.5) * Radii[I] * 0.52);
      SetLength(Tri, 3);
      Tri[0] := P0;
      Tri[1] := Vec2(CX + Cos(Angles[I]) * Radii[I] * 0.48,
                     CY + Sin(Angles[I]) * Radii[I] * 0.48);
      Tri[2] := PM;
      D.FillPolygon(Tri, EDC(RGB(230, 242, 248), 0.055 * FLivePulse));
    end;

  { Radial cracks, with a companion line offset by one pixel for thickness. }
  for I := 0 to N - 1 do
    begin
      R := Radii[I] * (1.0 + 0.06 * Sin(I * 2.3 + Seed));
      Crack := Ramp(Hash01(I, Seed, 3203),
        [RGB(150, 208, 220), RGB(206, 236, 242), RGB(255, 250, 238)]);
      P1 := Vec2(CX + Cos(Angles[I]) * R, CY + Sin(Angles[I]) * R);
      D.DrawLine(Vec2(CX, CY), P1, EDC(Crack, 0.52), 1);
      D.DrawLine(Vec2(CX + 1, CY), Vec2(P1[0] + 1, P1[1]),
        EDC(RGB(120, 174, 190), 0.24), 1);

      { Short branching splinters near the outer third. }
      if Hash01(I, Seed, 3229) > 0.45 then
        begin
          PM := Vec2(CX + Cos(Angles[I]) * R * 0.68,
                     CY + Sin(Angles[I]) * R * 0.68);
          P2 := Vec2(PM[0] + Cos(Angles[I] + 0.42) * R * 0.24,
                     PM[1] + Sin(Angles[I] + 0.42) * R * 0.24);
          D.DrawLine(PM, P2, EDC(Crack, 0.28), 1);
        end;
    end;

  { Two jagged ring fractures, chained through the same ray table so they follow
    the shard boundaries instead of cutting across them. }
  for J := 0 to 1 do
    for I := 0 to N - 1 do
      begin
        P1 := Vec2(CX + Cos(Angles[I]) * Radii[I] * (0.44 + J * 0.30),
          CY + Sin(Angles[I]) * Radii[I] * (0.44 + J * 0.30));
        P2 := Vec2(CX + Cos(Angles[(I + 1) mod N]) * Radii[(I + 1) mod N] *
          (0.44 + J * 0.30),
          CY + Sin(Angles[(I + 1) mod N]) * Radii[(I + 1) mod N] * (0.44 + J * 0.30));
        D.DrawLine(P1, P2, EDC(RGB(188, 226, 236), 0.22 + J * 0.05), 1);
      end;

  { Impact flash: a small hot core and soft halo rings. }
  for I := 0 to 5 do
      D.FillEllipse(RectV2(CX - (I + 1) * 13, CY - (I + 1) * 13,
        CX + (I + 1) * 13, CY + (I + 1) * 13),
        EDC(RGB(230, 246, 252), (0.20 - I * 0.031) * FLivePulse));
  D.FillEllipse(RectV2(CX - 3, CY - 3, CX + 3, CY + 3),
    EDC(RGB(255, 255, 250), 0.95));
end;

procedure TDemoShatteredGlass.DrawSpecular(D: TDrawEngine);
var
  I: Integer;
  P: TArrayVec2;
begin
  { A long polished highlight crossing the main impact.  Five nearly parallel
    quads at 3 % alpha: one quad would read as a hard band, the stack reads as a
    soft reflection. }
  for I := 0 to 5 do
    begin
      SetLength(P, 4);
      P[0] := Vec2(-40 + I * 3, 250 + I * 8);
      P[1] := Vec2(520 + I * 12, 80 + I * 2);
      P[2] := Vec2(540 + I * 12, 96 + I * 2);
      P[3] := Vec2(-20 + I * 3, 268 + I * 8);
      D.FillPolygon(P, EDC(RGB(198, 230, 240), 0.030));
    end;

  SetLength(P, 4);
  P[0] := Vec2(0, 160);
  P[1] := Vec2(DEMO_WIDTH, 610);
  P[2] := Vec2(DEMO_WIDTH, 630);
  P[3] := Vec2(0, 180);
  D.FillPolygon(P, EDC(RGB(120, 168, 188), 0.035));
end;

procedure TDemoShatteredGlass.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  RScale, RayScale: Single;
  Rays: Integer;
begin
  RScale := Ctx.LiveParam[0];
  RayScale := Ctx.LiveParam[1];
  { The pulse breathes on the engine clock so a still frame and the live window
    agree on the same instant. }
  FLivePulse := Ctx.LiveParam[2] * (0.85 + 0.15 * Sin(Ctx.Time * 1.1));

  DrawBackdrop(D);
  DrawImpact(D, DEMO_WIDTH * 0.56, DEMO_HEIGHT * 0.47, 590 * RScale,
    Round(28 * RayScale), 4101);
  DrawImpact(D, DEMO_WIDTH * 0.17, DEMO_HEIGHT * 0.79, 250 * RScale,
    Round(17 * RayScale), 4201);
  DrawImpact(D, DEMO_WIDTH * 0.85, DEMO_HEIGHT * 0.17, 230 * RScale,
    Round(16 * RayScale), 4301);
  DrawSpecular(D);

  Rays := Round(28 * RayScale) + Round(17 * RayScale) + Round(16 * RayScale);
  FRayTotal := Rays;
  FRadius := RScale;

  EffectChrome(D, Ctx, '26', 'Shattered Glass',
    'Translucent shards and deterministic impact fracture webs',
    Format('LIVE GLASS: radius / rays / pulse  /  RAYS %d over 3 impacts  /  OUTPUT: ' + CanvasLabelLower,
    [Rays]));
end;

procedure TDemoShatteredGlass.Report(const ALog: TStrings);
begin
  ALog.Add(Format('glass: impacts=3 rays=%d radius=%.2f pulse=%.2f',
    [FRayTotal, FRadius, FLivePulse]));
end;

function NewShatteredGlassScene: TDemoScene;
begin
  Result := TDemoShatteredGlass.Create;
end;

end.
