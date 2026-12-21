unit _229_BloomGlowScene;

{
  Render_Demo 229 - Bloom and Glow: the scene.

  Ported from S:\Render_Demo\_229_BloomGlow\_229_BloomGlowFrm.pas
  (TDemoBloom).

  A static 480 x 270 gradient field is built once, then five light sources are
  composited over it as five concentric ellipses each: an outer halo at 3.5 %
  alpha, a mid halo at 8 %, a core ring at 16 %, a solid core and a white hot
  centre.  The demo exists to show that a bloom is explicit compositing, not a
  blurred bitmap.

  Differences from the Delphi original:
    * the field lives in a Z raster (TColorGrid) instead of an FMX TBitmap;
      nothing else about the picture changes.
    * the caption says OpenGL instead of FMX, because that is the backend this
      port presents on.

  Live parameters: GLOW (halo strength), ORBIT (lateral sway), CORE (core size).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Effects, RenderDemo.Kit;

type
  { 480 x 270, as in the source: the field is a smooth gradient, so a coarse
    grid costs nothing once it is upscaled. }
  TBloomConst = class
  const
    TEX_W = 480;
    TEX_H = 270;
    LIGHT_COUNT = 5;
  end;

  TDemoBloom = class(TDemoScene)
  private
    FTexture: TColorGrid;
    { The field depends only on the texel coordinate, so it is built on the
      first frame and kept: rebuilding it per frame was pure waste in the
      original too. }
    procedure BuildBackground;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

function NewBloomGlowScene: TDemoScene;

implementation

const
  TEX_W = TBloomConst.TEX_W;
  TEX_H = TBloomConst.TEX_H;

constructor TDemoBloom.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '13_bloom';
  Meta.Title := 'Bloom and Glow';
  Meta.Subtitle := 'Bright cores, a radial halo and explicit compositing';
  Meta.Description := 'A 480 x 270 field texture topped by concentric light halos.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'GLOW', 0.20, 1.0, 0.62, '');
  SetLiveParamSpec(1, 'ORBIT', -1.0, 1.0, 0.0, '');
  SetLiveParamSpec(2, 'CORE', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoBloom.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoBloom.BuildBackground;
var
  X, Y: Integer;
  U, V, R, G, B, T: Single;
  Dst: PRColor;
begin
  if FTexture <> nil then
      Exit;

  FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 4, 8, 255));
  for Y := 0 to TEX_H - 1 do
    begin
      V := Y / (TEX_H - 1) - 0.5;
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1) - 0.5;
          { A vertical falloff plus a soft centre lift: dark blue at the edges,
            slightly brighter towards the middle, never black. }
          R := 0.018 + 0.030 * Clamp01(0.7 - Abs(V) * 0.8);
          G := 0.030 + 0.050 * Clamp01(0.7 - Abs(V) * 0.8);
          B := 0.060 + 0.080 * Clamp01(0.7 - Abs(V) * 0.8);
          T := Clamp01(0.75 - Sqrt(U * U + V * V) * 1.1);
          R := R + T * 0.020;
          G := G + T * 0.025;
          B := B + T * 0.040;
          Dst^ := RColor(Round(R * 255), Round(G * 255), Round(B * 255), 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoBloom.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  T, AGlow, AOrbit, ACore, Phase: Single;
  I: Integer;
  L: array [0 .. TBloomConst.LIGHT_COUNT - 1] of TDEVec;
  LC: array [0 .. TBloomConst.LIGHT_COUNT - 1] of TDEColor;
  LR: array [0 .. TBloomConst.LIGHT_COUNT - 1] of Single;
begin
  T := Ctx.Time;
  AGlow := Ctx.LiveParam[0];
  AOrbit := Ctx.LiveParam[1];
  ACore := Ctx.LiveParam[2];
  { ORBIT sways the lights sideways; at 0 the picture is a still life. }
  Phase := Sin(T * 1.2) * 14.0 * AOrbit;

  BuildBackground;
  DrawColorGrid(D, FTexture);

  { Positions and radii are in page coordinates (1600 x 900), not in grid
    coordinates: the grid is only the backdrop. }
  L[0] := Vec2(430 + Phase, 380 + Cos(T * 0.9) * 8);              LR[0] := 86;
  L[1] := Vec2(720 - Phase, 570);                                 LR[1] := 72;
  L[2] := Vec2(1040 + Phase * 0.5, 370);                          LR[2] := 96;
  L[3] := Vec2(1280 - Phase * 0.5, 630 + Sin(T * 1.4) * 10);      LR[3] := 64;
  L[4] := Vec2(870, 240 + Cos(T * 1.3) * 12);                     LR[4] := 52;

  LC[0] := C(1.00, 0.86, 0.58, 1.0);
  LC[1] := C(0.30, 0.88, 1.00, 1.0);
  LC[2] := C(1.00, 0.48, 0.30, 1.0);
  LC[3] := C(0.76, 0.42, 1.00, 1.0);
  LC[4] := C(0.92, 1.00, 1.00, 1.0);

  { Soft halos are direct concentric ellipses, not a blurred bitmap: five
    rings per light, each one smaller and denser than the last. }
  for I := 0 to TBloomConst.LIGHT_COUNT - 1 do
    begin
      D.FillEllipse(RectV2(L[I][0] - LR[I] * 2.6, L[I][1] - LR[I] * 2.6,
        L[I][0] + LR[I] * 2.6, L[I][1] + LR[I] * 2.6),
        C(LC[I][0], LC[I][1], LC[I][2], 0.035 * AGlow));
      D.FillEllipse(RectV2(L[I][0] - LR[I] * 1.7, L[I][1] - LR[I] * 1.7,
        L[I][0] + LR[I] * 1.7, L[I][1] + LR[I] * 1.7),
        C(LC[I][0], LC[I][1], LC[I][2], 0.080 * AGlow));
      D.FillEllipse(RectV2(L[I][0] - LR[I], L[I][1] - LR[I],
        L[I][0] + LR[I], L[I][1] + LR[I]),
        C(LC[I][0], LC[I][1], LC[I][2], 0.16 * AGlow));
      { The core is deliberately near opaque: a bloom whose centre is
        translucent reads as fog, not as light. }
      D.FillEllipse(RectV2(L[I][0] - LR[I] * 0.38 * ACore,
        L[I][1] - LR[I] * 0.38 * ACore,
        L[I][0] + LR[I] * 0.38 * ACore, L[I][1] + LR[I] * 0.38 * ACore),
        C(LC[I][0], LC[I][1], LC[I][2], 0.95));
      D.FillEllipse(RectV2(L[I][0] - LR[I] * 0.10, L[I][1] - LR[I] * 0.10,
        L[I][0] + LR[I] * 0.10, L[I][1] + LR[I] * 0.10),
        C(1.0, 1.0, 1.0, 0.95));
    end;

  EffectChrome(D, Ctx, '13', 'Bloom and Glow',
    'Bright cores, a radial halo and explicit compositing',
    'LIVE BLOOM: glow / orbit / core  /  OUTPUT: ' + CanvasLabelLower);
end;

function NewBloomGlowScene: TDemoScene;
begin
  Result := TDemoBloom.Create;
end;

end.
