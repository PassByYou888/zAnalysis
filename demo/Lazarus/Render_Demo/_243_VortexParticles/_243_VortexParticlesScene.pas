unit _243_VortexParticlesScene;

{
  Render_Demo 243 - Vortex Particles: the scene.

  Ported from S:\Render_Demo\_243_VortexParticles\_243_VortexParticlesFrm.pas
  (TDemoVortexParticles).

  Why this scene is composited in pixels instead of drawn as shapes
  -----------------------------------------------------------------
  The Delphi scene issues 3200 discs plus 3515 line segments per frame.  This
  engine prices a stroke at roughly ten microseconds PER VERTEX (Porting_KB/06,
  defect D3), so that draw measures well over a hundred milliseconds per frame -
  the field is a slideshow.  The particles are additive glows on a dark
  backdrop; nothing about them needs vector output.  They are accumulated into a
  960 x 540 additive canvas (backdrop, then trails and discs, then the core
  bloom) and uploaded once through RenderDemo.Canvas.

  The particle math is unchanged: five logarithmic arms, radius biased outward,
  tangential trails, depth from the third hash, and a warm inner / cool outer
  ramp.  Positions depend only on the index, so a captured frame is
  reproducible.

  Live parameters: SPIN, COUNT, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects, RenderDemo.Canvas;

type
  TDemoVortexParticles = class(TDemoScene)
  private
    { Backdrop, 480 x 270, built once as three byte planes: the broad warm
      falloff and the dust are baked in so the core can be a tight bloom instead
      of a stack of large ellipses.  Planes instead of a colour grid because the
      canvas lift wants channels, not packed colours. }
    FBackR, FBackG, FBackB: array of Byte;
    FCanvas: TByteCanvas;
    FTexture: TColorGrid;
    FBuildMs, FLiftMs, FParticleMs: Double;
    FLiveSpin, FLiveCount, FLiveGlow: Single;
    FParticleTotal: Integer;
    procedure BuildBackdrop;
    procedure DrawParticles;
    procedure DrawCore;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewVortexParticlesScene: TDemoScene;

implementation

const
  BG_W = 480;
  BG_H = 270;
  WRK_W = 960;
  WRK_H = 540;
  { Authoring space to buffer space. }
  WRK_SCALE = WRK_W / DEMO_WIDTH;

  PARTICLE_COUNT = 3200;
  ARMS = 5;

constructor TDemoVortexParticles.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '27_vortex_particles';
  Meta.Title := 'Vortex Particles';
  Meta.Subtitle := 'Five logarithmic arms with depth-sorted particle trails';
  Meta.Description := 'A deterministic particle field swirling around a hot core.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPIN', -1.0, 1.0, 1.0, ' x');
  SetLiveParamSpec(1, 'COUNT', 0.30, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoVortexParticles.Destroy;
begin
  FTexture.Free;
  FCanvas.Free;

  inherited Destroy;
end;

procedure TDemoVortexParticles.BuildBackdrop;
var
  X, Y, I: Integer;
  U, V, R, T, Dust: Single;
  Col: TRGB;
begin
  if Length(FBackR) > 0 then
      Exit;

  SetLength(FBackR, BG_W * BG_H);
  SetLength(FBackG, BG_W * BG_H);
  SetLength(FBackB, BG_W * BG_H);
  for Y := 0 to BG_H - 1 do
    for X := 0 to BG_W - 1 do
      begin
        U := X / (BG_W - 1) - 0.5;
        V := Y / (BG_H - 1) - 0.5;
        { The x radius is weighted 1.25 against 1.10 for y: the authoring space
          is 16:9, so an unweighted radius would draw an ellipse on screen. }
        R := Sqrt(U * U * 1.25 + V * V * 1.10);
        T := Clamp01(1.0 - R * 1.55);
        Dust := Fbm2D(U * 4.0 + 4.0, V * 4.0 + 3.0, 4, 9101);
        Col := Ramp(T, [RGB(1, 2, 6), RGB(4, 7, 18), RGB(10, 14, 32),
          RGB(24, 24, 54), RGB(58, 38, 74)]);
        Col := MixRGB(Col, RGB(10, 14, 30), Dust * 0.22);
        Col := MixRGB(Col, RGB(1, 2, 6), Clamp01(R * 1.65 - 0.42) * 0.65);
        I := Y * BG_W + X;
        FBackR[I] := Col.R;
        FBackG[I] := Col.G;
        FBackB[I] := Col.B;
      end;
end;

procedure TDemoVortexParticles.DrawParticles;
var
  I, Arm, Count: Integer;
  H1, H2, H3, R, A, Depth, Size, Trail, X, Y, CA, SA: Single;
  Col, Dim: TRGB;
begin
  Count := Round(PARTICLE_COUNT * FLiveCount);
  if Count < 64 then
      Count := 64
  else if Count > PARTICLE_COUNT then
      Count := PARTICLE_COUNT;
  FParticleTotal := Count;

  for I := 0 to Count - 1 do
    begin
      H1 := Hash01(I, 0, 9301);
      H2 := Hash01(I, 0, 9319);
      H3 := Hash01(I, 0, 9337);
      Arm := I mod ARMS;

      { The radial distribution is biased outward (Power 0.78) so the core stays
        readable instead of being buried under the inner particles. }
      R := 0.030 + 0.475 * Power(H1, 0.78);
      A := Arm * 2.0 * Pi / ARMS + R * 8.1 + (H2 - 0.5) * 0.22 + FLiveSpin;
      A := A + 0.056 * Sin(R * 31.0 + Arm * 1.7);

      Depth := 0.25 + 0.75 * H3;
      Size := (0.55 + Depth * 2.15) * WRK_SCALE;
      CA := Cos(A);
      SA := Sin(A);
      X := (0.5 + CA * R * 1.02) * DEMO_WIDTH * WRK_SCALE;
      Y := (0.5 + SA * R * 0.92) * DEMO_HEIGHT * WRK_SCALE;

      Col := Ramp(Clamp01(R * 1.75 + 0.10),
        [RGB(255, 248, 224), RGB(255, 188, 108), RGB(206, 112, 150),
         RGB(104, 92, 196), RGB(44, 100, 170), RGB(32, 154, 186)]);

      { Fade the outer arm tips; the inner particles are the hot population. }
      Depth := Clamp01(Depth * (1.0 - R * 0.55) + 0.20);
      Dim := MixRGB(RGB(8, 12, 26), Col, 0.35);
      Col := MixRGB(Dim, Col, Depth);

      { The trail is tangential (perpendicular to the radius), which is what
        makes the field read as rotation rather than as a star burst. }
      Trail := (3.0 + 18.0 * H2 * (1.0 - R * 0.55)) * WRK_SCALE;
      FCanvas.AddTrail(X, Y, X - SA * Trail, Y + CA * Trail * 0.92,
        0.9, (0.16 + 0.30 * Depth) * FLiveGlow, Col.R, Col.G, Col.B);
      FCanvas.AddGlow(X, Y, Size, (0.50 + 0.42 * Depth) * FLiveGlow,
        Col.R, Col.G, Col.B);

      { A small number of bloom halos keep the brightest particles from reading
        as hard dots. }
      if (H3 > 0.93) and (R < 0.32) then
          FCanvas.AddGlow(X, Y, Size * 3.0, 0.10 * FLiveGlow, Col.R, Col.G, Col.B);
    end;

  { A few thin arm guide curves make the logarithmic structure explicit.  They
    are splatted segment by segment rather than point by point: a chain of dots
    at this alpha reads as a dashed line, and the guide has to stay continuous
    under the particle bloom. }
  for Arm := 0 to ARMS - 1 do
    for I := 0 to 63 do
      begin
        R := 0.045 + I / 63.0 * 0.47;
        A := Arm * 2.0 * Pi / ARMS + R * 8.1 + FLiveSpin;
        X := (0.5 + Cos(A) * R) * DEMO_WIDTH * WRK_SCALE;
        Y := (0.5 + Sin(A) * R * 0.92) * DEMO_HEIGHT * WRK_SCALE;
        R := 0.045 + (I + 1) / 63.0 * 0.47;
        A := Arm * 2.0 * Pi / ARMS + R * 8.1 + FLiveSpin;
        FCanvas.AddTrail(X, Y,
          (0.5 + Cos(A) * R) * DEMO_WIDTH * WRK_SCALE,
          (0.5 + Sin(A) * R * 0.92) * DEMO_HEIGHT * WRK_SCALE,
          0.7, 2.5, 72, 140, 170);
      end;
end;

procedure TDemoVortexParticles.DrawCore;
var
  I: Integer;
begin
  { A tight bloom, not a stack of large ellipses: the broad warm falloff is
    already baked into the backdrop to avoid visible concentric edges. }
  for I := 0 to 7 do
    FCanvas.AddGlow(DEMO_WIDTH * 0.5 * WRK_SCALE, DEMO_HEIGHT * 0.5 * WRK_SCALE,
      (I + 1) * 8 * WRK_SCALE, 0.16 - I * 0.017, 255, 244, 210);
  FCanvas.AddGlow(DEMO_WIDTH * 0.5 * WRK_SCALE, DEMO_HEIGHT * 0.5 * WRK_SCALE,
    5 * WRK_SCALE, 0.95, 255, 255, 242);
end;

procedure TDemoVortexParticles.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;

  FLiveSpin := Ctx.Time * 0.38 * Ctx.LiveParam[0];
  FLiveCount := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];

  BuildBackdrop;
  if FCanvas = nil then
      FCanvas := TByteCanvas.Create;
  if (FCanvas.Width <> WRK_W) or (FCanvas.Height <> WRK_H) then
    begin
      FCanvas.SetSize(WRK_W, WRK_H, 2, 3, 8);
      FTexture := TColorGrid.Create;
      FTexture.SetSize(WRK_W, WRK_H, RColor(2, 3, 8, 255));
    end;

  FCanvas.LiftPlanes(FBackR, FBackG, FBackB, BG_W, BG_H);
  FLiftMs := PerfMs - Watch;

  DrawParticles;
  DrawCore;
  FParticleMs := PerfMs - Watch - FLiftMs;

  FCanvas.BlitTo(FTexture);
  FBuildMs := PerfMs - Watch;

  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '27', 'Vortex Particles',
    'Five logarithmic arms with depth-sorted particle trails',
    Format('LIVE VORTEX: spin / count / glow  /  %d PARTICLES  /  BUILD %.1f ms  /  BUF %d x %d  /  OUTPUT: ' + CanvasLabelLower,
    [FParticleTotal, FBuildMs, WRK_W, WRK_H]));
end;

procedure TDemoVortexParticles.Report(const ALog: TStrings);
begin
  ALog.Add(Format('vortex: particles=%d arms=%d buf=%dx%d backdrop=%dx%d build_ms=%.1f (lift %.1f / particles %.1f)',
    [FParticleTotal, ARMS, WRK_W, WRK_H, BG_W, BG_H, FBuildMs, FLiftMs, FParticleMs]));
end;

function NewVortexParticlesScene: TDemoScene;
begin
  Result := TDemoVortexParticles.Create;
end;

end.
