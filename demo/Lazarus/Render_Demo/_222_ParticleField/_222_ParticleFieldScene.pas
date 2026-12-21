unit _222_ParticleFieldScene;

{
  Render_Demo 222 - Particle Field: the scene.

  Ported from S:\Render_Demo\_222_ParticleField\_222_ParticleFieldFrm.pas
  (TDemoParticles).

  What matters in this demo, and what the port had to keep:
    * determinism.  RandSeed is fixed and the emitter is advanced by 120 fixed
      1/60 s steps before the first frame, so two runs produce the same picture;
    * the sequence sprite is built in code as an 8 frame atlas (4 columns,
      256x128) of four concentric ellipses per frame;
    * the sprite is a *texture*, not an FMX bitmap.  The Delphi source used
      TDETexture_FMX because the FMX presenter needed its own surface; on FPC the
      base class TDETexture (a TSequenceMemoryRaster) is the correct object and
      carries the same Total / Column / DrawMode / FillEllipse surface.  Using
      TDETexture_FMX here would not compile, and using a plain TMRaster would
      lose the frame table the particle system samples.

  Live: COUNT (cap), SPEED (emission and motion), FLOW (fire direction lean).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoParticles = class(TDemoScene)
  private
    FParticles: TParticles;
    FSprite: TDETexture;
    FSeeded: Boolean;
    FLastTime: Double;
    procedure BuildSprite;
    procedure SeedParticles(D: TDrawEngine; const Ctx: TDemoContext);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewParticleFieldScene: TDemoScene;

implementation

constructor TDemoParticles.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '06_particles';
  Meta.Title := 'Particle Field';
  Meta.Subtitle := 'A sequence texture, a fire source and deterministic simulation seeding';
  Meta.Description := 'One TParticles system advanced by fixed time steps before the snapshot.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'COUNT', 200.0, 1000.0, 700.0, '');
  SetLiveParamSpec(1, 'SPEED', 0.20, 3.0, 1.0, ' x');
  SetLiveParamSpec(2, 'FLOW', -1.0, 1.0, 0.0, '');
  FSeeded := False;
  FLastTime := 0.0;
end;

destructor TDemoParticles.Destroy;
begin
  { The particle system belongs to the engine's pool and is freed with it; only
    the sprite texture is ours to release. }
  DisposeObject(FSprite);
  inherited Destroy;
end;

procedure TDemoParticles.BuildSprite;
var
  I: Integer;
  FrameRect: TRect;
  Center: TDEVec;
begin
  if FSprite <> nil then
      Exit;
  FSprite := TDETexture.Create;
  FSprite.SetSize(256, 128, RColor(0, 0, 0, 0));
  FSprite.Total := 8;
  FSprite.Column := 4;
  FSprite.DrawMode := dmBlend;

  for I := 0 to 7 do
    begin
      FrameRect := FSprite.SequenceFrameRect(I);
      Center := Vec2((FrameRect.Left + FrameRect.Right) * 0.5,
        (FrameRect.Top + FrameRect.Bottom) * 0.5);
      { Four concentric passes: the outer haze, the colour core that shifts with
        the frame index, the hot ring and the white centre. }
      FSprite.FillEllipse(Center, 30, 30, RColor(30, 190, 255, 34));
      FSprite.FillEllipse(Center, 23, 23, RColor(40 + I * 12, 190, 255 - I * 8, 80));
      FSprite.FillEllipse(Center, 15, 15, RColor(180, 245, 255, 165));
      FSprite.FillEllipse(Center, 6, 6, RColor(255, 255, 255, 255));
    end;
end;

procedure TDemoParticles.SeedParticles(D: TDrawEngine; const Ctx: TDemoContext);
var
  I: Integer;
  DT: Single;
  ACount, ASpeed, AFlow: Single;
begin
  if FSeeded then
      Exit;

  FParticles := D.CreateParticles;
  ACount := Ctx.LiveParam[0];
  ASpeed := Ctx.LiveParam[1];
  AFlow := Ctx.LiveParam[2];
  FParticles.SequenceTexture := FSprite;
  FParticles.SequenceTextureCompleteTime := 1.0;
  FParticles.ParticleSize := 28;
  FParticles.ParticleSizeMinScale := 0.35;
  FParticles.ParticleSizeMaxScale := 0.75;
  FParticles.MaxParticle := Round(ACount);
  FParticles.MaxAlpha := 0.95;
  FParticles.MinAlpha := 0.0;
  FParticles.GenSpeedOfPerSecond := Round(600 * ASpeed);
  FParticles.LifeTime := 3.2;
  FParticles.MinSpeed := Round(10 * ASpeed);
  FParticles.MaxSpeed := Round(45 * ASpeed);
  FParticles.Acceleration := 0.0;
  FParticles.RotationOfSecond := Round(18 * ASpeed);
  FParticles.FireSource := RectV2(420, 470, 1180, 650);
  FParticles.FireDirection := RectV2(-0.55 + AFlow * 0.35, -1.0,
    0.55 + AFlow * 0.35, -0.3);
  FParticles.Enabled := True;

  { Seed the global RTL random generator so the field is identical on every run
    and on every machine - this is what makes the --auto frames comparable. }
  RandSeed := 20261124;
  for I := 0 to 119 do
      D.Progress(1.0 / 60.0);
  FParticles.Enabled := True;
  FSeeded := True;
  DT := Ctx.Time - FLastTime;
  if DT > 0 then
      D.Progress(Min(DT, 0.12));
  FLastTime := Ctx.Time;
end;

procedure TDemoParticles.Render(D: TDrawEngine; const Ctx: TDemoContext);
const
  Labels: array [0 .. 3] of string = ('CAP', 'SPEED', 'FLOW', 'SPRITE');
var
  R, Card: TDERect;
  I: Integer;
  DT, ACount, ASpeed, AFlow: Single;
begin
  ACount := Ctx.LiveParam[0];
  ASpeed := Ctx.LiveParam[1];
  AFlow := Ctx.LiveParam[2];
  BuildSprite;
  DrawHeader(D, Ctx, '06', 'Particle Field',
    'A sequence texture, a fire source and deterministic simulation seeding');
  R := ContentRect;

  Card := RectV2(62, 230, R[1, 0], R[1, 1] - 120);
  Panel(D, Card, C(0.045, 0.062, 0.085, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  DrawGrid(D, Card, 60, C(0.22, 0.32, 0.42, 0.22));
  D.DrawText('FIRE SOURCE / 120 FIXED STEPS', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 36),
    AccentColor, False);
  D.DrawText('Sequence: 8 frames / 4 columns / 256 x 128', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 38, Card[1, 0] - 18, Card[0, 1] + 56),
    MutedColor, False);

  SeedParticles(D, Ctx);
  if FSeeded then
    begin
      FParticles.MaxParticle := Round(ACount);
      FParticles.GenSpeedOfPerSecond := Round(600 * ASpeed);
      FParticles.MinSpeed := Round(10 * ASpeed);
      FParticles.MaxSpeed := Round(45 * ASpeed);
      FParticles.RotationOfSecond := Round(18 * ASpeed);
      FParticles.FireDirection := RectV2(-0.55 + AFlow * 0.35, -1.0,
        0.55 + AFlow * 0.35, -0.3);
      DT := Ctx.Time - FLastTime;
      if DT > 0 then
          D.Progress(Min(DT, 0.12));
      FLastTime := Ctx.Time;
    end;
  D.DrawParticle(FParticles);

  { The cap caption must follow the live value: the opener says 720 because the
    Delphi page hard-coded it, and the strip said 700 for the default - two
    different numbers on one page. }
  D.DrawText(Format('%.0f PARTICLE CAP', [ACount]), 11,
    RectV2(Card[0, 0] + 18, Card[1, 1] - 26,
      Card[0, 0] + 300, Card[1, 1] - 8), GreenColor, False);
  D.DrawText('No timer. No input. Progress(1/60) is called 120 times.', 10,
    RectV2(Card[0, 0] + 320, Card[1, 1] - 26, Card[1, 0] - 18, Card[1, 1] - 8),
    MutedColor, False);

  Card := RectV2(62, 700, R[1, 0], R[1, 1]);
  Panel(D, Card, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  for I := 0 to 3 do
    begin
      D.DrawText(Labels[I], 12,
        RectV2(Card[0, 0] + 20 + I * 360, Card[0, 1] + 12,
          Card[0, 0] + 160 + I * 360, Card[0, 1] + 30), MutedColor, False);
      case I of
        0: D.DrawText(Format('%.0f', [ACount]), 18,
          RectV2(Card[0, 0] + 20 + I * 360, Card[0, 1] + 32,
            Card[0, 0] + 220 + I * 360, Card[0, 1] + 62), InkColor, False);
        1: D.DrawText(Format('%.2f x', [ASpeed]), 18,
          RectV2(Card[0, 0] + 20 + I * 360, Card[0, 1] + 32,
            Card[0, 0] + 220 + I * 360, Card[0, 1] + 62), InkColor, False);
        2: D.DrawText(Format('%.2f', [AFlow]), 18,
          RectV2(Card[0, 0] + 20 + I * 360, Card[0, 1] + 32,
            Card[0, 0] + 220 + I * 360, Card[0, 1] + 62), InkColor, False);
      else
        D.DrawText('8 x 4', 18,
          RectV2(Card[0, 0] + 20 + I * 360, Card[0, 1] + 32,
            Card[0, 0] + 220 + I * 360, Card[0, 1] + 62), InkColor, False);
      end;
    end;
  D.DrawText('The particle system is advanced before the draw queue is flushed.', 10,
    RectV2(Card[0, 0] + 18, Card[1, 1] - 24, Card[1, 0] - 18, Card[1, 1] - 6),
    GreenColor, False);

  DrawFooter(D, Ctx,
    'LIVE PARTICLES: count / speed / flow  /  OUTPUT: ' + CanvasLabelLower);
end;

procedure TDemoParticles.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  ALog.Add('sprite=8frames/4cols/256x128');
  ALog.Add('seed=RandSeed20261124,120steps');
  if FParticles <> nil then
      ALog.Add(Format('visible_particles=%d', [FParticles.VisibledParticle]))
  else
      ALog.Add('visible_particles=0');
  ALog.Add('live=COUNT,SPEED,FLOW');
end;

function NewParticleFieldScene: TDemoScene;
begin
  Result := TDemoParticles.Create;
end;

end.
