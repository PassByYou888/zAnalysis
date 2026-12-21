unit _251_BulletBalletScene;

{
  Render_Demo 251 - Bullet Ballet: the scene.

  Ported from S:\Render_Demo\_251_BulletBallet\_251_BulletBalletFrm.pas
  (TDemoBulletBallet).

  Nine picture bullets and five text bullets run along TBulletMovementEngine
  paths inside a TBullet_Pool.  The trail is not drawn by the demo: each bullet
  keeps a step history and TBullet_*_OverlapShadow.Render replays it, so the
  comet tail is engine state, not a stored polyline.

  The pool is rebuilt every frame and replayed from zero for a deterministic
  number of steps, exactly as the source did: 112 steps scaled by the speed
  slider plus 22 steps per second of page time, capped at 280.  That cap is what
  keeps a slow frame from queueing thousands of bullets.

  Port note: the texture is a plain TDETexture (the source used TDETexture_FMX,
  which only adds an FMX bitmap cache); the OpenGL backend tiles any TMRaster.

  Live parameters: SPEED, ORBIT, TRAIL.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Motion;

type
  TDemoBulletBallet = class(TDemoScene)
  private
    FTexture: TDETexture;
    FPaths: array of TV2L;
    FLiveSpeed, FLiveOrbit, FLiveTrail: Single;
    FBuildOrbit: Single;
    { Stage centre in page space; the windowed canvas is narrower than 1600 px. }
    FCX, FBuildCX: Single;
    FDrawMs: Double;
    FLastCount: Integer;
    FLastSteps: Integer;
    procedure BuildTexture;
    procedure BuildPaths;
    function PathColor(Index: Integer): TDEColor;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewBulletBalletScene: TDemoScene;

implementation

const
  COMET_COUNT = 9;
  TEXT_COUNT = 5;
  BULLET_STEPS = 112;
  FIXED_DT = 1.0 / 60.0;
  HISTORY_STEPS = 46;

function TDemoBulletBallet.PathColor(Index: Integer): TDEColor;
begin
  case Index mod 5 of
    0: Result := C(0.20, 0.84, 1.00, 0.92);
    1: Result := C(1.00, 0.68, 0.24, 0.92);
    2: Result := C(1.00, 0.36, 0.55, 0.92);
    3: Result := C(0.46, 0.94, 0.62, 0.92);
    else Result := C(0.78, 0.56, 1.00, 0.92);
  end;
end;

constructor TDemoBulletBallet.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '35_bullet_ballet';
  Meta.Title := 'Bullet Ballet';
  Meta.Subtitle := 'TBullet_Pool, picture bullets, text bullets and native step-history trails';
  Meta.Description := 'Nine picture comets and five text glyphs follow TBulletMovementEngine paths.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'ORBIT', 0.70, 1.30, 1.0, ' x');
  SetLiveParamSpec(2, 'TRAIL', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoBulletBallet.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoBulletBallet.BuildTexture;
var
  I: Integer;
  A: Single;
begin
  if FTexture <> nil then
      Exit;

  FTexture := TDETexture.Create;
  FTexture.SetSize(96, 96, RColor(0, 0, 0, 0));
  FTexture.DrawMode := dmBlend;
  FTexture.Total := 1;
  FTexture.Column := 1;

  { Four ellipses and eight rays: the bullet is a piece of vector art baked once
    into a texture, so the pool can draw it with a single textured quad each. }
  FTexture.FillEllipse(Vec2(48, 48), 45, 45, RColor(24, 96, 138, 140));
  FTexture.FillEllipse(Vec2(48, 48), 28, 28, RColor(72, 210, 245, 190));
  FTexture.FillEllipse(Vec2(48, 48), 16, 16, RColor(210, 248, 255, 235));
  FTexture.FillEllipse(Vec2(48, 48), 6, 6, RColor(255, 255, 255, 255));
  for I := 0 to 7 do
    begin
      A := I * Pi / 4;
      FTexture.LineF(Vec2(48 + Cos(A) * 22, 48 + Sin(A) * 22),
        Vec2(48 + Cos(A) * 43, 48 + Sin(A) * 43),
        RColor(70, 190, 230, 90), True);
    end;
end;

procedure TDemoBulletBallet.BuildPaths;
var
  I: Integer;
  A: Single;
begin
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FPaths := nil;
  FBuildOrbit := FLiveOrbit;
  FBuildCX := FCX;

  SetLength(FPaths, COMET_COUNT + TEXT_COUNT);

  { Comets spiral out from a tight inner radius; ORBIT scales both radii, which
    is why a change to it rebuilds the paths. }
  for I := 0 to COMET_COUNT - 1 do
    begin
      A := I * 2 * Pi / COMET_COUNT - 0.3;
      FPaths[I] := MakeSpiralPath(FCX, 500, (90 + (I mod 3) * 34) * FLiveOrbit,
        (600 + (I mod 2) * 38) * FLiveOrbit, A, 1.55 * Pi, 30, 0.43);
    end;

  { Text bullets ride short arcs, not spirals: five glyphs sweeping the middle
    of the page. }
  for I := 0 to TEXT_COUNT - 1 do
    begin
      A := -0.85 * Pi + I * 2 * Pi / TEXT_COUNT;
      FPaths[COMET_COUNT + I] := MakeArcPath(FCX, 510, 560 * FLiveOrbit,
        210 * FLiveOrbit, A, A + 1.05, 28);
    end;
end;

procedure TDemoBulletBallet.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  Pool: TBullet_Pool;
  I, Count, Steps, History: Integer;
  Path: TV2L;
  Color: TDEColor;
  Bullet: TBullet_Base;
  Glyph: string;
  Glyphs: array[0..4] of string;
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveSpeed := Ctx.LiveParam[0];
  FLiveOrbit := Ctx.LiveParam[1];
  FLiveTrail := Ctx.LiveParam[2];
  BuildTexture;
  FCX := (62 + (Ctx.Width - 62)) * 0.5;
  if (Length(FPaths) = 0) or (Abs(FBuildOrbit - FLiveOrbit) > 0.01) or
    (Abs(FBuildCX - FCX) > 0.5) then
      BuildPaths;
  Steps := Round(BULLET_STEPS * FLiveSpeed) + Round(Ctx.Time * 22.0);
  if Steps > 280 then
      Steps := 280;
  History := Round(HISTORY_STEPS * FLiveTrail);
  if History < 6 then
      History := 6;

  DrawHeader(D, Ctx, '35', 'Bullet Ballet',
    'TBullet_Pool, picture bullets, text bullets and native step-history trails');
  R := RectV2(62, 230, Ctx.Width - 62, Ctx.Height - 92);
  D.FillBox(R, C(0.014, 0.022, 0.038, 1.0));
  D.FillEllipse(RectV2(FCX - 370, 270, FCX + 370, 750), C(0.12, 0.08, 0.25, 0.20));
  D.FillEllipse(RectV2(FCX - 190, 360, FCX + 190, 680), C(0.05, 0.16, 0.26, 0.16));
  DrawGrid(D, R, 80, C(0.22, 0.30, 0.42, 0.10));

  { Guide strokes show the TBulletMovementEngine paths. }
  for I := 0 to High(FPaths) do
    begin
      Color := PathColor(I);
      Color[3] := 0.10;
      D.DrawArrayLine(FPaths[I].BuildArray, False, Color, 1);
    end;

  Count := 0;
  Pool := TBullet_Pool.Create;
  try
    for I := 0 to COMET_COUNT - 1 do
      begin
        Path := FPaths[I];
        Color := PathColor(I);
        Bullet := TBullet_Picture_OverlapShadow.Create(batForeverZero, FTexture,
          RectV2(0, 0, 96, 96), Vec2(34 + (I mod 3) * 8, 34 + (I mod 3) * 8),
          0.95, False, Path[0]^, 0, 132 + I * 5, 120 + I * 7, Path);
        TBullet_Picture_OverlapShadow(Bullet).MEngine.MaxStepHistoryNum := History;
        Pool.Add(Bullet);
      end;

    Glyphs[0] := 'Z';
    Glyphs[1] := 'D';
    Glyphs[2] := 'E';
    Glyphs[3] := 'M';
    Glyphs[4] := 'O';
    for I := 0 to TEXT_COUNT - 1 do
      begin
        Path := FPaths[COMET_COUNT + I];
        Color := PathColor(COMET_COUNT + I);
        Glyph := Glyphs[I];
        Bullet := TBullet_Text_OverlapShadow.Create(batFMX, Glyph, 52, Color,
          Path[0]^, 0, 62 + I * 3, 100 + I * 9, Path);
        { The glyph trail is deliberately shorter than the comet trail: text is
          much wider than the bullet bitmap, so 46 ghosts would smear. }
        TBullet_Text_OverlapShadow(Bullet).MEngine.MaxStepHistoryNum :=
          Round(12 * FLiveTrail);
        Pool.Add(Bullet);
      end;

    for I := 1 to Steps do
        Pool.Progress(FIXED_DT);

    Count := Pool.Num;
    Pool.Render(D, False);
  finally
    Pool.Free;
  end;

  { Stage markers. }
  D.DrawEllipse(Vec2(FCX, 500), 78, C(0.20, 0.84, 1.00, 0.24), 1);
  D.DrawEllipse(Vec2(FCX, 500), 54, C(1.00, 0.68, 0.24, 0.50), 2);
  D.FillEllipse(Vec2(FCX, 500), 4, C(1.0, 0.98, 0.85, 0.95));

  { The low text bullet used to swing through the stats band and its glyph read
    as a second line of numbers.  The bullets are already drawn, so an opaque
    plate in the stage colour clears the band before the text goes on top. }
  D.FillBox(RectV2(52, 744, Ctx.Width - 52, 806), C(0.014, 0.022, 0.038, 1.0));
  D.DrawLine(Vec2(62, 742), Vec2(Ctx.Width - 62, 742), C(0.3, 0.42, 0.52, 0.35), 1);
  FDrawMs := PerfMs - Watch;

  D.DrawText(Format('%d COMETS  /  %d TEXT BULLETS  /  %d ACTIVE AFTER %d STEPS  /  QUEUE %.2f ms',
    [COMET_COUNT, TEXT_COUNT, Count, Steps, FDrawMs]), 13,
    RectV2(62, 752, 900, 774), AccentColor, False);
  D.DrawText('TBullet_Pool  /  TBullet_Picture_OverlapShadow  /  TBullet_Text_OverlapShadow', 12,
    RectV2(62, 776, 920, 796), MutedColor, False);
  D.DrawText(Format('STEP HISTORY %d + 12', [History]), 12,
    RectV2(Ctx.Width - 250, 754, Ctx.Width - 62, 774), GreenColor, False);
  D.DrawText('TBulletMovementEngine', 12,
    RectV2(Ctx.Width - 250, 776, Ctx.Width - 62, 796), GreenColor, False);

  FLastCount := Count;
  FLastSteps := Steps;

  DrawFooter(D, Ctx, 'LIVE BULLETS: speed / orbit / trail');
end;

procedure TDemoBulletBallet.Report(const ALog: TStrings);
begin
  ALog.Add(Format('bulletballet: comets=%d text=%d steps=%d pool=%d trail=%.2f queue_ms=%.2f',
    [COMET_COUNT, TEXT_COUNT, FLastSteps, FLastCount, FLiveTrail, FDrawMs]));
end;

function NewBulletBalletScene: TDemoScene;
begin
  Result := TDemoBulletBallet.Create;
end;

end.
