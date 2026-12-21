unit _255_SequenceSwarmScene;

{
  Render_Demo 255 - Sequence Swarm: the scene.

  Ported from S:\Render_Demo\_255_SequenceSwarm\_255_SequenceSwarmFrm.pas
  (TDemoSequenceSwarm).

  Fourteen TBullet_SequenceAnimation objects ride fourteen spiral paths and all
  sample one 256x256, 8-frame atlas.  The pool is rebuilt from zero every frame
  and replayed for a fixed number of 1/60 steps, so the picture is a pure
  function of Ctx.Time - there is no retained simulation to drift.

  Two engine details decide whether this looks right:

  1. TBullet_SequenceAnimation.Render calls DrawSequenceTexture(flag, ...), and
     that call re-uses the TSequenceAnimationBase stored in the engine pool under
     the same flag.  The per-bullet phase therefore has to be written into that
     shared SA (below), not into the bullet.
  2. TDrawEngine.Progress clears Last_Draw_Is_Used on every SA and recycles the
     ones that stay clear, so the phase must be re-applied every frame - an SA is
     not guaranteed to survive from one frame to the next.

  Port note: the source allocated TDETexture_FMX.  FMX's class only adds a
  TBitmap cache on top of TDETexture, so the atlas here is a plain TDETexture;
  FillEllipse comes from TRaster and the OpenGL backend tiles any TMRaster.

  Live parameters: SPEED, ORBIT, PHASE.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Motion;

type
  TDemoSequenceSwarm = class(TDemoScene)
  private
    FAtlas: TDETexture;
    FPaths: array of TV2L;
    FLiveSpeed: Single;
    FLiveOrbit: Single;
    FLivePhase: Single;
    FBuildOrbit: Single;
    FBuildCX: Single;
    FSteps: Integer;
    FDrawMs: Double;
    { Content centre of the live canvas.  The source authors everything around
      x = 800 of a 1600 px page; in the windowed build the paint area is narrower
      (sidebar), so the swarm is built around the real centre instead. }
    FCX: Single;
    procedure BuildAtlas;
    procedure BuildPaths;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSequenceSwarmScene: TDemoScene;

implementation

const
  SWARM_COUNT = 14;
  { Reference step count at speed 1.0; the live value grows with time so the
    swarm keeps moving between the two captured phases of --auto. }
  SWARM_STEPS = 132;
  FIXED_DT = 1.0 / 60.0;
  ATLAS_SIZE = 256;
  { Height must be frameRows * FRAME_SIZE, not ATLAS_SIZE.  The source built a
    256x256 atlas and put eight 64 px frames in its top half; TSequenceAnimationBase
    then derives the frame rect as (Width/Column, Height/Row) = 64 x 128 and samples
    a rectangle that is half empty, so the source never shows a single frame.  Each
    frame here is 4 columns x 2 rows, so the atlas is 256 x 128 and every frame rect
    lands exactly on its cell. }
  ATLAS_HEIGHT = 128;
  FRAME_TOTAL = 8;
  FRAME_COLUMN = 4;
  FRAME_SIZE = ATLAS_SIZE div FRAME_COLUMN;
  MAGIC_PI = 3.14159265358979323846;
  { Path centre Y on the 1600 x 900 page. }
  SWARM_CY = 500.0;

function SwarmColor(Index: Integer): TDEColor;
begin
  case Index mod 6 of
    0: Result := C(0.20, 0.84, 1.00, 0.94);
    1: Result := C(1.00, 0.72, 0.28, 0.94);
    2: Result := C(1.00, 0.38, 0.58, 0.94);
    3: Result := C(0.46, 0.94, 0.64, 0.94);
    4: Result := C(0.76, 0.58, 1.00, 0.94);
    else Result := C(0.94, 0.92, 0.64, 0.94);
  end;
end;

{ Float colour -> packed raster colour.  TRaster wants bytes, not 0..1 floats. }
function SwarmTone(const Color: TDEColor; Alpha: Byte): TRColor;
begin
  Result := RColor(
    EnsureRange(Round(Color[0] * 255), 0, 255),
    EnsureRange(Round(Color[1] * 255), 0, 255),
    EnsureRange(Round(Color[2] * 255), 0, 255),
    Alpha);
end;

constructor TDemoSequenceSwarm.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '39_sequence_swarm';
  Meta.Title := 'Sequence Swarm';
  Meta.Subtitle := 'TBullet_SequenceAnimation in a native pool with an 8-frame atlas';
  Meta.Description := 'Fourteen path bullets sample the same atlas at independent phases.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'ORBIT', 0.70, 1.30, 1.0, ' x');
  SetLiveParamSpec(2, 'PHASE', 0.00, 1.00, 0.00, '');
end;

destructor TDemoSequenceSwarm.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FPaths := nil;
  FAtlas.Free;
  inherited Destroy;
end;

procedure TDemoSequenceSwarm.BuildAtlas;
var
  I, J, BX, BY: Integer;
  A, B: Single;
  PC: TDEColor;
begin
  if FAtlas <> nil then
      Exit;

  FAtlas := TDETexture.Create;
  FAtlas.SetSize(ATLAS_SIZE, ATLAS_HEIGHT, RColor(0, 0, 0, 0));
  FAtlas.DrawMode := dmBlend;
  FAtlas.Total := FRAME_TOTAL;
  FAtlas.Column := FRAME_COLUMN;

  { Each frame is the same rotor turned by 2*pi/8, so an 8-frame loop is one full
    turn: the trail of the bullet then reads as a spinning comet, not a blink. }
  for I := 0 to FRAME_TOTAL - 1 do
    begin
      BX := (I mod FRAME_COLUMN) * FRAME_SIZE + FRAME_SIZE div 2;
      BY := (I div FRAME_COLUMN) * FRAME_SIZE + FRAME_SIZE div 2;
      A := I * 2 * MAGIC_PI / FRAME_TOTAL;
      PC := SwarmColor(I);

      FAtlas.FillEllipse(Vec2(BX, BY), 30, 30, RColor(8, 20, 34, 60));
      FAtlas.FillEllipse(Vec2(BX, BY), 21, 21, SwarmTone(PC, 70));
      FAtlas.FillEllipse(Vec2(BX, BY), 12, 12, SwarmTone(PC, 220));

      for J := 0 to 3 do
        begin
          B := A + J * 2 * MAGIC_PI / 4;
          FAtlas.FillEllipse(Vec2(BX + Cos(B) * 20, BY + Sin(B) * 20),
            7, 10, SwarmTone(PC, 230));
          FAtlas.FillEllipse(Vec2(BX + Cos(B) * 20, BY + Sin(B) * 20),
            3, 4, RColor(255, 255, 255, 230));
        end;

      FAtlas.FillEllipse(Vec2(BX, BY), 4, 4, RColor(255, 255, 255, 255));
    end;
end;

procedure TDemoSequenceSwarm.BuildPaths;
var
  I: Integer;
  A: Single;
begin
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FPaths := nil;

  FBuildOrbit := FLiveOrbit;
  FBuildCX := FCX;

  SetLength(FPaths, SWARM_COUNT);
  for I := 0 to SWARM_COUNT - 1 do
    begin
      { One path per bullet, never shared: TBullet_Base.Create ends in
        TMovementEngine.Start, which calls RemoveSame and would shorten a shared
        path from under the other bullets. }
      A := I * 2 * MAGIC_PI / SWARM_COUNT + 0.2;
      FPaths[I] := MakeSpiralPath(FCX, SWARM_CY,
        (65 + (I mod 4) * 18) * FLiveOrbit,
        (590 + (I mod 3) * 26) * FLiveOrbit,
        A, 1.35 * MAGIC_PI, 26, 0.43);
    end;
end;

procedure TDemoSequenceSwarm.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  I, Steps: Integer;
  Path: TV2L;
  Color: TDEColor;
  Pool: TBullet_Pool;
  Bullet: TBullet_Base;
  SA: TSequenceAnimationBase;
  Flag: string;
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveSpeed := Ctx.LiveParam[0];
  FLiveOrbit := Ctx.LiveParam[1];
  FLivePhase := Ctx.LiveParam[2];

  BuildAtlas;


  FCX := (62 + (Ctx.Width - 62)) * 0.5;
  if (Length(FPaths) = 0) or (Abs(FBuildOrbit - FLiveOrbit) > 0.01)
    or (Abs(FBuildCX - FCX) > 0.5) then
      BuildPaths;

  Steps := Round(SWARM_STEPS * FLiveSpeed) + Round(Ctx.Time * 18.0);
  if Steps > 260 then
      Steps := 260;
  if Steps < 1 then
      Steps := 1;
  FSteps := Steps;

  DrawHeader(D, Ctx, '39', 'Sequence Swarm',
    'TBullet_SequenceAnimation in a native pool with an 8-frame atlas');

  R := RectV2(62, 230, Ctx.Width - 62, Ctx.Height - 92);
  D.FillBox(R, C(0.012, 0.020, 0.036, 1.0));
  D.FillEllipse(RectV2(FCX - 420, 260, FCX + 420, 770), C(0.04, 0.14, 0.24, 0.22));
  D.FillEllipse(RectV2(FCX - 220, 360, FCX + 220, 700), C(0.18, 0.08, 0.26, 0.16));
  DrawGrid(D, R, 80, C(0.20, 0.30, 0.42, 0.10));

  { Guide strokes: the spirals the bullets will follow, drawn faintly. }
  for I := 0 to High(FPaths) do
    begin
      Color := SwarmColor(I);
      Color[3] := 0.10;
      D.DrawArrayLine(FPaths[I].BuildArray, False, Color, 1);
    end;

  Pool := TBullet_Pool.Create;
  try
    for I := 0 to SWARM_COUNT - 1 do
      begin
        Path := FPaths[I];
        Color := SwarmColor(I);
        Flag := Format('swarm%d', [I]);
        Bullet := TBullet_SequenceAnimation.Create(batNormal, Flag, FAtlas,
          1.25, True, Vec2(82 + (I mod 3) * 9, 82 + (I mod 3) * 9),
          0.94, False, Path[0]^, 0, 82 + I * 5, 110 + I * 9, Path);
        Pool.Add(Bullet);
        { The phase lives on the engine-owned SA: the bullet's Render looks it up
          by flag, so writing it here is what makes the swarm out of step. }
        SA := D.GetOrCreateSequenceAnimation(Flag, FAtlas);
        SA.CompleteTime := 1.25 / FLiveSpeed;
        SA.PlayMode := sapmLoop;
        SA.CurrentTime := Frac(Ctx.Time * FLiveSpeed / 1.25 +
          I / SWARM_COUNT + FLivePhase) * SA.CompleteTime;
        SA.Last_Draw_Is_Used := True;
      end;

    { Replay from zero: the picture depends on Steps, not on accumulated state. }
    for I := 1 to Steps do
      begin
        Pool.Progress(FIXED_DT);
        D.Progress(FIXED_DT);
      end;

    Pool.Render(D, False);
  finally
    Pool.Free;
  end;

  { Hub at the spiral origin. }
  D.DrawEllipse(Vec2(FCX, SWARM_CY), 70, C(0.24, 0.82, 1.0, 0.28), 1);
  D.DrawEllipse(Vec2(FCX, SWARM_CY), 44, C(1.0, 0.72, 0.28, 0.52), 2);
  D.FillEllipse(Vec2(FCX, SWARM_CY), 4, C(1.0, 0.98, 0.88, 0.95));

  FDrawMs := PerfMs - Watch;

  D.DrawLine(Vec2(62, 742), Vec2(Ctx.Width - 62, 742), C(0.3, 0.42, 0.52, 0.35), 1);
  D.DrawText(Format('%d SEQUENCE BULLETS  /  %d FRAMES  /  %d STEPS  /  %.2f s  /  QUEUE %.2f ms',
    [SWARM_COUNT, FRAME_TOTAL, Steps, Steps * FIXED_DT, FDrawMs]), 12,
    RectV2(62, 752, 940, 774), AccentColor, False);
  D.DrawText('TBullet_Pool  /  TBullet_SequenceAnimation  /  TDrawEngine.Progress', 12,
    RectV2(62, 776, 940, 796), MutedColor, False);
  { Short, right aligned: the green caption is the first thing a narrow window
    would clip, and DrawText does not clip - it lays out from the rect origin. }
  D.DrawText('ATLAS 256 / 8 FRAMES / 4 COLUMNS', 12,
    RectV2(Ctx.Width - 300, 758, Ctx.Width - 62, 792), GreenColor, True);

  DrawFooter(D, Ctx, 'LIVE SWARM: speed / orbit / phase');
end;

procedure TDemoSequenceSwarm.Report(const ALog: TStrings);
begin
  ALog.Add(Format('sequenceswarm: bullets=%d frames=%d steps=%d speed=%.2f orbit=%.2f phase=%.2f queue_ms=%.2f',
    [SWARM_COUNT, FRAME_TOTAL, FSteps, FLiveSpeed, FLiveOrbit, FLivePhase, FDrawMs]));

end;

function NewSequenceSwarmScene: TDemoScene;
begin
  Result := TDemoSequenceSwarm.Create;
end;

end.
