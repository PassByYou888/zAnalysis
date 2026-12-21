unit _250_MotionLoomScene;

{
  Render_Demo 250 - Motion Loom: the scene.

  Ported from S:\Render_Demo\_250_MotionLoom\_250_MotionLoomFrm.pas
  (TDemoMotionLoom).

  Nine actors follow closed rose paths; each actor is driven by the real
  Z.MovementEngine.TMovementEngine through IMovementEngineInterface, and the
  trails are the positions the engine produced, not a formula.  The actor,
  proxy and path helpers live in Common\RenderDemo.Motion.pas.

  One deliberate departure from the source: it wrapped the cadence in
  TCadenceDriver, whose whole job was to defeat TCadencer by re-setting
  OriginTime to now - (sim + dt * 1.1) before every Progress so the cadencer
  would emit exactly FixedDeltaTime.  The same fixed 1/60 step is produced here
  by calling the step callback directly, which is what the source measured in
  the end anyway, and no wall clock is involved, so --auto and the live window
  simulate identically.

  Live parameters: SPEED, ORBIT, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects, RenderDemo.Motion;

type
  TDemoMotionLoom = class(TDemoScene)
  private
    FActors: array of TMotionActor;
    FPaths: array of TV2L;
    FTrails: array of TArray<TVec2>;
    FTrailCount: Integer;
    FSimTime: Double;
    FLiveSpeed, FLiveOrbit, FLiveGlow: Single;
    FBuildOrbit: Single;
    FLastCtxTime: Double;
    FDrawMs: Double;
    { Hub x in page space, re-centred to the live content rect. }
    FLoomCX, FBuildCX: Single;
    procedure BuildActors;
    procedure ResetActors;
    procedure SimulateStep(const DeltaTime: Double);
    procedure DrawGuides(D: TDrawEngine);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMotionLoomScene: TDemoScene;

implementation

const
  AGENT_COUNT = 9;
  SIM_STEPS = 600;
  FIXED_DT = 1.0 / 60.0;
  TRAIL_CAPACITY = SIM_STEPS + 8;
  PATH_SAMPLES = 96;
  { Steps simulated before the first painted frame: two seconds of travel, which
    is what puts the actors in the middle of their paths instead of stacked on
    the first waypoint. }
  WARM_STEPS = 120;

function AgentColor(Index: Integer): TDEColor;
begin
  case Index mod 4 of
    0: Result := C(0.20, 0.80, 0.95, 0.95);
    1: Result := C(1.00, 0.72, 0.25, 0.95);
    2: Result := C(1.00, 0.36, 0.56, 0.95);
    else Result := C(0.44, 0.94, 0.62, 0.95);
  end;
end;

constructor TDemoMotionLoom.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '34_motion_loom';
  Meta.Title := 'Motion Loom';
  Meta.Subtitle := 'Waypoint actors driven by TMovementEngine at a fixed 1/60 step';
  Meta.Description := 'Nine path-following actors leave native movement trails after 336 fixed steps.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'ORBIT', 0.70, 1.30, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoMotionLoom.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Free;
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  inherited Destroy;
end;

procedure TDemoMotionLoom.ResetActors;
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Free;
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FActors := nil;
  FPaths := nil;
  FTrails := nil;
  FTrailCount := 0;
  FSimTime := 0;
end;

procedure TDemoMotionLoom.BuildActors;
var
  I: Integer;
  Path: TV2L;
  Phase, RX, RY: Single;
begin
  if Length(FActors) > 0 then
      Exit;

  SetLength(FActors, AGENT_COUNT);
  SetLength(FPaths, AGENT_COUNT);
  SetLength(FTrails, AGENT_COUNT);
  FTrailCount := 0;
  { ORBIT is baked into the path radii and the hub position depends on the view
    width, so a change to either rebuilds the paths; the values they were built
    at are kept to detect that. }
  FBuildOrbit := FLiveOrbit;
  FBuildCX := FLoomCX;

  for I := 0 to AGENT_COUNT - 1 do
    begin
      Phase := I * 2 * Pi / AGENT_COUNT;
      RX := (248 + (I mod 3) * 34) * FLiveOrbit;
      RY := (168 + (I mod 4) * 18) * FLiveOrbit;
      { One path per actor: TMovementEngine.Start calls RemoveSame on the path it
        is handed, so a shared path would be mutated by the first actor. }
      Path := MakeRosePath(FLoomCX, 510, RX, RY, 2 + (I mod 3), PATH_SAMPLES, Phase);
      FPaths[I] := Path;
      FActors[I] := TMotionActor.Create(Format('A%d', [I + 1]), AgentColor(I));
      FActors[I].StartPath(Path, 420 + I * 16, 140 + I * 11, 0.34);
      SetLength(FTrails[I], TRAIL_CAPACITY);
    end;
end;

procedure TDemoMotionLoom.SimulateStep(const DeltaTime: Double);
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Step(DeltaTime * FLiveSpeed);

  if (FTrailCount < TRAIL_CAPACITY) and (Length(FActors) > 0) then
    begin
      for I := 0 to High(FActors) do
          FTrails[I][FTrailCount] := FActors[I].Position;
      Inc(FTrailCount);
    end;
end;

procedure TDemoMotionLoom.DrawGuides(D: TDrawEngine);
var
  I: Integer;
  Col: TDEColor;
  Pts: TArrayVec2;
begin
  for I := 0 to High(FPaths) do
    begin
      Col := AgentColor(I);
      Col[3] := 0.075;
      Pts := FPaths[I].BuildArray;
      D.DrawArrayLine(Pts, True, Col, 1);
    end;
end;

procedure TDemoMotionLoom.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  I, Loops, Steps: Integer;
  Head, Tail: TVec2;
  Col: TDEColor;
  Delta, Watch: Double;
  Left, Right: Single;
begin
  Watch := PerfMs;
  FLiveSpeed := Ctx.LiveParam[0];
  FLiveOrbit := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];

  { The loom is authored around x = 800 on a 1600 px page.  In the windowed
    build the canvas is narrower (the parameter sidebar takes 320 px), so the
    hub is re-centred on the real content rect; the paths are rebuilt whenever
    that centre moves. }
  FLoomCX := ((62 + (Ctx.Width - 62)) * 0.5);
  if (Length(FActors) = 0) or (Abs(FBuildOrbit - FLiveOrbit) > 0.01) or
    (Abs(FBuildCX - FLoomCX) > 0.5) then
    begin
      ResetActors;
      BuildActors;
      for I := 1 to WARM_STEPS do
          SimulateStep(FIXED_DT);
      FSimTime := WARM_STEPS * FIXED_DT;
      FLastCtxTime := Ctx.Time;
    end;

  DrawHeader(D, Ctx, '34', 'Motion Loom',
    'Waypoint actors driven by TMovementEngine at a fixed 1/60 step');

  R := RectV2(62, 230, Ctx.Width - 62, Ctx.Height - 92);
  D.FillBox(R, C(0.018, 0.028, 0.046, 1.0));
  D.FillEllipse(RectV2(FLoomCX - 370, 250, FLoomCX + 370, 770), C(0.05, 0.18, 0.28, 0.16));
  D.FillEllipse(RectV2(FLoomCX - 210, 360, FLoomCX + 210, 690), C(0.18, 0.12, 0.28, 0.12));
  DrawGrid(D, R, 80, C(0.22, 0.32, 0.42, 0.12));

  DrawGuides(D);

  { Advance by whole 1/60 steps, capped at 30 per frame: a slow frame must not
    teleport the actors, and the cap is what keeps the trail continuous. }
  Delta := Ctx.Time - FLastCtxTime;
  if Delta < 0 then
      Delta := 0;
  FLastCtxTime := Ctx.Time;
  Steps := Round(Delta * 60.0);
  if Steps > 30 then
      Steps := 30;
  for I := 1 to Steps do
      SimulateStep(FIXED_DT);
  if Steps > 0 then
      FSimTime := FSimTime + Steps * FIXED_DT;

  { Trails, oldest to newest, then a faint chord from tail to head so the loop
    structure of each path stays readable. }
  for I := 0 to High(FActors) do
    begin
      Col := AgentColor(I);
      Col[3] := Col[3] * FLiveGlow;
      DrawMotionTrail(D, FTrails[I], FTrailCount, Col, 2.2);
      if FTrailCount > 0 then
        begin
          Tail := FTrails[I][0];
          Head := FTrails[I][FTrailCount - 1];
          D.DrawLine(Tail, Head, C(Col[0], Col[1], Col[2], 0.18), 1);
        end;
    end;

  { Heads and heading vectors. }
  for I := 0 to High(FActors) do
    begin
      Col := AgentColor(I);
      Head := FActors[I].Position;
      D.FillEllipse(Head, 19, C(Col[0], Col[1], Col[2], 0.14 * FLiveGlow));
      D.FillEllipse(Head, 9, C(Col[0], Col[1], Col[2], 0.76 * FLiveGlow));
      D.FillEllipse(Head, 3.4, C(0.95, 0.99, 1.0, 1.0));
      D.DrawLine(Head, Vec2Rotation(Head, 25, FActors[I].RollAngle),
        C(Col[0], Col[1], Col[2], 0.92), 2);
      D.DrawText(FActors[I].Name, 9,
        RectV2(Head[0] + 15, Head[1] - 22, Head[0] + 55, Head[1] - 4),
        C(Col[0], Col[1], Col[2], 0.95), False);
    end;

  { The hub goes over the trails: it is the one thing every path crosses. }
  D.DrawEllipse(Vec2(FLoomCX, 510), 54, C(0.20, 0.80, 0.95, 0.35), 1);
  D.DrawEllipse(Vec2(FLoomCX, 510), 36, C(1.00, 0.72, 0.25, 0.55), 2);
  D.FillEllipse(Vec2(FLoomCX, 510), 5, C(0.95, 0.99, 1.0, 0.9));
  D.DrawText('LOOM HUB', 12, RectV2(FLoomCX + 12, 500, FLoomCX + 130, 518), MutedColor, False);

  { Queue time is measured before the stat text so the number printed on the
    page is this frame, not the previous one. }
  FDrawMs := PerfMs - Watch;

  Loops := 0;
  for I := 0 to High(FActors) do
      Inc(Loops, FActors[I].LoopCount);

  Left := 62;
  Right := Ctx.Width - 62;
  D.DrawLine(Vec2(Left, 742), Vec2(Right, 742), C(0.3, 0.42, 0.52, 0.35), 1);
  D.DrawText(Format('%d AGENTS  /  %d CLOSED WAYPOINT PATHS  /  %.2f s SIMULATED',
    [AGENT_COUNT, AGENT_COUNT, FSimTime]), 12,
    RectV2(Left, 752, Right - 380, 774), AccentColor, False);
  D.DrawText(Format('FIXED STEP 1/60  /  %d STEPS PER PATH  /  %d LOOP EVENTS  /  QUEUE %.2f ms',
    [SIM_STEPS, Loops, FDrawMs]), 13, RectV2(Left, 776, Right - 380, 796), MutedColor, False);
  D.DrawText('TMovementEngine  /  IMovementEngineInterface', 12,
    RectV2(Right - 360, 756, Right, 792), GreenColor, False);

  { Footer notes stay short: the right side of the footer is reserved for the
    frame stamp, and long notes run under it in the narrow windowed canvas. }
  DrawFooter(D, Ctx, Format('LIVE MOTION: speed / orbit / glow  /  %d TRAIL POINTS', [FTrailCount]));
end;

procedure TDemoMotionLoom.Report(const ALog: TStrings);
var
  I, Loops, Steps: Integer;
begin
  Loops := 0;
  Steps := 0;
  for I := 0 to High(FActors) do
    begin
      Inc(Loops, FActors[I].LoopCount);
      Inc(Steps, FActors[I].StepCount);
    end;
  ALog.Add(Format('motionloom: agents=%d trail_points=%d sim_s=%.2f loops=%d step_changes=%d queue_ms=%.2f',
    [AGENT_COUNT, FTrailCount, FSimTime, Loops, Steps, FDrawMs]));
end;

function NewMotionLoomScene: TDemoScene;
begin
  Result := TDemoMotionLoom.Create;
end;

end.
