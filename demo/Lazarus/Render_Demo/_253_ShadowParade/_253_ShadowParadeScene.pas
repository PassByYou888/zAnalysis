unit _253_ShadowParadeScene;

{
  Render_Demo 253 - Shadow Parade: the scene.

  Ported from S:\Render_Demo\_253_ShadowParade\_253_ShadowParadeFrm.pas
  (TDemoShadowParade).

  Seven orbs travel seven sine-offset horizontal paths over a warm wall and a
  dark stage.  Every shadow is five concentric ellipses offset by a constant
  light vector - no bitmap, no blur pass, no shadow map.  The orbs themselves
  are layered ellipses as well, so the whole frame is direct vector commands.

  Motion uses the real Z.MovementEngine.TMovementEngine through the shared
  Common\RenderDemo.Motion.pas actor, with the source's TCadenceDriver replaced
  by a direct fixed 1/60 step (see the note in that unit).

  Live parameters: SPEED, WAVE, GLOW.  WAVE is baked into the path geometry, so
  changing it rebuilds the paths and restarts the simulation.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Motion;

type
  TDemoShadowParade = class(TDemoScene)
  private
    FActors: array of TMotionActor;
    FPaths: array of TV2L;
    FSimTime: Double;
    FLiveSpeed, FLiveWave, FLiveGlow: Single;
    FBuildWave: Single;
    { Lane span in page space: the windowed canvas is narrower than 1600 px, so
      the lanes are fitted to the live content rect. }
    FLaneW, FBuildLaneW: Single;
    FLastCtxTime: Double;
    FDrawMs: Double;
    procedure BuildActors;
    procedure ResetActors;
    procedure SimulateStep(const DeltaTime: Double);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewShadowParadeScene: TDemoScene;

implementation

const
  ORB_COUNT = 7;
  SIM_STEPS = 240;
  FIXED_DT = 1.0 / 60.0;
  { All orbs start on the first waypoint, so without a warm-up they would be
    stacked on the left edge of the stage.  Two seconds of travel is the source
    value; the extra stagger per orb (see WARM_STAGGER) makes the first frame
    read as a parade instead of a queue. }
  WARM_STEPS = 120;
  WARM_STAGGER = 22;

function ActorColor(Index: Integer): TDEColor;
begin
  case Index mod 5 of
    0: Result := C(0.24, 0.83, 1.00, 0.95);
    1: Result := C(1.00, 0.74, 0.30, 0.95);
    2: Result := C(1.00, 0.42, 0.60, 0.95);
    3: Result := C(0.48, 0.94, 0.64, 0.95);
    else Result := C(0.78, 0.60, 1.00, 0.95);
  end;
end;

constructor TDemoShadowParade.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '37_shadow_parade';
  Meta.Title := 'Shadow Parade';
  Meta.Subtitle := 'Seven moving orbs with direct soft shadows';
  Meta.Description := 'Shadow and color passes are both direct ellipse commands.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'WAVE', 0.20, 2.00, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoShadowParade.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Free;
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  inherited Destroy;
end;

procedure TDemoShadowParade.ResetActors;
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Free;
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FActors := nil;
  FPaths := nil;
  FSimTime := 0;
end;

procedure TDemoShadowParade.BuildActors;
var
  I, K: Integer;
  Path: TV2L;
  T, X, Y: Single;
begin
  if Length(FActors) > 0 then
      Exit;

  SetLength(FActors, ORB_COUNT);
  SetLength(FPaths, ORB_COUNT);
  FBuildWave := FLiveWave;
  FBuildLaneW := FLaneW;

  for I := 0 to ORB_COUNT - 1 do
    begin
      { 32 hand-placed waypoints: one horizontal lane per orb, sine-offset in
        phase and amplitude.  The lanes are open paths, so the engine walks them
        back and forth rather than looping. }
      Path := TV2L.Create;
      for K := 0 to 31 do
        begin
          T := K / 31;
          X := 220 + T * FLaneW;
          Y := 306 + I * 68 + Sin(T * 2 * Pi + I * 0.7) * 24 * FLiveWave;
          Path.Add(X, Y);
        end;
      FPaths[I] := Path;
      FActors[I] := TMotionActor.Create(Format('P%d', [I + 1]), ActorColor(I));
      FActors[I].StartPath(Path, 55 + I * 34, 70 + I * 6, 0.55);
    end;
end;

procedure TDemoShadowParade.SimulateStep(const DeltaTime: Double);
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Step(DeltaTime * FLiveSpeed);
end;

procedure TDemoShadowParade.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Stage: TDERect;
  I, J, Steps, Loops: Integer;
  Pos, ShadowVector: TVec2;
  Color: TDEColor;
  Y0, Y1, Rad, Right: Single;
  Delta: Double;
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveSpeed := Ctx.LiveParam[0];
  FLiveWave := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];

  { 220 px of left margin, 60 px of right margin: the same relative lane span as
    the 1160 px source, fitted to whatever the canvas is. }
  FLaneW := (Ctx.Width - 62) - 220 - 60;
  if FLaneW < 400 then
      FLaneW := 400;
  if (Length(FActors) = 0) or (Abs(FBuildWave - FLiveWave) > 0.01) or
    (Abs(FBuildLaneW - FLaneW) > 0.5) then
    begin
      ResetActors;
      BuildActors;
      { Staggered warm-up: orb I is advanced further than orb I-1, which spreads
        the seven orbs along the lanes at the first painted frame. }
      for I := 0 to High(FActors) do
        begin
          for J := 1 to WARM_STEPS + I * WARM_STAGGER do
              FActors[I].Step(FIXED_DT);
        end;
      FSimTime := (WARM_STEPS + (ORB_COUNT - 1) * WARM_STAGGER) * FIXED_DT;
      FLastCtxTime := Ctx.Time;
    end;

  DrawHeader(D, Ctx, '37', 'Shadow Parade',
    'Seven moving orbs with direct soft-shadow ellipse layers');

  Right := Ctx.Width - 62;

  { Warm wall with a vertical falloff: twenty flat bands, no gradient primitive. }
  for J := 0 to 19 do
    begin
      Y0 := 230 + J * (578 / 20);
      Y1 := 230 + (J + 1) * (578 / 20) + 1;
      D.FillBox(RectV2(62, Y0, Right, Y1),
        C(0.58 - J * 0.020, 0.50 - J * 0.017, 0.40 - J * 0.014, 1.0));
    end;
  D.FillEllipse(RectV2(350, 245, 1250, 760), C(0.98, 0.78, 0.42, 0.12));
  D.FillEllipse(RectV2(540, 290, 1070, 700), C(1.0, 0.88, 0.62, 0.10));

  { The wall is beige and the floor plate is almost black, so one grid colour
    cannot read on both: a dark grid goes on the wall first, the light one on
    the floor plate below. }
  DrawGrid(D, RectV2(62, 230, Right, 529), 80, C(0.10, 0.09, 0.07, 0.22));

  Stage := RectV2(62, 530, Right, 808);
  D.FillBox(Stage, C(0.16, 0.13, 0.12, 0.92));
  D.DrawLine(Vec2(62, 530), Vec2(Right, 530), C(0.82, 0.68, 0.48, 0.65), 2);
  D.DrawLine(Vec2(62, 710), Vec2(Right, 710), C(0.78, 0.62, 0.42, 0.35), 1);
  DrawGrid(D, Stage, 80, C(0.92, 0.80, 0.60, 0.20));

  { Faint path guides, drawn with the array-line call because the engine has no
    polyline primitive. }
  for I := 0 to High(FPaths) do
    begin
      Color := ActorColor(I);
      Color[3] := 0.16;
      D.DrawArrayLine(FPaths[I].BuildArray, False, Color, 1);
    end;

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

  { Direct soft shadows: five concentric ellipses, the inner ones tighter and
    denser, all offset by the same light vector. }
  ShadowVector := Vec2(36, 46);
  for I := 0 to High(FActors) do
    begin
      Pos := FActors[I].Position;
      for J := 0 to 4 do
        begin
          Rad := 42 + J * 8;
          D.FillEllipse(RectV2(Pos[0] + ShadowVector[0] - Rad,
            Pos[1] + ShadowVector[1] - Rad,
            Pos[0] + ShadowVector[0] + Rad,
            Pos[1] + ShadowVector[1] + Rad),
            C(0.04, 0.025, 0.015, (0.22 - J * 0.035) * FLiveGlow));
        end;
    end;

  { Colored orb pass. }
  for I := 0 to High(FActors) do
    begin
      Pos := FActors[I].Position;
      Color := ActorColor(I);
      D.FillEllipse(Pos, 58, C(Color[0], Color[1], Color[2], 0.08 * FLiveGlow));
      D.FillEllipse(Pos, 43, C(Color[0], Color[1], Color[2], 0.18 * FLiveGlow));
      D.FillEllipse(Pos, 30, C(Color[0], Color[1], Color[2], 0.70));
      D.FillEllipse(Pos, 15, C(0.95, 0.98, 1.0, 0.88));
      D.FillEllipse(Pos, 7, C(1.0, 1.0, 1.0, 1.0));
      D.DrawLine(Vec2(Pos[0] - 34, Pos[1]), Vec2(Pos[0] + 34, Pos[1]),
        C(Color[0], Color[1], Color[2], 0.36), 1);
      D.DrawLine(Vec2(Pos[0], Pos[1] - 34), Vec2(Pos[0], Pos[1] + 34),
        C(Color[0], Color[1], Color[2], 0.36), 1);
      D.DrawText(FActors[I].Name, 12,
        RectV2(Pos[0] - 12, Pos[1] + 26, Pos[0] + 36, Pos[1] + 44),
        C(0.10, 0.08, 0.07, 0.86), False);
    end;

  FDrawMs := PerfMs - Watch;

  Loops := 0;
  for I := 0 to High(FActors) do
      Inc(Loops, FActors[I].LoopCount);

  D.DrawText('SHADOW OFFSET  36 / 46', 12,
    RectV2(72, 732, 390, 750), C(1.0, 0.90, 0.66, 0.98), False);
  D.DrawText(Format('%d ORBS  /  %.2f s SIMULATED  /  %.0f px ORB DIAMETER',
    [ORB_COUNT, FSimTime, 84.0]), 13,
    RectV2(62, 752, 780, 774), C(1.0, 0.88, 0.62, 0.98), False);
  D.DrawText(Format('DIRECT SHADOW LAYERS  /  NO ORB BITMAP  /  %d LOOP EVENTS  /  QUEUE %.2f ms',
    [Loops, FDrawMs]), 12,
    RectV2(62, 776, 880, 796), C(0.96, 0.82, 0.60, 0.92), False);
  D.DrawText('MOTION: TMovementEngine', 12,
    RectV2(Right - 200, 756, Right, 774), C(1.0, 0.88, 0.62, 0.95), False);
  D.DrawText('FIXED 60 Hz STEPS', 12,
    RectV2(Right - 200, 776, Right, 794), C(1.0, 0.88, 0.62, 0.95), False);

  DrawFooter(D, Ctx, 'LIVE SHADOW: speed / wave / glow');
end;

procedure TDemoShadowParade.Report(const ALog: TStrings);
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
  ALog.Add(Format('shadowparade: orbs=%d steps=%d sim_s=%.2f loops=%d queue_ms=%.2f',
    [ORB_COUNT, Steps, FSimTime, Loops, FDrawMs]));
end;

function NewShadowParadeScene: TDemoScene;
begin
  Result := TDemoShadowParade.Create;
end;

end.
