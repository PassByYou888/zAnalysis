unit _254_CameraRigScene;

{
  Render_Demo 254 - Camera Rig: the scene.

  Ported from S:\Render_Demo\_254_CameraRig\_254_CameraRigFrm.pas
  (TDemoCameraRig).

  A 2200 x 1500 world of blocks and roads is projected straight onto the canvas
  by a camera that rides a nine-point TMovementEngine path.  There is no raster
  viewport: every block is projected to a screen rectangle, clipped against the
  content rect and queued as a fill plus an outline.  Off-screen blocks are
  dropped before they reach the queue, which is what keeps the pass cheap.

  Live parameters: SPEED, ZOOM, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Motion;

type
  TDemoCameraRig = class(TDemoScene)
  private
    FCameraPath: TV2L;
    FCamera: TMotionActor;
    FCamPos: TVec2;
    FLiveSpeed, FLiveZoom, FLiveGlow: Single;
    FLastCtxTime: Double;
    FDrawMs: Double;
    procedure BuildCamera;
    function BlockColor(Index: Integer): TDEColor;
    procedure DrawCity(D: TDrawEngine; const View: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewCameraRigScene: TDemoScene;

implementation

const
  CAMERA_STEPS = 280;
  FIXED_DT = 1.0 / 60.0;
  WORLD_WIDTH = 2200;
  WORLD_HEIGHT = 1500;
  { Steps simulated before the first frame: the camera must not start parked on
    the first waypoint at the world origin. }
  WARM_STEPS = 220;

function TDemoCameraRig.BlockColor(Index: Integer): TDEColor;
begin
  case Index mod 6 of
    0: Result := C(0.10, 0.22, 0.30, 1.0);
    1: Result := C(0.12, 0.18, 0.28, 1.0);
    2: Result := C(0.16, 0.24, 0.30, 1.0);
    3: Result := C(0.23, 0.18, 0.24, 1.0);
    4: Result := C(0.08, 0.26, 0.26, 1.0);
    else Result := C(0.20, 0.16, 0.22, 1.0);
  end;
end;

constructor TDemoCameraRig.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '38_camera_rig';
  Meta.Title := 'Camera Rig';
  Meta.Subtitle := 'A TMovementEngine camera path projected directly onto the canvas';
  Meta.Description := 'A direct world pass with an independent camera and no raster viewport.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'ZOOM', 0.70, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoCameraRig.Destroy;
begin
  FCamera.Free;
  FCameraPath.Free;
  inherited Destroy;
end;

procedure TDemoCameraRig.BuildCamera;
begin
  if FCamera <> nil then
      Exit;

  FCameraPath := TV2L.Create;
  FCameraPath.Add(380, 300);
  FCameraPath.Add(520, 260);
  FCameraPath.Add(760, 340);
  FCameraPath.Add(940, 430);
  FCameraPath.Add(1120, 410);
  FCameraPath.Add(1320, 500);
  FCameraPath.Add(1510, 450);
  FCameraPath.Add(1690, 560);
  FCameraPath.Add(1810, 620);

  FCamera := TMotionActor.Create('CAM', C(0.35, 0.86, 1.0, 0.98));
  FCamera.StartPath(FCameraPath, 300, 0, 1.0);
  FCamera.Engine.Looped := True;
  FCamPos := FCamera.Position;
end;

procedure TDemoCameraRig.DrawCity(D: TDrawEngine; const View: TDERect);
var
  I, J, Idx, H: Integer;
  X, Y, W, Ht: Single;
  Scale, CamX, CamY, ViewW, ViewH: Single;
  Col: TDEColor;
  R: TDERect;
  Pt: TVec2;

  procedure Project(AX, AY: Single; out SX, SY: Single);
  begin
    SX := View[0, 0] + (AX - CamX) * Scale + ViewW * 0.5;
    SY := View[0, 1] + (AY - CamY) * Scale + ViewH * 0.5;
  end;

  { Projects a world rect, clips it to the viewport and reports whether anything
    is left.  The test has to happen on the raw projected edges: rects are plain
    coordinate pairs and are NOT normalized, and the GL backend draws an inverted
    rect as a flipped quad, so a clamped-but-inverted rect would paint outside
    the viewport instead of vanishing. }
  function VisibleRect(X1, Y1, X2, Y2: Single; out OutRect: TDERect): Boolean;
  var
    A, B, Cc, Dd: Single;
  begin
    Project(X1, Y1, A, B);
    Project(X2, Y2, Cc, Dd);
    A := Max(View[0, 0], A);
    B := Max(View[0, 1], B);
    Cc := Min(View[1, 0], Cc);
    Dd := Min(View[1, 1], Dd);
    Result := (Cc > A) and (Dd > B);
    if Result then
        OutRect := RectV2(A, B, Cc, Dd)
    else
        OutRect := RectV2(0, 0, 0, 0);
  end;

begin
  Scale := 1.22 * FLiveZoom;
  CamX := FCamPos[0];
  CamY := FCamPos[1];
  ViewW := View[1, 0] - View[0, 0];
  ViewH := View[1, 1] - View[0, 1];

  D.FillBox(View, C(0.008, 0.014, 0.024, 1.0));

  { City light pools are direct screen-space ellipses. }
  Project(1100, 700, X, Y);
  D.FillEllipse(RectV2(X - 620, Y - 330, X + 620, Y + 330),
    C(0.035, 0.115, 0.180, 0.20));
  D.FillEllipse(RectV2(X - 380, Y - 200, X + 380, Y + 200),
    C(0.080, 0.170, 0.200, 0.14));

  { Roads. }
  for I := 0 to 13 do
    begin
      X := 90 + I * 160;
      if VisibleRect(X, 0, X + 28, WORLD_HEIGHT, R) then
          D.FillBox(R, C(0.040, 0.065, 0.090, 0.95));
    end;
  for I := 0 to 9 do
    begin
      Y := 90 + I * 150;
      if VisibleRect(0, Y, WORLD_WIDTH, Y + 24, R) then
          D.FillBox(R, C(0.040, 0.065, 0.090, 0.95));
    end;

  { Blocks: project, clip, draw.  Every fill of a block - body, window band and
    the amber window strip - is clipped separately, because a block that is off
    screen must not paint a single pixel outside the viewport. }
  for I := 0 to 12 do
    for J := 0 to 8 do
      begin
        X := 118 + I * 160;
        Y := 114 + J * 150;
        Idx := (I * 37 + J * 83) mod 19;
        H := 30 + (Idx mod 4) * 12;
        Col := BlockColor(Idx);
        W := 84 + (Idx mod 3) * 8;
        Ht := 58 + (Idx mod 5) * 9;
        if not VisibleRect(X, Y, X + W, Y + Ht, R) then
            Continue;
        D.FillBox(R, Col);
        D.DrawBox(R, C(0.20, 0.36, 0.44, 0.58), 1);
        if VisibleRect(X + 10, Y + 10, X + W - 10, Y + 10 + H, R) then
            D.FillBox(R, C(Col[0] + 0.04, Col[1] + 0.06, Col[2] + 0.05, 0.95));
        if (Idx mod 4 = 0) and
          VisibleRect(X + 12, Y + Ht - 8, X + W - 12, Y + Ht - 3, R) then
            D.FillBox(R, C(1.0, 0.72, 0.28, 0.50));
        if Idx mod 7 = 0 then
          begin
            Project(X + W * 0.5, Y + Ht * 0.5, R[0, 0], R[0, 1]);
            D.FillEllipse(RectV2(R[0, 0] - 5, R[0, 1] - 5,
              R[0, 0] + 5, R[0, 1] + 5), C(1.0, 0.78, 0.34, 0.75));
          end;
      end;

  { World grid, clipped to the viewport. }
  for I := 0 to 27 do
    begin
      X := I * 80;
      Project(X, 0, R[0, 0], R[0, 1]);
      Project(X, WORLD_HEIGHT, R[1, 0], R[1, 1]);
      D.DrawLine(Vec2(R[0, 0], Max(View[0, 1], R[0, 1])),
        Vec2(R[1, 0], Min(View[1, 1], R[1, 1])),
        C(0.14, 0.26, 0.34, 0.16), 1);
    end;
  for I := 0 to 18 do
    begin
      Y := I * 80;
      Project(0, Y, R[0, 0], R[0, 1]);
      Project(WORLD_WIDTH, Y, R[1, 0], R[1, 1]);
      D.DrawLine(Vec2(Max(View[0, 0], R[0, 0]), R[0, 1]),
        Vec2(Min(View[1, 0], R[1, 0]), R[1, 1]),
        C(0.14, 0.26, 0.34, 0.16), 1);
    end;

  { Camera path waypoints and the camera itself. }
  for I := 0 to FCameraPath.Count - 1 do
    begin
      Pt := FCameraPath[I]^;
      Project(Pt[0], Pt[1], X, Y);
      if (X > View[0, 0]) and (X < View[1, 0]) and
        (Y > View[0, 1]) and (Y < View[1, 1]) then
          D.FillEllipse(RectV2(X - 7, Y - 7, X + 7, Y + 7),
            C(1.0, 0.86, 0.54, 0.8 * FLiveGlow));
    end;
  Project(FCamPos[0], FCamPos[1], X, Y);
  D.DrawEllipse(Vec2(X, Y), 28, C(0.38, 0.94, 1.0, 1.0), 2);
  D.DrawLine(Vec2(X - 44, Y), Vec2(X + 44, Y), C(0.38, 0.94, 1.0, 0.9), 2);
  D.DrawLine(Vec2(X, Y - 44), Vec2(X, Y + 44), C(0.38, 0.94, 1.0, 0.9), 2);
end;

procedure TDemoCameraRig.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Content: TDERect;
  I, Steps: Integer;
  Delta: Double;
  Watch: Double;
  CX, CY: Single;
begin
  Watch := PerfMs;
  FLiveSpeed := Ctx.LiveParam[0];
  FLiveZoom := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];
  BuildCamera;

  if FCamera.StepCount = 0 then
    begin
      { Warm-up so the camera enters the frame already flying along the route. }
      for I := 1 to WARM_STEPS do
          FCamera.Step(FIXED_DT);
      FLastCtxTime := Ctx.Time;
    end;

  Delta := Ctx.Time - FLastCtxTime;
  if Delta < 0 then
      Delta := 0;
  FLastCtxTime := Ctx.Time;
  Steps := Round(Delta * 60.0 * FLiveSpeed);
  if Steps > 30 then
      Steps := 30;
  for I := 1 to Steps do
      FCamera.Step(FIXED_DT);
  FCamPos := FCamera.Position;

  DrawHeader(D, Ctx, '38', 'Camera Rig',
    'A TMovementEngine camera path projected directly onto the canvas');
  Content := RectV2(62, 230, Ctx.Width - 62, Ctx.Height - 92);
  DrawCity(D, Content);

  { Hard screen-space mask around the viewport: nothing leaks into the frame.
    All four sides, because the world pass projects far outside the viewport. }
  D.FillBox(RectV2(0, Content[0, 1], Content[0, 0], Content[1, 1]),
    C(0.006, 0.010, 0.018, 1.0));
  D.FillBox(RectV2(Content[1, 0], Content[0, 1], Ctx.Width, Content[1, 1]),
    C(0.006, 0.010, 0.018, 1.0));
  D.FillBox(RectV2(0, Content[1, 1], Ctx.Width, Ctx.Height),
    C(0.006, 0.010, 0.018, 1.0));
  D.DrawBox(Content, C(0.28, 0.54, 0.66, 0.85), 1);

  FDrawMs := PerfMs - Watch;

  { Camera HUD, top-left inside the viewport. }
  { Camera HUD, top-left inside the viewport.  Both plates are close to opaque:
    at 0.82 alpha the pale city blocks behind them read through the panel and the
    labels looked like they were printed on top of other text. }
  D.FillBox(RectV2(78, 246, 646, 336), C(0.006, 0.012, 0.020, 0.95));
  D.DrawBox(RectV2(78, 246, 646, 336), C(0.24, 0.48, 0.60, 0.75), 1);
  D.DrawText('CAMERA CENTRE', 12, RectV2(96, 254, 262, 270), MutedColor, False);
  D.DrawText(Format('X %.0f   Y %.0f', [FCamPos[0], FCamPos[1]]), 13,
    RectV2(96, 274, 300, 300), AccentColor, False);
  D.DrawText('PATH', 12, RectV2(320, 254, 420, 270), MutedColor, False);
  D.DrawText('LIVE LOOP', 12, RectV2(320, 276, 460, 298), InkColor, False);
  D.DrawText('DIRECT', 12, RectV2(492, 254, 580, 270), MutedColor, False);
  D.DrawText('NO RASTER', 12, RectV2(492, 276, 630, 298), GreenColor, False);
  D.DrawText(Format('%d WAYPOINTS  /  SCALE %.2f', [FCameraPath.Count, 1.22 * FLiveZoom]),
    12, RectV2(96, 308, 620, 328), MutedColor, False);

  { Centre reticle of the viewport. }
  CX := (Content[0, 0] + Content[1, 0]) * 0.5;
  CY := (Content[0, 1] + Content[1, 1]) * 0.5;
  D.DrawEllipse(Vec2(CX, CY), 34, C(0.38, 0.94, 1.0, 0.38), 1);
  D.DrawLine(Vec2(CX, CY - 34), Vec2(CX, CY + 34), C(0.38, 0.94, 1.0, 0.52), 1);
  D.DrawLine(Vec2(CX - 34, CY), Vec2(CX + 34, CY), C(0.38, 0.94, 1.0, 0.52), 1);

  { Top-right engine note gets its own plate: it sits over city blocks.  The plate
    clears the camera HUD by 18 px, so the first glyph is not clipped by the HUD's
    border, and it is near opaque so the blocks underneath cannot modulate it. }
  D.FillBox(RectV2(664, 246, Ctx.Width - 80, 312), C(0.006, 0.012, 0.020, 0.95));
  D.DrawText('TMovementEngine  /  Camera_Centre  /  ScaleCamera 1.22  /  direct canvas',
    12, RectV2(676, 258, Ctx.Width - 88, 280), C(0.82, 0.92, 1.0, 0.92), False);
  D.DrawText(Format('SCENE COORDINATES / DIRECT CANVAS  /  QUEUE %.2f ms', [FDrawMs]), 12,
    RectV2(676, 284, Ctx.Width - 88, 304), C(0.65, 0.78, 0.86, 0.7), False);

  DrawFooter(D, Ctx, 'LIVE CAMERA: speed / zoom / glow');
end;

procedure TDemoCameraRig.Report(const ALog: TStrings);
begin
  ALog.Add(Format('camerarig: waypoints=%d cam=%.0f,%.0f steps=%d zoom=%.2f queue_ms=%.2f',
    [FCameraPath.Count, FCamPos[0], FCamPos[1], FCamera.StepCount,
     FLiveZoom, FDrawMs]));
end;

function NewCameraRigScene: TDemoScene;
begin
  Result := TDemoCameraRig.Create;
end;

end.
