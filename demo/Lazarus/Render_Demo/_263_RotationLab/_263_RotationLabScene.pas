unit _263_RotationLabScene;

{
  Render_Demo 263 - Rotation Lab: the scene.

  Ported from S:\Render_Demo\_263_RotationLab (TDemoRotationLab).

  Three panels, one axis each.  Every panel starts from the same body frame,
  Uv = (0, 1, 0) and Dv = (0, 0, 1), then calls exactly one of

    Z.Geometry.Rotation.SetPitch(Uv, Dv, angle)
    Z.Geometry.Rotation.SetTurn (Uv, Dv, angle)
    Z.Geometry.Rotation.SetRoll (Uv, Dv, angle)

  and reads all three angles back with ComputePitch / ComputeTurn / ComputeRoll.
  The two axes the panel did not touch must read 0.00, which is the point of the
  demo: the three setters are independent, not incremental.

  Camera note (measured): the body frame has Uv on world +y and Dv on world +z,
  so Dv points straight out of an x/y screen.  A planform drawn with a plain
  orthographic x/y camera therefore collapses to a line - the first version of
  this port did exactly that and the roll panel showed a sliver.  The camera is
  now a fixed three quarter view, VIEW_DIR below, so all three rotations change
  the silhouette in a way a person can read.

  Live parameters: PITCH, TURN, ROLL.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.Geometry.Low, Z.Geometry.Rotation, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Lab;

type
  TDemoRotationLab = class(TDemoScene)
  private
    FDrawMs: Double;
    FPitch, FTurn, FRoll, FUnit, FResid: Single;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewRotationScene: TDemoScene;

implementation

{ Top view of a jet: x = right wing, y = nose.  Seventeen points so the outline
  has real wing roots and tail surfaces instead of a triangle. }
const
  AIRFRAME: array [0 .. 16, 0 .. 1] of Single =
    ((0.00, 0.90), (0.07, 0.62), (0.11, 0.30), (0.62, 0.08),
     (0.62, -0.08), (0.13, 0.00), (0.10, -0.40), (0.36, -0.50),
     (0.36, -0.62), (0.00, -0.54), (-0.36, -0.62), (-0.36, -0.50),
     (-0.10, -0.40), (-0.13, 0.00), (-0.62, -0.08), (-0.62, 0.08),
     (-0.11, 0.30));

  AXIS_NAME: array [0 .. 2] of string = ('PITCH', 'TURN', 'ROLL');
  AXIS_CALL: array [0 .. 2] of string =
    ('SetPitch(Uv, Dv, -90 .. 90)', 'SetTurn(Uv, Dv, -180 .. 180)',
     'SetRoll(Uv, Dv, -90 .. 90)');

  { Direction from the model origin towards the camera: front, above and to the
    right, so the nose is foreshortened but never edge on. }
  VIEW_DIR: array [0 .. 2] of Single = (0.30, 0.80, 0.52);

constructor TDemoRotationLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'rotation_lab';
  Meta.Title := 'Rotation Lab';
  Meta.Subtitle := 'SetPitch / SetTurn / SetRoll on one body frame';
  Meta.Description :=
    'Z.Geometry.Rotation: three setters, three readbacks, untouched axes stay zero.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'PITCH', -90.0, 90.0, 28.0, ' deg');
  SetLiveParamSpec(1, 'TURN', -180.0, 180.0, 52.0, ' deg');
  SetLiveParamSpec(2, 'ROLL', -90.0, 90.0, -35.0, ' deg');
end;

function ColumnRect(const Ctx: TDemoContext; Index: Integer): TDERect;
var
  W, CW, X: Single;
begin
  W := Ctx.Width - 62;
  CW := (W - 62 - 32) / 3;
  X := 62 + Index * (CW + 16);
  Result := RectV2(X, 222, X + CW, Ctx.Height - 92);
end;

{ Fixed orthographic three quarter camera.  World up stays the reference for the
  screen axes, so the horizon line keeps its meaning at every attitude. }
procedure CamAxes(out CamRight, CamUp: TLabVec3);
var
  View: TLabVec3;
begin
  View := Z.Geometry.Low.VectorNormalize(
    LabV(VIEW_DIR[0], VIEW_DIR[1], VIEW_DIR[2]));
  CamRight := Z.Geometry.Low.VectorNormalize(
    Z.Geometry.Low.VectorCrossProduct(LabV(0, 1, 0), View));
  CamUp := Z.Geometry.Low.VectorCrossProduct(View, CamRight);
end;

function CamPt(const W: TLabVec3; const O: TDEVec; Scale: Single): TDEVec;
var
  CamRight, CamUp: TLabVec3;
begin
  CamAxes(CamRight, CamUp);
  Result := Vec2(O[0] + Z.Geometry.Low.VectorDotProduct(W, CamRight) * Scale,
    O[1] - Z.Geometry.Low.VectorDotProduct(W, CamUp) * Scale);
end;

{ Body plane point: Px along the right wing, Py along the nose.  Both axes come
  from the rotated frame, so the caller only ever passes flat numbers. }
function BodyPt(Px, Py: Single; const Up, Nose: TLabVec3;
  const O: TDEVec; Scale: Single): TDEVec;
var
  Wing, W: TLabVec3;
begin
  Wing := Z.Geometry.Low.VectorCrossProduct(Nose, Up);
  W := Z.Geometry.Low.VectorAdd(
    Z.Geometry.Low.VectorScale(Wing, Px),
    Z.Geometry.Low.VectorScale(Nose, Py));
  Result := CamPt(W, O, Scale);
end;

procedure DrawRing(D: TDrawEngine; const O: TDEVec; Scale, Radius: Single;
  Color: TDEColor);
var
  Path: TArrayVec2;
  I: Integer;
  Ang: Single;
begin
  SetLength(Path, 37);
  for I := 0 to 36 do
    begin
      Ang := I / 36 * 2 * Pi;
      Path[I] := CamPt(LabV(Cos(Ang) * Radius, Sin(Ang) * Radius, 0), O, Scale);
    end;
  D.DrawArrayLine(Path, False, Color, 1);
end;

procedure DrawHorizon(D: TDrawEngine; const O: TDEVec; Scale: Single);
var
  I: Integer;
  X: Single;
begin
  { Dashed world horizon: y = 0 in world space, so it always sits on the eye
    line and the body attitude is judged against it. }
  for I := 0 to 11 do
    begin
      X := -1.70 + I * 0.29;
      D.DrawLine(CamPt(LabV(X, 0, 0), O, Scale),
        CamPt(LabV(X + 0.15, 0, 0), O, Scale), AmberColor, 2);
    end;
end;

{ Small attitude indicator: the horizon bar tilts with roll and slides with
  pitch, the amber aircraft symbol is fixed.  radius 34 in panel pixels. }
procedure DrawDial(D: TDrawEngine; const Pt: TDEVec; Pitch, Roll: Single);
var
  Ang, Dx, Dy, Off: Single;
begin
  D.FillEllipse(Pt, 34, C(0.055, 0.075, 0.105, 1));
  D.DrawEllipse(Pt, 34, C(0.22, 0.32, 0.44, 0.9), 1);

  Ang := DegToRad(-Roll);
  Dx := Cos(Ang);
  Dy := Sin(Ang);
  Off := Pitch * 0.42;
  if Off > 20 then
      Off := 20
  else if Off < -20 then
      Off := -20;

  D.DrawLine(Vec2(Pt[0] - 26 * Dx, Pt[1] - 26 * Dy + Off),
    Vec2(Pt[0] + 26 * Dx, Pt[1] + 26 * Dy + Off), GreenColor, 2);

  D.DrawLine(Vec2(Pt[0] - 15, Pt[1]), Vec2(Pt[0] + 15, Pt[1]), AmberColor, 2);
  D.FillEllipse(Vec2(Pt[0], Pt[1]), 2.5, AmberColor);
end;

procedure DrawPanel(D: TDrawEngine; const R: TDERect; Axis: Integer;
  Angle: Single; out P, T, Rl, UnitLen, Resid: Single);
var
  Arena: TDERect;
  O, DialC: TDEVec;
  Up, Nose: TLabVec3;
  Path: TArrayVec2;
  S, Tw: Single;
  I: Integer;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5,
    (Arena[0, 1] + Arena[1, 1]) * 0.5 - 6);
  S := Min(Arena[1, 0] - Arena[0, 0], Arena[1, 1] - Arena[0, 1]) * 0.30;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, AXIS_NAME[Axis], 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw, AXIS_CALL[Axis], 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { The reference frame every panel starts from, then one setter. }
  Up := LabV(0, 1, 0);
  Nose := LabV(0, 0, 1);
  case Axis of
    0: Z.Geometry.Rotation.SetPitch(Up, Nose, Angle);
    1: Z.Geometry.Rotation.SetTurn(Up, Nose, Angle);
    2: Z.Geometry.Rotation.SetRoll(Up, Nose, Angle);
  end;

  P := Z.Geometry.Rotation.ComputePitch(Up, Nose);
  T := Z.Geometry.Rotation.ComputeTurn(Up, Nose);
  Rl := Z.Geometry.Rotation.ComputeRoll(Up, Nose);
  UnitLen := Z.Geometry.Low.VectorLength(Up);

  { The two axes this panel must not have moved, summed so the text can carry a
    measured number instead of a claim. }
  Resid := 0;
  if Axis <> 0 then
      Resid := Resid + Abs(P);
  if Axis <> 1 then
      Resid := Resid + Abs(T);
  if Axis <> 2 then
      Resid := Resid + Abs(Rl);

  DrawRing(D, O, S, 1.45, C(0.20, 0.30, 0.42, 0.9));
  DrawHorizon(D, O, S);

  SetLength(Path, 17);
  for I := 0 to 16 do
    Path[I] := BodyPt(AIRFRAME[I, 0], AIRFRAME[I, 1], Up, Nose, O, S);
  D.FillPolygon(Path, C(0.16, 0.55, 0.78, 0.22));
  D.DrawArrayLine(Path, True, AccentColor, 2);

  LabArrow(D, O, CamPt(Z.Geometry.Low.VectorScale(Nose, 1.30), O, S),
    GreenColor, 2);
  LabArrow(D, O, CamPt(Z.Geometry.Low.VectorScale(Up, 1.30), O, S),
    AmberColor, 2);

  DialC := Vec2(Arena[1, 0] - 56, Arena[1, 1] - 56);
  DrawDial(D, DialC, P, Rl);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('%s = %.1f deg', [AXIS_NAME[Axis], Angle]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('readback p=%.1f t=%.1f r=%.1f', [P, T, Rl]), 11, GreenColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    Format('other axes residual %.4f   unit = %.4f', [Resid, UnitLen]),
    11, MutedColor);
end;

procedure TDemoRotationLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
  P1, T1, R1, U1, X1, P2, T2, R2, U2, X2, P3, T3, R3: Single;
begin
  Watch := PerfMs;
  D.ResetCamera;

  FPitch := Ctx.LiveParam[0];
  FTurn := Ctx.LiveParam[1];
  FRoll := Ctx.LiveParam[2];

  DrawHeader(D, Ctx, 'GEOMETRY.ROTATION  /  04', 'Rotation Lab',
    'SetPitch / SetTurn / SetRoll on one body frame');

  DrawPanel(D, ColumnRect(Ctx, 0), 0, FPitch, P1, T1, R1, U1, X1);
  DrawPanel(D, ColumnRect(Ctx, 1), 1, FTurn, P2, T2, R2, U2, X2);
  DrawPanel(D, ColumnRect(Ctx, 2), 2, FRoll, P3, T3, R3, FUnit, FResid);

  DrawFooter(D, Ctx, 'LIVE: pitch / turn / roll');
  FDrawMs := PerfMs - Watch;
end;

procedure TDemoRotationLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format
    ('rotation: pitch=%.2f turn=%.2f roll=%.2f unit=%.4f resid=%.4f queue_ms=%.2f',
    [FPitch, FTurn, FRoll, FUnit, FResid, FDrawMs]));
end;

function NewRotationScene: TDemoScene;
begin
  Result := TDemoRotationLab.Create;
end;

end.
