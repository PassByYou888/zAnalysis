unit _264_Geometry3DMatrixLabScene;

{
  Render_Demo 264 - 3D Matrix Lab: the scene.

  Ported from S:\Render_Demo\_264_Geometry3DMatrixLab (TDemo3DMatrixLab).

  Three panels over Z.Geometry3D:

    CHAIN  M := identity.Turn(a).Pitch(b).Translate(v), applied to a unit box
           and to the three unit axes hung off the translated origin
    LERP   M0.Lerp(M1, t) blends every matrix entry, also the translation, and
           the determinant of the result leaves 1 - the box shrinks
    AABB   TAABB.FromSweep(start, dest, r), widened by two Include(p), then
           PointIn(p) probes from inside and outside

  The identity comes from Z.Geometry.Low.IdentityHmgMatrix, so both units agree
  on what a homogeneous identity is.

  Live parameters: TURN, PITCH, BLEND.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry3D, Z.Geometry2D, Z.Geometry.Low, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Lab;

type
  TDemo3DMatrixLab = class(TDemoScene)
  private
    FDrawMs: Double;
    FDet, FLerpDet, FBlend: Single;
    FProgress: string;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function New3DMatrixScene: TDemoScene;

implementation

constructor TDemo3DMatrixLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'geometry3d_matrix_lab';
  Meta.Title := '3D Matrix Lab';
  Meta.Subtitle := 'chain / lerp / axis aligned box';
  Meta.Description :=
    'Z.Geometry3D: TMatrix4 chain, TMatrix4.Lerp, TAABB.FromSweep and PointIn.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'TURN', 0.0, 180.0, 35.0, ' deg');
  SetLiveParamSpec(1, 'PITCH', -90.0, 90.0, -25.0, ' deg');
  SetLiveParamSpec(2, 'BLEND', 0.0, 1.0, 0.45, '');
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

{ TVector3 is a record in Z.Geometry3D, not the affine vector of
  Z.Geometry.Low, so the TAABB entry points need this shim. }
function V3(X, Y, Z: Single): Z.Geometry3D.TVector3;
begin
  Result := Vector3(X, Y, Z);
end;

function LabIdentity: Z.Geometry3D.TMatrix4;
begin
  Result.Buff := Z.Geometry.Low.IdentityHmgMatrix;
end;

{ A corner index encodes the signs of x, y and z in bits 0, 1 and 2.  An edge
  joins two corners that differ in exactly one bit, which yields 12 edges. }
procedure DrawBox(D: TDrawEngine; const M: Z.Geometry3D.TMatrix4;
  const O: TDEVec; Scale: Single; Color: TDEColor; Width: Single);
var
  C: array [0 .. 7] of TDEVec;
  P: TLabVec3;
  I, K: Integer;
begin
  for I := 0 to 7 do
    begin
      P := LabV((I and 1) * 2 - 1, ((I shr 1) and 1) * 2 - 1,
        ((I shr 2) and 1) * 2 - 1);
      C[I] := LabIso(Z.Geometry.Low.VectorTransform(P, M.Buff), O, Scale);
    end;
  for I := 0 to 7 do
    for K := 0 to 2 do
      if (I and (1 shl K)) = 0 then
          D.DrawLine(C[I], C[I or (1 shl K)], Color, Width);
end;

{ The unit axes are carried through the same matrix as the box, so the arrows
  show where the body axes ended up after the chain.  They are anchored at the
  translated origin, not at the screen centre. }
procedure DrawTriad(D: TDrawEngine; const M: Z.Geometry3D.TMatrix4;
  const Anchor: TDEVec; Scale: Single);
var
  Q: TDEVec;
begin
  Q := LabIso(Z.Geometry.Low.VectorTransform(LabV(1, 0, 0), M.Buff),
    Vec2(0, 0), Scale);
  LabArrow(D, Anchor, Vec2(Anchor[0] + Q[0], Anchor[1] + Q[1]), GreenColor, 2);

  Q := LabIso(Z.Geometry.Low.VectorTransform(LabV(0, 1, 0), M.Buff),
    Vec2(0, 0), Scale);
  LabArrow(D, Anchor, Vec2(Anchor[0] + Q[0], Anchor[1] + Q[1]), AmberColor, 2);

  Q := LabIso(Z.Geometry.Low.VectorTransform(LabV(0, 0, 1), M.Buff),
    Vec2(0, 0), Scale);
  LabArrow(D, Anchor, Vec2(Anchor[0] + Q[0], Anchor[1] + Q[1]),
    C(0.62, 0.45, 1.0, 1.0), 2);
end;

procedure DrawChainPanel(D: TDrawEngine; const R: TDERect; Turn, Pitch: Single;
  out Det: Single);
var
  Arena: TDERect;
  O, Anchor: TDEVec;
  M: Z.Geometry3D.TMatrix4;
  S, Tw: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5,
    (Arena[0, 1] + Arena[1, 1]) * 0.5 + 14);
  S := 62;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, 'TRANSFORM CHAIN', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'identity.Turn(a).Pitch(b).Translate(v)', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { One chained expression: turn first, then pitch, then the translation.  The
    order is visible in the anchor: translation is applied last, so the box
    orbits the origin instead of turning in place. }
  M := LabIdentity;
  M := M.Turn(Turn);
  M := M.Pitch(Pitch);
  M := M.Translate(LabV(0.45, 0.20, -0.30));

  DrawBox(D, M, O, S, C(0.40, 0.72, 0.95, 0.55), 1);
  Anchor := LabIso(LabV(M.Buff[3, 0], M.Buff[3, 1], M.Buff[3, 2]), O, S);
  DrawTriad(D, M, Anchor, S * 1.25);

  Det := M.Determinant;
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('turn = %.1f deg   pitch = %.1f deg', [Turn, Pitch]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('det = %.4f   origin = (%.2f, %.2f, %.2f)',
    [Det, M.Buff[3, 0], M.Buff[3, 1], M.Buff[3, 2]]), 11, GreenColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'rotation keeps det at 1: volume is fixed', 11, MutedColor);
end;

procedure DrawLerpPanel(D: TDrawEngine; const R: TDERect; Blend: Single;
  out Det: Single);
var
  Arena: TDERect;
  O: TDEVec;
  M0, M1, M: Z.Geometry3D.TMatrix4;
  S, Tw: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5,
    (Arena[0, 1] + Arena[1, 1]) * 0.5 + 14);
  S := 56;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, 'MATRIX LERP', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'M0.Lerp(M1, t) blends entries, not angles', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  M0 := LabIdentity;
  M0 := M0.Translate(LabV(-0.80, 0.0, 0.30));
  M1 := LabIdentity;
  M1 := M1.Turn(70);
  M1 := M1.Translate(LabV(0.80, 0.25, -0.30));

  { Ghosts at both ends, live box in the middle: the drift of the shape is the
    point of the panel. }
  DrawBox(D, M0, O, S, C(0.35, 0.42, 0.52, 0.55), 1);
  DrawBox(D, M1, O, S, C(0.35, 0.42, 0.52, 0.55), 1);

  M := M0.Lerp(M1, Blend);
  DrawBox(D, M, O, S, C(0.40, 0.72, 0.95, 0.95), 2);

  Det := M.Determinant;
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('t = %.2f   det = %.4f', [Blend, Det]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('origin = (%.2f, %.2f, %.2f)',
    [M.Buff[3, 0], M.Buff[3, 1], M.Buff[3, 2]]), 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'lerp is not a rotation, the box shrinks', 11, MutedColor);
end;

procedure DrawAabbPanel(D: TDrawEngine; const R: TDERect; out Flag: string);
var
  Arena: TDERect;
  O: TDEVec;
  Box: Z.Geometry3D.TAABB;
  Corners: array [0 .. 7] of TDEVec;
  P: TLabVec3;
  Pin, Pout: Z.Geometry3D.TVector3;
  InsideA, InsideB: Boolean;
  S, Tw: Single;
  I, K: Integer;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5,
    (Arena[0, 1] + Arena[1, 1]) * 0.5 + 14);
  S := 74;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, 'AXIS ALIGNED BOX', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'FromSweep(s, e, r) then Include / PointIn', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { The box starts as the swept volume of a sphere moving along a segment and is
    then widened by two explicit points, so both entry points are exercised. }
  Box.FromSweep(V3(-0.70, -0.45, 0.15), V3(0.55, 0.35, -0.35), 0.30);
  Box.Include(V3(0.85, -0.10, 0.40));
  Box.Include(V3(-0.55, 0.65, -0.25));

  for I := 0 to 7 do
    begin
      P := LabV(0, 0, 0);
      if (I and 1) = 0 then
          P[0] := Box.Min[0]
      else
          P[0] := Box.Max[0];
      if (I and 2) = 0 then
          P[1] := Box.Min[1]
      else
          P[1] := Box.Max[1];
      if (I and 4) = 0 then
          P[2] := Box.Min[2]
      else
          P[2] := Box.Max[2];
      Corners[I] := LabIso(P, O, S);
    end;
  for I := 0 to 7 do
    for K := 0 to 2 do
      if (I and (1 shl K)) = 0 then
          D.DrawLine(Corners[I], Corners[I or (1 shl K)],
            C(0.40, 0.72, 0.95, 0.75), 1);

  { Two probe points: the centre must be inside, a corner pushed out must not. }
  Pin := V3((Box.Min[0] + Box.Max[0]) * 0.5, (Box.Min[1] + Box.Max[1]) * 0.5,
    (Box.Min[2] + Box.Max[2]) * 0.5);
  Pout := V3(Box.Min[0] - 0.35, Box.Max[1] + 0.35, Box.Max[2] + 0.35);
  InsideA := Box.PointIn(Pin);
  InsideB := Box.PointIn(Pout);

  D.FillEllipse(LabIso(LabV(Pin.Buff[0], Pin.Buff[1], Pin.Buff[2]), O, S), 6,
    C(0.30, 0.90, 0.55, 1));
  D.FillEllipse(LabIso(LabV(Pout.Buff[0], Pout.Buff[1], Pout.Buff[2]), O, S), 6,
    C(0.90, 0.40, 0.35, 1));

  Flag := LabBool(InsideA) + ' / ' + LabBool(InsideB);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('min = (%.2f, %.2f, %.2f)', [Box.Min[0], Box.Min[1], Box.Min[2]]),
    11, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('max = (%.2f, %.2f, %.2f)', [Box.Max[0], Box.Max[1], Box.Max[2]]),
    11, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'centre ' + LabBool(InsideA) + '   outside ' + LabBool(InsideB),
    11, MutedColor);
end;

procedure TDemo3DMatrixLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
  A, B: Single;
  FlagC: string;
begin
  Watch := PerfMs;
  D.ResetCamera;

  FBlend := Ctx.LiveParam[2];

  DrawHeader(D, Ctx, 'GEOMETRY3D  /  05', '3D Matrix Lab',
    'chain / lerp / axis aligned box');

  DrawChainPanel(D, ColumnRect(Ctx, 0), Ctx.LiveParam[0], Ctx.LiveParam[1], A);
  DrawLerpPanel(D, ColumnRect(Ctx, 1), FBlend, B);
  DrawAabbPanel(D, ColumnRect(Ctx, 2), FlagC);

  FDet := A;
  FLerpDet := B;
  FProgress := FlagC;

  DrawFooter(D, Ctx, 'LIVE: turn / pitch / blend   /   SOURCE: Z.Geometry3D');
  FDrawMs := PerfMs - Watch;
end;

procedure TDemo3DMatrixLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format
    ('g3dmatrix: det=%.4f lerp_det=%.4f blend=%.2f aabb=%s queue_ms=%.2f',
    [FDet, FLerpDet, FBlend, FProgress, FDrawMs]));
end;

function New3DMatrixScene: TDemoScene;
begin
  Result := TDemo3DMatrixLab.Create;
end;

end.
