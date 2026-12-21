unit _262_LowVectorLabScene;

{
  Render_Demo 262 - Affine Vector and Matrix Lab: the scene.

  Ported from S:\Render_Demo\_262_LowVectorLab (TDemoLowVectorLab).

  Three panels over Z.Geometry.Low:

    CreateRotationMatrix + VectorTransform on a wire cube
    VectorCrossProduct / VectorDotProduct / VectorNormalize on three arrows
    QuaternionFromAngleAxis + QuaternionSlerp + QuaternionToMatrix on a triad

  Library note (measured, not assumed): the four argument
  QuaternionSlerp(QStart, QEnd, Spin, t) returns NaN for two ordinary
  quaternions - it feeds VectorAngleCosine the *imaginary* parts only, so an
  identity start gives a zero vector and the arc cosine degenerates.  The three
  argument overload computes the full four dimensional dot product and is
  correct (|q| stays 1), so that is the one used here, which is also what the
  Delphi source uses.  Reported as KB D8.

  Live parameters: SPIN (matrix angle), SLERP END, SLERP RATE.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.Geometry.Low, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Lab;

type
  TDemoLowVectorLab = class(TDemoScene)
  private
    FDrawMs: Double;
    FDet, FT, FSpin: Single;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewLowVectorScene: TDemoScene;

implementation

constructor TDemoLowVectorLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'low_vector_lab';
  Meta.Title := 'Affine Vector and Matrix Lab';
  Meta.Subtitle := 'rotation matrices, cross products, quaternion slerp';
  Meta.Description := 'Z.Geometry.Low: VectorTransform, VectorCrossProduct, QuaternionSlerp.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPIN', 0.0, 360.0, 40.0, ' deg');
  SetLiveParamSpec(1, 'SLERP END', 0.0, 360.0, 200.0, ' deg');
  SetLiveParamSpec(2, 'SLERP RATE', 0.10, 1.50, 0.35, '');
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

{ A wire cube whose corners come out of the library transform, not out of a
  local formula, so the panel is really testing VectorTransform. }
procedure DrawWireCube(D: TDrawEngine; const M: Z.Geometry.Low.TMatrix;
  const O: TDEVec; Scale: Single);
const
  CORNERS: array [0 .. 7, 0 .. 2] of Single =
    ((-1, -1, -1), (1, -1, -1), (1, 1, -1), (-1, 1, -1),
     (-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1));
  EDGES: array [0 .. 11, 0 .. 1] of Integer =
    ((0, 1), (1, 2), (2, 3), (3, 0), (4, 5), (5, 6),
     (6, 7), (7, 4), (0, 4), (1, 5), (2, 6), (3, 7));
var
  P: array [0 .. 7] of TDEVec;
  RotY: array [0 .. 7] of Single;
  I: Integer;
  V: TLabVec3;
  Depth: Single;
begin
  for I := 0 to 7 do
    begin
      V := Z.Geometry.Low.VectorTransform(
        LabV(CORNERS[I, 0], CORNERS[I, 1], CORNERS[I, 2]), M);
      { y after the transform drives the depth cue: positive faces bright, the
        far side dim.  No z buffer, but the cube still reads as solid. }
      RotY[I] := V[1];
      P[I] := LabIso(V, O, Scale);
    end;

  for I := 0 to 11 do
    begin
      Depth := (RotY[EDGES[I, 0]] + RotY[EDGES[I, 1]]) * 0.5;
      if Depth < 0 then
          D.DrawLine(P[EDGES[I, 0]], P[EDGES[I, 1]], AccentColor, 2)
      else
          D.DrawLine(P[EDGES[I, 0]], P[EDGES[I, 1]], C(0.40, 0.72, 0.95, 0.60), 1);
    end;
end;

procedure DrawMatrixPanel(D: TDrawEngine; const R: TDERect; Angle: Single;
  out Det: Single);
var
  Arena: TDERect;
  O: TDEVec;
  M: Z.Geometry.Low.TMatrix;
  Axis: TLabVec3;
  S, Tw: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);
  S := Min(Arena[1, 0] - Arena[0, 0], Arena[1, 1] - Arena[0, 1]) * 0.22;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, 'ROTATION MATRIX', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'CreateRotationMatrix(axis, angle)', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { A tilted axis: a pure axis rotation would look like a flat spin in this
    projection and hide what the matrix does. }
  Axis := Z.Geometry.Low.VectorNormalize(LabV(0.45, 1.0, 0.25));
  M := Z.Geometry.Low.CreateRotationMatrix(Axis, Angle);
  Det := Z.Geometry.Low.MatrixDeterminant(M);

  DrawWireCube(D, M, O, S);

  LabArrow(D, O, LabIso(Z.Geometry.Low.VectorTransform(LabV(1, 0, 0), M), O, S * 1.55),
    GreenColor, 2);
  LabArrow(D, O, LabIso(Z.Geometry.Low.VectorTransform(LabV(0, 1, 0), M), O, S * 1.55),
    AmberColor, 2);
  LabArrow(D, O, LabIso(Z.Geometry.Low.VectorTransform(LabV(0, 0, 1), M), O, S * 1.55),
    C(0.62, 0.45, 1.0, 1.0), 2);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('angle = %.1f deg  axis = (%.2f, %.2f, %.2f)',
    [Angle, Axis[0], Axis[1], Axis[2]]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('determinant = %.4f  (volume kept)', [Det]), 11, GreenColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    'green / amber / violet = x / y / z', 11, MutedColor);
end;

procedure DrawCrossPanel(D: TDrawEngine; const R: TDERect; Spin: Single);
var
  Arena: TDERect;
  O: TDEVec;
  A, B, Cv, N: TLabVec3;
  S, Tw, Dot, LenC: Single;
  PA, PB: TDEVec;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5 + 30);
  S := Min(Arena[1, 0] - Arena[0, 0], Arena[1, 1] - Arena[0, 1]) * 0.24;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, 'CROSS PRODUCT', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'VectorCrossProduct(a, b) is orthogonal', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  { The xy angle of a is driven by SPIN, so the cross product visibly changes
    direction and not only length. }
  A := Z.Geometry.Low.VectorScale(Z.Geometry.Low.VectorNormalize(
    LabV(Cos(DegToRad(Spin)), 0.35, Sin(DegToRad(Spin)) * 0.6)), 1.15);
  B := Z.Geometry.Low.VectorScale(Z.Geometry.Low.VectorNormalize(
    LabV(0.25, 1.0, 0.55)), 1.15);

  Cv := Z.Geometry.Low.VectorCrossProduct(A, B);
  N := Z.Geometry.Low.VectorNormalize(Cv);
  Dot := Z.Geometry.Low.VectorDotProduct(A, B);
  LenC := Z.Geometry.Low.VectorLength(Cv);

  PA := LabIso(A, O, S);
  PB := LabIso(B, O, S);
  LabArrow(D, O, PA, GreenColor, 2);
  LabArrow(D, O, PB, AccentColor, 2);
  LabArrow(D, O, LabIso(Cv, O, S), PinkColor, 3);

  TextAt(D, O[0] + 8, O[1] + 10, 40, 'O', 11, MutedColor);
  TextAt(D, PA[0] + 8, PA[1] + 4, 40, 'a', 12, GreenColor);
  TextAt(D, PB[0] + 8, PB[1] + 4, 40, 'b', 12, AccentColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('dot = %.4f   len(a x b) = %.4f', [Dot, LenC]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('a . (a x b) = %.5f', [Z.Geometry.Low.VectorDotProduct(A, Cv)]),
    11, VioletColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    Format('unit a x b = (%.2f, %.2f, %.2f)', [N[0], N[1], N[2]]),
    11, MutedColor);
end;

procedure DrawSlerpPanel(D: TDrawEngine; const R: TDERect; EndAngle, Rate: Single;
  const Ctx: TDemoContext; out T: Single);
var
  Arena: TDERect;
  O: TDEVec;
  Q0, Q1, Q: TQuaternion;
  M: Z.Geometry.Low.TMatrix;
  Axis: TLabVec3;
  S, Tw: Single;
  K: Integer;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5);
  S := Min(Arena[1, 0] - Arena[0, 0], Arena[1, 1] - Arena[0, 1]) * 0.26;
  Tw := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, Tw, 'QUATERNION SLERP', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, Tw,
    'Slerp(q0, q1, t) -> QuaternionToMatrix', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));

  Q0 := Z.Geometry.Low.QuaternionFromAngleAxis(0, LabV(0, 1, 0));
  Axis := Z.Geometry.Low.VectorNormalize(LabV(0.6, 1.0, 0.4));
  Q1 := Z.Geometry.Low.QuaternionFromAngleAxis(EndAngle, Axis);

  { Clock driven: the triad turns continuously, so an unattended capture is
    different every frame instead of being a still. }
  T := Frac(Ctx.Time * Rate);

  { Ghost trail: six intermediate orientations of the x axis. }
  for K := 0 to 6 do
    begin
      Q := Z.Geometry.Low.QuaternionSlerp(Q0, Q1, K / 6);
      M := Z.Geometry.Low.QuaternionToMatrix(Q);
      D.DrawLine(O, LabIso(Z.Geometry.Low.VectorTransform(LabV(1, 0, 0), M),
        O, S * 0.85), C(0.40, 0.52, 0.66, 0.45), 1);
    end;

  Q := Z.Geometry.Low.QuaternionSlerp(Q0, Q1, T);
  M := Z.Geometry.Low.QuaternionToMatrix(Q);

  LabArrow(D, O, LabIso(Z.Geometry.Low.VectorTransform(LabV(1, 0, 0), M), O, S),
    GreenColor, 2);
  LabArrow(D, O, LabIso(Z.Geometry.Low.VectorTransform(LabV(0, 1, 0), M), O, S),
    AmberColor, 2);
  LabArrow(D, O, LabIso(Z.Geometry.Low.VectorTransform(LabV(0, 0, 1), M), O, S),
    C(0.62, 0.45, 1.0, 1.0), 2);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, Tw,
    Format('t = %.3f  (clock * rate, wraps every %.1f s)',
    [T, 1 / Max(0.01, Rate)]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, Tw,
    Format('q1 = %.0f deg about (%.2f, %.2f, %.2f)',
    [EndAngle, Axis[0], Axis[1], Axis[2]]), 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, Tw,
    Format('w = %.3f  mag = %.3f', [Q.RealPart,
    Z.Geometry.Low.QuaternionMagnitude(Q)]), 11, MutedColor);
end;

procedure TDemoLowVectorLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  D.ResetCamera;

  FSpin := Ctx.LiveParam[0];

  DrawHeader(D, Ctx, 'GEOMETRY.LOW  /  03', 'Affine Vector and Matrix Lab',
    'VectorTransform / VectorCrossProduct / QuaternionSlerp');

  DrawMatrixPanel(D, ColumnRect(Ctx, 0), FSpin, FDet);
  DrawCrossPanel(D, ColumnRect(Ctx, 1), FSpin);
  DrawSlerpPanel(D, ColumnRect(Ctx, 2), Ctx.LiveParam[1], Ctx.LiveParam[2], Ctx, FT);

  DrawFooter(D, Ctx, 'LIVE: spin / slerp end / slerp rate');
  FDrawMs := PerfMs - Watch;
end;

procedure TDemoLowVectorLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format
    ('lowvector: spin=%.1f det=%.4f slerp_t=%.3f queue_ms=%.2f',
    [FSpin, FDet, FT, FDrawMs]));
end;

function NewLowVectorScene: TDemoScene;
begin
  Result := TDemoLowVectorLab.Create;
end;

end.
