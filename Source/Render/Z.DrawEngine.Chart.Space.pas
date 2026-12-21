{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Space                                                 * }
{ * World space, camera, projection and surface shading for every chart.      * }
{ *                                                                           * }
{ * The chart library paints two kinds of picture with one set of primitives:  * }
{ *   flat        world x/y map straight onto the plot rectangle (2D charts);  * }
{ *   axonometric world x/y map onto the rectangle and world z becomes a fixed * }
{ *               screen offset, the classic presentation look;                * }
{ *   perspective a real camera (eye/target/fov) projects world x/y/z, which    * }
{ *               lets a 3D chart be orbited and zoomed like a scene.          * }
{ * All three live in one TChartSpace record, so a series is written once and  * }
{ * draws in 2D or 3D - the "2D and 3D from the same source" rule.             * }
{ *                                                                           * }
{ * The perspective path is the engine's 3D coordinate system, not a copy of  * }
{ * it: camera frame, view matrix, aspect, near/far test, depth key and the    * }
{ * near-plane clipping of a segment all come from Z.DrawEngine.Coord3D. The   * }
{ * axonometric path stays here because it is a chart presentation convention  * }
{ * (world depth becomes a fixed screen offset, so a far column slides         * }
{ * up-and-right instead of shrinking); an orthographic camera cannot          * }
{ * reproduce that, and pretending it could would change every 3D chart in     * }
{ * the library at once.                                                      * }
{ *                                                                           * }
{ * Conventions used by the whole chart library:                              * }
{ *       world y grows upwards, screen y grows downwards;                    * }
{ *       depth grows away from the viewer;                                   * }
{ *       the painter draws the largest depth first (painter's algorithm);     * }
{ *       every projection returns False when a point is behind the camera.    * }
{ *                                                                           * }
{ * This unit depends only on Chart.Base, so any sub-library (series, window,  * }
{ * script) can build on it without creating a cycle.                          * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Space;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Coord3D,
  Z.DrawEngine.Chart.Base;

const
  { Two world points closer than this are treated as coincident. }
  ChartSpaceEpsilon = 1.0E-9;

{ ---------------------------------------------------------------------------- }
{ World vectors                                                                }
{ ---------------------------------------------------------------------------- }
{ TVec3 comes from Z.Geometry3D (alias of TAffineVector) so the chart shares
  the library's numeric layout. These helpers keep the call sites short and
  document the parameter order once. }

function ChartV3(const X, Y, Z: Double): TVec3; overload;
function ChartV3(const P: TVec2; const Z: Double): TVec3; overload;
function ChartV3Add(const A, B: TVec3): TVec3;
function ChartV3Sub(const A, B: TVec3): TVec3;
function ChartV3Scale(const A: TVec3; const S: Double): TVec3;
function ChartV3Dot(const A, B: TVec3): Double;
function ChartV3Cross(const A, B: TVec3): TVec3;
function ChartV3Length(const A: TVec3): Double;
{ Returns a unit vector; a zero length input yields (0,0,0) so callers can test
  the result instead of dividing by zero. }
function ChartV3Normalize(const A: TVec3): TVec3;
function ChartV3Lerp(const A, B: TVec3; const T: Double): TVec3;
{ Unit normal of the triangle A,B,C, following the counter-clockwise winding
  rule used by the scene painter. Degenerate triangles return (0,0,0). }
function ChartV3Normal(const A, B, C: TVec3): TVec3;

{ ---------------------------------------------------------------------------- }
{ Matrices                                                                     }
{ ---------------------------------------------------------------------------- }
{ Row-major 4x4 matrix applied to column vectors: p' = M * p. The chart keeps
  its own matrix type instead of Z.Geometry3D's TMatrix4 because the geometry
  library documents a row-vector convention; mixing the two silently mirrors
  every projection, so one documented convention is used end to end here. }
type
  TChartMat4 = array [0 .. 3, 0 .. 3] of Double;

function ChartMatIdentity: TChartMat4;
function ChartMatMul(const A, B: TChartMat4): TChartMat4;
function ChartMatTranslate(const V: TVec3): TChartMat4;
function ChartMatScale(const SX, SY, SZ: Double): TChartMat4;
{ View matrix for a right-handed camera looking down its own -Z axis. }
function ChartMatLookAt(const Eye, Target, Up: TVec3): TChartMat4;
{ Applies M to the point P and returns the homogeneous w component in W. }
function ChartMatTransform(const M: TChartMat4; const P: TVec3; out W: Double): TVec3;

{ ---------------------------------------------------------------------------- }
{ Camera                                                                       }
{ ---------------------------------------------------------------------------- }

type
  TChartProjectionMode = (cpmAxonometric, cpmPerspective);

  { Camera description shared by every projected chart. Axonometric charts only
    carry the mode; the screen travel per depth unit lives in TChartSpace. }
  TChartCamera = record
    Mode: TChartProjectionMode;
    Eye: TVec3;
    Target: TVec3;
    Up: TVec3;
    { Vertical field of view in degrees; 45 is a natural chart default. }
    FieldOfView: Double;
    NearPlane: Double;
    FarPlane: Double;
    procedure SetupAxonometric;
    procedure SetupPerspective(const AEye, ATarget, AUp: TVec3;
      const AFieldOfView, ANearPlane, AFarPlane: Double);
    { Places the eye on a sphere around ATarget. Yaw rotates around the world
      Y axis, pitch lifts the eye above the horizon; both are degrees. }
    procedure Orbit(const ATarget: TVec3; const YawDeg, PitchDeg, Radius: Double);
    function ViewMatrix: TChartMat4;
    function Position: TVec3;
    { The same camera expressed in the engine's 3D coordinate system. Chart and
      engine share one projection implementation (Z.DrawEngine.Coord3D); this
      adapter is the single place the two records meet, so a camera adjustment
      made for a chart is read by the same math a general 3D scene uses. }
    function ToCoord3DCamera: TCoord3DCamera;
  end;

{ A ready-to-use three-quarter view: eye above and to the right of the target,
  which is the angle most chart readers expect from a 3D plot. }
function ChartDefaultCamera: TChartCamera;

{ ---------------------------------------------------------------------------- }
{ Projection space                                                             }
{ ---------------------------------------------------------------------------- }

type
  { Maps world coordinates onto a screen rectangle and reports a depth key.
    The same record serves flat, axonometric and perspective charts; only the
    fields that matter for the selected mode are read. }
  TChartSpace = record
    Rect: TRectV2;
    Mode: TChartProjectionMode;
    Camera: TChartCamera;
    { World bounds mapped onto the rectangle for flat and axonometric modes. }
    XMin: Double;
    XMax: Double;
    YMin: Double;
    YMax: Double;
    { Screen travel (positive X = right, positive Y = up on screen) for one
      world depth unit in axonometric mode. }
    DepthX: Double;
    DepthY: Double;

    { Flat projection: world x/y fill the rectangle, depth stays zero. }
    procedure SetupFlat(const ARect: TRectV2; const AXMin, AXMax, AYMin, AYMax: Double);
    { Axonometric projection with an explicit depth offset. }
    procedure SetupAxonometric(const ARect: TRectV2;
      const AXMin, AXMax, AYMin, AYMax, ADepthX, ADepthY: Double);
    { Perspective projection; world bounds are ignored. }
    procedure SetupCamera(const ARect: TRectV2; const ACamera: TChartCamera);
    { Descendants of the base need to know whether depth is meaningful. }
    function IsFlat: Boolean;

    function Width: Double;
    function Height: Double;
    { World units per screen pixel; useful to keep line widths stable. }
    function PixelsPerUnitX: Double;
    function PixelsPerUnitY: Double;

    { Projects a world point. Returns False when the point is behind the near
      plane (perspective) or outside a degenerate rectangle. }
    function Project(const P: TVec3; out S: TVec2; out Depth: Double): Boolean;
    { Convenience wrapper for callers that do not need the depth key. }
    function ProjectPoint(const P: TVec3; out S: TVec2): Boolean;
    { Projects a segment and clips it against the near plane in perspective mode,
      so a line that leaves the camera and comes back still draws its visible
      half instead of vanishing as a whole. Both depths are reported because the
      painter sorts on them. }
    function ProjectSegment(const A, B: TVec3; out SA, SB: TVec2;
      out DepthA, DepthB: Double): Boolean;
    { The perspective view as the engine's viewport. Callers that need more than
      a projected point - pixel scale at a depth, unprojection, clipping - use
      this instead of re-deriving the camera. Only meaningful in perspective
      mode: the camera record carries the axonometric camera's view from -Z, not
      the chart's flat/axonometric mapping, which is a presentation convention
      rather than a camera. }
    function ToCoord3DViewport: TCoord3DViewport;
  end;

{ ---------------------------------------------------------------------------- }
{ Lighting                                                                     }
{ ---------------------------------------------------------------------------- }

type
  { One directional light plus ambient term. Diffuse colours are multiplied by
    Ambient + Diffuse * max(0, dot(normal, direction)). }
  TChartLight = record
    Enabled: Boolean;
    { Unit vector pointing from the surface towards the light. }
    Direction: TVec3;
    Ambient: Double;
    Diffuse: Double;
    procedure SetupDefault;
    procedure Setup(const ADirection: TVec3; const AAmbient, ADiffuse: Double);
  end;

{ Shades Base by its normal against Light. Alpha is preserved. }
function ChartShadeColor(const Base: TDEColor; const Normal: TVec3;
  const Light: TChartLight): TDEColor;

{ Mixes a colour towards FogColor as Depth01 approaches 1. Strength 0 keeps the
  colour untouched, 1 reaches the fog colour at the far end. }
function ChartFogColor(const Base, FogColor: TDEColor; const Depth01,
  Strength: Double): TDEColor;

implementation

{ ---------------------------------------------------------------------------- }
{ World vectors                                                                }
{ ---------------------------------------------------------------------------- }

function ChartV3(const X, Y, Z: Double): TVec3;
begin
  Result[0] := X;
  Result[1] := Y;
  Result[2] := Z;
end;

function ChartV3(const P: TVec2; const Z: Double): TVec3;
begin
  Result[0] := P[0];
  Result[1] := P[1];
  Result[2] := Z;
end;

function ChartV3Add(const A, B: TVec3): TVec3;
begin
  Result[0] := A[0] + B[0];
  Result[1] := A[1] + B[1];
  Result[2] := A[2] + B[2];
end;

function ChartV3Sub(const A, B: TVec3): TVec3;
begin
  Result[0] := A[0] - B[0];
  Result[1] := A[1] - B[1];
  Result[2] := A[2] - B[2];
end;

function ChartV3Scale(const A: TVec3; const S: Double): TVec3;
begin
  Result[0] := A[0] * S;
  Result[1] := A[1] * S;
  Result[2] := A[2] * S;
end;

function ChartV3Dot(const A, B: TVec3): Double;
begin
  Result := A[0] * B[0] + A[1] * B[1] + A[2] * B[2];
end;

function ChartV3Cross(const A, B: TVec3): TVec3;
begin
  Result[0] := A[1] * B[2] - A[2] * B[1];
  Result[1] := A[2] * B[0] - A[0] * B[2];
  Result[2] := A[0] * B[1] - A[1] * B[0];
end;

function ChartV3Length(const A: TVec3): Double;
begin
  Result := Sqrt(A[0] * A[0] + A[1] * A[1] + A[2] * A[2]);
end;

function ChartV3Normalize(const A: TVec3): TVec3;
var
  L: Double;
begin
  L := ChartV3Length(A);
  if L <= ChartSpaceEpsilon then
    Exit(ChartV3(0, 0, 0));
  Result[0] := A[0] / L;
  Result[1] := A[1] / L;
  Result[2] := A[2] / L;
end;

function ChartV3Lerp(const A, B: TVec3; const T: Double): TVec3;
begin
  Result[0] := A[0] + (B[0] - A[0]) * T;
  Result[1] := A[1] + (B[1] - A[1]) * T;
  Result[2] := A[2] + (B[2] - A[2]) * T;
end;

function ChartV3Normal(const A, B, C: TVec3): TVec3;
begin
  Result := ChartV3Normalize(ChartV3Cross(ChartV3Sub(B, A), ChartV3Sub(C, A)));
end;

{ ---------------------------------------------------------------------------- }
{ Matrices                                                                     }
{ ---------------------------------------------------------------------------- }

function ChartMatIdentity: TChartMat4;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result[0, 0] := 1;
  Result[1, 1] := 1;
  Result[2, 2] := 1;
  Result[3, 3] := 1;
end;

function ChartMatMul(const A, B: TChartMat4): TChartMat4;
var
  I, J, K: Integer;
  Sum: Double;
begin
  for I := 0 to 3 do
    for J := 0 to 3 do
    begin
      Sum := 0;
      for K := 0 to 3 do
        Sum := Sum + A[I, K] * B[K, J];
      Result[I, J] := Sum;
    end;
end;

function ChartMatTranslate(const V: TVec3): TChartMat4;
begin
  Result := ChartMatIdentity;
  Result[0, 3] := V[0];
  Result[1, 3] := V[1];
  Result[2, 3] := V[2];
end;

function ChartMatScale(const SX, SY, SZ: Double): TChartMat4;
begin
  Result := ChartMatIdentity;
  Result[0, 0] := SX;
  Result[1, 1] := SY;
  Result[2, 2] := SZ;
end;

function ChartMatLookAt(const Eye, Target, Up: TVec3): TChartMat4;
var
  F, S, U: TVec3;
  D: Double;
begin
  { Forward is the viewing direction; the side vector falls out of the cross
    product with the world up vector. A degenerate up vector is replaced so a
    camera looking straight down never produces a mirrored view. }
  F := ChartV3Normalize(ChartV3Sub(Target, Eye));
  if ChartV3Length(F) <= ChartSpaceEpsilon then
    F := ChartV3(0, 0, -1);
  S := ChartV3Normalize(ChartV3Cross(F, Up));
  if ChartV3Length(S) <= ChartSpaceEpsilon then
  begin
    { Camera looks along the up vector: fall back to the world X axis. }
    S := ChartV3Normalize(ChartV3Cross(F, ChartV3(1, 0, 0)));
  end;
  U := ChartV3Cross(S, F);

  Result := ChartMatIdentity;
  Result[0, 0] := S[0];
  Result[0, 1] := S[1];
  Result[0, 2] := S[2];
  D := -ChartV3Dot(S, Eye);
  Result[0, 3] := D;

  Result[1, 0] := U[0];
  Result[1, 1] := U[1];
  Result[1, 2] := U[2];
  Result[1, 3] := -ChartV3Dot(U, Eye);

  Result[2, 0] := -F[0];
  Result[2, 1] := -F[1];
  Result[2, 2] := -F[2];
  Result[2, 3] := ChartV3Dot(F, Eye);

  Result[3, 0] := 0;
  Result[3, 1] := 0;
  Result[3, 2] := 0;
  Result[3, 3] := 1;
end;

function ChartMatTransform(const M: TChartMat4; const P: TVec3; out W: Double): TVec3;
begin
  Result[0] := M[0, 0] * P[0] + M[0, 1] * P[1] + M[0, 2] * P[2] + M[0, 3];
  Result[1] := M[1, 0] * P[0] + M[1, 1] * P[1] + M[1, 2] * P[2] + M[1, 3];
  Result[2] := M[2, 0] * P[0] + M[2, 1] * P[1] + M[2, 2] * P[2] + M[2, 3];
  W := M[3, 0] * P[0] + M[3, 1] * P[1] + M[3, 2] * P[2] + M[3, 3];
end;

{ ---------------------------------------------------------------------------- }
{ Camera                                                                       }
{ ---------------------------------------------------------------------------- }

procedure TChartCamera.SetupAxonometric;
begin
  Mode := cpmAxonometric;
  Eye := ChartV3(0, 0, 1);
  Target := ChartV3(0, 0, 0);
  Up := ChartV3(0, 1, 0);
  FieldOfView := 45;
  NearPlane := 0.05;
  FarPlane := 100;
end;

procedure TChartCamera.SetupPerspective(const AEye, ATarget, AUp: TVec3;
  const AFieldOfView, ANearPlane, AFarPlane: Double);
begin
  Mode := cpmPerspective;
  Eye := AEye;
  Target := ATarget;
  Up := AUp;
  FieldOfView := AFieldOfView;
  NearPlane := ANearPlane;
  FarPlane := AFarPlane;
end;

procedure TChartCamera.Orbit(const ATarget: TVec3; const YawDeg, PitchDeg,
  Radius: Double);
var
  Yaw, Pitch: Double;
begin
  Yaw := YawDeg * Pi / 180;
  Pitch := PitchDeg * Pi / 180;
  Target := ATarget;
  Up := ChartV3(0, 1, 0);
  Eye := ChartV3(ATarget[0] + Radius * Cos(Pitch) * Sin(Yaw),
    ATarget[1] + Radius * Sin(Pitch),
    ATarget[2] + Radius * Cos(Pitch) * Cos(Yaw));
  if Mode = cpmAxonometric then
    Mode := cpmPerspective;
end;

function TChartCamera.ViewMatrix: TChartMat4;
begin
  Result := ChartMatLookAt(Eye, Target, Up);
end;

function TChartCamera.Position: TVec3;
begin
  Result := Eye;
end;

function TChartCamera.ToCoord3DCamera: TCoord3DCamera;
begin
  { Axonometric is a chart presentation mode, not a camera, and the engine has
    no equivalent: report a screen-aligned perspective camera with the same
    field of view so a caller that only needs the frame (right/up/forward) still
    gets a usable answer. The projection itself stays in TChartSpace.Project. }
  if Mode = cpmAxonometric then
    Result.SetupScreenAligned
  else
    Result.SetupLookAt(Eye, Target, Up, FieldOfView, NearPlane, FarPlane);
end;

function ChartDefaultCamera: TChartCamera;
begin
  Result.SetupAxonometric;
end;

{ ---------------------------------------------------------------------------- }
{ Projection space                                                             }
{ ---------------------------------------------------------------------------- }

procedure TChartSpace.SetupFlat(const ARect: TRectV2;
  const AXMin, AXMax, AYMin, AYMax: Double);
begin
  Rect := ARect;
  Mode := cpmAxonometric;
  Camera.SetupAxonometric;
  XMin := AXMin;
  XMax := AXMax;
  YMin := AYMin;
  YMax := AYMax;
  DepthX := 0;
  DepthY := 0;
end;

procedure TChartSpace.SetupAxonometric(const ARect: TRectV2;
  const AXMin, AXMax, AYMin, AYMax, ADepthX, ADepthY: Double);
begin
  Rect := ARect;
  Mode := cpmAxonometric;
  Camera.SetupAxonometric;
  XMin := AXMin;
  XMax := AXMax;
  YMin := AYMin;
  YMax := AYMax;
  DepthX := ADepthX;
  DepthY := ADepthY;
end;

procedure TChartSpace.SetupCamera(const ARect: TRectV2; const ACamera: TChartCamera);
begin
  Rect := ARect;
  Mode := cpmPerspective;
  Camera := ACamera;
  if Camera.Mode <> cpmPerspective then
    Camera.Mode := cpmPerspective;
end;

function TChartSpace.IsFlat: Boolean;
begin
  Result := (Mode = cpmAxonometric) and (Abs(DepthX) < ChartSpaceEpsilon) and
    (Abs(DepthY) < ChartSpaceEpsilon);
end;

function TChartSpace.Width: Double;
begin
  Result := Rect[1, 0] - Rect[0, 0];
end;

function TChartSpace.Height: Double;
begin
  Result := Rect[1, 1] - Rect[0, 1];
end;

function TChartSpace.PixelsPerUnitX: Double;
begin
  if Abs(XMax - XMin) < ChartSpaceEpsilon then
    Result := 1
  else
    Result := Width / (XMax - XMin);
end;

function TChartSpace.PixelsPerUnitY: Double;
begin
  if Abs(YMax - YMin) < ChartSpaceEpsilon then
    Result := 1
  else
    Result := Height / (YMax - YMin);
end;

function TChartSpace.Project(const P: TVec3; out S: TVec2; out Depth: Double): Boolean;
var
  VP: TCoord3DViewport;
  SP: TVec2;
  D, Sc: Single;
begin
  S[0] := 0;
  S[1] := 0;
  Depth := 0;

  if (Width <= ChartSpaceEpsilon) or (Height <= ChartSpaceEpsilon) then
    Exit(False);

  if Mode = cpmPerspective then
  begin
    { The camera math lives in Z.DrawEngine.Coord3D: view matrix, aspect,
      near/far test and the depth key are one implementation shared with every
      other 3D surface in the library. Chart.Space used to carry a second copy
      of the same equations, which is exactly the kind of duplication that
      drifts: a fix to one side is a silent divergence in the other. }
    VP := ToCoord3DViewport;
    Result := VP.Project(P, SP, D, Sc);
    if Result then
    begin
      S[0] := SP[0];
      S[1] := SP[1];
      Depth := D;
    end;
    Exit;
  end;

  { Flat and axonometric share one mapping; only the depth offset differs. }
  S[0] := Rect[0, 0] + (P[0] - XMin) * PixelsPerUnitX + P[2] * DepthX;
  S[1] := Rect[1, 1] - (P[1] - YMin) * PixelsPerUnitY - P[2] * DepthY;
  Depth := P[2];
  Result := True;
end;

function TChartSpace.ProjectSegment(const A, B: TVec3; out SA, SB: TVec2;
  out DepthA, DepthB: Double): Boolean;
var
  VP: TCoord3DViewport;
  DA, DB: Single;
begin
  SA[0] := 0;
  SA[1] := 0;
  SB[0] := 0;
  SB[1] := 0;
  DepthA := 0;
  DepthB := 0;
  if (Width <= ChartSpaceEpsilon) or (Height <= ChartSpaceEpsilon) then
    Exit(False);

  if Mode = cpmPerspective then
  begin
    VP := ToCoord3DViewport;
    Result := VP.ProjectSegment(A, B, SA, SB, DA, DB);
    DepthA := DA;
    DepthB := DB;
    Exit;
  end;

  { Axonometric is a linear map, so a segment needs no clipping: both ends
    either project or the mapping itself is degenerate. }
  Result := Project(A, SA, DepthA) and Project(B, SB, DepthB);
end;

function TChartSpace.ToCoord3DViewport: TCoord3DViewport;
begin
  Result.Setup(Rect, Camera.ToCoord3DCamera);
end;

function TChartSpace.ProjectPoint(const P: TVec3; out S: TVec2): Boolean;
var
  D: Double;
begin
  Result := Project(P, S, D);
end;

{ ---------------------------------------------------------------------------- }
{ Lighting                                                                     }
{ ---------------------------------------------------------------------------- }

procedure TChartLight.SetupDefault;
begin
  { Light from the upper left front: the direction every textbook 3D bar chart
    uses, because it brightens the top and left faces and leaves the right and
    bottom faces in shade. }
  Enabled := True;
  Direction := ChartV3Normalize(ChartV3(-0.45, 0.80, 0.65));
  Ambient := 0.62;
  Diffuse := 0.38;
end;

procedure TChartLight.Setup(const ADirection: TVec3; const AAmbient, ADiffuse: Double);
begin
  Enabled := True;
  Direction := ChartV3Normalize(ADirection);
  Ambient := AAmbient;
  Diffuse := ADiffuse;
end;

function ChartShadeColor(const Base: TDEColor; const Normal: TVec3;
  const Light: TChartLight): TDEColor;
var
  Lum, Facing: Double;
begin
  if not Light.Enabled then
    Exit(Base);
  Facing := ChartV3Dot(ChartV3Normalize(Normal), Light.Direction);
  if Facing < 0 then
    Facing := 0;
  Lum := Light.Ambient + Light.Diffuse * Facing;
  if Lum > 1 then
    Lum := 1;
  if Lum < 0.05 then
    Lum := 0.05;
  { Multiplying through a black mix keeps the hue and only scales brightness,
    which is what a Lambert term does. }
  Result := ChartColorMix(ChartColor(0, 0, 0, Base[3]), Base, Lum);
  Result[3] := Base[3];
end;

function ChartFogColor(const Base, FogColor: TDEColor; const Depth01,
  Strength: Double): TDEColor;
var
  T: Double;
begin
  if Strength <= 0 then
    Exit(Base);
  T := Depth01 * Strength;
  if T <= 0 then
    Exit(Base);
  if T > 1 then
    T := 1;
  Result := ChartColorMix(Base, ChartColor(FogColor[0], FogColor[1], FogColor[2], Base[3]), T);
end;

end.
