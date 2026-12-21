{ ****************************************************************************** }
{ * Z.DrawEngine.Coord3D                                                       * }
{ *                                                                            * }
{ * A software 3D coordinate system that paints through the 2D Z.DrawEngine.    * }
{ * Every call ends up as a normal 2D draw command (line, polygon, ellipse,     * }
{ * text, picture), so a scene can mix 3D geometry with the existing 2D chrome  * }
{ * on one surface, with one camera, one depth sort and no GPU state.           * }
{ *                                                                            * }
{ * Coordinate model (this is the contract every routine below follows):        * }
{ *     +X  right                                                              * }
{ *     +Y  up                                                                 * }
{ *     -Z  forward, i.e. away from the viewer                                 * }
{ * A point with a negative z is farther away and therefore smaller on screen.  * }
{ * The default camera sits at the origin and looks along -Z, so world space    * }
{ * and view space are the same thing until the caller moves the camera.        * }
{ *                                                                            * }
{ * Three layers, each usable on its own:                                      * }
{ *     TCoord3DCamera    eye / target / up / fov, plus an orbit helper.        * }
{ *     TCoord3DViewport  camera plus a screen rectangle; turns one 3D point    * }
{ *                       into one 2D point, a depth and a pixel-per-unit       * }
{ *                       scale. This is the "convert to 2D coordinates" part. * }
{ *     TCoord3DScene     a depth sorted primitive list that flushes itself     * }
{ *                       into a TDrawEngine in painter order (far to near).    * }
{ *                                                                            * }
{ * Sizes: positions and radii are world units; line widths and text sizes are  * }
{ * pixels measured at PixelRefDepth, so a scene keeps readable strokes while    * }
{ * still foreshortening with distance.                                        * }
{ *                                                                            * }
{ * Documented limits (kept honest instead of hidden):                          * }
{ *   - A primitive with any vertex behind the near plane is culled; only line  * }
{ *     segments are clipped against the near plane.                           * }
{ *   - TDrawEngine can only place a rotated rectangle, so a projected picture  * }
{ *     quad is fitted with a rotated rectangle of the average edge lengths.    * }
{ *     Small quads look exact, a strongly foreshortened quad is approximate.   * }
{ *   - Depth sorting is per primitive, not per pixel: interpenetrating faces   * }
{ *     of one convex body are fine, two crossing bodies may pop.              * }
{ ****************************************************************************** }
unit Z.DrawEngine.Coord3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.MemoryRaster, Z.DrawEngine;

const
  { Anything closer to the eye plane than this is treated as behind it. }
  Coord3DNearEpsilon = 0.0001;
  { A screen rectangle narrower than this cannot define a projection. }
  Coord3DRectEpsilon = 0.5;
  { One primitive never carries more vertices than this; longer polylines are
    added as several segments, which also keeps the record a plain value type.
    The cap is one above the usable 8 so a polygon clipped against the viewport
    rectangle can gain up to four corner points without overflowing. }
  Coord3DMaxVertex = 16;
  Coord3DMaxPolyVertex = 8;

type
  TCoord3DProjection = (c3pPerspective, c3pOrthographic);
  TCoord3DPrimKind = (c3kPoint, c3kSegment, c3kPolyline, c3kFace, c3kPicture, c3kText);

  { Row major 4x4 matrix applied to column vectors: p' = M * p. The same
    convention Z.DrawEngine.Chart.Space documents, so the two projections can
    be read side by side without a mirrored result. }
  TCoord3DMatrix = array [0 .. 3, 0 .. 3] of Single;

{ ---------------------------------------------------------------------------- }
{ Vector / colour helpers                                                      }
{ ---------------------------------------------------------------------------- }
{ TVec3 is Z.Geometry3D's alias of TAffineVector. The helpers below are local
  and deliberately trivial: the same pattern Chart.Space already uses, and it
  keeps one numeric type and one call order for both compilers. }

function C3D(const X, Y, Z: Single): TVec3; overload;
function C3D(const V: TVec2; const Z: Single): TVec3; overload;
function C3DZero: TVec3;
function C3DAdd(const A, B: TVec3): TVec3;
function C3DSub(const A, B: TVec3): TVec3;
function C3DScale(const A: TVec3; const S: Single): TVec3;
function C3DDot(const A, B: TVec3): Single;
function C3DCross(const A, B: TVec3): TVec3;
function C3DLength(const A: TVec3): Single;
{ Zero length input returns (0,0,0) so a caller can test the result instead of
  dividing by zero. }
function C3DNormalize(const A: TVec3): TVec3;
function C3DLerp(const A, B: TVec3; const T: Single): TVec3;
{ Unit normal of the triangle A,B,C; degenerate triangles return (0,0,0). }
function C3DNormal(const A, B, C: TVec3): TVec3;

function C3DColor(const R, G, B, A: Single): TDEColor;
function C3DAlpha(const C: TDEColor; const A: Single): TDEColor;
function C3DMix(const A, B: TDEColor; const T: Single): TDEColor;
function C3DClampF(const V, L, H: Single): Single;

{ ---------------------------------------------------------------------------- }
{ Matrices                                                                     }
{ ---------------------------------------------------------------------------- }

function C3DMatIdentity: TCoord3DMatrix;
function C3DMatMul(const A, B: TCoord3DMatrix): TCoord3DMatrix;
function C3DMatTranslate(const V: TVec3): TCoord3DMatrix;
function C3DMatScale(const SX, SY, SZ: Single): TCoord3DMatrix;
{ Right handed view matrix for a camera that looks down its own -Z axis. }
function C3DMatLookAt(const Eye, Target, Up: TVec3): TCoord3DMatrix;
{ Applies M to P and reports the homogeneous w component. }
function C3DMatApply(const M: TCoord3DMatrix; const P: TVec3; out W: Single): TVec3;

{ ---------------------------------------------------------------------------- }
{ Camera                                                                       }
{ ---------------------------------------------------------------------------- }

type
  TCoord3DCamera = record
    Projection: TCoord3DProjection;
    Position: TVec3;
    Target: TVec3;
    Up: TVec3;
    { Vertical field of view in degrees; 45 is the natural default. }
    FieldOfView: Single;
    NearPlane: Single;
    FarPlane: Single;
    { Pixels per world unit for the orthographic mode. }
    OrthoScale: Single;

    { Eye at the origin looking along -Z: world space equals view space and a
      negative z is farther away. }
    procedure SetupScreenAligned;
    procedure SetupLookAt(const APosition, ATarget, AUp: TVec3;
      const AFieldOfView, ANearPlane, AFarPlane: Single);
    procedure SetupOrthographic(const APosition, ATarget, AUp: TVec3;
      const AOrthoScale: Single);
    { Eye placed on a sphere around ATarget. Yaw turns around world Y, pitch
      lifts the eye above the horizon, both in degrees. }
    procedure SetupOrbit(const ATarget: TVec3; const YawDeg, PitchDeg, Radius,
      AFieldOfView: Single);

    function ViewMatrix: TCoord3DMatrix;
    { Unit vectors of the camera frame; Forward points where it looks. }
    function EyeForward: TVec3;
    function EyeRight: TVec3;
    function EyeUp: TVec3;
    function PositionOf: TVec3;
  end;

function C3DCameraScreenAligned: TCoord3DCamera;

{ ---------------------------------------------------------------------------- }
{ Viewport: camera plus the screen rectangle it draws into                     }
{ ---------------------------------------------------------------------------- }

type
  TCoord3DViewport = record
    Rect: TRectV2;
    Camera: TCoord3DCamera;

    procedure Setup(const ARect: TRectV2; const ACamera: TCoord3DCamera);
    function Width: Single;
    function Height: Single;
    function CenterPoint: TVec2;
    { Pixels per world unit at depth 1 for perspective, the fixed scale for
      orthographic. Returns 0 while the rectangle is degenerate. }
    function FocalLength: Single;
    { Pixels per world unit at the given depth. }
    function ScaleAt(const Depth: Single): Single;

    { Projects one world point. False when the point is behind the near plane,
      beyond the far plane, or the rectangle is degenerate. }
    function Project(const P: TVec3; out S: TVec2; out Depth, Scale: Single): Boolean;
    { Convenience wrapper for callers that do not need depth or scale. }
    function ProjectPoint(const P: TVec3; out S: TVec2): Boolean;
    { Projects a segment and clips it against the near plane, so a line that
      leaves the screen and comes back still draws its visible half. }
    function ProjectSegment(const A, B: TVec3; out SA, SB: TVec2;
      out DepthA, DepthB: Single): Boolean;
    { Inverse of Project at one fixed depth: the world point that lands on S. }
    function Unproject(const S: TVec2; const Depth: Single): TVec3;
  end;

function C3DViewport(const ARect: TRectV2; const ACamera: TCoord3DCamera): TCoord3DViewport;

{ ---------------------------------------------------------------------------- }
{ Primitive and scene                                                          }
{ ---------------------------------------------------------------------------- }

type
  TCoord3DPrim = record
    Kind: TCoord3DPrimKind;
    Color: TDEColor;
    EdgeColor: TDEColor;
    { Pixel width at the scene PixelRefDepth, 0 disables the stroke. }
    LineWidth: Single;
    { Depth key: distance in front of the eye, larger is farther away. }
    Depth: Single;
    { Already projected screen points, so each vertex is transformed once. }
    Screen: array [0 .. Coord3DMaxVertex - 1] of TVec2;
    ScreenCount: Integer;
    { Point radius in world units. }
    Radius: Single;
    { Polyline only: the last screen point connects back to the first. }
    Closed: Boolean;
    Picture: TCore_Object;
    SourRect: TRectV2;
    Alpha: Single;
    Text: SystemString;
    TextSize: Single;
    TextCenter: Boolean;
  end;

  { Named dynamic array types: Delphi gives every inline "array of T" its own
    type identity, so a field and a local variable declared separately are not
    assignment compatible. One named type per payload removes that trap. }
  TCoord3DPrimArray = array of TCoord3DPrim;
  TCoord3DIndexArray = array of Integer;

  TCoord3DScene = class(TCore_Object_Intermediate)
  private
    FPrims: TCoord3DPrimArray;
    FCount: Integer;
    FSort: TCoord3DIndexArray;
    FView: TCoord3DViewport;
    FCulled: Integer;
    FEmitted: Integer;
    FPixelRefDepth: Single;
    FFogColor: TDEColor;
    FFogStart: Single;
    FFogEnd: Single;
    FFogStrength: Single;
    FFaceLight: Boolean;
    FLightDir: TVec3;
    FAmbient: Single;
    FClipToViewport: Boolean;
    procedure EnsureCapacity(const Needed: Integer);
    function NewPrim: Integer;
    procedure SortPrims;
    function EmitColor(const Base: TDEColor; const Depth: Single): TDEColor;
    function WidthAt(const P: TCoord3DPrim): Single;
    procedure ShadeFace(const Base: TDEColor; const A, B, C: TVec3;
      out OutColor: TDEColor);
    procedure EmitPoint(D: TDrawEngine; const P: TCoord3DPrim);
    procedure EmitSegment(D: TDrawEngine; const P: TCoord3DPrim);
    procedure EmitPolyline(D: TDrawEngine; const P: TCoord3DPrim);
    procedure EmitFace(D: TDrawEngine; const P: TCoord3DPrim);
    procedure EmitPicture(D: TDrawEngine; const P: TCoord3DPrim);
    procedure EmitText(D: TDrawEngine; const P: TCoord3DPrim);
  public
    constructor Create;
    destructor Destroy; override;

    { Starts a frame: the viewport stays in force until the next call. }
    procedure BeginScene(const AView: TCoord3DViewport);
    procedure Clear;

    { One dot with a world radius; it shrinks with distance like everything
      else, which is the cheapest depth cue this library offers. }
    procedure AddPoint(const Pos: TVec3; const WorldRadius: Single; const Color: TDEColor);
    procedure AddSegment(const A, B: TVec3; const Color: TDEColor; const LineWidth: Single = 1.2);
    procedure AddPolyline(const Points: array of TVec3; const Closed: Boolean;
      const Color: TDEColor; const LineWidth: Single = 1.2);
    { Convex or concave polygon in world space. EdgeColor with a zero style
      means no outline. }
    procedure AddFace(const Points: array of TVec3; const Fill: TDEColor;
      const Edge: TDEColor; const EdgeWidth: Single = 1.0);
    { Axis aligned box: six shaded faces plus twelve edges. }
    procedure AddBox(const Center, Size: TVec3; const Fill: TDEColor;
      const Edge: TDEColor; const DrawFill: Boolean = True;
      const EdgeWidth: Single = 1.0);
    { Ground grid on the y = Center[1] plane. }
    procedure AddFloorGrid(const Center: TVec3; const HalfSize, Step: Single;
      const Color: TDEColor; const LineWidth: Single = 1.0);
    procedure AddAxes(const Origin: TVec3; const Length: Single;
      const XColor, YColor, ZColor: TDEColor; const LineWidth: Single = 1.6);
    { Text anchored to a world point. Size is in pixels at PixelRefDepth. }
    procedure AddText(const Text: SystemString; const Pos: TVec3;
      const PixelSize: Single; const Color: TDEColor; const Center: Boolean = True);
    { Picture on an explicit quad, corners ordered top-left, top-right,
      bottom-right, bottom-left as seen from the camera. }
    procedure AddPictureQuad(const Picture: TCore_Object; const Sour: TRectV2;
      const Corners: array of TVec3; const Alpha: Single);
    { Picture centred in world space. Billboard=True keeps it facing the camera,
      otherwise it is oriented by right = world X turned by AngleDeg and
      up = world Y turned by AngleDeg. }
    procedure AddPicture(const Picture: TCore_Object; const Sour: TRectV2;
      const Center: TVec3; const WorldWidth, WorldHeight, AngleDeg: Single;
      const Alpha: Single; const Billboard: Boolean = True);

    { Sorts far to near and emits every primitive into D. }
    procedure Flush(D: TDrawEngine);
    { Diagnostics: sorts without emitting, so a caller can inspect the painter
      order without a draw engine. }
    procedure SortOnly;
    function PrimDepth(const Index: Integer): Single;
    function SortedIndex(const Index: Integer): Integer;

    property View: TCoord3DViewport read FView;
    property Count: Integer read FCount;
    { Vertices dropped because they were behind the near plane. }
    property Culled: Integer read FCulled;
    property Emitted: Integer read FEmitted;
    { Pixel width reference depth; 8 keeps a default scene readable. }
    property PixelRefDepth: Single read FPixelRefDepth write FPixelRefDepth;
    property FogColor: TDEColor read FFogColor write FFogColor;
    property FogStart: Single read FFogStart write FFogStart;
    property FogEnd: Single read FFogEnd write FFogEnd;
    property FogStrength: Single read FFogStrength write FFogStrength;
    { Two sided Lambert shading for faces, on by default. }
    property FaceLight: Boolean read FFaceLight write FFaceLight;
    property LightDirection: TVec3 read FLightDir write FLightDir;
    property Ambient: Single read FAmbient write FAmbient;
    { Clip every primitive against View.Rect. On by default: a viewport is a
      window, and a scene drawn into one panel of a multi panel page must not
      paint over its neighbours. }
    property ClipToViewport: Boolean read FClipToViewport write FClipToViewport;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ Vector / colour helpers                                                      }
{ ---------------------------------------------------------------------------- }

function C3D(const X, Y, Z: Single): TVec3;
begin
  Result[0] := X;
  Result[1] := Y;
  Result[2] := Z;
end;

function C3D(const V: TVec2; const Z: Single): TVec3;
begin
  Result[0] := V[0];
  Result[1] := V[1];
  Result[2] := Z;
end;

function C3DZero: TVec3;
begin
  Result := C3D(0, 0, 0);
end;

function C3DAdd(const A, B: TVec3): TVec3;
begin
  Result[0] := A[0] + B[0];
  Result[1] := A[1] + B[1];
  Result[2] := A[2] + B[2];
end;

function C3DSub(const A, B: TVec3): TVec3;
begin
  Result[0] := A[0] - B[0];
  Result[1] := A[1] - B[1];
  Result[2] := A[2] - B[2];
end;

function C3DScale(const A: TVec3; const S: Single): TVec3;
begin
  Result[0] := A[0] * S;
  Result[1] := A[1] * S;
  Result[2] := A[2] * S;
end;

function C3DDot(const A, B: TVec3): Single;
begin
  Result := A[0] * B[0] + A[1] * B[1] + A[2] * B[2];
end;

function C3DCross(const A, B: TVec3): TVec3;
begin
  Result[0] := A[1] * B[2] - A[2] * B[1];
  Result[1] := A[2] * B[0] - A[0] * B[2];
  Result[2] := A[0] * B[1] - A[1] * B[0];
end;

function C3DLength(const A: TVec3): Single;
begin
  Result := Sqrt(A[0] * A[0] + A[1] * A[1] + A[2] * A[2]);
end;

function C3DNormalize(const A: TVec3): TVec3;
var
  L: Single;
begin
  L := C3DLength(A);
  if L <= Coord3DNearEpsilon then
      Exit(C3DZero);
  Result := C3DScale(A, 1 / L);
end;

function C3DLerp(const A, B: TVec3; const T: Single): TVec3;
begin
  Result[0] := A[0] + (B[0] - A[0]) * T;
  Result[1] := A[1] + (B[1] - A[1]) * T;
  Result[2] := A[2] + (B[2] - A[2]) * T;
end;

function C3DNormal(const A, B, C: TVec3): TVec3;
begin
  Result := C3DNormalize(C3DCross(C3DSub(B, A), C3DSub(C, A)));
end;

function C3DClampF(const V, L, H: Single): Single;
begin
  if V < L then
      Result := L
  else if V > H then
      Result := H
  else
      Result := V;
end;

function C3DColor(const R, G, B, A: Single): TDEColor;
begin
  Result[0] := C3DClampF(R, 0, 1);
  Result[1] := C3DClampF(G, 0, 1);
  Result[2] := C3DClampF(B, 0, 1);
  Result[3] := C3DClampF(A, 0, 1);
end;

function C3DAlpha(const C: TDEColor; const A: Single): TDEColor;
begin
  Result[0] := C[0];
  Result[1] := C[1];
  Result[2] := C[2];
  Result[3] := C3DClampF(A, 0, 1);
end;

function C3DMix(const A, B: TDEColor; const T: Single): TDEColor;
var
  K: Single;
begin
  K := C3DClampF(T, 0, 1);
  Result[0] := A[0] + (B[0] - A[0]) * K;
  Result[1] := A[1] + (B[1] - A[1]) * K;
  Result[2] := A[2] + (B[2] - A[2]) * K;
  Result[3] := A[3] + (B[3] - A[3]) * K;
end;

{ ---------------------------------------------------------------------------- }
{ Matrices                                                                     }
{ ---------------------------------------------------------------------------- }

function C3DMatIdentity: TCoord3DMatrix;
var
  I, J: Integer;
begin
  for I := 0 to 3 do
    for J := 0 to 3 do
        Result[I, J] := 0;
  Result[0, 0] := 1;
  Result[1, 1] := 1;
  Result[2, 2] := 1;
  Result[3, 3] := 1;
end;

function C3DMatMul(const A, B: TCoord3DMatrix): TCoord3DMatrix;
var
  I, J, K: Integer;
  Sum: Single;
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

function C3DMatTranslate(const V: TVec3): TCoord3DMatrix;
begin
  Result := C3DMatIdentity;
  Result[0, 3] := V[0];
  Result[1, 3] := V[1];
  Result[2, 3] := V[2];
end;

function C3DMatScale(const SX, SY, SZ: Single): TCoord3DMatrix;
begin
  Result := C3DMatIdentity;
  Result[0, 0] := SX;
  Result[1, 1] := SY;
  Result[2, 2] := SZ;
end;

function C3DMatLookAt(const Eye, Target, Up: TVec3): TCoord3DMatrix;
var
  F, S, U: TVec3;
begin
  F := C3DNormalize(C3DSub(Target, Eye));
  { A camera looking straight along its up vector would produce a mirrored
    view; the world X axis is a safe fallback because it is never parallel to
    both Y and -Y. }
  if C3DLength(F) <= Coord3DNearEpsilon then
      F := C3D(0, 0, -1);
  S := C3DNormalize(C3DCross(F, Up));
  if C3DLength(S) <= Coord3DNearEpsilon then
      S := C3DNormalize(C3DCross(F, C3D(1, 0, 0)));
  U := C3DCross(S, F);

  Result := C3DMatIdentity;
  Result[0, 0] := S[0];
  Result[0, 1] := S[1];
  Result[0, 2] := S[2];
  Result[0, 3] := -C3DDot(S, Eye);

  Result[1, 0] := U[0];
  Result[1, 1] := U[1];
  Result[1, 2] := U[2];
  Result[1, 3] := -C3DDot(U, Eye);

  Result[2, 0] := -F[0];
  Result[2, 1] := -F[1];
  Result[2, 2] := -F[2];
  Result[2, 3] := C3DDot(F, Eye);
end;

function C3DMatApply(const M: TCoord3DMatrix; const P: TVec3; out W: Single): TVec3;
begin
  Result[0] := M[0, 0] * P[0] + M[0, 1] * P[1] + M[0, 2] * P[2] + M[0, 3];
  Result[1] := M[1, 0] * P[0] + M[1, 1] * P[1] + M[1, 2] * P[2] + M[1, 3];
  Result[2] := M[2, 0] * P[0] + M[2, 1] * P[1] + M[2, 2] * P[2] + M[2, 3];
  W := M[3, 0] * P[0] + M[3, 1] * P[1] + M[3, 2] * P[2] + M[3, 3];
end;

{ ---------------------------------------------------------------------------- }
{ Camera                                                                       }
{ ---------------------------------------------------------------------------- }

procedure TCoord3DCamera.SetupScreenAligned;
begin
  Projection := c3pPerspective;
  Position := C3D(0, 0, 0);
  Target := C3D(0, 0, -1);
  Up := C3D(0, 1, 0);
  FieldOfView := 45;
  NearPlane := 0.1;
  FarPlane := 10000;
  OrthoScale := 40;
end;

procedure TCoord3DCamera.SetupLookAt(const APosition, ATarget, AUp: TVec3;
  const AFieldOfView, ANearPlane, AFarPlane: Single);
begin
  Projection := c3pPerspective;
  Position := APosition;
  Target := ATarget;
  Up := AUp;
  FieldOfView := C3DClampF(AFieldOfView, 1, 175);
  NearPlane := ANearPlane;
  FarPlane := AFarPlane;
  OrthoScale := 40;
end;

procedure TCoord3DCamera.SetupOrthographic(const APosition, ATarget, AUp: TVec3;
  const AOrthoScale: Single);
begin
  Projection := c3pOrthographic;
  Position := APosition;
  Target := ATarget;
  Up := AUp;
  FieldOfView := 45;
  NearPlane := 0.1;
  FarPlane := 10000;
  OrthoScale := AOrthoScale;
end;

procedure TCoord3DCamera.SetupOrbit(const ATarget: TVec3; const YawDeg, PitchDeg,
  Radius, AFieldOfView: Single);
var
  Yaw, Pitch: Single;
begin
  Projection := c3pPerspective;
  Yaw := YawDeg * Pi / 180;
  Pitch := C3DClampF(PitchDeg, -89, 89) * Pi / 180;
  Target := ATarget;
  Up := C3D(0, 1, 0);
  { Yaw 0 places the eye on +Z looking towards -Z, which is the default view;
    a positive yaw walks the eye around the target counter clockwise. }
  Position := C3D(ATarget[0] + Radius * Cos(Pitch) * Sin(Yaw),
    ATarget[1] + Radius * Sin(Pitch),
    ATarget[2] + Radius * Cos(Pitch) * Cos(Yaw));
  FieldOfView := C3DClampF(AFieldOfView, 1, 175);
  NearPlane := 0.1;
  FarPlane := 10000;
  OrthoScale := 40;
end;

function TCoord3DCamera.ViewMatrix: TCoord3DMatrix;
begin
  Result := C3DMatLookAt(Position, Target, Up);
end;

function TCoord3DCamera.EyeForward: TVec3;
begin
  Result := C3DNormalize(C3DSub(Target, Position));
end;

function TCoord3DCamera.EyeRight: TVec3;
begin
  Result := C3DNormalize(C3DCross(EyeForward, Up));
  if C3DLength(Result) <= Coord3DNearEpsilon then
      Result := C3DNormalize(C3DCross(EyeForward, C3D(1, 0, 0)));
end;

function TCoord3DCamera.EyeUp: TVec3;
begin
  Result := C3DCross(EyeRight, EyeForward);
end;

function TCoord3DCamera.PositionOf: TVec3;
begin
  Result := Position;
end;

function C3DCameraScreenAligned: TCoord3DCamera;
begin
  Result.SetupScreenAligned;
end;

{ ---------------------------------------------------------------------------- }
{ Viewport                                                                     }
{ ---------------------------------------------------------------------------- }

function C3DViewport(const ARect: TRectV2; const ACamera: TCoord3DCamera): TCoord3DViewport;
begin
  Result.Setup(ARect, ACamera);
end;

procedure TCoord3DViewport.Setup(const ARect: TRectV2; const ACamera: TCoord3DCamera);
begin
  Rect := ARect;
  Camera := ACamera;
end;

function TCoord3DViewport.Width: Single;
begin
  Result := Rect[1, 0] - Rect[0, 0];
end;

function TCoord3DViewport.Height: Single;
begin
  Result := Rect[1, 1] - Rect[0, 1];
end;

function TCoord3DViewport.CenterPoint: TVec2;
begin
  Result[0] := (Rect[0, 0] + Rect[1, 0]) * 0.5;
  Result[1] := (Rect[0, 1] + Rect[1, 1]) * 0.5;
end;

function TCoord3DViewport.FocalLength: Single;
var
  H, Fov: Single;
begin
  Result := 0;
  if (Width <= Coord3DRectEpsilon) or (Height <= Coord3DRectEpsilon) then
      Exit;
  if Camera.Projection = c3pOrthographic then
      Exit(Camera.OrthoScale);
  Fov := C3DClampF(Camera.FieldOfView, 1, 175);
  H := Height * 0.5;
  Result := H / Tan(Fov * Pi / 360);
end;

function TCoord3DViewport.ScaleAt(const Depth: Single): Single;
var
  F: Single;
begin
  if Camera.Projection = c3pOrthographic then
      Exit(Camera.OrthoScale);
  F := FocalLength;
  if (F <= 0) or (Depth <= Coord3DNearEpsilon) then
      Exit(0);
  Result := F / Depth;
end;

{ Shared by Project and ProjectSegment: a point already in view space. }
function Coord3DProjectView(const View: TCoord3DViewport; const V: TVec3;
  out S: TVec2; out Depth, Scale: Single): Boolean;
var
  D, F, Cx, Cy: Single;
begin
  Result := False;
  S[0] := 0;
  S[1] := 0;
  Depth := 0;
  Scale := 0;

  { View space looks down -Z, so depth is the negated z. }
  D := -V[2];
  if D <= Coord3DNearEpsilon then
      Exit;
  Depth := D;
  { The tolerance matters: a segment clipped exactly on the near plane lands a
    few ulps inside it after interpolation, and a strict compare would then
    reject the visible half of that segment. }
  if (D + Coord3DNearEpsilon * 4 < View.Camera.NearPlane) or
    (D > View.Camera.FarPlane) then
      Exit;

  Cx := (View.Rect[0, 0] + View.Rect[1, 0]) * 0.5;
  Cy := (View.Rect[0, 1] + View.Rect[1, 1]) * 0.5;

  if View.Camera.Projection = c3pOrthographic then
    begin
      Scale := View.Camera.OrthoScale;
      S[0] := Cx + V[0] * Scale;
      S[1] := Cy - V[1] * Scale;
      Result := True;
      Exit;
    end;

  F := View.FocalLength;
  if F <= 0 then
      Exit;
  Scale := F / D;
  S[0] := Cx + V[0] * Scale;
  S[1] := Cy - V[1] * Scale;
  Result := True;
end;

function TCoord3DViewport.Project(const P: TVec3; out S: TVec2;
  out Depth, Scale: Single): Boolean;
var
  V: TVec3;
  W: Single;
begin
  if (Width <= Coord3DRectEpsilon) or (Height <= Coord3DRectEpsilon) then
    begin
      S[0] := 0;
      S[1] := 0;
      Depth := 0;
      Scale := 0;
      Exit(False);
    end;
  V := C3DMatApply(Camera.ViewMatrix, P, W);
  Result := Coord3DProjectView(Self, V, S, Depth, Scale);
end;

function TCoord3DViewport.ProjectPoint(const P: TVec3; out S: TVec2): Boolean;
var
  D, Sc: Single;
begin
  Result := Project(P, S, D, Sc);
end;

function TCoord3DViewport.ProjectSegment(const A, B: TVec3; out SA, SB: TVec2;
  out DepthA, DepthB: Single): Boolean;
var
  M: TCoord3DMatrix;
  VA, VB, VT: TVec3;
  W, DA, DB, T: Single;
  Scale: Single;
  Near: Single;
begin
  Result := False;
  SA[0] := 0;
  SA[1] := 0;
  SB[0] := 0;
  SB[1] := 0;
  DepthA := 0;
  DepthB := 0;

  if (Width <= Coord3DRectEpsilon) or (Height <= Coord3DRectEpsilon) then
      Exit;

  M := Camera.ViewMatrix;
  VA := C3DMatApply(M, A, W);
  VB := C3DMatApply(M, B, W);
  DA := -VA[2];
  DB := -VB[2];
  Near := Camera.NearPlane;
  if Near < Coord3DNearEpsilon then
      Near := Coord3DNearEpsilon;

  { Both ends behind the eye plane: nothing to draw. }
  if (DA <= Near) and (DB <= Near) then
      Exit;

  { Clip the one end that is behind the near plane in view space. The scale is
    still computed from the clipped endpoint, so the visible half keeps its
    proper width. }
  if DA <= Near then
    begin
      T := (Near - DA) / (DB - DA);
      VT := C3DLerp(VA, VB, T);
      VA := VT;
      DA := Near;
    end
  else if DB <= Near then
    begin
      T := (Near - DB) / (DA - DB);
      VT := C3DLerp(VB, VA, T);
      VB := VT;
      DB := Near;
    end;

  if not Coord3DProjectView(Self, VA, SA, DA, Scale) then
      Exit;
  if not Coord3DProjectView(Self, VB, SB, DB, Scale) then
      Exit;
  DepthA := DA;
  DepthB := DB;
  Result := True;
end;

function TCoord3DViewport.Unproject(const S: TVec2; const Depth: Single): TVec3;
var
  Cx, Cy, Scale, VX, VY: Single;
  Fwd, Right, Upv: TVec3;
begin
  Cx := (Rect[0, 0] + Rect[1, 0]) * 0.5;
  Cy := (Rect[0, 1] + Rect[1, 1]) * 0.5;
  Scale := ScaleAt(Depth);
  if Scale <= 0 then
      Exit(Camera.Position);
  VX := (S[0] - Cx) / Scale;
  VY := -(S[1] - Cy) / Scale;
  Fwd := Camera.EyeForward;
  Right := Camera.EyeRight;
  Upv := Camera.EyeUp;
  Result := C3DAdd(Camera.Position,
    C3DAdd(C3DScale(Right, VX), C3DAdd(C3DScale(Upv, VY), C3DScale(Fwd, Depth))));
end;

{ ---------------------------------------------------------------------------- }
{ Screen space clipping                                                        }
{ ---------------------------------------------------------------------------- }
{ The engine has no clip rectangle of its own, so the scene clips before it
  emits. Segments use Liang-Barsky, polygons use Sutherland-Hodgman; both are
  allocation free and work on the already projected points. }

type
  TCoord3DBuf2 = array [0 .. Coord3DMaxVertex] of TVec2;

function Coord3DClipSegment(var A, B: TVec2; const R: TRectV2): Boolean;
var
  DX, DY, T0, T1, T, X0, Y0: Single;
  P, Q: array [0 .. 3] of Single;
  I: Integer;
begin
  X0 := A[0];
  Y0 := A[1];
  DX := B[0] - A[0];
  DY := B[1] - A[1];
  { One half plane per side: P is the direction coefficient, Q the distance
    from the side. }
  P[0] := -DX; Q[0] := X0 - R[0, 0];
  P[1] := DX;  Q[1] := R[1, 0] - X0;
  P[2] := -DY; Q[2] := Y0 - R[0, 1];
  P[3] := DY;  Q[3] := R[1, 1] - Y0;
  T0 := 0;
  T1 := 1;
  for I := 0 to 3 do
    begin
      if Abs(P[I]) < 0.0000001 then
        begin
          { Parallel to the side and outside of it: nothing survives. }
          if Q[I] < 0 then
              Exit(False);
        end
      else
        begin
          T := Q[I] / P[I];
          if P[I] < 0 then
            begin
              if T > T1 then
                  Exit(False);
              if T > T0 then
                  T0 := T;
            end
          else
            begin
              if T < T0 then
                  Exit(False);
              if T < T1 then
                  T1 := T;
            end;
        end;
    end;
  A[0] := X0 + T0 * DX;
  A[1] := Y0 + T0 * DY;
  B[0] := X0 + T1 * DX;
  B[1] := Y0 + T1 * DY;
  Result := True;
end;

function Coord3DInsideEdge(const P: TVec2; const Edge: Integer;
  const Value: Single): Boolean;
begin
  case Edge of
    0: Result := P[0] >= Value; { left }
    1: Result := P[0] <= Value; { right }
    2: Result := P[1] >= Value; { top }
    else
      Result := P[1] <= Value; { bottom }
  end;
end;

function Coord3DEdgeCross(const A, B: TVec2; const Edge: Integer;
  const Value: Single): TVec2;
var
  T, D: Single;
begin
  if (Edge = 0) or (Edge = 1) then
    begin
      D := B[0] - A[0];
      if Abs(D) < 0.0000001 then
          Exit(B);
      T := (Value - A[0]) / D;
    end
  else
    begin
      D := B[1] - A[1];
      if Abs(D) < 0.0000001 then
          Exit(B);
      T := (Value - A[1]) / D;
    end;
  Result[0] := A[0] + (B[0] - A[0]) * T;
  Result[1] := A[1] + (B[1] - A[1]) * T;
end;

function Coord3DClipPolyToRect(const Src: TCoord3DBuf2; const N: Integer;
  const R: TRectV2; out Dst: TCoord3DBuf2): Integer;
var
  Buf1, Buf2: TCoord3DBuf2;
  Cur, Next: TVec2;
  InN, OutN, I, Edge, Cap: Integer;
  Value: Single;
begin
  Buf1 := Src;
  InN := N;
  Cap := High(TCoord3DBuf2) + 1;
  for Edge := 0 to 3 do
    begin
      if Edge = 0 then
          Value := R[0, 0]
      else if Edge = 1 then
          Value := R[1, 0]
      else if Edge = 2 then
          Value := R[0, 1]
      else
          Value := R[1, 1];

      OutN := 0;
      if InN > 0 then
        begin
          Cur := Buf1[InN - 1];
          for I := 0 to InN - 1 do
            begin
              Next := Buf1[I];
              if Coord3DInsideEdge(Next, Edge, Value) then
                begin
                  if not Coord3DInsideEdge(Cur, Edge, Value) then
                    begin
                      if OutN < Cap then
                          Buf2[OutN] := Coord3DEdgeCross(Cur, Next, Edge, Value);
                      Inc(OutN);
                    end;
                  if OutN < Cap then
                      Buf2[OutN] := Next;
                  Inc(OutN);
                end
              else if Coord3DInsideEdge(Cur, Edge, Value) then
                begin
                  if OutN < Cap then
                      Buf2[OutN] := Coord3DEdgeCross(Cur, Next, Edge, Value);
                  Inc(OutN);
                end;
              Cur := Next;
            end;
        end;

      Buf1 := Buf2;
      InN := OutN;
      if InN > Cap then
          InN := Cap;
      if InN = 0 then
          Break;
    end;

  Result := InN;
  for I := 0 to InN - 1 do
      Dst[I] := Buf1[I];
end;

function Coord3DPointInRect(const P: TVec2; const R: TRectV2): Boolean;
begin
  Result := (P[0] >= R[0, 0]) and (P[0] <= R[1, 0]) and
    (P[1] >= R[0, 1]) and (P[1] <= R[1, 1]);
end;

{ ---------------------------------------------------------------------------- }
{ Scene                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TCoord3DScene.Create;
begin
  inherited Create;
  FPrims := nil;
  FCount := 0;
  FSort := nil;
  FCulled := 0;
  FEmitted := 0;
  FPixelRefDepth := 8;
  FFogColor := C3DColor(0.02, 0.03, 0.05, 1);
  FFogStart := 40;
  FFogEnd := 160;
  FFogStrength := 0.55;
  FFaceLight := True;
  FLightDir := C3DNormalize(C3D(-0.45, 0.80, 0.65));
  FAmbient := 0.45;
  FClipToViewport := True;
  FView.Setup(RectV2(0, 0, 1, 1), C3DCameraScreenAligned);
end;

destructor TCoord3DScene.Destroy;
begin
  FPrims := nil;
  FSort := nil;
  inherited Destroy;
end;

procedure TCoord3DScene.BeginScene(const AView: TCoord3DViewport);
begin
  FView := AView;
  FCount := 0;
  FCulled := 0;
  FEmitted := 0;
end;

procedure TCoord3DScene.Clear;
begin
  FCount := 0;
  FCulled := 0;
  FEmitted := 0;
end;

procedure TCoord3DScene.EnsureCapacity(const Needed: Integer);
var
  NewCap: Integer;
begin
  if Needed <= Length(FPrims) then
      Exit;
  NewCap := Length(FPrims);
  if NewCap < 64 then
      NewCap := 64;
  while NewCap < Needed do
      NewCap := NewCap * 2;
  SetLength(FPrims, NewCap);
end;

function TCoord3DScene.NewPrim: Integer;
var
  P: TCoord3DPrim;
begin
  EnsureCapacity(FCount + 1);
  { A fresh record per primitive: no field may leak from the previous one. }
  FillChar(P, SizeOf(P), 0);
  P.Color := C3DColor(1, 1, 1, 1);
  P.EdgeColor := C3DColor(0, 0, 0, 0);
  P.LineWidth := 1.2;
  P.Alpha := 1;
  P.ScreenCount := 0;
  P.TextCenter := True;
  FPrims[FCount] := P;
  Result := FCount;
  Inc(FCount);
end;

function TCoord3DScene.EmitColor(const Base: TDEColor; const Depth: Single): TDEColor;
var
  T: Single;
begin
  Result := Base;
  if (FFogStrength <= 0) or (FFogEnd <= FFogStart) then
      Exit;
  if Depth <= FFogStart then
      Exit;
  T := (Depth - FFogStart) / (FFogEnd - FFogStart);
  T := C3DClampF(T, 0, 1) * FFogStrength;
  Result := C3DMix(Base, FFogColor, T);
  Result[3] := Base[3];
end;

function TCoord3DScene.WidthAt(const P: TCoord3DPrim): Single;
var
  Ref, Cur: Single;
begin
  if P.LineWidth <= 0 then
      Exit(0);
  if FView.Camera.Projection = c3pOrthographic then
      Exit(P.LineWidth);
  Ref := FView.ScaleAt(FPixelRefDepth);
  Cur := FView.ScaleAt(P.Depth);
  if (Ref <= 0) or (Cur <= 0) then
      Exit(P.LineWidth);
  { A world sized stroke would vanish at depth 200; clamping keeps the far
    half of a scene readable while still thinning it. }
  Result := C3DClampF(P.LineWidth * (Cur / Ref), P.LineWidth * 0.28, P.LineWidth * 3);
end;

procedure TCoord3DScene.ShadeFace(const Base: TDEColor; const A, B, C: TVec3;
  out OutColor: TDEColor);
var
  N, ToEye: TVec3;
  F: Single;
begin
  OutColor := Base;
  if not FFaceLight then
      Exit;
  N := C3DNormal(A, B, C);
  if C3DLength(N) <= 0.5 then
      Exit;
  { Two sided lighting: a face wound the other way still shades like its
    outside instead of turning black. }
  ToEye := C3DSub(FView.Camera.Position, A);
  if C3DDot(N, ToEye) < 0 then
      N := C3DScale(N, -1);
  F := C3DDot(N, FLightDir);
  if F < 0 then
      F := 0;
  F := FAmbient + (1 - FAmbient) * F;
  F := C3DClampF(F, 0, 1);
  OutColor := C3DColor(Base[0] * F, Base[1] * F, Base[2] * F, Base[3]);
end;

procedure TCoord3DScene.AddPoint(const Pos: TVec3; const WorldRadius: Single;
  const Color: TDEColor);
var
  I: Integer;
  S: TVec2;
  D, Sc: Single;
begin
  if not FView.Project(Pos, S, D, Sc) then
    begin
      Inc(FCulled);
      Exit;
    end;
  if FClipToViewport and (not Coord3DPointInRect(S, FView.Rect)) then
    begin
      Inc(FCulled);
      Exit;
    end;
  I := NewPrim;
  FPrims[I].Kind := c3kPoint;
  FPrims[I].Color := Color;
  FPrims[I].Depth := D;
  FPrims[I].Radius := WorldRadius;
  FPrims[I].Screen[0] := S;
  FPrims[I].ScreenCount := 1;
end;

procedure TCoord3DScene.AddSegment(const A, B: TVec3; const Color: TDEColor;
  const LineWidth: Single);
var
  I: Integer;
  SA, SB: TVec2;
  DA, DB: Single;
begin
  if not FView.ProjectSegment(A, B, SA, SB, DA, DB) then
    begin
      Inc(FCulled);
      Exit;
    end;
  { A grid that leaves one panel must stop at its border, not paint across the
    neighbouring panel. }
  if FClipToViewport and (not Coord3DClipSegment(SA, SB, FView.Rect)) then
    begin
      Inc(FCulled);
      Exit;
    end;
  I := NewPrim;
  FPrims[I].Kind := c3kSegment;
  FPrims[I].Color := Color;
  FPrims[I].LineWidth := LineWidth;
  FPrims[I].Depth := (DA + DB) * 0.5;
  FPrims[I].Screen[0] := SA;
  FPrims[I].Screen[1] := SB;
  FPrims[I].ScreenCount := 2;
end;

procedure TCoord3DScene.AddPolyline(const Points: array of TVec3;
  const Closed: Boolean; const Color: TDEColor; const LineWidth: Single);
var
  I, N, Slot, OutN: Integer;
  Buf, Clip: TCoord3DBuf2;
  S: TVec2;
  D, Sc, Sum: Single;
begin
  N := Length(Points);
  if N < 2 then
      Exit;
  if N > Coord3DMaxPolyVertex then
      N := Coord3DMaxPolyVertex;

  Sum := 0;
  for I := 0 to N - 1 do
    begin
      if not FView.Project(Points[I], S, D, Sc) then
        begin
          Inc(FCulled);
          Exit;
        end;
      Buf[I] := S;
      Sum := Sum + D;
    end;

  OutN := N;
  if FClipToViewport then
    begin
      OutN := Coord3DClipPolyToRect(Buf, N, FView.Rect, Clip);
      if OutN < 2 then
        begin
          Inc(FCulled);
          Exit;
        end;
      Buf := Clip;
    end;

  EnsureCapacity(FCount + 1);
  Slot := FCount;
  for I := 0 to OutN - 1 do
      FPrims[Slot].Screen[I] := Buf[I];
  FPrims[Slot].Kind := c3kPolyline;
  FPrims[Slot].Color := Color;
  FPrims[Slot].LineWidth := LineWidth;
  FPrims[Slot].Depth := Sum / N;
  FPrims[Slot].ScreenCount := OutN;
  FPrims[Slot].Closed := Closed;
  Inc(FCount);
end;

procedure TCoord3DScene.AddFace(const Points: array of TVec3; const Fill,
  Edge: TDEColor; const EdgeWidth: Single);
var
  I, N, OutN, Slot: Integer;
  Buf, Clip: TCoord3DBuf2;
  S: TVec2;
  D, Sc, Sum: Single;
  Shaded: TDEColor;
begin
  N := Length(Points);
  if N < 3 then
      Exit;
  if N > Coord3DMaxPolyVertex then
      N := Coord3DMaxPolyVertex;

  Sum := 0;
  for I := 0 to N - 1 do
    begin
      if not FView.Project(Points[I], S, D, Sc) then
        begin
          { A face that pokes through the near plane is dropped as a whole:
            filling a half projected polygon would paint a wrong shape. }
          Inc(FCulled);
          Exit;
        end;
      Buf[I] := S;
      Sum := Sum + D;
    end;

  { Clipping keeps a face inside its viewport; the outline follows the cut. }
  OutN := N;
  if FClipToViewport then
    begin
      OutN := Coord3DClipPolyToRect(Buf, N, FView.Rect, Clip);
      if OutN < 3 then
        begin
          Inc(FCulled);
          Exit;
        end;
      Buf := Clip;
    end;

  EnsureCapacity(FCount + 1);
  Slot := FCount;
  for I := 0 to OutN - 1 do
      FPrims[Slot].Screen[I] := Buf[I];

  ShadeFace(Fill, Points[0], Points[1], Points[2], Shaded);
  FPrims[Slot].Kind := c3kFace;
  FPrims[Slot].Color := Shaded;
  FPrims[Slot].EdgeColor := Edge;
  FPrims[Slot].LineWidth := EdgeWidth;
  FPrims[Slot].Depth := Sum / N;
  FPrims[Slot].ScreenCount := OutN;
  Inc(FCount);
end;

procedure TCoord3DScene.AddBox(const Center, Size: TVec3; const Fill: TDEColor;
  const Edge: TDEColor; const DrawFill: Boolean; const EdgeWidth: Single);
var
  HX, HY, HZ: Single;
  X0, X1, Y0, Y1, Z0, Z1: Single;
  P000, P001, P010, P011, P100, P101, P110, P111: TVec3;
begin
  HX := Size[0] * 0.5;
  HY := Size[1] * 0.5;
  HZ := Size[2] * 0.5;
  X0 := Center[0] - HX;
  X1 := Center[0] + HX;
  Y0 := Center[1] - HY;
  Y1 := Center[1] + HY;
  Z0 := Center[2] - HZ;
  Z1 := Center[2] + HZ;

  P000 := C3D(X0, Y0, Z0);
  P001 := C3D(X0, Y0, Z1);
  P010 := C3D(X0, Y1, Z0);
  P011 := C3D(X0, Y1, Z1);
  P100 := C3D(X1, Y0, Z0);
  P101 := C3D(X1, Y0, Z1);
  P110 := C3D(X1, Y1, Z0);
  P111 := C3D(X1, Y1, Z1);

  if DrawFill then
    begin
      { Every face is wound counter clockwise seen from outside. }
      AddFace([P101, P111, P110, P100], Fill, Edge, 0); { +X }
      AddFace([P011, P010, P000, P001], Fill, Edge, 0); { -X }
      AddFace([P010, P011, P111, P110], Fill, Edge, 0); { +Y }
      AddFace([P001, P000, P100, P101], Fill, Edge, 0); { -Y }
      AddFace([P001, P101, P111, P011], Fill, Edge, 0); { +Z }
      AddFace([P100, P000, P010, P110], Fill, Edge, 0); { -Z }
    end;

  if (Edge[3] > 0) and (EdgeWidth > 0) then
    begin
      AddSegment(P000, P100, Edge, EdgeWidth);
      AddSegment(P100, P110, Edge, EdgeWidth);
      AddSegment(P110, P010, Edge, EdgeWidth);
      AddSegment(P010, P000, Edge, EdgeWidth);
      AddSegment(P001, P101, Edge, EdgeWidth);
      AddSegment(P101, P111, Edge, EdgeWidth);
      AddSegment(P111, P011, Edge, EdgeWidth);
      AddSegment(P011, P001, Edge, EdgeWidth);
      AddSegment(P000, P001, Edge, EdgeWidth);
      AddSegment(P100, P101, Edge, EdgeWidth);
      AddSegment(P110, P111, Edge, EdgeWidth);
      AddSegment(P010, P011, Edge, EdgeWidth);
    end;
end;

procedure TCoord3DScene.AddFloorGrid(const Center: TVec3; const HalfSize,
  Step: Single; const Color: TDEColor; const LineWidth: Single);
var
  R: Single;
begin
  if Step <= Coord3DNearEpsilon then
      Exit;
  R := -HalfSize;
  while R <= HalfSize + Coord3DNearEpsilon do
    begin
      { Lines along X at each z, then along Z at each x. }
      AddSegment(C3D(Center[0] - HalfSize, Center[1], Center[2] + R),
        C3D(Center[0] + HalfSize, Center[1], Center[2] + R), Color, LineWidth);
      AddSegment(C3D(Center[0] + R, Center[1], Center[2] - HalfSize),
        C3D(Center[0] + R, Center[1], Center[2] + HalfSize), Color, LineWidth);
      R := R + Step;
    end;
end;

procedure TCoord3DScene.AddAxes(const Origin: TVec3; const Length: Single;
  const XColor, YColor, ZColor: TDEColor; const LineWidth: Single);
begin
  { +Z points at the viewer, so the Z axis is drawn towards the camera: that is
    the axis a reader expects to see coming out of the screen. }
  AddSegment(Origin, C3DAdd(Origin, C3D(Length, 0, 0)), XColor, LineWidth);
  AddSegment(Origin, C3DAdd(Origin, C3D(0, Length, 0)), YColor, LineWidth);
  AddSegment(Origin, C3DAdd(Origin, C3D(0, 0, Length)), ZColor, LineWidth);
end;

procedure TCoord3DScene.AddText(const Text: SystemString; const Pos: TVec3;
  const PixelSize: Single; const Color: TDEColor; const Center: Boolean);
var
  I: Integer;
  S: TVec2;
  D, Sc: Single;
begin
  if not FView.Project(Pos, S, D, Sc) then
    begin
      Inc(FCulled);
      Exit;
    end;
  if FClipToViewport and (not Coord3DPointInRect(S, FView.Rect)) then
    begin
      Inc(FCulled);
      Exit;
    end;
  I := NewPrim;
  FPrims[I].Kind := c3kText;
  FPrims[I].Color := Color;
  FPrims[I].Depth := D - 0.001;
  FPrims[I].Text := Text;
  FPrims[I].TextSize := PixelSize;
  FPrims[I].TextCenter := Center;
  FPrims[I].Screen[0] := S;
  FPrims[I].ScreenCount := 1;
end;

procedure TCoord3DScene.AddPictureQuad(const Picture: TCore_Object;
  const Sour: TRectV2; const Corners: array of TVec3; const Alpha: Single);
var
  I, N, K: Integer;
  S: TVec2;
  D, Sc, Sum, Cx, Cy: Single;
begin
  if Picture = nil then
      Exit;
  N := Length(Corners);
  if N < 4 then
      Exit;
  Sum := 0;
  Cx := 0;
  Cy := 0;
  for K := 0 to 3 do
    begin
      if not FView.Project(Corners[K], S, D, Sc) then
        begin
          Inc(FCulled);
          Exit;
        end;
      if K = 0 then
        begin
          EnsureCapacity(FCount + 1);
          I := FCount;
        end;
      FPrims[I].Screen[K] := S;
      Sum := Sum + D;
      Cx := Cx + S[0];
      Cy := Cy + S[1];
    end;

  { A picture cannot be clipped without losing its shape, so it is dropped as
    soon as its centre leaves the viewport. }
  Cx := Cx * 0.25;
  Cy := Cy * 0.25;
  if FClipToViewport and
    ((Cx < FView.Rect[0, 0]) or (Cx > FView.Rect[1, 0]) or
    (Cy < FView.Rect[0, 1]) or (Cy > FView.Rect[1, 1])) then
    begin
      Inc(FCulled);
      Exit;
    end;

  FPrims[I].Kind := c3kPicture;
  FPrims[I].Picture := Picture;
  FPrims[I].SourRect := Sour;
  FPrims[I].Alpha := C3DClampF(Alpha, 0, 1);
  FPrims[I].Depth := Sum / 4;
  FPrims[I].ScreenCount := 4;
  Inc(FCount);
end;

procedure TCoord3DScene.AddPicture(const Picture: TCore_Object;
  const Sour: TRectV2; const Center: TVec3;
  const WorldWidth, WorldHeight, AngleDeg: Single; const Alpha: Single;
  const Billboard: Boolean);
var
  Right, Upv, HalfW, HalfH: TVec3;
  CamRight, CamUp: TVec3;
  Rad: Single;
  TL, TR, BR, BL: TVec3;
begin
  Rad := AngleDeg * Pi / 180;
  if Billboard then
    begin
      { A billboard follows the camera frame and may still be rolled around the
        view axis; that is the orientation a label or a photo strip wants. }
      CamRight := FView.Camera.EyeRight;
      CamUp := FView.Camera.EyeUp;
      Right := C3DAdd(C3DScale(CamRight, Cos(Rad)), C3DScale(CamUp, Sin(Rad)));
      Upv := C3DSub(C3DScale(CamUp, Cos(Rad)), C3DScale(CamRight, Sin(Rad)));
    end
  else
    begin
      { A fixed picture stands on the world X/Y plane and yaws around Y, which
        is what a wall poster or a ground decal needs. }
      Right := C3D(Cos(Rad), 0, -Sin(Rad));
      Upv := C3D(0, 1, 0);
    end;

  HalfW := C3DScale(Right, WorldWidth * 0.5);
  HalfH := C3DScale(Upv, WorldHeight * 0.5);
  TL := C3DAdd(C3DSub(Center, HalfW), HalfH);
  TR := C3DAdd(C3DAdd(Center, HalfW), HalfH);
  BR := C3DSub(C3DAdd(Center, HalfW), HalfH);
  BL := C3DSub(C3DSub(Center, HalfW), HalfH);

  AddPictureQuad(Picture, Sour, [TL, TR, BR, BL], Alpha);
end;

procedure TCoord3DScene.SortPrims;
var
  N, W, Lo, Mid, Hi, A, B, K, I: Integer;
  Src, Dst, Tmp: TCoord3DIndexArray;
begin
  N := FCount;
  if N < 2 then
    begin
      SetLength(FSort, N);
      for I := 0 to N - 1 do
          FSort[I] := I;
      Exit;
    end;

  SetLength(Src, N);
  SetLength(Dst, N);
  for I := 0 to N - 1 do
      Src[I] := I;

  { Bottom up merge sort: stable, O(n log n), and no recursion depth to worry
    about when a scene grows to tens of thousands of primitives. }
  W := 1;
  while W < N do
    begin
      Lo := 0;
      while Lo < N do
        begin
          Mid := Lo + W;
          if Mid > N then
              Mid := N;
          Hi := Lo + W * 2;
          if Hi > N then
              Hi := N;
          A := Lo;
          B := Mid;
          K := Lo;
          while (A < Mid) and (B < Hi) do
            begin
              { Descending depth: the farthest primitive is emitted first, so
                nearer ones paint over it. }
              if FPrims[Src[A]].Depth >= FPrims[Src[B]].Depth then
                begin
                  Dst[K] := Src[A];
                  Inc(A);
                end
              else
                begin
                  Dst[K] := Src[B];
                  Inc(B);
                end;
              Inc(K);
            end;
          while A < Mid do
            begin
              Dst[K] := Src[A];
              Inc(A);
              Inc(K);
            end;
          while B < Hi do
            begin
              Dst[K] := Src[B];
              Inc(B);
              Inc(K);
            end;
          Lo := Hi;
        end;
      Tmp := Src;
      Src := Dst;
      Dst := Tmp;
      W := W * 2;
    end;
  FSort := Src;
end;

procedure TCoord3DScene.EmitPoint(D: TDrawEngine; const P: TCoord3DPrim);
var
  Radius, Scale: Single;
  Col: TDEColor;
begin
  Scale := FView.ScaleAt(P.Depth);
  Radius := P.Radius * Scale;
  { A point smaller than a pixel still has to be visible: one pixel it is. }
  Radius := C3DClampF(Radius, 0.7, 96);
  Col := EmitColor(P.Color, P.Depth);
  D.FillEllipse(P.Screen[0], Radius, Col);
end;

procedure TCoord3DScene.EmitSegment(D: TDrawEngine; const P: TCoord3DPrim);
var
  W: Single;
begin
  W := WidthAt(P);
  if W <= 0 then
      Exit;
  D.DrawLine(P.Screen[0], P.Screen[1], EmitColor(P.Color, P.Depth), W);
end;

procedure TCoord3DScene.EmitPolyline(D: TDrawEngine; const P: TCoord3DPrim);
var
  Arr: TArrayVec2;
  I, N: Integer;
  W: Single;
begin
  N := P.ScreenCount;
  if N < 2 then
      Exit;
  W := WidthAt(P);
  if W <= 0 then
      Exit;
  SetLength(Arr, N);
  for I := 0 to N - 1 do
      Arr[I] := P.Screen[I];
  D.DrawArrayLine(Arr, P.Closed, EmitColor(P.Color, P.Depth), W);
end;

procedure TCoord3DScene.EmitFace(D: TDrawEngine; const P: TCoord3DPrim);
var
  Arr: TArrayVec2;
  I, N: Integer;
  W, Area: Single;
  Tmp: TVec2;
begin
  N := P.ScreenCount;
  if N < 3 then
      Exit;
  SetLength(Arr, N);
  for I := 0 to N - 1 do
      Arr[I] := P.Screen[I];

  { TDrawEngine.FillPolygon only fills polygons wound one way; a face that ends
    up wound the other way on screen would render as an outline with a hole.
    Normalising the winding here means every caller, whatever the camera angle,
    gets a filled face. Screen Y grows downwards, so a positive shoelace sum is
    the orientation the filler accepts. }
  Area := 0;
  for I := 0 to N - 1 do
      Area := Area + Arr[I][0] * Arr[(I + 1) mod N][1] -
        Arr[(I + 1) mod N][0] * Arr[I][1];
  if Area < 0 then
    begin
      for I := 0 to (N div 2) - 1 do
        begin
          Tmp := Arr[I];
          Arr[I] := Arr[N - 1 - I];
          Arr[N - 1 - I] := Tmp;
        end;
    end;

  D.FillPolygon(Arr, EmitColor(P.Color, P.Depth));
  W := WidthAt(P);
  if (W > 0) and (P.EdgeColor[3] > 0) then
      D.DrawArrayLine(Arr, True, EmitColor(P.EdgeColor, P.Depth), W);
end;

procedure TCoord3DScene.EmitPicture(D: TDrawEngine; const P: TCoord3DPrim);
var
  TL, TR, BR, BL: TVec2;
  Cx, Cy, W, H, Angle, WTop, WBot, HLeft, HRight: Single;
  Dest: TDERect;
begin
  TL := P.Screen[0];
  TR := P.Screen[1];
  BR := P.Screen[2];
  BL := P.Screen[3];

  Cx := (TL[0] + TR[0] + BR[0] + BL[0]) * 0.25;
  Cy := (TL[1] + TR[1] + BR[1] + BL[1]) * 0.25;
  WTop := Sqrt(Sqr(TR[0] - TL[0]) + Sqr(TR[1] - TL[1]));
  WBot := Sqrt(Sqr(BR[0] - BL[0]) + Sqr(BR[1] - BL[1]));
  HLeft := Sqrt(Sqr(BL[0] - TL[0]) + Sqr(BL[1] - TL[1]));
  HRight := Sqrt(Sqr(BR[0] - TR[0]) + Sqr(BR[1] - TR[1]));
  W := (WTop + WBot) * 0.5;
  H := (HLeft + HRight) * 0.5;
  if (W < 0.5) or (H < 0.5) then
      Exit;
  Angle := ArcTan2(TR[1] - TL[1], TR[0] - TL[0]) * 180 / Pi;

  { TDrawEngine places a picture on a rotated rectangle. The quad above is a
    trapezoid under perspective, so the rectangle uses the average edge
    lengths; that is exact for a face on billboard, approximate when strongly
    foreshortened. Documented in the unit header. }
  Dest := RectV2(Cx - W * 0.5, Cy - H * 0.5, Cx + W * 0.5, Cy + H * 0.5);
  D.DrawPicture(P.Picture, P.SourRect, Dest, Angle, P.Alpha);
end;

procedure TCoord3DScene.EmitText(D: TDrawEngine; const P: TCoord3DPrim);
var
  Size, Ref, Cur: Single;
  Col: TDEColor;
  W: Single;
begin
  Ref := FView.ScaleAt(FPixelRefDepth);
  Cur := FView.ScaleAt(P.Depth);
  Size := P.TextSize;
  if (Ref > 0) and (Cur > 0) then
      Size := P.TextSize * (Cur / Ref);
  { Below 9 px text turns into noise, above 96 px it stops being a label. }
  Size := C3DClampF(Size, 9, 96);
  Col := EmitColor(P.Color, P.Depth);
  W := Size * 8;
  { A wide box with Centre=True lets the engine centre the string on the
    projected point, whatever its measured width turns out to be. }
  D.DrawText(P.Text, Size,
    RectV2(P.Screen[0][0] - W * 0.5, P.Screen[0][1] - Size * 0.8,
    P.Screen[0][0] + W * 0.5, P.Screen[0][1] + Size * 0.8), Col, P.TextCenter);
end;

procedure TCoord3DScene.Flush(D: TDrawEngine);
var
  I: Integer;
  P: TCoord3DPrim;
begin
  if D = nil then
      Exit;
  if FCount = 0 then
    begin
      FEmitted := 0;
      Exit;
    end;
  SortPrims;
  for I := 0 to FCount - 1 do
    begin
      P := FPrims[FSort[I]];
      case P.Kind of
        c3kPoint: EmitPoint(D, P);
        c3kSegment: EmitSegment(D, P);
        c3kPolyline: EmitPolyline(D, P);
        c3kFace: EmitFace(D, P);
        c3kPicture: EmitPicture(D, P);
        c3kText: EmitText(D, P);
      end;
    end;
  FEmitted := FCount;
end;

procedure TCoord3DScene.SortOnly;
begin
  SortPrims;
end;

function TCoord3DScene.PrimDepth(const Index: Integer): Single;
begin
  if (Index < 0) or (Index >= FCount) then
      Exit(0);
  Result := FPrims[Index].Depth;
end;

function TCoord3DScene.SortedIndex(const Index: Integer): Integer;
begin
  if (Index < 0) or (Index >= FCount) then
      Exit(-1);
  if Length(FSort) <> FCount then
      SortPrims;
  Result := FSort[Index];
end;

end.
