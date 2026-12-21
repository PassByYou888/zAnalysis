{ **************************************************************************** }
{                                                                              }
{  Z.DrawEngine.Coord3D.Scene - scene management for the software 3D system     }
{                                                                              }
{  Z.DrawEngine.Coord3D turns world points into 2D draw commands. It owns no    }
{  scene: every frame a caller has to push boxes, faces, lines, text and        }
{  pictures again, and nobody remembers where those objects are. This unit is   }
{  the missing half: a persistent node tree with 3D transforms, per node        }
{  culling, picking and a two pass flush on top of TCoord3DScene.               }
{                                                                              }
{  The 2D scene manager in Z.DrawEngine.Node keeps one matrix per node and      }
{  hands the camera to the root. A 3D scene cannot do that: the camera is a      }
{  projection, not a parent transform, so each node stores a full world matrix  }
{  and the projection happens once per frame inside the viewport.               }
{                                                                              }
{  Transform convention (same handedness as TCoord3DCamera):                    }
{                                                                              }
{    world := Translate(Position) * RotateY(Yaw) * RotateX(Pitch) *             }
{             RotateZ(Roll) * Scale(Scale)                                      }
{                                                                              }
{    Row major matrices, column vectors, p' = M * p, exactly like              }
{    Z.DrawEngine.Coord3D. A positive yaw therefore turns the object the same   }
{    way TCoord3DCamera.SetupOrbit walks the eye around its target, which is    }
{    what a reader expects when both sliders share one number.                  }
{                                                                              }
{  Two passes, because a 3D chart needs both:                                  }
{                                                                              }
{    c3lWorld   primitives go into a depth sorted TCoord3DScene, far to near;   }
{               this is the painter order the 3D system is built on.            }
{    c3lOverlay primitives go into a second scene flushed after the first, so   }
{               labels and callouts stay readable even behind geometry.        }
{                                                                              }
{  What this unit deliberately does not do:                                    }
{                                                                              }
{    - No per pixel depth buffer. The painter algorithm is per primitive, so    }
{      two interpenetrating faces cannot be resolved; build charts from         }
{      separated solids and the order is exact.                                 }
{    - No animation curves and no keyframes. Update(Dt) is a tick; a caller     }
{      writes its own easing, which keeps the node tree free of policy.         }
{    - No per pixel texture warp. The draw interface places a picture on a      }
{      rotated rectangle, so an oriented sheet is approximated; see             }
{      TC3NodePicture and its SubdivU/SubdivV for the piecewise workaround.     }
{    - No persistence. A scene is rebuilt by the code that owns the data.       }
{                                                                              }
{ **************************************************************************** }

unit Z.DrawEngine.Coord3D.Scene;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses SysUtils, Classes, Math,
  Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.UnicodeMixedLib,
  Z.Geometry2D, Z.Geometry3D, Z.DrawEngine, Z.DrawEngine.Coord3D;

type
  TC3Node = class;
  TC3NodeGroup = class;
  TC3SceneGraph = class;

  { Which flush pass a node belongs to. Overlay is drawn after the whole world
    pass, so a label never disappears behind a solid it annotates. }
  TC3Layer = (c3lWorld, c3lOverlay);

  { Optional trace sink, mirroring Z.DrawEngine.Node: the library never opens a
    file on its own, a host installs a sink when it wants the tree in its log. }
  TC3NodeLogEvent = procedure(const S: string) of object;

  TC3NodeEvent = procedure(N: TC3Node) of object;
  TC3NodeEmitEvent = procedure(N: TC3Node; S: TCoord3DScene) of object;

  { -------------------------------------------------------------------------- }
  { Local transform                                                             }
  { -------------------------------------------------------------------------- }

  { Position, yaw/pitch/roll in degrees, and a per axis scale. Kept as a record
    so a node can be copied or interpolated without touching the tree. }
  TC3Transform = record
    Position: TVec3;
    Yaw, Pitch, Roll: Single;
    Scale: TVec3;
    class function Identity: TC3Transform; static;
    class function At(const P: TVec3): TC3Transform; static;
    class function Yawed(const P: TVec3; const AYaw: Single): TC3Transform; static;
    { Same transform with the angles replaced, handy for orbiting parts. }
    function WithRotation(const AYaw, APitch, ARoll: Single): TC3Transform;
    function Matrix: TCoord3DMatrix;
  end;

  { -------------------------------------------------------------------------- }
  { Node                                                                        }
  { -------------------------------------------------------------------------- }

  { One node of the 3D scene tree.

    The base class is a pure transform node: it draws nothing, but children
    inherit its matrix, so it works as a pivot, a turntable or a group root.
    A subclass only has to answer three questions: how big am I, what do I draw,
    and (optionally) what do I do on a tick. }
  TC3Node = class(TCore_Object_Intermediate)
  private
    FName: string;
    FParent: TC3Node;
    FChildren: TList;
    FTransform: TC3Transform;
    FWorld: TCoord3DMatrix;
    FWorldValid: Boolean;
    FRadiusValid: Boolean;
    FCachedRadius: Single;
    FVisible: Boolean;
    FLayer: TC3Layer;
    FTag: Pointer;
    FGraph: TC3SceneGraph;
    function GetChildCount: Integer;
    function GetChild(const Index: Integer): TC3Node;
    function GetWorldPosition: TVec3;
    function GetWorldYaw: Single;
    function GetWorldScale: TVec3;
    function GetTfPosition: TVec3;
    function GetTfYaw: Single;
    function GetTfPitch: Single;
    function GetTfRoll: Single;
    function GetTfScale: TVec3;
    procedure SetParent(const Value: TC3Node);
    procedure SetVisible(const Value: Boolean);
    procedure SetPosition(const Value: TVec3);
    procedure SetYaw(const Value: Single);
    procedure SetPitch(const Value: Single);
    procedure SetRoll(const Value: Single);
    procedure SetScale(const Value: TVec3);
    procedure SetTransform(const Value: TC3Transform);
    procedure Invalidate;
    procedure EnsureWorld;
    procedure AssignGraph(const G: TC3SceneGraph);
  protected
    { Called once per tick, parent before children. }
    procedure DoUpdate(const Dt: Double); virtual;
    { Emit this node's own primitives. The manager already picked the scene from
      Layer, so a subclass never cares which pass it lands in. }
    procedure DoEmit(const AScene: TCoord3DScene); virtual;
    { Radius of this node's own geometry around its local origin, in local
      units. Zero means "no geometry", which also excludes it from picking. }
    function LocalRadius: Single; virtual;
    { Local offset of the geometry centre; a face drawn beside its pivot would
      otherwise be culled and picked at the wrong place. }
    function LocalCenter: TVec3; virtual;
  public
    constructor Create; reintroduce; virtual;
    destructor Destroy; override;

    { --- tree --- }
    { Attaches ADest under this node and returns it, so calls chain:
      Root.Add(Box).Add(Label). }
    function Add(ADest: TC3Node): TC3Node;
    procedure Remove(ADest: TC3Node; const FreeIt: Boolean = True);
    procedure Clear(const FreeChildren: Boolean = True);
    function Detach: TC3Node;
    function IndexOfChild(ADest: TC3Node): Integer;
    function Find(const AName: string): TC3Node;
    function FindByClass(const AClass: TClass): TC3Node;
    function Depth: Integer;
    function CountSubtree: Integer;
    function Root: TC3Node;

    { --- transforms --- }
    { Forces the world matrix chain up to date. Render and Emit do it for you;
      call it when you need the value outside a frame, for example to spawn a
      projectile at a muzzle that was moved this tick. }
    procedure SyncWorld;
    function WorldMatrix: TCoord3DMatrix;
    function LocalToWorld(const P: TVec3): TVec3;
    function WorldToLocal(const P: TVec3): TVec3;
    { Unit axes of this node in world space, taken from the matrix so the scale
      does not leak into a direction query. }
    function AxisRight: TVec3;
    function AxisUp: TVec3;
    function AxisForward: TVec3;
    function WorldCenter: TVec3;
    { Radius of the whole subtree around WorldPosition, in world units. Used by
      picking and by a host that wants to frame a group. }
    function BoundsRadius: Single;
    function OwnRadius: Single;

    { --- per frame --- }
    procedure Update(const Dt: Double);
    { Emits this node and its subtree into one scene, ignoring Layer. The
      manager does not use this path; it is here for a host that wants a node
      tree rendered into a scene of its own. }
    procedure Emit(const AScene: TCoord3DScene);
    { Emits only this node, after the manager decided the node survived culling. }
    procedure EmitSelf(const AScene: TCoord3DScene);

    function Describe: string;

    property Name: string read FName write FName;
    property Parent: TC3Node read FParent write SetParent;
    property ChildCount: Integer read GetChildCount;
    property Children[const Index: Integer]: TC3Node read GetChild;
    property Transform: TC3Transform read FTransform write SetTransform;
    { Convenience views of Transform. Delphi will not accept a sub-field of a
      record as a property specifier, so each one goes through a getter. }
    property Position: TVec3 read GetTfPosition write SetPosition;
    property Yaw: Single read GetTfYaw write SetYaw;
    property Pitch: Single read GetTfPitch write SetPitch;
    property Roll: Single read GetTfRoll write SetRoll;
    property Scale: TVec3 read GetTfScale write SetScale;
    property WorldPosition: TVec3 read GetWorldPosition;
    property WorldYaw: Single read GetWorldYaw;
    property WorldScale: TVec3 read GetWorldScale;
    property Visible: Boolean read FVisible write SetVisible;
    property Layer: TC3Layer read FLayer write FLayer;
    property Tag: Pointer read FTag write FTag;
    property Graph: TC3SceneGraph read FGraph;

    class var
      { Optional trace sink; nil keeps the library silent. }
      OnLog: TC3NodeLogEvent;
  end;

  { Empty transform node: pivot, group, turntable. Also the root type. }
  TC3NodeGroup = class(TC3Node)
  private
    FOnEmit: TC3NodeEmitEvent;
    FOnUpdate: TC3NodeEvent;
    FRadiusHint: Single;
  protected
    procedure DoUpdate(const Dt: Double); override;
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    { Escape hatch for a host that wants a custom drawing without a subclass. }
    property OnEmit: TC3NodeEmitEvent read FOnEmit write FOnEmit;
    property OnUpdate: TC3NodeEvent read FOnUpdate write FOnUpdate;
    { A group has no geometry of its own, so its radius is zero unless the host
      declares one; frame the group with BoundsRadius instead. }
    property RadiusHint: Single read FRadiusHint write FRadiusHint;
  end;

  { Box with six shaded faces and twelve edges. Unlike TCoord3DScene.AddBox this
    one is allowed to be rotated, so the eight corners are transformed here
    instead of asking the scene for an axis aligned box. }
  TC3NodeBox = class(TC3Node)
  private
    FSize: TVec3;
    FFill: TDEColor;
    FEdge: TDEColor;
    FDrawFill: Boolean;
    FEdgeWidth: Single;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    property Size: TVec3 read FSize write FSize;
    property Fill: TDEColor read FFill write FFill;
    property Edge: TDEColor read FEdge write FEdge;
    property DrawFill: Boolean read FDrawFill write FDrawFill;
    property EdgeWidth: Single read FEdgeWidth write FEdgeWidth;
  end;

  { Polygon in the node's local XY plane. A chart face, a wedge, an arrow head:
    points are local, the node matrix decides where the face ends up. }
  TC3NodeFace = class(TC3Node)
  private
    FPoints: array of TVec3;
    FFill: TDEColor;
    FEdge: TDEColor;
    FEdgeWidth: Single;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    procedure SetPoint(const Index: Integer; const P: TVec3);
    procedure SetPoints(const APoints: array of TVec3);
    property Fill: TDEColor read FFill write FFill;
    property Edge: TDEColor read FEdge write FEdge;
    property EdgeWidth: Single read FEdgeWidth write FEdgeWidth;
    function PointCount: Integer;
  end;

  { Open or closed polyline. }
  TC3NodeLine = class(TC3Node)
  private
    FPoints: array of TVec3;
    FClosed: Boolean;
    FColor: TDEColor;
    FLineWidth: Single;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    procedure SetPoints(const APoints: array of TVec3);
    property Closed: Boolean read FClosed write FClosed;
    property Color: TDEColor read FColor write FColor;
    property LineWidth: Single read FLineWidth write FLineWidth;
    function PointCount: Integer;
  end;

  { A single dot whose screen size follows the depth law. }
  TC3NodePoint = class(TC3Node)
  private
    FRadius: Single;
    FColor: TDEColor;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    property Radius: Single read FRadius write FRadius;
    property Color: TDEColor read FColor write FColor;
  end;

  { Billboard label anchored to a point. It always faces the eye, which is what
    makes a 3D chart of a bar with a number over it readable. }
  TC3NodeText = class(TC3Node)
  private
    FText: SystemString;
    FPixelSize: Single;
    FColor: TDEColor;
    FCenter: Boolean;
    FWorldRadius: Single;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    property Text: SystemString read FText write FText;
    property PixelSize: Single read FPixelSize write FPixelSize;
    property Color: TDEColor read FColor write FColor;
    property Center: Boolean read FCenter write FCenter;
    { A text has no natural world size; this is the sphere used for culling and
      picking. 0.4 world units is about one line at depth 8. }
    property WorldRadius: Single read FWorldRadius write FWorldRadius;
  end;

  { Picture on a quad. Billboard keeps it square to the eye; oriented mode puts
    the four corners through the node matrix and hands them to
    TCoord3DScene.AddPictureQuad.

    Worth knowing before relying on it: the draw interface can only place a
    picture on a rotated rectangle (TDrawEngineInterface.DrawPicture takes a
    TDE4V, a rect plus an angle), so TCoord3DScene.EmitPicture rebuilds a
    rectangle from the average of the two horizontal and the two vertical edge
    lengths. One cell therefore equals a rotated rectangle, an approximation of
    the true perspective trapezoid that only shows on strongly foreshortened
    faces. SubdivU/SubdivV above 1 split the picture into cells and give each
    cell its own averaged rectangle, which follows the trapezoid piecewise; the
    residual error falls with the cell size, never to zero. There is no per
    pixel texture warp in this pipeline. }
  TC3NodePicture = class(TC3Node)
  private
    FPicture: TCore_Object;
    FSour: TRectV2;
    FWidth, FHeight: Single;
    FAlpha: Single;
    FBillboard: Boolean;
    FSubdivU, FSubdivV: Integer;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    { Lifetime stays with the caller: one sheet is shared by every node using
      it, so the node must never free it. }
    property Picture: TCore_Object read FPicture write FPicture;
    property Sour: TRectV2 read FSour write FSour;
    property Width: Single read FWidth write FWidth;
    property Height: Single read FHeight write FHeight;
    property Alpha: Single read FAlpha write FAlpha;
    property Billboard: Boolean read FBillboard write FBillboard;
    { Cells across and down for oriented mode. 1 x 1 is one averaged rectangle;
      raise it to follow a steep perspective. Clamped to 1..32. }
    property SubdivU: Integer read FSubdivU write FSubdivU;
    property SubdivV: Integer read FSubdivV write FSubdivV;
  end;

  { Ground grid on the node's local XZ plane. Drawn as segments rather than
    TCoord3DScene.AddFloorGrid so the node transform (a tilted plane, a rotated
    chart floor) is honoured. }
  TC3NodeGrid = class(TC3Node)
  private
    FHalfSize: Single;
    FStep: Single;
    FColor: TDEColor;
    FLineWidth: Single;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    property HalfSize: Single read FHalfSize write FHalfSize;
    property Step: Single read FStep write FStep;
    property Color: TDEColor read FColor write FColor;
    property LineWidth: Single read FLineWidth write FLineWidth;
  end;

  { Three axis lines from the local origin, plus optional X/Y/Z labels. }
  TC3NodeAxes = class(TC3Node)
  private
    FLength: Single;
    FXColor, FYColor, FZColor: TDEColor;
    FLineWidth: Single;
    FShowLabels: Boolean;
  protected
    procedure DoEmit(const AScene: TCoord3DScene); override;
    function LocalRadius: Single; override;
  public
    constructor Create; override;
    property Length: Single read FLength write FLength;
    property XColor: TDEColor read FXColor write FXColor;
    property YColor: TDEColor read FYColor write FYColor;
    property ZColor: TDEColor read FZColor write FZColor;
    property LineWidth: Single read FLineWidth write FLineWidth;
    property ShowLabels: Boolean read FShowLabels write FShowLabels;
  end;

  { -------------------------------------------------------------------------- }
  { Scene graph                                                                 }
  { -------------------------------------------------------------------------- }

  { Owns the root node, one camera, one viewport and the two scenes.

    Render is the whole frame in one call: walk, cull, emit, sort, flush. Every
    number a caller needs afterwards (how many nodes were visited, culled and
    emitted) is kept here, so a test can assert the manager's decisions without
    a window. }
  TC3SceneGraph = class(TCore_Object_Intermediate)
  private
    FRoot: TC3NodeGroup;
    FCamera: TCoord3DCamera;
    FViewport: TCoord3DViewport;
    FWorld: TCoord3DScene;
    FOverlay: TCoord3DScene;
    FCullEnabled: Boolean;
    FVisited: Integer;
    FCulled: Integer;
    FEmitted: Integer;
    FOnEmitNode: TC3NodeEvent;
    procedure ApplySceneStyle(const S: TCoord3DScene);
    function SceneFor(const ALayer: TC3Layer): TCoord3DScene;
    function GetTotalPrims: Integer;
    procedure Walk(const N: TC3Node);
    function CullNode(const N: TC3Node): Boolean;
    function PickIn(const N: TC3Node; const P: TVec2; var BestDepth: Single): TC3Node;
    function RayPickIn(const N: TC3Node; const Origin, Dir: TVec3;
      var BestT: Single): TC3Node;
    procedure UpdateIn(const N: TC3Node; const Dt: Double);
  public
    constructor Create;
    destructor Destroy; override;

    { --- view --- }
    procedure SetViewport(const R: TRectV2);
    procedure SetViewSize(const W, H: Single);
    procedure SetCamera(const C: TCoord3DCamera);
    { Screen aligned eye at the origin looking down -Z: world space is view
      space, which is the cheapest way to lay out a chart page. }
    procedure SetupScreenAligned(const R: TRectV2; const AFieldOfView: Single = 45);
    procedure SetupOrbit(const R: TRectV2; const Target: TVec3;
      const YawDeg, PitchDeg, Radius, AFieldOfView: Single);

    { --- frame --- }
    { Clears both scenes, resets the counters and starts a frame. Render does it
      automatically; call it yourself only when you emit by hand. }
    procedure BeginFrame;
    { Walks the tree and emits into the two scenes without drawing. }
    procedure EmitAll;
    { EmitAll plus flush, world pass first and overlay pass second. }
    procedure Render(D: TDrawEngine);
    { EmitAll plus sort, no drawing: a test or a hit test can then read the
      painter order through World.PrimDepth / World.SortedIndex. }
    procedure SortOnly;
    procedure Update(const Dt: Double);

    { --- queries --- }
    { Front most visible node under a screen point, overlay before world. Nil
      when nothing carries geometry there. }
    function Pick(const P: TVec2): TC3Node;
    { Nearest node hit by the ray through a screen point. Unlike Pick this one
      is exact for a large sphere whose centre is off screen. }
    function PickRay(const P: TVec2): TC3Node;
    function ProjectPoint(const P: TVec3; out S: TVec2): Boolean;
    function Find(const AName: string): TC3Node;
    function FindByClass(const AClass: TClass): TC3Node;
    procedure Clear;

    property Root: TC3NodeGroup read FRoot;
    property Camera: TCoord3DCamera read FCamera write SetCamera;
    property Viewport: TCoord3DViewport read FViewport;
    { The depth sorted pass; read its diagnostics after SortOnly. }
    property World: TCoord3DScene read FWorld;
    { The pass drawn after the world one. }
    property Overlay: TCoord3DScene read FOverlay;
    { Nodes reached by the walk, including culled ones. }
    property Visited: Integer read FVisited;
    property Culled: Integer read FCulled;
    { Nodes the walk let through to emit. A group counts here as well even though
      it owns no geometry, so this is a tree statistic, not a primitive count. }
    property Emitted: Integer read FEmitted;
    { Primitives actually sitting in both passes after the last emit, which is the
      only honest primitive count: World.Count alone hides overlay labels. }
    property Prims: Integer read GetTotalPrims;
    { Culling is on by default; a stress test turns it off to compare counts. }
    property CullEnabled: Boolean read FCullEnabled write FCullEnabled;
    { Fires for every node the walk emits, useful for a host that mirrors the
      scene into its own structure. }
    property OnEmitNode: TC3NodeEvent read FOnEmitNode write FOnEmitNode;
  end;
procedure C3SceneLog(const S: string);

{ ---------------------------------------------------------------------------- }
{ Matrix helpers missing from the projection unit                               }
{ ---------------------------------------------------------------------------- }
{ Z.DrawEngine.Coord3D ships identity/translate/scale/lookat because that is
  all a camera needs. A scene graph also needs rotations, an inverse and a
  scale measure, so they live here and stay out of the projection unit. A
  function belongs outside the type block: inside it the compiler reads the
  name as a type and every following class declaration fails. }

function C3SMatRotateX(const Deg: Single): TCoord3DMatrix;
function C3SMatRotateY(const Deg: Single): TCoord3DMatrix;
function C3SMatRotateZ(const Deg: Single): TCoord3DMatrix;
function C3SMatApplyPoint(const M: TCoord3DMatrix; const P: TVec3): TVec3;
{ Direction only: the translation column is ignored. }
function C3SMatApplyDir(const M: TCoord3DMatrix; const P: TVec3): TVec3;
{ Largest absolute axis scale, the factor between a local radius and the radius
  the same object covers on screen. }
function C3SMatMaxScale(const M: TCoord3DMatrix): Single;
{ Inverse of a translate/rotate/scale matrix. Returns identity when the matrix
  is singular, so a caller can test the result instead of dividing by zero. }
function C3SMatInverseAffine(const M: TCoord3DMatrix): TCoord3DMatrix;

function C3SMax(const A, B: Single): Single;
function C3SMin(const A, B: Single): Single;

implementation

procedure C3SceneLog(const S: string);
begin
  if Assigned(TC3Node.OnLog) then
      TC3Node.OnLog(S);
end;

{ ---------------------------------------------------------------------------- }
{ Small maths                                                                  }
{ ---------------------------------------------------------------------------- }

function C3SMax(const A, B: Single): Single;
begin
  if A > B then
      Result := A
  else
      Result := B;
end;

function C3SMin(const A, B: Single): Single;
begin
  if A < B then
      Result := A
  else
      Result := B;
end;

function C3SMatRotateX(const Deg: Single): TCoord3DMatrix;
var
  R, C, S: Single;
begin
  R := Deg * Pi / 180;
  C := Cos(R);
  S := Sin(R);
  Result := C3DMatIdentity;
  Result[1, 1] := C;
  Result[1, 2] := -S;
  Result[2, 1] := S;
  Result[2, 2] := C;
end;

function C3SMatRotateY(const Deg: Single): TCoord3DMatrix;
var
  R, C, S: Single;
begin
  R := Deg * Pi / 180;
  C := Cos(R);
  S := Sin(R);
  Result := C3DMatIdentity;
  Result[0, 0] := C;
  Result[0, 2] := S;
  Result[2, 0] := -S;
  Result[2, 2] := C;
end;

function C3SMatRotateZ(const Deg: Single): TCoord3DMatrix;
var
  R, C, S: Single;
begin
  R := Deg * Pi / 180;
  C := Cos(R);
  S := Sin(R);
  Result := C3DMatIdentity;
  Result[0, 0] := C;
  Result[0, 1] := -S;
  Result[1, 0] := S;
  Result[1, 1] := C;
end;

function C3SMatApplyPoint(const M: TCoord3DMatrix; const P: TVec3): TVec3;
var
  W: Single;
begin
  Result := C3DMatApply(M, P, W);
end;

function C3SMatApplyDir(const M: TCoord3DMatrix; const P: TVec3): TVec3;
begin
  Result[0] := M[0, 0] * P[0] + M[0, 1] * P[1] + M[0, 2] * P[2];
  Result[1] := M[1, 0] * P[0] + M[1, 1] * P[1] + M[1, 2] * P[2];
  Result[2] := M[2, 0] * P[0] + M[2, 1] * P[1] + M[2, 2] * P[2];
end;

function C3SMatMaxScale(const M: TCoord3DMatrix): Single;
var
  SX, SY, SZ: Single;
begin
  { Column lengths, not the diagonal: a rotation would otherwise shrink the
    measured radius and cull a box that is still on screen. }
  SX := Sqrt(M[0, 0] * M[0, 0] + M[1, 0] * M[1, 0] + M[2, 0] * M[2, 0]);
  SY := Sqrt(M[0, 1] * M[0, 1] + M[1, 1] * M[1, 1] + M[2, 1] * M[2, 1]);
  SZ := Sqrt(M[0, 2] * M[0, 2] + M[1, 2] * M[1, 2] + M[2, 2] * M[2, 2]);
  Result := C3SMax(SX, C3SMax(SY, SZ));
end;

function C3SMatInverseAffine(const M: TCoord3DMatrix): TCoord3DMatrix;
var
  A, B, C, D, E, F, G, H, I: Single;
  Det: Single;
  T: TVec3;
begin
  { Inverse of the upper 3x3, then rotate the translation back. A depth sorted
    chart never needs the full 4x4 inverse; a singular matrix (a zero axis in
    Scale) is reported as identity so the caller can test for it. }
  A := M[0, 0]; B := M[0, 1]; C := M[0, 2];
  D := M[1, 0]; E := M[1, 1]; F := M[1, 2];
  G := M[2, 0]; H := M[2, 1]; I := M[2, 2];
  Det := A * (E * I - F * H) - B * (D * I - F * G) + C * (D * H - E * G);
  if Abs(Det) <= Coord3DNearEpsilon then
    begin
      Result := C3DMatIdentity;
      Exit;
    end;
  Det := 1 / Det;
  Result := C3DMatIdentity;
  Result[0, 0] := (E * I - F * H) * Det;
  Result[0, 1] := (C * H - B * I) * Det;
  Result[0, 2] := (B * F - C * E) * Det;
  Result[1, 0] := (F * G - D * I) * Det;
  Result[1, 1] := (A * I - C * G) * Det;
  Result[1, 2] := (C * D - A * F) * Det;
  Result[2, 0] := (D * H - E * G) * Det;
  Result[2, 1] := (B * G - A * H) * Det;
  Result[2, 2] := (A * E - B * D) * Det;
  T := C3D(M[0, 3], M[1, 3], M[2, 3]);
  T := C3SMatApplyDir(Result, T);
  Result[0, 3] := -T[0];
  Result[1, 3] := -T[1];
  Result[2, 3] := -T[2];
end;

{ ---------------------------------------------------------------------------- }
{ TC3Transform                                                                 }
{ ---------------------------------------------------------------------------- }

class function TC3Transform.Identity: TC3Transform;
begin
  Result.Position := C3DZero;
  Result.Yaw := 0;
  Result.Pitch := 0;
  Result.Roll := 0;
  Result.Scale := C3D(1, 1, 1);
end;

class function TC3Transform.At(const P: TVec3): TC3Transform;
begin
  Result := TC3Transform.Identity;
  Result.Position := P;
end;

class function TC3Transform.Yawed(const P: TVec3; const AYaw: Single): TC3Transform;
begin
  Result := TC3Transform.Identity;
  Result.Position := P;
  Result.Yaw := AYaw;
end;

function TC3Transform.WithRotation(const AYaw, APitch, ARoll: Single): TC3Transform;
begin
  Result := Self;
  Result.Yaw := AYaw;
  Result.Pitch := APitch;
  Result.Roll := ARoll;
end;

function TC3Transform.Matrix: TCoord3DMatrix;
var
  M: TCoord3DMatrix;
begin
  { world = T * Ry * Rx * Rz * S. Yaw is the outermost rotation on purpose: a
    turntable spins a whole assembly, then the assembly leans, then each part
    rolls, which is the order the eye expects on a chart pedestal. }
  M := C3DMatTranslate(Position);
  M := C3DMatMul(M, C3SMatRotateY(Yaw));
  M := C3DMatMul(M, C3SMatRotateX(Pitch));
  M := C3DMatMul(M, C3SMatRotateZ(Roll));
  M := C3DMatMul(M, C3DMatScale(Scale[0], Scale[1], Scale[2]));
  Result := M;
end;

{ ---------------------------------------------------------------------------- }
{ TC3Node                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TC3Node.Create;
begin
  inherited Create;
  FName := '';
  FParent := nil;
  FChildren := TList.Create;
  FTransform := TC3Transform.Identity;
  FWorld := C3DMatIdentity;
  FWorldValid := True;
  FRadiusValid := False;
  FCachedRadius := 0;
  FVisible := True;
  FLayer := c3lWorld;
  FTag := nil;
  FGraph := nil;
end;

destructor TC3Node.Destroy;
begin
  Clear(True);
  FreeAndNil(FChildren);
  if FParent <> nil then
      FParent.Remove(Self, False);
  inherited Destroy;
end;

function TC3Node.GetChildCount: Integer;
begin
  Result := FChildren.Count;
end;

function TC3Node.GetChild(const Index: Integer): TC3Node;
begin
  if (Index < 0) or (Index >= FChildren.Count) then
      Result := nil
  else
      Result := TC3Node(FChildren[Index]);
end;

function TC3Node.GetWorldPosition: TVec3;
begin
  EnsureWorld;
  Result := C3D(FWorld[0, 3], FWorld[1, 3], FWorld[2, 3]);
end;

function TC3Node.GetWorldYaw: Single;
var
  F, R: TVec3;
begin
  EnsureWorld;
  F := AxisForward;
  R := AxisRight;
  Result := ArcTan2(F[0], -F[2]) * 180 / Pi;
  if (Abs(F[0]) < 1E-6) and (Abs(F[2]) < 1E-6) then
      Result := ArcTan2(R[2], R[0]) * 180 / Pi;
end;

function TC3Node.GetTfPosition: TVec3;
begin
  Result := FTransform.Position;
end;

function TC3Node.GetTfYaw: Single;
begin
  Result := FTransform.Yaw;
end;

function TC3Node.GetTfPitch: Single;
begin
  Result := FTransform.Pitch;
end;

function TC3Node.GetTfRoll: Single;
begin
  Result := FTransform.Roll;
end;

function TC3Node.GetTfScale: TVec3;
begin
  Result := FTransform.Scale;
end;

function TC3Node.GetWorldScale: TVec3;
begin
  EnsureWorld;
  Result := C3D(
    Sqrt(FWorld[0, 0] * FWorld[0, 0] + FWorld[1, 0] * FWorld[1, 0] + FWorld[2, 0] * FWorld[2, 0]),
    Sqrt(FWorld[0, 1] * FWorld[0, 1] + FWorld[1, 1] * FWorld[1, 1] + FWorld[2, 1] * FWorld[2, 1]),
    Sqrt(FWorld[0, 2] * FWorld[0, 2] + FWorld[1, 2] * FWorld[1, 2] + FWorld[2, 2] * FWorld[2, 2]));
end;

procedure TC3Node.SetParent(const Value: TC3Node);
begin
  { Setting the parent detaches from the old one without freeing, which is the
    only way to re-parent a live node safely. }
  if Value = FParent then
      Exit;
  if FParent <> nil then
      FParent.Remove(Self, False);
  if Value <> nil then
      Value.Add(Self);
end;

procedure TC3Node.SetVisible(const Value: Boolean);
begin
  FVisible := Value;
end;

procedure TC3Node.SetPosition(const Value: TVec3);
begin
  if (FTransform.Position[0] = Value[0]) and (FTransform.Position[1] = Value[1]) and
    (FTransform.Position[2] = Value[2]) then
      Exit;
  FTransform.Position := Value;
  Invalidate;
end;

procedure TC3Node.SetYaw(const Value: Single);
begin
  if FTransform.Yaw = Value then
      Exit;
  FTransform.Yaw := Value;
  Invalidate;
end;

procedure TC3Node.SetPitch(const Value: Single);
begin
  if FTransform.Pitch = Value then
      Exit;
  FTransform.Pitch := Value;
  Invalidate;
end;

procedure TC3Node.SetRoll(const Value: Single);
begin
  if FTransform.Roll = Value then
      Exit;
  FTransform.Roll := Value;
  Invalidate;
end;

procedure TC3Node.SetScale(const Value: TVec3);
begin
  if (FTransform.Scale[0] = Value[0]) and (FTransform.Scale[1] = Value[1]) and
    (FTransform.Scale[2] = Value[2]) then
      Exit;
  FTransform.Scale := Value;
  Invalidate;
end;

procedure TC3Node.SetTransform(const Value: TC3Transform);
var
  Old: TC3Transform;
begin
  Old := FTransform;
  FTransform := Value;
  if (Old.Position[0] <> Value.Position[0]) or (Old.Position[1] <> Value.Position[1]) or
    (Old.Position[2] <> Value.Position[2]) or (Old.Yaw <> Value.Yaw) or
    (Old.Pitch <> Value.Pitch) or (Old.Roll <> Value.Roll) or
    (Old.Scale[0] <> Value.Scale[0]) or (Old.Scale[1] <> Value.Scale[1]) or
    (Old.Scale[2] <> Value.Scale[2]) then
      Invalidate;
end;

procedure TC3Node.Invalidate;
var
  i: Integer;
begin
  FWorldValid := False;
  FRadiusValid := False;
  { Children cache their world matrix through this node, so they are stale too.
    Plain recursion: a 3D chart is dozens of nodes, not millions. }
  for i := 0 to FChildren.Count - 1 do
      TC3Node(FChildren[i]).Invalidate;
end;

procedure TC3Node.EnsureWorld;
var
  Local: TCoord3DMatrix;
begin
  if FWorldValid then
      Exit;
  Local := FTransform.Matrix;
  if FParent = nil then
      FWorld := Local
  else
    begin
      FParent.EnsureWorld;
      { C3DMatMul applies the right operand first, so parent * local walks the
        point through the local frame and then through every ancestor. }
      FWorld := C3DMatMul(FParent.FWorld, Local);
    end;
  FWorldValid := True;
end;

function TC3Node.Add(ADest: TC3Node): TC3Node;
begin
  Result := ADest;
  if ADest = nil then
      Exit;
  if ADest.FParent = Self then
      Exit;
  if ADest.FParent <> nil then
      ADest.FParent.Remove(ADest, False);
  ADest.FParent := Self;
  FChildren.Add(ADest);
  { The whole subtree joins this graph, so N.Graph is never a stale pointer for
    a deep child either. }
  ADest.AssignGraph(FGraph);
  ADest.Invalidate;
end;

procedure TC3Node.Remove(ADest: TC3Node; const FreeIt: Boolean);
var
  Idx: Integer;
begin
  if ADest = nil then
      Exit;
  Idx := FChildren.IndexOf(ADest);
  if Idx < 0 then
      Exit;
  FChildren.Delete(Idx);
  ADest.FParent := nil;
  ADest.AssignGraph(nil);
  if FreeIt then
      ADest.Free;
end;

procedure TC3Node.Clear(const FreeChildren: Boolean);
var
  i: Integer;
  N: TC3Node;
begin
  if FreeChildren then
    begin
      { Backwards: Free removes itself from FChildren through the destructor. }
      for i := FChildren.Count - 1 downto 0 do
        begin
          N := TC3Node(FChildren[i]);
          N.FParent := nil;
          N.AssignGraph(nil);
          N.Free;
        end;
      FChildren.Clear;
    end
  else
    begin
      for i := 0 to FChildren.Count - 1 do
        begin
          TC3Node(FChildren[i]).FParent := nil;
          TC3Node(FChildren[i]).AssignGraph(nil);
        end;
      FChildren.Clear;
    end;
end;

function TC3Node.Detach: TC3Node;
begin
  if FParent <> nil then
      FParent.Remove(Self, False);
  Result := Self;
end;

function TC3Node.IndexOfChild(ADest: TC3Node): Integer;
begin
  Result := FChildren.IndexOf(ADest);
end;

function TC3Node.Find(const AName: string): TC3Node;
var
  i: Integer;
  Hit: TC3Node;
begin
  Result := nil;
  if SameText(FName, AName) then
    begin
      Result := Self;
      Exit;
    end;
  for i := 0 to FChildren.Count - 1 do
    begin
      Hit := TC3Node(FChildren[i]).Find(AName);
      if Hit <> nil then
        begin
          Result := Hit;
          Exit;
        end;
    end;
end;

function TC3Node.FindByClass(const AClass: TClass): TC3Node;
var
  i: Integer;
  Hit: TC3Node;
begin
  Result := nil;
  if (AClass <> nil) and (Self is AClass) then
    begin
      Result := Self;
      Exit;
    end;
  for i := 0 to FChildren.Count - 1 do
    begin
      Hit := TC3Node(FChildren[i]).FindByClass(AClass);
      if Hit <> nil then
        begin
          Result := Hit;
          Exit;
        end;
    end;
end;

function TC3Node.Depth: Integer;
var
  N: TC3Node;
begin
  Result := 0;
  N := FParent;
  while N <> nil do
    begin
      Inc(Result);
      N := N.FParent;
    end;
end;

function TC3Node.CountSubtree: Integer;
var
  i: Integer;
begin
  Result := 1;
  for i := 0 to FChildren.Count - 1 do
      Inc(Result, TC3Node(FChildren[i]).CountSubtree);
end;

function TC3Node.Root: TC3Node;
begin
  Result := Self;
  while Result.FParent <> nil do
      Result := Result.FParent;
end;

procedure TC3Node.SyncWorld;
begin
  EnsureWorld;
end;

function TC3Node.WorldMatrix: TCoord3DMatrix;
begin
  EnsureWorld;
  Result := FWorld;
end;

function TC3Node.LocalToWorld(const P: TVec3): TVec3;
begin
  EnsureWorld;
  Result := C3SMatApplyPoint(FWorld, P);
end;

function TC3Node.WorldToLocal(const P: TVec3): TVec3;
var
  Inv: TCoord3DMatrix;
begin
  EnsureWorld;
  Inv := C3SMatInverseAffine(FWorld);
  Result := C3SMatApplyPoint(Inv, P);
end;

function TC3Node.AxisRight: TVec3;
begin
  EnsureWorld;
  Result := C3DNormalize(C3D(FWorld[0, 0], FWorld[1, 0], FWorld[2, 0]));
end;

function TC3Node.AxisUp: TVec3;
begin
  EnsureWorld;
  Result := C3DNormalize(C3D(FWorld[0, 1], FWorld[1, 1], FWorld[2, 1]));
end;

function TC3Node.AxisForward: TVec3;
begin
  EnsureWorld;
  Result := C3DNormalize(C3D(FWorld[0, 2], FWorld[1, 2], FWorld[2, 2]));
end;

function TC3Node.LocalRadius: Single;
begin
  Result := 0;
end;

function TC3Node.LocalCenter: TVec3;
begin
  Result := C3DZero;
end;

function TC3Node.WorldCenter: TVec3;
begin
  EnsureWorld;
  Result := C3SMatApplyPoint(FWorld, LocalCenter);
end;

function TC3Node.OwnRadius: Single;
begin
  EnsureWorld;
  Result := LocalRadius * C3SMatMaxScale(FWorld);
end;

function TC3Node.BoundsRadius: Single;
var
  i: Integer;
  Child: TC3Node;
  D, R: Single;
  Here: TVec3;
begin
  EnsureWorld;
  if FRadiusValid then
    begin
      Result := FCachedRadius;
      Exit;
    end;
  R := OwnRadius;
  Here := C3D(FWorld[0, 3], FWorld[1, 3], FWorld[2, 3]);
  for i := 0 to FChildren.Count - 1 do
    begin
      Child := TC3Node(FChildren[i]);
      { Distance from this node's origin to the child's centre plus the child's
        own subtree radius: a conservative sphere, never too small. }
      D := C3DLength(C3DSub(Child.WorldCenter, Here));
      R := C3SMax(R, D + Child.BoundsRadius);
    end;
  FCachedRadius := R;
  FRadiusValid := True;
  Result := R;
end;

procedure TC3Node.AssignGraph(const G: TC3SceneGraph);
var
  i: Integer;
begin
  FGraph := G;
  for i := 0 to FChildren.Count - 1 do
      TC3Node(FChildren[i]).AssignGraph(G);
end;

procedure TC3Node.DoUpdate(const Dt: Double);
begin
end;

procedure TC3Node.DoEmit(const AScene: TCoord3DScene);
begin
end;

procedure TC3Node.Update(const Dt: Double);
var
  i: Integer;
begin
  DoUpdate(Dt);
  for i := 0 to FChildren.Count - 1 do
      TC3Node(FChildren[i]).Update(Dt);
end;

procedure TC3Node.EmitSelf(const AScene: TCoord3DScene);
begin
  if FVisible then
      DoEmit(AScene);
end;

procedure TC3Node.Emit(const AScene: TCoord3DScene);
var
  i: Integer;
begin
  if not FVisible then
      Exit;
  DoEmit(AScene);
  for i := 0 to FChildren.Count - 1 do
      TC3Node(FChildren[i]).Emit(AScene);
end;

function TC3Node.Describe: string;
var
  P: TVec3;
begin
  P := WorldPosition;
  Result := Format('%s[%s] pos=(%.2f,%.2f,%.2f) yaw=%.1f scale=%.2f r=%.2f',
    [ClassName, FName, P[0], P[1], P[2], WorldYaw, C3SMatMaxScale(WorldMatrix), BoundsRadius]);
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeGroup                                                                 }
{ ---------------------------------------------------------------------------- }

procedure TC3NodeGroup.DoUpdate(const Dt: Double);
begin
  inherited DoUpdate(Dt);
  if Assigned(FOnUpdate) then
      FOnUpdate(Self);
end;

procedure TC3NodeGroup.DoEmit(const AScene: TCoord3DScene);
begin
  inherited DoEmit(AScene);
  if Assigned(FOnEmit) then
      FOnEmit(Self, AScene);
end;

function TC3NodeGroup.LocalRadius: Single;
begin
  Result := FRadiusHint;
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeBox                                                                   }
{ ---------------------------------------------------------------------------- }

constructor TC3NodeBox.Create;
begin
  inherited Create;
  FSize := C3D(1, 1, 1);
  FFill := C3DColor(0.35, 0.55, 0.80, 0.95);
  FEdge := C3DColor(0.85, 0.92, 1.0, 0.85);
  FDrawFill := True;
  FEdgeWidth := 1.2;
end;

function TC3NodeBox.LocalRadius: Single;
begin
  Result := 0.5 * Sqrt(FSize[0] * FSize[0] + FSize[1] * FSize[1] + FSize[2] * FSize[2]);
end;

procedure TC3NodeBox.DoEmit(const AScene: TCoord3DScene);
const
  { Six quads over the eight corners, wound outwards. AddFace normalises the
    winding before filling, so a viewer inside the box still sees solid faces. }
  FaceIndex: array [0 .. 5, 0 .. 3] of Integer =
    ((0, 1, 2, 3), (7, 6, 5, 4), (0, 4, 5, 1), (1, 5, 6, 2),
     (2, 6, 7, 3), (3, 7, 4, 0));
  EdgeIndex: array [0 .. 11, 0 .. 1] of Integer =
    ((0, 1), (1, 2), (2, 3), (3, 0), (4, 5), (5, 6),
     (6, 7), (7, 4), (0, 4), (1, 5), (2, 6), (3, 7));
var
  Corner: array [0 .. 7] of TVec3;
  Quad: array [0 .. 3] of TVec3;
  i, k: Integer;
  HX, HY, HZ: Single;
begin
  EnsureWorld;
  HX := FSize[0] * 0.5;
  HY := FSize[1] * 0.5;
  HZ := FSize[2] * 0.5;
  Corner[0] := C3D(-HX, HY, -HZ);
  Corner[1] := C3D(HX, HY, -HZ);
  Corner[2] := C3D(HX, -HY, -HZ);
  Corner[3] := C3D(-HX, -HY, -HZ);
  Corner[4] := C3D(-HX, HY, HZ);
  Corner[5] := C3D(HX, HY, HZ);
  Corner[6] := C3D(HX, -HY, HZ);
  Corner[7] := C3D(-HX, -HY, HZ);
  for i := 0 to 7 do
      Corner[i] := C3SMatApplyPoint(FWorld, Corner[i]);

  if FDrawFill then
    for i := 0 to 5 do
      begin
        for k := 0 to 3 do
            Quad[k] := Corner[FaceIndex[i, k]];
        AScene.AddFace(Quad, FFill, FEdge, FEdgeWidth);
      end;

  if (FEdge[3] > 0) and (FEdgeWidth > 0) then
    for i := 0 to 11 do
        AScene.AddSegment(corner[EdgeIndex[i, 0]], corner[EdgeIndex[i, 1]],
          FEdge, FEdgeWidth);
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeFace                                                                  }
{ ---------------------------------------------------------------------------- }

procedure TC3NodeFace.SetPoint(const Index: Integer; const P: TVec3);
begin
  if (Index < 0) or (Index >= Length(FPoints)) then
      Exit;
  FPoints[Index] := P;
  Invalidate;
end;

procedure TC3NodeFace.SetPoints(const APoints: array of TVec3);
var
  i: Integer;
begin
  SetLength(FPoints, Length(APoints));
  for i := 0 to High(APoints) do
      FPoints[i] := APoints[i];
  Invalidate;
end;

function TC3NodeFace.PointCount: Integer;
begin
  Result := Length(FPoints);
end;

function TC3NodeFace.LocalRadius: Single;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FPoints) do
      Result := C3SMax(Result, C3DLength(FPoints[i]));
end;

procedure TC3NodeFace.DoEmit(const AScene: TCoord3DScene);
var
  i: Integer;
  W: array of TVec3;
begin
  if Length(FPoints) < 3 then
      Exit;
  SetLength(W, Length(FPoints));
  for i := 0 to High(FPoints) do
      W[i] := C3SMatApplyPoint(WorldMatrix, FPoints[i]);
  AScene.AddFace(W, FFill, FEdge, FEdgeWidth);
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeLine                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TC3NodeLine.Create;
begin
  inherited Create;
  FClosed := False;
  FColor := C3DColor(0.70, 0.85, 1.0, 1);
  FLineWidth := 1.2;
end;

procedure TC3NodeLine.SetPoints(const APoints: array of TVec3);
var
  i: Integer;
begin
  SetLength(FPoints, Length(APoints));
  for i := 0 to High(APoints) do
      FPoints[i] := APoints[i];
  Invalidate;
end;

function TC3NodeLine.PointCount: Integer;
begin
  Result := Length(FPoints);
end;

function TC3NodeLine.LocalRadius: Single;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FPoints) do
      Result := C3SMax(Result, C3DLength(FPoints[i]));
end;

procedure TC3NodeLine.DoEmit(const AScene: TCoord3DScene);
var
  i: Integer;
  W: array of TVec3;
begin
  if Length(FPoints) < 2 then
      Exit;
  SetLength(W, Length(FPoints));
  for i := 0 to High(FPoints) do
      W[i] := C3SMatApplyPoint(WorldMatrix, FPoints[i]);
  AScene.AddPolyline(W, FClosed, FColor, FLineWidth);
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodePoint                                                                 }
{ ---------------------------------------------------------------------------- }

constructor TC3NodePoint.Create;
begin
  inherited Create;
  FRadius := 0.08;
  FColor := C3DColor(1, 0.9, 0.4, 1);
end;

function TC3NodePoint.LocalRadius: Single;
begin
  Result := FRadius;
end;

procedure TC3NodePoint.DoEmit(const AScene: TCoord3DScene);
begin
  AScene.AddPoint(WorldPosition, FRadius * C3SMatMaxScale(WorldMatrix), FColor);
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeText                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TC3NodeText.Create;
begin
  inherited Create;
  FText := '';
  FPixelSize := 12;
  FColor := C3DColor(0.92, 0.95, 1.0, 1);
  FCenter := True;
  FWorldRadius := 0.4;
end;

function TC3NodeText.LocalRadius: Single;
begin
  Result := FWorldRadius;
end;

procedure TC3NodeText.DoEmit(const AScene: TCoord3DScene);
begin
  if FText = '' then
      Exit;
  AScene.AddText(FText, WorldPosition, FPixelSize, FColor, FCenter);
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodePicture                                                               }
{ ---------------------------------------------------------------------------- }

constructor TC3NodePicture.Create;
begin
  inherited Create;
  FPicture := nil;
  FSour := RectV2(0, 0, 1, 1);
  FWidth := 1;
  FHeight := 1;
  FAlpha := 1;
  FBillboard := True;
  { One cell by default: the cheapest path, and the one that matches what a
    plain rotated rectangle can do. }
  FSubdivU := 1;
  FSubdivV := 1;
end;

function TC3NodePicture.LocalRadius: Single;
begin
  Result := 0.5 * Sqrt(FWidth * FWidth + FHeight * FHeight);
end;

procedure TC3NodePicture.DoEmit(const AScene: TCoord3DScene);
var
  SX, SY: Single;
  Quad: array [0 .. 3] of TVec3;
  M: TCoord3DMatrix;
  NU, NV, IU, IV: Integer;
  U0, U1, V0, V1, X0, X1, Y0, Y1: Single;
  Sub: TRectV2;
begin
  if FPicture = nil then
      Exit;
  { Column lengths, so a rotated node keeps its picture square instead of
    inheriting a diagonal measurement. }
  EnsureWorld;
  SX := Sqrt(FWorld[0, 0] * FWorld[0, 0] + FWorld[1, 0] * FWorld[1, 0] +
    FWorld[2, 0] * FWorld[2, 0]);
  SY := Sqrt(FWorld[0, 1] * FWorld[0, 1] + FWorld[1, 1] * FWorld[1, 1] +
    FWorld[2, 1] * FWorld[2, 1]);
  if FBillboard then
      AScene.AddPicture(FPicture, FSour, WorldPosition, FWidth * SX, FHeight * SY,
        0, FAlpha, True)
  else
    begin
      M := WorldMatrix;
      NU := FSubdivU;
      NV := FSubdivV;
      if NU < 1 then
          NU := 1
      else if NU > 32 then
          NU := 32;
      if NV < 1 then
          NV := 1
      else if NV > 32 then
          NV := 32;
      if (NU = 1) and (NV = 1) then
        begin
          { One cell: the four corners of the sheet, so the scene averages its
            edges the same way it did before subdivision existed. }
          Quad[0] := C3SMatApplyPoint(M, C3D(-FWidth * 0.5, FHeight * 0.5, 0));
          Quad[1] := C3SMatApplyPoint(M, C3D(FWidth * 0.5, FHeight * 0.5, 0));
          Quad[2] := C3SMatApplyPoint(M, C3D(FWidth * 0.5, -FHeight * 0.5, 0));
          Quad[3] := C3SMatApplyPoint(M, C3D(-FWidth * 0.5, -FHeight * 0.5, 0));
          AScene.AddPictureQuad(FPicture, FSour, Quad, FAlpha);
        end
      else
        for IV := 0 to NV - 1 do
          for IU := 0 to NU - 1 do
            begin
              U0 := IU / NU;
              U1 := (IU + 1) / NU;
              V0 := IV / NV;
              V1 := (IV + 1) / NV;
              { Local x runs left to right, local y runs top to bottom, so the
                cell keeps the same corner order the single quad uses. }
              X0 := -FWidth * 0.5 + FWidth * U0;
              X1 := -FWidth * 0.5 + FWidth * U1;
              Y0 := FHeight * 0.5 - FHeight * V0;
              Y1 := FHeight * 0.5 - FHeight * V1;
              Quad[0] := C3SMatApplyPoint(M, C3D(X0, Y0, 0));
              Quad[1] := C3SMatApplyPoint(M, C3D(X1, Y0, 0));
              Quad[2] := C3SMatApplyPoint(M, C3D(X1, Y1, 0));
              Quad[3] := C3SMatApplyPoint(M, C3D(X0, Y1, 0));
              { The cell samples its own slice of the sheet, otherwise every
                cell would repeat the whole picture. }
              Sub := RectV2(
                FSour[0, 0] + (FSour[1, 0] - FSour[0, 0]) * U0,
                FSour[0, 1] + (FSour[1, 1] - FSour[0, 1]) * V0,
                FSour[0, 0] + (FSour[1, 0] - FSour[0, 0]) * U1,
                FSour[0, 1] + (FSour[1, 1] - FSour[0, 1]) * V1);
              AScene.AddPictureQuad(FPicture, Sub, Quad, FAlpha);
            end;
    end;
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeGrid                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TC3NodeGrid.Create;
begin
  inherited Create;
  FHalfSize := 5;
  FStep := 1;
  FColor := C3DColor(0.25, 0.32, 0.40, 0.6);
  FLineWidth := 1;
end;

function TC3NodeGrid.LocalRadius: Single;
begin
  Result := FHalfSize * 1.41421356;
end;

procedure TC3NodeGrid.DoEmit(const AScene: TCoord3DScene);
var
  M: TCoord3DMatrix;
  Count, i: Integer;
  T: Single;
  A, B: TVec3;
begin
  if (FStep <= 0) or (FHalfSize <= 0) then
      Exit;
  M := WorldMatrix;
  Count := Trunc(FHalfSize / FStep);
  for i := -Count to Count do
    begin
      T := i * FStep;
      A := C3SMatApplyPoint(M, C3D(T, 0, -FHalfSize));
      B := C3SMatApplyPoint(M, C3D(T, 0, FHalfSize));
      AScene.AddSegment(A, B, FColor, FLineWidth);
      A := C3SMatApplyPoint(M, C3D(-FHalfSize, 0, T));
      B := C3SMatApplyPoint(M, C3D(FHalfSize, 0, T));
      AScene.AddSegment(A, B, FColor, FLineWidth);
    end;
end;

{ ---------------------------------------------------------------------------- }
{ TC3NodeAxes                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TC3NodeAxes.Create;
begin
  inherited Create;
  FLength := 2;
  FXColor := C3DColor(1.0, 0.35, 0.45, 1);
  FYColor := C3DColor(0.45, 1.0, 0.55, 1);
  FZColor := C3DColor(0.35, 0.70, 1.0, 1);
  FLineWidth := 2;
  FShowLabels := True;
end;

function TC3NodeAxes.LocalRadius: Single;
begin
  Result := FLength;
end;

procedure TC3NodeAxes.DoEmit(const AScene: TCoord3DScene);
var
  M: TCoord3DMatrix;
  O, X, Y, Z: TVec3;
begin
  M := WorldMatrix;
  O := C3SMatApplyPoint(M, C3DZero);
  X := C3SMatApplyPoint(M, C3D(FLength, 0, 0));
  Y := C3SMatApplyPoint(M, C3D(0, FLength, 0));
  Z := C3SMatApplyPoint(M, C3D(0, 0, FLength));
  AScene.AddSegment(O, X, FXColor, FLineWidth);
  AScene.AddSegment(O, Y, FYColor, FLineWidth);
  AScene.AddSegment(O, Z, FZColor, FLineWidth);
  if FShowLabels then
    begin
      AScene.AddText('X', X, 11, FXColor, False);
      AScene.AddText('Y', Y, 11, FYColor, False);
      AScene.AddText('Z', Z, 11, FZColor, False);
    end;
end;

{ ---------------------------------------------------------------------------- }
{ TC3SceneGraph                                                                }
{ ---------------------------------------------------------------------------- }

constructor TC3SceneGraph.Create;
begin
  inherited Create;
  FRoot := TC3NodeGroup.Create;
  FRoot.FGraph := Self;
  FCamera := C3DCameraScreenAligned;
  FViewport := C3DViewport(RectV2(0, 0, 640, 480), FCamera);
  FWorld := TCoord3DScene.Create;
  FOverlay := TCoord3DScene.Create;
  FCullEnabled := True;
  FVisited := 0;
  FCulled := 0;
  FEmitted := 0;
  FOnEmitNode := nil;
end;

destructor TC3SceneGraph.Destroy;
begin
  FreeAndNil(FRoot);
  FreeAndNil(FWorld);
  FreeAndNil(FOverlay);
  inherited Destroy;
end;

procedure TC3SceneGraph.ApplySceneStyle(const S: TCoord3DScene);
begin
  { Both passes must share fog and light, otherwise an overlay label would be
    lit differently from the solid it belongs to. }
  S.FogColor := FWorld.FogColor;
  S.FogStart := FWorld.FogStart;
  S.FogEnd := FWorld.FogEnd;
  S.FogStrength := FWorld.FogStrength;
  S.FaceLight := FWorld.FaceLight;
  S.LightDirection := FWorld.LightDirection;
  S.Ambient := FWorld.Ambient;
  S.PixelRefDepth := FWorld.PixelRefDepth;
  S.ClipToViewport := FWorld.ClipToViewport;
end;

function TC3SceneGraph.SceneFor(const ALayer: TC3Layer): TCoord3DScene;
begin
  if ALayer = c3lOverlay then
      Result := FOverlay
  else
      Result := FWorld;
end;

function TC3SceneGraph.GetTotalPrims: Integer;
begin
  Result := FWorld.Count + FOverlay.Count;
end;

procedure TC3SceneGraph.SetViewport(const R: TRectV2);
begin
  FViewport.Setup(R, FCamera);
end;

procedure TC3SceneGraph.SetViewSize(const W, H: Single);
var
  R: TRectV2;
begin
  R := RectV2(0, 0, W, H);
  FViewport.Setup(R, FCamera);
end;

procedure TC3SceneGraph.SetCamera(const C: TCoord3DCamera);
var
  R: TRectV2;
begin
  R := FViewport.Rect;
  FCamera := C;
  FViewport.Setup(R, FCamera);
end;

procedure TC3SceneGraph.SetupScreenAligned(const R: TRectV2; const AFieldOfView: Single);
var
  C: TCoord3DCamera;
begin
  C := C3DCameraScreenAligned;
  C.FieldOfView := AFieldOfView;
  FCamera := C;
  FViewport.Setup(R, FCamera);
end;

procedure TC3SceneGraph.SetupOrbit(const R: TRectV2; const Target: TVec3;
  const YawDeg, PitchDeg, Radius, AFieldOfView: Single);
var
  C: TCoord3DCamera;
begin
  C.SetupOrbit(Target, YawDeg, PitchDeg, Radius, AFieldOfView);
  FCamera := C;
  FViewport.Setup(R, FCamera);
end;

procedure TC3SceneGraph.BeginFrame;
begin
  FWorld.BeginScene(FViewport);
  FOverlay.BeginScene(FViewport);
  ApplySceneStyle(FOverlay);
  FVisited := 0;
  FCulled := 0;
  FEmitted := 0;
end;

function TC3SceneGraph.CullNode(const N: TC3Node): Boolean;
var
  C: TVec3;
  R, PixR, DepthOnAxis: Single;
  S: TVec2;
  Dep, Sc: Single;
  Rect: TRectV2;
begin
  Result := False;
  if not FCullEnabled then
      Exit;
  R := N.OwnRadius;
  C := N.WorldCenter;
  if R <= 0 then
      Exit;
  { A primitive whose centre is behind the eye can still straddle it. Test the
    depth range first and only cull when the whole sphere is behind the plane,
    otherwise geometry disappears while its front half is still visible. }
  DepthOnAxis := C3DDot(C3DSub(C, FCamera.Position), FCamera.EyeForward);
  if DepthOnAxis + R <= FCamera.NearPlane then
    begin
      Result := True;
      Exit;
    end;
  if not FViewport.Project(C, S, Dep, Sc) then
    begin
      { Centre behind the plane but the sphere reaches in front: keep it. }
      Result := False;
      Exit;
    end;
  PixR := R * Sc;
  Rect := FViewport.Rect;
  if (S[0] + PixR < Rect[0, 0]) or (S[0] - PixR > Rect[1, 0]) or
    (S[1] + PixR < Rect[0, 1]) or (S[1] - PixR > Rect[1, 1]) then
      Result := True;
end;

procedure TC3SceneGraph.Walk(const N: TC3Node);
var
  i: Integer;
  Sc: TCoord3DScene;
begin
  if not N.Visible then
      Exit;
  Inc(FVisited);
  if not CullNode(N) then
    begin
      Inc(FEmitted);
      Sc := SceneFor(N.Layer);
      N.EmitSelf(Sc);
      if Assigned(FOnEmitNode) then
          FOnEmitNode(N);
    end
  else
      Inc(FCulled);
  for i := 0 to N.ChildCount - 1 do
      Walk(N.Children[i]);
end;

procedure TC3SceneGraph.EmitAll;
begin
  Walk(FRoot);
end;

procedure TC3SceneGraph.Render(D: TDrawEngine);
begin
  BeginFrame;
  EmitAll;
  { World first: every solid lands, then the overlay pass paints the labels on
    top of it. Both passes sort internally, so a label still scales with depth
    while never hiding behind a box it names. }
  FWorld.Flush(D);
  FOverlay.Flush(D);
end;

procedure TC3SceneGraph.SortOnly;
begin
  BeginFrame;
  EmitAll;
  FWorld.SortOnly;
  FOverlay.SortOnly;
end;

procedure TC3SceneGraph.UpdateIn(const N: TC3Node; const Dt: Double);
var
  i: Integer;
begin
  N.DoUpdate(Dt);
  for i := 0 to N.ChildCount - 1 do
      UpdateIn(N.Children[i], Dt);
end;

procedure TC3SceneGraph.Update(const Dt: Double);
begin
  UpdateIn(FRoot, Dt);
end;

function TC3SceneGraph.PickIn(const N: TC3Node; const P: TVec2;
  var BestDepth: Single): TC3Node;
var
  i: Integer;
  Hit: TC3Node;
  S: TVec2;
  Dep, Sc, R: Single;
  D: Single;
begin
  Result := nil;
  if not N.Visible then
      Exit;
  if N.OwnRadius > 0 then
      if FViewport.Project(N.WorldCenter, S, Dep, Sc) then
        begin
          R := N.OwnRadius * Sc;
          if R < 2 then
              R := 2; { a one pixel dot still has to be clickable }
          D := Sqrt((S[0] - P[0]) * (S[0] - P[0]) + (S[1] - P[1]) * (S[1] - P[1]));
          if (D <= R) and (Dep < BestDepth) then
            begin
              BestDepth := Dep;
              Result := N;
            end;
        end;
  for i := 0 to N.ChildCount - 1 do
    begin
      Hit := PickIn(N.Children[i], P, BestDepth);
      if Hit <> nil then
          Result := Hit;
    end;
end;

function TC3SceneGraph.Pick(const P: TVec2): TC3Node;
var
  Best: Single;
begin
  Best := 1E30;
  Result := PickIn(FRoot, P, Best);
end;

function TC3SceneGraph.RayPickIn(const N: TC3Node; const Origin, Dir: TVec3;
  var BestT: Single): TC3Node;
var
  i: Integer;
  Hit: TC3Node;
  OC: TVec3;
  R, B, C, Disc, T: Single;
begin
  Result := nil;
  if not N.Visible then
      Exit;
  R := N.OwnRadius;
  if R > 0 then
    begin
      OC := C3DSub(Origin, N.WorldCenter);
      B := C3DDot(OC, Dir);
      C := C3DDot(OC, OC) - R * R;
      Disc := B * B - C;
      if Disc >= 0 then
        begin
          T := -B - Sqrt(Disc);
          if T < 0 then
              T := -B + Sqrt(Disc);
          if (T >= 0) and (T < BestT) then
            begin
              BestT := T;
              Result := N;
            end;
        end;
    end;
  for i := 0 to N.ChildCount - 1 do
    begin
      Hit := RayPickIn(N.Children[i], Origin, Dir, BestT);
      if Hit <> nil then
          Result := Hit;
    end;
end;

function TC3SceneGraph.PickRay(const P: TVec2): TC3Node;
var
  Near_, Far_: TVec3;
  Dir: TVec3;
  Best: Single;
begin
  { Two unprojected points give the ray without inventing a camera inverse. }
  Near_ := FViewport.Unproject(P, FCamera.NearPlane + 0.01);
  Far_ := FViewport.Unproject(P, FCamera.FarPlane * 0.5);
  Dir := C3DNormalize(C3DSub(Far_, Near_));
  Best := 1E30;
  Result := RayPickIn(FRoot, Near_, Dir, Best);
end;

function TC3SceneGraph.ProjectPoint(const P: TVec3; out S: TVec2): Boolean;
var
  Dep, Sc: Single;
begin
  Result := FViewport.Project(P, S, Dep, Sc);
end;

function TC3SceneGraph.Find(const AName: string): TC3Node;
begin
  Result := FRoot.Find(AName);
end;

function TC3SceneGraph.FindByClass(const AClass: TClass): TC3Node;
begin
  Result := FRoot.FindByClass(AClass);
end;

procedure TC3SceneGraph.Clear;
begin
  FRoot.Clear(True);
  FWorld.Clear;
  FOverlay.Clear;
  FVisited := 0;
  FCulled := 0;
  FEmitted := 0;
end;

end.
