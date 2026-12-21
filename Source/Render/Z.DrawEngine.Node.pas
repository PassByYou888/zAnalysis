{ ****************************************************************************** }
{ * DrawEngine scene graph (Node)                                             * }
{ ****************************************************************************** }
{ A 2D scene graph for Z.DrawEngine.

  Why: a renderer that draws with immediate calls has no idea which part belongs
  to which object. Every part recomputes its own position and angle, so a hull
  that turns has to drag its nozzles, guns and muzzle flashes along by hand, and
  one wrong unit (degrees vs radians) silently puts a plume under the ship.

  This unit makes the parent-child relationship explicit and cheap:

    Scene(Root)
      ShipActor            local: x, y, angle, scale
        HullSprite         local: 0, 0
        Nozzle_1..3        local: fwd/right from the rig
        Gun_bow / Gun_stern
        Projectile         spawned from a gun's world transform
      Boom                 world space

  A node owns a local transform only. Its world transform is parent.World *
  local, cached until something in the chain changes, and the cache is dropped
  down the subtree when a parent moves, so "parent moves, children follow" is
  automatic rather than a rule every caller has to remember.

  Angles are DEGREES, positive = clockwise on screen, matching TDE4V.Angle and
  TDrawEngine.DrawRect/DrawPicture. Lengths are whatever the caller wants; the
  scene node maps world units to pixels through its camera.

  The tree is also the scene manager: attach/detach, find by name or class,
  visibility, z ordering, culling by radius and click hit testing all live here,
  not in the drawing code. }
unit Z.DrawEngine.Node;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses SysUtils, Classes, Math,
  Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.UnicodeMixedLib,
  Z.Geometry2D, Z.DrawEngine;

type
  TZNode = class;
  TZNodeScene = class;
  TZNodeSprite = class;

  { Optional sink so a host can route the framework trace into its own log file.
    Left nil on purpose: the engine has no business opening files. }
  TZNodeLogEvent = procedure(const S: string) of object;

  { 2D affine transform: x' = A*x + B*y + Tx, y' = C*x + D*y + Ty. }
  TZNodeMatrix = record
  public
    A, B, C, D, Tx, Ty: TDEFloat;
    class function Identity: TZNodeMatrix; static;
    class function Compose(const TX, TY, AngleDeg, Scale: TDEFloat): TZNodeMatrix; static;
    { Result = Self o M: a point is mapped through M first, then through Self.
      That is the order world = parent.World.Multiply(local) needs. }
    function Multiply(const M: TZNodeMatrix): TZNodeMatrix;
    function Apply(const X, Y: TDEFloat): TDEVec;
    { Direction only: translation dropped, so a child can ask "which way is
      forward in world space" without caring where it sits. }
    function ApplyDir(const X, Y: TDEFloat): TDEVec;
    function InverseApply(const X, Y: TDEFloat): TDEVec;
    function ScaleFactor: TDEFloat;
    function AngleDeg: TDEFloat;
  end;

  { One node of the scene graph. }
  TZNode = class(TCore_Object_Intermediate)
  private
    FName: string;
    FParent: TZNode;
    FChildren: TList;
    FLocalX, FLocalY, FLocalAngle, FLocalScale: TDEFloat;
    FZOrder: Integer;
    FVisible: Boolean;
    FWorldValid: Boolean;
    FWorld: TZNodeMatrix;
    FSortDirty: Boolean;
    FTag: Pointer;
    FScene: TZNodeScene;
    function GetChildCount: Integer;
    function GetChild(Index: Integer): TZNode;
    function GetWorldX: TDEFloat;
    function GetWorldY: TDEFloat;
    function GetWorldAngle: TDEFloat;
    function GetWorldScale: TDEFloat;
    procedure SetLocalX(const V: TDEFloat);
    procedure SetLocalY(const V: TDEFloat);
    procedure SetLocalAngle(const V: TDEFloat);
    procedure SetLocalScale(const V: TDEFloat);
    procedure SetZOrder(const V: Integer);
    procedure SetVisible(const V: Boolean);
    procedure SetParent(const V: TZNode);
    procedure SetName(const V: string);
    { Drop the cached world transform; children must drop theirs as well. }
    procedure Invalidate;
    procedure EnsureWorld;
    procedure SortChildrenIfNeeded;
  protected
    { Subclass hooks. The framework calls these in tree order, the subclass only
      has to describe its own behaviour. }
    procedure DoUpdate(const Dt: Double); virtual;
    procedure DoRender(E: TDrawEngine); virtual;
    procedure DoCullChanged; virtual;
  public
    constructor Create; reintroduce; virtual;
    destructor Destroy; override;

    { --- tree --- }
    { Attaches ADest under this node, detaching it from any previous parent.
      Returns ADest so calls can be chained: Root.Add(A).Add(B). }
    function Add(ADest: TZNode): TZNode;
    procedure Remove(ADest: TZNode; const FreeIt: Boolean = True);
    procedure Clear(const FreeChildren: Boolean = True);
    function Detach: TZNode;
    function IndexOfChild(ADest: TZNode): Integer;
    function Find(const AName: string): TZNode;
    function FindByClass(const AClass: TClass): TZNode;
    function FindAncestor(const AName: string): TZNode;
    function Depth: Integer;
    function CountSubtree: Integer;
    function Root: TZNode;

    { --- transforms --- }
    { Forces the world cache up to date. Called automatically by Render, but a
      caller that spawns a projectile from a gun needs it outside a render. }
    procedure SyncWorld;
    function ToWorld(const X, Y: TDEFloat): TDEVec;
    function ToLocal(const X, Y: TDEFloat): TDEVec;
    function DirToWorld(const X, Y: TDEFloat): TDEVec;
    function WorldMatrix: TZNodeMatrix;
    function WorldCenter: TDEVec;
    { World space is the game's own space; the scene camera is applied here, at
      draw time, so world coordinates never depend on where the view points. }
    function ScreenMatrix: TZNodeMatrix;
    function ToScreen(const X, Y: TDEFloat): TDEVec;
    function ScreenCenter: TDEVec;
    function ScreenAngle: TDEFloat;
    function ScreenScale: TDEFloat;
    property Scene: TZNodeScene read FScene;

    { --- per frame --- }
    procedure Update(const Dt: Double);
    procedure Render(E: TDrawEngine);

    { --- scene management --- }
    { Radius used for culling and hit testing; a subclass that draws something
      must report its own size. 0 means "always visible". }
    function BoundsRadius: TDEFloat; virtual;
    function IsVisibleIn(const ViewRect: TDERect): Boolean;
    { Walks the subtree and returns the top-most visible node whose bounds
      contain the world point (z order and tree order both respected). }
    function HitTest(const WorldX, WorldY: TDEFloat): TZNode;
    { Copy the whole transform chain into a readable one-liner for a log. }
    function Describe: string;

    property Name: string read FName write SetName;
    property Parent: TZNode read FParent write SetParent;
    property ChildCount: Integer read GetChildCount;
    property Children[Index: Integer]: TZNode read GetChild;
    property LocalX: TDEFloat read FLocalX write SetLocalX;
    property LocalY: TDEFloat read FLocalY write SetLocalY;
    property LocalAngle: TDEFloat read FLocalAngle write SetLocalAngle;
    property LocalScale: TDEFloat read FLocalScale write SetLocalScale;
    property WorldX: TDEFloat read GetWorldX;
    property WorldY: TDEFloat read GetWorldY;
    property WorldAngle: TDEFloat read GetWorldAngle;
    property WorldScale: TDEFloat read GetWorldScale;
    property ZOrder: Integer read FZOrder write SetZOrder;
    property Visible: Boolean read FVisible write SetVisible;
    property Tag: Pointer read FTag write FTag;

    class var
      { Optional trace sink. A host installs one when it wants the node tree to
        show up in its log; nil keeps the engine silent. }
      OnLog: TZNodeLogEvent;
  end;

  { Root of a scene: owns the camera mapping world units to pixels.

    The camera is expressed as the root node's own local transform, so no
    separate projection path exists: children keep working in world units and
    the same parent-child maths moves them onto the screen. }
  TZNodeScene = class(TZNode)
  private
    FViewWidth, FViewHeight: TDEFloat;
    FCameraX, FCameraY, FCameraZoom: TDEFloat;
    FClearColor: TDEColor;
    FAutoClear: Boolean;
  public
    constructor Create; override;
    { Centre the view on (CX, CY) at the given zoom. Zoom 1 = one world unit
      per pixel. }
    procedure SetCamera(const CX, CY, AZoom: TDEFloat);
    procedure SetViewport(const W, H: TDEFloat);
    procedure BeginFrame(E: TDrawEngine);
    function ViewMatrix: TZNodeMatrix;
    function WorldToScreen(const X, Y: TDEFloat): TDEVec;
    function ScreenToWorld(const X, Y: TDEFloat): TDEVec;
    { Screen-space rectangle currently covered by the viewport, in world units. }
    function ViewRect: TDERect;
    property ViewWidth: TDEFloat read FViewWidth;
    property ViewHeight: TDEFloat read FViewHeight;
    property CameraX: TDEFloat read FCameraX;
    property CameraY: TDEFloat read FCameraY;
    property CameraZoom: TDEFloat read FCameraZoom;
    property ClearColor: TDEColor read FClearColor write FClearColor;
    property AutoClear: Boolean read FAutoClear write FAutoClear;
  end;

  { A textured quad node. Enough to assemble a hull, a plume, a projectile or a
    blast frame without writing a new class per part. }
  TZNodeSprite = class(TZNode)
  private
    FTexture: TCore_Object;
    FSource: TDERect;
    FHasSource: Boolean;
    FWidth, FHeight: TDEFloat;
    FAlpha: TDEFloat;
    FAngleOffset: TDEFloat;
    FColor: TDEColor;
    FTint: Boolean;
  protected
    procedure DoRender(E: TDrawEngine); override;
  public
    { Texture lifetime stays with the caller: the same sheet is shared by every
      node that uses it, so the node must not free it. }
    property Texture: TCore_Object read FTexture write FTexture;
    property Source: TDERect read FSource write FSource;
    property HasSource: Boolean read FHasSource write FHasSource;
    property Width: TDEFloat read FWidth write FWidth;
    property Height: TDEFloat read FHeight write FHeight;
    property Alpha: TDEFloat read FAlpha write FAlpha;
    property AngleOffset: TDEFloat read FAngleOffset write FAngleOffset;
    property Color: TDEColor read FColor write FColor;
    property Tint: Boolean read FTint write FTint;
    function BoundsRadius: TDEFloat; override;
  end;

procedure ZNodeLog(const S: string);

implementation

procedure ZNodeLog(const S: string);
begin
  if Assigned(TZNode.OnLog) then
    TZNode.OnLog(S);
end;

{ TZNodeMatrix }

class function TZNodeMatrix.Identity: TZNodeMatrix;
begin
  Result.A := 1; Result.B := 0;
  Result.C := 0; Result.D := 1;
  Result.Tx := 0; Result.Ty := 0;
end;

class function TZNodeMatrix.Compose(const TX, TY, AngleDeg, Scale: TDEFloat): TZNodeMatrix;
var
  R, S_: TDEFloat;
begin
  R := AngleDeg * Pi / 180;
  S_ := Scale;
  Result.A := Cos(R) * S_;
  Result.B := -Sin(R) * S_;
  Result.C := Sin(R) * S_;
  Result.D := Cos(R) * S_;
  Result.Tx := TX;
  Result.Ty := TY;
end;

function TZNodeMatrix.Multiply(const M: TZNodeMatrix): TZNodeMatrix;
begin
  Result.A := A * M.A + B * M.C;
  Result.B := A * M.B + B * M.D;
  Result.C := C * M.A + D * M.C;
  Result.D := C * M.B + D * M.D;
  Result.Tx := A * M.Tx + B * M.Ty + Tx;
  Result.Ty := C * M.Tx + D * M.Ty + Ty;
end;

function TZNodeMatrix.Apply(const X, Y: TDEFloat): TDEVec;
begin
  Result[0] := A * X + B * Y + Tx;
  Result[1] := C * X + D * Y + Ty;
end;

function TZNodeMatrix.ApplyDir(const X, Y: TDEFloat): TDEVec;
begin
  Result[0] := A * X + B * Y;
  Result[1] := C * X + D * Y;
end;

function TZNodeMatrix.InverseApply(const X, Y: TDEFloat): TDEVec;
var
  Det, PX, PY: TDEFloat;
begin
  Det := A * D - B * C;
  if Abs(Det) < 1E-12 then
    begin
      Result[0] := 0;
      Result[1] := 0;
      Exit;
    end;
  PX := X - Tx;
  PY := Y - Ty;
  Result[0] := (D * PX - B * PY) / Det;
  Result[1] := (-C * PX + A * PY) / Det;
end;

function TZNodeMatrix.ScaleFactor: TDEFloat;
begin
  Result := Sqrt(A * A + C * C);
end;

function TZNodeMatrix.AngleDeg: TDEFloat;
begin
  Result := ArcTan2(C, A) * 180 / Pi;
end;

{ TZNode }

constructor TZNode.Create;
begin
  inherited Create;
  FName := '';
  FParent := nil;
  FChildren := TList.Create;
  FLocalX := 0;
  FLocalY := 0;
  FLocalAngle := 0;
  FLocalScale := 1;
  FZOrder := 0;
  FVisible := True;
  FWorldValid := False;
  FWorld := TZNodeMatrix.Identity;
  FSortDirty := False;
  FTag := nil;
end;

destructor TZNode.Destroy;
begin
  Clear(True);
  FChildren.Free;
  FChildren := nil;
  { Do not touch FParent.FChildren here: a child outliving its parent is a bug,
    and silently removing itself would hide it. }
  inherited Destroy;
end;

function TZNode.GetChildCount: Integer;
begin
  Result := FChildren.Count;
end;

function TZNode.GetChild(Index: Integer): TZNode;
begin
  if (Index < 0) or (Index >= FChildren.Count) then
    raise Exception.CreateFmt('TZNode.Children[%d] out of range (%d)', [Index, FChildren.Count]);
  Result := TZNode(FChildren[Index]);
end;

function TZNode.GetWorldX: TDEFloat;
begin
  EnsureWorld;
  Result := FWorld.Tx;
end;

function TZNode.GetWorldY: TDEFloat;
begin
  EnsureWorld;
  Result := FWorld.Ty;
end;

function TZNode.GetWorldAngle: TDEFloat;
begin
  EnsureWorld;
  Result := FWorld.AngleDeg;
end;

function TZNode.GetWorldScale: TDEFloat;
begin
  EnsureWorld;
  Result := FWorld.ScaleFactor;
end;

procedure TZNode.SetLocalX(const V: TDEFloat);
begin
  if FLocalX = V then Exit;
  FLocalX := V;
  Invalidate;
end;

procedure TZNode.SetLocalY(const V: TDEFloat);
begin
  if FLocalY = V then Exit;
  FLocalY := V;
  Invalidate;
end;

procedure TZNode.SetLocalAngle(const V: TDEFloat);
begin
  if FLocalAngle = V then Exit;
  FLocalAngle := V;
  Invalidate;
end;

procedure TZNode.SetLocalScale(const V: TDEFloat);
begin
  if FLocalScale = V then Exit;
  FLocalScale := V;
  Invalidate;
end;

procedure TZNode.SetZOrder(const V: Integer);
begin
  if FZOrder = V then Exit;
  FZOrder := V;
  if FParent <> nil then FParent.FSortDirty := True;
end;

procedure TZNode.SetVisible(const V: Boolean);
begin
  if FVisible = V then Exit;
  FVisible := V;
  DoCullChanged;
end;

procedure TZNode.SetName(const V: string);
begin
  FName := V;
end;

procedure TZNode.SetParent(const V: TZNode);
begin
  if FParent = V then Exit;
  if V = Self then Exit;
  if V <> nil then V.Add(Self) else Detach;
end;

procedure TZNode.Invalidate;
var
  I: Integer;
begin
  FWorldValid := False;
  for I := 0 to FChildren.Count - 1 do
    TZNode(FChildren[I]).Invalidate;
end;

procedure TZNode.EnsureWorld;
var
  Local: TZNodeMatrix;
begin
  if FWorldValid then Exit;
  Local := TZNodeMatrix.Compose(FLocalX, FLocalY, FLocalAngle, FLocalScale);
  if FParent <> nil then
    begin
      FParent.EnsureWorld;
      FWorld := FParent.FWorld.Multiply(Local);
    end
  else
    FWorld := Local;
  FWorldValid := True;
end;

procedure TZNode.SortChildrenIfNeeded;
var
  I, J: Integer;
  A, B: TZNode;
begin
  if not FSortDirty then Exit;
  { Insertion sort: child counts in a scene are small and this keeps equal
    z-order nodes in creation order without a second key. }
  for I := 1 to FChildren.Count - 1 do
    begin
      A := TZNode(FChildren[I]);
      J := I - 1;
      while (J >= 0) and (TZNode(FChildren[J]).FZOrder > A.FZOrder) do
        begin
          B := TZNode(FChildren[J]);
          FChildren[J + 1] := B;
          Dec(J);
        end;
      FChildren[J + 1] := A;
    end;
  FSortDirty := False;
end;

function TZNode.Add(ADest: TZNode): TZNode;
begin
  Result := ADest;
  if ADest = nil then Exit;
  if ADest = Self then Exit;
  if ADest.FParent = Self then Exit;
  if ADest.FParent <> nil then ADest.Detach;
  ADest.FParent := Self;
  FChildren.Add(ADest);
  FSortDirty := True;
  if Self is TZNodeScene then
    ADest.FScene := TZNodeScene(Self)
  else
    ADest.FScene := FScene;
  ADest.Invalidate;
  { Sort now, not on first render: callers inspect Children[] right after Add
    and would otherwise see insertion order and a stale z order. }
  SortChildrenIfNeeded;
  ZNodeLog(Format('node: attach %s -> %s', [ADest.FName, FName]));
end;

procedure TZNode.Remove(ADest: TZNode; const FreeIt: Boolean);
var
  I: Integer;
begin
  if ADest = nil then Exit;
  I := FChildren.IndexOf(ADest);
  if I < 0 then Exit;
  FChildren.Delete(I);
  ADest.FParent := nil;
  ADest.Invalidate;
  ZNodeLog(Format('node: detach %s <- %s', [ADest.FName, FName]));
  if FreeIt then ADest.Free;
end;

procedure TZNode.Clear(const FreeChildren: Boolean);
var
  I: Integer;
  C: TZNode;
begin
  if FreeChildren then
    begin
      for I := FChildren.Count - 1 downto 0 do
        begin
          C := TZNode(FChildren[I]);
          C.FParent := nil;
          C.Free;
        end;
      FChildren.Clear;
    end
  else
    begin
      for I := FChildren.Count - 1 downto 0 do
        begin
          C := TZNode(FChildren[I]);
          C.FParent := nil;
          C.Invalidate;
        end;
      FChildren.Clear;
    end;
  FSortDirty := True;
end;

function TZNode.Detach: TZNode;
begin
  Result := Self;
  if FParent = nil then Exit;
  FParent.Remove(Self, False);
end;

function TZNode.IndexOfChild(ADest: TZNode): Integer;
begin
  Result := FChildren.IndexOf(ADest);
end;

function TZNode.Find(const AName: string): TZNode;
var
  I: Integer;
  R: TZNode;
begin
  if SameText(FName, AName) then Exit(Self);
  for I := 0 to FChildren.Count - 1 do
    begin
      R := TZNode(FChildren[I]).Find(AName);
      if R <> nil then Exit(R);
    end;
  Result := nil;
end;

function TZNode.FindByClass(const AClass: TClass): TZNode;
var
  I: Integer;
  R: TZNode;
begin
  if (AClass <> nil) and (Self is AClass) then Exit(Self);
  for I := 0 to FChildren.Count - 1 do
    begin
      R := TZNode(FChildren[I]).FindByClass(AClass);
      if R <> nil then Exit(R);
    end;
  Result := nil;
end;

function TZNode.FindAncestor(const AName: string): TZNode;
var
  N: TZNode;
begin
  N := FParent;
  while N <> nil do
    begin
      if SameText(N.FName, AName) then Exit(N);
      N := N.FParent;
    end;
  Result := nil;
end;

function TZNode.Depth: Integer;
var
  N: TZNode;
begin
  Result := 0;
  N := FParent;
  while N <> nil do
    begin
      Inc(Result);
      N := N.FParent;
    end;
end;

function TZNode.CountSubtree: Integer;
var
  I: Integer;
begin
  Result := 1;
  for I := 0 to FChildren.Count - 1 do
    Inc(Result, TZNode(FChildren[I]).CountSubtree);
end;

function TZNode.Root: TZNode;
begin
  Result := Self;
  while Result.FParent <> nil do
    Result := Result.FParent;
end;

procedure TZNode.SyncWorld;
begin
  EnsureWorld;
end;

function TZNode.ToWorld(const X, Y: TDEFloat): TDEVec;
begin
  EnsureWorld;
  Result := FWorld.Apply(X, Y);
end;

function TZNode.ToLocal(const X, Y: TDEFloat): TDEVec;
begin
  EnsureWorld;
  Result := FWorld.InverseApply(X, Y);
end;

function TZNode.DirToWorld(const X, Y: TDEFloat): TDEVec;
begin
  EnsureWorld;
  Result := FWorld.ApplyDir(X, Y);
end;

function TZNode.WorldMatrix: TZNodeMatrix;
begin
  EnsureWorld;
  Result := FWorld;
end;

function TZNode.WorldCenter: TDEVec;
begin
  EnsureWorld;
  Result[0] := FWorld.Tx;
  Result[1] := FWorld.Ty;
end;

function TZNode.ScreenMatrix: TZNodeMatrix;
begin
  EnsureWorld;
  if FScene <> nil then
    Result := FScene.ViewMatrix.Multiply(FWorld)
  else
    Result := FWorld;
end;

function TZNode.ToScreen(const X, Y: TDEFloat): TDEVec;
begin
  Result := ScreenMatrix.Apply(X, Y);
end;

function TZNode.ScreenCenter: TDEVec;
var
  M: TZNodeMatrix;
begin
  M := ScreenMatrix;
  Result[0] := M.Tx;
  Result[1] := M.Ty;
end;

function TZNode.ScreenAngle: TDEFloat;
begin
  Result := ScreenMatrix.AngleDeg;
end;

function TZNode.ScreenScale: TDEFloat;
begin
  Result := ScreenMatrix.ScaleFactor;
end;

procedure TZNode.DoUpdate(const Dt: Double);
begin
  { nothing by default }
end;

procedure TZNode.DoRender(E: TDrawEngine);
begin
  { nothing by default }
end;

procedure TZNode.DoCullChanged;
begin
  { nothing by default }
end;

procedure TZNode.Update(const Dt: Double);
var
  I: Integer;
begin
  DoUpdate(Dt);
  for I := 0 to FChildren.Count - 1 do
    TZNode(FChildren[I]).Update(Dt);
end;

procedure TZNode.Render(E: TDrawEngine);
var
  I: Integer;
begin
  if (not FVisible) or (E = nil) then Exit;
  EnsureWorld;
  DoRender(E);
  SortChildrenIfNeeded;
  for I := 0 to FChildren.Count - 1 do
    TZNode(FChildren[I]).Render(E);
end;

function TZNode.BoundsRadius: TDEFloat;
begin
  Result := 0;
end;

function TZNode.IsVisibleIn(const ViewRect: TDERect): Boolean;
var
  R: TDEFloat;
  C: TDEVec;
begin
  R := BoundsRadius * WorldScale;
  C := WorldCenter;
  if R <= 0 then Exit(True);
  Result := (C[0] + R >= ViewRect[0][0]) and (C[0] - R <= ViewRect[1][0]) and
            (C[1] + R >= ViewRect[0][1]) and (C[1] - R <= ViewRect[1][1]);
end;

function TZNode.HitTest(const WorldX, WorldY: TDEFloat): TZNode;
var
  I: Integer;
  C: TZNode;
  R: TDEFloat;
  P: TDEVec;
begin
  Result := nil;
  if not FVisible then Exit;
  SortChildrenIfNeeded;
  { Front to back: larger z is drawn later, so it wins the hit. }
  for I := FChildren.Count - 1 downto 0 do
    begin
      C := TZNode(FChildren[I]);
      if C.ZOrder > FZOrder then
        begin
          Result := C.HitTest(WorldX, WorldY);
          if Result <> nil then Exit;
        end;
    end;
  R := BoundsRadius * WorldScale;
  if R > 0 then
    begin
      P := WorldCenter;
      if Sqr(WorldX - P[0]) + Sqr(WorldY - P[1]) <= Sqr(R) then
        Exit(Self);
    end;
  for I := FChildren.Count - 1 downto 0 do
    begin
      C := TZNode(FChildren[I]);
      if C.ZOrder <= FZOrder then
        begin
          Result := C.HitTest(WorldX, WorldY);
          if Result <> nil then Exit;
        end;
    end;
end;

function TZNode.Describe: string;
var
  P: TDEVec;
  Vis: string;
begin
  P := WorldCenter;
  { Explicit strings instead of BoolToStr: with three literal Char arguments the
    overload resolver picks a Boolean parameter and the unit stops compiling. }
  if FVisible then
      Vis := 'y'
  else
      Vis := 'n';
  Result := Format('%s local=(%.2f,%.2f rot=%.1f s=%.2f) world=(%.2f,%.2f rot=%.1f s=%.2f) z=%d vis=%s kids=%d',
    [FName, FLocalX, FLocalY, FLocalAngle, FLocalScale,
     P[0], P[1], WorldAngle, WorldScale, FZOrder,
     Vis, FChildren.Count]);
end;

{ TZNodeScene }

constructor TZNodeScene.Create;
begin
  inherited Create;
  FName := 'root';
  FViewWidth := 800;
  FViewHeight := 600;
  FCameraX := 0;
  FCameraY := 0;
  FCameraZoom := 1;
  FClearColor := DEColor(0.02, 0.03, 0.05, 1);
  FAutoClear := True;
end;

procedure TZNodeScene.SetCamera(const CX, CY, AZoom: TDEFloat);
begin
  FCameraX := CX;
  FCameraY := CY;
  if AZoom > 0 then FCameraZoom := AZoom;
  { The camera is NOT part of the node transform: children must report world
    coordinates that do not move when the view pans. It is applied by ViewMatrix
    in ScreenMatrix/WorldToScreen instead. }
end;

function TZNodeScene.ViewMatrix: TZNodeMatrix;
begin
  Result := TZNodeMatrix.Compose(FViewWidth / 2 - FCameraX * FCameraZoom,
    FViewHeight / 2 - FCameraY * FCameraZoom, 0, FCameraZoom);
end;

procedure TZNodeScene.SetViewport(const W, H: TDEFloat);
begin
  FViewWidth := W;
  FViewHeight := H;
  SetCamera(FCameraX, FCameraY, FCameraZoom);
end;

procedure TZNodeScene.BeginFrame(E: TDrawEngine);
begin
  { The host owns the viewport size (it is the one with a window), so this only
    re-applies the camera; SetViewport() is what changes the extent. }
  SetCamera(FCameraX, FCameraY, FCameraZoom);
  { The clear colour belongs to the host: TDrawEngine exposes no ClearColor, so
    the scene only keeps the value for callers that own a GL/raster backend. }
end;

function TZNodeScene.WorldToScreen(const X, Y: TDEFloat): TDEVec;
begin
  Result := ViewMatrix.Apply(X, Y);
end;

function TZNodeScene.ScreenToWorld(const X, Y: TDEFloat): TDEVec;
begin
  Result := ViewMatrix.InverseApply(X, Y);
end;

function TZNodeScene.ViewRect: TDERect;
var
  A, B: TDEVec;
  M: TZNodeMatrix;
begin
  M := ViewMatrix;
  A := M.InverseApply(0, 0);
  B := M.InverseApply(FViewWidth, FViewHeight);
  Result[0][0] := A[0];
  Result[0][1] := A[1];
  Result[1][0] := B[0];
  Result[1][1] := B[1];
end;

{ TZNodeSprite }

function TZNodeSprite.BoundsRadius: TDEFloat;
var
  S_: TDEFloat;
begin
  S_ := Max(Width, Height) * 0.5;
  if S_ <= 0 then S_ := 8;
  Result := S_;
end;

procedure TZNodeSprite.DoRender(E: TDrawEngine);
var
  C: TDEVec;
  W_, H_, S_: TDEFloat;
  Dst: TDERect;
  Q, Src: TDE4V;
begin
  if FTexture = nil then Exit;
  EnsureWorld;
  C := ScreenCenter;
  S_ := ScreenScale;
  W_ := FWidth * S_;
  H_ := FHeight * S_;
  if (W_ <= 0) or (H_ <= 0) then Exit;
  Dst[0][0] := C[0] - W_ / 2;
  Dst[0][1] := C[1] - H_ / 2;
  Dst[1][0] := C[0] + W_ / 2;
  Dst[1][1] := C[1] + H_ / 2;
  { TDE4V carries the angle for this overload; passing four loose scalars picks
    the wrong DrawPicture overload and the compiler reports it as a rect. }
  Q := TDE4V.Init(Dst, FAngleOffset + ScreenAngle);
  { Both rects travel as TDE4V so the angle belongs to the quad, not to a loose
    scalar the overload resolver can mistake for the next rectangle. }
  if FHasSource then
    begin
      Src := TDE4V.Init(FSource, 0);
      E.DrawPicture(FTexture, Src, Q, FAlpha);
    end
  else
    begin
      { No explicit source: hand the backend a ZERO source quad, which every
        backend reads as "the whole texture".

        Passing Dst here (as this unit did) silently selects the overload whose
        first rectangle is a SOURCE, so the destination rectangle was sampled
        out of the texture - a crop nobody asked for - and the angled quad was
        built from that rectangle instead of the source.  A full-texture sprite
        then painted as a band across the screen instead of a picture. }
      Src := TDE4V.Init(0, 0, 0);
      E.DrawPicture(FTexture, Src, Q, FAlpha);
    end;
end;

end.
