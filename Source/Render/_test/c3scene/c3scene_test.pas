{ **************************************************************************** }
{  c3scene_test - acceptance tests for Z.DrawEngine.Coord3D.Scene               }
{                                                                              }
{  No window, no picture files: every test asserts a number a scene manager is  }
{  allowed to get wrong. The last group installs a recording draw interface,    }
{  so the painter order is proven on the real emit path instead of being        }
{  inferred from the sort table.                                               }
{                                                                              }
{  Exit code 0 means every test passed; 1 means at least one failed.            }
{ **************************************************************************** }

program c3scene_test;

{$IFDEF FPC}
{$MODE DELPHI}
{$ENDIF}
{$APPTYPE CONSOLE}

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.Geometry3D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.Coord3D, Z.DrawEngine.Coord3D.Scene;

type
  { Records what the engine actually emitted, in order. Colours are kept so a
    test can tell which node a primitive came from. }
  TRecorder = class(TDrawEngineInterface)
  public
    Fills: array of TDEColor;
    Lines: array of TDEColor;
    Texts: array of SystemString;
    Pics: Integer;
    PicDest: array of TDE4V;
    LastSize: TDEVec;
    procedure SetSize(r: TDERect); override;
    procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor); override;
    procedure FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor); override;
    procedure DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat;
      r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec;
      Angle: TDEFloat); override;
    procedure DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V;
      Alpha: TDEFloat); override;
    function CurrentScreenSize: TDEVec; override;
    function ReadyOK: Boolean; override;
    procedure Reset;
  end;

  { A node that only proves the tick is delivered with the right delta. }
  TProbeNode = class(TC3Node)
  public
    DtSum: Double;
    TickCount: Integer;
    procedure DoUpdate(const Dt: Double); override;
  end;

  { A group that counts the two hooks the manager may fire. }
  TProbeGroup = class(TC3NodeGroup)
  public
    EmitCount: Integer;
    UpdateCount: Integer;
    procedure HandleEmit(N: TC3Node; S: TCoord3DScene);
    procedure HandleUpdate(N: TC3Node);
  end;

var
  GPass: Integer = 0;
  GFail: Integer = 0;

procedure Check(const AName: string; const ACond: Boolean; const AInfo: string = '');
begin
  if ACond then
    begin
      Inc(GPass);
      Writeln('[PASS] ', AName);
    end
  else
    begin
      Inc(GFail);
      if AInfo <> '' then
          Writeln('[FAIL] ', AName, '   ', AInfo)
      else
          Writeln('[FAIL] ', AName);
    end;
end;

function Near(const A, B, Tol: Single): Boolean;
begin
  Result := Abs(A - B) <= Tol;
end;

function NearV(const A, B: TVec3; const Tol: Single): Boolean;
begin
  Result := Near(A[0], B[0], Tol) and Near(A[1], B[1], Tol) and Near(A[2], B[2], Tol);
end;

function SameColor(const A, B: TDEColor): Boolean;
begin
  Result := Near(A[0], B[0], 0.02) and Near(A[1], B[1], 0.02) and
    Near(A[2], B[2], 0.02);
end;

function V3Str(const V: TVec3): string;
begin
  Result := Format('(%.4f,%.4f,%.4f)', [V[0], V[1], V[2]]);
end;

{ ---------------------------- recorder ----------------------------------- }

procedure TRecorder.Reset;
begin
  Fills := nil;
  Lines := nil;
  Texts := nil;
  Pics := 0;
  PicDest := nil;
end;

procedure TRecorder.SetSize(r: TDERect);
begin
  LastSize := Vec2(r[1, 0] - r[0, 0], r[1, 1] - r[0, 1]);
end;

procedure TRecorder.DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor);
begin
  SetLength(Lines, Length(Lines) + 1);
  Lines[High(Lines)] := COLOR;
end;

procedure TRecorder.FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor);
begin
  SetLength(Fills, Length(Fills) + 1);
  Fills[High(Fills)] := COLOR;
end;

procedure TRecorder.DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat;
  r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec; Angle: TDEFloat);
begin
  SetLength(Texts, Length(Texts) + 1);
  Texts[High(Texts)] := Text;
end;

procedure TRecorder.DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V;
  Alpha: TDEFloat);
begin
  Inc(Pics);
  SetLength(PicDest, Length(PicDest) + 1);
  PicDest[High(PicDest)] := Dest;
end;

function TRecorder.CurrentScreenSize: TDEVec;
begin
  Result := Vec2(640, 480);
end;

function TRecorder.ReadyOK: Boolean;
begin
  Result := True;
end;

{ ---------------------------- probe node --------------------------------- }

procedure TProbeNode.DoUpdate(const Dt: Double);
begin
  DtSum := DtSum + Dt;
  Inc(TickCount);
end;

procedure TProbeGroup.HandleEmit(N: TC3Node; S: TCoord3DScene);
begin
  Inc(EmitCount);
end;

procedure TProbeGroup.HandleUpdate(N: TC3Node);
begin
  Inc(UpdateCount);
end;

{ ---------------------------- tests -------------------------------------- }

procedure TestYawSense;
var
  N: TC3Node;
  R: TVec3;
begin
  N := TC3Node.Create;
  try
    N.Yaw := 90;
    R := N.AxisRight;
    { Right handed rotation about +Y maps +X onto -Z, the same sense the orbit
      camera uses, so a slider sharing one number turns both the same way. }
    Check('transform.yaw_is_right_handed', NearV(R, C3D(0, 0, -1), 1E-4), V3Str(R));
  finally
    N.Free;
  end;
end;

procedure TestParentChain;
var
  P, C: TC3Node;
  W: TVec3;
begin
  P := TC3NodeGroup.Create;
  C := TC3NodeGroup.Create;
  try
    P.Position := C3D(10, 0, 0);
    P.Yaw := 90;
    P.Add(C);
    C.Position := C3D(0, 0, -5);
    W := C.WorldPosition;
    Check('transform.parent_rotates_child', NearV(W, C3D(5, 0, 0), 1E-3), V3Str(W));
  finally
    P.Free;
  end;
end;

procedure TestWorldLocalRoundTrip;
var
  N: TC3Node;
  P, W, Back: TVec3;
begin
  N := TC3Node.Create;
  try
    N.Position := C3D(3, -2, 7);
    N.Yaw := 35;
    N.Pitch := -20;
    N.Roll := 12;
    N.Scale := C3D(1.5, 0.8, 2.0);
    P := C3D(0.7, -1.2, 2.3);
    W := N.LocalToWorld(P);
    Back := N.WorldToLocal(W);
    Check('transform.world_local_roundtrip', NearV(Back, P, 1E-3), V3Str(Back));
  finally
    N.Free;
  end;
end;

procedure TestScaleChain;
var
  P, C: TC3Node;
  W: TVec3;
begin
  P := TC3NodeGroup.Create;
  C := TC3NodeGroup.Create;
  try
    P.Scale := C3D(2, 2, 2);
    P.Add(C);
    C.Position := C3D(1, 0, 0);
    W := C.WorldPosition;
    Check('transform.parent_scale_offsets_child', NearV(W, C3D(2, 0, 0), 1E-4), V3Str(W));
  finally
    P.Free;
  end;
end;

procedure TestBoxPrimCount;
var
  G: TC3SceneGraph;
  B: TC3NodeBox;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    B := TC3NodeBox.Create;
    B.Size := C3D(2, 2, 2);
    B.Position := C3D(0, 0, -10);
    G.Root.Add(B);
    G.SortOnly;
    { Six faces and twelve edges, the same budget TCoord3DScene.AddBox spends. }
    Check('box.prim_count_is_18', G.World.Count = 18, Format('count=%d', [G.World.Count]));
  finally
    G.Free;
  end;
end;

procedure TestBoxNoFillNoEdge;
var
  G: TC3SceneGraph;
  B: TC3NodeBox;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    B := TC3NodeBox.Create;
    B.Size := C3D(2, 2, 2);
    B.Position := C3D(0, 0, -10);
    B.DrawFill := False;
    B.Edge := C3DColor(1, 1, 1, 0);
    G.Root.Add(B);
    G.SortOnly;
    Check('box.no_fill_no_edge_emits_nothing', G.World.Count = 0,
      Format('count=%d', [G.World.Count]));
  finally
    G.Free;
  end;
end;

procedure TestSortFarToNear;
var
  G: TC3SceneGraph;
  A, B, C: TC3NodeBox;
  i, Idx: Integer;
  Prev, D: Single;
  Mono: Boolean;
  FirstDepth: Single;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    A := TC3NodeBox.Create; A.Position := C3D(-4, 0, -6);
    B := TC3NodeBox.Create; B.Position := C3D(0, 0, -15);
    C := TC3NodeBox.Create; C.Position := C3D(4, 0, -30);
    G.Root.Add(A); G.Root.Add(B); G.Root.Add(C);
    G.SortOnly;
    Mono := True;
    Prev := 1E30;
    for i := 0 to G.World.Count - 1 do
      begin
        Idx := G.World.SortedIndex(i);
        D := G.World.PrimDepth(Idx);
        if D > Prev + 1E-3 then
            Mono := False;
        Prev := D;
      end;
    FirstDepth := G.World.PrimDepth(G.World.SortedIndex(0));
    Check('sort.painter_order_is_far_first',
      Mono and (FirstDepth > 25), Format('first=%.2f mono=%s', [FirstDepth, BoolToStr(Mono, True)]));
  finally
    G.Free;
  end;
end;

procedure TestOverlayLayer;
var
  G: TC3SceneGraph;
  T: TC3NodeText;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    T := TC3NodeText.Create;
    T.Text := 'label';
    T.Position := C3D(0, 0, -8);
    T.Layer := c3lOverlay;
    G.Root.Add(T);
    G.SortOnly;
    Check('layer.overlay_bypasses_world',
      (G.World.Count = 0) and (G.Overlay.Count = 1),
      Format('world=%d overlay=%d', [G.World.Count, G.Overlay.Count]));
  finally
    G.Free;
  end;
end;

procedure TestCulling;
var
  G: TC3SceneGraph;
  B: TC3NodeBox;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    B := TC3NodeBox.Create;
    B.Position := C3D(5000, 0, -10);
    G.Root.Add(B);
    G.SortOnly;
    Check('cull.far_off_screen_node_is_culled',
      (G.Culled = 1) and (G.World.Count = 0),
      Format('culled=%d count=%d', [G.Culled, G.World.Count]));
    { Culling off is not enough on its own: TCoord3DScene still drops a face that
      lands entirely outside the viewport, so turn that clip off as well to see
      the full 18 primitives the box emits. }
    G.CullEnabled := False;
    G.World.ClipToViewport := False;
    G.SortOnly;
    Check('cull.disabled_emits_again',
      (G.Culled = 0) and (G.World.Count = 18),
      Format('culled=%d count=%d', [G.Culled, G.World.Count]));
  finally
    G.Free;
  end;
end;

procedure TestCullKeepsStraddlingNode;
var
  G: TC3SceneGraph;
  B: TC3NodeBox;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    { Centre just behind the eye but the body reaches in front: culling it would
      blank geometry that is still on screen. }
    B := TC3NodeBox.Create;
    B.Size := C3D(4, 4, 4);
    B.Position := C3D(0, 0, 1.0);
    G.Root.Add(B);
    G.SortOnly;
    Check('cull.straddling_eye_is_kept', G.Culled = 0,
      Format('culled=%d count=%d', [G.Culled, G.World.Count]));
  finally
    G.Free;
  end;
end;

procedure TestInvisibleSubtree;
var
  G: TC3SceneGraph;
  P: TC3NodeGroup;
  B: TC3NodeBox;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    P := TC3NodeGroup.Create;
    B := TC3NodeBox.Create;
    B.Position := C3D(0, 0, -10);
    P.Add(B);
    P.Visible := False;
    G.Root.Add(P);
    G.SortOnly;
    { An invisible node is pruned before the walk counts or descends, so the
      group's whole subtree costs nothing: one visited node (the root), no
      primitives, and nothing reported as culled. }
    Check('tree.invisible_subtree_is_pruned',
      (G.World.Count = 0) and (G.Visited = 1) and (G.Culled = 0),
      Format('count=%d visited=%d culled=%d', [G.World.Count, G.Visited, G.Culled]));
    P.Visible := True;
    G.SortOnly;
    Check('tree.visible_again_restores_subtree',
      (G.World.Count = 18) and (G.Visited = 3) and (G.Prims = 18),
      Format('count=%d visited=%d prims=%d', [G.World.Count, G.Visited, G.Prims]));
  finally
    G.Free;
  end;
end;

procedure TestPickNearest;
var
  G: TC3SceneGraph;
  Near_, Far_: TC3NodeBox;
  Hit: TC3Node;
  C: TVec2;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    Far_ := TC3NodeBox.Create; Far_.Position := C3D(0, 0, -24);
    Near_ := TC3NodeBox.Create; Near_.Position := C3D(0, 0, -8);
    G.Root.Add(Far_);
    G.Root.Add(Near_);
    G.SortOnly;
    C := G.Viewport.CenterPoint;
    Hit := G.Pick(C);
    Check('pick.frontmost_node_wins', Hit = Near_,
      Format('hit=%p near=%p far=%p', [Pointer(Hit), Pointer(Near_), Pointer(Far_)]));

    Hit := G.Pick(Vec2(628, 468));
    Check('pick.empty_corner_returns_nil', Hit = nil, Format('hit=%p', [Pointer(Hit)]));

    Hit := G.PickRay(C);
    Check('pick.ray_hits_frontmost', Hit = Near_, Format('hit=%p', [Pointer(Hit)]));
  finally
    G.Free;
  end;
end;

procedure TestBoundsRadius;
var
  P: TC3NodeGroup;
  A, B: TC3NodeBox;
  R: Single;
begin
  P := TC3NodeGroup.Create;
  try
    A := TC3NodeBox.Create;
    A.Size := C3D(2, 2, 2);
    A.Position := C3D(3, 0, 0);
    B := TC3NodeBox.Create;
    B.Size := C3D(2, 2, 2);
    B.Position := C3D(-3, 0, 0);
    P.Add(A);
    P.Add(B);
    { child centre 3 away plus its own 1.732 corner radius = 4.732 }
    R := P.BoundsRadius;
    Check('bounds.subtree_sphere_covers_children', R > 4.6,
      Format('r=%.3f', [R]));
  finally
    P.Free;
  end;
end;

procedure TestUpdateTick;
var
  G: TC3SceneGraph;
  N: TProbeNode;
begin
  G := TC3SceneGraph.Create;
  try
    N := TProbeNode.Create;
    G.Root.Add(N);
    G.Update(0.25);
    G.Update(0.5);
    Check('update.delta_reaches_every_node',
      Near(N.DtSum, 0.75, 1E-6) and (N.TickCount = 2),
      Format('sum=%.4f ticks=%d', [N.DtSum, N.TickCount]));
  finally
    G.Free;
  end;
end;

procedure TestDeterminism;
var
  G: TC3SceneGraph;
  A, B, C: TC3NodeBox;
  D1, D2: array of Single;
  i: Integer;
  Same: Boolean;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    A := TC3NodeBox.Create; A.Position := C3D(-3, 0, -9);
    B := TC3NodeBox.Create; B.Position := C3D(0, 0, -14);
    C := TC3NodeBox.Create; C.Position := C3D(3, 0, -20);
    G.Root.Add(A); G.Root.Add(B); G.Root.Add(C);
    G.SortOnly;
    SetLength(D1, G.World.Count);
    for i := 0 to High(D1) do
        D1[i] := G.World.PrimDepth(G.World.SortedIndex(i));
    G.SortOnly;
    SetLength(D2, G.World.Count);
    for i := 0 to High(D2) do
        D2[i] := G.World.PrimDepth(G.World.SortedIndex(i));
    Same := Length(D1) = Length(D2);
    if Same then
      for i := 0 to High(D1) do
          if Abs(D1[i] - D2[i]) > 1E-4 then
              Same := False;
    Check('sort.is_deterministic_across_frames', Same,
      Format('n1=%d n2=%d', [Length(D1), Length(D2)]));
  finally
    G.Free;
  end;
end;

procedure TestDeepTree;
var
  Root, N, Child: TC3Node;
  i: Integer;
  OK: Boolean;
begin
  Root := TC3NodeGroup.Create;
  try
    N := Root;
    for i := 1 to 200 do
      begin
        Child := TC3NodeGroup.Create;
        Child.Position := C3D(0.01, 0, 0);
        N.Add(Child);
        N := Child;
      end;
    N.SyncWorld;
    OK := (Root.CountSubtree = 201) and Near(Root.WorldPosition[0], 0, 1E-6) and
      Near(N.WorldPosition[0], 2.0, 1E-3);
    Check('tree.deep_chain_201_nodes', OK,
      Format('count=%d depthX=%.4f', [Root.CountSubtree, N.WorldPosition[0]]));
  finally
    Root.Free;
  end;
end;

procedure TestFind;
var
  G: TC3SceneGraph;
  A: TC3NodeBox;
  B: TC3NodeText;
  F: TC3Node;
begin
  G := TC3SceneGraph.Create;
  try
    A := TC3NodeBox.Create; A.Name := 'alpha';
    B := TC3NodeText.Create; B.Name := 'beta';
    G.Root.Add(A);
    G.Root.Add(B);
    F := G.Find('alpha');
    Check('find.by_name', F = A, Format('f=%p a=%p', [Pointer(F), Pointer(A)]));
    F := G.FindByClass(TC3NodeText);
    Check('find.by_class', F = B, Format('f=%p b=%p', [Pointer(F), Pointer(B)]));
  finally
    G.Free;
  end;
end;

procedure TestEmitBudgets;
var
  G: TC3SceneGraph;
  T: TC3NodeText;
  Gr: TC3NodeGrid;
  Ax: TC3NodeAxes;
  P: TC3NodePicture;
  Dummy: TCore_Object;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    T := TC3NodeText.Create;
    T.Text := '123';
    T.Position := C3D(0, 0, -10);
    G.Root.Add(T);
    G.SortOnly;
    Check('text.one_primitive', G.World.Count = 1, Format('count=%d', [G.World.Count]));

    G.Root.Clear(True);
    Gr := TC3NodeGrid.Create;
    Gr.HalfSize := 3;
    Gr.Step := 1;
    Gr.Position := C3D(0, 0, -12);
    G.Root.Add(Gr);
    G.SortOnly;
    { 7 lines each way: two directions over -3..3 }
    Check('grid.segment_count', G.World.Count = 14, Format('count=%d', [G.World.Count]));

    G.Root.Clear(True);
    Ax := TC3NodeAxes.Create;
    Ax.Length := 2;
    Ax.Position := C3D(0, 0, -8);
    G.Root.Add(Ax);
    G.SortOnly;
    Check('axes.three_lines_and_three_labels', G.World.Count = 6,
      Format('count=%d', [G.World.Count]));

    G.Root.Clear(True);
    P := TC3NodePicture.Create;
    P.Position := C3D(0, 0, -8);
    G.Root.Add(P);
    G.SortOnly;
    Check('picture.nil_texture_emits_nothing', G.World.Count = 0,
      Format('count=%d', [G.World.Count]));

    Dummy := TCore_Object.Create;
    try
      P.Picture := Dummy;
      G.SortOnly;
      Check('picture.billboard_one_primitive', G.World.Count = 1,
        Format('count=%d', [G.World.Count]));
      P.Billboard := False;
      P.Roll := 25;
      G.SortOnly;
      Check('picture.oriented_quad_one_primitive', G.World.Count = 1,
        Format('count=%d', [G.World.Count]));
    finally
      Dummy.Free;
    end;
  finally
    G.Free;
  end;
end;

procedure TestCameraProjection;
var
  G: TC3SceneGraph;
  S: TVec2;
  C: TVec2;
  OK: Boolean;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupOrbit(RectV2(0, 0, 800, 600), C3D(0, 0, -14), 0, 0, 10, 45);
    OK := G.ProjectPoint(C3D(0, 0, -14), S);
    C := G.Viewport.CenterPoint;
    Check('camera.target_projects_to_centre',
      OK and Near(S[0], C[0], 1.0) and Near(S[1], C[1], 1.0),
      Format('s=(%.2f,%.2f) c=(%.2f,%.2f)', [S[0], S[1], C[0], C[1]]));
  finally
    G.Free;
  end;
end;

procedure TestEmitOrderOnRealEngine;
var
  G: TC3SceneGraph;
  Far_, Near_: TC3NodeBox;
  Eng: TDrawEngine;
  Rec: TRecorder;
  OverlayText: TC3NodeText;
  i: Integer;
  FirstIsFar, TextLast, LastIsNear: Boolean;
  FarColor, NearColor: TDEColor;
begin
  FarColor := C3DColor(0.95, 0.15, 0.15, 1);
  NearColor := C3DColor(0.15, 0.35, 0.95, 1);
  G := TC3SceneGraph.Create;
  Eng := TDrawEngine.Create;
  Rec := TRecorder.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    Far_ := TC3NodeBox.Create; Far_.Position := C3D(0, 0, -30); Far_.Fill := FarColor;
    Near_ := TC3NodeBox.Create; Near_.Position := C3D(0, 0, -8); Near_.Fill := NearColor;
    G.Root.Add(Far_);
    G.Root.Add(Near_);
    Eng.SetSize(640, 480);
    Eng.DrawInterface := Rec;
    { Shading multiplies the fill by the face normal dot light, so turn it off to
      compare the recorded colour with the colour the node was given. }
    G.World.FaceLight := False;
    G.Render(Eng);
    Eng.Flush;

    FirstIsFar := False;
    LastIsNear := False;
    for i := 0 to High(Rec.Fills) do
      begin
        FirstIsFar := SameColor(Rec.Fills[i], FarColor);
        Break;
      end;
    for i := High(Rec.Fills) downto 0 do
      begin
        LastIsNear := SameColor(Rec.Fills[i], NearColor);
        Break;
      end;
    Check('engine.first_filled_face_belongs_to_far_box', FirstIsFar,
      Format('fills=%d', [Length(Rec.Fills)]));
    Check('engine.last_filled_face_belongs_to_near_box', LastIsNear,
      Format('fills=%d', [Length(Rec.Fills)]));

    TextLast := False;
    if Length(Rec.Fills) > 0 then
      begin
        G.Root.Clear(True);
        Far_ := TC3NodeBox.Create; Far_.Position := C3D(0, 0, -12); Far_.Fill := NearColor;
        G.Root.Add(Far_);
        OverlayText := TC3NodeText.Create;
        OverlayText.Text := 'overlay';
        OverlayText.Layer := c3lOverlay;
        OverlayText.Position := C3D(0, 0, -12);
        G.Root.Add(OverlayText);
        Rec.Reset;
        G.Render(Eng);
        Eng.Flush;
        TextLast := Length(Rec.Texts) > 0;
        Check('engine.overlay_text_reaches_the_interface', TextLast,
          Format('texts=%d fills=%d', [Length(Rec.Texts), Length(Rec.Fills)]));
      end;
  finally
    Rec.Free;
    Eng.Free;
    G.Free;
  end;
end;

procedure TestPrimsProperty;
var
  G: TC3SceneGraph;
  B: TC3NodeBox;
  T: TC3NodeText;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    B := TC3NodeBox.Create;
    B.Position := C3D(0, 0, -10);
    G.Root.Add(B);
    T := TC3NodeText.Create;
    T.Text := 'title';
    T.Layer := c3lOverlay;
    T.Position := C3D(0, 0, -10);
    G.Root.Add(T);
    G.SortOnly;
    { Both passes are drawn, so the count a host reports has to cover both. }
    Check('graph.prims_spans_both_passes',
      (G.World.Count = 18) and (G.Overlay.Count = 1) and (G.Prims = 19),
      Format('world=%d overlay=%d prims=%d', [G.World.Count, G.Overlay.Count, G.Prims]));
  finally
    G.Free;
  end;
end;

procedure TestTreeOps;
var
  R, A, B: TC3NodeGroup;
  D: TC3Node;
  OK: Boolean;
begin
  R := TC3NodeGroup.Create;
  A := TC3NodeGroup.Create;
  B := TC3NodeGroup.Create;
  try
    R.Add(A);
    R.Add(B);
    OK := (R.IndexOfChild(A) = 0) and (R.IndexOfChild(B) = 1) and
      (A.Depth = 1) and (A.Root = R);
    Check('tree.depth_index_and_root', OK,
      Format('i0=%d i1=%d depth=%d', [R.IndexOfChild(A), R.IndexOfChild(B), A.Depth]));
    D := A.Detach;
    OK := (D = A) and (A.Parent = nil) and (R.ChildCount = 1) and (A.Depth = 0);
    Check('tree.detach_unlinks_node', OK,
      Format('same=%s parent=%p count=%d', [BoolToStr(D = A, True), Pointer(A.Parent),
      R.ChildCount]));
    R.Add(A);
    R.Remove(B, True);
    Check('tree.remove_frees_child', R.ChildCount = 1,
      Format('count=%d', [R.ChildCount]));
    R.Clear(True);
    Check('tree.clear_empties_children', R.ChildCount = 0,
      Format('count=%d', [R.ChildCount]));
  finally
    R.Free;
  end;
end;

procedure TestGroupHooks;
var
  G: TC3SceneGraph;
  P: TProbeGroup;
begin
  G := TC3SceneGraph.Create;
  try
    P := TProbeGroup.Create;
    P.RadiusHint := 5;
    P.OnEmit := P.HandleEmit;
    P.OnUpdate := P.HandleUpdate;
    G.Root.Add(P);
    G.Update(0.1);
    G.SortOnly;
    Check('group.radius_hint_drives_own_radius', Near(P.OwnRadius, 5, 1E-4),
      Format('r=%.3f', [P.OwnRadius]));
    Check('group.hooks_fire_once_per_frame',
      (P.UpdateCount = 1) and (P.EmitCount = 1),
      Format('upd=%d emit=%d', [P.UpdateCount, P.EmitCount]));
    Check('group.emits_no_geometry_by_itself', G.World.Count = 0,
      Format('count=%d', [G.World.Count]));
  finally
    G.Free;
  end;
end;

procedure TestShapeNodes;
var
  G: TC3SceneGraph;
  F: TC3NodeFace;
  L: TC3NodeLine;
  Pt: TC3NodePoint;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    F := TC3NodeFace.Create;
    F.Edge := C3DColor(1, 1, 1, 0);
    F.Position := C3D(0, 0, -10);
    F.SetPoints([C3D(-3, -2, 0), C3D(3, -2, 0), C3D(3, 2, 0), C3D(-3, 2, 0)]);
    G.Root.Add(F);
    G.SortOnly;
    Check('face.one_polygon', G.World.Count = 1, Format('count=%d', [G.World.Count]));

    G.Root.Clear(True);
    L := TC3NodeLine.Create;
    L.Position := C3D(0, 0, -10);
    L.SetPoints([C3D(-4, -2, 0), C3D(0, 2, 0), C3D(4, -2, 0), C3D(0, -4, 0)]);
    G.Root.Add(L);
    G.SortOnly;
    Check('line.one_polyline', G.World.Count = 1, Format('count=%d', [G.World.Count]));

    G.Root.Clear(True);
    Pt := TC3NodePoint.Create;
    Pt.Position := C3D(0, 0, -10);
    G.Root.Add(Pt);
    G.SortOnly;
    Check('point.one_primitive', G.World.Count = 1, Format('count=%d', [G.World.Count]));
  finally
    G.Free;
  end;
end;

procedure TestTransformRecord;
var
  N: TC3Node;
  Tf: TC3Transform;
  P, A, B: TVec3;
  S: TVec3;
begin
  N := TC3Node.Create;
  try
    Tf := TC3Transform.Yawed(C3D(1, 2, 3), 30).WithRotation(30, 15, -10);
    S := C3D(1.2, 0.9, 0.75);
    Tf.Scale := S;
    N.Transform := Tf;
    P := C3D(0.5, -0.25, 1.75);
    A := N.LocalToWorld(P);
    B := C3SMatApplyPoint(Tf.Matrix, P);
    { The record and the node must agree, otherwise a host that previews a
      transform before assigning it shows a different pose from the one drawn. }
    Check('transform.record_matrix_matches_node', NearV(A, B, 1E-4),
      Format('node=%s record=%s', [V3Str(A), V3Str(B)]));
    Check('transform.identity_is_neutral',
      NearV(C3SMatApplyPoint(TC3Transform.Identity.Matrix, C3D(2, -3, 4)),
      C3D(2, -3, 4), 1E-6) and Near(TC3Transform.Identity.Scale[2], 1, 1E-6),
      V3Str(TC3Transform.Identity.Scale));
  finally
    N.Free;
  end;
end;

procedure TestViewSize;
var
  G: TC3SceneGraph;
  W, H: Single;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    G.SetViewSize(1024, 768);
    W := G.Viewport.Rect[1, 0] - G.Viewport.Rect[0, 0];
    H := G.Viewport.Rect[1, 1] - G.Viewport.Rect[0, 1];
    Check('viewport.set_view_size_keeps_origin', (Near(W, 1024, 1)) and (Near(H, 768, 1)),
      Format('w=%.1f h=%.1f', [W, H]));
  finally
    G.Free;
  end;
end;

procedure TestPickInsideGroup;
var
  G: TC3SceneGraph;
  Grp: TC3NodeGroup;
  B: TC3NodeBox;
  Hit: TC3Node;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    Grp := TC3NodeGroup.Create;
    Grp.Position := C3D(0, 0, 0);
    B := TC3NodeBox.Create;
    B.Position := C3D(0, 0, -9);
    Grp.Add(B);
    G.Root.Add(Grp);
    G.SortOnly;
    Hit := G.Pick(G.Viewport.CenterPoint);
    { A group has no geometry of its own, so the hit must be the child that has. }
    Check('pick.returns_the_child_not_the_group', Hit = B,
      Format('hit=%p box=%p grp=%p', [Pointer(Hit), Pointer(B), Pointer(Grp)]));
  finally
    G.Free;
  end;
end;

procedure TestPictureSubdivision;
var
  G: TC3SceneGraph;
  P: TC3NodePicture;
  Dummy: TCore_Object;
  Eng: TDrawEngine;
  Rec: TRecorder;
  Cy, Wd: array of Single;
  i, j, RowN: Integer;
  tC, tW: Single;
  TopAvg, BotAvg: Single;
  Patches: Integer;
begin
  Dummy := TCore_Object.Create;
  G := TC3SceneGraph.Create;
  Eng := TDrawEngine.Create;
  Rec := TRecorder.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    P := TC3NodePicture.Create;
    P.Picture := Dummy;
    P.Billboard := False;
    P.Width := 4;
    P.Height := 4;
    { Negative pitch tips the top edge away, the classic chart wall. }
    P.Pitch := -40;
    P.Position := C3D(0, 0, -6);
    G.Root.Add(P);

    G.SortOnly;
    Check('picture.oriented_default_is_one_cell', G.World.Count = 1,
      Format('count=%d', [G.World.Count]));

    P.SubdivU := 3;
    P.SubdivV := 3;
    G.SortOnly;
    Check('picture.subdiv_3x3_emits_nine_cells', G.World.Count = 9,
      Format('count=%d', [G.World.Count]));

    P.Billboard := True;
    G.SortOnly;
    Check('picture.billboard_ignores_subdivision', G.World.Count = 1,
      Format('count=%d', [G.World.Count]));
    P.Billboard := False;

    Eng.SetSize(640, 480);
    Eng.DrawInterface := Rec;
    G.Render(Eng);
    Eng.Flush;
    Patches := Length(Rec.PicDest);
    Check('picture.each_cell_reaches_the_interface', Patches = 9,
      Format('pics=%d', [Patches]));

    if Patches = 9 then
      begin
        SetLength(Cy, Patches);
        SetLength(Wd, Patches);
        for i := 0 to Patches - 1 do
          begin
            Cy[i] := (Rec.PicDest[i].Top + Rec.PicDest[i].Bottom) * 0.5;
            Wd[i] := Rec.PicDest[i].Width;
          end;
        { Sort by screen row, then compare the row nearest the eye with the one
          farthest from it: a warped picture must show that difference. }
        for i := 0 to Patches - 2 do
          for j := i + 1 to Patches - 1 do
            if Cy[j] < Cy[i] then
              begin
                tC := Cy[i]; Cy[i] := Cy[j]; Cy[j] := tC;
                tW := Wd[i]; Wd[i] := Wd[j]; Wd[j] := tW;
              end;
        RowN := Patches div 3;
        TopAvg := 0;
        BotAvg := 0;
        for i := 0 to RowN - 1 do
            TopAvg := TopAvg + Wd[i];
        for i := Patches - RowN to Patches - 1 do
            BotAvg := BotAvg + Wd[i];
        TopAvg := TopAvg / RowN;
        BotAvg := BotAvg / RowN;
        Check('picture.subdivided_cells_follow_perspective', TopAvg < BotAvg * 0.95,
          Format('top=%.2f bottom=%.2f', [TopAvg, BotAvg]));
      end;
  finally
    Rec.Free;
    Eng.Free;
    G.Free;
    Dummy.Free;
  end;
end;

procedure TestRenderTwiceIsStable;
var
  G: TC3SceneGraph;
  B: TC3NodeBox;
  N1, N2: Integer;
begin
  G := TC3SceneGraph.Create;
  try
    G.SetupScreenAligned(RectV2(0, 0, 640, 480));
    B := TC3NodeBox.Create;
    B.Position := C3D(0, 0, -10);
    G.Root.Add(B);
    G.SortOnly;
    N1 := G.World.Count;
    G.SortOnly;
    N2 := G.World.Count;
    Check('frame.counters_do_not_accumulate', (N1 = 18) and (N2 = 18),
      Format('n1=%d n2=%d', [N1, N2]));
  finally
    G.Free;
  end;
end;

begin
  { A scene manager that leaks a node per frame is worthless, so let the RTL
    shout about leaks at shutdown. FPC gets the same check from heaptrc. }
  {$IFNDEF FPC}
  ReportMemoryLeaksOnShutdown := True;
  {$ENDIF}
  Writeln('coord3d scene manager - acceptance run');
  Writeln('--------------------------------------');
  TestYawSense;
  TestParentChain;
  TestWorldLocalRoundTrip;
  TestScaleChain;
  TestBoxPrimCount;
  TestBoxNoFillNoEdge;
  TestSortFarToNear;
  TestOverlayLayer;
  TestCulling;
  TestCullKeepsStraddlingNode;
  TestInvisibleSubtree;
  TestPickNearest;
  TestBoundsRadius;
  TestUpdateTick;
  TestDeterminism;
  TestDeepTree;
  TestFind;
  TestEmitBudgets;
  TestCameraProjection;
  TestPrimsProperty;
  TestTreeOps;
  TestGroupHooks;
  TestShapeNodes;
  TestTransformRecord;
  TestViewSize;
  TestPickInsideGroup;
  TestPictureSubdivision;
  TestRenderTwiceIsStable;
  TestEmitOrderOnRealEngine;
  Writeln('--------------------------------------');
  Writeln(Format('passed=%d failed=%d', [GPass, GFail]));
  { Set the exit code and fall off the end instead of calling Halt: Halt skips
    the scope cleanup of the Format string above and FastMM then reports a
    phantom leak that has nothing to do with the library. }
  if GFail = 0 then
    begin
      Writeln('report: coord3dscene:state=ok');
      ExitCode := 0;
    end
  else
    begin
      Writeln('report: coord3dscene:state=fail');
      ExitCode := 1;
    end;
end.
