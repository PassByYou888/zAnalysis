unit _324_Scene3DGraphScene;

{
  _324_Scene3DGraph - 3D Scene Graph  (new page, written for this suite)

  Z.DrawEngine.Coord3D is a projection: every frame a caller pushes boxes,
  faces, lines and text again, and nothing remembers where they are.
  Z.DrawEngine.Coord3D.Scene is the other half and the subject of this page:
  a persistent node tree with one world matrix per node, per node culling,
  picking, and a two pass flush (world first, then overlay so a label never
  disappears behind the solid it annotates).

  What the three panels prove, each with its own TC3SceneGraph:
    01 TREE / INHERITANCE   a turntable group owns six boxes and six labels.
                            The boxes keep a constant local position while the
                            group turns, and the page prints both the local and
                            the world position of two of them, so "children
                            inherit the parent matrix" is a number, not a claim.
    02 TRANSFORM STACK      one box with yaw / pitch / roll, an axes child and a
                            scaled child box: the axes rotate with the parent
                            and the child's world position moves although its
                            local position never changes.
    03 CULL / PICK          twenty four boxes on a turning ring, culled every
                            frame, plus four fixed screen probes answered by
                            Pick.  The hit box is repainted so the pick is
                            visible, and the frame reports visited / culled /
                            emitted / primitives so the culling decision is
                            checkable without a window.

  Live parameters: SPIN (turntable yaw), TILT (object pitch), ZOOM (orbit radius).
  The host owns SPEED, ANIMATE, RESET, SNAPSHOT and the render mode toggle; the
  same scene runs on the GL presenter and on the software one, unchanged.

  Files, all beside the exe and prefixed with the exe name, are written by the
  host: _324_Scene3DGraph_run.log and _324_Scene3DGraph_screen.png.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.MemoryRaster,
  Z.DrawEngine, Z.DrawEngine.Coord3D, Z.DrawEngine.Coord3D.Scene,
  RenderDemo.Scene, RenderDemo.Kit;

const
  PANEL_TOP = 222;
  PANEL_BOTTOM = 806;
  PANEL_GUTTER = 16;
  PAGE_MARGIN = 62;

  { Room for the panel title row on top and for three legend rows at the bottom.
    The legend is screen space on purpose: it must not shrink with the camera. }
  IN_L = 12;
  IN_T = 42;
  IN_R = 12;
  IN_B = 104;

  SPIN_MIN = 0;    SPIN_MAX = 360; SPIN_DEF = 34;
  TILT_MIN = -70;  TILT_MAX = 70;  TILT_DEF = 22;
  ZOOM_MIN = 8;    ZOOM_MAX = 30;  ZOOM_DEF = 15;

  RING_COUNT = 24;

type
  TScene3DGraphScene = class(TDemoScene)
  private
    FTreeGraph: TC3SceneGraph;
    FTfGraph: TC3SceneGraph;
    FCullGraph: TC3SceneGraph;

    FTurn: TC3NodeGroup;
    FTreeBoxes: array [0 .. 5] of TC3NodeBox;
    FTreeLabels: array [0 .. 5] of TC3NodeText;

    FTfBox: TC3NodeBox;
    FTfAxes: TC3NodeAxes;
    FTfChild: TC3NodeBox;
    FTfLabel: TC3NodeText;

    FRing: TC3NodeGroup;
    FRingBoxes: array [0 .. RING_COUNT - 1] of TC3NodeBox;
    FPicked: TC3Node;

    FSpin, FTilt, FZoom: Single;
    FVisited, FCulled, FEmitted, FPrims: Integer;
    FProbeHit: array [0 .. 3] of string;
    FProbeDepth: array [0 .. 3] of Single;
    FProbeOk: Integer;
    FProbeAim: array [0 .. 3] of Boolean;
    FAimed: array [0 .. 2] of string;

    procedure BuildTree;
    procedure BuildTransform;
    procedure BuildRing;
    procedure PanelFrame(D: TDrawEngine; const R: TDERect;
      const ATitle, ANote: string; const AAccent: TDEColor);
    function TintFor(const I: Integer): TDEColor;
    function SceneArea(const R: TDERect): TDERect;
    function V(const X, Y, Z: Single): string;
    procedure RenderTreePanel(D: TDrawEngine; const R: TDERect);
    procedure RenderTransformPanel(D: TDrawEngine; const R: TDERect);
    procedure RenderCullPanel(D: TDrawEngine; const R: TDERect; const ATime: Double);
    procedure DrawTotals(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewScene3DGraphScene: TDemoScene;

implementation

function ClampS(const Val, Lo, Hi: Single): Single;
begin
  if Val < Lo then
      Result := Lo
  else if Val > Hi then
      Result := Hi
  else
      Result := Val;
end;

{ ------------------------------- lifecycle -------------------------------- }

constructor TScene3DGraphScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_324_Scene3DGraph';
  M.Title := '3D SCENE GRAPH';
  M.Subtitle := 'a node tree: world matrices, culling, picking, ' +
    'two pass flush';
  M.Description :=
    'PURPOSE: show what Z.DrawEngine.Coord3D.Scene adds to the projection - a tree ' +
    'you keep, not primitives you re-push.' + sLineBreak +
    'CLICK PATH: drag SPIN to turn the turntable (panel 01 world positions move, ' +
    'local ones do not); drag TILT to pitch the box in panel 02 and watch its axes ' +
    'and child follow; drag ZOOM to change the orbit radius in 01 and 03. ' +
    'Click the RENDER button to compare GL with the software presenter, RESET to ' +
    'restore defaults, SNAPSHOT to write a PNG beside the exe.';
  inherited Create(M);

  SetLiveParamSpec(0, 'SPIN', SPIN_MIN, SPIN_MAX, SPIN_DEF, ' deg');
  SetLiveParamSpec(1, 'TILT', TILT_MIN, TILT_MAX, TILT_DEF, ' deg');
  SetLiveParamSpec(2, 'ZOOM', ZOOM_MIN, ZOOM_MAX, ZOOM_DEF, '');

  FSpin := SPIN_DEF;
  FTilt := TILT_DEF;
  FZoom := ZOOM_DEF;

  FTreeGraph := TC3SceneGraph.Create;
  FTfGraph := TC3SceneGraph.Create;
  FCullGraph := TC3SceneGraph.Create;

  BuildTree;
  BuildTransform;
  BuildRing;

  { Names of the three probe targets, so the legend reads "aimed -> hit" rather
    than a bare list of hits. }
  FAimed[0] := 'r2';
  FAimed[1] := 'r6';
  FAimed[2] := 'r10';
end;

destructor TScene3DGraphScene.Destroy;
begin
  { The tree owns its children, so it goes before the graph that owns the root. }
  FTreeGraph.Clear;
  FTfGraph.Clear;
  FCullGraph.Clear;
  FTreeGraph.Free;
  FTfGraph.Free;
  FCullGraph.Free;
  inherited Destroy;
end;

{ -------------------------------- panel 01 -------------------------------- }

procedure TScene3DGraphScene.BuildTree;
var
  I: Integer;
  B: TC3NodeBox;
  L: TC3NodeText;
  Trunk: TC3NodeBox;
  Ang, R: Single;
begin
  FTurn := TC3NodeGroup.Create;
  FTurn.Name := 'turntable';
  FTreeGraph.Root.Add(FTurn);

  Trunk := TC3NodeBox.Create;
  Trunk.Name := 'trunk';
  Trunk.Size := C3D(1.5, 1.5, 1.5);
  Trunk.Fill := C3DAlpha(AccentColor, 0.22);
  Trunk.Edge := C3DAlpha(AccentColor, 0.95);
  Trunk.EdgeWidth := 1.6;
  FTurn.Add(Trunk);

  R := 3.4;
  for I := 0 to 5 do
    begin
      Ang := I * (2 * Pi / 6);
      B := TC3NodeBox.Create;
      B.Name := 'sat' + IntToStr(I);
      B.Size := C3D(1.15, 1.15, 1.15);
      B.Fill := C3DAlpha(TintFor(I), 0.20);
      B.Edge := C3DAlpha(TintFor(I), 0.95);
      B.EdgeWidth := 1.4;
      B.Position := C3D(Cos(Ang) * R, 0.9, Sin(Ang) * R);
      FTurn.Add(B);
      FTreeBoxes[I] := B;

      L := TC3NodeText.Create;
      L.Name := 'lab' + IntToStr(I);
      L.Text := 'B' + IntToStr(I + 1);
      L.PixelSize := 12;
      L.Color := TintFor(I);
      L.Center := True;
      L.WorldRadius := 0.5;
      L.Layer := c3lOverlay;
      L.Position := C3D(Cos(Ang) * R, 1.9, Sin(Ang) * R);
      FTurn.Add(L);
      FTreeLabels[I] := L;
    end;
end;

{ -------------------------------- panel 02 -------------------------------- }

procedure TScene3DGraphScene.BuildTransform;
var
  Base: TC3NodeGrid;
begin
  Base := TC3NodeGrid.Create;
  Base.HalfSize := 6;
  Base.Step := 1.5;
  Base.Color := C3DColor(0.22, 0.27, 0.33, 0.55);
  Base.LineWidth := 1.0;
  FTfGraph.Root.Add(Base);

  FTfBox := TC3NodeBox.Create;
  FTfBox.Name := 'stack';
  FTfBox.Size := C3D(2.2, 2.2, 2.2);
  FTfBox.Fill := C3DAlpha(GreenColor, 0.20);
  FTfBox.Edge := C3DAlpha(GreenColor, 0.95);
  FTfBox.EdgeWidth := 1.6;
  FTfBox.Position := C3D(0, 1.6, 0);
  FTfGraph.Root.Add(FTfBox);

  { A child of the box: it inherits the box matrix, so it swings out of the box
    on its own offset without a single line of trigonometry in this unit. }
  FTfChild := TC3NodeBox.Create;
  FTfChild.Name := 'child';
  FTfChild.Size := C3D(0.9, 0.9, 0.9);
  FTfChild.Fill := C3DAlpha(AmberColor, 0.24);
  FTfChild.Edge := C3DAlpha(AmberColor, 0.95);
  FTfChild.EdgeWidth := 1.4;
  FTfChild.Position := C3D(1.75, 0, 0);
  FTfBox.Add(FTfChild);

  FTfAxes := TC3NodeAxes.Create;
  FTfAxes.Name := 'axes';
  FTfAxes.Length := 2.9;
  FTfAxes.XColor := PinkColor;
  FTfAxes.YColor := GreenColor;
  FTfAxes.ZColor := AccentColor;
  FTfAxes.LineWidth := 2.0;
  FTfAxes.ShowLabels := True;
  FTfBox.Add(FTfAxes);

  FTfLabel := TC3NodeText.Create;
  FTfLabel.Name := 'tflabel';
  FTfLabel.PixelSize := 12;
  FTfLabel.Color := InkColor;
  FTfLabel.Center := True;
  FTfLabel.WorldRadius := 1.2;
  FTfLabel.Layer := c3lOverlay;
  FTfLabel.Position := C3D(0, 2.6, 0);
  FTfBox.Add(FTfLabel);
end;

{ -------------------------------- panel 03 -------------------------------- }

procedure TScene3DGraphScene.BuildRing;
var
  I: Integer;
  B: TC3NodeBox;
  Ang, R, Y: Single;
begin
  FRing := TC3NodeGroup.Create;
  FRing.Name := 'ring';
  FCullGraph.Root.Add(FRing);

  for I := 0 to RING_COUNT - 1 do
    begin
      { A rising spiral: radius and height both grow, so at any camera the ring
        is partly inside the frustum and partly behind it, which is what makes
        the cull counter move instead of sitting at zero. }
      Ang := I * (2 * Pi / RING_COUNT);
      R := 2.6 + I * 0.34;
      Y := 0.6 + I * 0.09;
      B := TC3NodeBox.Create;
      B.Name := 'r' + IntToStr(I);
      B.Size := C3D(0.8, 0.8, 0.8);
      B.Fill := C3DAlpha(VioletColor, 0.18);
      B.Edge := C3DAlpha(VioletColor, 0.9);
      B.EdgeWidth := 1.2;
      B.Position := C3D(Cos(Ang) * R, Y, Sin(Ang) * R);
      FRing.Add(B);
      FRingBoxes[I] := B;
    end;

  { One box behind the eye on purpose: it must be culled every frame, which is
    the only way the page can show that culling is on and not merely claimed. }
  B := TC3NodeBox.Create;
  B.Name := 'behind';
  B.Size := C3D(1, 1, 1);
  B.Fill := C3DAlpha(PinkColor, 0.18);
  B.Edge := C3DAlpha(PinkColor, 0.9);
  B.Position := C3D(0, 0, 26);
  FCullGraph.Root.Add(B);

  { Four boxes high above the camera target: inside the world, outside the
    frustum, so the cull counter is a number a reader can predict. }
  for I := 0 to 3 do
    begin
      B := TC3NodeBox.Create;
      B.Name := 'high' + IntToStr(I);
      B.Size := C3D(1, 1, 1);
      B.Fill := C3DAlpha(PinkColor, 0.16);
      B.Edge := C3DAlpha(PinkColor, 0.85);
      B.Position := C3D(-6 + I * 4, 20, 0);
      FCullGraph.Root.Add(B);
    end;
end;

{ ------------------------------- helpers ---------------------------------- }

function TScene3DGraphScene.TintFor(const I: Integer): TDEColor;
begin
  case I mod 6 of
    0: Result := AccentColor;
    1: Result := GreenColor;
    2: Result := AmberColor;
    3: Result := VioletColor;
    4: Result := PinkColor;
    else
      Result := C(0.55, 0.82, 0.95, 1);
  end;
end;

function TScene3DGraphScene.V(const X, Y, Z: Single): string;
begin
  Result := Format('%.1f, %.1f, %.1f', [X, Y, Z]);
end;

procedure TScene3DGraphScene.PanelFrame(D: TDrawEngine; const R: TDERect;
  const ATitle, ANote: string; const AAccent: TDEColor);
begin
  Panel(D, R, PanelColor, C(0.145, 0.176, 0.216, 1.0), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 30), AAccent);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 6, R[1, 0] - R[0, 0] - 26, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 16, R[1, 1] - 40, R[1, 0] - R[0, 0] - 26, ANote, 12, MutedColor);
end;

function TScene3DGraphScene.SceneArea(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + IN_L, R[0, 1] + IN_T, R[1, 0] - IN_R, R[1, 1] - IN_B);
end;

{ ------------------------------ panel 01 draw ------------------------------ }

procedure TScene3DGraphScene.RenderTreePanel(D: TDrawEngine; const R: TDERect);
var
  I: Integer;
  Lx, Ly: Single;
  Wp, Lp: TVec3;
begin
  FTurn.Yaw := FSpin;

  FTreeGraph.SetupOrbit(R, C3D(0, 0.95, 0), 30, 19, FZoom * 0.86, 45);
  FTreeGraph.World.FogStrength := 0.35;
  FTreeGraph.World.FogStart := 14;
  FTreeGraph.World.FogEnd := 40;
  FTreeGraph.World.FogColor := BgColor;
  FTreeGraph.Render(D);

  { Two children printed with both positions: the local column is the constant
    the tree was built with, the world column is what the parent matrix did to
    it.  Reading them side by side is the whole argument of this panel. }
  for I := 0 to 1 do
    begin
      Lx := R[0, 0] + 6;
      Ly := R[1, 1] + 4 + I * 19;
      Lp := FTreeBoxes[I].Position;
      Wp := FTreeBoxes[I].WorldPosition;
      D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(TintFor(I), 0.9));
      D.DrawText(Format('B%d local %s  world %s', [I + 1, V(Lp[0], Lp[1], Lp[2]),
        V(Wp[0], Wp[1], Wp[2])]), 12,
        RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
    end;
  Lx := R[0, 0] + 6;
  Ly := R[1, 1] + 4 + 2 * 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(AccentColor, 0.9));
  D.DrawText(Format('turntable yaw %.0f deg   nodes %d', [FSpin,
    FTreeGraph.Root.CountSubtree - 1]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
end;

{ ------------------------------ panel 02 draw ------------------------------ }

procedure TScene3DGraphScene.RenderTransformPanel(D: TDrawEngine; const R: TDERect);
var
  Lx, Ly: Single;
  Corner, WorldCorner: TVec3;
  Wp: TVec3;
begin
  FTfBox.Pitch := FTilt;
  FTfBox.Yaw := FSpin * 0.5;
  FTfBox.Roll := FTilt * 0.5;
  FTfLabel.Text := Format('pitch %.0f  roll %.0f', [FTilt, FTilt * 0.5]);

  FTfGraph.SetupOrbit(R, C3D(0, 1.7, 0), 38, 16, 12, 42);
  FTfGraph.World.FogStrength := 0.25;
  FTfGraph.World.FogStart := 12;
  FTfGraph.World.FogEnd := 34;
  FTfGraph.World.FogColor := BgColor;
  FTfGraph.Render(D);

  Corner := C3D(1.1, 1.1, 1.1);
  WorldCorner := FTfBox.LocalToWorld(Corner);
  Wp := FTfChild.WorldPosition;

  Lx := R[0, 0] + 6;
  Ly := R[1, 1] + 4;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(GreenColor, 0.9));
  D.DrawText(Format('corner (1.1,1.1,1.1) -> world %s', [V(WorldCorner[0],
    WorldCorner[1], WorldCorner[2])]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(AmberColor, 0.9));
  D.DrawText(Format('child local 1.75,0,0 -> world %s', [V(Wp[0], Wp[1], Wp[2])]),
    12, RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(InkColor, 0.7));
  D.DrawText('axes are a child node: they rotate with the box', 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
end;

{ ------------------------------ panel 03 draw ------------------------------ }

procedure TScene3DGraphScene.RenderCullPanel(D: TDrawEngine; const R: TDERect;
  const ATime: Double);
const
  { Probes 0..2 are aimed at three particular ring boxes: their world centre is
    projected first, so the probe lands on a box the page knows by name and the
    result can be checked ("the box I aimed at is the box I hit").  Probe 3 aims
    at an empty corner, where the honest answer is nil. }
  ProbeIdx: array [0 .. 2] of Integer = (2, 6, 10);
  EmptyU = 0.10;
  EmptyV = 0.12;
var
  I: Integer;
  P: TVec2;
  Hit, Want: TC3Node;
  Lx, Ly: Single;
  Inside: Boolean;
  ProbeU: array [0 .. 3] of Single;
  ProbeV: array [0 .. 3] of Single;
begin
  ProbeU[3] := EmptyU;
  ProbeV[3] := EmptyV;
  FProbeAim[3] := True;
  FRing.Yaw := ATime * 16;

  FCullGraph.SetupOrbit(R, C3D(0, 2.0, 0), 42, 21, 14.5, 45);
  FCullGraph.World.FogStrength := 0.45;
  FCullGraph.World.FogStart := 14;
  FCullGraph.World.FogEnd := 40;
  FCullGraph.World.FogColor := BgColor;

  { Project the three target boxes to screen.  The viewport and camera are set,
    the world matrices are forced by SyncWorld, so the projection here is the
    same one Render will use a few lines later. }
  for I := 0 to 2 do
    begin
      Want := FRingBoxes[ProbeIdx[I]];
      Want.SyncWorld;
      FProbeAim[I] := False;
      if FCullGraph.ProjectPoint(Want.WorldPosition, P) then
        { A box that projects outside this panel has no screen position to probe;
          saying "out" is honest, clamping it to the edge would invent a miss. }
        if (P[0] >= R[0, 0]) and (P[0] <= R[1, 0]) and
           (P[1] >= R[0, 1]) and (P[1] <= R[1, 1]) then
          begin
            ProbeU[I] := (P[0] - R[0, 0]) / (R[1, 0] - R[0, 0]);
            ProbeV[I] := (P[1] - R[0, 1]) / (R[1, 1] - R[0, 1]);
            FProbeAim[I] := True;
          end;
    end;

  { Answer all four probes before the frame is flushed, so the hit box can be
    repainted in the same frame the result is printed for. }
  FPicked := nil;
  FProbeOk := 0;
  for I := 0 to 3 do
    begin
      if not FProbeAim[I] then
        begin
          FProbeHit[I] := 'out';
          Continue;
        end;
      P := vec2(R[0, 0] + (R[1, 0] - R[0, 0]) * ProbeU[I],
        R[0, 1] + (R[1, 1] - R[0, 1]) * ProbeV[I]);
      Inside := (P[0] >= R[0, 0]) and (P[0] <= R[1, 0]) and (P[1] >= R[0, 1]) and
        (P[1] <= R[1, 1]);
      if Inside then
          Hit := FCullGraph.Pick(P)
      else
          Hit := nil;
      if Hit <> nil then
        begin
          FProbeHit[I] := Hit.Name;
          if I < 3 then
            begin
              if Hit = FRingBoxes[ProbeIdx[I]] then
                  Inc(FProbeOk);
              if FPicked = nil then
                  FPicked := Hit;
            end;
        end
      else
          FProbeHit[I] := '-';
    end;

  for I := 0 to RING_COUNT - 1 do
    if FRingBoxes[I] = FPicked then
      begin
        FRingBoxes[I].Fill := C3DAlpha(AmberColor, 0.55);
        FRingBoxes[I].Edge := C3DAlpha(InkColor, 1.0);
      end
    else
      begin
        FRingBoxes[I].Fill := C3DAlpha(VioletColor, 0.18);
        FRingBoxes[I].Edge := C3DAlpha(VioletColor, 0.9);
      end;

  FCullGraph.Render(D);

  FVisited := FCullGraph.Visited;
  FCulled := FCullGraph.Culled;
  FEmitted := FCullGraph.Emitted;
  FPrims := FCullGraph.Prims;

  { Probe markers sit on top of the 3D frame: a small filled square at each fixed
    point, amber when the ray found a box there and dim when it did not. }
  for I := 0 to 3 do
    begin
      P := vec2(R[0, 0] + (R[1, 0] - R[0, 0]) * ProbeU[I],
        R[0, 1] + (R[1, 1] - R[0, 1]) * ProbeV[I]);
      if FProbeHit[I] = '-' then
          D.FillBox(RectV2(P[0] - 2, P[1] - 2, P[0] + 2, P[1] + 2),
            C3DAlpha(MutedColor, 0.9))
      else
          D.FillBox(RectV2(P[0] - 3, P[1] - 3, P[0] + 3, P[1] + 3),
            C3DAlpha(AmberColor, 1.0));
    end;

  Lx := R[0, 0] + 6;
  Ly := R[1, 1] + 4;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(VioletColor, 0.9));
  D.DrawText(Format('visited %d   culled %d   emitted %d   prims %d',
    [FVisited, FCulled, FEmitted, FPrims]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(AmberColor, 0.9));
  D.DrawText(Format('probe %s->%s  %s->%s  %s->%s  corner->%s',
    [FAimed[0], FProbeHit[0], FAimed[1], FProbeHit[1], FAimed[2], FProbeHit[2],
     FProbeHit[3]]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(PinkColor, 0.9));
  D.DrawText(Format('aimed -> nearest hit; %d of 3 centres unoccluded', [FProbeOk]),
    12, RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
end;

{ ----------------------------- totals line -------------------------------- }

procedure TScene3DGraphScene.DrawTotals(D: TDrawEngine; const R: TDERect);
var
  Y: Single;
  Note: string;
  Sz: TDEVec;
  Tw: Single;
begin
  Y := R[1, 1] + 6;
  if Y + 14 > DEMO_HEIGHT - 60 then
      Y := DEMO_HEIGHT - 60 - 14;
  Note := Format('graph size: tree %d nodes, stack %d, ring %d   primitives %d   culled %d',
    [FTreeGraph.Root.CountSubtree, FTfGraph.Root.CountSubtree,
     FCullGraph.Root.CountSubtree, FPrims, FCulled]);
  Sz := D.GetTextSize(Note, 12);
  Tw := Sz[0];
  if Tw > R[1, 0] - R[0, 0] then
      Tw := R[1, 0] - R[0, 0];
  D.DrawText(Note, 12, RectV2(R[1, 0] - Tw, Y, R[1, 0], Y + 14), MutedColor, False);
end;

{ -------------------------------- render ---------------------------------- }

procedure TScene3DGraphScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  AreaA, AreaB, AreaC, Full: TDERect;
  ColW: Single;
begin
  FSpin := ClampS(Ctx.LiveParam[0], SPIN_MIN, SPIN_MAX);
  FTilt := ClampS(Ctx.LiveParam[1], TILT_MIN, TILT_MAX);
  FZoom := ClampS(Ctx.LiveParam[2], ZOOM_MIN, ZOOM_MAX);

  DrawHeader(D, Ctx, '324  SCENE3D', '3D SCENE GRAPH',
    'a node tree you keep: one world matrix per node, per node culling, screen ' +
    'picking, and an overlay pass drawn after the world so labels stay readable');

  ColW := (DEMO_WIDTH - PAGE_MARGIN * 2 - PANEL_GUTTER * 2) / 3;
  AreaA := RectV2(PAGE_MARGIN, PANEL_TOP, PAGE_MARGIN + ColW, PANEL_BOTTOM);
  AreaB := RectV2(AreaA[1, 0] + PANEL_GUTTER, PANEL_TOP,
    AreaA[1, 0] + PANEL_GUTTER + ColW, PANEL_BOTTOM);
  AreaC := RectV2(AreaB[1, 0] + PANEL_GUTTER, PANEL_TOP,
    AreaB[1, 0] + PANEL_GUTTER + ColW, PANEL_BOTTOM);

  PanelFrame(D, AreaA, 'TREE / INHERITANCE', 'a turntable owns boxes and labels', AccentColor);
  PanelFrame(D, AreaB, 'TRANSFORM STACK', 'yaw / pitch / roll, axes, child', GreenColor);
  PanelFrame(D, AreaC, 'CULL / PICK', 'spiral ring, four screen pick probes', VioletColor);
  D.Flush;

  RenderTreePanel(D, SceneArea(AreaA));
  D.Flush;
  RenderTransformPanel(D, SceneArea(AreaB));
  D.Flush;
  RenderCullPanel(D, SceneArea(AreaC), Ctx.Time);
  D.Flush;

  Full := RectV2(PAGE_MARGIN, PANEL_TOP, DEMO_WIDTH - PAGE_MARGIN, PANEL_BOTTOM);
  DrawTotals(D, Full);
  D.Flush;

  DrawFooter(D, Ctx, 'the tree is built once: every frame only walks it - culled ' +
    'nodes cost nothing, overlay labels are flushed after the world pass');
  D.Flush;
end;

procedure TScene3DGraphScene.Report(const ALog: TStrings);
begin
  ALog.Add(Format('c3scene: nodes tree=%d stack=%d ring=%d',
    [FTreeGraph.Root.CountSubtree, FTfGraph.Root.CountSubtree,
     FCullGraph.Root.CountSubtree]));
  ALog.Add(Format('c3scene: ring visited=%d culled=%d emitted=%d prims=%d',
    [FVisited, FCulled, FEmitted, FPrims]));
  ALog.Add(Format('c3scene: probe1=%s probe2=%s probe3=%s probe4=%s matches=%d/3',
    [FProbeHit[0], FProbeHit[1], FProbeHit[2], FProbeHit[3], FProbeOk]));
  ALog.Add(Format('c3scene: spin=%.0f tilt=%.0f zoom=%.0f', [FSpin, FTilt, FZoom]));
end;

function NewScene3DGraphScene: TDemoScene;
begin
  Result := TScene3DGraphScene.Create;
end;

end.
