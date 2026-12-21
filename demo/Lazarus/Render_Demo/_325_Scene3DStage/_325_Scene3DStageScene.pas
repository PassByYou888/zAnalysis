unit _325_Scene3DStageScene;

{
  _325_Scene3DStage - 3D Scene Stage  (new page, written for this suite)

  Second page for Z.DrawEngine.Coord3D.Scene.  _324 shows the tree; this one
  shows what the graph does to a frame: it fits a camera, sorts primitives far
  to near, and flushes two passes so a label survives the solid in front of it.

    01 ORBIT STAGE      a floor, three pedestals with products and one billboard
                        label each.  The labels live in the overlay pass, so
                        turning the camera never hides a name behind a box.
    02 PAINTER ORDER    five identical plates at five depths inside ONE graph.
                        The graph is emitted and sorted without drawing first, so
                        the page can print the first and the last depth of the
                        sort - the painter order as a number, not a hope.
    03 OVERLAY PASS     a near box deliberately covers a far box, and the far
                        box keeps a label.  The page measures whether the label's
                        projected point falls inside the near box on screen and
                        reports it, so "overlay is drawn after the world" is
                        checkable instead of asserted.

  Live parameters: YAW (orbit), PITCH (orbit), DIST (orbit radius).
  The host owns SPEED, ANIMATE, RESET, SNAPSHOT and the GL / software toggle.

  Files, all beside the exe and prefixed with the exe name, are written by the
  host: _325_Scene3DStage_run.log and _325_Scene3DStage_screen.png.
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

  IN_L = 12;
  IN_T = 42;
  IN_R = 12;
  IN_B = 104;

  YAW_MIN = 0;    YAW_MAX = 360;  YAW_DEF = 40;
  PITCH_MIN = -25; PITCH_MAX = 70; PITCH_DEF = 13;
  DIST_MIN = 6;   DIST_MAX = 30;  DIST_DEF = 10;

  PLATE_COUNT = 5;

type
  TScene3DStageScene = class(TDemoScene)
  private
    FStageGraph: TC3SceneGraph;
    FOrderGraph: TC3SceneGraph;
    FOverGraph: TC3SceneGraph;

    FProducts: array [0 .. 2] of TC3NodeBox;
    FCover: TC3NodeBox;
    FHidden: TC3NodeBox;
    FHiddenLabel: TC3NodeText;

    FYaw, FPitch, FDist: Single;
    FFirstDepth, FLastDepth: Single;
    FPlatePrims: Integer;
    FLabelCovered: Boolean;
    FLabelBehind: Single;
    FStagePrims, FStageCulled: Integer;

    function TintFor(const I: Integer): TDEColor;
    procedure BuildStage;
    procedure BuildOrder;
    procedure BuildOverlay;
    procedure PanelFrame(D: TDrawEngine; const R: TDERect;
      const ATitle, ANote: string; const AAccent: TDEColor);
    function SceneArea(const R: TDERect): TDERect;
    function V3(const P: TVec3): string;
    procedure RenderStage(D: TDrawEngine; const R: TDERect; const ATime: Double);
    procedure RenderOrder(D: TDrawEngine; const R: TDERect);
    procedure RenderOverlay(D: TDrawEngine; const R: TDERect);
    procedure DrawTotals(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewScene3DStageScene: TDemoScene;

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

constructor TScene3DStageScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_325_Scene3DStage';
  M.Title := '3D SCENE STAGE';
  M.Subtitle := 'one graph per panel: an orbit stage, a measured sort, ' +
    'an overlay pass';
  M.Description :=
    'PURPOSE: show what a scene graph does to a frame - fit a camera, sort far ' +
    'to near, flush world then overlay.' + sLineBreak +
    'CLICK PATH: drag YAW and PITCH to orbit the stage and the overlay panel; ' +
    'drag DIST to change the orbit radius. Watch panel 02 reprint the first and ' +
    'last depth of the sort while DIST changes. RENDER switches GL and the ' +
    'software presenter, RESET restores defaults, SNAPSHOT writes a PNG.';
  inherited Create(M);

  SetLiveParamSpec(0, 'YAW', YAW_MIN, YAW_MAX, YAW_DEF, ' deg');
  SetLiveParamSpec(1, 'PITCH', PITCH_MIN, PITCH_MAX, PITCH_DEF, ' deg');
  SetLiveParamSpec(2, 'DIST', DIST_MIN, DIST_MAX, DIST_DEF, '');

  FYaw := YAW_DEF;
  FPitch := PITCH_DEF;
  FDist := DIST_DEF;

  FStageGraph := TC3SceneGraph.Create;
  FOrderGraph := TC3SceneGraph.Create;
  FOverGraph := TC3SceneGraph.Create;

  BuildStage;
  BuildOrder;
  BuildOverlay;
end;

destructor TScene3DStageScene.Destroy;
begin
  FStageGraph.Clear;
  FOrderGraph.Clear;
  FOverGraph.Clear;
  FStageGraph.Free;
  FOrderGraph.Free;
  FOverGraph.Free;
  inherited Destroy;
end;

{ -------------------------------- panel 01 -------------------------------- }

procedure TScene3DStageScene.BuildStage;
var
  I: Integer;
  Floor: TC3NodeGrid;
  Ped: TC3NodeBox;
  Lab: TC3NodeText;
  Ang, R, X, Z: Single;
begin
  Floor := TC3NodeGrid.Create;
  Floor.HalfSize := 7;
  Floor.Step := 1.4;
  Floor.Color := C3DColor(0.20, 0.25, 0.31, 0.5);
  Floor.LineWidth := 1.0;
  FStageGraph.Root.Add(Floor);

  for I := 0 to 2 do
    begin
      Ang := I * (2 * Pi / 3) - Pi / 6;
      R := 3.1;
      X := Cos(Ang) * R;
      Z := Sin(Ang) * R;

      Ped := TC3NodeBox.Create;
      Ped.Name := 'pedestal' + IntToStr(I);
      Ped.Size := C3D(1.5, 0.35, 1.5);
      Ped.Fill := C3DColor(0.16, 0.19, 0.24, 0.95);
      Ped.Edge := C3DColor(0.42, 0.48, 0.56, 0.9);
      Ped.EdgeWidth := 1.2;
      Ped.Position := C3D(X, 0.18, Z);
      FStageGraph.Root.Add(Ped);

      FProducts[I] := TC3NodeBox.Create;
      FProducts[I].Name := 'product' + IntToStr(I);
      FProducts[I].Size := C3D(0.95, 1.15, 0.95);
      FProducts[I].Fill := C3DAlpha(TintFor(I), 0.22);
      FProducts[I].Edge := C3DAlpha(TintFor(I), 0.95);
      FProducts[I].EdgeWidth := 1.5;
      FProducts[I].Position := C3D(X, 0.95, Z);
      FProducts[I].Yaw := -I * 22;
      FStageGraph.Root.Add(FProducts[I]);

      { Overlay: the label is flushed after every solid, so a product in front
        of another never hides the name of the one behind it. }
      Lab := TC3NodeText.Create;
      Lab.Name := 'name' + IntToStr(I);
      Lab.Text := 'P' + IntToStr(I + 1);
      Lab.PixelSize := 13;
      Lab.Color := TintFor(I);
      Lab.Center := True;
      Lab.WorldRadius := 0.6;
      Lab.Layer := c3lOverlay;
      Lab.Position := C3D(X, 1.95, Z);
      FStageGraph.Root.Add(Lab);
    end;
end;

{ -------------------------------- panel 02 -------------------------------- }

procedure TScene3DStageScene.BuildOrder;
var
  I: Integer;
  B: TC3NodeBox;
begin
  for I := 0 to PLATE_COUNT - 1 do
    begin
      B := TC3NodeBox.Create;
      B.Name := 'plate' + IntToStr(I);
      B.Size := C3D(3.0, 3.0, 0.12);
      B.Fill := C3DAlpha(TintFor(I), 0.20);
      B.Edge := C3DAlpha(TintFor(I), 0.95);
      B.EdgeWidth := 1.4;
      B.Position := C3D(0, 0, -6 - I * 5);
      FOrderGraph.Root.Add(B);
    end;
end;

{ -------------------------------- panel 03 -------------------------------- }

procedure TScene3DStageScene.BuildOverlay;
begin
  FCover := TC3NodeBox.Create;
  FCover.Name := 'cover';
  FCover.Size := C3D(3.2, 3.2, 3.2);
  FCover.Fill := C3DAlpha(GreenColor, 0.30);
  FCover.Edge := C3DAlpha(GreenColor, 0.95);
  FCover.EdgeWidth := 1.6;
  FCover.Position := C3D(-0.9, 1.7, -9);
  FOverGraph.Root.Add(FCover);

  FHidden := TC3NodeBox.Create;
  FHidden.Name := 'hidden';
  FHidden.Size := C3D(2.2, 2.2, 2.2);
  FHidden.Fill := C3DAlpha(AmberColor, 0.30);
  FHidden.Edge := C3DAlpha(AmberColor, 0.95);
  FHidden.EdgeWidth := 1.5;
  FHidden.Position := C3D(-4.29, 0.39, -11.10);
  FOverGraph.Root.Add(FHidden);

  FHiddenLabel := TC3NodeText.Create;
  FHiddenLabel.Name := 'hiddenlabel';
  FHiddenLabel.Text := 'BEHIND';
  FHiddenLabel.PixelSize := 13;
  FHiddenLabel.Color := AmberColor;
  FHiddenLabel.Center := True;
  FHiddenLabel.WorldRadius := 0.8;
  FHiddenLabel.Layer := c3lOverlay;
  FHiddenLabel.Position := C3D(-4.29, 0.39, -11.10);
  FOverGraph.Root.Add(FHiddenLabel);
end;

{ ------------------------------- helpers ---------------------------------- }

function TScene3DStageScene.TintFor(const I: Integer): TDEColor;
begin
  case I mod 5 of
    0: Result := AccentColor;
    1: Result := GreenColor;
    2: Result := AmberColor;
    3: Result := VioletColor;
    else
      Result := PinkColor;
  end;
end;

function TScene3DStageScene.V3(const P: TVec3): string;
begin
  Result := Format('%.1f, %.1f, %.1f', [P[0], P[1], P[2]]);
end;

procedure TScene3DStageScene.PanelFrame(D: TDrawEngine; const R: TDERect;
  const ATitle, ANote: string; const AAccent: TDEColor);
begin
  Panel(D, R, PanelColor, C(0.145, 0.176, 0.216, 1.0), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 30), AAccent);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 6, R[1, 0] - R[0, 0] - 26, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 16, R[1, 1] - 40, R[1, 0] - R[0, 0] - 26, ANote, 12, MutedColor);
end;

function TScene3DStageScene.SceneArea(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + IN_L, R[0, 1] + IN_T, R[1, 0] - IN_R, R[1, 1] - IN_B);
end;

{ ------------------------------ panel 01 draw ------------------------------ }

procedure TScene3DStageScene.RenderStage(D: TDrawEngine; const R: TDERect;
  const ATime: Double);
var
  I: Integer;
  Lx, Ly: Single;
  Wp: TVec3;
begin
  { A slow turntable on the products only: the pedestals stay put, so the page
    shows a child transform moving under a static parent. }
  for I := 0 to 2 do
    FProducts[I].Yaw := ATime * 24 + I * 40;

  FStageGraph.SetupOrbit(R, C3D(0, 1.25, 0), FYaw, FPitch, FDist, 45);
  FStageGraph.World.FogStrength := 0.35;
  FStageGraph.World.FogStart := 13;
  FStageGraph.World.FogEnd := 38;
  FStageGraph.World.FogColor := BgColor;
  FStageGraph.Render(D);

  FStagePrims := FStageGraph.Prims;
  FStageCulled := FStageGraph.Culled;

  Lx := R[0, 0] + 6;
  Ly := R[1, 1] + 4;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(AccentColor, 0.9));
  D.DrawText(Format('orbit yaw %.0f  pitch %.0f  dist %.0f   prims %d   culled %d',
    [FYaw, FPitch, FDist, FStagePrims, FStageCulled]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Wp := FProducts[0].WorldPosition;
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(GreenColor, 0.9));
  D.DrawText(Format('P1 world %s   labels: overlay pass', [V3(Wp)]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(VioletColor, 0.9));
  D.DrawText('products turn, pedestals do not: one child transform', 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
end;

{ ------------------------------ panel 02 draw ------------------------------ }

procedure TScene3DStageScene.RenderOrder(D: TDrawEngine; const R: TDERect);
var
  Lx, Ly: Single;
  I: Integer;
begin
  FOrderGraph.SetupOrbit(R, C3D(0, 0, -16), FYaw, FPitch, FDist + 7, 42);
  FOrderGraph.World.FogStrength := 0.5;
  FOrderGraph.World.FogStart := 18;
  FOrderGraph.World.FogEnd := 44;
  FOrderGraph.World.FogColor := BgColor;

  { Emit and sort without drawing, so the sort order can be read before the
    frame is flushed.  Render would do all three in one call and leave nothing
    to print. }
  FOrderGraph.BeginFrame;
  FOrderGraph.EmitAll;
  FOrderGraph.SortOnly;
  FPlatePrims := FOrderGraph.Prims;
  if FOrderGraph.World.Count > 0 then
    begin
      FFirstDepth := FOrderGraph.World.PrimDepth(FOrderGraph.World.SortedIndex(0));
      FLastDepth := FOrderGraph.World.PrimDepth(
        FOrderGraph.World.SortedIndex(FOrderGraph.World.Count - 1));
    end
  else
    begin
      FFirstDepth := 0;
      FLastDepth := 0;
    end;
  FOrderGraph.World.Flush(D);
  FOrderGraph.Overlay.Flush(D);

  Lx := R[0, 0] + 6;
  Ly := R[1, 1] + 4;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(AmberColor, 0.9));
  D.DrawText(Format('sorted %d prims: first depth %.1f (far)  last %.1f (near)',
    [FPlatePrims, FFirstDepth, FLastDepth]), 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(InkColor, 0.7));
  D.DrawText('five plates, five depths, one graph, painter order', 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(MutedColor, 0.9));
  for I := 0 to PLATE_COUNT - 1 do
      D.FillBox(RectV2(Lx + 13 + I * 12, Ly + 3, Lx + 20 + I * 12, Ly + 13),
        C3DAlpha(TintFor(I), 0.9));
  D.DrawText('     z -6 .. -26', 12,
    RectV2(Lx + 13 + PLATE_COUNT * 12, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
end;

{ ------------------------------ panel 03 draw ------------------------------ }

procedure TScene3DStageScene.RenderOverlay(D: TDrawEngine; const R: TDERect);
var
  Lx, Ly: Single;
  SNear, SFar, SCover: TVec2;
  RadPx, DistPx: Single;
  Sc, Dep: Single;
begin
  FOverGraph.SetupOrbit(R, C3D(0, 1.6, -11), FYaw, FPitch, FDist + 3, 45);
  FOverGraph.World.FogStrength := 0.3;
  FOverGraph.World.FogStart := 14;
  FOverGraph.World.FogEnd := 36;
  FOverGraph.World.FogColor := BgColor;
  FOverGraph.Render(D);

  { Is the far label's screen point covered by the near box?  Projected through
    the same viewport that just drew them, and compared with the near box's
    projected half width.  That turns "overlay stays readable" into a measured
    condition instead of a claim. }
  FLabelCovered := False;
  DistPx := 0;
  RadPx := 0;
  if FOverGraph.ProjectPoint(FCover.WorldPosition, SNear) and
     FOverGraph.ProjectPoint(FHiddenLabel.WorldPosition, SFar) then
    begin
      if FOverGraph.Viewport.Project(FCover.WorldPosition, SCover, Dep, Sc) then
        begin
          RadPx := 1.6 * Sc;
          DistPx := Sqrt(Sqr(SFar[0] - SNear[0]) + Sqr(SFar[1] - SNear[1]));
          FLabelCovered := DistPx < RadPx;
        end;
    end;
  FLabelBehind := DistPx;

  Lx := R[0, 0] + 6;
  Ly := R[1, 1] + 4;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(GreenColor, 0.9));
  if FLabelCovered then
      D.DrawText(Format('BEHIND label %.0f/%.0f px: covered, still drawn',
        [DistPx, RadPx]), 12, RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18),
        MutedColor, False)
  else
      D.DrawText(Format('BEHIND box %.0f px off, radius %.0f: not covered',
        [DistPx, RadPx]), 12, RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18),
        MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(AmberColor, 0.9));
  D.DrawText('world pass paints both boxes, overlay paints the label',
    12, RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
  Ly := Ly + 19;
  D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(MutedColor, 0.9));
  D.DrawText('turn YAW off 40 deg: the pair separates, label stays', 12,
    RectV2(Lx + 13, Ly, R[1, 0] - 4, Ly + 18), MutedColor, False);
end;

{ ----------------------------- totals line -------------------------------- }

procedure TScene3DStageScene.DrawTotals(D: TDrawEngine; const R: TDERect);
var
  Y: Single;
  Note: string;
  Sz: TDEVec;
  Tw: Single;
begin
  Y := R[1, 1] + 6;
  if Y + 14 > DEMO_HEIGHT - 60 then
      Y := DEMO_HEIGHT - 60 - 14;
  Note := Format('three graphs: stage %d prims, plates %d, overlay pair %d',
    [FStagePrims, FPlatePrims, FOverGraph.Prims]);
  Sz := D.GetTextSize(Note, 12);
  Tw := Sz[0];
  if Tw > R[1, 0] - R[0, 0] then
      Tw := R[1, 0] - R[0, 0];
  D.DrawText(Note, 12, RectV2(R[1, 0] - Tw, Y, R[1, 0], Y + 14), MutedColor, False);
end;

{ -------------------------------- render ---------------------------------- }

procedure TScene3DStageScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  AreaA, AreaB, AreaC, Full: TDERect;
  ColW: Single;
begin
  FYaw := ClampS(Ctx.LiveParam[0], YAW_MIN, YAW_MAX);
  FPitch := ClampS(Ctx.LiveParam[1], PITCH_MIN, PITCH_MAX);
  FDist := ClampS(Ctx.LiveParam[2], DIST_MIN, DIST_MAX);

  DrawHeader(D, Ctx, '325  SCENE3D', '3D SCENE STAGE',
    'a graph fits the camera, sorts far to near, and flushes the overlay pass ' +
    'after the world so a label survives the solid that covers it');

  ColW := (DEMO_WIDTH - PAGE_MARGIN * 2 - PANEL_GUTTER * 2) / 3;
  AreaA := RectV2(PAGE_MARGIN, PANEL_TOP, PAGE_MARGIN + ColW, PANEL_BOTTOM);
  AreaB := RectV2(AreaA[1, 0] + PANEL_GUTTER, PANEL_TOP,
    AreaA[1, 0] + PANEL_GUTTER + ColW, PANEL_BOTTOM);
  AreaC := RectV2(AreaB[1, 0] + PANEL_GUTTER, PANEL_TOP,
    AreaB[1, 0] + PANEL_GUTTER + ColW, PANEL_BOTTOM);

  PanelFrame(D, AreaA, 'ORBIT STAGE', 'pedestals, products, overlay labels', AccentColor);
  PanelFrame(D, AreaB, 'PAINTER ORDER', 'five plates, sorted, then printed', AmberColor);
  PanelFrame(D, AreaC, 'OVERLAY PASS', 'a label over the box hiding it', GreenColor);
  D.Flush;

  RenderStage(D, SceneArea(AreaA), Ctx.Time);
  D.Flush;
  RenderOrder(D, SceneArea(AreaB));
  D.Flush;
  RenderOverlay(D, SceneArea(AreaC));
  D.Flush;

  Full := RectV2(PAGE_MARGIN, PANEL_TOP, DEMO_WIDTH - PAGE_MARGIN, PANEL_BOTTOM);
  DrawTotals(D, Full);
  D.Flush;

  DrawFooter(D, Ctx, 'three viewports, one camera each: the graph walks, culls, ' +
    'sorts and flushes - the page only says what to build');
  D.Flush;
end;

procedure TScene3DStageScene.Report(const ALog: TStrings);
begin
  ALog.Add(Format('c3stage: stage prims=%d culled=%d  plates prims=%d',
    [FStagePrims, FStageCulled, FPlatePrims]));
  ALog.Add(Format('c3stage: sort first=%.2f last=%.2f (far first)',
    [FFirstDepth, FLastDepth]));
  ALog.Add(Format('c3stage: label covered=%s offset=%.1f px',
    [BoolToStr(FLabelCovered, True), FLabelBehind]));
  ALog.Add(Format('c3stage: yaw=%.0f pitch=%.0f dist=%.0f', [FYaw, FPitch, FDist]));
end;

function NewScene3DStageScene: TDemoScene;
begin
  Result := TScene3DStageScene.Create;
end;

end.
