unit _322_Coord3DLabScene;

{
  _322_Coord3DLab - 3D Coordinate Lab  (port of S:\Render_Demo\_322_Coord3DLab)

  The Delphi original is an FMX form that paints one authored page through
  Z.DrawEngine.FMX.  This port keeps the page and drops the FMX half: the page
  is painted into the host's TDrawEngine, which presents either through
  Z.DrawEngine.LCL.OpenGL or through the GDI raster presenter, so the same scene
  runs on both paths without a single line of change.

  What the page shows, unchanged from the original:
    01 DEPTH LADDER      five identical plates at z -6 .. -22.  -Z points away
                         from the eye, so each plate projects smaller; the
                         screen height of every plate is measured and printed,
                         which turns the depth law into a number the reader can
                         check (3.0x for 3x depth, not "looks smaller").
    02 ORBIT / PAINTER   a shaded box, a floor grid and world axes seen through
                         an orbit camera, painted far to near.
    03 PICTURE PLANE     one real photograph on four 3D quads: three billboards
                         that recede plus one fixed quad yawed -10 degrees, and
                         the projected pixel width of each billboard is printed.

  Deliberate differences from the Delphi source, each one a fix rather than a
  taste:
    * Font sizes.  The source used 10 and 11 px for the panel notes and the
      legends.  This suite keeps body text at 12 px so a reader can actually
      read the numbers the page is about; nothing else about the layout moved.
    * Backend caption.  The source printed the constant "LIVE FMX CANVAS".
      This port asks RenderDemo.Kit for the label of the path that is really
      presenting, so a screenshot never claims a backend it is not using.
    * Photo lookup.  The source opened "<exe>_photo.jpg" and silently fell back
      to placeholder boxes.  This port tries .jpg then .png, reports which file
      it used (or that it used none) in the run log, and keeps the framed
      placeholder so a missing asset still explains the panel.
    * Self checks.  The source logged depth / unproject / painter order values.
      They are measured here too, once, against a viewport that does not depend
      on the window size, and printed by Report, so an unattended run proves the
      projection maths instead of merely rendering something.

  Everything the demo writes lives beside the exe and is prefixed with the exe
  name; the host owns the file contract, the scene only owns the picture.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, { TVec3 and TAffineVector live here, not in Geometry2D }
  Z.Geometry3D, Z.PascalStrings, Z.MemoryRaster,
  { linked so a .jpg photograph can be decoded; without it LoadFromFile only
    knows the raw formats and the whole picture panel falls back to placeholders }
  Z.MemoryRaster.JPEG.Type_LIB,
  Z.DrawEngine, Z.DrawEngine.Coord3D,
  RenderDemo.Scene, RenderDemo.Kit;

const
  { Photo candidates, in the "<exe base>_photo.<ext>" naming the suite uses. }
  PHOTO_EXT_JPG = '_photo.jpg';
  PHOTO_EXT_PNG = '_photo.png';

  { World size of one depth plate, and of one photo quad.  Kept identical to
    the Delphi source so the two pages can be compared pixel for pixel. }
  PLATE_SIZE = 3.6;
  PIC_W = 2.6;
  PIC_H = 1.46;

  { Page geometry.  The suite header ends at y = 205 and the footer rule sits at
    y = 842, so the three panels live between those two lines with one gutter
    of 16 px and three equal columns. }
  PANEL_TOP = 222;
  PANEL_BOTTOM = 806;
  PANEL_GUTTER = 16;

  { Inset of the 3D viewport inside its panel: room for the title row on top and
    for the legend rows at the bottom. }
  SCENE_INSET_L = 12;
  SCENE_INSET_T = 42;
  SCENE_INSET_R = 12;
  SCENE_INSET_B = 34;

  { Live parameter ranges. }
  YAW_MIN = 0;    YAW_MAX = 360;  YAW_DEF = 38;
  PITCH_MIN = -60; PITCH_MAX = 70; PITCH_DEF = 20;
  FOV_MIN = 30;   FOV_MAX = 80;   FOV_DEF = 45;

type
  TCoord3DLabScene = class(TDemoScene)
  private
    FScene: TCoord3DScene;
    FPhoto: TMRaster;
    FPhotoTried: Boolean;
    FPhotoFromFile: Boolean;
    FPhotoName: string;

    FYaw, FPitch, FFov: Single;
    FLastPrims, FLastCulled: Integer;
    FSceneMs: Double;

    { Measurements of the self check, taken once against a fixed viewport. }
    FChkDone: Boolean;
    FChkDepthRatio: Single;
    FChkUnproject: Single;
    FChkPainterFirst: Single;
    FChkPainterLast: Single;
    FChkBoxPrims: Integer;
    FChkBoxCulled: Integer;
    FChkNearCulled: Integer;
    FChkNearCount: Integer;

    procedure EnsurePhoto;
    procedure RunSelfChecks;

    procedure PanelFrame(D: TDrawEngine; const R: TDERect;
      const ATitle, ANote: string; const AAccent: TDEColor);
    function SceneArea(const R: TDERect): TDERect;
    function Tint(const AIndex: Integer): TDEColor;
    procedure RenderDepthPanel(D: TDrawEngine; const R: TDERect);
    procedure RenderOrbitPanel(D: TDrawEngine; const R: TDERect; const ATime: Double);
    procedure RenderPicturePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawCounters(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewCoord3DLabScene: TDemoScene;

implementation

{ A local clamp: Z.Core exports one, Math exports another, and the two differ in
  argument type, so a local single precision helper keeps the scene free of an
  ambiguity that only shows up on one of the two compilers. }
function Clamp(const V, L, H: Single): Single;
begin
  if V < L then
      Result := L
  else if V > H then
      Result := H
  else
      Result := V;
end;

function Pick(const B: Boolean; const ATrue, AFalse: string): string;
begin
  if B then
      Result := ATrue
  else
      Result := AFalse;
end;

{ ------------------------------- lifecycle -------------------------------- }

constructor TCoord3DLabScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_322_Coord3DLab';
  M.Title := '3D COORDINATE LAB';
  M.Subtitle := 'a software camera projects 3D points into plain 2D draw commands';
  M.Description := 'three independent TCoord3DViewport panes: a depth ladder, ' +
    'an orbit scene painted far to near, and a real photograph on 3D quads';
  inherited Create(M);

  SetLiveParamSpec(0, 'YAW', YAW_MIN, YAW_MAX, YAW_DEF, ' deg');
  SetLiveParamSpec(1, 'PITCH', PITCH_MIN, PITCH_MAX, PITCH_DEF, ' deg');
  SetLiveParamSpec(2, 'FOV', FOV_MIN, FOV_MAX, FOV_DEF, ' deg');

  FYaw := YAW_DEF;
  FPitch := PITCH_DEF;
  FFov := FOV_DEF;

  FScene := TCoord3DScene.Create;
  { Fog is what makes the painter sort readable: without it the far plates and
    the far floor lines carry the same weight as the near ones. }
  FScene.FogStrength := 0.4;
end;

destructor TCoord3DLabScene.Destroy;
begin
  FScene.Free;
  FPhoto.Free;
  inherited Destroy;
end;

{ ------------------------------- photo ------------------------------------ }

{ Loads the photograph once.  The picture panel is the only consumer, so a
  missing file must not stop the page: the panel then draws a framed placeholder
  and Report says so, which is how a reviewer tells "no asset" from "no drawing". }
procedure TCoord3DLabScene.EnsurePhoto;
var
  Cand: array [0 .. 1] of string;
  I: Integer;
begin
  if FPhotoTried then
      Exit;
  FPhotoTried := True;

  Cand[0] := ArtifactPath(PHOTO_EXT_JPG);
  Cand[1] := ArtifactPath(PHOTO_EXT_PNG);

  for I := 0 to 1 do
    begin
      if not FileExists(Cand[I]) then
          Continue;
      if FPhoto = nil then
          FPhoto := TMRaster.Create;
      try
        FPhoto.LoadFromFile(Cand[I]);
        FPhoto.ReadyBits;
      except
        { A truncated or unreadable file is not a crash: drop the raster, report
          "no photo" and let the panel draw its placeholder. }
        FreeAndNil(FPhoto);
      end;
      if (FPhoto <> nil) and (FPhoto.Width > 0) and (FPhoto.Height > 0) then
        begin
          FPhotoFromFile := True;
          FPhotoName := ExtractFileName(Cand[I]);
          Exit;
        end;
    end;
end;

{ ----------------------------- self checks -------------------------------- }

{ Measured once, on a viewport of a fixed shape, so the numbers in the run log
  do not drift with the window size.  Nothing here depends on the UI. }
procedure TCoord3DLabScene.RunSelfChecks;
const
  CHK_RECT_L = -300;
  CHK_RECT_T = -200;
  CHK_RECT_R = 300;
  CHK_RECT_B = 200;
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  S: TVec2;
  P, Back: TVec3;
  Dp, Sc: Single;
  Scn: TCoord3DScene;
begin
  if FChkDone then
      Exit;
  FChkDone := True;

  Cam := C3DCameraScreenAligned;
  Cam.FieldOfView := FOV_DEF;
  Cam.NearPlane := 0.1;
  Cam.FarPlane := 400;
  View := C3DViewport(RectV2(CHK_RECT_L, CHK_RECT_T, CHK_RECT_R, CHK_RECT_B), Cam);

  { Depth law.  For a pinhole camera the pixel scale falls as 1 / depth, so three
    times the depth must be exactly one third of the scale.  A perspective divide
    with a wrong sign or a missing focal length breaks this immediately. }
  if View.ScaleAt(18) > 0 then
      FChkDepthRatio := View.ScaleAt(6) / View.ScaleAt(18)
  else
      FChkDepthRatio := 0;

  { Project then unproject at the given depth must land back on the same world
    point; anything else means the inverse pair disagree about the centre. }
  P := C3D(0.7, -0.4, -11);
  FChkUnproject := -1;
  if View.Project(P, S, Dp, Sc) then
    begin
      Back := View.Unproject(S, Dp);
      FChkUnproject := Sqrt(Sqr(Back[0] - P[0]) + Sqr(Back[1] - P[1]) +
        Sqr(Back[2] - P[2]));
    end;

  { Painter order: three plates at three depths, sorted but not emitted.  The
    first primitive of the sorted order must be the farthest one and the last
    the nearest.  PrimDepth takes a primitive index, SortedIndex maps a sorted
    position to it - reading PrimDepth(0) alone reports the insertion order and
    would "prove" the sort wrong when it is the test that is wrong. }
  Scn := TCoord3DScene.Create;
  try
    Scn.BeginScene(View);
    Scn.AddBox(C3D(0, 0, -6), C3D(1, 1, 0.1), C3DColor(1, 0, 0, 1), C3DColor(1, 1, 1, 1));
    Scn.AddBox(C3D(0, 0, -14), C3D(1, 1, 0.1), C3DColor(0, 1, 0, 1), C3DColor(1, 1, 1, 1));
    Scn.AddBox(C3D(0, 0, -30), C3D(1, 1, 0.1), C3DColor(0, 0, 1, 1), C3DColor(1, 1, 1, 1));
    Scn.SortOnly;
    if Scn.Count > 0 then
      begin
        FChkPainterFirst := Scn.PrimDepth(Scn.SortedIndex(0));
        FChkPainterLast := Scn.PrimDepth(Scn.SortedIndex(Scn.Count - 1));
      end;
  finally
    Scn.Free;
  end;

  { One box on its own: six shaded faces plus twelve edges, and nothing about it
    is behind the eye, so both counts are part of the contract. }
  Scn := TCoord3DScene.Create;
  try
    Scn.BeginScene(View);
    Scn.AddBox(C3D(0, 0, -12), C3D(2, 2, 2), C3DColor(0.2, 0.6, 0.9, 1),
      C3DColor(1, 1, 1, 1), True, 1.2);
    FChkBoxPrims := Scn.Count;
    FChkBoxCulled := Scn.Culled;
  finally
    Scn.Free;
  end;

  { Near plane.  A segment whose two ends are behind the eye (positive z with the
    screen aligned camera) must be dropped, not mirrored to the front. }
  Scn := TCoord3DScene.Create;
  try
    Scn.BeginScene(View);
    Scn.AddSegment(C3D(0, 0, 5), C3D(0, 0, 10), C3DColor(1, 1, 1, 1), 1.2);
    FChkNearCount := Scn.Count;
    FChkNearCulled := Scn.Culled;
  finally
    Scn.Free;
  end;
end;

{ ------------------------------- chrome ----------------------------------- }

procedure TCoord3DLabScene.PanelFrame(D: TDrawEngine; const R: TDERect;
  const ATitle, ANote: string; const AAccent: TDEColor);
begin
  Panel(D, R, PanelColor, C(0.145, 0.176, 0.216, 1.0), 1);
  { A three pixel accent bar on the title row: the panel colour and the accent
    of its legend are the same hue, so a reader links them without reading. }
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 30), AAccent);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 6, R[1, 0] - R[0, 0] - 26, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 16, R[1, 1] - 24, R[1, 0] - R[0, 0] - 26, ANote, 12, MutedColor);
end;

function TCoord3DLabScene.SceneArea(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + SCENE_INSET_L, R[0, 1] + SCENE_INSET_T,
    R[1, 0] - SCENE_INSET_R, R[1, 1] - SCENE_INSET_B);
end;

function TCoord3DLabScene.Tint(const AIndex: Integer): TDEColor;
begin
  case AIndex mod 5 of
    0: Result := AccentColor;
    1: Result := GreenColor;
    2: Result := AmberColor;
    3: Result := VioletColor;
    else
      Result := PinkColor;
  end;
end;

{ ------------------------------ panel 01 ---------------------------------- }

procedure TCoord3DLabScene.RenderDepthPanel(D: TDrawEngine; const R: TDERect);
const
  DepthAt: array [0 .. 4] of Single = (6, 10, 14, 18, 22);
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  I, Row: Integer;
  Z, HeightPx, Lx, Ly: Single;
  Col: TDEColor;
begin
  Cam := C3DCameraScreenAligned;
  Cam.FieldOfView := FFov;
  Cam.FarPlane := 400;
  View := C3DViewport(R, Cam);

  FScene.BeginScene(View);
  FScene.FogStrength := 0.35;
  FScene.FogStart := 18;
  FScene.FogEnd := 44;
  FScene.FogColor := BgColor;

  { A thin plate keeps the twelve edges readable while the fill still shades, so
    the ladder reads as five frames of the same size at different depths rather
    than as five different objects. }
  for I := 0 to 4 do
    begin
      Z := DepthAt[I];
      Col := Tint(I);
      FScene.AddBox(C3D(0, 0, -Z), C3D(PLATE_SIZE, PLATE_SIZE, 0.10),
        C3DAlpha(Col, 0.26), C3DAlpha(Col, 0.95), True, 1.4);
    end;

  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
  Inc(FLastCulled, FScene.Culled);

  { The legend is screen space on purpose: it must not shrink with the fov
    slider, or the measurement stops being readable exactly when it matters.
    Two rows of at most three entries keep it clear of the plates. }
  for I := 0 to 4 do
    begin
      Row := I div 3;
      Lx := R[0, 0] + 8 + (I mod 3) * 148;
      Ly := R[1, 1] - 48 + Row * 20;
      Col := Tint(I);
      HeightPx := PLATE_SIZE * View.ScaleAt(DepthAt[I]);
      D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(Col, 0.95));
      D.DrawText(Format('z-%.0f  %.0f px', [DepthAt[I], HeightPx]), 12,
        RectV2(Lx + 13, Ly, Lx + 140, Ly + 18), C3DMix(Col, InkColor, 0.5), False);
    end;
end;

{ ------------------------------ panel 02 ---------------------------------- }

procedure TCoord3DLabScene.RenderOrbitPanel(D: TDrawEngine; const R: TDERect;
  const ATime: Double);
var
  Cam, TriadCam: TCoord3DCamera;
  View, TriadView: TCoord3DViewport;
  I: Integer;
  Phase: Single;
  P, AxisTarget: TVec3;
begin
  AxisTarget := C3D(0, 1.6, -14);
  Cam.SetupOrbit(AxisTarget, FYaw, FPitch, 15, FFov);
  View := C3DViewport(R, Cam);

  FScene.BeginScene(View);
  FScene.FogStrength := 0.55;
  FScene.FogStart := 16;
  FScene.FogEnd := 42;
  FScene.FogColor := BgColor;

  FScene.AddFloorGrid(C3D(0, 0, -14), 9, 1.5, C3DColor(0.22, 0.28, 0.34, 0.55), 1.0);

  { The hero box is opaque.  The painter sort resolves its six faces well enough
    because a convex body never has two faces at the same depth. }
  FScene.AddBox(C3D(0, 1.6, -14), C3D(3.2, 3.2, 3.2),
    C3DColor(0.20, 0.62, 0.95, 0.92), C3DColor(0.85, 0.95, 1.0, 0.85), True, 1.4);

  for I := 0 to 2 do
    begin
      Phase := ATime * 0.55 + I * 2.0944;
      P := C3D(Cos(Phase) * 4.6, 1.2, -14 + Sin(Phase) * 4.6);
      FScene.AddBox(P, C3D(1.1, 1.1, 1.1), C3DColor(0.98, 0.62, 0.25, 0.9),
        C3DColor(1, 0.92, 0.8, 0.8), True, 1.2);
    end;

  FScene.AddText(Format('yaw %.0f   pitch %.0f', [FYaw, FPitch]),
    C3D(0, 4.9, -14), 12, MutedColor);

  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
  Inc(FLastCulled, FScene.Culled);

  { The axis triad is its own tiny viewport in the panel corner, not a gizmo
    standing in the world, and it is emitted after the main scene: BeginScene
    starts a fresh frame, so building it first would have thrown the floor grid
    away and drawn the boxes into the triad rectangle.  In world space the axes
    were always half hidden - the orbit cubes run a 4.6 unit ring around the
    target, so at some yaw a cube sits on the axis origin and the painter sort
    paints over it, measured hidden at yaw 0, 38 and 200.  A second camera aimed
    at the origin, in its own rectangle, shows the orientation at every angle. }
  TriadCam := C3DCameraScreenAligned;
  TriadCam.SetupOrbit(C3D(0, 0, 0), FYaw, FPitch, 6.2, 40);
  TriadView := C3DViewport(RectV2(R[1, 0] - 104, R[0, 1] + 4, R[1, 0] - 8,
    R[0, 1] + 100), TriadCam);
  FScene.BeginScene(TriadView);
  FScene.FogStrength := 0;
  FScene.AddAxes(C3D(0, 0, 0), 1.6, PinkColor, GreenColor, AccentColor, 2.0);
  FScene.AddText('X', C3D(2.1, 0, 0), 12, PinkColor);
  FScene.AddText('Y', C3D(0, 2.1, 0), 12, GreenColor);
  FScene.AddText('Z', C3D(0, 0, 2.1), 12, AccentColor);
  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
end;

{ ------------------------------ panel 03 ---------------------------------- }

procedure TCoord3DLabScene.RenderPicturePanel(D: TDrawEngine; const R: TDERect);
const
  PicZ: array [0 .. 2] of Single = (9, 15, 24);
  PicX: array [0 .. 2] of Single = (-1.75, 0.3, 3.0);
  PicY: array [0 .. 2] of Single = (2.4, 1.2, 0);
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  I: Integer;
  Wpx, Lx, Ly: Single;
  S, S2: TVec2;
  Dep, Sc: Single;
  Sour: TRectV2;
  Widths: array [0 .. 2] of Single;
begin
  Cam := C3DCameraScreenAligned;
  Cam.FieldOfView := FFov;
  Cam.FarPlane := 400;
  View := C3DViewport(R, Cam);

  FScene.BeginScene(View);
  FScene.FogStrength := 0.4;
  FScene.FogStart := 20;
  FScene.FogEnd := 46;
  FScene.FogColor := BgColor;

  if FPhoto <> nil then
      Sour := RectV2(0, 0, FPhoto.Width, FPhoto.Height)
  else
      Sour := RectV2(0, 0, 16, 9);

  { Three billboards of identical world size, staggered so they do not overlap,
    each one deeper than the last: the same photograph, three times smaller. }
  for I := 0 to 2 do
    begin
      if FPhotoFromFile then
          FScene.AddPicture(FPhoto, Sour, C3D(PicX[I], PicY[I], -PicZ[I]),
            PIC_W, PIC_H, 0, 1, True)
      else
        begin
          FScene.AddBox(C3D(PicX[I], PicY[I], -PicZ[I]), C3D(PIC_W, PIC_H, 0.05),
            C3DColor(0.2, 0.2, 0.24, 0.9), VioletColor, True, 1.2);
          FScene.AddText('photo missing', C3D(PicX[I], PicY[I], -PicZ[I]), 12, MutedColor);
        end;

      { What a reader wants to know is the projected width in pixels, so it is
        measured through the same viewport that drew the quad. }
      Wpx := 0;
      if View.Project(C3D(PicX[I] - PIC_W * 0.5, PicY[I], -PicZ[I]), S, Dep, Sc) and
        View.Project(C3D(PicX[I] + PIC_W * 0.5, PicY[I], -PicZ[I]), S2, Dep, Sc) then
          Wpx := Abs(S2[0] - S[0]);
      Widths[I] := Wpx;
    end;

  { A fixed quad: not billboarded, so it stands on the world X/Y plane and the
    camera sees it at an angle.  This is the picture path that needs a rotation
    angle and not just a centre, and the one the rotated rect fit approximates. }
  if FPhotoFromFile then
      FScene.AddPicture(FPhoto, Sour, C3D(0.2, -2.3, -12), 4.6, 2.6, -10, 0.92, False)
  else
      FScene.AddBox(C3D(0.2, -2.3, -12), C3D(4.6, 2.6, 0.05),
        C3DColor(0.2, 0.2, 0.24, 0.9), VioletColor, True, 1.2);

  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
  Inc(FLastCulled, FScene.Culled);

  { Screen space legend, one row per billboard plus the fixed quad.  The block
    is lifted six pixels above the source position: four rows ended exactly on
    the panel note, and a legend that touches a caption reads as one smudged
    sentence. }
  for I := 0 to 2 do
    begin
      Lx := R[0, 0] + 8;
      Ly := R[1, 1] - 72 + I * 19;
      D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(VioletColor, 0.85));
      D.DrawText(Format('billboard z-%.0f   %.0f px wide', [PicZ[I], Widths[I]]),
        12, RectV2(Lx + 13, Ly, R[1, 0] - 8, Ly + 18), MutedColor, False);
    end;
  Ly := R[1, 1] - 72 + 3 * 19;
  D.FillBox(RectV2(R[0, 0] + 8, Ly + 4, R[0, 0] + 17, Ly + 13),
    C3DAlpha(AccentColor, 0.85));
  D.DrawText('fixed quad z-12   yawed -10 deg', 12,
    RectV2(R[0, 0] + 21, Ly, R[1, 0] - 8, Ly + 18), MutedColor, False);
end;

{ ---------------------------- counters line ------------------------------- }

{ The counters belong to the frame that was just flushed, so they are printed
  after the three panels; printing them from the header showed the previous
  frame totals and a flat zero on the first frame. }
procedure TCoord3DLabScene.DrawCounters(D: TDrawEngine; const R: TDERect);
var
  Y, LineH, TextW: Single;
  Note: string;
  Sz: TDEVec;
begin
  LineH := 14;
  Y := R[1, 1] + 6;
  if Y + LineH > DEMO_HEIGHT - 60 then
      Y := DEMO_HEIGHT - 60 - LineH;
  Note := Format('camera fov %.0f deg   primitives %d   culled %d   scene %.2f ms',
    [FFov, FLastPrims, FLastCulled, FSceneMs]);
  { Right aligned like the original page: the left end of this line belongs to
    the DEPTH LADDER note, and two left aligned sentences one above the other
    read as one wrapped paragraph.  TDEVec is TVec2, so the measure is stored
    before it is indexed - Delphi mode rejects qualifying a function result. }
  Sz := D.GetTextSize(Note, 12);
  TextW := Sz[0];
  if TextW > R[1, 0] - R[0, 0] then
      TextW := R[1, 0] - R[0, 0];
  D.DrawText(Note, 12, RectV2(R[1, 0] - TextW, Y, R[1, 0], Y + LineH),
    MutedColor, False);
end;

{ -------------------------------- render ---------------------------------- }

procedure TCoord3DLabScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  AreaA, AreaB, AreaC: TDERect;
  W, ColW, T0: Double;
begin
  FYaw := Clamp(Ctx.LiveParam[0], YAW_MIN, YAW_MAX);
  FPitch := Clamp(Ctx.LiveParam[1], PITCH_MIN, PITCH_MAX);
  FFov := Clamp(Ctx.LiveParam[2], FOV_MIN, FOV_MAX);

  EnsurePhoto;

  DrawHeader(D, Ctx, '322  COORD3D', '3D COORDINATE LAB',
    'a software camera turns 3D points into plain 2D draw commands: lines, faces, ' +
    'text and pictures, painter sorted, no GPU state');

  { Three equal columns inside the page margins the header and footer establish. }
  W := DEMO_WIDTH;
  ColW := (W - 62 * 2 - PANEL_GUTTER * 2) / 3;
  AreaA := RectV2(62, PANEL_TOP, 62 + ColW, PANEL_BOTTOM);
  AreaB := RectV2(AreaA[1, 0] + PANEL_GUTTER, PANEL_TOP,
    AreaA[1, 0] + PANEL_GUTTER + ColW, PANEL_BOTTOM);
  AreaC := RectV2(AreaB[1, 0] + PANEL_GUTTER, PANEL_TOP,
    AreaB[1, 0] + PANEL_GUTTER + ColW, PANEL_BOTTOM);

  PanelFrame(D, AreaA, 'DEPTH LADDER', 'same plate, five depths', AccentColor);
  PanelFrame(D, AreaB, 'ORBIT / PAINTER SORT', 'shaded box, grid, axes', GreenColor);
  PanelFrame(D, AreaC, 'PICTURE PLANE', 'a real photo on 3D quads', VioletColor);
  D.Flush;

  FLastPrims := 0;
  FLastCulled := 0;
  T0 := PerfMs;

  RenderDepthPanel(D, SceneArea(AreaA));
  RenderOrbitPanel(D, SceneArea(AreaB), Ctx.Time);
  RenderPicturePanel(D, SceneArea(AreaC));

  FSceneMs := PerfMs - T0;
  D.Flush;

  { The counter line is measured against the page, not against panel A: right
    aligning it to the first panel put the numbers under the ladder instead of
    under the page edge, where the original had them. }
  DrawCounters(D, RectV2(62, PANEL_TOP, DEMO_WIDTH - 62, PANEL_BOTTOM));
  D.Flush;

  DrawFooter(D, Ctx, '-z points away from the eye: double the depth, half the pixel ' +
    'size; every panel is its own viewport, sorted far to near and clipped to its rect');
  D.Flush;
end;

procedure TCoord3DLabScene.Report(const ALog: TStrings);
begin
  RunSelfChecks;
  ALog.Add(Format('coord3d: prims=%d culled=%d fov=%.0f yaw=%.0f pitch=%.0f',
    [FLastPrims, FLastCulled, FFov, FYaw, FPitch]));
  ALog.Add(Format('coord3d: scene_ms=%.2f', [FSceneMs]));
  ALog.Add(Format('coord3d: photo=%s', [Pick(FPhotoFromFile,
    FPhotoName, 'none (placeholder quads)')]));
  if FPhotoFromFile and (FPhoto <> nil) then
      ALog.Add(Format('coord3d: photo_size=%dx%d', [FPhoto.Width, FPhoto.Height]));
  ALog.Add(Format('check_depth_law ratio=%.4f expect=3.0000', [FChkDepthRatio]));
  ALog.Add(Format('check_unproject dist=%.5f', [FChkUnproject]));
  ALog.Add(Format('check_painter_order first=%.2f last=%.2f (far first)',
    [FChkPainterFirst, FChkPainterLast]));
  ALog.Add(Format('check_box prims=%d culled=%d', [FChkBoxPrims, FChkBoxCulled]));
  ALog.Add(Format('check_nearclip count=%d culled=%d', [FChkNearCount, FChkNearCulled]));
end;

function NewCoord3DLabScene: TDemoScene;
begin
  Result := TCoord3DLabScene.Create;
end;

end.
