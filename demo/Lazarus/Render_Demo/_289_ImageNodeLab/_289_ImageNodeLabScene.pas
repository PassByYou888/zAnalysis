unit _289_ImageNodeLabScene;
{ IMAGE NODE LAB.

  Ported from S:\Render_Demo\_289_ImageNodeLab (Delphi 13 / FMX).

  The same subject as 288, pushed further: one parented rig, the identical
  numbers with no parents at all, seven pictures that fly in world space, and a
  pick pass that draws bounds, probes and the view rectangle with the artwork
  switched off.

  The four cells:
    01 RIG     hull, three plumes, mount, ring, barrel, tube, flash; six
               textures, ten nodes, labels placed with collision avoidance
    02 LOOSE   every part re-parented to the scene root: the hull turns and
               nothing follows, with a ghost ring at each part's rightful place
    03 FLYERS  world-space sprites with their own heading and a panning camera;
               the field size is measured from the cell, not hard coded
    04 PICK    bounds circles, three hit probes and a cull count against the
               cell rectangle rather than the page

  Differences from the Delphi source, all forced by this port:
    * textures are TMRaster, so the TRasterSlot bridge is gone and one scene
      hands the same raster to every sprite that wants it;
    * the page rectangle and the two layout checks come from this port's frame
      (62 / 232 / 62 / 92) instead of the suite's old one;
    * the top row is capped at 0.66 of the content height, which keeps the
      bottom band usable at page width;
    * captions are 10 pt and shortened to fit a 264 px cell. }

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils,
  Classes,
  Math,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.Node,
  RenderDemo.Scene,
  RenderDemo.Kit;

const
  { Artwork sizes in pixels, which are also world units at zoom 1. }
  HULL_W = 168;
  HULL_H = 68;
  PLUME_W = 64;
  PLUME_H = 30;
  RING_W = 46;
  RING_H = 46;
  TUBE_W = 76;
  TUBE_H = 13;
  FLASH_W = 24;
  FLASH_H = 24;
  FLYER_W = 30;
  FLYER_H = 30;

  { Texture slots: the rig shares six bitmaps, the flyers reuse the last one. }
  A_HULL = 0;
  A_PLUME = 1;
  A_RING = 2;
  A_TUBE = 3;
  A_FLASH = 4;
  A_FLYER = 5;
  ASSET_COUNT = 6;

  FLYER_COUNT = 7;

  { Page grid, shared with 282 .. 288. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  YAW_MIN = 0;
  YAW_MAX = 360;
  YAW_DEF = 30;
  TUR_MIN = 0;
  TUR_MAX = 360;
  TUR_DEF = 40;
  ZOOM_MIN = 40;
  ZOOM_MAX = 200;
  ZOOM_DEF = 100;

  { Depth-first order of the rig as the tree panel prints it. }
  TREE_MAX = 10;

  { Rungs walked by a node name in the pick cell.  Ten names do not fit in six
    rungs on a 1240 board, and a name nobody can read is the same as no name. }
  NAME_RUNGS = 10;
  NAME_LADDER: array [0 .. NAME_RUNGS - 1, 0 .. 1] of Single =
    ((5, 3), (5, 17), (5, -13), (48, 3), (48, 17), (-56, 3), (5, 31), (48, 31),
     (-56, 17), (-56, 31));

  { Background of a cell's picture box; the cells all use it so the composite
    has no visible seam. }
  SCENE_BG_R = 8;
  SCENE_BG_G = 12;
  SCENE_BG_B = 18;

type
  { Page geometry for one window size.  Kept in one place so the self check can
    answer "does the bottom band still fit" without duplicating arithmetic. }
  TPageLayout = record
    Content: TDERect;
    RowA: TDERect;
    RowB: TDERect;
    CellW: Single;
  end;

  TImageNodeScene = class(TDemoScene)
  private
    FAssets: array [0 .. ASSET_COUNT - 1] of TMRaster;
    FAssetNames: array [0 .. ASSET_COUNT - 1] of string;
    FFromFile: Integer;
    FSaved: Integer;
    FLoaded: Boolean;
    FBuildMs: Double;
    FDrawMs: Double;

    { Fit geometry: the farthest reach of the rig from its own origin, the half
      extent of the picture box, and the zoom the box allows.  Held as fields
      because both the captions and the readings print them. }
    FRigRadius: Single;
    FBoxHalf: Single;
    FFitZoom: Single;
    FLabelsPlaced: Integer;
    FLabelsDropped: Integer;

    FPageW, FPageH: Integer;

    { The parented rig. }
    FScene: TZNodeScene;
    FActor: TZNode;
    FHull: TZNodeSprite;
    FPlumes: array [0 .. 2] of TZNodeSprite;
    FMount: TZNode;
    FRing: TZNodeSprite;
    FBarrel: TZNode;
    FTube: TZNodeSprite;
    FMuzzle: TZNodeSprite;
    FTree: array [0 .. TREE_MAX - 1] of TZNode;

    { The same local values, no parents at all. }
    FLooseScene: TZNodeScene;
    FLooseHull: TZNodeSprite;
    FLooseParts: array [0 .. 5] of TZNodeSprite;

    { World-space flyers with their own camera. }
    FFlyScene: TZNodeScene;
    FFlyers: array [0 .. FLYER_COUNT - 1] of TZNodeSprite;

    FLogList: TStrings;
    FViewW, FViewH: Integer;
    FLastYaw: Single;
    FLastTurret: Single;
    FLastZoom: Single;
    FProbeName: array [0 .. 2] of string;
    FProbeWorld: array [0 .. 2] of TDEVec;
    FNodeCount: Integer;
    FCulled: Integer;
    FNamesShown: Integer;
    FNamesDropped: Integer;
    FShownFlyers: Integer;

    { Flight field in world units.  DrawFlyCell measures the picture box and
      hands the numbers in, so a narrow window gets a smaller field instead of
      pictures flying outside the frame. }
    FFlyAmpX, FFlyAmpY: Single;
    FFlyPanX, FFlyPanY: Single;
    FFlyMargin: array [0 .. FLYER_COUNT - 1] of Single;
    FFlyBox: TDERect;

    procedure LoadOrBuildAssets;
    procedure NodeLogEvent(const S: string);
    procedure BuildRigScenes(const AW, AH: Integer);
    procedure FreeScenes;
    function MakeSprite(const AIndex: Integer; const AName: string;
      const AW, AH: Single): TZNodeSprite;
    procedure DriveScene(const AT, AYaw, ATurret, AZoom: Single);
    procedure FlyerPos(const AIndex: Integer; const AT: Double; out X, Y: Single);
    procedure FlyerHeading(const AIndex: Integer; const AT: Double; out ADeg: Single);
    procedure UpdateFlyerLocals(const AT: Double);
    procedure DrawPartLabels(E: TDrawEngine; S: TZNodeScene; const Box: TDERect);
    procedure SetupSceneView(S: TZNodeScene; const OriginX, OriginY, AZoom: Single);
    procedure DrawRigCell(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawLooseCell(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawFlyCell(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawPickCell(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawTreePanel(D: TDrawEngine; const R: TDERect);
    procedure DrawTransformPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawCardsPanel(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewImageNodeScene: TDemoScene;

implementation

{ ------------------------------ small helpers ---------------------------- }

function OkWord(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

function ClampF(const V, ALo, AHi: Single): Single;
begin
  if V < ALo then
      Result := ALo
  else if V > AHi then
      Result := AHi
  else
      Result := V;
end;

function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

{ Degrees folded into [0, 360): the slider and the animation both add up without
  bound, and a node angle of 7430 deg is the same pose as 230 deg. }
function Wrap360(const ADeg: Single): Single;
begin
  Result := ADeg - Floor(ADeg / 360) * 360;
  if Result < 0 then
      Result := Result + 360;
end;

{ Smallest absolute angle between two directions, in degrees: "mod" does not
  exist for floats and the naive subtraction is wrong across the 0/360 seam. }
function AngDiff(const A, B: Single): Single;
var
  D: Single;
begin
  D := Wrap360(A - B);
  if D > 180 then
      D := 360 - D;
  Result := Abs(D);
end;

{ Membership test for the hull artwork: a capsule along the +X axis. }
function InCapsule(const X, Y: Single; const ARadius: Single;
  const AX0, AX1, AY: Single): Boolean;
var
  CX, DY: Single;
begin
  CX := Min(Max(X, AX0), AX1);
  DY := Y - AY;
  Result := Sqr(X - CX) + Sqr(DY) <= Sqr(ARadius);
end;

function InEllipse(const X, Y, ACX, ACY, ARX, ARY: Single): Boolean;
begin
  Result := Sqr((X - ACX) / ARX) + Sqr((Y - ACY) / ARY) <= 1;
end;

{ ------------------------------ the artwork ------------------------------- }

{ The hull: a capsule with plating, a cockpit and a bright nose wedge, painted
  so that "forward" (+X) and "up" are unmistakable after any rotation.  Alpha is
  zero outside the silhouette: the parts are drawn over each other and a
  rectangular hull would hide the nozzles behind a black box. }
procedure BuildHullRaster(R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CY, HH, T, A, Glow: Single;
  In_, Edge, Nose, Cockpit: Boolean;
  Col: TRColor;
begin
  R.SetSize(AW, AH);
  CY := (AH - 1) * 0.5;
  HH := AH * 0.40;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        In_ := InCapsule(X, Y, HH, AW * 0.24, AW * 0.76, CY);
        if not In_ then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        Edge := not InCapsule(X - 2, Y, HH, AW * 0.24, AW * 0.76, CY) or
          not InCapsule(X + 2, Y, HH, AW * 0.24, AW * 0.76, CY) or
          not InCapsule(X, Y - 2, HH, AW * 0.24, AW * 0.76, CY) or
          not InCapsule(X, Y + 2, HH, AW * 0.24, AW * 0.76, CY);
        { Vertical ramp: lit along the spine, dark at the belly. }
        T := Abs(Y - CY) / Max(1, HH);
        A := 1 - T * 0.55;
        Col := RColor(ClampByte(Round((52 + 40 * A) * (0.85 + 0.3 * X / AW))),
          ClampByte(Round((62 + 46 * A) * (0.85 + 0.3 * X / AW))),
          ClampByte(Round((78 + 54 * A) * (0.85 + 0.3 * X / AW))), 255);
        { Three plate seams: they make the rotation readable at any angle. }
        if (Abs(X - AW * 0.34) < 1.2) or (Abs(X - AW * 0.52) < 1.2) or
          (Abs(X - AW * 0.70) < 1.2) then
            Col := RColor(26, 32, 42, 255);
        { Nose wedge: amber, the front of the ship. }
        Nose := (X > AW * 0.84) and (Abs(Y - CY) < (AW - X) * 0.55);
        if Nose then
            Col := RColor(250, 190, 70, 255);
        { Cockpit bubble. }
        Cockpit := InEllipse(X, Y, AW * 0.72, CY, AW * 0.075, HH * 0.46);
        if Cockpit then
          begin
            Glow := 1 - Abs(Y - CY) / Max(1, HH * 0.46);
            Col := RColor(120, ClampByte(Round(200 + 40 * Glow)), 240, 255);
          end;
        if Edge then
            Col := RColor(168, 188, 208, 255);
        R.Pixel[X, Y] := Col;
      end;
end;

{ The plume: a flame whose wide, bright end sits at the nozzle (+X) and whose
  tip fades to nothing on the left.  It is attached behind the hull with no
  extra rotation because the artwork already points backwards. }
procedure BuildPlumeRaster(R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CY, HalfW, T, Body, Core: Single;
begin
  R.SetSize(AW, AH);
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        T := X / Max(1, AW - 1);
        HalfW := (AH * 0.46) * Power(T, 0.55);
        Body := 1 - Abs(Y - CY) / Max(0.001, HalfW);
        if (HalfW <= 0.2) or (Body <= 0) then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        { Brighter and whiter towards the nozzle, deep blue at the tip. }
        Core := Power(Body, 0.7) * Power(T, 0.9);
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(40 + 215 * Core)),
          ClampByte(Round(90 + 140 * Core)),
          ClampByte(Round(255 - 120 * Core)),
          ClampByte(Round(215 * Power(Body, 0.75) * Power(T, 0.65))));
      end;
end;

{ The turret base: an annulus with four bolts, transparent in the middle so the
  hull plate shows through and the part reads as mounted rather than pasted. }
procedure BuildRingRaster(R: TMRaster; const AW, AH: Integer);
var
  X, Y, I: Integer;
  CX, CY, D, A: Single;
  Bolt: Boolean;
begin
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        D := Sqrt(Sqr(X - CX) + Sqr(Y - CY)) / (AW * 0.5);
        if D > 1.0 then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        if D < 0.42 then
          begin
            { Open middle: a dark well, not a hole, so the part still reads
              against the hull. }
            R.Pixel[X, Y] := RColor(24, 30, 38, 190);
            Continue;
          end;
        A := ArcTan2(Y - CY, X - CX) * 180 / Pi;
        Bolt := False;
        for I := 0 to 3 do
          if AngDiff(A, I * 90) < 12 then
              Bolt := D > 0.66;
        if Bolt then
            R.Pixel[X, Y] := RColor(250, 240, 210, 255)
        else if (D > 0.60) and (D < 0.64) then
            R.Pixel[X, Y] := RColor(70, 58, 30, 255)
        else
            R.Pixel[X, Y] := RColor(250, 190, 70, 255);
      end;
end;

{ The gun tube: a bar with a dark bore at the muzzle end, forward = +X. }
procedure BuildTubeRaster(R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CY, HH, T: Single;
begin
  R.SetSize(AW, AH);
  CY := (AH - 1) * 0.5;
  HH := AH * 0.5 - 1;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        if Abs(Y - CY) > HH then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        T := 1 - Abs(Y - CY) / Max(1, HH);
        if X > AW - 6 then
            R.Pixel[X, Y] := RColor(18, 22, 28, 255)
        else if Abs(Y - CY) > HH - 2 then
            R.Pixel[X, Y] := RColor(150, 170, 190, 255)
        else
            R.Pixel[X, Y] := RColor(ClampByte(Round(70 + 40 * T)),
              ClampByte(Round(78 + 44 * T)), ClampByte(Round(92 + 50 * T)), 255);
      end;
end;

{ The muzzle flash: a radial burst, white at the core.  Alpha is what the rig
  animates, so the picture itself has to be a soft disc and nothing else. }
procedure BuildFlashRaster(R: TMRaster; const AW, AH: Integer);
var
  X, Y, I: Integer;
  CX, CY, D, A, Spike: Single;
begin
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        D := Sqrt(Sqr(X - CX) + Sqr(Y - CY)) / (AW * 0.5);
        A := ArcTan2(Y - CY, X - CX) * 180 / Pi;
        Spike := 0;
        for I := 0 to 3 do
          Spike := Max(Spike, 1 - AngDiff(A, I * 90) / 18);
        D := D - Spike * 0.30;
        if D >= 1 then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255 - 40 * D)),
          ClampByte(Round(255 - 90 * Max(0, D - 0.25))),
          ClampByte(Round(240 - 200 * Max(0, D - 0.35))),
          ClampByte(Round(255 * Power(1 - D, 1.4))));
      end;
end;

{ The flyer: a paper dart pointing UP.  Up instead of right on purpose: the
  sprite gets AngleOffset = 90 so a heading of 0 deg means +X like the hull,
  which is the whole point of that property. }
procedure BuildFlyerRaster(R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, PX, PY, T: Single;
  Top, Left_, Right_, Slot, Crease: Boolean;
begin
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        PX := X - CX;
        PY := Y - 1;
        T := PY / Max(1, AH - 3);
        Top := PY >= 0;
        Left_ := (PX >= -T * CX * 1.05);
        Right_ := (PX <= T * CX * 1.05);
        Slot := (PY > AH * 0.55) and (Abs(PX) < 2.4);
        Crease := (PY > 2) and (Abs(PX) < 1.1);
        if not (Top and Left_ and Right_) then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        if Slot then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        if Crease then
            R.Pixel[X, Y] := RColor(30, 40, 60, 255)
        else if (PY < 3) or (T > 0.93) then
            R.Pixel[X, Y] := RColor(210, 240, 255, 255)
        else
            R.Pixel[X, Y] := RColor(ClampByte(Round(70 + 90 * (1 - T))),
              ClampByte(Round(150 + 80 * (1 - T))), 245, 255);
      end;
end;

procedure BuildAsset(const AIndex: Integer; R: TMRaster);
begin
  case AIndex of
    A_HULL: BuildHullRaster(R, HULL_W, HULL_H);
    A_PLUME: BuildPlumeRaster(R, PLUME_W, PLUME_H);
    A_RING: BuildRingRaster(R, RING_W, RING_H);
    A_TUBE: BuildTubeRaster(R, TUBE_W, TUBE_H);
    A_FLASH: BuildFlashRaster(R, FLASH_W, FLASH_H);
    A_FLYER: BuildFlyerRaster(R, FLYER_W, FLYER_H);
  end;
end;

{ The page grid for one window size: the same numbers Render uses, so a layout
  question can be answered without a window. }
function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  R: TDERect;
begin
  R := RectV2(62, 232, AW - 62, AH - 92);
  Result.Content := R;
  Result.CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;
  { 0.66 rather than the source 0.74: the 0.74 formula asks for 426 px of row
    height at page width and leaves the bottom band 134 px, which is not enough
    for ten tree rows plus a footnote. }
  Result.RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round(TITLE_H + Result.CellW - CELL_INSET + CAPTION_H + 10),
    Round((R[1, 1] - R[0, 1]) * 0.66)));
  Result.RowB := RectV2(R[0, 0], Result.RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);
end;

{ ------------------------------- the scene -------------------------------- }

constructor TImageNodeScene.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_289_ImageNodeLab';
  M.Title := 'IMAGE NODE LAB';
  M.Subtitle := 'a picture that turns, parts bolted to it, and pictures that fly';
  M.Description := 'Z.DrawEngine.Node: parent transforms, z order, culling, hit test';
  inherited Create(M);

  SetLiveParamSpec(0, 'YAW', YAW_MIN, YAW_MAX, YAW_DEF, ' deg');
  SetLiveParamSpec(1, 'TURRET', TUR_MIN, TUR_MAX, TUR_DEF, ' deg');
  SetLiveParamSpec(2, 'ZOOM', ZOOM_MIN, ZOOM_MAX, ZOOM_DEF, ' %');

  FAssetNames[A_HULL] := '_hull.png';
  FAssetNames[A_PLUME] := '_plume.png';
  FAssetNames[A_RING] := '_ring.png';
  FAssetNames[A_TUBE] := '_tube.png';
  FAssetNames[A_FLASH] := '_flash.png';
  FAssetNames[A_FLYER] := '_flyer.png';

  FLogList := TStringList.Create;
  FPageW := 1600;
  FPageH := 900;
  FLastYaw := YAW_DEF;
  FLastTurret := TUR_DEF;
  FLastZoom := ZOOM_DEF;
  { A sane field before the first frame; DrawFlyCell replaces these with values
    measured from the picture box. }
  FFlyAmpX := 150;
  FFlyAmpY := 92;
  FFlyPanX := 0;
  FFlyPanY := 0;
  FFlyBox := RectV2(0, 0, 1, 1);
  { The node unit can report attach and detach to a host sink.  Routing it into a
    list here is what proves the hook works, and the first lines end up in the
    run log. }
  TZNode.OnLog := NodeLogEvent;
end;

destructor TImageNodeScene.Destroy;
var
  I: Integer;
begin
  { The sink must be unhooked before the list behind it goes away: OnLog is a
    class variable and would outlive this scene. }
  TZNode.OnLog := nil;
  FreeScenes;
  for I := 0 to ASSET_COUNT - 1 do
      DisposeObject(FAssets[I]);
  FLogList.Free;
  inherited Destroy;
end;

procedure TImageNodeScene.NodeLogEvent(const S: string);
begin
  { The tree is built once; a cap keeps a rebuild from flooding the log. }
  if FLogList.Count >= 40 then
      Exit;
  FLogList.Add(S);
end;

{ Every texture is an asset beside the exe: a PNG on disk wins, otherwise the
  demo paints one and writes it out, so the folder documents itself and a user
  can drop in their own artwork of the same size. }
procedure TImageNodeScene.LoadOrBuildAssets;
var
  I: Integer;
  F: string;
  Clock: Double;
  W, H: Integer;
begin
  if FLoaded then
      Exit;
  Clock := PerfMs;
  FFromFile := 0;
  FSaved := 0;
  for I := 0 to ASSET_COUNT - 1 do
    begin
      FAssets[I] := TMRaster.Create;
      F := ArtifactPath(FAssetNames[I]);
      W := 0;
      H := 0;
      if FileExists(F) then
        begin
          try
            FAssets[I].LoadFromFile(F);
            W := FAssets[I].Width;
            H := FAssets[I].Height;
            if (W > 1) and (H > 1) then
                Inc(FFromFile);
          except
            W := 0;
            H := 0;
          end;
        end;
      if (W <= 1) or (H <= 1) then
        begin
          BuildAsset(I, FAssets[I]);
          try
            FAssets[I].SaveToFile(F);
            Inc(FSaved);
          except
            { A read-only folder must not stop the page from drawing. }
          end;
        end;
      FAssets[I].ReadyBits;
    end;
  FBuildMs := PerfMs - Clock;
  FLoaded := True;
end;

function TImageNodeScene.MakeSprite(const AIndex: Integer; const AName: string;
  const AW, AH: Single): TZNodeSprite;
begin
  Result := TZNodeSprite.Create;
  Result.Name := AName;
  Result.Texture := FAssets[AIndex];
  Result.Width := AW;
  Result.Height := AH;
  { An explicit source rectangle is the honest form: it is what an atlas needs,
    and it does not depend on the backend guessing "whole texture". }
  Result.Source := RectV2(0, 0, AW, AH);
  Result.HasSource := True;
  Result.Alpha := 1;
end;

{ The three scenes are built once per window size: a scene owns no window, so its
  viewport is whatever the page is, and rebuilding on resize keeps the camera
  mapping honest.  Node ownership is the scene's: freeing the root frees the
  whole tree. }
procedure TImageNodeScene.BuildRigScenes(const AW, AH: Integer);
var
  I: Integer;
  C: TDEVec;
begin
  FreeScenes;
  FViewW := AW;
  FViewH := AH;

  FScene := TZNodeScene.Create;
  FScene.Name := 'scene';
  FScene.SetViewport(AW, AH);
  FScene.SetCamera(0, 0, 1);

  FActor := TZNode.Create;
  FActor.Name := 'actor';
  FScene.Add(FActor);

  FHull := MakeSprite(A_HULL, 'hull', HULL_W, HULL_H);
  FActor.Add(FHull);

  { Nozzles behind the hull: z = -1 is drawn before the hull, so the flames are
    hidden where the picture covers them and show outside the silhouette. }
  for I := 0 to 2 do
    begin
      FPlumes[I] := MakeSprite(A_PLUME, 'plume_' + IntToStr(I + 1), PLUME_W, PLUME_H);
      FPlumes[I].ZOrder := -1;
      FPlumes[I].LocalX := -HULL_W * 0.50;
      FPlumes[I].LocalY := (I - 1) * 17;
      FPlumes[I].Alpha := 0.95;
      FActor.Add(FPlumes[I]);
    end;

  FMount := TZNode.Create;
  FMount.Name := 'mount';
  FMount.LocalX := 12;
  FMount.ZOrder := 1;
  FActor.Add(FMount);

  FRing := MakeSprite(A_RING, 'ring', RING_W, RING_H);
  FMount.Add(FRing);

  { The barrel is a node, not a sprite: it has no artwork of its own, it only
    carries the rotation of the turret for its two children. }
  FBarrel := TZNode.Create;
  FBarrel.Name := 'barrel';
  FBarrel.ZOrder := 1;
  FMount.Add(FBarrel);

  FTube := MakeSprite(A_TUBE, 'tube', TUBE_W, TUBE_H);
  FTube.LocalX := TUBE_W * 0.40;
  FBarrel.Add(FTube);

  FMuzzle := MakeSprite(A_FLASH, 'flash', FLASH_W, FLASH_H);
  { One sprite in the rig deliberately has NO source rectangle: its artwork fills
    the whole bitmap, and that path in the engine used to sample the destination
    rectangle out of the texture.  If the flash still looks like a star and not
    like a band, the "whole texture" path is correct. }
  FMuzzle.HasSource := False;
  FMuzzle.LocalX := TUBE_W * 0.92;
  FMuzzle.ZOrder := 1;
  FBarrel.Add(FMuzzle);

  FTree[0] := FActor;
  FTree[1] := FHull;
  FTree[2] := FPlumes[0];
  FTree[3] := FPlumes[1];
  FTree[4] := FPlumes[2];
  FTree[5] := FMount;
  FTree[6] := FRing;
  FTree[7] := FBarrel;
  FTree[8] := FTube;
  FTree[9] := FMuzzle;
  FNodeCount := FScene.CountSubtree - 1;

  { Worst-case reach of the rig from its own origin, sprite half diagonal
    included.  A turn about the origin preserves every node's distance, so one
    pose is enough for all 360 degrees of yaw, and the fit clamp in Render can be
    arithmetic instead of a hope. }
  FScene.Update(0);
  FRigRadius := 0;
  for I := 0 to TREE_MAX - 1 do
    if FTree[I] <> nil then
      begin
        C := FTree[I].WorldCenter;
        FRigRadius := Max(FRigRadius, Sqrt(Sqr(C[0]) + Sqr(C[1])) +
          FTree[I].BoundsRadius * FTree[I].WorldScale);
      end;

  { The loose rig: the same artwork at the same local offsets, but every part is
    a root node.  Nothing inherits, which is the bug this page is about. }
  FLooseScene := TZNodeScene.Create;
  FLooseScene.Name := 'loose';
  FLooseScene.SetViewport(AW, AH);
  FLooseScene.SetCamera(0, 0, 1);

  FLooseHull := MakeSprite(A_HULL, 'loose_hull', HULL_W, HULL_H);
  FLooseScene.Add(FLooseHull);
  for I := 0 to 2 do
    begin
      FLooseParts[I] := MakeSprite(A_PLUME, 'loose_plume_' + IntToStr(I + 1),
        PLUME_W, PLUME_H);
      FLooseParts[I].LocalX := -HULL_W * 0.50;
      FLooseParts[I].LocalY := (I - 1) * 17;
      FLooseParts[I].ZOrder := -1;
      FLooseScene.Add(FLooseParts[I]);
    end;
  FLooseParts[3] := MakeSprite(A_RING, 'loose_ring', RING_W, RING_H);
  FLooseParts[3].LocalX := 12;
  FLooseScene.Add(FLooseParts[3]);
  FLooseParts[4] := MakeSprite(A_TUBE, 'loose_tube', TUBE_W, TUBE_H);
  FLooseParts[4].LocalX := TUBE_W * 0.40;
  FLooseScene.Add(FLooseParts[4]);
  FLooseParts[5] := MakeSprite(A_FLASH, 'loose_flash', FLASH_W, FLASH_H);
  FLooseParts[5].LocalX := TUBE_W * 0.92;
  FLooseScene.Add(FLooseParts[5]);

  { The flyers live in their own world with their own camera, because their
    motion must not depend on where the rig camera points. }
  FFlyScene := TZNodeScene.Create;
  FFlyScene.Name := 'flyers';
  FFlyScene.SetViewport(AW, AH);
  FFlyScene.SetCamera(0, 0, 0.9);
  for I := 0 to FLYER_COUNT - 1 do
    begin
      FFlyers[I] := MakeSprite(A_FLYER, 'flyer_' + IntToStr(I + 1), FLYER_W, FLYER_H);
      { The artwork points up and the engine turns degrees clockwise, so this
        makes a node angle of 0 mean "heading +X", the same convention as the
        hull. }
      FFlyers[I].AngleOffset := 90;
      FFlyScene.Add(FFlyers[I]);
    end;
end;

procedure TImageNodeScene.FreeScenes;
begin
  FreeAndNil(FScene);
  FreeAndNil(FLooseScene);
  FreeAndNil(FFlyScene);
end;

{ Closed-form flight paths: position and heading are functions of time, so a
  still frame, a video and the readings all describe the same flight and no
  history has to be kept between frames. }
procedure TImageNodeScene.FlyerPos(const AIndex: Integer; const AT: Double;
  out X, Y: Single);
var
  I: Integer;
  P: Double;
begin
  I := AIndex;
  P := I * 0.9;
  { The field is sized from the cell, never from a constant: the two terms are
    normalised (0.76 + 0.24 = 1) so the path is bounded by exactly the amplitude
    the cell handed in. }
  X := FFlyAmpX * (0.76 * Cos(AT * 0.55 + P) + 0.24 * Cos(AT * 1.27 + I));
  Y := FFlyAmpY * (0.76 * Sin(AT * 0.78 + P * 1.3) + 0.24 * Sin(AT * 1.71 + I * 2.1));
end;

procedure TImageNodeScene.FlyerHeading(const AIndex: Integer; const AT: Double;
  out ADeg: Single);
var
  X0, Y0, X1, Y1: Single;
  Dt: Double;
begin
  { A numerical derivative is enough and cannot get the chain rule wrong. }
  Dt := 0.01;
  FlyerPos(AIndex, AT - Dt, X0, Y0);
  FlyerPos(AIndex, AT + Dt, X1, Y1);
  ADeg := ArcTan2(Y1 - Y0, X1 - X0) * 180 / Pi;
end;

{ Position, heading and pulse of the whole flock for one time value.  Called
  from DrawFlyCell after the cell has measured itself. }
procedure TImageNodeScene.UpdateFlyerLocals(const AT: Double);
var
  I: Integer;
  PX, PY, Head, S_: Single;
begin
  for I := 0 to FLYER_COUNT - 1 do
    begin
      FlyerPos(I, AT, PX, PY);
      FlyerHeading(I, AT, Head);
      FFlyers[I].LocalX := PX;
      FFlyers[I].LocalY := PY;
      FFlyers[I].LocalAngle := Head;
      S_ := 0.75 + 0.35 * (0.5 + 0.5 * Sin(AT * 1.9 + I));
      FFlyers[I].LocalScale := S_;
      FFlyers[I].Alpha := 0.65 + 0.35 * S_;
    end;
end;

{ One frame of scene state from the sliders and the clock.  This is where a demo
  would usually hand-add parenting offsets; here it only sets LOCAL values and
  the tree does the rest. }
procedure TImageNodeScene.DriveScene(const AT, AYaw, ATurret, AZoom: Single);
var
  I: Integer;
begin
  if FScene = nil then
      Exit;

  FLastYaw := Wrap360(AYaw);
  FLastTurret := Wrap360(ATurret);
  FLastZoom := AZoom;

  FActor.LocalAngle := FLastYaw;
  FBarrel.LocalAngle := FLastTurret;
  { The flash is a child of the barrel: its alpha is the only thing animated
    here, its position comes from three parent matrices. }
  FMuzzle.Alpha := 0.45 + 0.55 * (0.5 + 0.5 * Sin(AT * 7.5));
  FScene.SetViewport(FViewW, FViewH);
  FScene.SetCamera(0, 0, AZoom / 100);

  FLooseScene.SetViewport(FViewW, FViewH);
  FLooseScene.SetCamera(0, 0, AZoom / 100);
  FLooseHull.LocalAngle := FLastYaw;
  for I := 0 to 2 do
      FLooseParts[I].Alpha := 0.95;

  FFlyScene.SetViewport(FViewW, FViewH);
end;

{ Labels are drawn into the page engine at the projected position of the node
  that owns them, so they travel with the parts: the "flash" label rides three
  matrices away from the hull and still lands on the flash.

  Each name gets its own dark chip.  A light grey hull under light grey text is
  unreadable, and whether a label can be read must not depend on whatever piece
  of artwork happens to sit below it.

  Chips are placed, not stamped: the ladder below walks six positions around the
  anchor and takes the first one that stays inside the cell and touches no chip
  already placed.  A name that fits nowhere is dropped rather than printed over
  its neighbour, because two overlapping labels read as one wrong label. }
procedure TImageNodeScene.DrawPartLabels(E: TDrawEngine; S: TZNodeScene;
  const Box: TDERect);
const
  LADDER: array [0 .. 5, 0 .. 1] of Single =
    ((0, 0), (0, 20), (0, -24), (0, 40), (34, -10), (-34, -10));
var
  P: TDEVec;
  Placed: array [0 .. 5] of TDERect;
  N: Integer;

  function ChipOf(const AP: TDEVec; AW: Single; const DX, DY: Single): TDERect;
  begin
    Result := RectV2(AP[0] + DX - 4, AP[1] + DY - 2, AP[0] + DX + AW + 4,
      AP[1] + DY + 14);
  end;

  function Fits(const R: TDERect): Boolean;
  var
    K: Integer;
  begin
    Result := (R[0, 0] >= Box[0, 0] + 2) and (R[1, 0] <= Box[1, 0] - 2) and
      (R[0, 1] >= Box[0, 1] + 2) and (R[1, 1] <= Box[1, 1] - 2);
    if Result then
      for K := 0 to N - 1 do
        if (R[0, 0] < Placed[K][1, 0]) and (R[1, 0] > Placed[K][0, 0]) and
          (R[0, 1] < Placed[K][1, 1]) and (R[1, 1] > Placed[K][0, 1]) then
          begin
            Result := False;
            Break;
          end;
  end;

  procedure Name(const AP: TDEVec; const AText: string; const AColor: TDEColor;
    const DX, DY: Single);
  var
    W: Single;
    K: Integer;
    R: TDERect;
    Sz: TDEVec;
    Edge: TDEVec;
  begin
    { Measured, not estimated from the glyph count: the chip has to fit the
      string, and 9 pt "plumes x3" is not 9 * 5.6 px in this engine. }
    Sz := E.GetTextSize(AText, 9);
    W := Sz[0] + 2;
    for K := 0 to 5 do
      begin
        R := ChipOf(AP, W, DX + LADDER[K, 0], DY + LADDER[K, 1]);
        if not Fits(R) then
            Continue;
        { A hairline from the anchor to the chip: at 40 % zoom the chip offsets
          are constant while the rig shrinks, so without the line a label floats
          next to nothing in particular.  The nearest point of the chip is
          enough, and it never runs under the artwork. }
        Edge[0] := AP[0];
        if Edge[0] < R[0, 0] then
            Edge[0] := R[0, 0]
        else if Edge[0] > R[1, 0] then
            Edge[0] := R[1, 0];
        Edge[1] := AP[1];
        if Edge[1] < R[0, 1] then
            Edge[1] := R[0, 1]
        else if Edge[1] > R[1, 1] then
            Edge[1] := R[1, 1];
        if (Abs(Edge[0] - AP[0]) + Abs(Edge[1] - AP[1])) > 1.0 then
            E.DrawLine(AP, Edge, C(0.55, 0.68, 0.85, 0.55), 1);
        E.FillBox(R, C(0.02, 0.03, 0.05, 0.82));
        E.DrawText(AText, 9, RectV2(R[0, 0] + 4, R[0, 1] + 2, R[1, 0] - 4,
          R[1, 1] - 1), AColor, False);
        Placed[N] := R;
        Inc(N);
        Inc(FLabelsPlaced);
        Exit;
      end;
    { Every rung collided: the chip is dropped on purpose, and the count is
      reported so a silent label loss shows up as a number, not as a puzzle. }
    Inc(FLabelsDropped);
  end;

begin
  if (S = nil) or (FHull = nil) then
      Exit;
  N := 0;
  FLabelsPlaced := 0;
  FLabelsDropped := 0;
  { Hull first: it is the subject.  The muzzle is the deepest child, the plumes
    are a group label.  A later chip yields to everything placed before it. }
  P := FHull.ScreenCenter;
  Name(P, 'hull', C(0.85, 0.92, 1.0, 0.95), -14, 30);
  if FMount <> nil then
    begin
      P := FRing.ScreenCenter;
      Name(P, 'mount', AmberColor, 16, 16);
    end;
  if (FBarrel <> nil) and (FTube <> nil) then
    begin
      P := FTube.ScreenCenter;
      Name(P, 'tube', C(0.75, 0.85, 1.0, 0.9), 12, -26);
    end;
  if FMuzzle <> nil then
    begin
      P := FMuzzle.ScreenCenter;
      Name(P, 'flash', C(1.0, 0.85, 0.5, 0.95), 12, 8);
    end;
  if FPlumes[1] <> nil then
    begin
      P := FPlumes[1].ScreenCenter;
      Name(P, 'plumes x3', MutedColor, -66, 14);
    end;
end;

{ -------------------------------- the cells ------------------------------- }

procedure CellFrame(D: TDrawEngine; const R: TDERect; const AAccent: TDEColor;
  const ACode, ATitle, ANote: string);
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AAccent);
  D.DrawText(ACode, 12, RectV2(R[0, 0] + 18, R[0, 1] + 9, R[1, 0] - 12, R[0, 1] + 27),
    AAccent, False);
  D.DrawText(ATitle, 13, RectV2(R[0, 0] + 58, R[0, 1] + 8, R[1, 0] - 12, R[0, 1] + 28),
    InkColor, False);
  D.DrawText(ANote, 12, RectV2(R[0, 0] + 18, R[0, 1] + 29, R[1, 0] - 12, R[0, 1] + 47),
    MutedColor, False);
end;

{ Place a scene's world origin at a point on the page.

  The library maps world to screen as zoom*(world - camera) + viewportSize/2, so
  with a full-page viewport the origin lands at the page centre.  The projection
  is a uniform scale plus a translation, therefore moving the camera moves the
  origin and nothing else changes: one scalar shift puts each cell's scene where
  the layout wants it, and all four cells still share the page engine. }
procedure TImageNodeScene.SetupSceneView(S: TZNodeScene;
  const OriginX, OriginY, AZoom: Single);
begin
  if S = nil then
      Exit;
  S.SetViewport(FPageW, FPageH);
  S.SetCamera((FPageW * 0.5 - OriginX) / AZoom, (FPageH * 0.5 - OriginY) / AZoom, AZoom);
end;

{ Inner picture box of a cell: where the scene's origin goes. }
function PictureBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

{ World grid, clipped by hand.

  The engine has no clip rectangle, so a grid drawn from the world view rect
  would run across the neighbouring cells.  The camera has no rotation, so every
  grid line is axis aligned on screen and clamping the segment ends to the cell
  box is exact and costs nothing. }
procedure DrawGridInBox(E: TDrawEngine; S: TZNodeScene; const Box: TDERect;
  const AZoom: Single);
var
  VR: TDERect;
  X, Y, Step, SpanX, SpanY: Single;
  P1, P2, Q: TDEVec;
begin
  if S = nil then
      Exit;
  { The visible world span is derived from the box and the zoom, not from
    ViewRect(): ViewRect reports the whole page now that the viewport is the page,
    and the cell is what has to be drawn. }
  SpanX := (Box[1, 0] - Box[0, 0]) / AZoom;
  SpanY := (Box[1, 1] - Box[0, 1]) / AZoom;
  Q := S.ScreenToWorld(Box[0, 0], Box[0, 1]);
  VR[0, 0] := Q[0];
  VR[0, 1] := Q[1];
  VR[1, 0] := VR[0, 0] + SpanX;
  VR[1, 1] := VR[0, 1] + SpanY;

  Step := 64;
  X := Int(VR[0, 0] / Step) * Step;
  while X <= VR[1, 0] do
    begin
      P1 := S.WorldToScreen(X, VR[0, 1]);
      P2 := S.WorldToScreen(X, VR[1, 1]);
      P1[1] := Max(P1[1], Box[0, 1]);
      P2[1] := Min(P2[1], Box[1, 1]);
      if P2[1] > P1[1] then
          E.DrawLine(P1, P2, C(0.085, 0.115, 0.155, 1), 1);
      X := X + Step;
    end;
  Y := Int(VR[0, 1] / Step) * Step;
  while Y <= VR[1, 1] do
    begin
      P1 := S.WorldToScreen(VR[0, 0], Y);
      P2 := S.WorldToScreen(VR[1, 0], Y);
      P1[0] := Max(P1[0], Box[0, 0]);
      P2[0] := Min(P2[0], Box[1, 0]);
      if P2[0] > P1[0] then
          E.DrawLine(P1, P2, C(0.085, 0.115, 0.155, 1), 1);
      Y := Y + Step;
    end;

  { World axes: the origin every local transform hangs from. }
  P1 := S.WorldToScreen(0, VR[0, 1]);
  P2 := S.WorldToScreen(0, VR[1, 1]);
  P1[1] := Max(P1[1], Box[0, 1]);
  P2[1] := Min(P2[1], Box[1, 1]);
  if P2[1] > P1[1] then
      E.DrawLine(P1, P2, C(0.17, 0.24, 0.32, 1), 1.4);
  P1 := S.WorldToScreen(VR[0, 0], 0);
  P2 := S.WorldToScreen(VR[1, 0], 0);
  P1[0] := Max(P1[0], Box[0, 0]);
  P2[0] := Min(P2[0], Box[1, 0]);
  if P2[0] > P1[0] then
      E.DrawLine(P1, P2, C(0.17, 0.24, 0.32, 1), 1.4);
end;

{ Is a projected point inside the cell, with a margin for the artwork? }
function InBox(const P: TDEVec; const Box: TDERect; const AMargin: Single): Boolean;
begin
  Result := (P[0] >= Box[0, 0] - AMargin) and (P[0] <= Box[1, 0] + AMargin) and
    (P[1] >= Box[0, 1] - AMargin) and (P[1] <= Box[1, 1] + AMargin);
end;

{ Does A come within AGap of any of the first ACount boxes?

  The boxes are 14 px tall while a 9 pt line is ~12 px plus leading, so two boxes
  that merely touch still print glyphs on top of each other.  Callers pass a gap
  instead of trusting the box edges. }
function HitsAny(const A: TDERect; const List: array of TDERect;
  const ACount: Integer; const AGap: Single): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to ACount - 1 do
    if (A[0, 0] < List[I][1, 0] + AGap) and (A[1, 0] + AGap > List[I][0, 0]) and
       (A[0, 1] < List[I][1, 1] + AGap) and (A[1, 1] + AGap > List[I][0, 1]) then
      begin
        Result := True;
        Break;
      end;
end;

procedure TImageNodeScene.DrawRigCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Box: TDERect;
  Zoom: Single;
  Clock: Double;
begin
  CellFrame(D, R, AccentColor, '01', 'RIG',
    'hull, 3 plumes, turret: 5 parts');
  Box := PictureBoxOf(R);
  if (FScene = nil) or (Box[1, 0] - Box[0, 0] < 32) then
      Exit;

  D.FillBox(Box, C(0.031, 0.047, 0.071, 1));
  Zoom := FLastZoom / 100;
  SetupSceneView(FScene, (Box[0, 0] + Box[1, 0]) * 0.5, (Box[0, 1] + Box[1, 1]) * 0.5,
    Zoom);
  DrawGridInBox(D, FScene, Box, Zoom);

  Clock := PerfMs;
  FScene.Update(0.016);
  { The node draws straight into the page engine: the engine buffers commands, so
    a per-cell camera change is safe as long as the render happens between the two
    SetCamera calls, and the page still costs one flush. }
  FScene.Render(D);
  DrawPartLabels(D, FScene, Box);
  { No flush here: the node paints straight into the page command buffer, so the
    page still rasterises once.  The timer therefore measures command building,
    which is what the tree costs. }
  FDrawMs := PerfMs - Clock;

  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.8), 1);

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('yaw %.0f turret %.0f zoom %.0f/%.0f%%', [FLastYaw, FLastTurret,
    FLastZoom, FFitZoom]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    Format('%d nodes  /  draw %.1f ms', [FNodeCount, FDrawMs]), 10, MutedColor);
end;

{ The same artwork at the same local values with no parent chain.  The hollow
  rings are the attached positions of the rig: the gap between a part and its
  ring is exactly the error a missing parent introduces. }
procedure TImageNodeScene.DrawLooseCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Box: TDERect;
  I: Integer;
  P, Q: TDEVec;
  Zoom, Lost: Single;
begin
  CellFrame(D, R, PinkColor, '02', 'LOOSE',
    'same locals, no parent link');
  Box := PictureBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 32) or (FLooseScene = nil) then
      Exit;

  D.FillBox(Box, C(0.031, 0.047, 0.071, 1));
  Zoom := FLastZoom / 100;
  SetupSceneView(FLooseScene, (Box[0, 0] + Box[1, 0]) * 0.5,
    (Box[0, 1] + Box[1, 1]) * 0.5, Zoom);
  DrawGridInBox(D, FLooseScene, Box, Zoom);

  FLooseScene.Update(0.016);
  FLooseScene.Render(D);

  { Ghost rings where the parts belong.  Both scenes are drawn with the same
    camera formula, so the loose scene's projection is the right space for a world
    point coming out of the rig. }
  for I := 0 to 5 do
    begin
      case I of
        0: P := FPlumes[0].WorldCenter;
        1: P := FPlumes[1].WorldCenter;
        2: P := FPlumes[2].WorldCenter;
        3: P := FRing.WorldCenter;
        4: P := FTube.WorldCenter;
      else
        P := FMuzzle.WorldCenter;
      end;
      P := FLooseScene.WorldToScreen(P[0], P[1]);
      Q := FLooseParts[I].ScreenCenter;
      if not (InBox(P, Box, 30) and InBox(Q, Box, 30)) then
          Continue;
      D.DrawLine(Q, P, C(1.0, 0.55, 0.75, 0.45), 1);
      D.DrawEllipse(P, 9, C(1.0, 0.55, 0.75, 0.9), 1.2);
      Lost := Sqrt(Sqr(P[0] - Q[0]) + Sqr(P[1] - Q[1]));
      if (I = 3) and (Lost > 4) then
          D.DrawText(Format('%.0f px', [Lost]), 9,
            RectV2(P[0] + 8, P[1] - 16, P[0] + 58, P[1] - 2), PinkColor, False);
    end;

  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.8), 1);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    'ring = home, line = where it sits', 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'move YAW: hull turns, parts stay', 10, MutedColor);
end;

{ Flyers in their own world.  The engine has no clip rectangle, so a picture that
  leaves the cell is retired by the page: Visible := False before the render,
  restored after, and the trail segments are dropped the same way. }
procedure TImageNodeScene.DrawFlyCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Box: TDERect;
  I, K, Shown: Integer;
  P, Q: TDEVec;
  WX, WY, UX, UY: Single;
  T0: Double;
  WorldHalfX, WorldHalfY: Single;
  CamX, CamY: Single;
begin
  CellFrame(D, R, GreenColor, '03', 'FLYERS',
    'world pictures, own heading, pan');
  Box := PictureBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 32) or (FFlyScene = nil) then
      Exit;

  D.FillBox(Box, C(0.031, 0.047, 0.071, 1));
  T0 := Ctx.Time;

  { How much world this cell can show, and therefore how large the flock field may
    be.  The camera pans, so the pan is paid for out of the same budget:
    amplitude plus pan is the furthest a picture can reach, and that has to stay
    inside the box on every page width. }
  WorldHalfX := (Box[1, 0] - Box[0, 0]) * 0.5 / 0.9;
  WorldHalfY := (Box[1, 1] - Box[0, 1]) * 0.5 / 0.9;
  FFlyPanX := WorldHalfX * 0.16;
  FFlyPanY := WorldHalfY * 0.14;
  FFlyAmpX := WorldHalfX * 0.80 - FFlyPanX;
  FFlyAmpY := WorldHalfY * 0.74 - FFlyPanY;
  if FFlyAmpX < 24 then
      FFlyAmpX := 24;
  if FFlyAmpY < 16 then
      FFlyAmpY := 16;

  { SetupSceneView parks the camera on the cell centre.  The pan has to be added
    to the camera POSITION, not passed in as a new camera: SetCamera takes absolute
    world coordinates, so a "pan" of 27 put the cell origin at 27 world units and
    moved the whole flock 194 px off to the left. }
  CamX := (FPageW * 0.5 - (Box[0, 0] + Box[1, 0]) * 0.5) / 0.9;
  CamY := (FPageH * 0.5 - (Box[0, 1] + Box[1, 1]) * 0.5) / 0.9;
  FFlyScene.SetViewport(FPageW, FPageH);
  FFlyScene.SetCamera(CamX + FFlyPanX * Sin(T0 * 0.31),
    CamY + FFlyPanY * Cos(T0 * 0.27), 0.9);
  UpdateFlyerLocals(T0);
  DrawGridInBox(D, FFlyScene, Box, 0.9);

  FFlyBox := Box;
  Shown := 0;
  for I := 0 to FLYER_COUNT - 1 do
    begin
      P := FFlyers[I].ScreenCenter;
      FFlyMargin[I] := P[0] - Box[0, 0];
      if Box[1, 0] - P[0] < FFlyMargin[I] then
          FFlyMargin[I] := Box[1, 0] - P[0];
      if P[1] - Box[0, 1] < FFlyMargin[I] then
          FFlyMargin[I] := P[1] - Box[0, 1];
      if Box[1, 1] - P[1] < FFlyMargin[I] then
          FFlyMargin[I] := Box[1, 1] - P[1];
      if not InBox(P, Box, 16) then
        begin
          FFlyers[I].Visible := False;
          Continue;
        end;
      FFlyers[I].Visible := True;
      Inc(Shown);
      for K := 0 to 9 do
        begin
          FlyerPos(I, T0 - (K + 1) * 0.06, WX, WY);
          FlyerPos(I, T0 - K * 0.06, UX, UY);
          P := FFlyScene.WorldToScreen(WX, WY);
          Q := FFlyScene.WorldToScreen(UX, UY);
          if InBox(P, Box, 0) and InBox(Q, Box, 0) then
              D.DrawLine(P, Q, C(0.30, 0.85, 0.65, 0.10 + 0.09 * (9 - K)), 1);
        end;
    end;

  FFlyScene.Update(0.016);
  FShownFlyers := Shown;
  FFlyScene.Render(D);

  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.8), 1);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('%d of %d flyers, art points up', [Shown, FLYER_COUNT]),
    10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'each sprite is a root', 10, MutedColor);
end;

{ The pick cell is the rig camera with the pictures gone: bounds circles, the
  view rectangle and three hit-test probes.  Drawing it in screen space with the
  scene's own WorldToScreen is also the check that the projection is not hiding
  an offset. }
procedure TImageNodeScene.DrawPickCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Box, CellWorld, NameR: TDERect;
  I, J, K, Culled, Nres, Shown, Dropped, Tries: Integer;
  P: TDEVec;
  Hit: TZNode;
  Rr, NameW, Zoom: Single;
  Res: array [0 .. TREE_MAX + 3 - 1] of TDERect;
  LabelR: array [0 .. 2] of TDERect;
  HasLabel: array [0 .. 2] of Boolean;
  ProbeP: array [0 .. 2] of TDEVec;
  Clip: string;
  NamePlaced, NameChip: Boolean;
  PC: TDEVec;
begin
  CellFrame(D, R, VioletColor, '04', 'PICK + CULL',
    'no pictures: bounds and probes');
  Box := PictureBoxOf(R);
  if (FScene = nil) or (Box[1, 0] - Box[0, 0] < 32) then
      Exit;
  Zoom := FLastZoom / 100;

  D.FillBox(Box, C(0.031, 0.047, 0.071, 1));
  { The rig cell already placed this camera and drew; the camera is read at draw
    time, so re-pointing it here is free and does not disturb the art. }
  SetupSceneView(FScene, (Box[0, 0] + Box[1, 0]) * 0.5, (Box[0, 1] + Box[1, 1]) * 0.5,
    Zoom);
  DrawGridInBox(D, FScene, Box, Zoom);
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.8), 1);

  { Culling is asked against the CELL, not against the page.

    The scene viewport is the page, because four cells share one command buffer,
    so ViewRect() is the whole window and a cull test against it returns a
    constant zero: a number that looks like a reading and is decoration.  The cell
    rectangle is what a real viewport would be, and it turns the count into a fact
    about this picture. }
  P := FScene.ScreenToWorld(Box[0, 0], Box[0, 1]);
  CellWorld[0, 0] := P[0];
  CellWorld[0, 1] := P[1];
  P := FScene.ScreenToWorld(Box[1, 0], Box[1, 1]);
  CellWorld[1, 0] := P[0];
  CellWorld[1, 1] := P[1];

  { Three probes, computed here so the picture and the readings agree.  Their
    label BOXES are reserved before any node prints a name: a probe name under a
    node name hides the reading, and at 40 % zoom the rig collapses into one
    cluster where a point test is not enough. }
  PC := FMuzzle.WorldCenter;
  FProbeWorld[0][0] := PC[0];
  FProbeWorld[0][1] := PC[1];
  PC := FHull.WorldCenter;
  FProbeWorld[1][0] := PC[0];
  FProbeWorld[1][1] := PC[1] + 45;
  FProbeWorld[2][0] := 520;
  FProbeWorld[2][1] := 380;
  Nres := 0;
  for K := 0 to 2 do
    begin
      HasLabel[K] := False;
      Hit := FScene.HitTest(FProbeWorld[K][0], FProbeWorld[K][1]);
      if Hit = nil then
          FProbeName[K] := 'none'
      else
          FProbeName[K] := Hit.Name;
      ProbeP[K] := FScene.WorldToScreen(FProbeWorld[K][0], FProbeWorld[K][1]);
      if not InBox(ProbeP[K], Box, 2) then
          Continue;
      Clip := Format('P%d %s', [K + 1, FProbeName[K]]);
      LabelR[K] := RectV2(ProbeP[K][0] + 9, ProbeP[K][1] - 16,
        ProbeP[K][0] + 13 + D.GetTextSize(Clip, 9)[0], ProbeP[K][1] + 2);
      { Two probes can project onto nearly the same pixel: the muzzle and the hull
        centre are one barrel length apart at 100 %.  A label that lands on a
        label already reserved is pushed down a line, up to four times. }
      Tries := 0;
      while (Tries < 4) and HitsAny(LabelR[K], Res, Nres, 2) do
        begin
          LabelR[K] := RectV2(LabelR[K][0, 0], LabelR[K][0, 1] + 17,
            LabelR[K][1, 0], LabelR[K][1, 1] + 17);
          Inc(Tries);
        end;
      HasLabel[K] := True;
      Res[Nres] := LabelR[K];
      Inc(Nres);
    end;

  Culled := 0;
  Shown := 0;
  Dropped := 0;
  for I := 0 to TREE_MAX - 1 do
    begin
      if FTree[I] = nil then
          Continue;
      P := FTree[I].WorldCenter;
      P := FScene.WorldToScreen(P[0], P[1]);
      Rr := FTree[I].BoundsRadius * FTree[I].WorldScale * Zoom;
      if InBox(P, Box, Rr + 4) then
        begin
          if Rr > 0.5 then
              D.DrawEllipse(P, Rr, C(0.30, 0.40, 0.55, 0.65), 1)
          else
              D.DrawCross(P, C(0.45, 0.55, 0.75, 0.7), 4, 1);
          D.DrawCross(P, AccentColor, 3, 1.5);
          { A sprite, its mount and its ring share one world point, so a label per
            node stacks three names on the same pixel.  Each name walks the same
            kind of ladder the rig cell uses - right, one line down, one line up,
            then further columns - and is dropped only when every rung is
            occupied. }
          NameW := D.GetTextSize(FTree[I].Name, 8.5)[0] + 4;
          NamePlaced := False;
          NameChip := False;
          for J := 0 to NAME_RUNGS - 1 do
            begin
              NameR := RectV2(P[0] + NAME_LADDER[J, 0], P[1] + NAME_LADDER[J, 1],
                P[0] + NAME_LADDER[J, 0] + NameW, P[1] + NAME_LADDER[J, 1] + 13);
              if (NameR[1, 0] > Box[1, 0] - 2) or (NameR[1, 1] > Box[1, 1] - 2) or
                 (NameR[0, 1] < Box[0, 1] + 2) then
                  Continue;
              if HitsAny(NameR, Res, Nres, 2) then
                  Continue;
              NamePlaced := True;
              NameChip := False;
              Break;
            end;
          { Last resort: a name centred on its own node, on a chip.  The node is
            inside the box by construction, so this rung can always serve, and a
            readable name on top of the picture beats a node with no name at all. }
          if not NamePlaced then
            begin
              NameR := RectV2(P[0] - NameW * 0.5, P[1] - 6,
                P[0] + NameW * 0.5, P[1] + 7);
              if (NameR[0, 0] >= Box[0, 0] + 2) and (NameR[1, 0] <= Box[1, 0] - 2) and
                 (NameR[0, 1] >= Box[0, 1] + 2) and (NameR[1, 1] <= Box[1, 1] - 2) then
                begin
                  NamePlaced := True;
                  NameChip := True;
                end;
            end;
          if NamePlaced then
            begin
              Inc(Shown);
              Res[Nres] := NameR;
              Inc(Nres);
              if NameChip then
                begin
                  D.FillBox(RectV2(NameR[0, 0] - 2, NameR[0, 1] - 1,
                    NameR[1, 0] + 2, NameR[1, 1] + 1), C(0.02, 0.03, 0.05, 0.85));
                  D.DrawText(FTree[I].Name, 8.5, NameR, InkColor, False);
                end
              else
                  D.DrawText(FTree[I].Name, 8.5, NameR, MutedColor, False);
            end
          else
              Inc(Dropped);
        end;
      if not FTree[I].IsVisibleIn(CellWorld) then
          Inc(Culled);
    end;
  FCulled := Culled;
  FNamesShown := Shown;
  FNamesDropped := Dropped;

  { The probe anchors and labels; the boxes were reserved above. }
  for K := 0 to 2 do
    if HasLabel[K] then
      begin
        D.DrawCross(ProbeP[K], PinkColor, 7, 1.4);
        D.DrawText(Format('P%d %s', [K + 1, FProbeName[K]]), 9, LabelR[K],
          PinkColor, False);
      end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('%d nodes, %d outside this cell', [FNodeCount, FCulled]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'HitTest walks front to back', 10, MutedColor);
end;

{ ------------------------------- the boards ------------------------------- }

procedure TImageNodeScene.DrawTreePanel(D: TDrawEngine; const R: TDERect);
var
  I: Integer;
  Y, RH, X0, ColW, Avail, Fs: Single;
  N: TZNode;
  P: TDEVec;
  Pad: Single;
  Shown: Integer;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('THE TREE', 12, RectV2(R[0, 0] + 18, R[0, 1] + 8, R[1, 0] - 12,
    R[0, 1] + 26), InkColor, False);

  { One header per column, placed at the same fractions the values use.  A single
    dashes-joined header string is ~60 characters long and runs into the
    neighbouring board as soon as the page is narrower than 1600 px. }
  Pad := 18;
  X0 := R[0, 0] + Pad;
  ColW := (R[1, 0] - X0 - Pad) / 7.4;
  D.DrawText('name', 8.5, RectV2(X0, R[0, 1] + 27, X0 + ColW * 3.2, R[0, 1] + 41),
    MutedColor, False);
  D.DrawText('dep', 8.5, RectV2(X0 + ColW * 3.2, R[0, 1] + 27, X0 + ColW * 3.9,
    R[0, 1] + 41), MutedColor, False);
  D.DrawText('rot', 8.5, RectV2(X0 + ColW * 3.9, R[0, 1] + 27, X0 + ColW * 4.7,
    R[0, 1] + 41), MutedColor, False);
  D.DrawText('world x,y', 8.5, RectV2(X0 + ColW * 4.7, R[0, 1] + 27,
    X0 + ColW * 6.0, R[0, 1] + 41), MutedColor, False);
  D.DrawText('wrot', 8.5, RectV2(X0 + ColW * 6.0, R[0, 1] + 27, X0 + ColW * 6.7,
    R[0, 1] + 41), MutedColor, False);
  D.DrawText('z', 8.5, RectV2(X0 + ColW * 6.7, R[0, 1] + 27, X0 + ColW * 7.4,
    R[0, 1] + 41), MutedColor, False);

  if FScene = nil then
      Exit;
  Y := R[0, 1] + 44;

  { Row height and row count are decided by the space the board actually has.  At
    1600 x 900 the band is 180 px tall and ten rows fit.  On a shorter window ten
    rows of 9 px would run past the panel and print over the footer, so the table
    shows what fits and says how many rows it hid. }
  Avail := R[1, 1] - 6 - Y;
  RH := Avail / TREE_MAX;
  if RH > 15 then
      RH := 15;
  if RH < 9 then
      RH := 9;
  Fs := Min(11, RH * 0.72);

  Shown := 0;
  for I := 0 to TREE_MAX - 1 do
    begin
      N := FTree[I];
      if N = nil then
          Continue;
      { The epsilon matters: Avail / TREE_MAX rarely divides evenly, and a row that
        ends exactly on the last free pixel was being counted as overflow, which
        hid the tenth row of a ten node tree at 1600 x 900. }
      if (Shown + 1) * RH > Avail + 0.01 then
          Break;
      P := N.WorldCenter;
      if (I mod 2) = 0 then
          D.FillBox(RectV2(R[0, 0] + 6, Y - 1, R[1, 0] - 6, Y + RH - 1),
            C(0.07, 0.09, 0.12, 0.6));
      { Depth is shown by indentation: the tree shape is the point. }
      D.DrawText(N.Name, Fs,
        RectV2(X0 + N.Depth * 7, Y, X0 + ColW * 3.2, Y + RH), InkColor, False);
      D.DrawText('d' + IntToStr(N.Depth), Fs,
        RectV2(X0 + ColW * 3.2, Y, X0 + ColW * 3.9, Y + RH), MutedColor, False);
      D.DrawText(Format('%.0f', [N.LocalAngle]), Fs,
        RectV2(X0 + ColW * 3.9, Y, X0 + ColW * 4.7, Y + RH), MutedColor, False);
      D.DrawText(Format('%.0f,%.0f', [P[0], P[1]]), Fs,
        RectV2(X0 + ColW * 4.7, Y, X0 + ColW * 6.0, Y + RH), InkColor, False);
      D.DrawText(Format('%.0f', [N.WorldAngle]), Fs,
        RectV2(X0 + ColW * 6.0, Y, X0 + ColW * 6.7, Y + RH), MutedColor, False);
      D.DrawText(IntToStr(N.ZOrder), Fs,
        RectV2(X0 + ColW * 6.7, Y, X0 + ColW * 7.4, Y + RH), AmberColor, False);
      Y := Y + RH;
      Inc(Shown);
    end;
  if Shown < TREE_MAX then
      D.DrawText(Format('+%d more rows, taller window', [TREE_MAX - Shown]), 8.5,
        RectV2(X0, Y + 1, X0 + ColW * 7.4, Y + 13), MutedColor, False);
end;

procedure TImageNodeScene.DrawTransformPanel(D: TDrawEngine; const R: TDERect);
var
  Y, Lh: Single;
  M: TZNodeMatrix;
  W: TZNodeMatrix;
  P, Q: TDEVec;
  S1, S2: TDEVec;
  Dm: Single;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AmberColor);
  D.DrawText('TRANSFORM', 12, RectV2(R[0, 0] + 18, R[0, 1] + 8, R[1, 0] - 12,
    R[0, 1] + 26), InkColor, False);
  D.DrawText('world = parent.World x local, muzzle as witness', 12,
    RectV2(R[0, 0] + 18, R[0, 1] + 26, R[1, 0] - 12, R[0, 1] + 40), MutedColor, False);
  if (FScene = nil) or (FMuzzle = nil) then
      Exit;

  Y := R[0, 1] + 45;
  Lh := 15.5;

  { The barrel's world matrix, element by element: this is the value every child
    of the barrel multiplies into. }
  M := FBarrel.WorldMatrix;
  D.DrawText(Format('barrel a %.2f b %.2f c %.2f d %.2f', [M.A, M.B, M.C, M.D]),
    9.5, RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14), InkColor, False);
  Y := Y + Lh;
  D.DrawText(Format('       tx %.1f ty %.1f  rot %.1f  s %.2f', [
    M.Tx, M.Ty, M.AngleDeg, M.ScaleFactor]),
    9.5, RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14), InkColor, False);
  Y := Y + Lh + 2;

  { Rebuild the same chain by hand and compare with what the node reports. }
  W := TZNodeMatrix.Compose(FActor.LocalX, FActor.LocalY, FActor.LocalAngle,
    FActor.LocalScale);
  W := W.Multiply(TZNodeMatrix.Compose(FMount.LocalX, FMount.LocalY,
    FMount.LocalAngle, FMount.LocalScale));
  W := W.Multiply(TZNodeMatrix.Compose(FBarrel.LocalX, FBarrel.LocalY,
    FBarrel.LocalAngle, FBarrel.LocalScale));
  W := W.Multiply(TZNodeMatrix.Compose(FMuzzle.LocalX, FMuzzle.LocalY,
    FMuzzle.LocalAngle, FMuzzle.LocalScale));
  P := W.Apply(0, 0);
  Q := FMuzzle.WorldCenter;
  Dm := Sqrt(Sqr(P[0] - Q[0]) + Sqr(P[1] - Q[1]));
  D.DrawText(Format('muzzle chain %.1f,%.1f', [Q[0], Q[1]]), 9.5,
    RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14), InkColor, False);
  Y := Y + Lh;
  D.DrawText(Format('       hand  %.1f,%.1f  d %.3f', [P[0], P[1], Dm]), 9.5,
    RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14), GreenColor, False);
  Y := Y + Lh;

  D.DrawText(Format('world rot %.1f = yaw + turret', [FMuzzle.WorldAngle]),
    9.5, RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14), InkColor, False);
  Y := Y + Lh;

  S1 := FMuzzle.ScreenCenter;
  S2 := FScene.WorldToScreen(Q[0], Q[1]);
  Dm := Sqrt(Sqr(S1[0] - S2[0]) + Sqr(S1[1] - S2[1]));
  { The viewport is the whole page, so ScreenCenter is a PAGE pixel and not a cell
    pixel: name it that way instead of letting a reader subtract the cell origin a
    second time. }
  D.DrawText(Format('page px %.1f,%.1f  scale %.2f', [S1[0], S1[1],
    FMuzzle.ScreenScale]), 9.5, RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14),
    InkColor, False);
  Y := Y + Lh;
  D.DrawText(Format('       WorldToScreen d %.3f px', [Dm]), 9.5,
    RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 14), GreenColor, False);
  Y := Y + Lh + 4;

  D.DrawText('one angle, three spaces: local, world, page', 12,
    RectV2(R[0, 0] + 18, Y, R[1, 0] - 12, Y + 26), MutedColor, False);
end;

procedure TImageNodeScene.DrawCardsPanel(D: TDrawEngine; const R: TDERect);
var
  Inner, C1, C2, C3: TDERect;
  H, Y, VW: Single;
  Tmp: string;
  K: Integer;
  Labels, Values: array [0 .. 2] of string;
  Notes: array [0 .. 2] of string;
  Accents: array [0 .. 2] of TDEColor;

  { One reading per row, label left and value right aligned.  Used when the band
    is too short for three cards. }
  procedure Row(const AY: Single; const ALabel, AValue: string;
    const AAccent: TDEColor);
  begin
    D.DrawText(ALabel, 8.5, RectV2(Inner[0, 0] + 4, AY, Inner[1, 0] - 80, AY + 14),
      MutedColor, False);
    VW := D.GetTextSize(AValue, 9.5)[0];
    D.DrawText(AValue, 9.5, RectV2(Inner[1, 0] - 4 - VW, AY, Inner[1, 0] - 4,
      AY + 14), AAccent, False);
  end;

begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), GreenColor);
  D.DrawText('WHAT THE LIBRARY OWES YOU', 12, RectV2(R[0, 0] + 18, R[0, 1] + 8,
    R[1, 0] - 12, R[0, 1] + 26), InkColor, False);

  Inner := RectV2(R[0, 0] + 14, R[0, 1] + 32, R[1, 0] - 14, R[1, 1] - 10);

  Tmp := FProbeName[0] + ' / ' + FProbeName[1] + ' / ' + FProbeName[2];
  Labels[0] := 'NODES / CULLED';
  Values[0] := Format('%d / %d', [FNodeCount, FCulled]);
  Accents[0] := AccentColor;
  Labels[1] := 'HIT TEST 1..3';
  Values[1] := Tmp;
  Accents[1] := PinkColor;
  Labels[2] := 'DEPTH OF THE FLASH';
  Values[2] := '4';
  Accents[2] := GreenColor;
  Notes[0] := 'a node outside the view rect is skipped';
  Notes[1] := 'front to back, z first, radius last';
  Notes[2] := 'flash > barrel > mount > actor';

  H := (Inner[1, 1] - Inner[0, 1] - 2 * 8) / 3;
  { StatCard reserves 14 px for the label, 44 for a 30 pt value and 18 for the
    note, so it needs about 76 px.  Anything less and the value is printed below
    its own card, which is what the block at the panel edge used to be. }
  if H < 76 then
    begin
      { Three plain rows instead, each with its label, value and one line of why. }
      Y := Inner[0, 1] + 1;
      for K := 0 to 2 do
        begin
          Row(Y, Labels[K], Values[K], Accents[K]);
          D.DrawText(Notes[K], 8.5, RectV2(Inner[0, 0] + 4, Y + 15, Inner[1, 0] - 4,
            Y + 29), MutedColor, False);
          Y := Y + ClampF((Inner[1, 1] - Inner[0, 1]) / 3, 30, 40);
        end;
      Exit;
    end;

  C1 := RectV2(Inner[0, 0], Inner[0, 1], Inner[1, 0], Inner[0, 1] + H);
  C2 := RectV2(Inner[0, 0], C1[1, 1] + 8, Inner[1, 0], C1[1, 1] + 8 + H);
  C3 := RectV2(Inner[0, 0], C2[1, 1] + 8, Inner[1, 0], C2[1, 1] + 8 + H);

  StatCard(D, C1, Labels[0], Values[0], Notes[0], AccentColor);
  StatCard(D, C2, Labels[1], Values[1], Notes[1], PinkColor);
  StatCard(D, C3, Labels[2], Values[2], Notes[2], GreenColor);
end;

{ --------------------------------- one frame ------------------------------ }

procedure TImageNodeScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RTree, RTf, RCards, Box: TDERect;
  CellW: Single;
  Lay: TPageLayout;
  PW, PH: Integer;
  Yaw, Turret, Zoom: Single;
begin
  LoadOrBuildAssets;

  Yaw := EnsureRange(Ctx.LiveParam[0], YAW_MIN, YAW_MAX);
  Turret := EnsureRange(Ctx.LiveParam[1], TUR_MIN, TUR_MAX);
  Zoom := EnsureRange(Ctx.LiveParam[2], ZOOM_MIN, ZOOM_MAX);
  { The clock is an offset on top of the sliders, so a user can stop the motion and
    still pose the rig, and the animation does not fight the controls. }
  if Ctx.LiveActive and (Ctx.Time > 0) then
    begin
      Yaw := Yaw + Ctx.Time * 34;
      Turret := Turret + Ctx.Time * 57;
    end;

  DrawHeader(D, Ctx, '_289  NODE', 'IMAGE NODE LAB',
    'a picture that turns, parts bolted to it, and pictures that fly on their own');

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  R := Lay.Content;
  CellW := Lay.CellW;
  RowA := Lay.RowA;
  RowB := Lay.RowB;

  Cell := RectV2(RowA[0, 0], RowA[0, 1], RowA[0, 0] + CellW, RowA[1, 1]);
  Box := PictureBoxOf(Cell);
  PW := Round(Box[1, 0] - Box[0, 0]);
  PH := Round(Box[1, 1] - Box[0, 1]);
  if (PW < 32) or (PH < 32) then
      Exit;
  { The scenes are projected through the page, not through a cell: the viewport is
    the whole window and each cell moves the camera instead.  A window resize
    therefore only changes the camera numbers, never the tree. }
  if (FScene = nil) or (FViewW <> Ctx.Width) or (FViewH <> Ctx.Height) then
      BuildRigScenes(Ctx.Width, Ctx.Height);
  FPageW := Ctx.Width;
  FPageH := Ctx.Height;

  { The engine has no clip rectangle, so the cell is a viewport by construction:
    the zoom is capped at the largest value that keeps the whole rig inside the
    picture box.  Deriving the cap from FRigRadius means a bigger window really
    does allow more zoom, and a narrow window does not paint over its neighbour at
    the default slider position. }
  FBoxHalf := Min(Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1]) * 0.5;
  if FRigRadius > 0.5 then
    begin
      FFitZoom := (FBoxHalf - 6) / FRigRadius * 100;
      if FFitZoom > ZOOM_MAX then
          FFitZoom := ZOOM_MAX;
      if Zoom > FFitZoom then
          Zoom := FFitZoom;
    end;
  DriveScene(Ctx.Time, Yaw, Turret, Zoom);

  DrawRigCell(D, Cell, Ctx);

  Cell := RectV2(RowA[0, 0] + CellW + GUTTER, RowA[0, 1], RowA[0, 0] + CellW * 2 +
    GUTTER, RowA[1, 1]);
  DrawLooseCell(D, Cell, Ctx);
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 2, RowA[0, 1], RowA[0, 0] + CellW * 3 +
    GUTTER * 2, RowA[1, 1]);
  DrawFlyCell(D, Cell, Ctx);
  Cell := RectV2(RowA[0, 0] + (CellW + GUTTER) * 3, RowA[0, 1], RowA[0, 0] + CellW * 4 +
    GUTTER * 3, RowA[1, 1]);
  DrawPickCell(D, Cell, Ctx);

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RTree := RectV2(RowB[0, 0], RowB[0, 1], RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RTf := RectV2(RTree[1, 0] + GUTTER, RowB[0, 1], RTree[1, 0] + GUTTER + CellW,
        RowB[1, 1]);
      RCards := RectV2(RTf[1, 0] + GUTTER, RowB[0, 1], R[1, 0], RowB[1, 1]);
      DrawTreePanel(D, RTree);
      DrawTransformPanel(D, RTf);
      DrawCardsPanel(D, RCards);
    end;

  { Kept short: the shared footer keeps only the room the right hand caption
    leaves it, and the ported page is 1240 px wide on a 1600 px still. }
  DrawFooter(D, Ctx,
    'Loose cell: same numbers, no parent chain - the bug this unit removes.');
end;

{ ------------------------------- the readings ----------------------------- }

{ A probe rig built from scratch, so the numbers describe the library and not
  whatever pose the last frame happened to leave behind. }
function TImageNodeScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok, CullIn, CullOut: Boolean;
  Root: TZNodeScene;
  A, B, L, S: TZNode;
  Spr: TZNodeSprite;
  M: TZNodeMatrix;
  P, Q, S1, S2: TDEVec;
  Dm, Dm2, Dm3, ExpectD: Single;
  Expect: TDEVec;
  Half, Band, CardsInner: Single;
  K, Lines, TreeRows: Integer;
  V: TDEVec;
  Lay: TPageLayout;
begin
  Ok := True;

  ALog.Add(Format('node:assets from_file=%d painted=%d build_ms=%.1f', [
    FFromFile, FSaved, FBuildMs]));

  Root := TZNodeScene.Create;
  try
    Root.Name := 'probe_root';
    Root.SetViewport(800, 600);
    Root.SetCamera(0, 0, 1);

    A := TZNode.Create;
    A.Name := 'probe_actor';
    A.LocalX := 100;
    A.LocalY := 50;
    A.LocalAngle := 37;
    A.LocalScale := 2;
    Root.Add(A);

    B := TZNode.Create;
    B.Name := 'probe_child';
    B.LocalX := 40;
    A.Add(B);

    Spr := TZNodeSprite.Create;
    Spr.Name := 'probe_sprite';
    Spr.Width := 20;
    Spr.Height := 10;
    B.Add(Spr);

    { A node that sorts before its siblings proves Add() sorts immediately, which
      callers rely on when they read Children[] right after building. }
    L := TZNode.Create;
    L.Name := 'probe_low';
    L.ZOrder := -5;
    A.Add(L);

    ALog.Add(Format('node:chain depth=%d kids=%d subtree=%d sprite_depth=%d', [
      B.Depth, A.ChildCount, Root.CountSubtree, Spr.Depth]));
    Ok := Ok and (B.Depth = 2) and (Root.CountSubtree = 5) and (Spr.Depth = 3);

    { world = parent.World * local, computed twice }
    M := TZNodeMatrix.Compose(A.LocalX, A.LocalY, A.LocalAngle, A.LocalScale);
    Expect := M.Apply(B.LocalX, B.LocalY);
    P := B.WorldCenter;
    Dm := Sqrt(Sqr(P[0] - Expect[0]) + Sqr(P[1] - Expect[1]));
    ALog.Add(Format('node:follow child=(%.2f,%.2f) hand=(%.2f,%.2f) delta=%.4f rot=%.1f scale=%.2f',
      [P[0], P[1], Expect[0], Expect[1], Dm, B.WorldAngle, B.WorldScale]));
    Ok := Ok and (Dm < 0.001) and (Abs(B.WorldAngle - 37) < 0.001) and
      (Abs(B.WorldScale - 2) < 0.001);

    { Parent turns: the child must move with it, and the cached world transform
      must be dropped.  A stale cache is the failure this catches. }
    Q := B.WorldCenter;
    A.LocalAngle := 127;
    P := B.WorldCenter;
    Dm := Sqrt(Sqr(P[0] - Q[0]) + Sqr(P[1] - Q[1]));
    Expect := TZNodeMatrix.Compose(A.LocalX, A.LocalY, 127, 2).Apply(B.LocalX, B.LocalY);
    Dm2 := Sqrt(Sqr(P[0] - Expect[0]) + Sqr(P[1] - Expect[1]));
    ALog.Add(Format('node:rotate moved=%.2f px expect_delta=%.4f', [Dm, Dm2]));
    Ok := Ok and (Dm > 10) and (Dm2 < 0.001);

    { Matrix primitives on their own: a 37 deg turn of 2x around (5,7). }
    M := TZNodeMatrix.Compose(5, 7, 37, 2);
    P := M.Apply(0, 0);
    Q := M.InverseApply(P[0], P[1]);
    ALog.Add(Format('node:matrix origin=(%.2f,%.2f) back=(%.2f,%.2f) rot=%.2f scale=%.2f',
      [P[0], P[1], Q[0], Q[1], M.AngleDeg, M.ScaleFactor]));
    Ok := Ok and (Abs(P[0] - 5) < 0.001) and (Abs(P[1] - 7) < 0.001) and
      (Abs(Q[0]) < 0.001) and (Abs(Q[1]) < 0.001) and
      (Abs(M.AngleDeg - 37) < 0.001) and (Abs(M.ScaleFactor - 2) < 0.001);

    { Hit test: the sprite is the only node with a radius at that point. }
    P := Spr.WorldCenter;
    S := Root.HitTest(P[0], P[1]);
    if S = nil then
        ALog.Add('node:hit name=none')
    else
        ALog.Add(Format('node:hit name=%s depth=%d', [S.Name, S.Depth]));
    Ok := Ok and (S = Spr);

    { Culling: ask first with the actor on screen, then move it far outside.
      Asking both after the move would report "inside=bad" for the wrong reason. }
    CullIn := Spr.IsVisibleIn(Root.ViewRect);
    A.LocalX := 5000;
    A.LocalY := 4000;
    CullOut := Spr.IsVisibleIn(Root.ViewRect);
    ALog.Add(Format('node:cull inside=%s outside=%s', [
      OkWord(CullIn), OkWord(not CullOut)]));
    Ok := Ok and CullIn and (not CullOut);
    A.LocalX := 100;
    A.LocalY := 50;

    { Screen mapping round trip through the camera. }
    P[0] := 12;
    P[1] := -34;
    S1 := Root.WorldToScreen(P[0], P[1]);
    S2 := Root.ScreenToWorld(S1[0], S1[1]);
    Dm3 := Sqrt(Sqr(S2[0] - P[0]) + Sqr(S2[1] - P[1]));
    ALog.Add(Format('node:screen at=(%.2f,%.2f) roundtrip=%.4f', [S1[0], S1[1], Dm3]));
    Ok := Ok and (Dm3 < 0.001);

    { Detach: the child must keep its own transform and lose its parent. }
    B.Detach;
    ALog.Add(Format('node:detach parent=%s kids=%d', [
      OkWord(B.Parent = nil), A.ChildCount]));
    Ok := Ok and (B.Parent = nil);
    A.Add(B);

    ALog.Add(Format('node:sort first=%s', [A.Children[0].Name]));
    Ok := Ok and (A.Children[0] = L);

    { The sprite reports a radius from its own size; a plain node reports 0, which
      the library reads as "always visible". }
    Half := Spr.BoundsRadius;
    ALog.Add(Format('node:bounds sprite=%.1f plain=%.1f', [Half, B.BoundsRadius]));
    Ok := Ok and (Abs(Half - 10) < 0.001) and (B.BoundsRadius = 0);
  finally
    Root.Free;
  end;

  ALog.Add(Format('node:log lines=%d', [FLogList.Count]));
  Lines := Min(FLogList.Count, 3);
  for K := 0 to Lines - 1 do
      ALog.Add('node:trace ' + FLogList[K]);

  if FHull <> nil then
    begin
      P := FHull.ScreenCenter;
      ALog.Add(Format('node:live page=%dx%d scale=%.3f hull=(%.1f,%.1f) w=%.1f', [
        FPageW, FPageH, FHull.ScreenScale, P[0], P[1], FHull.Width * FHull.ScreenScale]));
    end;
  ALog.Add(Format('node:draw rig_ms=%.2f', [FDrawMs]));

  { The fit clamp is the only thing standing between a zoomed rig and the neighbour
    cell, because the engine cannot clip.  If this line ever fails the page is
    lying: the picture will paint outside its own box. }
  if (FRigRadius > 0.5) and (FBoxHalf > 0.5) then
    begin
      Dm := FRigRadius * FLastZoom / 100;
      ALog.Add(Format('node:fit radius=%.1f reach=%.1f box_half=%.1f zoom=%.0f%% fit=%.0f%%', [
        FRigRadius, Dm, FBoxHalf, FLastZoom, FFitZoom]));
      Ok := Ok and (Dm <= FBoxHalf - 1);
      Ok := Ok and (FFitZoom * FRigRadius / 100 <= FBoxHalf - 5);
    end
  else
      ALog.Add('node:fit skipped no_frame');

  ALog.Add(Format('node:labels placed=%d dropped=%d', [
    FLabelsPlaced, FLabelsDropped]));
  ALog.Add(Format('node:names shown=%d dropped=%d', [FNamesShown, FNamesDropped]));
  ALog.Add(Format('node:flyers on_stage=%d of %d field=(%.1f,%.1f) pan=(%.1f,%.1f) margin=%.0f/%.0f',
    [FShownFlyers, FLYER_COUNT, FFlyAmpX, FFlyAmpY, FFlyPanX, FFlyPanY,
     FFlyMargin[0], FFlyMargin[3]]));
  { The flyer cell origin must land on the middle of its picture box; the readings
    are the only proof that the camera pan did not move the flock somewhere else. }
  V := FFlyScene.WorldToScreen(0, 0);
  ALog.Add(Format('node:flycell view=%.0fx%.0f origin=(%.0f,%.0f) box=(%.0f,%.0f)-(%.0f,%.0f)',
    [FFlyScene.ViewWidth, FFlyScene.ViewHeight, V[0], V[1],
     FFlyBox[0, 0], FFlyBox[0, 1], FFlyBox[1, 0], FFlyBox[1, 1]]));
  { The camera pans, so the cell origin sits near the box centre, never far from
    it: the allowance is exactly the pan budget. }
  Ok := Ok and (Abs(V[0] - (FFlyBox[0, 0] + FFlyBox[1, 0]) * 0.5) <= FFlyPanX * 0.9 + 2);
  Ok := Ok and (Abs(V[1] - (FFlyBox[0, 1] + FFlyBox[1, 1]) * 0.5) <= FFlyPanY * 0.9 + 2);
  { The flock field is measured from the cell, so every picture must be on stage. }
  if FShownFlyers > 0 then
      Ok := Ok and (FShownFlyers = FLYER_COUNT);

  { Both window sizes a human uses are checked with the same geometry the paint
    uses.  A board that only fits at 1600 x 900 is a board that spills into the
    footer the first time someone drags the window smaller. }
  for K := 0 to 1 do
    begin
      if K = 0 then
          Lay := LayoutOf(1600, 900)
      else
          Lay := LayoutOf(1240, 900);
      Band := Lay.RowB[1, 1] - Lay.RowB[0, 1];
      TreeRows := Trunc((Band - 50) / 9);
      if TreeRows > TREE_MAX then
          TreeRows := TREE_MAX;
      CardsInner := Band - 42;
      ALog.Add(Format('node:layout %dx%d cell=%.0f band=%.0f rows=%d cards=%.0f', [
        Round(Lay.Content[1, 0] + 62), Round(Lay.Content[1, 1] + 92),
        Lay.CellW, Band, TreeRows, CardsInner]));
      Ok := Ok and (Band >= 90);
      Ok := Ok and (TreeRows >= 3) and (TreeRows * 9 <= Band - 44);
      Ok := Ok and ((CardsInner >= 45) or ((CardsInner - 16) / 3 >= 40));
    end;
  ALog.Add(Format('node:rig nodes=%d culled=%d probes=%s|%s|%s', [
    FNodeCount, FCulled, FProbeName[0], FProbeName[1], FProbeName[2]]));
  if FNodeCount > 0 then
      Ok := Ok and (FNodeCount = 10);

  ALog.Add(Format('node:state=%s', [OkWord(Ok)]));
  Result := Ok;
end;

procedure TImageNodeScene.Report(const ALog: TStrings);
begin
  { A report must stand on its own: build the assets and one frame of layout so
    the numbers describe a real tree, even when no paint ever ran. }
  LoadOrBuildAssets;
  if FScene = nil then
      BuildRigScenes(1600, 900);
  FPageW := 1600;
  FPageH := 900;
  CheckReadings(ALog);
end;

function NewImageNodeScene: TDemoScene;
begin
  Result := TImageNodeScene.Create;
end;

end.
