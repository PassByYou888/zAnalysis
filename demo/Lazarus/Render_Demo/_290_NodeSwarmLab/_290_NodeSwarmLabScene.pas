unit _290_NodeSwarmLabScene;
{ NODE SWARM -- the node unit at scale.

  Three cells, one page, one idea each:
    01 FORMATION  a single root angle turns thirty-six parented pictures
    02 SWARM      ninety-six independent roots, z rewritten from y every frame
    03 FOLLOW     a camera that sits where the hero was, ALAG seconds ago

  The port keeps the Delphi demo's numbers and its artwork, but every picture is
  a TMRaster handed straight to TZNodeSprite.Texture, because the LCL/OpenGL
  backend of Z.DrawEngine takes a TCore_Object and uploads the pixels itself.

  Files this demo owns, all beside the exe (never an absolute path):
    _290_NodeSwarmLab_tile.png   chip picture, painted on first run if missing
    _290_NodeSwarmLab_orb.png    round picture
    _290_NodeSwarmLab_mark.png   landmark diamond
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math, DateUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.DrawEngine.Node,
  RenderDemo.Scene, RenderDemo.Kit;

const
  { Picture sizes in pixels, which are also world units at zoom 1.  The chip has
    one cut corner so a rotation stays readable at any angle. }
  TILE_W = 56;
  TILE_H = 56;
  ORB_W = 44;
  ORB_H = 44;
  MARK_W = 40;
  MARK_H = 40;

  A_TILE = 0;
  A_ORB = 1;
  A_MARK = 2;
  ASSET_COUNT = 3;

  { The formation: three rings, three radii, one parent. }
  RINGS = 3;
  RING_RADIUS: array [0 .. RINGS - 1] of Single = (72, 118, 164);
  RING_KIDS: array [0 .. RINGS - 1] of Integer = (8, 12, 16);
  FORM_COUNT = 36;

  { The swarm: a bounded world, and the bucket width that turns y into z. }
  SWARM_COUNT = 96;
  SWARM_X = 260;
  SWARM_Y = 170;
  Z_BUCKET = 6;

  { The follow cell: the hero roams a world small enough that the four
    landmarks stay on screen, because their drift is what proves the camera
    moved rather than the marks. }
  HERO_X = 55;
  HERO_Y = 40;
  LANDMARKS = 4;
  MARK_X = 120;
  MARK_Y = 80;
  FOLLOW_ZOOM = 0.85;

  { Page grid, shared with the rest of the suite. }
  CELLS = 3;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  { Scene parameters.  SPIN is degrees per second, DRIFT is world units per
    second at 90, LAG is milliseconds of camera delay. }
  SPIN_MIN = 0;
  SPIN_MAX = 180;
  SPIN_DEF = 40;
  DRIFT_MIN = 0;
  DRIFT_MAX = 240;
  DRIFT_DEF = 90;
  LAG_MIN = 0;
  LAG_MAX = 1500;
  LAG_DEF = 600;

type
  { Page geometry for one window size, kept in one place so the self-check can
    ask "does the 1240 board still fit?" without duplicating the arithmetic. }
  TPageLayout = record
    Content: TDERect;
    RowA: TDERect;
    RowB: TDERect;
    CellW: Single;
  end;

  TNodeSwarmScene = class(TDemoScene)
  private
    { Artwork: one raster per picture.  The sprites borrow it, so it lives as
      long as the scene does. }
    FAssets: array [0 .. ASSET_COUNT - 1] of TMRaster;
    FAssetNames: array [0 .. ASSET_COUNT - 1] of string;
    FLoaded: Boolean;
    FFromFile: Integer;
    FSaved: Integer;
    FBuildMs: Double;

    { Formation: one scene, one root, three rings, thirty-six pictures. }
    FFormScene: TZNodeScene;
    FFormRoot: TZNode;
    FFormRings: array [0 .. RINGS - 1] of TZNode;
    FFormKids: array [0 .. FORM_COUNT - 1] of TZNodeSprite;

    { Swarm: one scene, ninety-six roots, no parent but the scene. }
    FSwarmScene: TZNodeScene;
    FSwarm: array [0 .. SWARM_COUNT - 1] of TZNodeSprite;

    { Follow: one scene, a hero with an orbiting child, four landmarks. }
    FFollowScene: TZNodeScene;
    FHero: TZNodeSprite;
    FHalo: TZNodeSprite;
    FMarks: array [0 .. LANDMARKS - 1] of TZNodeSprite;
    FCamX, FCamY: Single;
    FHX, FHY: Single;
    FLagPx: Single;
    FMarkShown: Integer;

    FViewW, FViewH: Integer;
    FPageW, FPageH: Integer;
    FDrawMs: Double;
    FCulled: Integer;
    { Fit zooms are derived once per paint from the cell's picture box, because
      the engine happily paints outside a cell and there is no clip rectangle. }
    FBoxHalf: Single;
    FFitZoom: Single;
    FFitZoomSwarm: Single;

    procedure LoadOrBuildAssets;
    function AssetFileName(const AIndex: Integer): string;
    procedure PaintAsset(const AIndex: Integer; var R: TMRaster);
    function MakeSprite(const AIndex: Integer; const AName: string;
      const AW, AH: Single): TZNodeSprite;
    procedure BuildScenes(const AW, AH: Integer);
    procedure FreeScenes;
    procedure SetupView(S: TZNodeScene; const OriginX, OriginY, AZoom: Single);
    procedure DriveFormation(const AT, ASpin: Single);
    procedure SwarmPos(const AIndex: Integer; const AT, ADrift: Single;
      out X, Y: Single);
    procedure DriveSwarm(const AT, ADrift: Single; const CellWorld: TDERect);
    procedure HeroPos(const AT: Double; out X, Y: Single);
    procedure DriveFollow(const AT, ALag: Single);
    procedure DrawFormationCell(D: TDrawEngine; const R: TDERect);
    procedure DrawSwarmCell(D: TDrawEngine; const R: TDERect;
      const Ctx: TDemoContext);
    procedure DrawFollowCell(D: TDrawEngine; const R: TDERect);
    procedure DrawOrderPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawCardsPanel(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewNodeSwarmScene: TDemoScene;

implementation

{ ------------------------------ small helpers ---------------------------- }

function MinF(const A, B: Single): Single;
begin
  if A < B then
      Result := A
  else
      Result := B;
end;

function MaxF(const A, B: Single): Single;
begin
  if A > B then
      Result := A
  else
      Result := B;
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

function ClampF(const V, ALo, AHi: Single): Single;
begin
  if V < ALo then
      Result := ALo
  else if V > AHi then
      Result := AHi
  else
      Result := V;
end;

{ A point inside a rectangle with a margin.  The engine has no clip rectangle,
  so a picture that fails this test is simply not painted -- which is exactly
  how the culled reading below is produced. }
function InBox(const P: TDEVec; const R: TDERect; AMargin: Single): Boolean;
begin
  Result := (P[0] >= R[0, 0] + AMargin) and (P[0] <= R[1, 0] - AMargin) and
    (P[1] >= R[0, 1] + AMargin) and (P[1] <= R[1, 1] - AMargin);
end;

{ Deterministic pseudo random in 0..1.  A swarm seeded from the clock would make
  a still frame unreproducible, and every reading on this page is taken from a
  still frame. }
function Hash01(const ASeed: Integer): Single;
var
  V: Double;
begin
  V := Sin(ASeed * 12.9898 + 78.233) * 43758.5453;
  Result := V - Floor(V);
end;

{ The page grid.  Content is the suite's frame (62 / 232 / 62 / 92); the top row
  takes seventy percent of it and the bottom row keeps the rest, so the panels
  stay usable in the 1240-wide window as well as on the 1600 page. }
function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top: Single;
begin
  Result.Content := RectV2(62, 232, AW - 62, AH - 92);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  Result.RowA := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.RowB := RectV2(Result.Content[0, 0], Result.RowA[1, 1] + ROW_GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
  Result.CellW := (Result.RowA[1, 0] - Result.RowA[0, 0] -
    (CELLS - 1) * GUTTER) / CELLS;
end;

{ Inner picture box of a cell: where the scene's origin goes. }
function PictureBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

{ One cell: accent bar, number, title, note line and a bordered picture box.
  Every cell on this page is exactly this, so it lives in one routine. }
procedure CellFrame(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote: string);
var
  Box: TDERect;
begin
  Box := PictureBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, ANote, 10,
    MutedColor);
  D.FillBox(Box, C(0.031, 0.047, 0.071, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ World grid, clipped by hand to the cell.  The engine cannot clip, and a grid
  drawn from the view rectangle would run across the neighbouring cells. }
procedure DrawGridInBox(D: TDrawEngine; S: TZNodeScene; const Box: TDERect;
  AStep: Single);
var
  A, B: TDEVec;
  X0, X1, Y0, Y1, V: Single;
  I: Integer;
begin
  if (S = nil) or (AStep <= 0) then
      Exit;
  { Ask the scene which world rectangle the cell shows instead of assuming the
    world origin sits in the middle: in the follow cell the camera pans, and an
    origin-anchored grid would leave half the cell empty. }
  A := S.ScreenToWorld(Box[0, 0], Box[0, 1]);
  B := S.ScreenToWorld(Box[1, 0], Box[1, 1]);
  X0 := MinF(A[0], B[0]);
  X1 := MaxF(A[0], B[0]);
  Y0 := MinF(A[1], B[1]);
  Y1 := MaxF(A[1], B[1]);
  { World-aligned lines, walked from the visible corner so they stay on world
    multiples while the camera moves.  Each line is projected between the two
    world coordinates that map exactly onto the cell edges, which is the only
    clipping available here. }
  V := Floor(X0 / AStep) * AStep;
  for I := 0 to 400 do
    begin
      if V > X1 then
          Break;
      D.DrawLine(S.WorldToScreen(V, Y0), S.WorldToScreen(V, Y1),
        C(0.16, 0.22, 0.30, 0.55), 1);
      V := V + AStep;
    end;
  V := Floor(Y0 / AStep) * AStep;
  for I := 0 to 400 do
    begin
      if V > Y1 then
          Break;
      D.DrawLine(S.WorldToScreen(X0, V), S.WorldToScreen(X1, V),
        C(0.16, 0.22, 0.30, 0.55), 1);
      V := V + AStep;
    end;
end;

{ Draws a world circle as a closed polyline: the camera has no rotation, so
  projecting the vertices is exact, and a guide that lies is worse than none. }
procedure DrawWorldCircle(D: TDrawEngine; S: TZNodeScene; ARadius: Single;
  AColor: TDEColor; AWidth: Single);
const
  SEGS = 72;
var
  I: Integer;
  P, Q: TDEVec;
  T: Double;
begin
  if S = nil then
      Exit;
  Q := S.WorldToScreen(ARadius, 0);
  for I := 1 to SEGS do
    begin
      T := I / SEGS * 2 * Pi;
      P := Q;
      Q := S.WorldToScreen(ARadius * Cos(T), ARadius * Sin(T));
      D.DrawLine(P, Q, AColor, AWidth);
    end;
end;

{ ------------------------------ the artwork ------------------------------- }

{ The tile: a rounded chip with one cut corner, a rim, a plate seam and a bright
  notch.  The cut corner is what makes a rotation readable: a plain square at
  forty-five degrees looks like the same square. }
procedure BuildTileRaster(var R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  NX, NY, D: Single;
  Inside, Rim: Boolean;
  Col: TRColor;
begin
  R.SetSize(AW, AH);
  NX := AW - 1;
  NY := AH - 1;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        { Rounded square: inside the inset square, or inside one corner disc. }
        Inside := (X >= 6) and (X <= NX - 6) and (Y >= 6) and (Y <= NY - 6);
        if not Inside then
          begin
            if (X < 8) and (Y < 8) then
                Inside := Sqr(X - 8) + Sqr(Y - 8) <= 64;
            if (X > NX - 8) and (Y < 8) then
                Inside := Sqr(X - (NX - 8)) + Sqr(Y - 8) <= 64;
            if (X < 8) and (Y > NY - 8) then
                Inside := Sqr(X - 8) + Sqr(Y - (NY - 8)) <= 64;
            if (X > NX - 8) and (Y > NY - 8) then
                Inside := Sqr(X - (NX - 8)) + Sqr(Y - (NY - 8)) <= 64;
          end;
        { The cut corner: the top right triangle is knocked out. }
        if (X + Y) > (NX + 10) then
            Inside := False;
        if not Inside then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        D := Sqrt(Sqr(X - NX * 0.5) + Sqr(Y - NY * 0.5)) / (AW * 0.5);
        Rim := D > 0.90;
        Col := RColor(ClampByte(Round(90 + 70 * (1 - D))),
          ClampByte(Round(130 + 90 * (1 - D))),
          ClampByte(Round(170 + 70 * (1 - D))), 235);
        if Rim then
            Col := RColor(196, 224, 250, 255);
        { A plate seam and a notch: two fixed marks that survive rotation. }
        if (Abs(X - NX * 0.5) < 1.2) and (Y > NY * 0.18) and (Y < NY * 0.62) then
            Col := RColor(30, 40, 54, 255);
        if (X > NX * 0.30) and (X < NX * 0.50) and (Y > NY * 0.72) and
          (Y < NY * 0.82) then
            Col := RColor(250, 200, 90, 255);
        R.Pixel[X, Y] := Col;
      end;
end;

{ The orb: a soft disc with a hot core, used both as the swarm picture and as
  the child that orbits the hero. }
procedure BuildOrbRaster(var R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, CY, D, Glow: Single;
  Col: TRColor;
begin
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        D := Sqrt(Sqr((X - CX) / (AW * 0.5)) + Sqr((Y - CY) / (AH * 0.5)));
        if D > 1.0 then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        Glow := Power(1 - D, 1.4);
        Col := RColor(ClampByte(Round(60 + 190 * Glow)),
          ClampByte(Round(130 + 120 * Glow)),
          ClampByte(Round(200 + 55 * Glow)),
          ClampByte(Round(255 * Power(1 - D, 0.45))));
        if D > 0.90 then
            Col := RColor(220, 240, 255, 255);
        R.Pixel[X, Y] := Col;
      end;
end;

{ The landmark: a hollow diamond with a dot, deliberately unlike the two round
  pictures so a glance separates world-pinned from moving. }
procedure BuildMarkRaster(var R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, CY, D: Single;
begin
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        { Diamond distance: the L1 norm scaled to the half size. }
        D := (Abs(X - CX) + Abs(Y - CY)) / (AW * 0.5);
        if D > 1.0 then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        if D > 0.86 then
          begin
            R.Pixel[X, Y] := RColor(240, 200, 120, 255);
            Continue;
          end;
        if D < 0.22 then
          begin
            R.Pixel[X, Y] := RColor(240, 200, 120, 235);
            Continue;
          end;
        R.Pixel[X, Y] := RColor(120, 96, 48, 90);
      end;
end;

{ ------------------------------ the scene --------------------------------- }

constructor TNodeSwarmScene.Create;
begin
  Meta.FileBase := '_290_NodeSwarmLab';
  Meta.Title := 'NODE SWARM';
  Meta.Subtitle := 'one parent turns a formation, ninety-six roots swarm, a camera trails';
  Meta.Description := 'Z.DrawEngine.Node: parent transforms, per-frame z order, camera lag';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'SPIN', SPIN_MIN, SPIN_MAX, SPIN_DEF, ' deg/s');
  SetLiveParamSpec(1, 'DRIFT', DRIFT_MIN, DRIFT_MAX, DRIFT_DEF, ' u/s');
  SetLiveParamSpec(2, 'LAG', LAG_MIN, LAG_MAX, LAG_DEF, ' ms');
  { One page, one phase: this demo has no staged build-up, the three cells are
    all live at once. }
  { Read by the self-check before the first paint, so they must not be garbage. }
  FCulled := 0;
  FMarkShown := 0;

  FAssetNames[A_TILE] := '_tile.png';
  FAssetNames[A_ORB] := '_orb.png';
  FAssetNames[A_MARK] := '_mark.png';

  FPageW := 1600;
  FPageH := 900;
  FCamX := 0;
  FCamY := 0;
end;

destructor TNodeSwarmScene.Destroy;
var
  I: Integer;
begin
  FreeScenes;
  for I := 0 to ASSET_COUNT - 1 do
      FAssets[I].Free;
  inherited;
end;

function TNodeSwarmScene.AssetFileName(const AIndex: Integer): string;
begin
  { ArtifactPath prefixes the exe name and resolves against the exe folder, so a
    copied exe finds its pictures next to itself and nowhere else. }
  Result := ArtifactPath(FAssetNames[AIndex]);
end;

procedure TNodeSwarmScene.PaintAsset(const AIndex: Integer; var R: TMRaster);
begin
  case AIndex of
    A_TILE:
      BuildTileRaster(R, TILE_W, TILE_H);
    A_ORB:
      BuildOrbRaster(R, ORB_W, ORB_H);
  else
    BuildMarkRaster(R, MARK_W, MARK_H);
  end;
end;

{ Every picture is an asset beside the exe: a PNG on disk wins, otherwise the
  demo paints one and writes it out, so the folder documents itself and a user
  can drop in their own artwork of the same size. }
procedure TNodeSwarmScene.LoadOrBuildAssets;
var
  I: Integer;
  F: string;
  Clock: TDateTime;
begin
  if FLoaded then
      Exit;
  Clock := Now;
  FFromFile := 0;
  FSaved := 0;
  for I := 0 to ASSET_COUNT - 1 do
    begin
      FAssets[I] := TMRaster.Create;
      F := AssetFileName(I);
      if FileExists(F) then
        begin
          try
            FAssets[I].LoadFromFile(F);
            Inc(FFromFile);
          except
            FAssets[I].SetSize(1, 1);
          end;
        end;
      if (FAssets[I].Width <= 1) or (FAssets[I].Height <= 1) then
        begin
          PaintAsset(I, FAssets[I]);
          try
            FAssets[I].SaveToFile(F);
            Inc(FSaved);
          except
            { A read-only folder must not stop the page from drawing. }
          end;
        end;
      FAssets[I].ReadyBits;
    end;
  FBuildMs := (Now - Clock) * MSecsPerDay;
  FLoaded := True;
end;

function TNodeSwarmScene.MakeSprite(const AIndex: Integer; const AName: string;
  const AW, AH: Single): TZNodeSprite;
begin
  Result := TZNodeSprite.Create;
  Result.Name := AName;
  { A TMRaster is a TCore_Object, which is all the node unit asks for: the
    backend converts the pixels the first time it draws them. }
  Result.Texture := FAssets[AIndex];
  Result.Width := AW;
  Result.Height := AH;
  { An explicit source rectangle is the honest form: it is what an atlas needs
    and it does not depend on the backend guessing "whole texture". }
  Result.Source := RectV2(0, 0, AW, AH);
  Result.HasSource := True;
  Result.Alpha := 1;
end;

{ The three scenes are built once per target size.  A scene owns no window, so
  its viewport is the page and each cell moves the camera; a resize therefore
  only changes camera numbers, never the tree. }
procedure TNodeSwarmScene.BuildScenes(const AW, AH: Integer);
var
  I, K, N, Owner: Integer;
  Ang, Rad: Single;
  Kid: TZNodeSprite;
begin
  FreeScenes;
  FViewW := AW;
  FViewH := AH;
  LoadOrBuildAssets;

  { ---------------- formation ---------------- }
  FFormScene := TZNodeScene.Create;
  FFormScene.Name := 'formation_scene';
  FFormScene.SetViewport(AW, AH);
  FFormScene.SetCamera(0, 0, 1);

  FFormRoot := TZNode.Create;
  FFormRoot.Name := 'formation';
  FFormScene.Add(FFormRoot);

  Owner := 0;
  for K := 0 to RINGS - 1 do
    begin
      FFormRings[K] := TZNode.Create;
      FFormRings[K].Name := 'ring_' + IntToStr(K + 1);
      { The inner ring paints last so it reads as being in front; this is the
        whole z story of the cell, one integer per ring. }
      FFormRings[K].ZOrder := RINGS - 1 - K;
      FFormRoot.Add(FFormRings[K]);
      N := RING_KIDS[K];
      Rad := RING_RADIUS[K];
      for I := 0 to N - 1 do
        begin
          Ang := I / N * 360;
          Kid := MakeSprite(A_TILE, Format('tile_%d_%d', [K + 1, I + 1]),
            TILE_W * 0.62, TILE_H * 0.62);
          { Only a LOCAL position: the parent's angle is what turns it, and the
            child's own angle keeps the chip pointing away from the centre. }
          Kid.LocalX := Rad * Cos(Ang * Pi / 180);
          Kid.LocalY := Rad * Sin(Ang * Pi / 180);
          Kid.LocalAngle := Ang + 90;
          Kid.LocalScale := 0.85 + 0.30 * Hash01(K * 31 + I);
          FFormRings[K].Add(Kid);
          FFormKids[Owner] := Kid;
          Inc(Owner);
        end;
    end;

  { ---------------- swarm ---------------- }
  FSwarmScene := TZNodeScene.Create;
  FSwarmScene.Name := 'swarm_scene';
  FSwarmScene.SetViewport(AW, AH);
  FSwarmScene.SetCamera(0, 0, 1);
  for I := 0 to SWARM_COUNT - 1 do
    begin
      { Drawn near full size: at the cell's fit zoom a 24 px source shrinks to
        about ten pixels and reads as a smear, not as a picture. }
      FSwarm[I] := MakeSprite(A_ORB, 'orb_' + IntToStr(I + 1), ORB_W * 0.9,
        ORB_H * 0.9);
      FSwarm[I].LocalScale := 0.70 + 0.35 * Hash01(I * 7 + 3);
      FSwarmScene.Add(FSwarm[I]);
    end;

  { ---------------- follow ---------------- }
  FFollowScene := TZNodeScene.Create;
  FFollowScene.Name := 'follow_scene';
  FFollowScene.SetViewport(AW, AH);
  FFollowScene.SetCamera(0, 0, FOLLOW_ZOOM);

  for I := 0 to LANDMARKS - 1 do
    begin
      FMarks[I] := MakeSprite(A_MARK, 'landmark_' + Chr(Ord('A') + I), MARK_W,
        MARK_H);
      case I of
        0:
          begin
            FMarks[I].LocalX := -MARK_X;
            FMarks[I].LocalY := -MARK_Y;
          end;
        1:
          begin
            FMarks[I].LocalX := MARK_X;
            FMarks[I].LocalY := -MARK_Y;
          end;
        2:
          begin
            FMarks[I].LocalX := -MARK_X;
            FMarks[I].LocalY := MARK_Y;
          end;
      else
        begin
          FMarks[I].LocalX := MARK_X;
          FMarks[I].LocalY := MARK_Y;
        end;
      end;
      FFollowScene.Add(FMarks[I]);
    end;

  { The hero is the big orb and the chip is its child: the chip is placed once,
    in local space, and its orbit is nothing but the parent's angle.  A small
    satellite beside a big body reads as "attached" at a glance. }
  FHero := MakeSprite(A_ORB, 'hero', ORB_W, ORB_H);
  FHero.LocalScale := 1.5;
  FFollowScene.Add(FHero);
  FHalo := MakeSprite(A_TILE, 'halo', TILE_W, TILE_H);
  { Close enough to touch the parent's rim: further out and the chip reads as a
    separate object that happens to sit near a landmark. }
  FHalo.LocalX := 26;
  FHalo.LocalScale := 0.50;
  FHero.Add(FHalo);
end;

procedure TNodeSwarmScene.FreeScenes;
begin
  { Node ownership is the scene's: freeing the scene frees the tree and every
    sprite in it, which is why the sprite fields are only nil'd here. }
  FFormScene.Free;
  FFormScene := nil;
  FFormRoot := nil;
  FSwarmScene.Free;
  FSwarmScene := nil;
  FFollowScene.Free;
  FFollowScene := nil;
  FHero := nil;
  FHalo := nil;
end;

{ The camera has no rotation, so "put world (0,0) at this page point" is exactly
  one translation and one scale.  Every cell uses this, which is why a resize
  never needs a new tree. }
procedure TNodeSwarmScene.SetupView(S: TZNodeScene;
  const OriginX, OriginY, AZoom: Single);
begin
  if S = nil then
      Exit;
  S.SetViewport(FPageW, FPageH);
  S.SetCamera((FPageW * 0.5 - OriginX) / AZoom,
    (FPageH * 0.5 - OriginY) / AZoom, AZoom);
end;

procedure TNodeSwarmScene.DriveFormation(const AT, ASpin: Single);
var
  I: Integer;
begin
  if FFormRoot = nil then
      Exit;
  { The only absolute thing on this page: one angle.  Thirty-six pictures follow
    it because their world transform is parent.World * local. }
  FFormRoot.LocalAngle := AT * ASpin;
  { The rings counter-rotate a little, so the cell reads as three layers rather
    than one stiff disc. }
  for I := 0 to RINGS - 1 do
      if FFormRings[I] <> nil then
          FFormRings[I].LocalAngle := -(AT * ASpin) * (0.18 + 0.10 * I);
end;

{ Closed-form wander.  Both terms are bounded by one, so a picture can never
  leave the world box however the clock advances: that is what makes the
  "inside = 96 of 96" reading meaningful instead of lucky. }
procedure TNodeSwarmScene.SwarmPos(const AIndex: Integer; const AT,
  ADrift: Single; out X, Y: Single);
var
  S, R, FX, FY: Single;
  P1, P2, P3, P4: Single;
begin
  S := AT * (ADrift / 90);
  { Phases from the golden ratio, not from a hash: consecutive pictures land in
    different parts of the box, so ninety-six of them cover it evenly. }
  P1 := Frac(AIndex * 0.6180339887) * 6.283185;
  P2 := Frac(AIndex * 0.7548776662) * 6.283185;
  P3 := Frac(AIndex * 0.5698402910) * 6.283185;
  P4 := Frac(AIndex * 0.3819660113) * 6.283185;
  { Two sines rarely reach their sum, so each picture also gets its own fixed
    amplitude inside the bound: the swarm fills the box instead of clotting in
    the middle, and the "outside = 0" reading stays true by construction. }
  R := 0.80 + 0.20 * Hash01(AIndex * 53 + 7);
  FX := 1.30 * (0.62 * Sin(S * (0.31 + 0.22 * Hash01(AIndex * 3)) + P1) +
    0.38 * Sin(S * (0.77 + 0.31 * Hash01(AIndex * 5)) + P2));
  FY := 1.30 * (0.62 * Sin(S * (0.27 + 0.19 * Hash01(AIndex * 11)) + P3) +
    0.38 * Cos(S * (0.83 + 0.27 * Hash01(AIndex * 29)) + P4));
  { Clamped to one, so the box edge is a wall and not an average. }
  FX := ClampF(FX, -1, 1);
  FY := ClampF(FY, -1, 1);
  X := SWARM_X * R * FX;
  Y := SWARM_Y * R * FY;
end;

{ Places the swarm and rewrites the draw order.  z is the picture's y in
  buckets: the lower a picture sits on screen, the later it paints, so nearer
  pictures overlap the ones behind them.  Ninety-six ZOrder writes per frame is
  the cost of a correct depth sort, and the reason this cell exists. }
procedure TNodeSwarmScene.DriveSwarm(const AT, ADrift: Single;
  const CellWorld: TDERect);
var
  I, Culled: Integer;
  X, Y: Single;
begin
  if FSwarmScene = nil then
      Exit;
  Culled := 0;
  for I := 0 to SWARM_COUNT - 1 do
    begin
      SwarmPos(I, AT, ADrift, X, Y);
      FSwarm[I].LocalX := X;
      FSwarm[I].LocalY := Y;
      FSwarm[I].LocalAngle := AT * (12 + 9 * Hash01(I * 37)) *
        (1 - 2 * Hash01(I * 41));
      { Larger y = nearer = painted later.  The bucket keeps the sort cheap and
        the sort is stable, so equal buckets keep insertion order. }
      FSwarm[I].ZOrder := Round((Y + SWARM_Y) / Z_BUCKET);
      { No clip rectangle in the engine: a picture outside the cell is retired
        by the page instead of being allowed to paint over its neighbour. }
      if FSwarm[I].IsVisibleIn(CellWorld) then
          FSwarm[I].Visible := True
      else
        begin
          FSwarm[I].Visible := False;
          Inc(Culled);
        end;
    end;
  FCulled := Culled;
end;

procedure TNodeSwarmScene.HeroPos(const AT: Double; out X, Y: Single);
begin
  { Two incommensurate frequencies keep the hero off an obvious ellipse; the
    amplitudes are what bound it inside the landmark rectangle. }
  X := HERO_X * Sin(AT * 1.10);
  Y := HERO_Y * Sin(AT * 1.37 + 1.1);
end;

{ The camera sits where the hero was ALAG seconds ago.  Making the lag a
  function of time, not of accumulated state, means the still frame, the video
  and the "measured lag" reading all describe the same instant. }
procedure TNodeSwarmScene.DriveFollow(const AT, ALag: Single);
var
  CX, CY: Single;
  T: Single;
begin
  if FFollowScene = nil then
      Exit;
  HeroPos(AT, FHX, FHY);
  FHero.LocalX := FHX;
  FHero.LocalY := FHY;
  FHero.LocalAngle := AT * 40;
  { The halo is a child of the hero: it orbits because its parent turns, and
    nothing computes its position. }
  FHalo.LocalAngle := -AT * 90;
  T := AT - ALag;
  if T < 0 then
      T := 0;
  HeroPos(T, CX, CY);
  FCamX := CX;
  FCamY := CY;
  FLagPx := Sqrt(Sqr(FHX - CX) + Sqr(FHY - CY)) * FOLLOW_ZOOM;
end;

{ --------------------------------- the page -------------------------------- }

procedure TNodeSwarmScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Spin, Lag: Single;
  Clock: TDateTime;
begin
  FPageW := Ctx.Width;
  FPageH := Ctx.Height;
  if (FFormScene = nil) or (FViewW <> Ctx.Width) or (FViewH <> Ctx.Height) then
      BuildScenes(Ctx.Width, Ctx.Height);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  { One cell's picture box, used to derive both fit zooms: a zoom that lets the
    contents leave the box is worse than a small picture, because the engine
    will paint over the neighbouring cell. }
  Box := PictureBoxOf(RectV2(Lay.RowA[0, 0], Lay.RowA[0, 1],
    Lay.RowA[0, 0] + Lay.CellW, Lay.RowA[1, 1]));
  FBoxHalf := MinF(Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1]) * 0.5;
  FFitZoom := (FBoxHalf - 6) / (RING_RADIUS[RINGS - 1] + TILE_W * 0.62 * 0.5);
  FFitZoom := ClampF(FFitZoom, 0.20, 1.60);
  FFitZoomSwarm := (FBoxHalf - 8) / (SWARM_X + ORB_W);
  if (FBoxHalf - 8) / (SWARM_Y + ORB_H) < FFitZoomSwarm then
      FFitZoomSwarm := (FBoxHalf - 8) / (SWARM_Y + ORB_H);
  FFitZoomSwarm := ClampF(FFitZoomSwarm, 0.15, 1.0);

  Spin := Ctx.LiveParam[0];
  Lag := Ctx.LiveParam[2] / 1000;

  DrawHeader(D, Ctx, '290 NODE', 'NODE SWARM',
    'the same node unit at scale: a parented formation, a swarm, a camera with lag');

  Clock := Now;
  DriveFormation(Ctx.Time, Spin);
  DriveFollow(Ctx.Time, Lag);

  DrawFormationCell(D, RectV2(Lay.RowA[0, 0], Lay.RowA[0, 1],
    Lay.RowA[0, 0] + Lay.CellW, Lay.RowA[1, 1]));
  DrawSwarmCell(D, RectV2(Lay.RowA[0, 0] + Lay.CellW + GUTTER, Lay.RowA[0, 1],
    Lay.RowA[0, 0] + 2 * Lay.CellW + GUTTER, Lay.RowA[1, 1]), Ctx);
  DrawFollowCell(D, RectV2(Lay.RowA[0, 0] + 2 * (Lay.CellW + GUTTER),
    Lay.RowA[0, 1], Lay.RowA[1, 0], Lay.RowA[1, 1]));

  DrawOrderPanel(D, RectV2(Lay.RowB[0, 0], Lay.RowB[0, 1],
    Lay.RowB[0, 0] + (Lay.RowB[1, 0] - Lay.RowB[0, 0]) * 0.54, Lay.RowB[1, 1]));
  DrawCardsPanel(D, RectV2(Lay.RowB[0, 0] +
    (Lay.RowB[1, 0] - Lay.RowB[0, 0]) * 0.54 + ROW_GUTTER, Lay.RowB[0, 1],
    Lay.RowB[1, 0], Lay.RowB[1, 1]));

  FDrawMs := (Now - Clock) * MSecsPerDay;
  DrawFooter(D, Ctx, Format('one angle, %d roots, a trailing camera  /  ' +
    '%d pictures  /  %d culled', [SWARM_COUNT, FORM_COUNT + SWARM_COUNT + 1 +
    LANDMARKS + 1, FCulled]));
end;

procedure TNodeSwarmScene.DrawFormationCell(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  I: Integer;
begin
  CellFrame(D, R, GreenColor, '01', 'FORMATION',
    'one angle turns thirty-six pictures');
  Box := PictureBoxOf(R);
  if (FFormScene = nil) or (Box[1, 0] - Box[0, 0] < 32) then
      Exit;

  SetupView(FFormScene, (Box[0, 0] + Box[1, 0]) * 0.5,
    (Box[0, 1] + Box[1, 1]) * 0.5, FFitZoom);
  DrawGridInBox(D, FFormScene, Box, 50);

  { The three radii as guides: a ring that is drawn and a ring of pictures that
    lands on it is proof the local positions mean what they say. }
  for I := 0 to RINGS - 1 do
      DrawWorldCircle(D, FFormScene, RING_RADIUS[I], C(0.32, 0.44, 0.58, 0.85), 1);

  FFormScene.Update(0.016);
  FFormScene.Render(D);

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('root %.0f deg / rings 8+12+16 / z 2,1,0', [FFormRoot.LocalAngle]),
    10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'each picture knows only its ring angle', 10, MutedColor);
end;

procedure TNodeSwarmScene.DrawSwarmCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Box: TDERect;
  CellWorld: TDERect;
  P1, P2, P3, P4: TDEVec;
  Drift: Single;
begin
  Drift := Ctx.LiveParam[1];
  CellFrame(D, R, AmberColor, '02', 'SWARM',
    'ninety-six roots, order rewritten every frame');
  Box := PictureBoxOf(R);
  if (FSwarmScene = nil) or (Box[1, 0] - Box[0, 0] < 32) then
      Exit;

  SetupView(FSwarmScene, (Box[0, 0] + Box[1, 0]) * 0.5,
    (Box[0, 1] + Box[1, 1]) * 0.5, FFitZoomSwarm);
  DrawGridInBox(D, FSwarmScene, Box, 50);

  { The world box, drawn from the same numbers the paths are bounded by. }
  CellWorld := RectV2(-SWARM_X, -SWARM_Y, SWARM_X, SWARM_Y);
  P1 := FSwarmScene.WorldToScreen(-SWARM_X, -SWARM_Y);
  P2 := FSwarmScene.WorldToScreen(SWARM_X, -SWARM_Y);
  P3 := FSwarmScene.WorldToScreen(SWARM_X, SWARM_Y);
  P4 := FSwarmScene.WorldToScreen(-SWARM_X, SWARM_Y);
  D.DrawLine(P1, P2, C(0.35, 0.45, 0.60, 0.7), 1);
  D.DrawLine(P2, P3, C(0.35, 0.45, 0.60, 0.7), 1);
  D.DrawLine(P3, P4, C(0.35, 0.45, 0.60, 0.7), 1);
  D.DrawLine(P4, P1, C(0.35, 0.45, 0.60, 0.7), 1);

  DriveSwarm(Ctx.Time, Drift, CellWorld);
  FSwarmScene.Update(0.016);
  FSwarmScene.Render(D);

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('96 pictures / %d outside / z = y / %d', [FCulled, Z_BUCKET]), 10,
    InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'lower paints later, so it has depth', 10, MutedColor);
end;

procedure TNodeSwarmScene.DrawFollowCell(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  I, Shown: Integer;
  MX, MY: Single;
  Q: TDEVec;
  W0, W1: TDEVec;
  Pink, Amber: TDEColor;
  Lbl: string;
begin
  CellFrame(D, R, PinkColor, '03', 'FOLLOW',
    'the camera is the hero, a moment ago');
  Box := PictureBoxOf(R);
  if (FFollowScene = nil) or (Box[1, 0] - Box[0, 0] < 32) then
      Exit;

  Pink := C(0.95, 0.45, 0.55, 0.95);
  Amber := C(0.85, 0.72, 0.45, 0.75);

  { The camera is centred on the LAGGED hero, not on the hero: the gap between
    the cell centre and the picture is the lag, drawn to scale.  SetCamera takes
    absolute world coordinates, so the cell's offset on the page is folded in
    here, once. }
  FFollowScene.SetViewport(FPageW, FPageH);
  FFollowScene.SetCamera((FPageW * 0.5 - (Box[0, 0] + Box[1, 0]) * 0.5) /
    FOLLOW_ZOOM + FCamX, (FPageH * 0.5 - (Box[0, 1] + Box[1, 1]) * 0.5) /
    FOLLOW_ZOOM + FCamY, FOLLOW_ZOOM);
  DrawGridInBox(D, FFollowScene, Box, 40);

  { The landmark rectangle, drawn from the same constants the marks use, so the
    reader can see the frame the camera pans inside. }
  W0 := FFollowScene.WorldToScreen(-MARK_X, -MARK_Y);
  W1 := FFollowScene.WorldToScreen(MARK_X, MARK_Y);
  D.DrawLine(W0, FFollowScene.WorldToScreen(MARK_X, -MARK_Y), Amber, 1);
  D.DrawLine(FFollowScene.WorldToScreen(MARK_X, -MARK_Y), W1, Amber, 1);
  D.DrawLine(W1, FFollowScene.WorldToScreen(-MARK_X, MARK_Y), Amber, 1);
  D.DrawLine(FFollowScene.WorldToScreen(-MARK_X, MARK_Y), W0, Amber, 1);

  { The engine has no clip rectangle, so a landmark whose screen centre leaves
    the cell would paint over the header: retire it by pixels, not by world
    rectangle.  Counting what survives is the reading printed below. }
  Shown := 0;
  for I := 0 to LANDMARKS - 1 do
    begin
      FMarks[I].Visible := InBox(FMarks[I].ScreenCenter, Box, -2);
      if FMarks[I].Visible then
          Inc(Shown);
    end;
  FMarkShown := Shown;
  FHero.Visible := True;

  FFollowScene.Update(0.016);
  FFollowScene.Render(D);

  { The cell centre is the camera, by construction; the hero sits FLagPx away
    from it.  A marker there would be covered by a sixty-pixel orb, so the
    offset is reported by a gauge: bar length = lag, full scale 100 px. }
  MX := Box[0, 0] + 12;
  MY := Box[1, 1] - 18;
  D.FillBox(RectV2(MX, MY, MX + 92, MY + 5), C(0.16, 0.20, 0.26, 0.95));
  if FLagPx > 0 then
      D.FillBox(RectV2(MX, MY, MX + 92 * MinF(FLagPx / 100, 1), MY + 5), Pink);
  TextAt(D, MX, MY - 14, 200, Format('lag %.0f px / cam (%.0f,%.0f)',
    [FLagPx, FCamX, FCamY]), 9, C(0.95, 0.55, 0.62, 0.9));

  for I := 0 to LANDMARKS - 1 do
    begin
      if not FMarks[I].Visible then
          Continue;
      Q := FMarks[I].ScreenCenter;
      Lbl := Chr(Ord('A') + I);
      { Above the diamond, not on it: the gem's own rim is bright and a letter
        inside the shape disappears into it. }
      TextAt(D, Q[0] - 3, Q[1] - 30, 40, Lbl, 10, C(1.0, 0.86, 0.56, 1));
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('hero (%.0f,%.0f) / lag %.0f px / marks %d',
    [FHX, FHY, FLagPx, FMarkShown]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'A..D are world-pinned; only the camera moves', 10, MutedColor);
end;

{ The last pictures the scene walks, in the order it actually walks them.
  Reading this list against the cell is how a human checks the sort without a
  debugger. }
procedure TNodeSwarmScene.DrawOrderPanel(D: TDrawEngine; const R: TDERect);
var
  I, N, RowH, Shown: Integer;
  Y: Single;
  Node: TZNode;
  Src: TZNodeSprite;
  Idx: Integer;
begin
  Panel(D, R, PanelColor, C(0.16, 0.20, 0.28, 0.9), 2);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 12, R[1, 0] - R[0, 0] - 32,
    'DRAW ORDER / LAST OF NINETY-SIX', 10, AmberColor);
  if FSwarmScene = nil then
      Exit;

  N := FSwarmScene.ChildCount;
  Shown := N - 12;
  if Shown < 0 then
      Shown := 0;
  { The band is 157 px on both boards, so the row pitch is derived from the
    height instead of being fixed at fifteen and clipped on the last row. }
  RowH := Round(ClampF((R[1, 1] - R[0, 1] - 44) / 12, 9, 14));
  I := N - 12;
  if I < 0 then
      I := 0;
  Y := R[0, 1] + 36;
  while (I < N) and (Y + RowH < R[1, 1] - 8) do
    begin
      Node := FSwarmScene.Children[I];
      if Node is TZNodeSprite then
        begin
          Src := TZNodeSprite(Node);
          { The sprite's own index is in its name; the panel prints the name
            and the numbers the sort used, nothing recomputed for display. }
          Idx := StrToIntDef(Copy(Src.Name, 5, MaxInt), 0);
          { The panel is about 800 px wide, so the four columns are spread over
            it instead of being packed into the first third: a table a reader
            has to squint at is not a table. }
          TextAt(D, R[0, 0] + 16, Y, 70, Format('#%d', [Idx]), 9,
            C(0.55, 0.62, 0.72, 1));
          TextAt(D, R[0, 0] + 96, Y, 110, Format('y %.1f', [Src.LocalY]), 9,
            InkColor);
          TextAt(D, R[0, 0] + 216, Y, 100, Format('z %d', [Src.ZOrder]), 9,
            MutedColor);
          TextAt(D, R[0, 0] + 326, Y, R[1, 0] - R[0, 0] - 342,
            Format('screen (%.0f,%.0f)', [Src.ScreenCenter[0],
            Src.ScreenCenter[1]]), 9, C(0.45, 0.52, 0.62, 1));
        end;
      Y := Y + RowH;
      Inc(I);
    end;
end;

procedure TNodeSwarmScene.DrawCardsPanel(D: TDrawEngine; const R: TDERect);
var
  Cards, C1, C2, C3: TDERect;
  CW, G, H, Y, RowH: Single;
  VW: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 2] of string;
  Accents: array [0 .. 2] of TDEColor;
begin
  Panel(D, R, PanelColor, C(0.16, 0.20, 0.28, 0.9), 2);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 12, R[1, 0] - R[0, 0] - 32,
    'WHAT THE FRAME COST', 10, VioletColor);

  Cards := RectV2(R[0, 0] + 16, R[0, 1] + 34, R[1, 0] - 16, R[1, 1] - 10);
  G := 12;
  CW := (Cards[1, 0] - Cards[0, 0] - 2 * G) / 3;
  if Cards[1, 1] - Cards[0, 1] < 24 then
      Exit;

  Labels[0] := 'PICTURES';
  Values[0] := Format('%d', [FORM_COUNT + SWARM_COUNT + 1 + LANDMARKS + 1]);
  Notes[0] := 'in three scenes';
  Accents[0] := GreenColor;
  Labels[1] := 'DRAW';
  Values[1] := Format('%.1f ms', [FDrawMs]);
  Notes[1] := 'whole page';
  Accents[1] := AmberColor;
  Labels[2] := 'CULLED';
  Values[2] := Format('%d', [FCulled]);
  Notes[2] := 'outside their cell';
  Accents[2] := PinkColor;

  H := (Cards[1, 1] - Cards[0, 1] - 2 * 8) / 3;
  { StatCard reserves 14 px for the label, 44 for a 30 pt value and 18 for the
    note, so it needs about 76 px.  Anything less and the value is printed
    below its own card. }
  if H < 76 then
    begin
      { One statistic per row: label on the left, value at the right edge of the
        panel, the note underneath.  The three rows share the whole width, which
        is what a 157 px band can actually show. }
      RowH := ClampF((Cards[1, 1] - Cards[0, 1]) / 3, 30, 44);
      Y := Cards[0, 1] + 2;
      for K := 0 to 2 do
        begin
          D.FillBox(RectV2(Cards[0, 0], Y + 2, Cards[0, 0] + 3,
            Y + RowH - 8), Accents[K]);
          TextAt(D, Cards[0, 0] + 12, Y + 1, 180, Labels[K], 9, MutedColor);
          { The value is right-aligned against the panel edge by measuring it.
            GetTextSize under-reports by about a sixth on this backend, so the
            measured width is padded before it is used as an offset. }
          VW := D.GetTextSize(Values[K], 11)[0] * 1.20;
          TextAt(D, Cards[1, 0] - 14 - VW, Y - 2, VW + 14, Values[K], 11,
            InkColor);
          TextAt(D, Cards[0, 0] + 12, Y + 16, Cards[1, 0] - Cards[0, 0] - 160,
            Notes[K], 8.5, Accents[K]);
          Y := Y + RowH;
        end;
      Exit;
    end;

  C1 := RectV2(Cards[0, 0], Cards[0, 1], Cards[0, 0] + CW, Cards[1, 1]);
  C2 := RectV2(Cards[0, 0] + CW + G, Cards[0, 1], Cards[0, 0] + 2 * CW + G,
    Cards[1, 1]);
  C3 := RectV2(Cards[0, 0] + 2 * (CW + G), Cards[0, 1], Cards[1, 0],
    Cards[1, 1]);
  StatCard(D, C1, Labels[0], Values[0], Notes[0], Accents[0]);
  StatCard(D, C2, Labels[1], Values[1], Notes[1], Accents[1]);
  StatCard(D, C3, Labels[2], Values[2], Notes[2], Accents[2]);
end;

{ ------------------------------ the readings ------------------------------- }

function TNodeSwarmScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J, Sum, Bad: Integer;
  Lay: TPageLayout;
  Band, CellW: Single;
  LayW: Integer;
  Node: TZNode;
  DX, DY: Single;
  Prev, Cur: TZNodeSprite;
  X0, X1, Y0, Y1, Nearest, D2: Single;
  P: TDEVec;
begin
  Ok := True;
  LoadOrBuildAssets;

  ALog.Add(Format('node:assets from_file=%d painted=%d build_ms=%.1f', [
    FFromFile, FSaved, FBuildMs]));

  { The formation: three rings under one root, 8 + 12 + 16 pictures, every
    picture parented to its ring and to nothing else. }
  Ok := Ok and (FFormRoot <> nil);
  if FFormRoot <> nil then
    begin
      Sum := 0;
      for I := 0 to RINGS - 1 do
        begin
          Ok := Ok and (FFormRings[I] <> nil);
          if FFormRings[I] <> nil then
            begin
              Ok := Ok and (FFormRings[I].Parent = FFormRoot);
              Ok := Ok and (FFormRings[I].ChildCount = RING_KIDS[I]);
              Sum := Sum + FFormRings[I].ChildCount;
            end;
        end;
      ALog.Add(Format('node:form rings=%d pictures=%d root_angle=%.1f', [
        FFormRoot.ChildCount, Sum, FFormRoot.LocalAngle]));
      Ok := Ok and (FFormRoot.ChildCount = RINGS);
      Ok := Ok and (Sum = FORM_COUNT);
    end
  else
      ALog.Add('node:form missing');

  { The swarm: all ninety-six inside the world box, and the scene's child list
    really is y-sorted to within one z bucket. }
  Bad := 0;
  X0 := 1.0E9;
  X1 := -1.0E9;
  Y0 := 1.0E9;
  Y1 := -1.0E9;
  for I := 0 to SWARM_COUNT - 1 do
    begin
      if FSwarm[I] = nil then
          Continue;
      if (Abs(FSwarm[I].LocalX) > SWARM_X + 0.01) or
        (Abs(FSwarm[I].LocalY) > SWARM_Y + 0.01) then
          Inc(Bad);
      { How much of its world box the swarm actually uses: a formula that barely
        moves would pass the "inside" test while looking like a clot. }
      if FSwarm[I].LocalX < X0 then
          X0 := FSwarm[I].LocalX;
      if FSwarm[I].LocalX > X1 then
          X1 := FSwarm[I].LocalX;
      if FSwarm[I].LocalY < Y0 then
          Y0 := FSwarm[I].LocalY;
      if FSwarm[I].LocalY > Y1 then
          Y1 := FSwarm[I].LocalY;
    end;
  ALog.Add(Format('node:spread x=[%.0f..%.0f] y=[%.0f..%.0f] fill=%.0f%%',
    [X0, X1, Y0, Y1, 100 * (X1 - X0) / (2 * SWARM_X)]));
  Ok := Ok and ((X1 - X0) / (2 * SWARM_X) >= 0.85);
  Ok := Ok and ((Y1 - Y0) / (2 * SWARM_Y) >= 0.80);

  ALog.Add(Format('node:swarm pictures=%d outside=%d culled=%d', [
    SWARM_COUNT, Bad, FCulled]));
  Ok := Ok and (Bad = 0);
  Ok := Ok and (FSwarmScene <> nil) and (FSwarmScene.ChildCount = SWARM_COUNT);

  Bad := 0;
  if FSwarmScene <> nil then
    begin
      Prev := nil;
      for I := 0 to FSwarmScene.ChildCount - 1 do
        begin
          Node := FSwarmScene.Children[I];
          if not (Node is TZNodeSprite) then
              Continue;
          Cur := TZNodeSprite(Node);
          if Prev <> nil then
            begin
              { One bucket of slack: the sort is by z, and z quantises y. }
              if Cur.LocalY < Prev.LocalY - Z_BUCKET - 0.01 then
                  Inc(Bad);
            end;
          Prev := Cur;
        end;
    end;
  ALog.Add(Format('node:zorder violations=%d bucket=%d', [Bad, Z_BUCKET]));
  Ok := Ok and (Bad = 0);

  { The follow cell: the camera is exactly the hero, LAG seconds earlier, and
    the measured lag in pixels matches the path, not a guess. }
  DX := FHX - FCamX;
  DY := FHY - FCamY;
  ALog.Add(Format('node:follow hero=(%.1f,%.1f) cam=(%.1f,%.1f) lag_px=%.1f ' +
    'd=%.1f', [FHX, FHY, FCamX, FCamY, FLagPx, Sqrt(Sqr(DX) + Sqr(DY)) *
    FOLLOW_ZOOM]));
  Ok := Ok and (Abs(Sqrt(Sqr(DX) + Sqr(DY)) * FOLLOW_ZOOM - FLagPx) < 0.5);

  { The four landmarks are fixed in world space; their local values must not
    have moved since they were created. }
  Bad := 0;
  for I := 0 to LANDMARKS - 1 do
      if (FMarks[I] = nil) or (Abs(Abs(FMarks[I].LocalX) - MARK_X) > 0.01) or
        (Abs(Abs(FMarks[I].LocalY) - MARK_Y) > 0.01) then
          Inc(Bad);
  ALog.Add(Format('node:landmark moved=%d of %d', [Bad, LANDMARKS]));
  Ok := Ok and (Bad = 0);

  { Every landmark must still be in the cell's picture box: the engine will
    paint outside it, so this is a pixel-space gate, not a world-space one. }
  ALog.Add(Format('node:marks on_stage=%d of %d', [FMarkShown, LANDMARKS]));
  Ok := Ok and (FMarkShown = LANDMARKS);

  { The hero must not sit on top of a landmark: a mark under the hero reads as
    one broken picture.  Pixel distance, because that is what a human sees. }
  Nearest := 1.0E9;
  if FHero <> nil then
    begin
      P := FHero.ScreenCenter;
      for I := 0 to LANDMARKS - 1 do
        begin
          if FMarks[I] = nil then
              Continue;
          D2 := Sqr(FMarks[I].ScreenCenter[0] - P[0]) +
            Sqr(FMarks[I].ScreenCenter[1] - P[1]);
          if D2 < Nearest then
              Nearest := D2;
        end;
    end;
  Nearest := Sqrt(Nearest);
  ALog.Add(Format('node:marks nearest_px=%.1f', [Nearest]));
  Ok := Ok and (Nearest > 34);

  ALog.Add(Format('node:draw pictures=%d ms=%.2f', [FORM_COUNT + SWARM_COUNT +
    1 + LANDMARKS + 1, FDrawMs]));

  { Both boards a human uses are checked with the same geometry the paint uses:
    a page that only fits at 1600 x 900 spills into the footer the first time
    someone drags the window to 1240. }
  for J := 0 to 1 do
    begin
      if J = 0 then
        begin
          Lay := LayoutOf(1600, 900);
          LayW := 1600;
        end
      else
        begin
          Lay := LayoutOf(1240, 900);
          LayW := 1240;
        end;
      Band := Lay.RowB[1, 1] - Lay.RowB[0, 1];
      CellW := Lay.CellW;
      ALog.Add(Format('node:layout %dx%d cell=%.0f band=%.0f rowA=%.0f',
        [LayW, 900, CellW, Band, Lay.RowA[1, 1] - Lay.RowA[0, 1]]));
      Ok := Ok and (Band >= 120);
      Ok := Ok and (CellW >= 300);
      { TITLE_H + CAPTION_H eat 110 px of every cell, so a cell shorter than 220
        shows no picture at all. }
      Ok := Ok and (Lay.RowA[1, 1] - Lay.RowA[0, 1] >= 220);
    end;

  { Zero source rectangles are legal (whole texture) but this demo sets them,
    and a sprite with a zero size is invisible for no stated reason. }
  Bad := 0;
  for I := 0 to SWARM_COUNT - 1 do
      if (FSwarm[I] <> nil) and ((FSwarm[I].Width < 1) or
        (FSwarm[I].Height < 1)) then
          Inc(Bad);
  Ok := Ok and (Bad = 0);
  ALog.Add(Format('node:size zero=%d', [Bad]));

  if Ok then
      ALog.Add('node:state=ok')
  else
      ALog.Add('node:state=fail');
  Result := Ok;
end;

procedure TNodeSwarmScene.Report(const ALog: TStrings);
begin
  LoadOrBuildAssets;
  CheckReadings(ALog);
end;

function NewNodeSwarmScene: TDemoScene;
begin
  Result := TNodeSwarmScene.Create;
end;

end.
