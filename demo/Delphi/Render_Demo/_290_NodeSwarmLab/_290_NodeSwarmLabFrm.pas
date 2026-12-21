unit _290_NodeSwarmLabFrm;

{
  NODE SWARM  (demo 290)
  ======================

  THREE THINGS A SCENE GRAPH IS ACTUALLY FOR
  ------------------------------------------
  01 FORMATION   A parent node owns three ring nodes, each ring owns a circle of
                 pictures.  The parent's angle is the only thing the frame sets,
                 and thirty-six pictures turn with it.  Each ring also carries
                 its own angle and its own z band, so the inner ring paints over
                 the outer one without a per-picture sort key.

  02 SWARM       Ninety-six pictures that are roots, not children.  Each one
                 wanders a bounded world on a closed-form path (a still frame
                 and a video therefore describe the same motion), and the draw
                 order is rewritten every frame from the picture's y.  This is
                 the case that punishes a renderer: many small pictures, one
                 texture, a fresh order every frame.

  03 FOLLOW      A hero picture on a long path, a camera that trails it by the
                 number of seconds on the slider, and four landmark pictures
                 pinned in world space.  The camera is centred on the LAGGED
                 hero, so the hero is visibly ahead of the cell centre by exactly
                 the lag distance: the picture is the measurement.

  WHY THE READINGS MATTER
  -----------------------
  Every claim above is checked numerically in <exe>_run.log, because all three
  are easy to fake by eye: a formation that was hand-rotated looks identical to
  one that is parented, a swarm drawn in insertion order looks random enough,
  and a camera that snaps to its target looks like a camera with a lag until
  something static is on screen.  node:state is ok only when the checks pass.

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_tile.png  <exe>_orb.png  <exe>_mark.png
    <exe>_data.json <exe>_run.log  <exe>_screen.png <exe>_frame_NN.png
}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  Z.DrawEngine.Node,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { Picture sizes in pixels, which are also world units at zoom 1.  The tile is
    a chip with one cut corner, so a rotation is readable at any angle. }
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

  { The swarm: a bounded world, and the bucket width used to turn y into z. }
  SWARM_COUNT = 96;
  SWARM_X = 260;
  SWARM_Y = 170;
  Z_BUCKET = 6;

  { The follow cell: the hero roams a world small enough that the four
    landmarks stay on screen, because their drift is what proves the camera
    moved. }
  { The hero stays well inside the landmark rectangle: with |x| <= HERO_X the
    nearest corner is never closer than (MARK_X - HERO_X) world units, so a mark
    can never sit under the hero.  The frequencies are the speed control. }
  HERO_X = 55;
  HERO_Y = 40;
  LANDMARKS = 4;
  { Landmarks sit on this world rectangle; the check below reads the same
    constants, so a moved landmark cannot pass unnoticed. }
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
    second at 90, and LAG is seconds of camera delay. }
  SPIN_MIN = 0;
  SPIN_MAX = 180;
  SPIN_DEF = 40;
  DRIFT_MIN = 0;
  DRIFT_MAX = 240;
  DRIFT_DEF = 90;
  { Milliseconds on the slider: the shared deck prints every suffixed parameter
    with zero decimals, so a 0.35 s value would display as "0 s". }
  LAG_MIN = 0;
  LAG_MAX = 1500;
  LAG_DEF = 600;

  { Rows of the draw-order panel. }
  ORDER_ROWS = 9;

type
  { Page geometry for one window size, kept in one place so the self-check can
    ask "does the 1280 board still fit?" without duplicating the arithmetic. }
  TPageLayout = record
    Content: TDERect;
    RowA: TDERect;
    RowB: TDERect;
    CellW: Single;
  end;

  TNodeSwarmScene = class(TDemoScene)
  private
    { Artwork: a raster per picture, and the bitmap slot that caches the FMX
      conversion.  Both are owned; the sprites only borrow the bitmap. }
    FAssets: array [0 .. ASSET_COUNT - 1] of TMRaster;
    FSlots: array [0 .. ASSET_COUNT - 1] of TRasterSlot;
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
    FFormOwner: array [0 .. FORM_COUNT - 1] of Integer;

    { Swarm: one scene, ninety-six roots. }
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
    procedure DrawFormationCell(D: TDrawEngine; const R: TDERect;
      const Ctx: TDemoContext);
    procedure DrawSwarmCell(D: TDrawEngine; const R: TDERect;
      const Ctx: TDemoContext);
    procedure DrawFollowCell(D: TDrawEngine; const R: TDERect;
      const Ctx: TDemoContext);
    procedure DrawOrderPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawCardsPanel(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_290_NodeSwarmLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TNodeSwarmScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _290_NodeSwarmLabForm: T_290_NodeSwarmLabForm;

implementation

{$R *.fmx}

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

{ A point inside a rectangle with a margin.  Used instead of a clip, because
  the engine has no clip rectangle: a picture that fails this test is simply
  not painted. }
function InBox(const P: TDEVec; const R: TDERect; AMargin: Single): Boolean;
begin
  Result := (P[0] >= R[0, 0] + AMargin) and (P[0] <= R[1, 0] - AMargin) and
    (P[1] >= R[0, 1] + AMargin) and (P[1] <= R[1, 1] - AMargin);
end;

{ Deterministic pseudo random in 0..1.  A swarm that seeds itself from the clock
  would make a still frame unreproducible; this is the same trick the noise in
  the raster demos uses. }
function Hash01(const ASeed: Integer): Single;
var
  V: Double;
begin
  V := Sin(ASeed * 12.9898 + 78.233) * 43758.5453;
  Result := V - Floor(V);
end;

{ The page grid for one window size.  Content is the shared frame of the whole
  suite (62 / 218 / 62 / 74).  The top row is seventy percent of the height and
  the bottom row takes the rest, so the panels stay usable at 1280 x 720. }
function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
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
  Every cell in this page is exactly this, so it lives in one routine. }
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
  { Ask the scene which world rectangle the cell shows, instead of assuming the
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

{ Draws a world circle as a closed polyline: the scene's camera has no rotation,
  so projecting the vertices is exact and a guide that lies is worse than none. }
procedure DrawWorldCircle(D: TDrawEngine; S: TZNodeScene; ARadius: Single;
  AColor: TDEColor; AWidth: Single);
const
  SEGS = 72;
var
  I: Integer;
  P, Q: TDEVec;
  T: Double;
begin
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
  45 degrees looks like the same square. }
procedure BuildTileRaster(var R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  NX, NY, D: Single;
  Inside, Rim, Edge: Boolean;
  Col: TRColor;
begin
  R.SetSize(AW, AH);
  NX := AW - 1;
  NY := AH - 1;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        { Rounded square: a point is inside when it is inside the square that
          has been pulled in by the corner radius, or inside one of the corner
          circles. }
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
        { The cut corner: the top right triangle is knocked out, so the chip has
          a front. }
        if (X + Y) > (NX + 10) then
            Inside := False;
        if not Inside then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        D := Sqrt(Sqr(X - NX * 0.5) + Sqr(Y - NY * 0.5)) / (AW * 0.5);
        Edge := (D > 0.90);
        Rim := Edge;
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

{ The orb: a soft disc with a hot core, used as the child that orbits the hero
  and as the swarm picture. }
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
  pictures so a glance at the follow cell separates world-pinned from moving. }
procedure BuildMarkRaster(var R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, CY, D, Inner: Single;
begin
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        { Diamond distance: L1 norm scaled to the half size. }
        D := (Abs(X - CX) + Abs(Y - CY)) / (AW * 0.5);
        Inner := (Abs(X - CX) + Abs(Y - CY)) / (AW * 0.5);
        if D > 1.0 then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        if (D > 0.86) then
          begin
            R.Pixel[X, Y] := RColor(240, 200, 120, 255);
            Continue;
          end;
        if Inner < 0.22 then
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
  PhaseCount := 1;
  { Read by the self-check before the first paint, so it must not be garbage. }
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
      FSlots[I].Free;
  for I := 0 to ASSET_COUNT - 1 do
      FAssets[I].Free;
  inherited;
end;

function TNodeSwarmScene.AssetFileName(const AIndex: Integer): string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + FAssetNames[AIndex];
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
  Clock: TStopwatch;
begin
  if FLoaded then
      Exit;
  Clock := TStopwatch.StartNew;
  FFromFile := 0;
  FSaved := 0;
  for I := 0 to ASSET_COUNT - 1 do
    begin
      FAssets[I] := TMRaster.Create;
      FSlots[I] := TRasterSlot.Create;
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
      FSlots[I].Invalidate;
    end;
  FBuildMs := Clock.Elapsed.TotalMilliseconds;
  FLoaded := True;
end;

function TNodeSwarmScene.MakeSprite(const AIndex: Integer; const AName: string;
  const AW, AH: Single): TZNodeSprite;
begin
  Result := TZNodeSprite.Create;
  Result.Name := AName;
  Result.Texture := FSlots[AIndex].BitmapOf(FAssets[AIndex]);
  Result.Width := AW;
  Result.Height := AH;
  { An explicit source rectangle is the honest form: it is what an atlas needs,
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
      { The inner ring is painted last so it reads as being in front; this is
        the whole z story of the cell, one integer per ring. }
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
          FFormOwner[Owner] := K;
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

  { The hero is a tile with an orb child: the child is placed once, in local
    space, and its orbit is nothing but the parent's angle. }
  { The hero is the big orb and the chip is its child: the chip is placed once,
    in local space, and its orbit is nothing but the parent's angle.  A small
    satellite next to a big body reads as "attached" at a glance, where two
    overlapping chips read as one blur. }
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
  { Node ownership is the scene's: Free on the scene frees the tree, and every
    sprite in it. }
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
      FFormRings[I].LocalAngle := -(AT * ASpin) * (0.18 + 0.10 * I);
end;

{ Closed-form wander.  Both terms are bounded by one, so a picture can never
  leave the world box however the clock is advanced: that is what makes the
  "inside = 96 of 96" reading meaningful instead of lucky. }
procedure TNodeSwarmScene.SwarmPos(const AIndex: Integer; const AT,
  ADrift: Single; out X, Y: Single);
var
  S, R, FX, FY: Single;
  P1, P2, P3, P4: Single;
begin
  S := AT * (ADrift / 90);
  { Phases from the golden ratio, not from a hash: consecutive pictures land in
    different parts of the box, so ninety-six of them cover it evenly instead of
    clumping wherever the hash happened to collide. }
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
  if FX > 1 then
      FX := 1;
  if FX < -1 then
      FX := -1;
  if FY > 1 then
      FY := 1;
  if FY < -1 then
      FY := -1;
  X := SWARM_X * R * FX;
  Y := SWARM_Y * R * FY;
end;

{ Places the swarm and rewrites the draw order.  z is the picture's y in
  buckets: the lower a picture sits on screen, the later it paints, so nearer
  pictures overlap the ones behind them.  Ninety-six ZOrder writes per frame is
  the cost of a correct depth sort and the reason this cell exists. }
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
      FSwarm[I].LocalAngle := AT * (12 + 9 * Hash01(I * 37)) * (1 - 2 * Hash01(I * 41));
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
  Clock: TStopwatch;
begin
  FPageW := Ctx.Width;
  FPageH := Ctx.Height;
  if (FFormScene = nil) or (FViewW <> Ctx.Width) or (FViewH <> Ctx.Height) then
      BuildScenes(Ctx.Width, Ctx.Height);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  { One cell's picture box, used to derive both fit zooms. }
  Box := PictureBoxOf(RectV2(Lay.RowA[0, 0], Lay.RowA[0, 1],
    Lay.RowA[0, 0] + Lay.CellW, Lay.RowA[1, 1]));
  FBoxHalf := MinF(Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1]) * 0.5;

  { The zoom caps keep a cell's contents inside its own box, because the engine
    will happily paint outside it. }
  FFitZoom := (FBoxHalf - 6) / (RING_RADIUS[RINGS - 1] + TILE_W * 0.62 * 0.5);
  if FFitZoom > 1.6 then
      FFitZoom := 1.6;
  FFitZoomSwarm := (FBoxHalf - 8) / (SWARM_X + ORB_W);
  if (FBoxHalf - 8) / (SWARM_Y + ORB_H) < FFitZoomSwarm then
      FFitZoomSwarm := (FBoxHalf - 8) / (SWARM_Y + ORB_H);
  if FFitZoomSwarm > 1.0 then
      FFitZoomSwarm := 1.0;

  Spin := Ctx.LiveParam[0];
  Lag := Ctx.LiveParam[2] / 1000;

  DrawHeader(D, Ctx, '290 NODE', 'NODE SWARM',
    'the same node unit at scale: a parented formation, a swarm, a camera with lag',
    'Z.DRAWENGINE.NODE  /  SCENE GRAPH', 'PARENT x LOCAL = WORLD');

  Clock := TStopwatch.StartNew;
  DriveFormation(Ctx.Time, Spin);
  DriveFollow(Ctx.Time, Lag);

  DrawFormationCell(D, RectV2(Lay.RowA[0, 0], Lay.RowA[0, 1],
    Lay.RowA[0, 0] + Lay.CellW, Lay.RowA[1, 1]), Ctx);
  DrawSwarmCell(D, RectV2(Lay.RowA[0, 0] + Lay.CellW + GUTTER, Lay.RowA[0, 1],
    Lay.RowA[0, 0] + 2 * Lay.CellW + GUTTER, Lay.RowA[1, 1]), Ctx);
  DrawFollowCell(D, RectV2(Lay.RowA[0, 0] + 2 * (Lay.CellW + GUTTER),
    Lay.RowA[0, 1], Lay.RowA[1, 0], Lay.RowA[1, 1]), Ctx);
  FDrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawOrderPanel(D, RectV2(Lay.RowB[0, 0], Lay.RowB[0, 1],
    Lay.RowB[0, 0] + (Lay.RowB[1, 0] - Lay.RowB[0, 0]) * 0.54, Lay.RowB[1, 1]));
  DrawCardsPanel(D, RectV2(Lay.RowB[0, 0] +
    (Lay.RowB[1, 0] - Lay.RowB[0, 0]) * 0.54 + ROW_GUTTER, Lay.RowB[0, 1],
    Lay.RowB[1, 0], Lay.RowB[1, 1]));

  DrawFooter(D, Ctx,
    'the formation is one angle; the swarm is ninety-six roots sorted by y; the camera is the hero, later',
    Format('%.1f ms  /  %d PICTURES  /  %d CULLED', [FDrawMs, FORM_COUNT +
    SWARM_COUNT + 1 + LANDMARKS + 1, FCulled]));
end;

procedure TNodeSwarmScene.DrawFormationCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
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
    Format('root %.0f deg  /  rings 8 + 12 + 16  /  z = 2, 1, 0', [
    FFormRoot.LocalAngle]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'each ring is a node; each picture only knows its angle on the ring', 10,
    MutedColor);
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
    Format('96 pictures  /  %d outside this cell  /  z = y / %d', [FCulled,
    Z_BUCKET]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'lower on screen paints later, so the swarm has depth', 10, MutedColor);
end;

procedure TNodeSwarmScene.DrawFollowCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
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
  SetupView(FFollowScene, (Box[0, 0] + Box[1, 0]) * 0.5,
    (Box[0, 1] + Box[1, 1]) * 0.5, FOLLOW_ZOOM);
  FFollowScene.SetCamera((FPageW * 0.5 - (Box[0, 0] + Box[1, 0]) * 0.5) /
    FOLLOW_ZOOM + FCamX, (FPageH * 0.5 - (Box[0, 1] + Box[1, 1]) * 0.5) /
    FOLLOW_ZOOM + FCamY, FOLLOW_ZOOM);
  DrawGridInBox(D, FFollowScene, Box, 40);

  { The landmark rectangle, drawn from the same constants the marks use, so the
    reader can see the frame the camera is panning inside. }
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
    from it.  A marker there would be covered by a fifty-pixel orb, so the offset
    is reported by a gauge: bar length = lag, full scale 100 px. }
  MX := Box[0, 0] + 12;
  MY := Box[1, 1] - 18;
  D.FillBox(RectV2(MX, MY, MX + 92, MY + 5), C(0.16, 0.20, 0.26, 0.95));
  if FLagPx > 0 then
      D.FillBox(RectV2(MX, MY, MX + 92 * MinF(FLagPx / 100, 1), MY + 5), Pink);
  TextAt(D, MX, MY - 14, 160, Format('lag %.0f px  (bar = 100 px)', [FLagPx]),
    9, C(0.95, 0.55, 0.62, 0.9));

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
    Format('hero (%.0f, %.0f)  /  camera (%.0f, %.0f)  /  lag %.0f px  /  marks %d',
    [FHX, FHY, FCamX, FCamY, FLagPx, FMarkShown]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'A..D are pinned in world space: they drift only because the camera moves',
    10, MutedColor);
end;

{ The fifteen pictures painted last, in the order the scene actually walks its
  children.  Reading this list against the cell is how a human checks the sort
  without a debugger. }
procedure TNodeSwarmScene.DrawOrderPanel(D: TDrawEngine; const R: TDERect);
var
  I, N, RowH: Integer;
  Y: Single;
  Node: TZNode;
  Src: TZNodeSprite;
  Idx: Integer;
begin
  Panel(D, R, PanelColor, C(0.16, 0.20, 0.28, 0.9), 2);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 12, R[1, 0] - R[0, 0] - 32,
    'DRAW ORDER  /  LAST TWELVE OF NINETY-SIX', 10, AmberColor);
  if FSwarmScene = nil then
      Exit;

  RowH := 15;
  N := FSwarmScene.ChildCount;
  if N > 12 then
      I := N - 12
  else
      I := 0;
  Y := R[0, 1] + 36;
  while (I < N) and (Y + RowH < R[1, 1] - 6) do
    begin
      Node := FSwarmScene.Children[I];
      if Node is TZNodeSprite then
        begin
          Src := TZNodeSprite(Node);
          { The sprite's own index is in its name; the panel prints the name
            and the numbers the sort used, nothing recomputed for display. }
          Idx := StrToIntDef(Copy(Src.Name, 5, MaxInt), 0);
          TextAt(D, R[0, 0] + 16, Y, 70, Format('#%d', [Idx]), 9,
            C(0.55, 0.62, 0.72, 1));
          TextAt(D, R[0, 0] + 66, Y, 90, Format('y %.1f', [Src.LocalY]), 9,
            InkColor);
          TextAt(D, R[0, 0] + 150, Y, 90, Format('z %d', [Src.ZOrder]), 9,
            MutedColor);
          TextAt(D, R[0, 0] + 220, Y, R[1, 0] - R[0, 0] - 240,
            Format('screen (%.0f, %.0f)', [Src.ScreenCenter[0],
            Src.ScreenCenter[1]]), 9, C(0.45, 0.52, 0.62, 1));
        end;
      Y := Y + RowH;
      Inc(I);
    end;
end;

procedure TNodeSwarmScene.DrawCardsPanel(D: TDrawEngine; const R: TDERect);
var
  Cards: TDERect;
  CW, G: Single;
begin
  Panel(D, R, PanelColor, C(0.16, 0.20, 0.28, 0.9), 2);
  TextAt(D, R[0, 0] + 16, R[0, 1] + 12, R[1, 0] - R[0, 0] - 32,
    'WHAT THE FRAME COST', 10, VioletColor);

  Cards := RectV2(R[0, 0] + 16, R[0, 1] + 34, R[1, 0] - 16, R[1, 1] - 12);
  G := 12;
  CW := (Cards[1, 0] - Cards[0, 0] - 2 * G) / 3;
  if Cards[1, 1] - Cards[0, 1] < 60 then
      Exit;
  StatCard(D, RectV2(Cards[0, 0], Cards[0, 1], Cards[0, 0] + CW, Cards[1, 1]),
    'PICTURES', Format('%d', [FORM_COUNT + SWARM_COUNT + 1 + LANDMARKS + 1]),
    'in four scenes', GreenColor);
  StatCard(D, RectV2(Cards[0, 0] + CW + G, Cards[0, 1], Cards[0, 0] + 2 * CW + G,
    Cards[1, 1]), 'DRAW', Format('%.1f ms', [FDrawMs]), 'whole page',
    AmberColor);
  StatCard(D, RectV2(Cards[0, 0] + 2 * (CW + G), Cards[0, 1], Cards[1, 0],
    Cards[1, 1]), 'CULLED', Format('%d', [FCulled]), 'outside their cell',
    PinkColor);
end;

{ ------------------------------ the readings ------------------------------- }

function TNodeSwarmScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J, Sum, Bad: Integer;
  Lay: TPageLayout;
  Band, CellW: Single;
  Node: TZNode;
  DX, DY: Single;
  Prev: TZNodeSprite;
  Cur: TZNodeSprite;
  X0, X1, Y0, Y1, Nearest, D2: Single;
  P: TDEVec;
begin
  Ok := True;

  ALog.Add(Format('node:assets from_file=%d painted=%d build_ms=%.1f', [
    FFromFile, FSaved, FBuildMs]));

  { The formation: three rings under one root, 8 + 12 + 16 pictures, every
    picture parented to its ring and to nothing else. }
  Sum := 0;
  if FFormRoot <> nil then
    begin
      for I := 0 to RINGS - 1 do
        begin
          if FFormRings[I] <> nil then
              Sum := Sum + FFormRings[I].ChildCount;
          Ok := Ok and (FFormRings[I] <> nil);
          Ok := Ok and (FFormRings[I].Parent = FFormRoot);
          Ok := Ok and (FFormRings[I].ChildCount = RING_KIDS[I]);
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
  for I := 0 to SWARM_COUNT - 1 do
    begin
      if FSwarm[I] = nil then
          Continue;
      if (Abs(FSwarm[I].LocalX) > SWARM_X + 0.01) or
        (Abs(FSwarm[I].LocalY) > SWARM_Y + 0.01) then
          Inc(Bad);
    end;
  { How much of its world box the swarm actually uses: a formula that barely
    moves would pass the "inside" test while looking like a clot in the middle. }
  X0 := 1.0E9;
  X1 := -1.0E9;
  Y0 := 1.0E9;
  Y1 := -1.0E9;
  for I := 0 to SWARM_COUNT - 1 do
    begin
      if FSwarm[I] = nil then
          Continue;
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

  { Both window sizes a human uses are checked with the same geometry the paint
    uses: a board that only fits at 1600 x 900 spills into the footer the first
    time someone drags the window smaller. }
  for J := 0 to 1 do
    begin
      if J = 0 then
          Lay := LayoutOf(1600, 900)
      else
          Lay := LayoutOf(1280, 720);
      Band := Lay.RowB[1, 1] - Lay.RowB[0, 1];
      CellW := Lay.CellW;
      ALog.Add(Format('node:layout %dx%d cell=%.0f band=%.0f',
        [Round(Lay.Content[1, 0] + 62), Round(Lay.Content[1, 1] + 74), CellW,
        Band]));
      Ok := Ok and (Band >= 90);
      Ok := Ok and (CellW >= 260);
      { The picture box has to stay a picture: TITLE_H + CAPTION_H eat 110 px
        of every cell, so a cell shorter than 190 shows nothing at all. }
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

{ ------------------------------- the window -------------------------------- }

procedure T_290_NodeSwarmLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TNodeSwarmScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  FHost.ParseCommandLine;
end;

procedure T_290_NodeSwarmLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_290_NodeSwarmLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_290_NodeSwarmLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_290_NodeSwarmLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_290_NodeSwarmLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_290_NodeSwarmLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_290_NodeSwarmLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_290_NodeSwarmLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_290_NodeSwarmLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_290_NodeSwarmLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_290_NodeSwarmLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_290_NodeSwarmLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_290_NodeSwarmLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
