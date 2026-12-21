unit _288_SceneNodeLabFrm;

{
  SCENE NODE LAB  (demo 288)
  ==========================

  WHAT THE USER ASKED FOR, AND WHAT THIS PAGE IS
  ----------------------------------------------
  "A picture turning on screen, with child parts bound to it" is exactly the
  problem a scene graph exists to solve.  So this page draws one ship that
  spins, and then proves that nothing about the parts is special:

      Scene (camera)
        Ship                    local angle = time * spin
          Hull                  the picture the user sees turning
          Nozzle_L / Nozzle_R   plumes, pulsing on their own local scale
          Turret_L / Turret_R   local angle = aim - ship angle, so they
            Barrel_L / Barrel_R   counter-rotate to keep aiming at the world
            Muzzle_L / Muzzle_R   a point, no pixels, used to spawn shots
        Drone                   orbits in world space
          DroneHull             a second scripted picture
          DroneRing             a child that spins inside its parent
        Shots                   ten sprites flying in WORLD space
        Shot_00 .. Shot_09      spawned from a muzzle, keep their own heading

  WHY THE TREE AND NOT SIX HAND-WRITTEN COSINES
  ---------------------------------------------
  With immediate drawing every part recomputes its own position, so a spinning
  hull has to drag its plumes, turrets and muzzle points along by hand, and one
  wrong unit (degrees against radians) silently puts a plume under the ship.
  Here a node owns a LOCAL transform only.  Its world transform is
  parent.World * local, cached, and any change drops the cache down the
  subtree, so "parent moves, children follow" is automatic.

  THE ARITHMETIC THAT IS CHECKED (not asserted)
  ---------------------------------------------
  The page recomputes the muzzle position a second time with plain sin/cos, in
  a different order, from the same node angles, and prints the difference:

      muzzle = ship.R(a) * ( turretLocal + turret.R(t) * (MUZZLE_LX, 0) )

  That number has to be zero to four decimals for eight ship angles times three
  turret angles.  The same idea validates the nozzle chain with a translated
  parent, the screen mapping (ScreenCenter against WorldToScreen), the z sort,
  hit testing and culling.  All of it is written to <exe>_run.log.

  THE TWO FACTS THIS ENGINE FORCES ON THE PAGE
  --------------------------------------------
  * TDrawEngine has no clip rectangle, so the flying pictures are retired by
    the PAGE: a sprite that leaves the stage box is hidden, and the box is
    converted to world units through the camera instead of guessed.
  * Every sprite must be given Alpha, Width, Height and an explicit Source
    rectangle.  A sprite with no Source passes its destination rectangle as the
    source and samples the wrong corner of the sheet.

  READINGS (written to <exe>_run.log)
    node:atlas    the sheet and where it came from
    node:tree     nodes, sprites, shots in flight
    node:spin     nozzle chain against plain trig, translated parent
    node:muzzle   muzzle point against plain trig, 24 transform pairs
    node:screen   ScreenCenter against WorldToScreen
    node:zorder   children sorted by z, and the hit test that follows it
    node:hit      hit test on the ship subtree
    node:cull     inside/outside visibility by bound radius
    node:detach   a child re-parented keeps its world position
    node:scale    a sprite size under the camera zoom
    node:draw     milliseconds and sprite count per frame
    node:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_atlas.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$POINTERMATH ON}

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
  System.StrUtils,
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
  { The atlas: five parts of one ship in one sheet, so the exe brings one file.
    Every sprite reads a sub rectangle of it through its Source property. }
  ATLAS_W = 192;
  ATLAS_H = 64;

  HULL_SX = 0;
  HULL_SY = 0;
  HULL_SW = 96;
  HULL_SH = 48;

  FLAME_SX = 96;
  FLAME_SY = 0;
  FLAME_SW = 32;
  FLAME_SH = 16;

  TURRET_SX = 96;
  TURRET_SY = 24;
  TURRET_SW = 24;
  TURRET_SH = 24;

  SHOT_SX = 128;
  SHOT_SY = 24;
  SHOT_SW = 12;
  SHOT_SH = 12;

  RING_SX = 144;
  RING_SY = 0;
  RING_SW = 48;
  RING_SH = 48;

  { Rig dimensions in WORLD units.  Zoom 1 puts one world unit on one pixel. }
  HULL_W = 130;
  HULL_H = 64;

  NOZZLE_LX = -65;
  NOZZLE_LY = 16;
  FLAME_W = 34;
  FLAME_H = 16;

  TURRET_LX = 12;
  TURRET_LY = 26;
  TURRET_W = 26;
  TURRET_H = 26;
  MUZZLE_LX = 22;

  DRONE_W = 46;
  DRONE_H = 23;
  RING_W = 40;
  RING_H = 40;

  SHOT_W = 14;
  SHOT_H = 14;

  { World radius of the drone orbit and of the aim target.  Both are small on
    purpose: the stage cell is 318 px wide at 1600 and zoom 1.5 must still keep
    every picture inside it. }
  ORBIT_R = 82;
  TARGET_R = 84;
  SHOT_SPEED_DEFAULT = 170;

  SHOT_SLOTS = 10;
  SPAWN_DT = 0.34;
  SHOT_LIFE = 2.4;
  CULL_MARGIN = 12;

  { Page grid, shared with 282 .. 287. }
  CELLS = 4;
  GUTTER = 20;
  CELL_INSET = 48;
  TITLE_H = 54;
  CAPTION_H = 56;
  ROW_GUTTER = 16;

  SPIN_MIN = 0;
  SPIN_MAX = 180;
  SPIN_DEFAULT = 60;

  ZOOM_MIN = 0.70;
  ZOOM_MAX = 1.50;
  ZOOM_DEFAULT = 1.00;

  SHOTV_MIN = 60;
  SHOTV_MAX = 300;
  SHOTV_DEFAULT = SHOT_SPEED_DEFAULT;

  { Shapes of the atlas painter, so one sampler can serve all five parts. }
  SH_HULL = 0;
  SH_FLAME = 1;
  SH_TURRET = 2;
  SH_SHOT = 3;
  SH_RING = 4;

type
  { One flying picture as the page sees it.  The node carries the same numbers;
    this copy is what the shot table prints, so the table cannot disagree with
    the sprite it describes. }
  TShotView = record
    Active: Boolean;
    Age: Single;
    X, Y: Single;
    Deg: Single;
  end;

  TSceneNodeLab = class(TDemoScene)
  private
    FAtlas: TMRaster;
    FSlot: TRasterSlot;
    FBmp: TBitmap;
    FBuilt: Boolean;
    FFromFile: Boolean;
    FSaved: Boolean;
    FBuildMs: Double;
    FPaintMs: Double;
    FTime: Single;
    FSpinDeg: Single;
    FZoom: Single;
    FShotSpeed: Single;
    FStageBox: TDERect;
    FWorldBox: TDERect;
    FScene: TZNodeScene;
    FShip: TZNode;
    FHull: TZNodeSprite;
    FNozzle: array [0 .. 1] of TZNodeSprite;
    FTurret: array [0 .. 1] of TZNode;
    FBarrel: array [0 .. 1] of TZNodeSprite;
    FMuzzle: array [0 .. 1] of TZNode;
    FDrone: TZNode;
    FDroneHull: TZNodeSprite;
    FDroneRing: TZNodeSprite;
    FShotsRoot: TZNode;
    FShots: array [0 .. SHOT_SLOTS - 1] of TZNodeSprite;
    FShotView: array [0 .. SHOT_SLOTS - 1] of TShotView;
    FActiveShots: Integer;
    FNodes: Integer;
    FSprites: Integer;
    FChainErr: Single;
    FMuzzleErr: Single;
    FHitName: string;
    FHitOk: Boolean;
    procedure EnsureAtlas;
    function AtlasFileName: string;
    procedure BuildScene;
    procedure AssignTextures;
    function ShipAngleAt(const T: Single): Single;
    function TurretLocalDeg(const T: Single; const I: Integer): Single;
    function TargetPoint(const T: Single; const I: Integer; out X, Y: Single): Boolean;
    function TurretPivot(const AShipDeg: Single; const I: Integer; out X, Y: Single): Boolean;
    procedure MuzzleWorld(const AShipDeg, ATurretLocalDeg: Single; const I: Integer;
      out PX, PY, PDeg: Single);
    procedure UpdateScene(const T: Single);
    function PanelHead(D: TDrawEngine; const R: TDERect; const ATitle, ANote: string;
      Accent: TDEColor): TDERect;
    procedure DrawStageCell(D: TDrawEngine; const R: TDERect; const Ctx: TDemoContext);
    procedure DrawRigCell(D: TDrawEngine; const R: TDERect);
    procedure DrawTreeCell(D: TDrawEngine; const R: TDERect);
    procedure DrawProbeCell(D: TDrawEngine; const R: TDERect);
    procedure DrawMatrixPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawShotPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawNotesPanel(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_288_SceneNodeLabForm = class(TForm)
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
    FScene: TSceneNodeLab;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _288_SceneNodeLabForm: T_288_SceneNodeLabForm;

implementation

{$R *.fmx}

{ ------------------------------- small maths ------------------------------ }

{ "ok" or "bad" for a log line: the report should not print True. }
function OkStr(const B: Boolean): string;
begin
  if B then
      Result := 'ok'
  else
      Result := 'bad';
end;

{ Degrees to the range [0, 360).  Everything on this page is degrees, matching
  TZNodeMatrix.Compose and TDE4V.Angle: positive is clockwise on screen. }
function Wrap360(const A: Single): Single;
begin
  Result := A - Floor(A / 360) * 360;
end;

{ Degrees to the range (-180, 180].  A turret local angle must be the shortest
  rotation, otherwise the barrel spins the long way around every lap. }
function Wrap180(const A: Single): Single;
begin
  Result := Wrap360(A);
  if Result > 180 then
      Result := Result - 360;
end;

function DegOf(const ARad: Single): Single;
begin
  Result := ARad * 180 / Pi;
end;

{ How many nodes in the subtree actually carry a picture.  Counted instead of
  hard coded, so a sprite added to the rig cannot silently leave the headline
  number behind. }
function CountSpritesOf(const N: TZNode): Integer;
var
  I: Integer;
begin
  Result := 0;
  if N is TZNodeSprite then
      Result := 1;
  for I := 0 to N.ChildCount - 1 do
      Result := Result + CountSpritesOf(N.Children[I]);
end;

function RadOf(const ADeg: Single): Single;
begin
  Result := ADeg * Pi / 180;
end;

{ Which side of the hull slot I sits on: -1 is the upper (negative y) mount, +1
  the lower one.  One function, so the rig, the nodes and the labels cannot
  disagree about which turret is called _L. }
function SideOf(const I: Integer): Single;
begin
  if I = 0 then
      Result := -1
  else
      Result := 1;
end;

{ ------------------------- the atlas, built from code ---------------------- }

{ Inside/outside test for one atlas part, in LOCAL pixel coordinates.  The
  painters sample this 3 x 3 per pixel, so every part gets a soft edge without
  an extra anti alias pass. }
function ShapeCoverage(const AShape: Integer; const PX, PY, AW, AH: Single): Boolean;
var
  NX, NY, DX, DY, R, HH: Single;
begin
  Result := False;
  NX := PX / AW;
  NY := (PY - AH * 0.5) / (AH * 0.5);
  case AShape of
    SH_HULL:
      begin
        if (NX < 0) or (NX > 1) then
            Exit;
        { A delta: widest at the stern, a point at the nose. }
        HH := 0.94 * (1 - Power(NX, 2.6));
        Result := Abs(NY) <= HH;
      end;
    SH_FLAME:
      begin
        if (NX < 0) or (NX > 1) then
            Exit;
        { Tip at x = 0, mouth at x = width. }
        HH := 0.54 * Power(NX, 0.80);
        Result := Abs(NY) <= HH;
      end;
    SH_TURRET:
      begin
        DX := PX - AW * 0.5;
        DY := PY - AH * 0.5;
        if (DX * DX + DY * DY) <= Sqr(AW * 0.33) then
            Exit(True);
        Result := (PX >= AW * 0.5) and (PX <= AW - 0.5) and (Abs(DY) <= AH * 0.16);
      end;
    SH_SHOT:
      begin
        DX := PX - AW * 0.5;
        DY := PY - AH * 0.5;
        Result := (DX * DX + DY * DY) <= Sqr(AW * 0.5);
      end;
    SH_RING:
      begin
        DX := PX - AW * 0.5;
        DY := PY - AH * 0.5;
        R := Sqrt(DX * DX + DY * DY) / (AW * 0.5);
        Result := (R >= 0.62) and (R <= 0.92);
      end;
  end;
end;

{ Paints one part into the atlas at (OX, OY) with the soft edge above.  Alpha is
  the point of this function: a sprite that is a black rectangle on screen means
  the sheet lost its alpha channel, and this is where that decision is made. }
procedure PaintShape(R: TMRaster; const AShape, OX, OY, AW, AH: Integer);
var
  X, Y, SU, SV, Inside: Integer;
  Cov, NX, T, DX, DY, Rr, R_, G_, B_, A_: Single;
begin
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        Inside := 0;
        for SV := 0 to 2 do
          for SU := 0 to 2 do
            if ShapeCoverage(AShape, X + (SU + 0.5) / 3, Y + (SV + 0.5) / 3, AW, AH) then
                Inc(Inside);
        if Inside = 0 then
          begin
            R.Pixel[OX + X, OY + Y] := RColor(0, 0, 0, 0);
            Continue;
          end;

        Cov := Inside / 9;
        NX := (X + 0.5) / AW;
        DX := (X + 0.5) - AW * 0.5;
        DY := (Y + 0.5) - AH * 0.5;
        R_ := 0;
        G_ := 0;
        B_ := 0;
        A_ := Cov;

        case AShape of
          SH_HULL:
            begin
              T := NX;
              R_ := 0.14 + 0.44 * T;
              G_ := 0.20 + 0.50 * T;
              B_ := 0.28 + 0.60 * T;
              { Dorsal line, so rotation is obvious even when the ship is edge on. }
              if Abs(DY) < AH * 0.035 then
                begin
                  R_ := R_ + 0.20;
                  G_ := G_ + 0.18;
                  B_ := B_ + 0.12;
                end;
              { Cockpit: an asymmetric landmark, so a mirror cannot hide. }
              DX := (X + 0.5) - AW * 0.62;
              if (DX * DX + DY * DY) <= Sqr(AW * 0.055) then
                begin
                  R_ := 1.00;
                  G_ := 0.72;
                  B_ := 0.30;
                end;
            end;
          SH_FLAME:
            begin
              T := NX;
              R_ := 1.00;
              G_ := 0.44 + 0.50 * T;
              B_ := 0.10 + 0.60 * T * T;
              { The tail of a plume fades out instead of ending in a hard line. }
              A_ := Cov * (0.18 + 0.82 * T);
            end;
          SH_TURRET:
            begin
              Rr := Sqrt(DX * DX + DY * DY) / (AW * 0.5);
              if Rr < 0.58 then
                begin
                  R_ := 0.20;
                  G_ := 0.26;
                  B_ := 0.34;
                end
              else
                begin
                  R_ := 0.72;
                  G_ := 0.80;
                  B_ := 0.90;
                end;
              if (Rr > 0.92) and (Rr < 1.02) then
                begin
                  R_ := 0.55;
                  G_ := 0.85;
                  B_ := 1.00;
                end;
            end;
          SH_SHOT:
            begin
              Rr := Sqrt(DX * DX + DY * DY) / (AW * 0.5);
              R_ := 1.00;
              G_ := 0.88 - 0.55 * Rr;
              B_ := 0.62 - 0.50 * Rr;
              A_ := Cov * Power(Max(0, 1 - Rr), 0.55);
            end;
          SH_RING:
            begin
              R_ := 0.35;
              G_ := 0.85;
              B_ := 1.00;
              A_ := Cov * 0.85;
            end;
        end;

        R.Pixel[OX + X, OY + Y] := RColor(ClampByte(Round(R_ * 255)),
          ClampByte(Round(G_ * 255)), ClampByte(Round(B_ * 255)),
          ClampByte(Round(A_ * 255)));
      end;
end;

{ The whole sheet.  Parts are laid out so a reader can see them: the ship and
  the ring on top, the small hardware below. }
procedure BuildAtlasRaster(R: TMRaster);
begin
  R.SetSize(ATLAS_W, ATLAS_H);
  PaintShape(R, SH_RING, RING_SX, RING_SY, RING_SW, RING_SH);
  PaintShape(R, SH_HULL, HULL_SX, HULL_SY, HULL_SW, HULL_SH);
  PaintShape(R, SH_FLAME, FLAME_SX, FLAME_SY, FLAME_SW, FLAME_SH);
  PaintShape(R, SH_TURRET, TURRET_SX, TURRET_SY, TURRET_SW, TURRET_SH);
  PaintShape(R, SH_SHOT, SHOT_SX, SHOT_SY, SHOT_SW, SHOT_SH);
end;

{ ------------------------------- the scene -------------------------------- }

constructor TSceneNodeLab.Create;
begin
  Meta.FileBase := '_288_SceneNodeLab';
  Meta.Title := 'SCENE NODE LAB';
  Meta.Subtitle := 'a picture that turns, the parts bound to it, and the shots they fire';
  Meta.Description := 'Z.DrawEngine.Node: parent-child transforms, z order, culling, hit tests';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'SPIN', SPIN_MIN, SPIN_MAX, SPIN_DEFAULT, ' deg/s');
  SetLiveParamSpec(1, 'ZOOM', ZOOM_MIN, ZOOM_MAX, ZOOM_DEFAULT, ' x');
  SetLiveParamSpec(2, 'SHOT', SHOTV_MIN, SHOTV_MAX, SHOTV_DEFAULT, ' px/s');
  PhaseCount := 1;

  FSpinDeg := SPIN_DEFAULT;
  FZoom := ZOOM_DEFAULT;
  FShotSpeed := SHOTV_DEFAULT;

  FAtlas := TMRaster.Create;
  FSlot := TRasterSlot.Create;
  BuildScene;
end;

destructor TSceneNodeLab.Destroy;
begin
  FScene.Free;
  FSlot.Free;
  FAtlas.Free;
  inherited;
end;

{ The tree is built once.  Textures are attached later (EnsureAtlas), because
  the sheet may have to be painted and saved first. }
procedure TSceneNodeLab.BuildScene;

  function NewSprite(const AName: string; const ASX, ASY, ASW, ASH: Integer;
    const AW, AH: Single; const AParent: TZNode; const AZ: Integer): TZNodeSprite;
  begin
    Result := TZNodeSprite.Create;
    Result.Name := AName;
    Result.Source := RectV2(ASX, ASY, ASX + ASW, ASY + ASH);
    Result.HasSource := True;
    Result.Width := AW;
    Result.Height := AH;
    { A sprite starts with Alpha = 0: without this line every picture is
      invisible and the page blames the engine. }
    Result.Alpha := 1.0;
    Result.ZOrder := AZ;
    AParent.Add(Result);
  end;

var
  I: Integer;
begin
  FScene := TZNodeScene.Create;
  FScene.Name := 'scene';
  FScene.SetViewport(1600, 900);

  FShip := TZNode.Create;
  FShip.Name := 'Ship';
  FScene.Add(FShip);

  { Plumes sit behind the hull: negative z inside the same parent. }
  for I := 0 to 1 do
    begin
      FNozzle[I] := NewSprite('Nozzle_L', FLAME_SX, FLAME_SY, FLAME_SW, FLAME_SH,
        FLAME_W, FLAME_H, FShip, -1);
      if I = 1 then
          FNozzle[I].Name := 'Nozzle_R';
      FNozzle[I].LocalX := NOZZLE_LX;
      FNozzle[I].LocalY := NOZZLE_LY * SideOf(I);
    end;

  FHull := NewSprite('Hull', HULL_SX, HULL_SY, HULL_SW, HULL_SH,
    HULL_W, HULL_H, FShip, 0);

  for I := 0 to 1 do
    begin
      FTurret[I] := TZNode.Create;
      FTurret[I].Name := 'Turret_L';
      if I = 1 then
          FTurret[I].Name := 'Turret_R';
      FTurret[I].LocalX := TURRET_LX;
      FTurret[I].LocalY := TURRET_LY * SideOf(I);
      FTurret[I].ZOrder := 2;
      FShip.Add(FTurret[I]);

      FBarrel[I] := NewSprite('Barrel_L', TURRET_SX, TURRET_SY, TURRET_SW,
        TURRET_SH, TURRET_W, TURRET_H, FTurret[I], 0);
      if I = 1 then
          FBarrel[I].Name := 'Barrel_R';

      FMuzzle[I] := TZNode.Create;
      FMuzzle[I].Name := 'Muzzle_L';
      if I = 1 then
          FMuzzle[I].Name := 'Muzzle_R';
      FMuzzle[I].LocalX := MUZZLE_LX;
      FTurret[I].Add(FMuzzle[I]);
    end;

  FDrone := TZNode.Create;
  FDrone.Name := 'Drone';
  FDrone.ZOrder := 5;
  FScene.Add(FDrone);

  FDroneRing := NewSprite('DroneRing', RING_SX, RING_SY, RING_SW, RING_SH,
    RING_W, RING_H, FDrone, -1);
  FDroneRing.Alpha := 0.6;

  FDroneHull := NewSprite('DroneHull', HULL_SX, HULL_SY, HULL_SW, HULL_SH,
    DRONE_W, DRONE_H, FDrone, 0);

  { Shots live in world space: they are children of a plain node at the origin,
    not of a turret, so a turning ship cannot drag a fired round along. }
  FShotsRoot := TZNode.Create;
  FShotsRoot.Name := 'Shots';
  FShotsRoot.ZOrder := 10;
  FScene.Add(FShotsRoot);

  for I := 0 to SHOT_SLOTS - 1 do
    begin
      FShots[I] := NewSprite('Shot_' + IntToStr(I), SHOT_SX, SHOT_SY, SHOT_SW,
        SHOT_SH, SHOT_W, SHOT_H, FShotsRoot, 0);
      FShots[I].Visible := False;
      FShotView[I].Active := False;
      FShotView[I].Age := 0;
      FShotView[I].X := 0;
      FShotView[I].Y := 0;
      FShotView[I].Deg := 0;
    end;
end;

function TSceneNodeLab.AtlasFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + '_atlas.png';
end;

{ The sheet is an asset: a file beside the exe wins, otherwise the generator
  paints it and writes it out, so the folder documents itself. }
procedure TSceneNodeLab.EnsureAtlas;
var
  F: string;
  Clock: TStopwatch;
begin
  if FBuilt then
      Exit;
  Clock := TStopwatch.StartNew;
  F := AtlasFileName;
  FFromFile := False;
  if FileExists(F) then
    begin
      try
        FAtlas.LoadFromFile(F);
        FFromFile := (FAtlas.Width = ATLAS_W) and (FAtlas.Height = ATLAS_H);
      except
        FFromFile := False;
      end;
    end;
  FSaved := False;
  if not FFromFile then
    begin
      BuildAtlasRaster(FAtlas);
      try
        FAtlas.SaveToFile(F);
        FSaved := True;
      except
        { A read only folder must not stop the page from drawing. }
        FSaved := False;
      end;
    end;
  FAtlas.ReadyBits;
  FSlot.Invalidate;
  FBmp := FSlot.BitmapOf(FAtlas);
  AssignTextures;
  FBuildMs := Clock.Elapsed.TotalMilliseconds;
  FBuilt := True;
end;

{ One bitmap, many sprites: the sheet is shared and no node owns it. }
procedure TSceneNodeLab.AssignTextures;
var
  I: Integer;
begin
  if FBmp = nil then
      Exit;
  FHull.Texture := FBmp;
  FDroneHull.Texture := FBmp;
  FDroneRing.Texture := FBmp;
  for I := 0 to 1 do
    begin
      FNozzle[I].Texture := FBmp;
      FBarrel[I].Texture := FBmp;
    end;
  for I := 0 to SHOT_SLOTS - 1 do
      FShots[I].Texture := FBmp;
end;

{ -------------------------- the analytic motion --------------------------- }

{ Every moving quantity is a pure function of the clock, not of a previous
  frame.  That is what lets the automation path render frame N without having
  rendered frame N-1, and what lets the report check the nodes against a second
  implementation instead of against itself. }

function TSceneNodeLab.ShipAngleAt(const T: Single): Single;
begin
  Result := Wrap360(T * FSpinDeg);
end;

{ Where a turret aims, in world space.  Turret 0 chases a point orbiting the
  ship, turret 1 chases the drone.  Both are targets the reader can see. }
function TSceneNodeLab.TargetPoint(const T: Single; const I: Integer;
  out X, Y: Single): Boolean;
begin
  if I = 0 then
    begin
      X := Cos(T * 0.60) * TARGET_R;
      Y := Sin(T * 0.60) * TARGET_R;
      Result := True;
    end
  else
    begin
      X := Cos(T * 0.85) * ORBIT_R;
      Y := Sin(T * 0.85) * ORBIT_R;
      Result := True;
    end;
end;

{ The turret pivot in world space: the ship's rotation applied to the mount
  offset.  The turret's own angle cannot move its pivot, which is why this needs
  no iteration. }
function TSceneNodeLab.TurretPivot(const AShipDeg: Single; const I: Integer;
  out X, Y: Single): Boolean;
var
  LX, LY, C, S: Single;
begin
  LX := TURRET_LX;
  LY := TURRET_LY * SideOf(I);
  C := Cos(RadOf(AShipDeg));
  S := Sin(RadOf(AShipDeg));
  X := LX * C - LY * S;
  Y := LX * S + LY * C;
  Result := True;
end;

{ The local angle a turret needs so that its world heading points at the
  target.  This is the inverse of the parent transform, and the reason a child
  can aim at the world while sitting on a spinning parent. }
function TSceneNodeLab.TurretLocalDeg(const T: Single; const I: Integer): Single;
var
  PX, PY, TX, TY, DX, DY, Desired: Single;
begin
  TurretPivot(ShipAngleAt(T), I, PX, PY);
  TargetPoint(T, I, TX, TY);
  DX := TX - PX;
  DY := TY - PY;
  Desired := DegOf(ArcTan2(DY, DX));
  Result := Wrap180(Desired - ShipAngleAt(T));
end;

{ Muzzle position and heading from angles only, written in a different order
  than the node chain uses.  The checks compare the two; a sign error in
  TZNodeMatrix.Compose or a swapped multiply order shows up here as a number
  that is not zero. }
procedure TSceneNodeLab.MuzzleWorld(const AShipDeg, ATurretLocalDeg: Single;
  const I: Integer; out PX, PY, PDeg: Single);
var
  LX, LY, MX, MY, C, S, CT, ST: Single;
begin
  LX := TURRET_LX;
  LY := TURRET_LY * SideOf(I);
  CT := Cos(RadOf(ATurretLocalDeg));
  ST := Sin(RadOf(ATurretLocalDeg));
  { Muzzle in turret space, then turret space to ship space, then to world. }
  MX := LX + MUZZLE_LX * CT;
  MY := LY + MUZZLE_LX * ST;
  C := Cos(RadOf(AShipDeg));
  S := Sin(RadOf(AShipDeg));
  PX := MX * C - MY * S;
  PY := MX * S + MY * C;
  PDeg := AShipDeg + ATurretLocalDeg;
end;

{ One frame of scene state.  Nothing is integrated, so a slider drag rewrites
  the same picture instead of drifting away from it. }
procedure TSceneNodeLab.UpdateScene(const T: Single);
var
  I, J, K, Active, Idx: Integer;
  TS, Age, ShipDeg, DroneX, DroneY, PX, PY, PDeg, Pulse, SX, SY, Ex: Single;
  Spd: Single;
  P, M2: TDEVec;
  Hit: TZNode;
begin
  ShipDeg := ShipAngleAt(T);
  FShip.LocalAngle := ShipDeg;

  { Plumes: the pulse is a local scale, and the sprite is re-anchored so the
    mouth of the plume stays on the hull instead of growing into it. }
  for I := 0 to 1 do
    begin
      Pulse := 0.82 + 0.32 * (0.5 + 0.5 * Sin(T * 9 + I * Pi));
      FNozzle[I].LocalScale := Pulse;
      FNozzle[I].LocalX := NOZZLE_LX + FLAME_W * (1 - Pulse) * 0.5;
      FNozzle[I].Alpha := 0.55 + 0.45 * (Pulse - 0.82) / 0.32;
    end;

  for I := 0 to 1 do
      FTurret[I].LocalAngle := TurretLocalDeg(T, I);

  DroneX := Cos(T * 0.85) * ORBIT_R;
  DroneY := Sin(T * 0.85) * ORBIT_R;
  FDrone.LocalX := DroneX;
  FDrone.LocalY := DroneY;
  FDrone.LocalAngle := Wrap360(DegOf(T * 0.85) + 90);
  FDroneRing.LocalAngle := Wrap360(-T * 160);
  FDroneRing.Alpha := 0.45 + 0.25 * (0.5 + 0.5 * Sin(T * 3.1));

  { Shots: slot K shows the round fired J rounds ago.  J is derived from the
    clock, so the pattern is identical on every run and every frame count. }
  Active := 0;
  J := Floor(T / SPAWN_DT);
  for K := 0 to SHOT_SLOTS - 1 do
    begin
      TS := (J - K) * SPAWN_DT;
      Age := T - TS;
      FShotView[K].Active := False;
      if (J - K) < 0 then
        begin
          FShots[K].Visible := False;
          Continue;
        end;
      if (Age < 0) or (Age > SHOT_LIFE) then
        begin
          FShots[K].Visible := False;
          Continue;
        end;

      Idx := Integer((J - K) mod 2);
      MuzzleWorld(ShipAngleAt(TS), TurretLocalDeg(TS, Idx), Idx,
        PX, PY, PDeg);
      Spd := FShotSpeed;
      SX := PX + Cos(RadOf(PDeg)) * Spd * Age;
      SY := PY + Sin(RadOf(PDeg)) * Spd * Age;

      { The engine has no clip rectangle, so the page retires a sprite as soon
        as it leaves the stage box, in world units. }
      if (SX < FWorldBox[0, 0]) or (SX > FWorldBox[1, 0]) or
        (SY < FWorldBox[0, 1]) or (SY > FWorldBox[1, 1]) then
        begin
          FShots[K].Visible := False;
          Continue;
        end;

      FShots[K].Visible := True;
      FShots[K].LocalX := SX;
      FShots[K].LocalY := SY;
      FShots[K].LocalAngle := PDeg;
      FShots[K].Alpha := 1.0 - 0.5 * (Age / SHOT_LIFE);

      FShotView[K].Active := True;
      FShotView[K].Age := Age;
      FShotView[K].X := SX;
      FShotView[K].Y := SY;
      FShotView[K].Deg := Wrap360(PDeg);
      Inc(Active);
    end;
  FActiveShots := Active;

  { Live probe numbers, measured on the tree that is about to be drawn. }
  FShip.SyncWorld;
  FChainErr := 0;
  for I := 0 to 1 do
    begin
      P := FMuzzle[I].WorldCenter;
      M2 := FScene.WorldToScreen(P[0], P[1]);
      P := FMuzzle[I].ScreenCenter;
      Ex := Max(Abs(P[0] - M2[0]), Abs(P[1] - M2[1]));
      if Ex > FChainErr then
          FChainErr := Ex;
    end;

  FMuzzleErr := 0;
  for I := 0 to 1 do
    begin
      MuzzleWorld(ShipDeg, FTurret[I].LocalAngle, I, PX, PY, PDeg);
      P := FMuzzle[I].WorldCenter;
      Ex := Max(Abs(P[0] - PX), Abs(P[1] - PY));
      if Ex > FMuzzleErr then
          FMuzzleErr := Ex;
    end;

  { Hit test on the ship subtree: the barrel is the only thing with a radius at
    the point we ask about, so a hit means the tree resolved the child. }
  P := FBarrel[0].WorldCenter;
  Hit := FShip.HitTest(P[0], P[1]);
  if Hit <> nil then
    begin
      FHitName := Hit.Name;
      FHitOk := Hit = FBarrel[0];
    end
  else
    begin
      FHitName := 'nil';
      FHitOk := False;
    end;

  FNodes := FScene.CountSubtree;
  FSprites := CountSpritesOf(FScene);
end;

{ -------------------------------- the panels ------------------------------ }

{ Shared cell chrome: frame, accent bar, title and one note line.  Returns the
  inner box the caller may paint in. }
function TSceneNodeLab.PanelHead(D: TDrawEngine; const R: TDERect;
  const ATitle, ANote: string; Accent: TDEColor): TDERect;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  D.DrawText(ATitle, 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText(ANote, 10, RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12,
    R[0, 1] + 46), MutedColor, False);
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

{ The live stage: backdrop, camera grid, the node tree, and the two aim marks. }
procedure TSceneNodeLab.DrawStageCell(D: TDrawEngine; const R: TDERect;
  const Ctx: TDemoContext);
var
  Box: TDERect;
  I: Integer;
  CX, CY, CamX, CamY, Step, X, Y, Ang: Single;
  P, Q: TDEVec;
  TX, TY: Single;
begin
  Box := PanelHead(D, R, 'STAGE', 'one picture turns, every child follows', AccentColor);
  FStageBox := Box;
  D.FillBox(Box, C(0.020, 0.028, 0.042, 1));

  CX := (Box[0, 0] + Box[1, 0]) * 0.5;
  CY := (Box[0, 1] + Box[1, 1]) * 0.5;
  FScene.SetViewport(Ctx.Width, Ctx.Height);
  { The camera is chosen so that world (0, 0) lands in the middle of this cell:
    the scene keeps its own world space and the page decides where it shows. }
  CamX := (Ctx.Width * 0.5 - CX) / FZoom;
  CamY := (Ctx.Height * 0.5 - CY) / FZoom;
  FScene.SetCamera(CamX, CamY, FZoom);
  FScene.BeginFrame(D);

  { The stage box in world units, used to retire flying pictures. }
  P := FScene.ScreenToWorld(Box[0, 0] + CULL_MARGIN, Box[0, 1] + CULL_MARGIN);
  Q := FScene.ScreenToWorld(Box[1, 0] - CULL_MARGIN, Box[1, 1] - CULL_MARGIN);
  FWorldBox := RectV2(P[0], P[1], Q[0], Q[1]);

  UpdateScene(Ctx.Time);

  { A grid that scales with the camera: it is the only thing on the page that
    shows the zoom, because the sprites only change size. }
  Step := 40 * FZoom;
  if Step > 4 then
    begin
      X := CX - Floor((CX - Box[0, 0]) / Step) * Step;
      while X <= Box[1, 0] do
        begin
          if X >= Box[0, 0] then
              D.DrawLine(Vec2(X, Box[0, 1] + 1), Vec2(X, Box[1, 1] - 1),
                C(0.10, 0.14, 0.19, 0.55), 1);
          X := X + Step;
        end;
      Y := CY - Floor((CY - Box[0, 1]) / Step) * Step;
      while Y <= Box[1, 1] do
        begin
          if Y >= Box[0, 1] then
              D.DrawLine(Vec2(Box[0, 0] + 1, Y), Vec2(Box[1, 0] - 1, Y),
                C(0.10, 0.14, 0.19, 0.55), 1);
          Y := Y + Step;
        end;
    end;

  { The drone orbit, drawn from the same constant the node uses. }
  D.DrawEllipse(Vec2(CX, CY), ORBIT_R * FZoom, C(0.16, 0.24, 0.32, 0.75));

  { The tree draws itself.  This is the whole point of the demo: no per-part
    position is computed here. }
  FScene.Render(D);

  { Aim marks, in the page's own colour, so a reader can see what each turret
    is chasing while the ship turns under it. }
  for I := 0 to 1 do
    begin
      TargetPoint(Ctx.Time, I, TX, TY);
      P := FScene.WorldToScreen(TX, TY);
      D.DrawEllipse(P, 7, AmberColor);
      D.DrawLine(Vec2(P[0] - 11, P[1]), Vec2(P[0] - 4, P[1]), AmberColor, 1);
      D.DrawLine(Vec2(P[0] + 4, P[1]), Vec2(P[0] + 11, P[1]), AmberColor, 1);
      D.DrawLine(Vec2(P[0], P[1] - 11), Vec2(P[0], P[1] - 4), AmberColor, 1);
      D.DrawLine(Vec2(P[0], P[1] + 4), Vec2(P[0], P[1] + 11), AmberColor, 1);
    end;

  D.DrawBox(Box, C(0.30, 0.42, 0.54, 0.8), 1);

  Ang := FShip.LocalAngle;
  D.DrawText(Format('zoom %.2f x  /  ship %.0f deg  /  %d shots', [FZoom, Ang,
    FActiveShots]), 10, RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18,
    R[1, 1] - 24), MutedColor, False);
  D.DrawText('hull, plumes, turrets and muzzles are children of one node', 10,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), AccentColor, False);
end;

{ The same rig, held still at angle 0, with the local offsets printed next to
  the parts they belong to.  This is the diagram a reader needs in order to
  believe the numbers in the matrix panel. }
procedure TSceneNodeLab.DrawRigCell(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  CX, CY, S, HW, HH: Single;
  P, Q: TDERect;
  Bmp: TBitmap;
  I: Integer;
begin
  Box := PanelHead(D, R, 'ASSEMBLY', 'the rig flat, with the local offsets', GreenColor);
  D.FillBox(Box, C(0.020, 0.028, 0.042, 1));
  CX := (Box[0, 0] + Box[1, 0]) * 0.5;
  CY := (Box[0, 1] + Box[1, 1]) * 0.5 - 8;

  S := Min((Box[1, 0] - Box[0, 0] - 46) / (HULL_W + 2 * FLAME_W),
    (Box[1, 1] - Box[0, 1] - 76) / (HULL_H + 2 * TURRET_LY + 20));
  if S > 1.15 then
      S := 1.15;
  HW := HULL_W * S * 0.5;
  HH := HULL_H * S * 0.5;

  Bmp := FBmp;
  if Bmp <> nil then
    begin
      { Plumes first, exactly like the z order in the tree. }
      for I := 0 to 1 do
        begin
          P := RectV2(CX + NOZZLE_LX * S - FLAME_W * S * 0.5,
            CY + NOZZLE_LY * SideOf(I) * S - FLAME_H * S * 0.5,
            CX + NOZZLE_LX * S + FLAME_W * S * 0.5,
            CY + NOZZLE_LY * SideOf(I) * S + FLAME_H * S * 0.5);
          D.DrawPicture(Bmp, RectV2(FLAME_SX, FLAME_SY, FLAME_SX + FLAME_SW,
            FLAME_SY + FLAME_SH), P, 0.9);
        end;
      D.DrawPicture(Bmp, RectV2(HULL_SX, HULL_SY, HULL_SX + HULL_SW,
        HULL_SY + HULL_SH), RectV2(CX - HW, CY - HH, CX + HW, CY + HH), 1.0);
      for I := 0 to 1 do
        begin
          P := RectV2(CX + TURRET_LX * S - TURRET_W * S * 0.5,
            CY + TURRET_LY * SideOf(I) * S - TURRET_H * S * 0.5,
            CX + TURRET_LX * S + TURRET_W * S * 0.5,
            CY + TURRET_LY * SideOf(I) * S + TURRET_H * S * 0.5);
          D.DrawPicture(Bmp, RectV2(TURRET_SX, TURRET_SY, TURRET_SX + TURRET_SW,
            TURRET_SY + TURRET_SH), P, 1.0);
          { The muzzle point: no pixels in the tree, but a real world position. }
          Q := RectV2(CX + (TURRET_LX + MUZZLE_LX) * S - 2,
            CY + TURRET_LY * SideOf(I) * S - 2,
            CX + (TURRET_LX + MUZZLE_LX) * S + 2,
            CY + TURRET_LY * SideOf(I) * S + 2);
          D.FillBox(Q, AmberColor);
        end;
    end;

  { Leader lines and labels, kept short so they cannot collide at 1280. }
  D.DrawLine(Vec2(CX + NOZZLE_LX * S, CY - NOZZLE_LY * S),
    Vec2(CX + NOZZLE_LX * S - 12, CY - NOZZLE_LY * S - 14),
    C(0.30, 0.42, 0.54, 0.8), 1);
  D.DrawText('Nozzle  (-65,-16)', 9, RectV2(CX + NOZZLE_LX * S - 74,
    CY - NOZZLE_LY * S - 28, CX + NOZZLE_LX * S - 2, CY - NOZZLE_LY * S - 14),
    MutedColor, False);

  D.DrawLine(Vec2(CX + TURRET_LX * S, CY - TURRET_LY * S),
    Vec2(CX + TURRET_LX * S + 16, CY - TURRET_LY * S - 16),
    C(0.30, 0.42, 0.54, 0.8), 1);
  D.DrawText('Turret (+12,-26)', 9, RectV2(CX + TURRET_LX * S + 14,
    CY - TURRET_LY * S - 30, CX + TURRET_LX * S + 86, CY - TURRET_LY * S - 16),
    MutedColor, False);

  D.DrawLine(Vec2(CX + (TURRET_LX + MUZZLE_LX) * S, CY + TURRET_LY * S),
    Vec2(CX + (TURRET_LX + MUZZLE_LX) * S + 14, CY + TURRET_LY * S + 18),
    C(0.30, 0.42, 0.54, 0.8), 1);
  D.DrawText('Muzzle (+22,0) of turret', 9, RectV2(CX + (TURRET_LX + MUZZLE_LX) * S + 12,
    CY + TURRET_LY * S + 18, CX + (TURRET_LX + MUZZLE_LX) * S + 108,
    CY + TURRET_LY * S + 32), MutedColor, False);

  D.DrawText('Hull (0,0) is the parent: everything else is an offset from it', 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 40, R[1, 0] - 18, R[1, 1] - 24), MutedColor, False);
  D.DrawText(Format('rig scale %.2f x  /  one picture, four sub rectangles', [S]), 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), GreenColor, False);
end;

{ Walks the live Children[] array.  If this panel and the stage ever disagree,
  the stage is lying. }
procedure TreeLines(N: TZNode; const Depth, AMax: Integer; ALines: TStrings);
var
  I: Integer;
  Pad, Extra: string;
begin
  if ALines.Count >= AMax then
      Exit;
  Pad := StringOfChar(' ', Depth * 2);
  if N.Name = 'Shots' then
      Extra := Format(' x%d', [N.ChildCount])
  else if (N is TZNodeScene) then
      Extra := '  (camera)'
  else
      Extra := Format('  (%.0f, %.0f)', [N.LocalX, N.LocalY]);
  ALines.Add(Pad + N.Name + Extra);

  if N.Name = 'Shots' then
      Exit;
  for I := 0 to N.ChildCount - 1 do
      TreeLines(N.Children[I], Depth + 1, AMax, ALines);
end;

procedure TSceneNodeLab.DrawTreeCell(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  Lines: TStringList;
  I, MaxLines: Integer;
  Y: Single;
begin
  Box := PanelHead(D, R, 'TREE', 'walked from Children[], in draw order', VioletColor);
  D.FillBox(Box, C(0.020, 0.028, 0.042, 1));
  Lines := TStringList.Create;
  try
    MaxLines := Floor((Box[1, 1] - Box[0, 1] - 16) / 15);
    TreeLines(FScene, 0, MaxLines, Lines);
    Y := Box[0, 1] + 6;
    for I := 0 to Lines.Count - 1 do
      begin
        D.DrawText(Lines[I], 9, RectV2(Box[0, 0] + 10, Y, Box[1, 0] - 6, Y + 15),
          InkColor, False);
        Y := Y + 15;
      end;
  finally
    Lines.Free;
  end;
  D.DrawText(Format('%d nodes in the subtree, sorted by z inside every parent',
    [FNodes]), 9, RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6),
    MutedColor, False);
end;

procedure TSceneNodeLab.DrawProbeCell(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  Y, LH: Single;
  Labels: array [0 .. 5] of string;
  Values: array [0 .. 5] of string;
  Good: array [0 .. 5] of Boolean;
  I: Integer;
begin
  Box := PanelHead(D, R, 'PROBE', 'the tree against a second implementation', AmberColor);
  D.FillBox(Box, C(0.020, 0.028, 0.042, 1));

  Labels[0] := 'SCREEN CHAIN';
  Values[0] := Format('%.4f px', [FChainErr]);
  Good[0] := FChainErr < 0.01;
  Labels[1] := 'MUZZLE POINT';
  Values[1] := Format('%.4f px', [FMuzzleErr]);
  Good[1] := FMuzzleErr < 0.01;
  Labels[2] := 'HIT TEST';
  Values[2] := FHitName;
  Good[2] := FHitOk;
  Labels[3] := 'SPRITE SCALE';
  Values[3] := Format('%.3f x', [FHull.ScreenScale]);
  Good[3] := Abs(FHull.ScreenScale - FZoom) < 0.001;
  Labels[4] := 'NODES';
  Values[4] := Format('%d live, %d sprites', [FNodes, FSprites]);
  Good[4] := FNodes > 0;
  Labels[5] := 'SHOTS';
  Values[5] := Format('%d of %d flying', [FActiveShots, SHOT_SLOTS]);
  Good[5] := FActiveShots >= 0;

  LH := 16;
  Y := Box[0, 1] + 4;
  for I := 0 to 5 do
    begin
      D.DrawText(Labels[I], 9, RectV2(Box[0, 0] + 10, Y, Box[0, 0] + 130, Y + 14),
        MutedColor, False);
      if Good[I] then
          D.DrawText(Values[I], 9, RectV2(Box[0, 0] + 132, Y, Box[1, 0] - 8, Y + 14),
            GreenColor, False)
      else
          D.DrawText(Values[I], 9, RectV2(Box[0, 0] + 132, Y, Box[1, 0] - 8, Y + 14),
            PinkColor, False);
      Y := Y + LH;
    end;

  D.DrawText('the second implementation is plain sin/cos in this unit', 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 24, R[1, 0] - 18, R[1, 1] - 6), MutedColor, False);
end;

{ The transform chain as numbers: ship world, turret local, the product the
  node caches, and the difference between the product and what WorldMatrix
  returns. }
procedure TSceneNodeLab.DrawMatrixPanel(D: TDrawEngine; const R: TDERect);
var
  MS, ML, MW, MC: TZNodeMatrix;
  X0, ColW, Y, LH, W: Single;
  Names: array [0 .. 3] of string;
  Err: Single;

  procedure RowOf(const AName: string; const M: TZNodeMatrix; const AY: Single;
    AColor: TDEColor);
  begin
    D.DrawText(AName, 9, RectV2(X0, AY, X0 + 96, AY + 14), MutedColor, False);
    D.DrawText(Format('%.3f', [M.A]), 9, RectV2(X0 + 96 + ColW * 0, AY, X0 + 96 + ColW * 1, AY + 14), AColor, False);
    D.DrawText(Format('%.3f', [M.B]), 9, RectV2(X0 + 96 + ColW * 1, AY, X0 + 96 + ColW * 2, AY + 14), AColor, False);
    D.DrawText(Format('%.3f', [M.C]), 9, RectV2(X0 + 96 + ColW * 2, AY, X0 + 96 + ColW * 3, AY + 14), AColor, False);
    D.DrawText(Format('%.3f', [M.D]), 9, RectV2(X0 + 96 + ColW * 3, AY, X0 + 96 + ColW * 4, AY + 14), AColor, False);
    D.DrawText(Format('%.1f', [M.Tx]), 9, RectV2(X0 + 96 + ColW * 4, AY, X0 + 96 + ColW * 5, AY + 14), AColor, False);
    D.DrawText(Format('%.1f', [M.Ty]), 9, RectV2(X0 + 96 + ColW * 5, AY, X0 + 96 + ColW * 6, AY + 14), AColor, False);
  end;

begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), AccentColor);
  D.DrawText('MATRIX CHAIN', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('world = parent world x local, cached per node', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  MS := FShip.WorldMatrix;
  ML := TZNodeMatrix.Compose(FTurret[0].LocalX, FTurret[0].LocalY,
    FTurret[0].LocalAngle, FTurret[0].LocalScale);
  MW := FTurret[0].WorldMatrix;
  MC := MS.Multiply(ML);

  Err := 0;
  Err := Max(Err, Abs(MW.A - MC.A));
  Err := Max(Err, Abs(MW.B - MC.B));
  Err := Max(Err, Abs(MW.C - MC.C));
  Err := Max(Err, Abs(MW.D - MC.D));
  Err := Max(Err, Abs(MW.Tx - MC.Tx));
  Err := Max(Err, Abs(MW.Ty - MC.Ty));

  { The row block is measured against the CELL, not the inset picture box: the
    box is only 56 px tall at 1600 and a six line table cannot fit inside it.

    Two layouts, both derived from the real height of the cell.  At 1600x900
    RowB is 166 px and the whole table fits.  At 1280x720 the same strip is
    only 95 px, so the panel degrades to a two line summary that still carries
    the one number the table exists to prove, instead of painting rows over the
    footer. }
  W := R[1, 0] - R[0, 0] - 36;
  X0 := R[0, 0] + 18;
  ColW := (W - 116) / 6;
  LH := 15;
  Y := R[0, 1] + 48;

  if R[1, 1] - Y >= LH + 2 + 5 * LH then
    begin
      D.DrawText('NODE', 8, RectV2(X0, Y, X0 + 96, Y + 13), MutedColor, False);
      D.DrawText('A', 8, RectV2(X0 + 96 + ColW * 0, Y, X0 + 96 + ColW * 1, Y + 13), MutedColor, False);
      D.DrawText('B', 8, RectV2(X0 + 96 + ColW * 1, Y, X0 + 96 + ColW * 2, Y + 13), MutedColor, False);
      D.DrawText('C', 8, RectV2(X0 + 96 + ColW * 2, Y, X0 + 96 + ColW * 3, Y + 13), MutedColor, False);
      D.DrawText('D', 8, RectV2(X0 + 96 + ColW * 3, Y, X0 + 96 + ColW * 4, Y + 13), MutedColor, False);
      D.DrawText('Tx', 8, RectV2(X0 + 96 + ColW * 4, Y, X0 + 96 + ColW * 5, Y + 13), MutedColor, False);
      D.DrawText('Ty', 8, RectV2(X0 + 96 + ColW * 5, Y, X0 + 96 + ColW * 6, Y + 13), MutedColor, False);
      Y := Y + LH + 2;

      Names[0] := 'ship.world';
      Names[1] := 'turret.local';
      Names[2] := 'turret.world';
      Names[3] := 'product';

      RowOf(Names[0], MS, Y, InkColor);
      Y := Y + LH;
      RowOf(Names[1], ML, Y, InkColor);
      Y := Y + LH;
      RowOf(Names[2], MW, Y, GreenColor);
      Y := Y + LH;
      RowOf(Names[3], MC, Y, MutedColor);
      Y := Y + LH;

      if Err < 0.0001 then
          D.DrawText(Format('max |world - product| = %.6f', [Err]), 9,
            RectV2(X0, Y, R[1, 0] - 18, Y + 14), GreenColor, False)
      else
          D.DrawText(Format('max |world - product| = %.6f', [Err]), 9,
            RectV2(X0, Y, R[1, 0] - 18, Y + 14), PinkColor, False);
    end
  else
    begin
      D.DrawText('turret.world = ship.world x turret.local', 9,
        RectV2(X0, Y, R[1, 0] - 18, Y + 14), MutedColor, False);
      Y := Y + LH;
      if Err < 0.0001 then
          D.DrawText(Format('max |world - product| = %.6f', [Err]), 9,
            RectV2(X0, Y, R[1, 0] - 18, Y + 14), GreenColor, False)
      else
          D.DrawText(Format('max |world - product| = %.6f', [Err]), 9,
            RectV2(X0, Y, R[1, 0] - 18, Y + 14), PinkColor, False);
    end;
end;

procedure TSceneNodeLab.DrawShotPanel(D: TDrawEngine; const R: TDERect);
var
  K, Shown, MaxRows: Integer;
  X0, Y, LH, W: Single;
  Col: array [0 .. 4] of Single;
  V: TShotView;
begin
  Panel(D, R, C(0.055, 0.072, 0.098, 1), C(0.18, 0.27, 0.37, 0.6), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), PinkColor);
  D.DrawText('SHOT TABLE', 13, RectV2(R[0, 0] + 18, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 28), InkColor, False);
  D.DrawText('the pictures that fly on their own', 10,
    RectV2(R[0, 0] + 18, R[0, 1] + 28, R[1, 0] - 12, R[0, 1] + 46), MutedColor, False);

  { Same rule as the matrix panel: the table is laid out against the cell and
    only appears when the cell is tall enough to hold header, rows and the
    footer line.  At 1280x720 RowB is 95 px, so the panel falls back to one
    summary line instead of overflowing. }
  W := R[1, 0] - R[0, 0] - 36;
  X0 := R[0, 0] + 18;
  Col[0] := 0;
  Col[1] := W * 0.14;
  Col[2] := W * 0.34;
  Col[3] := W * 0.60;
  Col[4] := W * 0.82;
  LH := 15;
  Y := R[0, 1] + 48;
  MaxRows := Floor((R[1, 1] - 24 - Y - LH) / LH);

  if MaxRows >= 2 then
    begin
      D.DrawText('#', 8, RectV2(X0 + Col[0], Y, X0 + Col[1], Y + 13), MutedColor, False);
      D.DrawText('AGE', 8, RectV2(X0 + Col[1], Y, X0 + Col[2], Y + 13), MutedColor, False);
      D.DrawText('WORLD X', 8, RectV2(X0 + Col[2], Y, X0 + Col[3], Y + 13), MutedColor, False);
      D.DrawText('WORLD Y', 8, RectV2(X0 + Col[3], Y, X0 + Col[4], Y + 13), MutedColor, False);
      D.DrawText('HEAD', 8, RectV2(X0 + Col[4], Y, R[1, 0] - 18, Y + 13), MutedColor, False);
      Y := Y + LH;

      Shown := 0;
      for K := 0 to SHOT_SLOTS - 1 do
        begin
          V := FShotView[K];
          if not V.Active then
              Continue;
          if Shown >= MaxRows then
              Break;
          D.DrawText(Format('%.2d', [K]), 9, RectV2(X0 + Col[0], Y, X0 + Col[1], Y + 14),
            InkColor, False);
          D.DrawText(Format('%.2f s', [V.Age]), 9, RectV2(X0 + Col[1], Y, X0 + Col[2], Y + 14),
            InkColor, False);
          D.DrawText(Format('%.1f', [V.X]), 9, RectV2(X0 + Col[2], Y, X0 + Col[3], Y + 14),
            MutedColor, False);
          D.DrawText(Format('%.1f', [V.Y]), 9, RectV2(X0 + Col[3], Y, X0 + Col[4], Y + 14),
            MutedColor, False);
          D.DrawText(Format('%.0f', [V.Deg]), 9, RectV2(X0 + Col[4], Y, R[1, 0] - 18, Y + 14),
            PinkColor, False);
          Y := Y + LH;
          Inc(Shown);
        end;

      if Shown = 0 then
          D.DrawText('no round in flight at this instant', 9,
            RectV2(X0, Y, R[1, 0] - 18, Y + 14), MutedColor, False);
    end
  else
      D.DrawText(Format('%d of %d rounds in flight, each in world space',
        [FActiveShots, SHOT_SLOTS]), 9,
        RectV2(X0, Y, R[1, 0] - 18, Y + 14), PinkColor, False);

  D.DrawText(Format('%d of %d slots, spawned at %.2f s and retired at the box edge',
    [FActiveShots, SHOT_SLOTS, SPAWN_DT]), 8,
    RectV2(R[0, 0] + 18, R[1, 1] - 22, R[1, 0] - 18, R[1, 1] - 6), MutedColor, False);
end;

procedure TSceneNodeLab.DrawNotesPanel(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  Y, LH: Single;
  Lines: array [0 .. 4] of string;
  I: Integer;
begin
  Box := PanelHead(D, R, 'WHY A TREE', 'what the parent link buys the page', AmberColor);
  D.FillBox(Box, C(0.020, 0.028, 0.042, 1));

  Lines[0] := 'a node stores one local matrix, world is cached';
  Lines[1] := 'touching a parent drops the cache down the subtree';
  Lines[2] := 'the turret local angle is aim minus ship angle';
  Lines[3] := 'a round is spawned in world space and keeps its heading';
  Lines[4] := 'z order, culling and hit tests live in the tree';

  LH := 15;
  Y := Box[0, 1] + 6;
  for I := 0 to 4 do
    begin
      D.DrawText(Format('%d. ', [I + 1]) + Lines[I], 9,
        RectV2(Box[0, 0] + 8, Y, Box[1, 0] - 6, Y + 14), InkColor, False);
      Y := Y + LH;
    end;

  D.DrawText('a sprite needs Alpha, Width, Height and Source', 9,
    RectV2(R[0, 0] + 18, R[1, 1] - 22, R[1, 0] - 18, R[1, 1] - 6), AmberColor, False);
end;

{ --------------------------------- one frame ------------------------------ }

procedure TSceneNodeLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, RowA, RowB, Cell, RMatrix, RShots, RNotes: TDERect;
  CellW: Single;
  Clock: TStopwatch;
begin
  EnsureAtlas;

  FSpinDeg := EnsureRange(Ctx.LiveParam[0], SPIN_MIN, SPIN_MAX);
  FZoom := EnsureRange(Ctx.LiveParam[1], ZOOM_MIN, ZOOM_MAX);
  FShotSpeed := EnsureRange(Ctx.LiveParam[2], SHOTV_MIN, SHOTV_MAX);
  FTime := Ctx.Time;

  DrawHeader(D, Ctx, '_288  NODE', 'SCENE NODE LAB',
    'a picture that turns, the parts bound to it, and the shots they fire',
    'Z.DRAWENGINE.NODE  /  SCENE GRAPH', 'PARENT -> CHILD -> WORLD');

  R := ContentRect(Ctx);
  CellW := (R[1, 0] - R[0, 0] - GUTTER * (CELLS - 1)) / CELLS;

  RowA := RectV2(R[0, 0], R[0, 1], R[1, 0],
    R[0, 1] + Min(Round((R[1, 1] - R[0, 1]) * 0.74),
    Round(TITLE_H + CellW - CELL_INSET + CAPTION_H + 10)));
  RowB := RectV2(R[0, 0], RowA[1, 1] + ROW_GUTTER, R[1, 0], R[1, 1]);

  D.Flush;
  Clock := TStopwatch.StartNew;

  Cell := ColumnRect(RowA, 0, CELLS, GUTTER);
  DrawStageCell(D, Cell, Ctx);
  Cell := ColumnRect(RowA, 1, CELLS, GUTTER);
  DrawRigCell(D, Cell);
  Cell := ColumnRect(RowA, 2, CELLS, GUTTER);
  DrawTreeCell(D, Cell);
  Cell := ColumnRect(RowA, 3, CELLS, GUTTER);
  DrawProbeCell(D, Cell);

  D.Flush;
  FPaintMs := Clock.Elapsed.TotalMilliseconds;

  if (RowB[1, 1] - RowB[0, 1]) >= 90 then
    begin
      RMatrix := RectV2(RowB[0, 0], RowB[0, 1],
        RowB[0, 0] + CellW * 2 + GUTTER, RowB[1, 1]);
      RShots := RectV2(RMatrix[1, 0] + GUTTER, RowB[0, 1],
        RMatrix[1, 0] + GUTTER + CellW, RowB[1, 1]);
      RNotes := RectV2(RShots[1, 0] + GUTTER, RowB[0, 1],
        RShots[1, 0] + GUTTER + CellW, RowB[1, 1]);
      DrawMatrixPanel(D, RMatrix);
      DrawShotPanel(D, RShots);
      DrawNotesPanel(D, RNotes);
    end;

  DrawFooter(D, Ctx,
    'One local matrix per node: the ship turns once and the hull, both plumes, both turrets, both muzzles and the drone follow without per-part code.',
    Format('PAINT %.1f ms  /  %d NODES  /  %d SHOTS', [FPaintMs, FNodes, FActiveShots]));
end;

{ ------------------------------- the readings ----------------------------- }

function TSceneNodeLab.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok, OrderOk: Boolean;
  I, J, K, IdxT, IdxT2: Integer;
  A, LA, ShipSave, ScaleNow: Single;
  P: TDEVec;
  S: TDEVec;
  Ex, MaxEx: Single;
  Temp, Temp2: TZNodeSprite;
  TempP: TZNode;
  VR: TDERect;
  W0: TDEVec;
  Hit: TZNode;
  Ships: array [0 .. 7] of Single;
  Locals: array [0 .. 2] of Single;
begin
  Ok := True;
  EnsureAtlas;
  { Bring the tree to a defined state without depending on a paint. }
  FScene.SetViewport(1600, 900);
  FScene.SetCamera(0, 0, 1);
  { The nominal stage box sits around the screen centre, because with this camera
    world (0, 0) is the centre pixel: the rig is at the origin and the report has
    to look at the region the rig is actually in, or every flying picture is
    culled and the shot numbers describe nothing. }
  FStageBox := RectV2(800 - 159, 450 - 150, 800 + 159, 450 + 150);
  P := FScene.ScreenToWorld(FStageBox[0, 0] + CULL_MARGIN, FStageBox[0, 1] + CULL_MARGIN);
  S := FScene.ScreenToWorld(FStageBox[1, 0] - CULL_MARGIN, FStageBox[1, 1] - CULL_MARGIN);
  FWorldBox := RectV2(P[0], P[1], S[0], S[1]);
  FTime := 1.7;
  UpdateScene(FTime);

  ALog.Add(Format('node:atlas %dx%d', [FAtlas.Width, FAtlas.Height]));
  if FFromFile then
      ALog.Add('node:sheet=file')
  else if FSaved then
      ALog.Add('node:sheet=synth+saved')
  else
      ALog.Add('node:sheet=synth');
  Ok := Ok and (FAtlas.Width = ATLAS_W) and (FAtlas.Height = ATLAS_H);

  ALog.Add(Format('node:tree nodes=%d sprites=%d shots=%d',
    [FScene.CountSubtree, FSprites, FActiveShots]));
  Ok := Ok and (FScene.CountSubtree = 1 + 1 + 2 + 1 + 2 * 3 + 1 + 2 + 1 + SHOT_SLOTS);
  Ok := Ok and (FScene.Find('Muzzle_R') <> nil);
  Ok := Ok and (FScene.Find('Muzzle_R').Depth = 3);
  Ok := Ok and (FScene.Find('Muzzle_R').FindAncestor('Ship') = FShip);

  { Nozzle chain: one translated parent, eight angles, both plumes.  The
    expected position is written out with sin/cos here, not read back from the
    node, so a sign flip in Compose cannot hide. }
  ShipSave := FShip.LocalAngle;
  Ships[0] := 0;
  Ships[1] := 37;
  Ships[2] := 90;
  Ships[3] := 135;
  Ships[4] := 180;
  Ships[5] := 225;
  Ships[6] := 271;
  Ships[7] := 333;
  MaxEx := 0;
  FShip.LocalX := 5;
  FShip.LocalY := -7;
  for I := 0 to 7 do
    begin
      FShip.LocalAngle := Ships[I];
      for K := 0 to 1 do
        begin
          P := FNozzle[K].WorldCenter;
          { The plume anchor moves with its own pulse, so the expected position
            is built from the node's own local offsets: what is under test here
            is the composition, not the constants. }
          LA := FNozzle[K].LocalX;
          Ex := FNozzle[K].LocalY;
          MaxEx := Max(MaxEx, Abs(P[0] - (5 + LA * Cos(RadOf(Ships[I])) - Ex * Sin(RadOf(Ships[I])))));
          MaxEx := Max(MaxEx, Abs(P[1] - (-7 + LA * Sin(RadOf(Ships[I])) + Ex * Cos(RadOf(Ships[I])))));
          MaxEx := Max(MaxEx, Abs(Wrap180(FNozzle[K].WorldAngle - Ships[I])));
        end;
    end;
  ALog.Add(Format('node:spin angles=8 pairs=16 max_err=%.6f', [MaxEx]));
  Ok := Ok and (MaxEx < 0.001);
  FShip.LocalX := 0;
  FShip.LocalY := 0;
  FShip.LocalAngle := ShipSave;
  FShip.SyncWorld;

  { Muzzle chain: ship angle x turret local angle, checked against the same
    numbers composed the other way round. }
  Locals[0] := -120;
  Locals[1] := 0;
  Locals[2] := 64;
  MaxEx := 0;
  for I := 0 to 7 do
    for J := 0 to 2 do
      for K := 0 to 1 do
        begin
          FShip.LocalAngle := Ships[I];
          FTurret[K].LocalAngle := Locals[J];
          FShip.SyncWorld;
          MuzzleWorld(Ships[I], Locals[J], K, Ex, LA, A);
          P := FMuzzle[K].WorldCenter;
          MaxEx := Max(MaxEx, Abs(P[0] - Ex));
          MaxEx := Max(MaxEx, Abs(P[1] - LA));
          Ex := Abs(Wrap180(FMuzzle[K].WorldAngle - A));
          MaxEx := Max(MaxEx, Ex);
        end;
  ALog.Add(Format('node:muzzle ship_angles=8 turret_angles=3 pairs=48 max_err=%.6f',
    [MaxEx]));
  Ok := Ok and (MaxEx < 0.001);

  { Screen mapping: ScreenCenter must equal WorldToScreen(WorldCenter) for every
    node in the chain, at a non trivial camera. }
  FScene.SetCamera(11, -7, 1.3);
  MaxEx := 0;
  for I := 0 to 1 do
    begin
      FShip.SyncWorld;
      P := FMuzzle[I].WorldCenter;
      S := FScene.WorldToScreen(P[0], P[1]);
      P := FMuzzle[I].ScreenCenter;
      MaxEx := Max(MaxEx, Abs(P[0] - S[0]));
      MaxEx := Max(MaxEx, Abs(P[1] - S[1]));
      P := FBarrel[I].WorldCenter;
      S := FScene.WorldToScreen(P[0], P[1]);
      P := FBarrel[I].ScreenCenter;
      MaxEx := Max(MaxEx, Abs(P[0] - S[0]));
      MaxEx := Max(MaxEx, Abs(P[1] - S[1]));
    end;
  ALog.Add(Format('node:screen zoom=1.3 nodes=4 max_err=%.6f', [MaxEx]));
  Ok := Ok and (MaxEx < 0.01);

  { Sprite scale: the camera zoom must reach the sprite exactly once. }
  FShip.LocalScale := 1;
  ScaleNow := FHull.ScreenScale;
  ALog.Add(Format('node:scale zoom=1.3 sprite=%.6f err=%.6f',
    [ScaleNow, Abs(ScaleNow - 1.3)]));
  Ok := Ok and (Abs(ScaleNow - 1.3) < 0.001);

  { Z order and hit test: two temporary sprites on the same point, the higher z
    must win, and Children[] must stay sorted ascending. }
  Temp := TZNodeSprite.Create;
  Temp.Name := 'ZTmp1';
  Temp.Width := 20;
  Temp.Height := 20;
  Temp.Alpha := 1;
  Temp.ZOrder := 1;
  Temp.LocalX := 300;
  Temp.LocalY := 300;
  FScene.Add(Temp);
  Temp2 := TZNodeSprite.Create;
  Temp2.Name := 'ZTmp2';
  Temp2.Width := 20;
  Temp2.Height := 20;
  Temp2.Alpha := 1;
  Temp2.ZOrder := 4;
  Temp2.LocalX := 300;
  Temp2.LocalY := 300;
  FScene.Add(Temp2);
  Hit := FScene.HitTest(300, 300);
  ALog.Add(Format('node:zorder hit=%s expect=ZTmp2',
    [IfThen(Hit = nil, 'nil', Hit.Name)]));
  Ok := Ok and (Hit = Temp2);
  OrderOk := True;
  for I := 0 to FScene.ChildCount - 2 do
    if FScene.Children[I].ZOrder > FScene.Children[I + 1].ZOrder then
        OrderOk := False;
  IdxT := FScene.IndexOfChild(Temp);
  IdxT2 := FScene.IndexOfChild(Temp2);
  ALog.Add(Format('node:sort ascending=%s lower_z_before=%s',
    [OkStr(OrderOk), OkStr((IdxT >= 0) and (IdxT2 > IdxT))]));
  Ok := Ok and OrderOk and (IdxT >= 0) and (IdxT2 > IdxT);
  FScene.Remove(Temp2, True);
  FScene.Remove(Temp, True);

  { Hit test inside the ship: the barrel is the only node with a radius there. }
  P := FBarrel[0].WorldCenter;
  Hit := FShip.HitTest(P[0], P[1]);
  ALog.Add(Format('node:hit point=barrel got=%s',
    [IfThen(Hit = nil, 'nil', Hit.Name)]));
  Ok := Ok and (Hit = FBarrel[0]);

  { Culling: a node far outside the view is invisible, the ship is not. }
  VR := FScene.ViewRect;
  Temp := TZNodeSprite.Create;
  Temp.Name := 'CullTmp';
  Temp.Width := 20;
  Temp.Height := 20;
  Temp.Alpha := 1;
  Temp.LocalX := VR[1, 0] + 500;
  Temp.LocalY := VR[1, 1] + 500;
  FScene.Add(Temp);
  ALog.Add(Format('node:cull outside=%s inside=%s',
    [OkStr(not Temp.IsVisibleIn(VR)), OkStr(FDroneHull.IsVisibleIn(VR))]));
  Ok := Ok and (not Temp.IsVisibleIn(VR));
  Ok := Ok and FDroneHull.IsVisibleIn(VR);
  FScene.Remove(Temp, True);

  { Re-parenting: Detach drops the parent and keeps only the local transform, so
    a caller that wants the old world position must read it first and write it
    back.  Both halves of that rule are measured here. }
  TempP := TZNode.Create;
  TempP.Name := 'DetachParent';
  TempP.LocalX := 40;
  TempP.LocalAngle := 30;
  FScene.Add(TempP);
  Temp := TZNodeSprite.Create;
  Temp.Name := 'DetachTmp';
  Temp.Width := 10;
  Temp.Height := 10;
  Temp.Alpha := 1;
  Temp.LocalX := 10;
  TempP.Add(Temp);
  W0 := Temp.WorldCenter;
  TempP.LocalX := 140;
  TempP.SyncWorld;
  S := Temp.WorldCenter;
  Ex := Abs(Sqrt(Sqr(S[0] - W0[0]) + Sqr(S[1] - W0[1])) - 100);
  Temp.Detach;
  P := Temp.WorldCenter;
  LA := Abs(Sqrt(Sqr(P[0]) + Sqr(P[1])));
  Temp.LocalX := W0[0];
  Temp.LocalY := W0[1];
  P := Temp.WorldCenter;
  A := Abs(Sqrt(Sqr(P[0] - W0[0]) + Sqr(P[1] - W0[1])));
  FScene.Remove(TempP, True);
  ALog.Add(Format('node:detach follow_err=%.3f bare_local=%.3f rebase_err=%.3f',
    [Ex, LA, A]));
  { After Detach the node keeps only its local transform, which is (10, 0): the
    distance from the origin must be 10, not zero and not the old world point. }
  Ok := Ok and (Ex < 0.01) and (Abs(LA - 10) < 0.01) and (A < 0.01);
  Temp.Free;

  { A shot must leave the muzzle it was fired from, and its heading must be the
    turret heading at the moment of firing. }
  MaxEx := 0;
  for K := 0 to SHOT_SLOTS - 1 do
    if FShotView[K].Active then
      begin
        J := Floor(FTime / SPAWN_DT) - K;
        MuzzleWorld(ShipAngleAt(J * SPAWN_DT), TurretLocalDeg(J * SPAWN_DT,
          Integer(J mod 2)), Integer(J mod 2), Ex, LA, A);
        MaxEx := Max(MaxEx, Abs(FShotView[K].Deg - Wrap360(A)));
      end;
  ALog.Add(Format('node:shot_heading max_err=%.4f deg', [MaxEx]));
  Ok := Ok and (MaxEx < 0.01);

  FScene.SetCamera(0, 0, 1);
  UpdateScene(FTime);

  if FBuildMs > 0 then
      ALog.Add(Format('node:draw build_ms=%.1f paint_ms=%.1f sprites=%d',
        [FBuildMs, FPaintMs, FSprites]))
  else
      ALog.Add('node:draw=not-measured');

  ALog.Add(Format('node:state=%s', [IfThen(Ok, 'ok', 'failed')]));
  Result := Ok;
end;

procedure TSceneNodeLab.Report(const ALog: TStrings);
begin
  { A report must stand on its own: build the sheet and the scene first so the
    numbers describe a real tree, even when no paint ever ran. }
  EnsureAtlas;
  CheckReadings(ALog);
end;

{ -------------------------------- the form -------------------------------- }

procedure T_288_SceneNodeLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TSceneNodeLab.Create;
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

procedure T_288_SceneNodeLabForm.FormShow(Sender: TObject);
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

procedure T_288_SceneNodeLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_288_SceneNodeLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_288_SceneNodeLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_288_SceneNodeLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_288_SceneNodeLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_288_SceneNodeLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_288_SceneNodeLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_288_SceneNodeLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_288_SceneNodeLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_288_SceneNodeLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_288_SceneNodeLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_288_SceneNodeLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
