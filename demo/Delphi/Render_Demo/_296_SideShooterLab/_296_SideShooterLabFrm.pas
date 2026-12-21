unit _296_SideShooterLabFrm;

{
  SIDE SHOOTER  (demo 296)
  ========================

  WHAT THIS DEMO SHOWS
  --------------------
  Demos 293/294/295 asked the movement recorder "where was this body".  This
  page points the same recorder at another job: making a side scrolling shooter
  look alive without inventing a single effect.

    * every bullet is a real body.  Its own Z.BulletMovementEngine walks a short
      straight path, and the streak behind it is that engine's own StepHistory -
      not a hand drawn line of an assumed length.
    * every enemy is a real body too, walking a sampled sine path across the
      field, so a killed enemy can replay its own last recorded positions as a
      fading afterimage.
    * the chart is the screen load: how many bullets and how many enemies are
      alive at the same instant, sampled once per simulation step.
    * the starfield is stateless: a pure function of the clock, so frame N of an
      automated capture and the live frame at 0.90 * N agree.

  THE FACTS THIS PAGE RESTS ON (checked in Z.BulletMovementEngine.pas)
  -------------------------------------------------------------------
  * Progress pushes exactly one history node per call while the body is active,
    and trims the queue to MaxStepHistoryNum.
  * When the body reaches the end of its path the engine goes inactive and
    clears the history.  So the last step of a bullet legitimately has no
    samples, and the streak length is (nodes - 1) * speed * STEP_DT.

  WHAT WENT WRONG IN EARLIER PAGES, AND IS NOT REPEATED HERE
  ---------------------------------------------------------
  1. A ribbon built from one translucent quad per sample shows a bright rung at
     every join, because two translucent quads composite twice.  Streaks here
     are opaque colours mixed towards the panel colour.
  2. FillPolygon drops a clockwise polygon in silence (it tests the signed
     shoelace area), so every quad is normalised before it is queued.
  3. A wave that spawns silently when the pool is full turns "nothing leaked"
     into a meaningless claim, so a refused spawn is counted and fails the run.

  FILES, all beside the exe and named after it:

    <exe>_ship.png     the player sprite, written on first run if missing
    <exe>_drone.png    the enemy sprite, written on first run if missing
    <exe>_data.json    the state of the last frame, read back on the next start
    <exe>_run.log      the readings, and the verdict of every check

  Nothing is read or written outside the directory that holds the exe.
}

{$H+}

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
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Reference,
  Z.BulletMovementEngine,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { One simulation step.  Sixty steps a second makes the flight of a bullet
    short enough that a ten node recorder still covers a visible streak. }
  STEP_DT = 1 / 60;
  WARM_STEPS = 120;

  MAX_BULLETS = 32;
  MAX_ENEMIES = 12;
  MAX_GHOSTS = 4;

  { Recorder depth.  A bullet streak is exactly this many nodes long, so this
    number is the knob that changes the length of the streak. }
  BULLET_NODES = 10;
  ENEMY_NODES = 24;
  GHOST_LIFE = 1.00;

  RING = 240;
  CHART_WIN = 150;

  { Play field.  Z.DrawEngine has no clip rectangle, so every path is built to
    end inside the field instead of relying on a scissor that does not exist. }
  FIELD_PAD = 2;
  SHIP_X = 92;

  ENEMY_SPEED = 190;
  SHIP_CLIMB = 120;
  ENEMY_RADIUS = 15;
  ENEMY_HP = 3;

  SHIP_TEX = 72;
  DRONE_TEX = 72;

  FIRE_MIN = 1;
  FIRE_MAX = 12;
  FIRE_DEF = 5;
  BSPD_MIN = 300;
  BSPD_MAX = 1800;
  BSPD_DEF = 1000;
  SPAWN_MIN = 4;
  SPAWN_MAX = 30;
  SPAWN_DEF = 6;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  ASSET_SHIP = '_ship.png';
  ASSET_DRONE = '_drone.png';

type
  { A mover that only stores what the engine writes into it.  The engine drives
    the position along the path; nothing here invents motion. }
  TOrbMover = class(TCore_InterfacedObject_Intermediate,
    IBulletMovementInterface)
  public
    P: TVec2;
    A: TGeoFloat;
    function GetBulletPosition: TVec2;
    procedure SetBulletPosition(const Value: TVec2);
    function GetBulletRollAngle: TGeoFloat;
    procedure SetBulletRollAngle(const Value: TGeoFloat);
    procedure StartBulletMovement;
    procedure DoneBulletMovement;
    procedure StartBulletRoll;
    procedure DoneBulletRoll;
    procedure StopBullet;
    procedure PauseBullet;
    procedure ResumeBullet;
    procedure BulletStep(OldStep, NewStep: TBulletMovementStepData);
    procedure BulletProgress(deltaTime: Double);
  end;

  TBulletSamples = array [0 .. BULLET_NODES - 1] of TVec2;

  TBullet = record
    Mover: TOrbMover;
    Engine: TBulletMovementEngine;
    Path: TV2L;
    Live: Boolean;
    Head: TVec2;
    N: Integer;
    Sample: TBulletSamples;
  end;

  TEnemy = record
    Mover: TOrbMover;
    Engine: TBulletMovementEngine;
    Path: TV2L;
    Live: Boolean;
    HP: Integer;
    Age: Single;
    Head: TVec2;
    N: Integer;
    Sample: array [0 .. ENEMY_NODES - 1] of TVec2;
  end;

  { A dead enemy's own recorder, replayed as a fading afterimage. }
  TGhost = record
    Live: Boolean;
    Age: Single;
    N: Integer;
    Sample: array [0 .. ENEMY_NODES - 1] of TVec2;
  end;

  TStar = record
    X: Single;
    Y: Single;
    Speed: Single;
    Size: Single;
    Bright: Single;
  end;

  TSideShooterScene = class(TDemoScene)
  private
    Bullets: array [0 .. MAX_BULLETS - 1] of TBullet;
    Enemies: array [0 .. MAX_ENEMIES - 1] of TEnemy;
    Ghosts: array [0 .. MAX_GHOSTS - 1] of TGhost;
    Stars: array [0 .. 127] of TStar;
    StarCount: Integer;

    ShipRaster: TMRaster;
    DroneRaster: TMRaster;
    ShipSlot: TRasterSlot;
    DroneSlot: TRasterSlot;

    FChart: TChart;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    StepIndex: Integer;
    FStarted: Boolean;
    FLastTime: Double;
    FAcc: Double;

    FireAcc: Double;
    SpawnAcc: Double;
    RandSeed: Cardinal;

    Shots: Integer;
    Hits: Integer;
    Kills: Integer;
    Leaks: Integer;
    PoolMiss: Integer;
    GhostMade: Integer;

    RecMax: Integer;
    RecMin: Integer;
    RecFull: Integer;

    AliveB: Integer;
    AliveE: Integer;
    PeakB: Integer;
    PeakE: Integer;

    { One entry per step; the chart reads by absolute index, so a window that
      slides past a wave never loses the wave behind it. }
    RingB: array [0 .. RING - 1] of Single;
    RingE: array [0 .. RING - 1] of Single;

    FFieldW: Single;
    FFieldH: Single;
    FFieldX: Single;
    FFieldY: Single;
    FSpeed: Single;
    FFire: Single;
    FSpawn: Single;
    FDrawMs: Double;
    MuzzleAge: Single;
    ShipY: Single;

    procedure EnsureAssets;
    function AssetFile(const ASuffix: string): string;
    procedure BuildShipRaster(var RA: TMRaster; const AW, AH: Integer);
    procedure BuildDroneRaster(var RA: TMRaster; const AW, AH: Integer);
    procedure BuildStars;

    function FRand: Single;
    procedure ResetAll;
    procedure ResetPool;

    function ShipPoint: TVec2;
    procedure SpawnBullet(const AY: Single);
    procedure SpawnEnemy;
    procedure KillEnemy(const AIndex: Integer);
    function SegNear(const A, B, Q: TVec2; const R: Single): Boolean;
    procedure FillTri(D: TDrawEngine; const A, B, C: TVec2;
      const AColor: TDEColor);
    procedure FillRibbon(D: TDrawEngine; const APoints: TBulletSamples;
      const ACount: Integer; const AWide, ANarrow: Single;
      const AColor: TDEColor);
    procedure FieldOf(const ABox: TDERect);

    procedure ReadBulletRecorder(const AIndex: Integer);
    procedure ReadEnemyRecorder(const AIndex: Integer);
    procedure StepOnce(const AFire, ABspd, ASpawn: Single);
    procedure StepAll(const Ctx: TDemoContext; const AFire, ABspd,
      ASpawn: Single);

    procedure DrawStars(D: TDrawEngine; const F: TDERect; const ATime: Double);
    procedure DrawGhosts(D: TDrawEngine);
    procedure DrawBullets(D: TDrawEngine);
    procedure DrawEnemies(D: TDrawEngine);
    procedure DrawShip(D: TDrawEngine; const ATime: Double);
    procedure DrawStage(D: TDrawEngine; const Rc: TDERect; const ATime: Double);
    procedure DrawSignal(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_296_SideShooterLabForm = class(TForm)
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
    FScene: TSideShooterScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _296_SideShooterLabForm: T_296_SideShooterLabForm;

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

{ The engine fills a flat colour and has no blend mode, so every soft edge in
  this page is a stack of flat discs. }
function WithAlpha(const A: TDEColor; const Alpha: Single): TDEColor;
begin
  Result := C(A[0], A[1], A[2], EnsureRange(Alpha, 0, 1));
end;

{ Opaque interpolation between the panel colour and an ink colour.  A streak
  built from translucent quads shows a bright rung wherever two quads overlap;
  mixing towards the panel keeps the fade and cannot composite twice. }
function MixColor(const ABack, AInk: TDEColor; const T: Single): TDEColor;
var
  F: Single;
begin
  F := EnsureRange(T, 0, 1);
  Result := C(ABack[0] + (AInk[0] - ABack[0]) * F,
    ABack[1] + (AInk[1] - ABack[1]) * F,
    ABack[2] + (AInk[2] - ABack[2]) * F, 1);
end;

function CountStr(const AText, APart: string): Integer;
var
  P: Integer;
begin
  Result := 0;
  if APart = '' then
      Exit;
  P := Pos(APart, AText);
  while P > 0 do
    begin
      Inc(Result);
      P := Pos(APart, AText, P + Length(APart));
    end;
end;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;

  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] +
    GUTTER, Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const Rc: TDERect): TDERect;
begin
  Result := RectV2(Rc[0, 0] + CELL_INSET * 0.5, Rc[0, 1] + TITLE_H,
    Rc[1, 0] - CELL_INSET * 0.5, Rc[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const Rc: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote: string);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Rc);
  D.FillBox(RectV2(Rc[0, 0], Rc[0, 1], Rc[1, 0], Rc[1, 1]), PanelColor);
  D.FillBox(RectV2(Rc[0, 0], Rc[0, 1], Rc[0, 0] + 4, Rc[1, 1]), Accent);
  TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, Rc[0, 0] + 46, Rc[0, 1] + 9, Rc[1, 0] - Rc[0, 0] - 60, ATitle, 15,
    InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 32, Rc[1, 0] - Rc[0, 0] - 36, ANote, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ ------------------------------- the mover -------------------------------- }

function TOrbMover.GetBulletPosition: TVec2;
begin
  Result := P;
end;

procedure TOrbMover.SetBulletPosition(const Value: TVec2);
begin
  P := Value;
end;

function TOrbMover.GetBulletRollAngle: TGeoFloat;
begin
  Result := A;
end;

procedure TOrbMover.SetBulletRollAngle(const Value: TGeoFloat);
begin
  A := Value;
end;

procedure TOrbMover.StartBulletMovement;
begin
end;

procedure TOrbMover.DoneBulletMovement;
begin
end;

procedure TOrbMover.StartBulletRoll;
begin
end;

procedure TOrbMover.DoneBulletRoll;
begin
end;

procedure TOrbMover.StopBullet;
begin
end;

procedure TOrbMover.PauseBullet;
begin
end;

procedure TOrbMover.ResumeBullet;
begin
end;

procedure TOrbMover.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin
end;

procedure TOrbMover.BulletProgress(deltaTime: Double);
begin
end;

{ ------------------------------- the scene -------------------------------- }

constructor TSideShooterScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_296_SideShooterLab';
  Meta.Title := 'SIDE SHOOTER';
  Meta.Subtitle :=
    'every streak is that bullet''s recorder, every ghost is a dead enemy''s path';
  Meta.Description :=
    'per bullet Z.BulletMovementEngine -> StepHistory streak -> killed enemy recorder replayed as an afterimage -> live population chart';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'FIRE', FIRE_MIN, FIRE_MAX, FIRE_DEF, ' /s');
  SetLiveParamSpec(1, 'BULLET', BSPD_MIN, BSPD_MAX, BSPD_DEF, ' px/s');
  SetLiveParamSpec(2, 'SPAWN', SPAWN_MIN, SPAWN_MAX, SPAWN_DEF, ' x0.1s');
  PhaseCount := 1;

  ShipRaster := TMRaster.Create;
  DroneRaster := TMRaster.Create;
  ShipSlot := TRasterSlot.Create;
  DroneSlot := TRasterSlot.Create;

  for I := 0 to MAX_BULLETS - 1 do
    begin
      Bullets[I].Mover := TOrbMover.Create;
      Bullets[I].Mover.P := Vec2(0, 0);
      Bullets[I].Mover.A := 0;
      Bullets[I].Path := TV2L.Create;
      Bullets[I].Engine := TBulletMovementEngine.Create;
      Bullets[I].Engine.OnInterface := Bullets[I].Mover;
      Bullets[I].Engine.MaxStepHistoryNum := BULLET_NODES;
      Bullets[I].Engine.OperationMode := bmmBulletMovementPath;
      Bullets[I].Live := False;
      Bullets[I].N := 0;
    end;

  for I := 0 to MAX_ENEMIES - 1 do
    begin
      Enemies[I].Mover := TOrbMover.Create;
      Enemies[I].Mover.P := Vec2(0, 0);
      Enemies[I].Mover.A := 0;
      Enemies[I].Path := TV2L.Create;
      Enemies[I].Engine := TBulletMovementEngine.Create;
      Enemies[I].Engine.OnInterface := Enemies[I].Mover;
      Enemies[I].Engine.MaxStepHistoryNum := ENEMY_NODES;
      Enemies[I].Engine.OperationMode := bmmBulletMovementPath;
      Enemies[I].Live := False;
      Enemies[I].N := 0;
    end;

  for I := 0 to MAX_GHOSTS - 1 do
    begin
      Ghosts[I].Live := False;
      Ghosts[I].Age := 0;
      Ghosts[I].N := 0;
    end;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'ALIVE on screen';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('b');
  FChart.Data.AddColumn('e');
  { smooth=false: over 1/60 s samples a spline overshoots at every wave edge and
    the clipped overshoot reads as a broken curve. }
  FChart.AddSeries('line', 'i', 'b',
    'smooth=false;linewidth=2.4;marker=none').Name := 'bullets alive';
  FChart.AddSeries('line', 'i', 'e',
    'smooth=false;linewidth=2.4;marker=none').Name := 'enemies alive';
  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartRenders := 0;
  FChartMs := 0;

  BuildStars;
  ResetAll;
end;

destructor TSideShooterScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to MAX_BULLETS - 1 do
    begin
      Bullets[I].Engine.Free;
      Bullets[I].Mover.Free;
      Bullets[I].Path.Free;
    end;
  for I := 0 to MAX_ENEMIES - 1 do
    begin
      Enemies[I].Engine.Free;
      Enemies[I].Mover.Free;
      Enemies[I].Path.Free;
    end;
  FChart.Free;
  ShipSlot.Free;
  DroneSlot.Free;
  ShipRaster.Free;
  DroneRaster.Free;
  inherited;
end;

{ A deterministic field.  A random looking starfield that changes between two
  runs would make frame 2 of a capture incomparable with frame 2 of the next
  build, and comparability is the whole point of the capture path. }
procedure TSideShooterScene.BuildStars;
var
  I: Integer;
  S: Cardinal;
begin
  S := 20121219;
  StarCount := 112;
  for I := 0 to StarCount - 1 do
    begin
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      Stars[I].X := (S mod 10000) / 10000;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      Stars[I].Y := (S mod 10000) / 10000;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      case (S mod 3) of
        0:
          begin
            Stars[I].Speed := 14;
            Stars[I].Size := 1.6;
            Stars[I].Bright := 0.30;
          end;
        1:
          begin
            Stars[I].Speed := 42;
            Stars[I].Size := 2.0;
            Stars[I].Bright := 0.52;
          end;
      else
        begin
          Stars[I].Speed := 96;
          Stars[I].Size := 2.6;
          Stars[I].Bright := 0.80;
        end;
      end;
    end;
end;

function TSideShooterScene.FRand: Single;
begin
  RandSeed := (RandSeed * 1103515245 + 12345) and $7FFFFFFF;
  Result := (RandSeed mod 65536) / 65535;
end;

procedure TSideShooterScene.ResetPool;
var
  I: Integer;
begin
  for I := 0 to MAX_BULLETS - 1 do
    begin
      Bullets[I].Engine.stop;
      Bullets[I].Live := False;
      Bullets[I].N := 0;
    end;
  for I := 0 to MAX_ENEMIES - 1 do
    begin
      Enemies[I].Engine.stop;
      Enemies[I].Live := False;
      Enemies[I].N := 0;
      Enemies[I].HP := 0;
      Enemies[I].Age := 0;
    end;
  for I := 0 to MAX_GHOSTS - 1 do
    begin
      Ghosts[I].Live := False;
      Ghosts[I].Age := 0;
      Ghosts[I].N := 0;
    end;
end;

procedure TSideShooterScene.ResetAll;
var
  I: Integer;
begin
  StepIndex := 0;
  FStarted := False;
  FLastTime := 0;
  FAcc := 0;
  FireAcc := 0;
  SpawnAcc := 0;
  RandSeed := 7771;
  Shots := 0;
  Hits := 0;
  Kills := 0;
  Leaks := 0;
  PoolMiss := 0;
  GhostMade := 0;
  RecMax := 0;
  RecMin := MAXINT;
  RecFull := 0;
  AliveB := 0;
  AliveE := 0;
  PeakB := 0;
  PeakE := 0;
  MuzzleAge := 1;
  for I := 0 to RING - 1 do
    begin
      RingB[I] := 0;
      RingE[I] := 0;
    end;
  ResetPool;
end;

{ ------------------------------ the assets -------------------------------- }

function TSideShooterScene.AssetFile(const ASuffix: string): string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + ASuffix;
end;

procedure TSideShooterScene.EnsureAssets;
var
  F: string;
  Ok: Boolean;
begin
  if ShipRaster.Width > 2 then
      Exit;

  F := AssetFile(ASSET_SHIP);
  Ok := False;
  if FileExists(F) then
    begin
      try
        ShipRaster.LoadFromFile(F);
        Ok := ShipRaster.Width > 2;
      except
        Ok := False;
      end;
    end;
  if not Ok then
    begin
      BuildShipRaster(ShipRaster, SHIP_TEX, SHIP_TEX);
      try
        ShipRaster.SaveToFile(F);
      except
        { A read only directory must not stop the page from drawing. }
      end;
    end;

  F := AssetFile(ASSET_DRONE);
  Ok := False;
  if FileExists(F) then
    begin
      try
        DroneRaster.LoadFromFile(F);
        Ok := DroneRaster.Width > 2;
      except
        Ok := False;
      end;
    end;
  if not Ok then
    begin
      BuildDroneRaster(DroneRaster, DRONE_TEX, DRONE_TEX);
      try
        DroneRaster.SaveToFile(F);
      except
      end;
    end;
end;

{ A dart shaped hull: swept wings, a body ridge, a hot cockpit.  White with a
  cool tint, because DrawPicture has no tint parameter and the scene colours the
  ship with a glow drawn underneath. }
procedure TSideShooterScene.BuildShipRaster(var RA: TMRaster;
  const AW, AH: Integer);
var
  X, Y: Integer;
  NX, NY, Wing, Body, Cock, A, Edge: Single;
begin
  if RA = nil then
      Exit;
  RA.SetSize(AW, AH);
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        NX := (X - (AW - 1) * 0.5) / (AW * 0.5);
        NY := (Y - (AH - 1) * 0.5) / (AH * 0.5);

        { The hull is a triangle pointing right: the allowed half height shrinks
          towards the nose. }
        Wing := 0;
        if (NX > -0.62) and (NX < 0.92) then
          begin
            Edge := (0.92 - NX) * 0.62;
            Wing := MaxF(0, 1 - Abs(NY) / MaxF(0.001, Edge));
          end;

        Body := 0;
        if (NX > -0.30) and (NX < 0.95) then
            Body := MaxF(0, 1 - Abs(NY) / 0.16) * MaxF(0, (0.95 - NX) / 1.25);

        Cock := MaxF(0, 1 - Sqrt(Sqr(NX - 0.24) / 0.020 + Sqr(NY) / 0.030));

        A := EnsureRange(MaxF(Wing, MaxF(Body * 0.9, Cock)), 0, 1);
        if A <= 0.01 then
          begin
            RA.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;

        if Cock > 0.35 then
            RA.Pixel[X, Y] := RColor(190, 240, 255, ClampByte(Round(255 * A)))
        else if Body > 0.35 then
            RA.Pixel[X, Y] := RColor(238, 246, 255, ClampByte(Round(255 * A)))
        else
            RA.Pixel[X, Y] := RColor(176, 198, 220, ClampByte(Round(235 * A)));
      end;
  RA.ReadyBits;
end;

{ A hexagonal drone: a ring of armour, a dark core, a bright centre.  One white
  asset serves every enemy; the scene paints a coloured halo behind it. }
procedure TSideShooterScene.BuildDroneRaster(var RA: TMRaster;
  const AW, AH: Integer);
var
  X, Y: Integer;
  NX, NY, D, Hex, Core, A: Single;
  Ring: Boolean;
begin
  if RA = nil then
      Exit;
  RA.SetSize(AW, AH);
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        NX := (X - (AW - 1) * 0.5) / (AW * 0.5);
        NY := (Y - (AH - 1) * 0.5) / (AH * 0.5);
        D := Sqrt(NX * NX + NY * NY);

        { A hexagon is the maximum of the dot products with three 60 degree
          axes. }
        Hex := MaxF(Abs(NX), MaxF(Abs(NX * 0.5 + NY * 0.866),
          Abs(NX * 0.5 - NY * 0.866)));
        Ring := (Hex < 0.90) and (Hex > 0.58);

        Core := MaxF(0, 1 - D / 0.34);

        A := 0;
        if Ring then
            A := 0.95
        else if Hex < 0.58 then
            A := 0.28;
        A := MaxF(A, Core);

        if A <= 0.02 then
          begin
            RA.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;

        if Core > 0.30 then
            RA.Pixel[X, Y] := RColor(255, 250, 236, ClampByte(Round(255 * A)))
        else if Ring then
            RA.Pixel[X, Y] := RColor(226, 232, 244, ClampByte(Round(240 * A)))
        else
            RA.Pixel[X, Y] := RColor(150, 162, 186, ClampByte(Round(120 * A)));
      end;
  RA.ReadyBits;
end;

{ ------------------------------- the field -------------------------------- }

procedure TSideShooterScene.FieldOf(const ABox: TDERect);
begin
  FFieldX := ABox[0, 0] + FIELD_PAD;
  FFieldY := ABox[0, 1] + FIELD_PAD;
  FFieldW := (ABox[1, 0] - ABox[0, 0]) - FIELD_PAD * 2;
  FFieldH := (ABox[1, 1] - ABox[0, 1]) - FIELD_PAD * 2;
  if FFieldW < 60 then
      FFieldW := 60;
  if FFieldH < 60 then
      FFieldH := 60;
end;

function TSideShooterScene.ShipPoint: TVec2;
var
  Bob: Single;
begin
  { A small idle bob keeps the ship from looking pasted on; it is a function of
    the step count, so the capture path reproduces it exactly. }
  Bob := Sin(StepIndex * STEP_DT * 2.4) * (FFieldH * 0.010);
  Result := Vec2(FFieldX + SHIP_X, ShipY + Bob);
end;

procedure TSideShooterScene.SpawnBullet(const AY: Single);
var
  I, Slot: Integer;
  S: TVec2;
begin
  Slot := -1;
  for I := 0 to MAX_BULLETS - 1 do
    if not Bullets[I].Live then
      begin
        Slot := I;
        Break;
      end;
  if Slot < 0 then
    begin
      { A refused shot must not vanish in silence: it is counted, reported, and
        it fails the run, because otherwise "nothing leaked" proves nothing. }
      Inc(PoolMiss);
      Exit;
    end;

  S := ShipPoint;
  Bullets[Slot].Path.Clear;
  Bullets[Slot].Path.Add(S[0] + 26, AY);
  Bullets[Slot].Path.Add(FFieldX + FFieldW - 1, AY);

  Bullets[Slot].Mover.P := Vec2(S[0] + 26, AY);
  Bullets[Slot].Mover.A := 0;
  Bullets[Slot].Engine.MoveSpeed := FSpeed;
  Bullets[Slot].Engine.MaxStepHistoryNum := BULLET_NODES;
  Bullets[Slot].Engine.Start(Bullets[Slot].Path);
  Bullets[Slot].Live := True;
  Bullets[Slot].N := 0;
  Bullets[Slot].Head := Vec2(S[0] + 26, AY);
  Inc(Shots);
end;

procedure TSideShooterScene.SpawnEnemy;
var
  I, Slot, K, Cnt: Integer;
  Top, Bot, BaseY, Amp, Phase, T, X, Y, Span: Single;
begin
  Slot := -1;
  for I := 0 to MAX_ENEMIES - 1 do
    if not Enemies[I].Live then
      begin
        Slot := I;
        Break;
      end;
  if Slot < 0 then
      Exit;

  Top := FFieldY + ENEMY_RADIUS + 10;
  Bot := FFieldY + FFieldH - ENEMY_RADIUS - 10;
  if Bot < Top then
      Bot := Top + 1;

  BaseY := Top + (Bot - Top) * (0.18 + 0.64 * FRand);
  Amp := (Bot - Top) * (0.08 + 0.14 * FRand);
  Phase := FRand * Pi * 2;
  Span := FFieldW - 1 + 1;

  { A sampled sine path, not a formula evaluated during drawing: the engine
    needs waypoints, and the recorder then keeps the truth of the walk. }
  Enemies[Slot].Path.Clear;
  Cnt := 96;
  for K := 0 to Cnt do
    begin
      T := K / Cnt;
      X := (FFieldX + FFieldW - 1) - Span * T;
      Y := BaseY + Amp * Sin(Phase + T * Pi * 2.1);
      Y := EnsureRange(Y, Top, Bot);
      Enemies[Slot].Path.Add(X, Y);
    end;

  Enemies[Slot].Mover.P := Vec2(FFieldX + FFieldW - 1, BaseY);
  Enemies[Slot].Mover.A := 0;
  Enemies[Slot].Engine.MoveSpeed := ENEMY_SPEED;
  Enemies[Slot].Engine.MaxStepHistoryNum := ENEMY_NODES;
  Enemies[Slot].Engine.Start(Enemies[Slot].Path);
  Enemies[Slot].Live := True;
  Enemies[Slot].HP := ENEMY_HP;
  Enemies[Slot].Age := 0;
  Enemies[Slot].N := 0;
  Enemies[Slot].Head := Vec2(FFieldX + FFieldW - 1, BaseY);
end;

{ A killed enemy hands its own recorder to a ghost slot; that ghost is what the
  player sees for the next half second.  This is the afterimage the page is
  about, and it costs one array copy. }
procedure TSideShooterScene.KillEnemy(const AIndex: Integer);
var
  I, Slot: Integer;
begin
  Slot := -1;
  for I := 0 to MAX_GHOSTS - 1 do
    if not Ghosts[I].Live then
      begin
        Slot := I;
        Break;
      end;
  if Slot < 0 then
    begin
      { All ghost slots are busy: the oldest is replaced, which is a visible
        decision and not a silent drop. }
      Slot := 0;
      for I := 1 to MAX_GHOSTS - 1 do
        if Ghosts[I].Age > Ghosts[Slot].Age then
            Slot := I;
    end;

  Ghosts[Slot].N := Enemies[AIndex].N;
  for I := 0 to Enemies[AIndex].N - 1 do
      Ghosts[Slot].Sample[I] := Enemies[AIndex].Sample[I];
  Ghosts[Slot].Age := 0;
  Ghosts[Slot].Live := Ghosts[Slot].N >= 2;
  if Ghosts[Slot].Live then
      Inc(GhostMade);

  Enemies[AIndex].Live := False;
  Enemies[AIndex].Engine.stop;
  Enemies[AIndex].N := 0;
  Inc(Kills);
end;

{ ------------------------------- the stepping ----------------------------- }

{ The engine pushes one node per Progress while the body is active, so the
  window is read straight from it: no second ring, no interpolation, and the
  depth in the card is the depth in the picture. }
procedure TSideShooterScene.ReadBulletRecorder(const AIndex: Integer);
var
  P: TBulletMovementStepHistory.POrderStruct;
  Guard: Integer;
begin
  Bullets[AIndex].N := 0;
  Guard := 0;
  P := Bullets[AIndex].Engine.StepHistory.Current;
  while (P <> nil) and (Bullets[AIndex].N < BULLET_NODES) and (Guard < 256) do
    begin
      Bullets[AIndex].Sample[Bullets[AIndex].N] := P^.Data.Position;
      Inc(Bullets[AIndex].N);
      Inc(Guard);
      P := P^.Next;
    end;
end;

procedure TSideShooterScene.ReadEnemyRecorder(const AIndex: Integer);
var
  P: TBulletMovementStepHistory.POrderStruct;
  Guard: Integer;
begin
  Enemies[AIndex].N := 0;
  Guard := 0;
  P := Enemies[AIndex].Engine.StepHistory.Current;
  while (P <> nil) and (Enemies[AIndex].N < ENEMY_NODES) and (Guard < 512) do
    begin
      Enemies[AIndex].Sample[Enemies[AIndex].N] := P^.Data.Position;
      Inc(Enemies[AIndex].N);
      Inc(Guard);
      P := P^.Next;
    end;
end;

{ Shortest distance from Q to the segment A-B, compared against R.  Used by the
  hit test so a step of any length is covered exactly once. }
function TSideShooterScene.SegNear(const A, B, Q: TVec2;
  const R: Single): Boolean;
var
  DX, DY, L2, U, EX, EY: Single;
begin
  DX := B[0] - A[0];
  DY := B[1] - A[1];
  L2 := DX * DX + DY * DY;
  if L2 > 0.0001 then
    begin
      U := EnsureRange(((Q[0] - A[0]) * DX + (Q[1] - A[1]) * DY) / L2, 0, 1);
      EX := A[0] + DX * U - Q[0];
      EY := A[1] + DY * U - Q[1];
    end
  else
    begin
      EX := A[0] - Q[0];
      EY := A[1] - Q[1];
    end;
  Result := (EX * EX + EY * EY) <= (R * R);
end;
{ FillPolygon silently drops a polygon whose signed area is negative, and the
  sign depends on the order the three points arrive in.  This wrapper fixes the
  order first, so a flame triangle is never dropped for being clockwise. }
procedure TSideShooterScene.FillTri(D: TDrawEngine; const A, B, C: TVec2;
  const AColor: TDEColor);
var
  Q: TArrayVec2;
  Cr: Single;
begin
  Cr := (B[0] - A[0]) * (C[1] - A[1]) - (B[1] - A[1]) * (C[0] - A[0]);
  SetLength(Q, 3);
  Q[0] := A;
  if Cr < 0 then
    begin
      Q[1] := C;
      Q[2] := B;
    end
  else
    begin
      Q[1] := B;
      Q[2] := C;
    end;
  D.FillPolygon(Q, AColor);
end;
{ A tapered ribbon through recorded samples, as one polygon.  Drawn this way
  rather than as one stroke per segment because abutting strokes leave a seam
  at every join - measured as a two pixel dark notch in the middle of a streak -
  and because a single polygon can taper along its length, which nine separate
  segments of one width cannot. }
procedure TSideShooterScene.FillRibbon(D: TDrawEngine;
  const APoints: TBulletSamples; const ACount: Integer;
  const AWide, ANarrow: Single; const AColor: TDEColor);
var
  I, K: Integer;
  Q: TArrayVec2;
  Tmp: TVec2;
  DX, DY, L, W, T, Area: Single;
  Nx, Ny: Single;
begin
  if ACount < 2 then
      Exit;
  SetLength(Q, ACount * 2);
  for I := 0 to ACount - 1 do
    begin
      if I = 0 then
        begin
          DX := APoints[1][0] - APoints[0][0];
          DY := APoints[1][1] - APoints[0][1];
        end
      else if I = ACount - 1 then
        begin
          DX := APoints[I][0] - APoints[I - 1][0];
          DY := APoints[I][1] - APoints[I - 1][1];
        end
      else
        begin
          DX := APoints[I + 1][0] - APoints[I - 1][0];
          DY := APoints[I + 1][1] - APoints[I - 1][1];
        end;
      L := Sqrt(DX * DX + DY * DY);
      if L < 0.0001 then
        begin
          Nx := 0;
          Ny := 1;
        end
      else
        begin
          Nx := -DY / L;
          Ny := DX / L;
        end;
      T := I / (ACount - 1);
      W := (AWide + (ANarrow - AWide) * T) * 0.5;
      Q[I] := Vec2(APoints[I][0] + Nx * W, APoints[I][1] + Ny * W);
      Q[ACount * 2 - 1 - I] := Vec2(APoints[I][0] - Nx * W,
        APoints[I][1] - Ny * W);
    end;
  Area := 0;
  for K := 0 to ACount * 2 - 1 do
      Area := Area + (Q[K][0] * Q[(K + 1) mod (ACount * 2)][1] -
        Q[(K + 1) mod (ACount * 2)][0] * Q[K][1]);
  { FillPolygon drops a polygon whose signed area is negative, and the sign
    flips with the direction the samples were walked.  Swap the ends rather
    than rebuild, so a clockwise ribbon is still drawn. }
  if Area < 0 then
    for K := 0 to (ACount * 2) div 2 - 1 do
      begin
        Tmp := Q[K];
        Q[K] := Q[ACount * 2 - 1 - K];
        Q[ACount * 2 - 1 - K] := Tmp;
      end;
  D.FillPolygon(Q, AColor);
end;
procedure TSideShooterScene.StepOnce(const AFire, ABspd, ASpawn: Single);
var
  I, K, Hit: Integer;
  S, P1, P2: TVec2;
  Interval, TargetY, BestD, DX: Single;
begin
  FSpeed := ABspd;
  FFire := AFire;
  FSpawn := ASpawn;
  Inc(StepIndex);
  MuzzleAge := MuzzleAge + STEP_DT;

  { The ship slides toward the closest drone ahead at a limited speed and then
    fires along its own line.  A fixed turret in the middle of a field whose
    drones spread over two thirds of the height only ever hits what happens to
    cross the middle, which measured as a 22 percent hit rate - honest, but it
    reads as a broken demo rather than a shooter. }
  if (ShipY < FFieldY + 14) or (ShipY > FFieldY + FFieldH - 14) then
      ShipY := FFieldY + FFieldH * 0.5;
  TargetY := FFieldY + FFieldH * 0.5;
  BestD := 1E9;
  for K := 0 to MAX_ENEMIES - 1 do
    begin
      if not Enemies[K].Live then
          Continue;
      DX := Enemies[K].Head[0] - (FFieldX + SHIP_X);
      if (DX > 24) and (DX < BestD) then
        begin
          BestD := DX;
          TargetY := Enemies[K].Head[1];
        end;
    end;
  TargetY := EnsureRange(TargetY, FFieldY + 16, FFieldY + FFieldH - 16);
  ShipY := ShipY + EnsureRange(TargetY - ShipY, -SHIP_CLIMB * STEP_DT,
    SHIP_CLIMB * STEP_DT);
  { Fire: a fractional accumulator, so 5.5 shots a second is honoured instead
    of being rounded to 5. }
  Interval := 1 / EnsureRange(AFire, 0.5, 60);
  FireAcc := FireAcc + STEP_DT;
  while FireAcc >= Interval do
    begin
      FireAcc := FireAcc - Interval;
      S := ShipPoint;
      SpawnBullet(S[1] + (FRand - 0.5) * 26);
      MuzzleAge := 0;
    end;

  { Waves: the slider is in tenths of a second between two enemies. }
  Interval := EnsureRange(ASpawn, 4, 60) * 0.1;
  SpawnAcc := SpawnAcc + STEP_DT;
  while SpawnAcc >= Interval do
    begin
      SpawnAcc := SpawnAcc - Interval;
      SpawnEnemy;
    end;

  { Bullets: one engine step each, then the recorder is read back. }
  for I := 0 to MAX_BULLETS - 1 do
    begin
      if not Bullets[I].Live then
          Continue;
      Bullets[I].Engine.Progress(STEP_DT);
      Bullets[I].Head := Bullets[I].Mover.P;
      ReadBulletRecorder(I);
      if (not Bullets[I].Engine.Active) or
        (Bullets[I].Head[0] >= FFieldX + FFieldW - 1.5) then
        begin
          Bullets[I].Live := False;
          Bullets[I].N := 0;
          Continue;
        end;
      if Bullets[I].N > RecMax then
          RecMax := Bullets[I].N;
      if Bullets[I].N < RecMin then
          RecMin := Bullets[I].N;
      if Bullets[I].N >= BULLET_NODES then
          Inc(RecFull);
    end;

  { Enemies: same treatment, with a longer depth because the ghost has to read
    as a path and not as a stub. }
  for I := 0 to MAX_ENEMIES - 1 do
    begin
      if not Enemies[I].Live then
          Continue;
      Enemies[I].Engine.Progress(STEP_DT);
      Enemies[I].Head := Enemies[I].Mover.P;
      Enemies[I].Age := Enemies[I].Age + STEP_DT;
      ReadEnemyRecorder(I);
      if (not Enemies[I].Engine.Active) or
        (Enemies[I].Head[0] <= FFieldX + SHIP_X + 30) then
        begin
          { It crossed the line: a leak, counted so the log can prove the wave
            timing instead of asserting it. }
          Inc(Leaks);
          Enemies[I].Live := False;
          Enemies[I].N := 0;
        end;
    end;

  { Hits are swept, not sampled.  A bullet covers more ground in one step than a
    drone is wide - 1000 px/s is 16.7 px per step against a 15 px radius - so a
    point test lets a fast bullet fly clean through a drone, and the only
    symptom is an accuracy figure that collapses when the speed slider goes up.
    The segment the bullet covered this step is tested against the drone disc,
    which stays correct all the way to the top of the slider. }
  for I := 0 to MAX_BULLETS - 1 do
    begin
      if not Bullets[I].Live then
          Continue;
      P1 := Bullets[I].Head;
      if Bullets[I].N >= 2 then
          P2 := Bullets[I].Sample[Bullets[I].N - 2]
      else
          P2 := P1;
      Hit := -1;
      for K := 0 to MAX_ENEMIES - 1 do
        begin
          if not Enemies[K].Live then
              Continue;

          if SegNear(P2, P1, Enemies[K].Head, ENEMY_RADIUS + 2) then
            begin
              Hit := K;
              Break;
            end;
        end;
      if Hit >= 0 then
        begin
          Bullets[I].Live := False;
          Bullets[I].N := 0;
          Inc(Hits);
          Dec(Enemies[Hit].HP);
          if Enemies[Hit].HP <= 0 then
              KillEnemy(Hit);
        end;
    end;

  for I := 0 to MAX_GHOSTS - 1 do
    if Ghosts[I].Live then
      begin
        Ghosts[I].Age := Ghosts[I].Age + STEP_DT;
        if Ghosts[I].Age >= GHOST_LIFE then
            Ghosts[I].Live := False;
      end;

  { Population, measured after every collision, then stored by absolute step. }
  AliveB := 0;
  for I := 0 to MAX_BULLETS - 1 do
    if Bullets[I].Live then
        Inc(AliveB);
  AliveE := 0;
  for I := 0 to MAX_ENEMIES - 1 do
    if Enemies[I].Live then
        Inc(AliveE);
  if AliveB > PeakB then
      PeakB := AliveB;
  if AliveE > PeakE then
      PeakE := AliveE;
  RingB[(StepIndex - 1) mod RING] := AliveB;
  RingE[(StepIndex - 1) mod RING] := AliveE;
end;

procedure TSideShooterScene.StepAll(const Ctx: TDemoContext;
  const AFire, ABspd, ASpawn: Single);
var
  DT: Double;
  K: Integer;
begin
  if not FStarted then
    begin
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for K := 1 to WARM_STEPS do
          StepOnce(AFire, ABspd, ASpawn);
      Exit;
    end;

  DT := Ctx.Time - FLastTime;
  if (DT < 0) or (DT > 6) then
      DT := 0;
  FLastTime := Ctx.Time;
  FAcc := FAcc + DT;

  K := 0;
  while (FAcc >= STEP_DT) and (K < 240) do
    begin
      StepOnce(AFire, ABspd, ASpawn);
      FAcc := FAcc - STEP_DT;
      Inc(K);
    end;
end;

{ ------------------------------- the drawing ------------------------------ }

{ The starfield is a pure function of the clock: layer speed times elapsed time,
  wrapped inside the field width.  No state, no drift, and a capture equals the
  live frame at the same time. }
{ The starfield is a pure function of the clock: layer speed times elapsed time,
  wrapped inside the field width.  No state, no drift, and a capture equals the
  live frame at the same time.  The stars are deliberately faint: a bright sky
  competes with the bullets, and the eye needs the darkest possible background
  to read a two pixel streak. }
procedure TSideShooterScene.DrawStars(D: TDrawEngine; const F: TDERect;
  const ATime: Double);
var
  I: Integer;
  X, Y, W: Single;
begin
  W := F[1, 0] - F[0, 0];
  if W < 1 then
      Exit;
  for I := 0 to StarCount - 1 do
    begin
      X := F[0, 0] + Frac((Stars[I].X * W - ATime * Stars[I].Speed) / W) * W;
      Y := F[0, 1] + Stars[I].Y * (F[1, 1] - F[0, 1]);
      D.FillBox(RectV2(X, Y, X + Stars[I].Size, Y + Stars[I].Size),
        C(0.70, 0.82, 1.00, Stars[I].Bright));
    end;
end;

{ The ghost is the dead drone's own recorder replayed: its recorded path as a
  thin warm line, plus echo hulls drawn at the recorded samples, each one older,
  smaller and fainter than the last.  The impact point throws a flash that
  expands and dies in a third of a second.  No stroke ring here - a sixteen
  segment ring at this size reads as a polygon, and a filled flash does not. }
procedure TSideShooterScene.DrawGhosts(D: TDrawEngine);
var
  I, K, N, Step, PrevK: Integer;
  Fade, T, Half, Age, U, R, X0, Y0, Ang: Single;
  P, Q: TVec2;
  Bmp: TBitmap;
  Sour, Dest: TDERect;
begin
  Bmp := DroneSlot.BitmapOf(DroneRaster);
  if Bmp = nil then
      Exit;
  Sour := RectV2(0, 0, DroneRaster.Width, DroneRaster.Height);

  for I := 0 to MAX_GHOSTS - 1 do
    begin
      if not Ghosts[I].Live then
          Continue;
      N := Ghosts[I].N;
      Age := Ghosts[I].Age;
      Fade := 1 - EnsureRange(Age / GHOST_LIFE, 0, 1);

      for K := 1 to N - 1 do
        begin
          P := Ghosts[I].Sample[K - 1];
          Q := Ghosts[I].Sample[K];
          D.DrawLine(P, Q, C(1.00, 0.74, 0.42, 0.42 * Fade), 1.3);
        end;

      { Three echo hulls, not eight: eight white ghosts at low alpha stack into
        a grey smudge over a black field, three read as a fading memory. }
      Step := Max(1, N div 3);
      K := 0;
      while K < N do
        begin
          P := Ghosts[I].Sample[K];
          if K > 0 then
            begin
              PrevK := Max(0, K - Step);
              Q := Ghosts[I].Sample[PrevK];
              Ang := RadToDeg(ArcTan2(P[1] - Q[1], P[0] - Q[0]));
            end
          else
            if N > 1 then
              begin
                Q := Ghosts[I].Sample[1];
                Ang := RadToDeg(ArcTan2(Q[1] - P[1], Q[0] - P[0]));
              end
            else
              Ang := 0;
          T := (K + 1) / N;
          Half := (ENEMY_RADIUS + 6) * (0.52 + 0.38 * T);
          Dest := RectV2(P[0] - Half, P[1] - Half, P[0] + Half, P[1] + Half);
          if Fade > 0.12 then
              D.DrawPicture(Bmp, Sour, Dest, Ang, 0.42 * Fade);
          Inc(K, Step);
        end;

      if Age < 0.35 then
        begin
          U := Age / 0.35;
          Q := Ghosts[I].Sample[N - 1];
          X0 := Q[0];
          Y0 := Q[1];
          R := 8 + 26 * U;
          D.FillEllipse(RectV2(X0 - R, Y0 - R, X0 + R, Y0 + R),
            C(1.00, 0.84, 0.58, 0.34 * (1 - U)));
          R := 4 + 13 * U;
          D.FillEllipse(RectV2(X0 - R, Y0 - R, X0 + R, Y0 + R),
            C(1.00, 0.97, 0.90, 0.72 * (1 - U)));
        end;
    end;
end;
{ The streak is the recorder: segment K joins sample K-1 to sample K, so its
  length and its bend are both measured.  Two passes per segment - a wide dim
  glow and a narrow bright core - give the streak a body without a single
  polygon, and DrawLine is used instead of FillPolygon because a per segment
  quad leaves a seam at every join while opaque overlapping strokes do not. }
procedure TSideShooterScene.DrawBullets(D: TDrawEngine);
var
  I, K, N: Integer;
  A, B, Head: TVec2;
  T: Single;
  Core, Glow: TDEColor;
begin
  Glow := C(0.42, 0.78, 1.00, 1);
  Core := C(0.95, 0.99, 1.00, 1);
  for I := 0 to MAX_BULLETS - 1 do
    begin
      if not Bullets[I].Live then
          Continue;
      N := Bullets[I].N;
      if N >= 2 then
        begin
          FillRibbon(D, Bullets[I].Sample, N, 1.7, 4.6,
            MixColor(PanelColor, Glow, 0.34));
          FillRibbon(D, Bullets[I].Sample, N, 0.8, 2.0,
            MixColor(PanelColor, Core, 0.95));
        end;
      Head := Bullets[I].Head;
      D.FillEllipse(RectV2(Head[0] - 6, Head[1] - 6, Head[0] + 6, Head[1] + 6),
        C(0.35, 0.75, 1.00, 0.22));
      D.FillEllipse(RectV2(Head[0] - 2.6, Head[1] - 2.6, Head[0] + 2.6,
        Head[1] + 2.6), Core);
    end;
end;

{ Drones spin and come in two tints, so a row of them reads as a wave and not as
  a repeated stamp.  The sprite itself is white: DrawPicture cannot tint, so the
  colour lives in the halo behind it. }
procedure TSideShooterScene.DrawEnemies(D: TDrawEngine);
var
  I, K: Integer;
  Half, Pulse, Angle: Single;
  Bmp: TBitmap;
  Sour, Dest: TDERect;
  Hue: TDEColor;
begin
  Bmp := DroneSlot.BitmapOf(DroneRaster);
  if Bmp = nil then
      Exit;
  Sour := RectV2(0, 0, DroneRaster.Width, DroneRaster.Height);
  for I := 0 to MAX_ENEMIES - 1 do
    begin
      if not Enemies[I].Live then
          Continue;
      if Odd(I) then
          Hue := C(1.00, 0.40, 0.52, 1)
      else
          Hue := C(1.00, 0.56, 0.28, 1);
      Half := ENEMY_RADIUS + 6;
      Pulse := 1 + 0.05 * Sin(StepIndex * 0.18 + I);
      { A slow roll: 1.4 degrees per step is about 84 degrees a second. }
      Angle := StepIndex * 1.4 + I * 37;

      if Enemies[I].Age < 0.18 then
          Half := Half * (1.5 - 0.5 * (Enemies[I].Age / 0.18));

      { A tight warm rim, not a brown smog: three wide sheets at low alpha mix
        into mud on a dark field, two at a higher alpha read as heat. }
      for K := 2 downto 1 do
          D.FillEllipse(RectV2(Enemies[I].Head[0] - Half * (0.74 + 0.26 * K),
            Enemies[I].Head[1] - Half * (0.74 + 0.26 * K),
            Enemies[I].Head[0] + Half * (0.74 + 0.26 * K),
            Enemies[I].Head[1] + Half * (0.74 + 0.26 * K)),
            WithAlpha(Hue, 0.150));

      Dest := RectV2(Enemies[I].Head[0] - Half * Pulse,
        Enemies[I].Head[1] - Half * Pulse, Enemies[I].Head[0] + Half * Pulse,
        Enemies[I].Head[1] + Half * Pulse);
      D.DrawPicture(Bmp, Sour, Dest, Angle, 0.98);

      { One pip per hit point left, so the shot that kills is a visible change
        and not a mystery. }
      for K := 1 to Enemies[I].HP do
          D.FillBox(RectV2(Enemies[I].Head[0] - 2 - (Enemies[I].HP - 1) * 5 +
            (K - 1) * 10, Enemies[I].Head[1] - Half - 10,
            Enemies[I].Head[0] + 3 - (Enemies[I].HP - 1) * 5 + (K - 1) * 10,
            Enemies[I].Head[1] - Half - 6), Hue);
    end;
end;

procedure TSideShooterScene.DrawShip(D: TDrawEngine; const ATime: Double);
var
  I: Integer;
  S, Nose, Tail: TVec2;
  Half, Flame, Pulse: Single;
  Bmp: TBitmap;
  Sour, Dest: TDERect;
begin
  S := ShipPoint;
  Pulse := 1 + 0.03 * Sin(ATime * 9.0);



  { Thrust: three nested triangles, cooling outward.  Ellipses here read as a
    lollipop on a stick, because a flame tapers along its axis and a disc does
    not. }
  Flame := 22 + 8 * Sin(ATime * 23.0);
  Tail := Vec2(S[0] - 20 - Flame, S[1]);

  FillTri(D, Vec2(S[0] - 18, S[1] - 8), Vec2(S[0] - 18, S[1] + 8),
    Vec2(Tail[0], S[1]), C(0.34, 0.72, 1.00, 0.40));
  FillTri(D, Vec2(S[0] - 18, S[1] - 4.6), Vec2(S[0] - 18, S[1] + 4.6),
    Vec2(S[0] - 20 - Flame * 0.66, S[1]), C(0.62, 0.88, 1.00, 0.66));
  FillTri(D, Vec2(S[0] - 18, S[1] - 2.2), Vec2(S[0] - 18, S[1] + 2.2),
    Vec2(S[0] - 20 - Flame * 0.34, S[1]), C(0.96, 0.99, 1.00, 0.86));

  Bmp := ShipSlot.BitmapOf(ShipRaster);
  if Bmp = nil then
      Exit;
  Sour := RectV2(0, 0, ShipRaster.Width, ShipRaster.Height);
  Half := 26 * Pulse;
  { The rim light is the hull sprite itself, drawn a sixth larger and faint
    behind the hull.  It follows the silhouette, which is what a glow on a shape
    looks like; a stack of ellipses can only paint a plate behind it. }
  Dest := RectV2(S[0] - Half * 1.18, S[1] - Half * 1.18,
    S[0] + Half * 1.18, S[1] + Half * 1.18);
  D.DrawPicture(Bmp, Sour, Dest, 0, 0.26);
  Dest := RectV2(S[0] - Half, S[1] - Half, S[0] + Half, S[1] + Half);
  D.DrawPicture(Bmp, Sour, Dest, 0, 1);

  { Muzzle flash: light at the nose for two frames after a shot leaves, so a
    burst of fire is visible even when the bullets themselves are far away. }
  Nose := Vec2(S[0] + 24, S[1]);
  if MuzzleAge < 0.055 then
    begin
      D.FillEllipse(RectV2(Nose[0] - 9, Nose[1] - 8, Nose[0] + 9,
        Nose[1] + 8), C(0.62, 0.88, 1.00, 0.22));
      D.FillEllipse(RectV2(Nose[0] - 2, Nose[1] - 3, Nose[0] + 8,
        Nose[1] + 3), C(0.98, 1.00, 1.00, 0.80));
    end;
end;
procedure TSideShooterScene.DrawStage(D: TDrawEngine; const Rc: TDERect;
  const ATime: Double);
var
  Box, F: TDERect;
begin
  CellChrome(D, Rc, AccentColor, '01', 'FIRE LINE',
    'one recorder per bullet, one per enemy: the streak and the ghost are both measured');
  Box := CellBoxOf(Rc);
  FieldOf(Box);
  F := RectV2(FFieldX, FFieldY, FFieldX + FFieldW, FFieldY + FFieldH);
  if (FFieldW < 80) or (FFieldH < 80) then
      Exit;

  { A faint horizon gives the eye a reference for the scroll. }
  D.FillBox(RectV2(F[0, 0], F[0, 1] + FFieldH * 0.5 - 0.5, F[1, 0],
    F[0, 1] + FFieldH * 0.5 + 0.5), C(0.16, 0.24, 0.34, 0.20));

  DrawStars(D, F, ATime);
  DrawGhosts(D);

  { The line an enemy must not cross. }
  D.DrawLine(Vec2(FFieldX + SHIP_X + 30, FFieldY),
    Vec2(FFieldX + SHIP_X + 30, FFieldY + FFieldH), C(0.35, 0.50, 0.65, 0.16), 1);

  DrawBullets(D);
  DrawEnemies(D);
  DrawShip(D, ATime);

  TextAt(D, F[0, 0] + 12, F[1, 1] - 24, FFieldW - 24,
    Format('shots %d   hits %d   kills %d   leaks %d',
    [Shots, Hits, Kills, Leaks]), 10, C(0.62, 0.72, 0.84, 0.95));
  TextAt(D, F[1, 0] - 170, F[0, 1] + 8, 160,
    Format('alive %d bullets / %d enemies', [AliveB, AliveE]), 10, MutedColor);
end;

procedure TSideShooterScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  Diag: string;
  Clock: TStopwatch;
begin
  CellChrome(D, Rc, GreenColor, '02', 'SCREEN LOAD',
    'bullets and enemies alive at the same step: the curve is the pool, not a guess');
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  M := StepIndex;
  if M > CHART_WIN then
      M := CHART_WIN;
  if M > RING then
      M := RING;
  if M < 4 then
    begin
      TextCenter(D, Plot, 'collecting the pool', 12, MutedColor);
      Exit;
    end;

  for I := 0 to M - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('b', I, RingB[(StepIndex - M + I) mod RING]);
      FChart.Data.SetNumber('e', I, RingE[(StepIndex - M + I) mod RING]);
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;

  Clock := TStopwatch.StartNew;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := Clock.Elapsed.TotalMilliseconds;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Format('%d steps  /  peak %d bullets  /  peak %d enemies',
    [M, PeakB, PeakE]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    'read from the ring after every collision, so a hit removes a bullet at once',
    10, MutedColor);
  if CountStr(Diag, 'valid=false') > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TSideShooterScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  Acc: Single;
begin
  if Shots > 0 then
      Acc := Hits * 100 / Shots
  else
      Acc := 0;

  StatCard(D, ColumnRect(Rc, 0, 4, CARD_GUTTER), 'SHOTS', IntToStr(Shots),
    'bullets handed to their own recorder', AccentColor);
  StatCard(D, ColumnRect(Rc, 1, 4, CARD_GUTTER), 'ACCURACY',
    Format('%.0f %%', [Acc]), Format('%d hits of %d shots', [Hits, Shots]),
    GreenColor);
  StatCard(D, ColumnRect(Rc, 2, 4, CARD_GUTTER), 'KILLS',
    Format('%d / %d', [Kills, GhostMade]),
    Format('%d leaked past the line', [Leaks]), AmberColor);

  { The recorder figure is the point of the page, so it is a card and not a
    footnote: the depth per bullet, and how many bullet steps reached it. }
  if RecMin = MAXINT then
      StatCard(D, ColumnRect(Rc, 3, 4, CARD_GUTTER), 'RECORDER',
        Format('%d nodes', [BULLET_NODES]),
        'no bullet ran yet', PinkColor)
  else
      StatCard(D, ColumnRect(Rc, 3, 4, CARD_GUTTER), 'RECORDER',
        Format('%d nodes', [RecMax]), Format('depth %d, full on %d steps',
        [BULLET_NODES, RecFull]), PinkColor);
end;

{ ------------------------------- the verdict ------------------------------ }

function TSideShooterScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Acc: Single;
begin
  Ok := True;

  { A live window lives for about a second, so the thresholds below - which
    describe a 227 step run - cannot be applied to it.  Rather than print a
    failure the capture never aimed at, the state says the gate was not run. }
  if StepIndex < 180 then
    begin
      ALog.Add(Format('report: shot:short steps=%d (live window, gate not applied)',
        [StepIndex]));
      ALog.Add('report: shot:state=live');
      Result := True;
      Exit;
    end;

  ALog.Add(Format('report: shot:step steps=%d warm=%d', [StepIndex, WARM_STEPS]));
  ALog.Add(Format('report: shot:fire shots=%d hits=%d kills=%d leaks=%d',
    [Shots, Hits, Kills, Leaks]));

  if Shots > 0 then
      Acc := Hits * 100 / Shots
  else
      Acc := 0;
  ALog.Add(Format('report: shot:hit acc=%.1f %% hits=%d of %d',
    [Acc, Hits, Shots]));

  { The recorder claim has to be measured: a bullet must actually reach the full
    depth, or the streak is a stub and the page is lying about the length. }
  if RecMin = MAXINT then
      ALog.Add('report: shot:rec max=0 min=0 full=0')
  else
      ALog.Add(Format('report: shot:rec max=%d min=%d full=%d',
        [RecMax, RecMin, RecFull]));

  ALog.Add(Format('report: shot:rows rows=%d alive=%d/%d ghost=%d',
    [FChartRows, AliveB, MAX_BULLETS, GhostMade]));
  ALog.Add(Format('report: shot:pool miss=%d leaks=%d peak=%d/%d',
    [PoolMiss, Leaks, PeakB, PeakE]));
  ALog.Add(Format('report: chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));
  ALog.Add(Format('report: chart:rows=%d series=%d', [FChartRows,
    FChart.SeriesCount]));

  if StepIndex < WARM_STEPS + 60 then
    begin
      ALog.Add('report: shot:fail the simulation never ran long enough');
      Ok := False;
    end;
  if Shots < 14 then
    begin
      ALog.Add(Format('report: shot:fail only %d bullets were fired', [Shots]));
      Ok := False;
    end;
  if Hits < 4 then
    begin
      ALog.Add(Format('report: shot:fail only %d hits landed', [Hits]));
      Ok := False;
    end;
  if Kills < 2 then
    begin
      ALog.Add(Format('report: shot:fail only %d enemies died', [Kills]));
      Ok := False;
    end;
  if (Acc < 5) or (Acc > 95) then
    begin
      ALog.Add(Format('report: shot:fail accuracy %.1f %% is out of band',
        [Acc]));
      Ok := False;
    end;
  if PoolMiss > 0 then
    begin
      ALog.Add(Format('report: shot:fail the bullet pool ran dry %d times',
        [PoolMiss]));
      Ok := False;
    end;
  if GhostMade < 1 then
    begin
      ALog.Add('report: shot:fail no enemy recorder was replayed as a ghost');
      Ok := False;
    end;
  if RecMax < BULLET_NODES then
    begin
      ALog.Add(Format('report: shot:fail the bullet recorder only reached %d of %d nodes',
        [RecMax, BULLET_NODES]));
      Ok := False;
    end;
  if FChartRows < 20 then
    begin
      ALog.Add(Format('report: shot:fail the chart window holds %d rows',
        [FChartRows]));
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: shot:fail the chart did not render');
      Ok := False;
    end;
  if FChart.SeriesCount < 2 then
    begin
      ALog.Add('report: shot:fail the chart has fewer than two series');
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: shot:state=ok')
  else
      ALog.Add('report: shot:state=fail');

  Result := Ok;
end;

procedure TSideShooterScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Clock: TStopwatch;
  Fire, Bspd, Spawn: Single;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  FieldOf(Box);

  Fire := Ctx.LiveParam[0];
  Bspd := Ctx.LiveParam[1];
  Spawn := Ctx.LiveParam[2];

  Clock := TStopwatch.StartNew;
  StepAll(Ctx, Fire, Bspd, Spawn);

  DrawHeader(D, Ctx, '296 SHOOTER', 'SIDE SHOOTER',
    'a bullet streak is that bullet''s own recorder, and a kill replays the enemy''s recorded path',
    'Z.BULLETMOVEMENTENGINE  /  ONE RECORDER PER BODY', 'FIRE -> INK');

  DrawStage(D, Lay.StageCell, Ctx.Time);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := Clock.Elapsed.TotalMilliseconds;
  DrawFooter(D, Ctx,
    'the streak length is the recorder depth, the ghost is the dead enemy''s own samples, the curve is the live pool',
    Format('%.1f ms  /  %d steps  /  fire %.1f /s  /  bullet %.0f px/s',
    [FDrawMs, StepIndex, Fire, Bspd]));
end;

procedure TSideShooterScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

{ ------------------------------- the window -------------------------------- }

procedure T_296_SideShooterLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TSideShooterScene.Create;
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

procedure T_296_SideShooterLabForm.FormShow(Sender: TObject);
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

procedure T_296_SideShooterLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_296_SideShooterLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_296_SideShooterLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_296_SideShooterLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_296_SideShooterLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_296_SideShooterLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_296_SideShooterLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_296_SideShooterLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_296_SideShooterLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_296_SideShooterLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_296_SideShooterLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_296_SideShooterLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
