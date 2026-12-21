unit _296_SideShooterLabScene;

{ Delphi 13 / FMX demo _296_SideShooterLab, ported to Lazarus 4.8 + FPC 3.2.2.

  Concept kept from the original: every moving body is a Z.BulletMovementEngine
  with its own recorder, and nothing on screen is invented by the drawing code.

    * a bullet is a straight two point path; its ten node recorder *is* the streak
    * a drone is a sampled sine path; its twenty four node recorder *is* the trail
    * a kill hands that recorder to a ghost slot, so the afterimage is a replay of
      the drone's own last 0.4 s rather than a canned animation

  Port notes
  ----------
  * FMX form and paint box are replaced by RenderDemo.Host (window, deck, capture).
  * Two sprites live beside the exe: _296_SideShooterLab_ship.png and
    _296_SideShooterLab_drone.png, regenerated from arithmetic when missing.
  * Hits are swept against the segment the bullet covered this step, not tested at
    its head: at 1000 px/s a bullet covers 16.7 px per step against a 15 px radius,
    so a point test would let it fly clean through a drone.
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.BulletMovementEngine,
  Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit;

const
  ASSET_SHIP = '_ship.png';
  ASSET_DRONE = '_drone.png';
  SHIP_TEX = 72;
  DRONE_TEX = 72;

  { One simulation step.  Sixty steps a second keeps a bullet's flight short
    enough that a ten node recorder still covers a visible streak. }
  STEP_DT = 1 / 60;
  WARM_STEPS = 120;

  MAX_BULLETS = 32;
  MAX_ENEMIES = 12;
  MAX_GHOSTS = 4;

  BULLET_NODES = 10;
  ENEMY_NODES = 24;
  GHOST_LIFE = 1.00;

  RING = 240;
  CHART_WIN = 150;

  { Play field.  Z.DrawEngine has no clip rectangle, so every path is built to end
    inside the field instead of relying on a scissor that does not exist. }
  FIELD_PAD = 2;
  SHIP_X = 92;

  ENEMY_SPEED = 190;
  SHIP_CLIMB = 120;
  ENEMY_RADIUS = 15;
  ENEMY_HP = 3;

  FIRE_MIN = 1;
  FIRE_MAX = 12;
  FIRE_DEF = 5;
  BSPD_MIN = 300;
  BSPD_MAX = 1800;
  BSPD_DEF = 1000;
  SPAWN_MIN = 4;
  SPAWN_MAX = 30;
  SPAWN_DEF = 6;

  { Diagnostic switch: prints the first and last sample of every live body. }
  DEBUG_TRACE = False;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { A mover that only stores what the engine writes into it: the engine drives the
    position along the path, nothing here invents motion. }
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

  { A dead drone's own recorder, replayed as a fading afterimage. }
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

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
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
    procedure BuildShipRaster(var RA: TMRaster; const AW, AH: Integer);
    procedure BuildDroneRaster(var RA: TMRaster; const AW, AH: Integer);
    procedure BuildStars;

    function FRand: Single;
    procedure ResetPool;
    procedure ResetAll;

    function ShipPoint: TVec2;
    procedure SpawnBullet(const AY: Single);
    procedure SpawnEnemy;
    procedure KillEnemy(const AIndex: Integer);
    function SegNear(const A, B, Q: TVec2; const R: Single): Boolean;
    procedure FillTri(D: TDrawEngine; const A, B, C: TVec2;
      const AColor: TDEColor);
    procedure FillRibbon(D: TDrawEngine; const APoints: TBulletSamples;
      const AFrom, ACount: Integer; const ATailW, AHeadW: Single;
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
    procedure DrawShip(D: TDrawEngine);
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

function NewSideShooterScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function SignedArea(const P: TArrayVec2): Single;
var
  I, Cnt: Integer;
begin
  Result := 0;
  Cnt := Length(P);
  if Cnt < 3 then
      Exit;
  for I := 0 to Cnt - 1 do
      Result := Result + P[I][0] * P[(I + 1) mod Cnt][1] -
        P[(I + 1) mod Cnt][0] * P[I][1];
  Result := Result * 0.5;
end;

{ DrawText does not clip, so every string is measured before it is placed. }
function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function CaptionFor(D: TDrawEngine; const ALong, AShort: string;
  const AMaxW: Single): string;
begin
  if FitsText(D, ALong, 10, AMaxW) then
      Result := ALong
  else
      Result := AShort;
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

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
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
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.020, 0.030, 0.050, 1));
  D.DrawBox(Box, C(0.20, 0.28, 0.40, 0.55), 1);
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
begin
  Meta.FileBase := '_296_SideShooterLab';
  Meta.Title := 'FIRE LINE';
  Meta.Subtitle :=
    'every streak and every ghost on this page is somebody''s recorder, played back';
  Meta.Description :=
    'Z.BulletMovementEngine per bullet and per drone -> streaks, trails and ghost replays -> pool load plotted';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'FIRE', FIRE_MIN, FIRE_MAX, FIRE_DEF, ' /s');
  SetLiveParamSpec(1, 'BSPD', BSPD_MIN, BSPD_MAX, BSPD_DEF, ' px/s');
  SetLiveParamSpec(2, 'SPAWN', SPAWN_MIN, SPAWN_MAX, SPAWN_DEF, ' x0.1s');

  ShipRaster := TMRaster.Create;
  DroneRaster := TMRaster.Create;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'ALIVE PER STEP';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  { Two curves in a narrow plot: the legend goes above the plot area. }
  FChart.Legend.Position := clpTop;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('b');
  FChart.Data.AddColumn('e');
  with FChart.AddSeries('line', 'i', 'b',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'bullets';
      Color := C(0.40, 0.88, 1.00, 1);
    end;
  with FChart.AddSeries('line', 'i', 'e',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'enemies';
      Color := C(1.00, 0.55, 0.30, 1);
    end;

  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartMs := 0;
  FChartRenders := 0;

  RandSeed := 20251210;
  StarCount := 0;
  StepIndex := 0;
  FStarted := False;
  FireAcc := 0;
  SpawnAcc := 0;
  FSpeed := BSPD_DEF;
  FFire := FIRE_DEF;
  FSpawn := SPAWN_DEF;
  FDrawMs := 0;
  MuzzleAge := 1;
  ShipY := 0;

  BuildStars;
  ResetPool;
  ResetAll;
end;

destructor TSideShooterScene.Destroy;
var
  I: Integer;
begin
  FChart.Free;
  ShipRaster.Free;
  DroneRaster.Free;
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
  inherited;
end;

function TSideShooterScene.FRand: Single;
begin
  { A tiny linear congruential generator with a fixed seed: the capture has to
    reproduce the live frame, and a system random source would not. }
  RandSeed := RandSeed * 1103515245 + 12345;
  Result := ((RandSeed shr 9) and $7FFFFF) / $800000;
end;

procedure TSideShooterScene.BuildStars;
var
  I: Integer;
begin
  { Three parallax layers.  The stars are a pure function of the clock and are
    deliberately faint: a bright sky competes with a two pixel streak. }
  StarCount := 128;
  for I := 0 to StarCount - 1 do
    begin
      Stars[I].X := FRand;
      Stars[I].Y := FRand;
      case I mod 3 of
        0:
          begin
            Stars[I].Speed := 6 + FRand * 8;
            Stars[I].Size := 1.0;
            Stars[I].Bright := 0.10 + FRand * 0.10;
          end;
        1:
          begin
            Stars[I].Speed := 22 + FRand * 16;
            Stars[I].Size := 1.4;
            Stars[I].Bright := 0.14 + FRand * 0.12;
          end;
      else
        begin
          Stars[I].Speed := 48 + FRand * 30;
          Stars[I].Size := 1.8;
          Stars[I].Bright := 0.18 + FRand * 0.16;
        end;
      end;
    end;
end;

procedure TSideShooterScene.ResetPool;
var
  I: Integer;
begin
  for I := 0 to MAX_BULLETS - 1 do
    begin
      if Bullets[I].Engine = nil then
        begin
          Bullets[I].Mover := TOrbMover.Create;
          Bullets[I].Engine := TBulletMovementEngine.Create;
          Bullets[I].Engine.OnInterface := Bullets[I].Mover;
          Bullets[I].Path := TV2L.Create;
        end;
      Bullets[I].Live := False;
      Bullets[I].N := 0;
      Bullets[I].Head := Vec2(0, 0);
    end;
  for I := 0 to MAX_ENEMIES - 1 do
    begin
      if Enemies[I].Engine = nil then
        begin
          Enemies[I].Mover := TOrbMover.Create;
          Enemies[I].Engine := TBulletMovementEngine.Create;
          Enemies[I].Engine.OnInterface := Enemies[I].Mover;
          Enemies[I].Path := TV2L.Create;
        end;
      Enemies[I].Live := False;
      Enemies[I].HP := 0;
      Enemies[I].Age := 0;
      Enemies[I].N := 0;
      Enemies[I].Head := Vec2(0, 0);
    end;
  for I := 0 to MAX_GHOSTS - 1 do
      Ghosts[I].Live := False;
end;

procedure TSideShooterScene.ResetAll;
var
  I: Integer;
begin
  ResetPool;
  StepIndex := 0;
  FireAcc := 0;
  SpawnAcc := 0;
  MuzzleAge := 1;
  Shots := 0;
  Hits := 0;
  Kills := 0;
  Leaks := 0;
  PoolMiss := 0;
  GhostMade := 0;
  RecMax := 0;
  RecMin := MaxInt;
  RecFull := 0;
  AliveB := 0;
  AliveE := 0;
  PeakB := 0;
  PeakE := 0;
  for I := 0 to RING - 1 do
    begin
      RingB[I] := 0;
      RingE[I] := 0;
    end;
  ShipY := 0;
  FStarted := False;
end;

procedure TSideShooterScene.EnsureAssets;
var
  F: string;
begin
  if ShipRaster.Width < 3 then
    begin
      F := ArtifactPath(ASSET_SHIP);
      try
        if FileExists(F) then
            ShipRaster.LoadFromFile(F);
      except
        { A damaged file must not stop the page from drawing. }
      end;
      if ShipRaster.Width < 3 then
        begin
          BuildShipRaster(ShipRaster, SHIP_TEX, SHIP_TEX);
          try
              ShipRaster.SaveToFile(F);
          except
          end;
        end;
      ShipRaster.ReadyBits;
    end;
  if DroneRaster.Width < 3 then
    begin
      F := ArtifactPath(ASSET_DRONE);
      try
        if FileExists(F) then
            DroneRaster.LoadFromFile(F);
      except
      end;
      if DroneRaster.Width < 3 then
        begin
          BuildDroneRaster(DroneRaster, DRONE_TEX, DRONE_TEX);
          try
              DroneRaster.SaveToFile(F);
          except
          end;
        end;
      DroneRaster.ReadyBits;
    end;
end;

{ The ship points right, so its nose is on the +x side of the texture.  Drawn as
  two stacked wings and a cockpit, no outline: at 28 px on screen an outline is
  half the sprite. }
procedure TSideShooterScene.BuildShipRaster(var RA: TMRaster; const AW,
  AH: Integer);
var
  X, Y: Integer;
  FX, FY, HullT, HullH, WingT, WingH, Cock, Glow: Single;
  InBody, InWing: Boolean;
  R, G, B, Al: Integer;
begin
  if RA = nil then
      Exit;
  { The hull is a real silhouette - a spine that swells amidships plus two swept
    wings - and it is drawn in light steel rather than in the deep blue used by the
    frame, because a dark hull on a near black field is invisible at fifty pixels
    and the eye cannot tell the ship from its own engine glow. }
  RA.SetSize(AW, AH);
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        FX := X / (AW - 1);
        FY := (Y - (AH - 1) * 0.5) / ((AH - 1) * 0.5);

        HullT := (FX - 0.10) / 0.86;
        HullH := 0;
        if (HullT > 0) and (HullT < 1) then
            HullH := 0.36 * Power(Sin(Pi * HullT), 0.55);

        { A swept wing: width grows toward the tail, and only its outer band is
          filled, so the wing stays a wing instead of turning into a wedge. }
        WingT := (FX - 0.22) / 0.46;
        WingH := 0;
        if (WingT > 0) and (WingT < 1) then
            WingH := 0.66 * WingT;
        InBody := Abs(FY) <= HullH;
        InWing := (WingH > 0) and (Abs(FY) <= WingH) and
          (Abs(FY) >= WingH - 0.22);

        Cock := EnsureRange(1 - Sqrt(Sqr((FX - 0.60) / 0.20) + Sqr(FY / 0.15)),
          0, 1);
        Glow := EnsureRange((0.16 - FX) / 0.16, 0, 1);

        if InBody or InWing then
          begin
            R := Round(255 * (0.52 + 0.30 * Cock));
            G := Round(255 * (0.70 + 0.26 * Cock));
            B := Round(255 * (0.95));
            if InWing and not InBody then
              begin
                R := Round(255 * 0.72);
                G := Round(255 * 0.84);
              end;
            if FX > 0.86 then
              begin
                R := 255;
                G := 255;
                B := 255;
              end;
            Al := 255;
          end
        else if (Glow > 0) and (Abs(FY) < 0.30) then
          begin
            R := 150;
            G := Round(255 * (0.70 + 0.30 * Glow));
            B := 255;
            Al := Round(190 * Glow);
          end
        else
          begin
            R := 0;
            G := 0;
            B := 0;
            Al := 0;
          end;
        RA.Pixel[X, Y] := RColor(ClampByte(R), ClampByte(G), ClampByte(B),
          ClampByte(Al));
      end;
  RA.ReadyBits;
end;

{ The drone faces left, so its ring is symmetric: a hexagon body, a hot core and
  two wing stubs.  Symmetry matters because the sprite is drawn unrotated while the
  path bends. }
procedure TSideShooterScene.BuildDroneRaster(var RA: TMRaster; const AW,
  AH: Integer);
var
  X, Y: Integer;
  DX, DY, Dist, Ang, U, Hex, Core, Stub, Alpha, Shade: Single;
begin
  if RA = nil then
      Exit;
  { A hexagon, not a star.  The boundary radius of a regular hexagon is R*cos(30)
    divided by the cosine of the angle folded into one sixth; the first version
    folded with Frac into a clamped divisor instead, which produced a spiked ring
    and made every drone look like a sea urchin. }
  RA.SetSize(AW, AH);
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        DX := (X - (AW - 1) * 0.5) / ((AW - 1) * 0.5);
        DY := (Y - (AH - 1) * 0.5) / ((AH - 1) * 0.5);
        Dist := Sqrt(DX * DX + DY * DY);
        Ang := ArcTan2(DY, DX);
        U := Ang - Floor(Ang / (Pi / 3)) * (Pi / 3);
        Hex := 0.74 * Cos(Pi / 6) / MaxF(0.32, Cos(U - Pi / 6));
        Stub := EnsureRange(1 - Sqrt(Sqr((DX + 0.52) / 0.30) + Sqr(DY / 0.16)),
          0, 1);
        Core := EnsureRange(1 - Dist / 0.26, 0, 1);
        Alpha := 0;
        if Dist < Hex then
            Alpha := EnsureRange((1 - Dist / Hex) * 2.2, 0, 1);
        Alpha := EnsureRange(Alpha + Stub * 0.80 + Core, 0, 1);
        if Alpha < 0.02 then
          begin
            RA.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        Shade := EnsureRange(Core * 1.3, 0, 1);
        RA.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (0.66 + 0.34 * Shade))),
          ClampByte(Round(255 * (0.36 + 0.44 * Shade))),
          ClampByte(Round(255 * (0.16 + 0.30 * Shade))),
          ClampByte(Round(Alpha * 255)));
      end;
  RA.ReadyBits;
end;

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
  { A small idle bob keeps the ship from looking pasted on; it is a function of the
    step count, so a capture reproduces it exactly. }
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
      { A refused shot must not vanish in silence: it is counted, reported, and it
        fails the run, because otherwise "nothing leaked" proves nothing. }
      Inc(PoolMiss);
      Exit;
    end;

  S := ShipPoint;
  Bullets[Slot].Path.Clear;
  Bullets[Slot].Path.Add(S[0] + 26, AY);
  Bullets[Slot].Path.Add(FFieldX + FFieldW - 1, AY);

  Bullets[Slot].Mover.P := Vec2(S[0] + 26, AY);
  Bullets[Slot].Mover.A := 0;
  { Start refuses to run while the engine is active, and stop does not clear the
    recorder.  Both are cleared here explicitly: a slot reused within ten steps of
    its last death would otherwise draw the old flight and the new one as a single
    streak pointing backwards. }
  if Bullets[Slot].Engine.Active then
      Bullets[Slot].Engine.stop;
  Bullets[Slot].Engine.StepHistory.Clear;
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
  Span := FFieldW;

  { A sampled sine path, not a formula evaluated while drawing: the engine needs
    waypoints, and the recorder then keeps the truth of the walk. }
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
  if Enemies[Slot].Engine.Active then
      Enemies[Slot].Engine.stop;
  Enemies[Slot].Engine.StepHistory.Clear;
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
  player sees for the next second.  This is the afterimage the page is about, and
  it costs one array copy. }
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

{ Shortest distance from Q to the segment A-B, compared against R.  Used by the hit
  test so a step of any length is covered exactly once. }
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

{ FillPolygon drops a polygon whose signed area is negative, and the sign depends
  on the order the three points arrive in.  This wrapper fixes the order first, so
  a flame triangle is never dropped for being clockwise. }
procedure TSideShooterScene.FillTri(D: TDrawEngine; const A, B, C: TVec2;
  const AColor: TDEColor);
var
  Q: TArrayVec2;
  Cr: Single;
begin
  Cr := (B[0] - A[0]) * (C[1] - A[1]) - (B[1] - A[1]) * (C[0] - A[0]);
  Q := nil;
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
  SetLength(Q, 0);
end;

{ A tapered ribbon through recorded samples, as one polygon.  Drawn this way rather
  than as one stroke per segment because abutting strokes leave a seam at every
  join and because a single polygon can taper along its length.

  AFrom selects the first sample of the run and ATailW / AHeadW are the widths at
  its two ends, so a caller can ask for the wake of a tracer (thin at the tail,
  full at the head) or for the whole flight.  The recorder hands out oldest first,
  which is why the head is the last sample of the run. }
procedure TSideShooterScene.FillRibbon(D: TDrawEngine;
  const APoints: TBulletSamples; const AFrom, ACount: Integer;
  const ATailW, AHeadW: Single; const AColor: TDEColor);
var
  I, K, Base: Integer;
  Q: TArrayVec2;
  Tmp: TVec2;
  DX, DY, L, W, T, Area: Single;
  Nx, Ny: Single;
begin
  if (ACount < 2) or (AFrom < 0) or (AFrom + ACount > BULLET_NODES) then
      Exit;
  Q := nil;
  SetLength(Q, ACount * 2);
  for I := 0 to ACount - 1 do
    begin
      Base := AFrom + I;
      if Base = 0 then
        begin
          DX := APoints[1][0] - APoints[0][0];
          DY := APoints[1][1] - APoints[0][1];
        end
      else if Base >= BULLET_NODES - 1 then
        begin
          DX := APoints[Base][0] - APoints[Base - 1][0];
          DY := APoints[Base][1] - APoints[Base - 1][1];
        end
      else
        begin
          DX := APoints[Base + 1][0] - APoints[Base - 1][0];
          DY := APoints[Base + 1][1] - APoints[Base - 1][1];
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
      W := (ATailW + (AHeadW - ATailW) * T) * 0.5;
      Q[I] := Vec2(APoints[Base][0] + Nx * W, APoints[Base][1] + Ny * W);
      Q[ACount * 2 - 1 - I] := Vec2(APoints[Base][0] - Nx * W,
        APoints[Base][1] - Ny * W);
    end;
  Area := 0;
  for K := 0 to ACount * 2 - 1 do
      Area := Area + (Q[K][0] * Q[(K + 1) mod (ACount * 2)][1] -
        Q[(K + 1) mod (ACount * 2)][0] * Q[K][1]);
  { FillPolygon drops a polygon whose signed area is negative, and the sign flips
    with the direction the samples were walked.  Swap the ends rather than rebuild,
    so a clockwise ribbon is still drawn. }
  if Area < 0 then
    for K := 0 to (ACount * 2) div 2 - 1 do
      begin
        Tmp := Q[K];
        Q[K] := Q[ACount * 2 - 1 - K];
        Q[ACount * 2 - 1 - K] := Tmp;
      end;
  D.FillPolygon(Q, AColor);
  SetLength(Q, 0);
end;

{ The engine pushes one node per Progress while the body is active, so the window is
  read straight from it: no second ring, no interpolation, and the depth in the card
  is the depth in the picture. }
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
    fires along its own line.  A fixed turret in the middle of a field whose drones
    spread over two thirds of the height only ever hits what happens to cross the
    middle, which measured as a 22 percent hit rate - honest, but it reads as a
    broken demo rather than as a shooter. }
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

  { Fire: a fractional accumulator, so 5.5 shots a second is honoured instead of
    being rounded down to 5. }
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
          { stop, not just Live:=False.  The engine refuses a new Start while it is
            still active, so a slot abandoned mid-flight would silently swallow the
            next round and its recorder would still hold the old flight - which is
            what put a 360 px backwards streak in the first capture. }
          if Bullets[I].Engine.Active then
              Bullets[I].Engine.stop;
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

  { Enemies: same treatment, with a longer depth because the ghost has to read as a
    path and not as a stub. }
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
            timing instead of asserting it.  The engine is stopped for the same
            reason the bullets are: an active engine ignores the next Start. }
          Inc(Leaks);
          if Enemies[I].Engine.Active then
              Enemies[I].Engine.stop;
          Enemies[I].Live := False;
          Enemies[I].N := 0;
        end;
    end;

  { Hits are swept, not sampled.  A bullet covers more ground in one step than a
    drone is wide, so a point test lets a fast bullet fly clean through a drone and
    the only symptom is an accuracy figure that collapses when the speed slider goes
    up.  The segment covered this step is tested against the drone disc. }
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
          { A hit kills the round in the middle of its path, so the engine has to be
            stopped here; leaving it active would make the next Start on this slot a
            no-op and the round would be lost without a trace. }
          if Bullets[I].Engine.Active then
              Bullets[I].Engine.stop;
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
      { Warm the pool so the first painted frame already shows streaks, drones and
        at least one ghost instead of an empty field. }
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
  wrapped inside the field width.  No state, no drift, and a capture equals the live
  frame at the same time. }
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

{ The ghost is the dead drone's own recorder replayed: its recorded path as a thin
  warm line, plus three echo hulls at the recorded samples, each one older, smaller
  and fainter than the last. }
procedure TSideShooterScene.DrawGhosts(D: TDrawEngine);
var
  I, K, N, Step: Integer;
  Fade, Half, Age, R, Ang: Single;
  P: TVec2;
  Sour, Dest: TDERect;
begin
  if DroneRaster.Width < 3 then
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
          D.DrawLine(Ghosts[I].Sample[K - 1], Ghosts[I].Sample[K],
            C(1.00, 0.76, 0.44, 0.44 * Fade), 1.6);
        end;

      { Three echo hulls, not eight: eight white ghosts at low alpha stack into a
        grey smudge over a black field, three read as a fading memory. }
      Step := Max(1, N div 3);
      K := 0;
      while K < N do
        begin
          P := Ghosts[I].Sample[K];
          if K > 0 then
              Ang := RadToDeg(ArcTan2(P[1] - Ghosts[I].Sample[Max(0, K - Step)][1],
                P[0] - Ghosts[I].Sample[Max(0, K - Step)][0]))
          else
              Ang := 0;
          R := ENEMY_RADIUS * (0.55 + 0.45 * (K / Max(N - 1, 1)));
          Half := R * 1.2;
          Dest := RectV2(P[0] - Half, P[1] - Half, P[0] + Half, P[1] + Half);
          D.DrawPicture(DroneRaster, Sour, Dest, Ang, 0.30 * Fade);
          K := K + Step;
        end;
    end;
end;

procedure TSideShooterScene.DrawBullets(D: TDrawEngine);
var
  I, K, N: Integer;
  Head: TVec2;
  Half: Single;
begin
  for I := 0 to MAX_BULLETS - 1 do
    begin
      if (not Bullets[I].Live) or (Bullets[I].N < 2) then
          Continue;
      N := Bullets[I].N;
      Head := Bullets[I].Head;
      { Three passes: the whole recorder as one faint ribbon, the last six samples
        as a hot ribbon, and a one pixel white core.  A single flat polygon reads as
        a painted stick - a tracer has to brighten toward its head and keep a crisp
        line inside the glow, or at six tenths of an alpha it turns into grey fog
        over a black field.  The wide end is the head, because the recorder hands
        out its samples oldest first and a comet is fat where it is hot. }
      FillRibbon(D, Bullets[I].Sample, 0, N, 1.6, 5.0, C(0.50, 0.86, 1.00, 0.40));
      FillRibbon(D, Bullets[I].Sample, N - Min(6, N), Min(6, N), 3.0, 7.0,
        C(0.88, 0.98, 1.00, 0.80));
      for K := Max(1, N - 6) to N - 1 do
          D.DrawLine(Bullets[I].Sample[K - 1], Bullets[I].Sample[K],
            C(0.97, 1.00, 1.00, 0.60), 1);
      Half := 7;
      D.FillEllipse(RectV2(Head[0] - Half * 1.6, Head[1] - Half, Head[0] + Half,
        Head[1] + Half), C(0.60, 0.92, 1.00, 0.16));
      Half := 3.2;
      D.FillEllipse(RectV2(Head[0] - Half, Head[1] - Half * 0.66, Head[0] + Half,
        Head[1] + Half * 0.66), C(0.96, 1.00, 1.00, 0.95));
    end;
end;

procedure TSideShooterScene.DrawEnemies(D: TDrawEngine);
var
  I, N, Hp: Integer;
  Sour: TDERect;
  Half, PipX: Single;
  P: TVec2;
begin
  if DroneRaster.Width < 3 then
      Exit;
  Sour := RectV2(0, 0, DroneRaster.Width, DroneRaster.Height);

  for I := 0 to MAX_ENEMIES - 1 do
    begin
      if not Enemies[I].Live then
          Continue;
      N := Enemies[I].N;
      P := Enemies[I].Head;
      { Its own recorded trail, warm and faint, so the drone's weave is visible
        before it arrives. }
      if N >= 2 then
          for Hp := 1 to N - 1 do
              D.DrawLine(Enemies[I].Sample[Hp - 1], Enemies[I].Sample[Hp],
                C(0.90, 0.50, 0.24, 0.10 + 0.20 * (Hp / N)), 1.2);

      Half := ENEMY_RADIUS;
      D.FillEllipse(RectV2(P[0] - Half * 1.5, P[1] - Half * 1.5,
        P[0] + Half * 1.5, P[1] + Half * 1.5), C(1.00, 0.42, 0.18, 0.10));
      D.DrawPicture(DroneRaster, Sour, RectV2(P[0] - Half, P[1] - Half,
        P[0] + Half, P[1] + Half), 0, 0.95);

      { Health pips above the hull: the only place the page admits damage. }
      PipX := P[0] - (ENEMY_HP - 1) * 3.5;
      for Hp := 1 to ENEMY_HP do
        begin
          if Hp <= Enemies[I].HP then
              D.FillBox(RectV2(PipX - 2, P[1] - Half - 8, PipX + 2,
                P[1] - Half - 4), C(1.00, 0.78, 0.36, 0.92))
          else
              D.FillBox(RectV2(PipX - 2, P[1] - Half - 8, PipX + 2,
                P[1] - Half - 4), C(0.55, 0.40, 0.30, 0.35));
          PipX := PipX + 7;
        end;
    end;
end;

procedure TSideShooterScene.DrawShip(D: TDrawEngine);
var
  S, Nose: TVec2;
  Sour, Dest: TDERect;
  Half: Single;
begin
  if ShipRaster.Width < 3 then
      Exit;
  S := ShipPoint;
  Half := 26;
  Sour := RectV2(0, 0, ShipRaster.Width, ShipRaster.Height);
  Dest := RectV2(S[0] - Half, S[1] - Half * 0.72, S[0] + Half,
    S[1] + Half * 0.72);
  { Engine glow behind the hull, then the sprite, then the muzzle light. }
  D.FillEllipse(RectV2(S[0] - 30, S[1] - 7, S[0] - 6, S[1] + 7),
    C(0.35, 0.72, 1.00, 0.20));
  D.DrawPicture(ShipRaster, Sour, Dest, 0, 1);

  Nose := Vec2(S[0] + 24, S[1]);
  if MuzzleAge < 0.055 then
    begin
      D.FillEllipse(RectV2(Nose[0] - 9, Nose[1] - 8, Nose[0] + 9, Nose[1] + 8),
        C(0.62, 0.88, 1.00, 0.22));
      D.FillEllipse(RectV2(Nose[0] - 2, Nose[1] - 3, Nose[0] + 8, Nose[1] + 3),
        C(0.98, 1.00, 1.00, 0.80));
    end;
end;

procedure TSideShooterScene.DrawStage(D: TDrawEngine; const Rc: TDERect;
  const ATime: Double);
var
  Box, F: TDERect;
  S: string;
begin
  CellChrome(D, Rc, AccentColor, '01', 'FIRE LINE',
    'one recorder per bullet, one per enemy: the streak and the ghost are both measured',
    'a recorder per bullet and per drone');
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
  DrawShip(D);

  S := Format('shots %d   hits %d   kills %d   leaks %d',
    [Shots, Hits, Kills, Leaks]);
  if not FitsText(D, S, 10, FFieldW - 24) then
      S := Format('%d / %d / %d / %d', [Shots, Hits, Kills, Leaks]);
  TextAt(D, F[0, 0] + 12, F[1, 1] - 24, FFieldW - 24, S, 10,
    C(0.62, 0.72, 0.84, 0.95));

  S := Format('live bullets %d   drones %d', [AliveB, AliveE]);
  TextAt(D, F[1, 0] - 176, F[0, 1] + 8, 168, S, 10, MutedColor);
end;

procedure TSideShooterScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  T0: Double;
  Diag: string;
begin
  CellChrome(D, Rc, GreenColor, '02', 'SCREEN LOAD',
    'bullets and enemies alive at the same step: the curve is the pool, not a guess',
    'alive per step, read from the pool');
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

  T0 := PerfMs;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := PerfMs - T0;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Format('%d steps  /  peak %d bullets  /  peak %d enemies', [M, PeakB,
    PeakE]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    CaptionFor(D,
    'read from the ring after every collision, so a hit removes a bullet at once',
    'a hit removes a bullet at once', Rc[1, 0] - Rc[0, 0] - 36), 10, MutedColor);
  if CountStr(Diag, 'valid=false') > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TSideShooterScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y, Acc: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  if Shots > 0 then
      Acc := Hits * 100 / Shots
  else
      Acc := 0;

  Labels[0] := 'SHOTS';
  Values[0] := IntToStr(Shots);
  Notes[0] := 'bullets handed to their own recorder';
  Accents[0] := AccentColor;
  Labels[1] := 'ACCURACY';
  Values[1] := Format('%.0f %%', [Acc]);
  Notes[1] := Format('%d hits of %d shots', [Hits, Shots]);
  Accents[1] := GreenColor;
  Labels[2] := 'KILLS';
  Values[2] := Format('%d / %d', [Kills, GhostMade]);
  Notes[2] := Format('%d leaked past the line', [Leaks]);
  Accents[2] := AmberColor;
  Labels[3] := 'RECORDER';
  if RecMin = MaxInt then
    begin
      Values[3] := Format('%d nodes', [BULLET_NODES]);
      Notes[3] := 'no bullet ran yet';
    end
  else
    begin
      Values[3] := Format('%d nodes', [RecMax]);
      Notes[3] := Format('depth %d, full on %d steps', [BULLET_NODES, RecFull]);
    end;
  Accents[3] := PinkColor;

  { StatCard needs about 76 px; below that the value would be printed outside its
    own card, so the row degrades to one metric per line. }
  CardH := Rc[1, 1] - Rc[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + K * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K],
            8.5, Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

{ ------------------------------- the verdict ------------------------------ }

function TSideShooterScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  Acc: Single;
  I: Integer;
begin
  Ok := True;

  { A live window lives for about a second, so the thresholds below - which describe
    a 200 step run - cannot be applied to it.  Rather than print a failure the
    capture never aimed at, the state says the gate was not run. }
  if StepIndex < 180 then
    begin
      ALog.Add(Format('shot:short steps=%d (live window, gate not applied)',
        [StepIndex]));
      ALog.Add('shot:state=live');
      Result := True;
      Exit;
    end;

  ALog.Add(Format('shot:step steps=%d warm=%d', [StepIndex, WARM_STEPS]));
  ALog.Add(Format('shot:fire shots=%d hits=%d kills=%d leaks=%d', [Shots, Hits,
    Kills, Leaks]));

  if Shots > 0 then
      Acc := Hits * 100 / Shots
  else
      Acc := 0;
  ALog.Add(Format('shot:hit acc=%.1f %% hits=%d of %d', [Acc, Hits, Shots]));

  { The recorder claim has to be measured: a bullet must actually reach the full
    depth, or the streak is a stub and the page is lying about its length. }
  if RecMin = MaxInt then
      ALog.Add('shot:rec max=0 min=0 full=0')
  else
      ALog.Add(Format('shot:rec max=%d min=%d full=%d', [RecMax, RecMin,
        RecFull]));

  ALog.Add(Format('shot:rows rows=%d alive=%d/%d ghost=%d', [FChartRows, AliveB,
    MAX_BULLETS, GhostMade]));
  ALog.Add(Format('shot:pool miss=%d leaks=%d peak=%d/%d', [PoolMiss, Leaks,
    PeakB, PeakE]));
  ALog.Add(Format('shot:field w=%.0f h=%.0f ship=(%.0f,%.0f)', [FFieldW, FFieldH,
    FFieldX + SHIP_X, ShipY]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));
  ALog.Add(Format('chart:rows=%d series=%d', [FChartRows, FChart.SeriesCount]));
  ALog.Add('chart:diag=' + StringReplace(FChart.LastDiagnostics, sLineBreak,
    ' | ', [rfReplaceAll]));

  if StepIndex < WARM_STEPS + 60 then
    begin
      ALog.Add('shot:fail the simulation never ran long enough');
      Ok := False;
    end;
  if Shots < 14 then
    begin
      ALog.Add(Format('shot:fail only %d bullets were fired', [Shots]));
      Ok := False;
    end;
  if Hits < 4 then
    begin
      ALog.Add(Format('shot:fail only %d hits landed', [Hits]));
      Ok := False;
    end;
  if Kills < 2 then
    begin
      ALog.Add(Format('shot:fail only %d enemies died', [Kills]));
      Ok := False;
    end;
  if (Acc < 5) or (Acc > 95) then
    begin
      ALog.Add(Format('shot:fail accuracy %.1f %% is out of band', [Acc]));
      Ok := False;
    end;
  if PoolMiss > 0 then
    begin
      ALog.Add(Format('shot:fail the bullet pool ran dry %d times', [PoolMiss]));
      Ok := False;
    end;
  if GhostMade < 1 then
    begin
      ALog.Add('shot:fail no enemy recorder was replayed as a ghost');
      Ok := False;
    end;
  if RecMax < BULLET_NODES then
    begin
      ALog.Add(Format('shot:fail the bullet recorder only reached %d of %d nodes',
        [RecMax, BULLET_NODES]));
      Ok := False;
    end;
  if FChartRows < 20 then
    begin
      ALog.Add(Format('shot:fail the chart window holds %d rows', [FChartRows]));
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('shot:fail the chart did not render');
      Ok := False;
    end;
  if FChart.SeriesCount < 2 then
    begin
      ALog.Add('shot:fail the chart has fewer than two series');
      Ok := False;
    end;

  if Ok then
      ALog.Add('shot:state=ok')
  else
      ALog.Add('shot:state=fail');

  { Left in the unit on purpose: a tracer whose samples jump is the first thing to
    check when a streak looks longer than its recorder allows.  Flip the switch and
    the log prints the first and last sample of every live body. }
  if DEBUG_TRACE then
    begin
      for I := 0 to MAX_BULLETS - 1 do
        if Bullets[I].Live and (Bullets[I].N >= 2) then
            ALog.Add(Format
              ('shot:trace bullet=%d n=%d first=(%.1f,%.1f) last=(%.1f,%.1f) speed=%.0f',
              [I, Bullets[I].N, Bullets[I].Sample[0][0], Bullets[I].Sample[0][1],
              Bullets[I].Sample[Bullets[I].N - 1][0],
              Bullets[I].Sample[Bullets[I].N - 1][1], Bullets[I].Engine.MoveSpeed]));
      for I := 0 to MAX_ENEMIES - 1 do
        if Enemies[I].Live and (Enemies[I].N >= 2) then
            ALog.Add(Format
              ('shot:trace enemy=%d n=%d first=(%.1f,%.1f) last=(%.1f,%.1f) hp=%d',
              [I, Enemies[I].N, Enemies[I].Sample[0][0], Enemies[I].Sample[0][1],
              Enemies[I].Sample[Enemies[I].N - 1][0],
              Enemies[I].Sample[Enemies[I].N - 1][1], Enemies[I].HP]));
    end;

  Result := Ok;
end;

procedure TSideShooterScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Fire, Bspd, Spawn: Single;
  T0: Double;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  FieldOf(Box);
  if ShipY = 0 then
      ShipY := FFieldY + FFieldH * 0.5;

  Fire := Ctx.LiveParam[0];
  Bspd := Ctx.LiveParam[1];
  Spawn := Ctx.LiveParam[2];

  T0 := PerfMs;
  StepAll(Ctx, Fire, Bspd, Spawn);

  DrawHeader(D, Ctx, '296 SHOOTER', 'FIRE LINE',
    'a bullet streak and a drone ghost are the same thing: a recorder played back at the right place');
  DrawStage(D, Lay.StageCell, Ctx.Time);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := PerfMs - T0;
  DrawFooter(D, Ctx,
    'hits are swept against the segment each bullet covered, so a fast round cannot pass through a drone');
end;

procedure TSideShooterScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

function NewSideShooterScene: TDemoScene;
begin
  Result := TSideShooterScene.Create;
end;

end.
