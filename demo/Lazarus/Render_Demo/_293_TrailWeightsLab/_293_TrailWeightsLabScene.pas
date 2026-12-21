unit _293_TrailWeightsLabScene;
{ TRAIL WEIGHTS -- one motion, three renderers, and the coverage each one spends.

  01 THREE RENDERERS  three columns, each with its own engine and its own
                     recorder, flying the same closed ellipse at the same speed:
                       STACK   one sprite per sample, alpha and size by age
                       STREAK  one tapered ribbon, width and alpha by age
                       HYBRID  the ribbon plus the last few samples as sprites
  02 WEIGHT CURVE    coverage per sample for all three: alpha times the area it
                     was painted over.  Alpha alone does not explain the look,
                     because a stack of overlapping pictures spends its alpha on
                     the same pixels several times over - and that surplus is
                     exactly what turns a tail into a blob.

  Two renderer facts this page exists to demonstrate, both enforced in code:

  * a ribbon is built from quads that share their edges.  Drawing it as separate
    thick lines is the obvious alternative, but every line end overlaps its
    neighbour by half a width, and two alpha blends read as a bead at every
    sample.  Quads that share an edge have no doubled pixels.
  * a polygon reaches the backend only if it is wound so the signed area is
    positive, or the tessellator reverses it.  The winding is normalised here so
    the page does not depend on which of the two happens.

  Assets, written beside the exe on first run and reusable afterwards:
    _293_TrailWeightsLab_orb.png -- one sprite, shared by all three columns.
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
  ASSET_ORB = '_orb.png';
  ORB_TEX = 128;

  LANE_COUNT = 3;
  LANE_GAP = 8;

  { Reserved at the top of every column for its name and its technique note. }
  LANE_HEADER = 34;

  { Engine cadence.  Every recorded step is exactly STEP_DT apart. }
  STEP_DT = 1 / 60;

  { Degrees per second allowed while turning onto a segment.  Too low a value
    throttles translation as well and the recorded spacing becomes uneven. }
  ROLL_DPS = 180000;

  { Turns of one flattened ellipse per path.  The columns are wide and short, so
    an ellipse fits the column and still gives the tail real curvature to follow.

    Ten turns, not three: with a radius of about 110 px one lap is only ~680 px,
    so three turns would be exhausted in ~2 s and the recorder would empty and
    refill on screen.  The geometry is identical either way - only the interval
    between restarts changes. }
  LAPS = 10;
  PTS_PER_LAP = 200;

  { History slots this page can hold.  The deck cap is a slider, not a limit. }
  MAX_SAMPLES = 96;

  CAP_MIN = 6;
  CAP_MAX = 72;
  CAP_DEF = 36;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_DEF = 900;
  WIDTH_MIN = 2;
  WIDTH_MAX = 14;
  WIDTH_DEF = 7;

  { How many samples the hybrid renderer also draws as sprites. }
  HYBRID_SPRITES = 7;

  { Page grid. }
  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { The engine only talks to its host through this interface; the callbacks stay
    empty because this page samples the recorder instead of reacting to steps. }
  TWeightMover = class(TCore_InterfacedObject_Intermediate,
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

  { One column: one engine, its own path, and everything read back from it.  The
    sprite raster is shared - the three columns must render the same picture, or
    the comparison would be about art rather than about area. }
  TWeightLane = class
  public
    Name: string;
    Note: string;
    Mover: TWeightMover;
    Engine: TBulletMovementEngine;
    Path: TV2L;
    Raster: TMRaster;              { borrowed, owned by the scene }

    { One entry per recorded sample, oldest first, in stage pixels. }
    Samples: array [0 .. MAX_SAMPLES - 1] of TVec2;
    Angles: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    N: Integer;

    { The weight each renderer passes, and the same statement as coverage.  Both
      are computed once per frame and consumed twice - by the painters and by the
      chart - so the curve cannot disagree with what was drawn. }
    AlphaS: array [0 .. MAX_SAMPLES - 1] of Single;
    AlphaK: array [0 .. MAX_SAMPLES - 1] of Single;
    AlphaH: array [0 .. MAX_SAMPLES - 1] of Single;
    CovS: array [0 .. MAX_SAMPLES - 1] of Single;
    CovK: array [0 .. MAX_SAMPLES - 1] of Single;
    CovH: array [0 .. MAX_SAMPLES - 1] of Single;
    InkS: Single;
    InkK: Single;
    InkH: Single;
    { Coverage of the fullest window seen.  A restart clears the recorder, so the
      last frame can hold two samples and would report meaningless ink. }
    SeenInkS: Single;
    SeenInkK: Single;
    SeenInkH: Single;

    Head: TVec2;
    StepMean: Single;
    StepMax: Single;
    SpanPx: Single;
    Inside: Boolean;
    SeenJitter: Single;
    SeenFull: Boolean;
    Restarts: Integer;

    Rim: TDEColor;
    Hot: TDEColor;
    Lane: TDERect;

    constructor Create(const AName, ANote: string; const ARim, AHot: TDEColor);
    destructor Destroy; override;
  end;

  { Content band, then a 70 / 30 vertical split, then a card row. }
  TWeightsLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TTrailWeightsScene = class(TDemoScene)
  private
    FLane: array [0 .. LANE_COUNT - 1] of TWeightLane;
    FOrb: TMRaster;
    FOrbFromFile: Boolean;

    FColW: Single;
    FColH: Single;
    FPathW: Single;
    FPathH: Single;
    FPathReady: Boolean;

    FStarted: Boolean;
    FLastTime: Double;
    FAcc: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    FCap: Integer;
    FSpritePx: Single;
    FDrawMs: Double;
    FWidth: Single;

    procedure EnsureAssets;
    procedure BuildOrbRaster(var R: TMRaster; const AW, AH: Integer);
    procedure BuildLanes(const ABox: TDERect);
    procedure RestartChannel(O: TWeightLane);
    procedure StepEngines(const Ctx: TDemoContext; const ACap, ASpeed: Single);
    procedure ReadChannel(O: TWeightLane);
    procedure ComputeWeights(O: TWeightLane);
    procedure DrawStackTail(D: TDrawEngine; O: TWeightLane);
    procedure DrawStreakTail(D: TDrawEngine; O: TWeightLane; const AWidth: Single);
    procedure DrawHybridTail(D: TDrawEngine; O: TWeightLane; const AWidth: Single);
    procedure DrawHead(D: TDrawEngine; O: TWeightLane);
    procedure DrawStage(D: TDrawEngine; const R: TDERect);
    procedure DrawSignal(D: TDrawEngine; const R: TDERect);
    procedure DrawCards(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTrailWeightsScene: TDemoScene;

implementation

{ ------------------------------ small helpers ----------------------------- }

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

function Mix(const A, B: TDEColor; const T: Single): TDEColor;
var
  K: Single;
begin
  K := EnsureRange(T, 0, 1);
  Result := C(A[0] + (B[0] - A[0]) * K, A[1] + (B[1] - A[1]) * K,
    A[2] + (B[2] - A[2]) * K, A[3] + (B[3] - A[3]) * K);
end;

function WithAlpha(const A: TDEColor; const Alpha: Single): TDEColor;
begin
  Result := C(A[0], A[1], A[2], EnsureRange(Alpha, 0, 1));
end;

{ Coarse coverage figures are unreadable in full, and rounding them keeps the
  eye on the ratio rather than on the last digit. }
function KStr(const AValue: Single): string;
begin
  if AValue >= 100000 then
      Result := Format('%.0fk', [AValue / 1000])
  else if AValue >= 10000 then
      Result := Format('%.1fk', [AValue / 1000])
  else if AValue >= 1000 then
      Result := Format('%.2fk', [AValue / 1000])
  else
      Result := Format('%.0f', [AValue]);
end;

{ The figure the page shows: the coverage of the fullest window seen, or the live
  one before the first full window arrives. }
function InkSOf(const O: TWeightLane): Single;
begin
  if O.SeenInkS > 0 then
      Result := O.SeenInkS
  else
      Result := O.InkS;
end;

function InkKOf(const O: TWeightLane): Single;
begin
  if O.SeenInkK > 0 then
      Result := O.SeenInkK
  else
      Result := O.InkK;
end;

function InkHOf(const O: TWeightLane): Single;
begin
  if O.SeenInkH > 0 then
      Result := O.SeenInkH
  else
      Result := O.InkH;
end;

{ Counts non overlapping occurrences, used to read the chart's diagnostics
  instead of trusting a single boolean. }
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

{ Signed shoelace area.  A quad wound the other way has a negative area, and a
  backend that guards on the sign would drop it without an error. }
function SignedArea(const P: TArrayVec2): Single;
var
  I, N2: Integer;
begin
  Result := 0;
  N2 := Length(P);
  if N2 < 3 then
      Exit;
  for I := 0 to N2 - 1 do
      Result := Result + P[I][0] * P[(I + 1) mod N2][1] -
        P[(I + 1) mod N2][0] * P[I][1];
  Result := Result * 0.5;
end;

{ DrawText does not clip, so a caption wider than its cell paints over its
  neighbour.  Measure first, with the backend's 17 percent width under-report
  corrected, and let the caller supply a shorter wording. }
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

{ Equal columns of a row, with a gutter. }
function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TWeightsLayout;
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

procedure CellChrome(D: TDrawEngine; const R: TDERect; const Accent: TDEColor;
  const ANum, ATitle, ANote: string);
var
  Box: TDERect;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, ANote, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ ------------------------------- the mover -------------------------------- }

function TWeightMover.GetBulletPosition: TVec2;
begin
  Result := P;
end;

procedure TWeightMover.SetBulletPosition(const Value: TVec2);
begin
  P := Value;
end;

function TWeightMover.GetBulletRollAngle: TGeoFloat;
begin
  Result := A;
end;

procedure TWeightMover.SetBulletRollAngle(const Value: TGeoFloat);
begin
  A := Value;
end;

procedure TWeightMover.StartBulletMovement;
begin
end;

procedure TWeightMover.DoneBulletMovement;
begin
end;

procedure TWeightMover.StartBulletRoll;
begin
end;

procedure TWeightMover.DoneBulletRoll;
begin
end;

procedure TWeightMover.StopBullet;
begin
end;

procedure TWeightMover.PauseBullet;
begin
end;

procedure TWeightMover.ResumeBullet;
begin
end;

procedure TWeightMover.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin
end;

procedure TWeightMover.BulletProgress(deltaTime: Double);
begin
end;

{ -------------------------------- one lane -------------------------------- }

constructor TWeightLane.Create(const AName, ANote: string;
  const ARim, AHot: TDEColor);
begin
  inherited Create;
  Name := AName;
  Note := ANote;
  Rim := ARim;
  Hot := AHot;

  Mover := TWeightMover.Create;
  Mover.P := Vec2(0, 0);
  Mover.A := 0;

  Engine := TBulletMovementEngine.Create;
  Engine.OnInterface := Mover;
  Engine.MaxStepHistoryNum := CAP_DEF;
  Engine.OperationMode := bmmBulletMovementPath;

  Path := TV2L.Create;
  Raster := nil;

  N := 0;
  Head := Vec2(0, 0);
  Inside := True;
  SeenFull := False;
  SeenJitter := 0;
  Restarts := 0;
  SpanPx := 0;
end;

destructor TWeightLane.Destroy;
begin
  Path.Free;
  Engine.Free;
  Mover.Free;
  inherited;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TTrailWeightsScene.Create;
var
  I: Integer;
  Names: array [0 .. LANE_COUNT - 1] of string;
  Notes: array [0 .. LANE_COUNT - 1] of string;
  Rims: array [0 .. LANE_COUNT - 1] of TDEColor;
  Hots: array [0 .. LANE_COUNT - 1] of TDEColor;
begin
  Meta.FileBase := '_293_TrailWeightsLab';
  Meta.Title := 'TRAIL WEIGHTS';
  Meta.Subtitle :=
    'one motion, three renderers: the area each one paints is what makes a tail or a blob';
  Meta.Description :=
    'Z.BulletMovementEngine x3 in three columns -> three afterimage renderers -> the coverage they spend, plotted';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, ' px/s');
  SetLiveParamSpec(2, 'WIDTH', WIDTH_MIN, WIDTH_MAX, WIDTH_DEF, ' px');

  Names[0] := 'STACK';
  Names[1] := 'STREAK';
  Names[2] := 'HYBRID';
  Notes[0] := 'one picture per sample';
  Notes[1] := 'one ribbon, width by age';
  Notes[2] := 'ribbon + last 7 pictures';
  Rims[0] := C(0.62, 0.30, 0.86, 1);
  Rims[1] := C(0.16, 0.62, 0.92, 1);
  Rims[2] := C(1.00, 0.52, 0.16, 1);
  Hots[0] := C(1.00, 0.66, 0.20, 1);
  Hots[1] := C(0.70, 1.00, 0.98, 1);
  Hots[2] := C(1.00, 0.92, 0.60, 1);
  for I := 0 to LANE_COUNT - 1 do
      FLane[I] := TWeightLane.Create(Names[I], Notes[I], Rims[I], Hots[I]);

  FOrb := TMRaster.Create;
  FOrbFromFile := False;
  for I := 0 to LANE_COUNT - 1 do
      FLane[I].Raster := FOrb;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'COVERAGE (px2)';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  { Above the plot, not inside it: a legend inside a plot this narrow would sit
    on top of the curves. }
  FChart.Legend.Position := clpTop;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('s');
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('h');
  { smooth=false on purpose: a spline through 1/60 s samples overshoots on the
    steep segments and the overshoot is clipped, which reads as a broken curve. }
  with FChart.AddSeries('line', 'i', 's',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'stack';
      Color := C(0.72, 0.46, 0.98, 1);
    end;
  with FChart.AddSeries('line', 'i', 'k',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'streak';
      Color := C(0.34, 0.82, 1.00, 1);
    end;
  with FChart.AddSeries('line', 'i', 'h',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'hybrid';
      Color := C(1.00, 0.66, 0.32, 1);
    end;

  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartMs := 0;

  FCap := CAP_DEF;
  FSpritePx := 36;
  FColW := 250;
  FColH := 260;
  FWidth := WIDTH_DEF;
end;

destructor TTrailWeightsScene.Destroy;
var
  I: Integer;
begin
  FChart.Free;
  for I := 0 to LANE_COUNT - 1 do
      FLane[I].Free;
  FOrb.Free;
  inherited;
end;

function OrbFile: string;
begin
  { ArtifactPath resolves against the exe folder and prefixes the exe name, so a
    copied exe finds its sprite beside itself and nowhere else. }
  Result := ArtifactPath(ASSET_ORB);
end;

{ An orb is arithmetic: a hot core, a halo that falls off as a squared radius,
  and a six lobed modulation that reads as rays.  Painted once and written beside
  the exe, where it may be replaced by real artwork of the same size. }
procedure TTrailWeightsScene.BuildOrbRaster(var R: TMRaster; const AW,
  AH: Integer);
var
  X, Y: Integer;
  CX, CY, DX, DY, Dist, Ang, Halo, Core, Rays, Alpha, Ramp: Single;
begin
  if R = nil then
      Exit;
  R.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        DX := (X - CX) / CX;
        DY := (Y - CY) / CY;
        Dist := Sqrt(DX * DX + DY * DY);
        if Dist >= 1 then
          begin
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        { A filled disc with a soft rim, not a tight glow.  The three columns are
          meant to differ only in how they spend alpha, so the sprite has to cover
          real area: with a narrow glow the stack would read as a chain of dots
          and the comparison against the solid ribbon would be about artwork
          rather than about coverage. }
        Core := Power(MaxF(0, 1 - Dist / 0.66), 1.15);
        Halo := Power(MaxF(0, 1 - Dist), 2.4) * 0.45;
        Ang := ArcTan2(DY, DX);
        Rays := 0.80 + 0.20 * Power(Abs(Cos(Ang * 3)), 6);
        Alpha := EnsureRange(Core + Halo * Rays, 0, 1);
        Ramp := EnsureRange(Core * 1.5, 0, 1);
        { A cool rim and a near white core.  The colour ramp matches the ribbon
          ramp, so a tail and its head read as one object. }
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (0.52 + 0.44 * Ramp))),
          ClampByte(Round(255 * (0.46 + 0.50 * Ramp))),
          ClampByte(Round(255 * (0.92 - 0.30 * Ramp))),
          ClampByte(Round(Alpha * 255)));
      end;
  R.ReadyBits;
end;

procedure TTrailWeightsScene.EnsureAssets;
var
  F: string;
begin
  if FOrb.Width > 2 then
      Exit;
  F := OrbFile;
  FOrbFromFile := False;
  if FileExists(F) then
    begin
      try
        FOrb.LoadFromFile(F);
        FOrbFromFile := FOrb.Width > 2;
      except
        FOrbFromFile := False;
      end;
    end;
  if not FOrbFromFile then
    begin
      BuildOrbRaster(FOrb, ORB_TEX, ORB_TEX);
      try
        FOrb.SaveToFile(F);
      except
        { A read-only directory must not stop the page from drawing. }
      end;
    end;
  FOrb.ReadyBits;
end;

{ Three columns inside the stage box, one per renderer.  Columns rather than
  rows: a lane only ~100 px tall would flatten the loop into a straight line, and
  a straight line explains nothing about how a renderer handles curvature.

  Each column holds a closed ellipse in stage pixel space, so one unit is one
  pixel and the chord between two samples is a fair measure of the arc.  The
  three ellipses come from one formula at the same radii, so all three recorders
  see the same geometry. }
procedure TTrailWeightsScene.BuildLanes(const ABox: TDERect);
var
  I, J, N: Integer;
  T, CX, CY, RX, RY, LW, LH, ColW, X0, LoopH: Single;
begin
  LW := ABox[1, 0] - ABox[0, 0];
  LH := ABox[1, 1] - ABox[0, 1];
  ColW := (LW - LANE_GAP * (LANE_COUNT - 1)) / LANE_COUNT;
  LoopH := LH - LANE_HEADER;
  FColW := ColW;
  FColH := LoopH;

  { The radius leaves room for the sprite everywhere on the loop; without that
    the head is clipped by the column edge on each turn. }
  RX := MaxF(ColW * 0.5 - FSpritePx * 0.55 - 8, 20);
  RY := MaxF(LoopH * 0.5 - FSpritePx * 0.55 - 8, 12);

  N := LAPS * PTS_PER_LAP;
  for I := 0 to LANE_COUNT - 1 do
    begin
      X0 := ABox[0, 0] + I * (ColW + LANE_GAP);
      CX := X0 + ColW * 0.5;
      CY := ABox[0, 1] + LANE_HEADER + LoopH * 0.5;
      FLane[I].Lane := RectV2(X0, ABox[0, 1], X0 + ColW, ABox[1, 1]);
      FLane[I].Path.Clear;
      for J := 0 to N - 1 do
        begin
          T := J / PTS_PER_LAP * 2 * Pi;
          FLane[I].Path.Add(CX + RX * Cos(T), CY + RY * Sin(T));
        end;
      { Close the loop exactly, so a restart continues where the head stopped. }
      FLane[I].Path.Add(CX + RX, CY);
    end;

  FPathW := LW;
  FPathH := LH;
  FPathReady := True;
end;

procedure TTrailWeightsScene.RestartChannel(O: TWeightLane);
begin
  if (O.Path = nil) or (O.Path.Count < 3) then
      Exit;
  O.Mover.P := O.Path[0]^;
  O.Engine.Start(O.Path);
  Inc(O.Restarts);
end;

{ Every column is stepped the same number of times per frame, so the three
  recorders stay on one clock.  All three are commanded the same speed: the page
  compares renderers, so the recordings must match. }
procedure TTrailWeightsScene.StepEngines(const Ctx: TDemoContext;
  const ACap, ASpeed: Single);
var
  DT: Double;
  I, K: Integer;
begin
  FCap := Round(ACap);
  for K := 0 to LANE_COUNT - 1 do
    begin
      FLane[K].Engine.MaxStepHistoryNum := FCap;
      FLane[K].Engine.MoveSpeed := ASpeed;
      FLane[K].Engine.RollSpeed := ROLL_DPS;
    end;

  if not FStarted then
    begin
      { Prime the recorders so the first painted frame already carries three
        tails instead of three dots. }
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for I := 0 to 89 do
        begin
          for K := 0 to LANE_COUNT - 1 do
            begin
              if not FLane[K].Engine.Active then
                  RestartChannel(FLane[K]);
              FLane[K].Engine.Progress(STEP_DT);
            end;
        end;
      Exit;
    end;

  DT := Ctx.Time - FLastTime;
  if (DT < 0) or (DT > 6) then
      DT := 0;
  FLastTime := Ctx.Time;
  FAcc := FAcc + DT;

  I := 0;
  while (FAcc >= STEP_DT) and (I < 240) do
    begin
      for K := 0 to LANE_COUNT - 1 do
        if not FLane[K].Engine.Active then
            RestartChannel(FLane[K]);
      for K := 0 to LANE_COUNT - 1 do
        if FLane[K].Engine.Active then
            FLane[K].Engine.Progress(STEP_DT);
      FAcc := FAcc - STEP_DT;
      Inc(I);
    end;
end;

{ Walks one recorder and derives every number the page shows for that column.
  Guarded, because a corrupted Next pointer must not hang the paint. }
procedure TTrailWeightsScene.ReadChannel(O: TWeightLane);
var
  P: TBulletMovementStepHistory.POrderStruct;
  I, Guard: Integer;
  D, Total, Jitter, R, DX, DY: Single;
begin
  O.N := 0;
  Guard := 0;
  P := O.Engine.StepHistory.Current;
  while (P <> nil) and (O.N < MAX_SAMPLES) and (Guard < 4096) do
    begin
      O.Samples[O.N] := P^.Data.Position;
      O.Angles[O.N] := P^.Data.Angle;
      Inc(O.N);
      Inc(Guard);
      P := P^.Next;
    end;

  O.StepMean := 0;
  O.StepMax := 0;
  O.SpanPx := 0;
  O.Inside := True;
  if O.N = 0 then
      Exit;

  Total := 0;
  for I := 1 to O.N - 1 do
    begin
      DX := O.Samples[I][0] - O.Samples[I - 1][0];
      DY := O.Samples[I][1] - O.Samples[I - 1][1];
      D := Sqrt(DX * DX + DY * DY);
      Total := Total + D;
      if D > O.StepMax then
          O.StepMax := D;
    end;
  if O.N > 1 then
      O.StepMean := Total / (O.N - 1);

  O.Head := Vec2(O.Samples[O.N - 1][0], O.Samples[O.N - 1][1]);
  O.SpanPx := Sqrt(Sqr(O.Head[0] - O.Samples[0][0]) +
    Sqr(O.Head[1] - O.Samples[0][1]));

  { The engine cannot clip, so geometry is what keeps a lane tidy. }
  R := FSpritePx * 0.52;
  for I := 0 to O.N - 1 do
    if (O.Samples[I][0] - R < O.Lane[0, 0]) or
      (O.Samples[I][0] + R > O.Lane[1, 0]) or
      (O.Samples[I][1] - R < O.Lane[0, 1]) or
      (O.Samples[I][1] + R > O.Lane[1, 1]) then
      begin
        O.Inside := False;
        Break;
      end;

  if O.N >= FCap then
      O.SeenFull := True;
  if (O.N >= 8) and (O.StepMean > 0) then
    begin
      Jitter := O.StepMax / O.StepMean;
      if Jitter > O.SeenJitter then
          O.SeenJitter := Jitter;
    end;
end;

{ The three weight profiles, computed once and then used by both the painters and
  the chart.  T is the age ramp: 0 at the oldest sample, 1 at the head.

  Alpha alone does not explain the look, because a stack of overlapping pictures
  spends its alpha on the same pixels several times over.  What the eye reads is
  coverage: alpha multiplied by the area it was spread over. }
procedure TTrailWeightsScene.ComputeWeights(O: TWeightLane);
var
  I: Integer;
  T, Sc, Rad, SpriteArea, Wd, SegLen, DX, DY: Single;
begin
  O.InkS := 0;
  O.InkK := 0;
  O.InkH := 0;
  if O.N < 1 then
      Exit;
  for I := 0 to O.N - 1 do
    begin
      if O.N > 1 then
          T := I / (O.N - 1)
      else
          T := 1;

      { STACK: one picture per sample, the 291/292 ramp.  The floor is 0.16 and
        the sprite is larger than one sample step on purpose: that is what makes
        the overlaps add up into a solid mass, which is the look this column
        exists to criticise. }
      O.AlphaS[I] := 0.16 + 0.60 * T * T;
      Sc := 0.36 + 0.56 * T;
      Rad := FSpritePx * Sc * 0.5;
      SpriteArea := Pi * Rad * Rad;

      { STREAK: one ribbon.  Each segment covers its own length times its own
        width, so neighbouring samples cannot pile up into a solid. }
      O.AlphaK[I] := 0.07 + 0.60 * T * T;
      Wd := FWidth * (0.18 + 0.82 * T);
      if I > 0 then
        begin
          DX := O.Samples[I][0] - O.Samples[I - 1][0];
          DY := O.Samples[I][1] - O.Samples[I - 1][1];
          SegLen := Sqrt(DX * DX + DY * DY);
        end
      else
          SegLen := 0;

      { HYBRID: the ribbon, plus real weight on the last few samples. }
      if I >= O.N - HYBRID_SPRITES then
        begin
          O.AlphaH[I] := O.AlphaK[I] + 0.35;
          if O.AlphaH[I] > 1 then
              O.AlphaH[I] := 1;
        end
      else
          O.AlphaH[I] := O.AlphaK[I];

      O.CovS[I] := O.AlphaS[I] * SpriteArea;
      O.CovK[I] := O.AlphaK[I] * Wd * SegLen;
      O.CovH[I] := O.CovK[I];
      if I >= O.N - HYBRID_SPRITES then
          O.CovH[I] := O.CovH[I] + (O.AlphaH[I] - O.AlphaK[I]) *
            Pi * Sqr(FSpritePx * (0.85 + 0.15 * T) * 0.5);

      { The head is painted at full presence by every renderer and is not part of
        the tail comparison, so only its alpha is recorded, not its coverage. }
      if I = O.N - 1 then
        begin
          O.AlphaS[I] := 1;
          O.AlphaK[I] := 1;
          O.AlphaH[I] := 1;
          O.CovS[I] := 0;
          O.CovK[I] := 0;
          O.CovH[I] := 0;
        end;

      O.InkS := O.InkS + O.CovS[I];
      O.InkK := O.InkK + O.CovK[I];
      O.InkH := O.InkH + O.CovH[I];
    end;

  { Only a full window makes the three renderers comparable, so the page reports
    the coverage of the fullest window it has seen rather than the last frame's. }
  if O.N >= FCap then
    begin
      if O.InkS > O.SeenInkS then
          O.SeenInkS := O.InkS;
      if O.InkK > O.SeenInkK then
          O.SeenInkK := O.InkK;
      if O.InkH > O.SeenInkH then
          O.SeenInkH := O.InkH;
    end;
end;

procedure TTrailWeightsScene.DrawStackTail(D: TDrawEngine; O: TWeightLane);
var
  I: Integer;
  T, Sc, Half, X, Y: Single;
  Sour, Dest: TDERect;
begin
  if (O.N < 2) or (O.Raster.Width < 3) then
      Exit;
  Sour := RectV2(0, 0, O.Raster.Width, O.Raster.Height);
  for I := 0 to O.N - 2 do
    begin
      T := I / (O.N - 1);
      Sc := 0.36 + 0.56 * T;
      Half := FSpritePx * Sc * 0.5;
      X := O.Samples[I][0];
      Y := O.Samples[I][1];
      Dest := RectV2(X - Half, Y - Half, X + Half, Y + Half);
      D.DrawPicture(O.Raster, Sour, Dest, O.Angles[I], O.AlphaS[I]);
    end;
end;

{ The tapered ribbon.  Each segment is one quad whose two ends carry that
  segment's own width, and neighbouring quads share their edge exactly.

  A polyline drawn as separate thick lines is the obvious alternative, but every
  line end overlaps its neighbour by half a width, and two alpha blends read as a
  bead at every sample.  Quads that share an edge have no doubled pixels, which
  is the whole point of the streak: a clean edge from head to tip. }
procedure TTrailWeightsScene.DrawStreakTail(D: TDrawEngine; O: TWeightLane;
  const AWidth: Single);
var
  I: Integer;
  T, W0, W1, DX, DY, Len, NX, NY, X0, Y0, X1, Y1: Single;
  Quad: TArrayVec2;
  Tmp: TVec2;
begin
  if O.N < 2 then
      Exit;
  SetLength(Quad, 4);
  for I := 1 to O.N - 1 do
    begin
      T := I / (O.N - 1);
      W0 := AWidth * (0.18 + 0.82 * ((I - 1) / (O.N - 1))) * 0.5;
      W1 := AWidth * (0.18 + 0.82 * T) * 0.5;

      X0 := O.Samples[I - 1][0];
      Y0 := O.Samples[I - 1][1];
      X1 := O.Samples[I][0];
      Y1 := O.Samples[I][1];
      DX := X1 - X0;
      DY := Y1 - Y0;
      Len := Sqrt(DX * DX + DY * DY);
      if Len < 0.001 then
          Continue;
      { Unit normal of the segment: width is measured across the travel. }
      NX := -DY / Len;
      NY := DX / Len;

      Quad[0] := Vec2(X0 + NX * W0, Y0 + NY * W0);
      Quad[1] := Vec2(X1 + NX * W1, Y1 + NY * W1);
      Quad[2] := Vec2(X1 - NX * W1, Y1 - NY * W1);
      Quad[3] := Vec2(X0 - NX * W0, Y0 - NY * W0);

      { Normalise the winding instead of relying on the caller's point order: a
        clockwise quad has a negative signed area and a guarded backend would drop
        it without any error. }
      if SignedArea(Quad) < 0 then
        begin
          Tmp := Quad[1];
          Quad[1] := Quad[3];
          Quad[3] := Tmp;
        end;

      D.FillPolygon(Quad, WithAlpha(Mix(O.Rim, O.Hot, T), O.AlphaK[I]));
    end;
  SetLength(Quad, 0);
end;

procedure TTrailWeightsScene.DrawHybridTail(D: TDrawEngine; O: TWeightLane;
  const AWidth: Single);
var
  I: Integer;
  T, Sc, Half, X, Y, Extra: Single;
  Sour, Dest: TDERect;
begin
  DrawStreakTail(D, O, AWidth);
  if (O.N < 2) or (O.Raster.Width < 3) then
      Exit;
  Sour := RectV2(0, 0, O.Raster.Width, O.Raster.Height);
  for I := O.N - HYBRID_SPRITES to O.N - 2 do
    if I >= 0 then
      begin
        T := I / (O.N - 1);
        Sc := 0.85 + 0.15 * T;
        Half := FSpritePx * Sc * 0.5;
        X := O.Samples[I][0];
        Y := O.Samples[I][1];
        { The sprite adds its own weight on top of the ribbon, which is exactly
          what the hybrid coverage array already accounts for. }
        Extra := O.AlphaH[I] - O.AlphaK[I];
        if Extra <= 0.01 then
            Continue;
        Dest := RectV2(X - Half, Y - Half, X + Half, Y + Half);
        D.DrawPicture(O.Raster, Sour, Dest, O.Angles[I], Extra);
      end;
end;

procedure TTrailWeightsScene.DrawHead(D: TDrawEngine; O: TWeightLane);
var
  Half: Single;
  Sour, Dest: TDERect;
begin
  if (O.N < 1) or (O.Raster.Width < 3) then
      Exit;
  Half := FSpritePx * 0.5;
  Sour := RectV2(0, 0, O.Raster.Width, O.Raster.Height);
  Dest := RectV2(O.Head[0] - Half, O.Head[1] - Half, O.Head[0] + Half,
    O.Head[1] + Half);
  D.DrawPicture(O.Raster, Sour, Dest, O.Angles[O.N - 1], 1.0);
end;

procedure TTrailWeightsScene.DrawStage(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  W, H, GX, GY, VX, VY: Single;
  I, K: Integer;
  O: TWeightLane;
  S: string;
begin
  CellChrome(D, R, VioletColor, '01', 'THREE RENDERERS',
    'same motion, same recorder content, three ways to spend alpha');
  Box := CellBoxOf(R);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 60) or (H < 160) then
      Exit;

  { Dot grid: one frame of reference shared by the three columns. }
  GY := Box[0, 1] + 14;
  while GY < Box[1, 1] do
    begin
      GX := Box[0, 0] + 14;
      while GX < Box[1, 0] do
        begin
          D.FillBox(RectV2(GX, GY, GX + 1.5, GY + 1.5),
            C(0.30, 0.42, 0.58, 0.14));
          GX := GX + 26;
        end;
      GY := GY + 26;
    end;

  for K := 0 to LANE_COUNT - 1 do
    begin
      O := FLane[K];
      W := O.Lane[1, 0] - O.Lane[0, 0];
      if W < 40 then
          Continue;

      { Column furniture: a separator, the column name and its technique note,
        then the faint path the head will follow. }
      if K > 0 then
          D.DrawLine(Vec2(O.Lane[0, 0] - LANE_GAP * 0.5, Box[0, 1]),
            Vec2(O.Lane[0, 0] - LANE_GAP * 0.5, Box[1, 1]),
            C(0.22, 0.30, 0.42, 0.55), 1);

      TextCenter(D, RectV2(O.Lane[0, 0], Box[0, 1] + 2, O.Lane[1, 0],
        Box[0, 1] + 16), Format('%d  %s', [K + 1, O.Name]), 10, O.Hot);
      TextCenter(D, RectV2(O.Lane[0, 0], Box[0, 1] + 17, O.Lane[1, 0],
        Box[0, 1] + 30), O.Note, 8.5, MutedColor);

      if FPathReady and (O.Path.Count > 2) then
        begin
          I := 0;
          while I + 2 < O.Path.Count do
            begin
              VX := O.Path[I]^[0];
              VY := O.Path[I]^[1];
              D.DrawLine(Vec2(VX, VY),
                Vec2(O.Path[I + 2]^[0], O.Path[I + 2]^[1]),
                C(0.35, 0.50, 0.70, 0.09), 1);
              Inc(I, 8);
            end;
        end;

      if O.N < 1 then
          Continue;
      case K of
        0: DrawStackTail(D, O);
        1: DrawStreakTail(D, O, FWidth);
      else
        DrawHybridTail(D, O, FWidth);
      end;
      DrawHead(D, O);
    end;

  S := Format('coverage on the tails:  stack %s   streak %s   hybrid %s  (px2 x alpha)',
    [KStr(InkSOf(FLane[0])), KStr(InkKOf(FLane[1])), KStr(InkHOf(FLane[2]))]);
  S := CaptionFor(D, S, Format('tail coverage  stack %s  /  streak %s',
    [KStr(InkSOf(FLane[0])), KStr(InkKOf(FLane[1]))]), R[1, 0] - R[0, 0] - 36);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    S, 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    CaptionFor(D, 'same samples, same window: the stack paints over its own pixels, the ribbon does not',
    'the stack paints over its own pixels', R[1, 0] - R[0, 0] - 36), 10,
    MutedColor);
end;

procedure TTrailWeightsScene.DrawSignal(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, M, TM, JS, JK, JH: Integer;
  T0: Double;
begin
  CellChrome(D, R, AccentColor, '02', 'WEIGHT CURVE',
    'the coverage each renderer actually painted, sample by sample');
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  M := FLane[0].N;
  if FLane[1].N < M then
      M := FLane[1].N;
  if FLane[2].N < M then
      M := FLane[2].N;
  if M < 4 then
    begin
      TextCenter(D, Plot, 'collecting three histories', 12, MutedColor);
      TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
        'waiting for the recorders to fill', 10, InkColor);
      Exit;
    end;

  { Aligned at the head: index 0 is the newest slice of each column.  The head
    itself is left out of the series on purpose - it is painted at full presence
    by all three renderers, so counting it would put a spike at the right edge
    that says nothing about the tails. }
  JS := FLane[0].N - M;
  JK := FLane[1].N - M;
  JH := FLane[2].N - M;
  TM := M - 1;
  for I := 0 to TM - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('s', I, FLane[0].CovS[JS + I]);
      FChart.Data.SetNumber('k', I, FLane[1].CovK[JK + I]);
      FChart.Data.SetNumber('h', I, FLane[2].CovH[JH + I]);
    end;
  FChart.Data.RowCount := TM;
  FChartRows := TM;

  { PerfMs is the only clock fine enough here: Now has a ~15 ms tick, which
    rounds a sub-millisecond chart render to zero. }
  T0 := PerfMs;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := PerfMs - T0;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('%d tail samples  /  width %.1f px  /  %.2f ms',
    [TM, FWidth, FChartMs]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    CaptionFor(D, 'three series over one x axis; the head sits just past the right hand end',
    'three series over one x axis', R[1, 0] - R[0, 0] - 36), 10, MutedColor);
end;

procedure TTrailWeightsScene.DrawCards(D: TDrawEngine; const R: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'HISTORY';
  Values[0] := Format('%d / %d', [FLane[0].N, FCap]);
  Notes[0] := 'samples in each recorder, all three columns';
  Accents[0] := AccentColor;
  Labels[1] := 'STEP';
  Values[1] := Format('%.1f px', [FLane[0].StepMean]);
  Notes[1] := Format('max %.1f, jitter %.2f', [FLane[0].StepMax, FLane[0].SeenJitter]);
  Accents[1] := GreenColor;
  Labels[2] := 'COVERAGE';
  Values[2] := KStr(InkSOf(FLane[0])) + ' px2';
  Notes[2] := Format('streak %s, hybrid %s', [KStr(InkKOf(FLane[1])), KStr(InkHOf(FLane[2]))]);
  Accents[2] := AmberColor;
  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FDrawMs]);
  Notes[3] := Format('chart %.2f ms, %d series', [FChartMs, FChart.SeriesCount]);
  Accents[3] := PinkColor;

  { StatCard needs about 76 px; below that the value is printed outside its own
    card, so the row degrades to one metric per line. }
  CardH := R[1, 1] - R[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := R[0, 1] + 2 + K * Pitch;
          TextAt(D, R[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, R[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, R[0, 0] + 300, Y + 1, R[1, 0] - R[0, 0] - 310, Notes[K], 8.5,
            Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(R, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

{ ------------------------------ the readings ------------------------------- }

function TTrailWeightsScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay: TWeightsLayout;
  Box: TDERect;
  Ok: Boolean;
  Diag: string;
  D01, D02, D12, Delta: Single;
begin
  Ok := True;
  ALog.Add(Format('wt:layout columns=%d col=%.0fx%.0f gap=%d', [LANE_COUNT,
    FColW, FColH, LANE_GAP]));
  ALog.Add(Format('wt:engine a=%d b=%d c=%d cap=%d full=%s/%s/%s',
    [FLane[0].N, FLane[1].N, FLane[2].N, FCap,
    BoolToStr(FLane[0].SeenFull, True), BoolToStr(FLane[1].SeenFull, True),
    BoolToStr(FLane[2].SeenFull, True)]));
  ALog.Add(Format('wt:step mean=%.3f max=%.3f jitter=%.3f', [FLane[0].StepMean,
    FLane[0].StepMax, FLane[0].SeenJitter]));

  { Three recorders fed the same motion must agree; if they do not, the page is
    comparing something other than the renderer. }
  D01 := Abs(FLane[0].StepMean - FLane[1].StepMean);
  D02 := Abs(FLane[0].StepMean - FLane[2].StepMean);
  D12 := Abs(FLane[1].StepMean - FLane[2].StepMean);
  Delta := MaxF(D01, MaxF(D02, D12));
  ALog.Add(Format('wt:agree max_delta=%.4f px', [Delta]));

  ALog.Add(Format('wt:inside a=%s b=%s c=%s', [BoolToStr(FLane[0].Inside, True),
    BoolToStr(FLane[1].Inside, True), BoolToStr(FLane[2].Inside, True)]));
  ALog.Add(Format('wt:ink stack=%.0f streak=%.0f hybrid=%.0f px2 live=%.0f/%.0f/%.0f',
    [InkSOf(FLane[0]), InkKOf(FLane[1]), InkHOf(FLane[2]),
    FLane[0].InkS, FLane[1].InkK, FLane[2].InkH]));
  ALog.Add(Format('wt:asset orb=%s from_file=%s tex=%dx%d',
    [BoolToStr(FOrb.Width > 2, True), BoolToStr(FOrbFromFile, True),
    FOrb.Width, FOrb.Height]));
  ALog.Add('chart:rows=' + IntToStr(FChartRows) + ' series=' +
    IntToStr(FChart.SeriesCount));
  Diag := FChart.LastDiagnostics;
  ALog.Add('chart:diag=' + StringReplace(Diag, sLineBreak, ' | ',
    [rfReplaceAll]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));

  Lay := LayoutOf(1600, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('wt:box 1600x900 stage=%.0fx%.0f signal=%.0fx%.0f cards=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    Lay.CardRow[1, 1] - Lay.CardRow[0, 1]]));
  Lay := LayoutOf(1240, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('wt:box 1240x900 stage=%.0fx%.0f signal=%.0fx%.0f col=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    (Box[1, 0] - Box[0, 0] - LANE_GAP * (LANE_COUNT - 1)) / LANE_COUNT]));

  if (FColH < 140) or (FColW < 120) then
    begin
      ALog.Add('wt:fail a column is too small to show a loop');
      Ok := False;
    end;
  if not (FLane[0].SeenFull and FLane[1].SeenFull and FLane[2].SeenFull) then
    begin
      ALog.Add('wt:fail a recorder never filled its window');
      Ok := False;
    end;
  if not (FLane[0].Inside and FLane[1].Inside and FLane[2].Inside) then
    begin
      ALog.Add('wt:fail a sample left its lane');
      Ok := False;
    end;
  if FLane[0].SeenJitter > 3.0 then
    begin
      ALog.Add('wt:fail sample spacing jitter above 3.0');
      Ok := False;
    end;
  if Delta > 0.05 then
    begin
      ALog.Add('wt:fail the three recorders disagree about the same motion');
      Ok := False;
    end;

  { The visual claim of the page: on the same samples the stack paints far more
    area than the ribbon, and that surplus is what turns a tail into a blob. }
  if InkSOf(FLane[0]) <= InkKOf(FLane[1]) * 2 then
    begin
      ALog.Add('wt:fail the stack does not paint at least twice the area of the streak');
      Ok := False;
    end;

  if FChart.SeriesCount <> 3 then
    begin
      ALog.Add('wt:fail chart does not hold three series');
      Ok := False;
    end;
  if (CountStr(Diag, 'valid=true') < 3) or (CountStr(Diag, 'valid=false') > 0) then
    begin
      ALog.Add('wt:fail a chart series is not valid');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('wt:fail chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('wt:state=ok')
  else
      ALog.Add('wt:state=fail');
  Result := Ok;
end;

{ -------------------------------- the page -------------------------------- }

procedure TTrailWeightsScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TWeightsLayout;
  Box: TDERect;
  W, H, Speed: Single;
  T0: Double;
  K: Integer;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Sized from the column rather than the page: one sprite has to fit inside one
    loop without touching the column edge or its header, and the same sprite is
    reused by the stack, the hybrid and the head. }
  FSpritePx := EnsureRange((W - LANE_GAP * (LANE_COUNT - 1)) / LANE_COUNT * 0.15,
    18, 42);
  FWidth := Ctx.LiveParam[2];

  if (not FPathReady) or (Abs(W - FPathW) > 0.5) or (Abs(H - FPathH) > 0.5) then
    begin
      BuildLanes(Box);
      for K := 0 to LANE_COUNT - 1 do
          RestartChannel(FLane[K]);
    end;

  Speed := Ctx.LiveParam[1];

  T0 := PerfMs;
  StepEngines(Ctx, Ctx.LiveParam[0], Speed);
  for K := 0 to LANE_COUNT - 1 do
    begin
      ReadChannel(FLane[K]);
      ComputeWeights(FLane[K]);
    end;

  DrawHeader(D, Ctx, '293 WEIGHTS', 'TRAIL WEIGHTS',
    'three renderers, one motion: the area a tail paints is what makes it a tail instead of a blob');

  DrawStage(D, Lay.StageCell);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := PerfMs - T0;
  DrawFooter(D, Ctx,
    'each column flies its own engine over the same geometry; the curve is the coverage that renderer actually painted');
end;

procedure TTrailWeightsScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

function NewTrailWeightsScene: TDemoScene;
begin
  Result := TTrailWeightsScene.Create;
end;

end.
