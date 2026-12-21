unit _291_TrailChartLabFrm;

{
  TRAIL & SIGNAL  (demo 291)
  ==========================

  THREE LIBRARIES, ONE MOTION
  ---------------------------
  Z.BulletMovementEngine   flies a picture along a closed loop and records
                           (position, roll angle) for every step it takes.
                           That queue is the only source of motion in this page.
  Z.DrawEngine             draws the picture, the ordinary scene furniture and
                           every afterimage, one sprite per recorded sample.
  Z.DrawEngine.Chart       plots the instantaneous speed of the very same
                           samples, so the tail on the left and the curve on
                           the right cannot disagree: they read one buffer.

  01 TRAIL STAGE
     The head is the newest sample.  Older samples are redrawn from oldest to
     newest with a ramp: the further back, the smaller and the fainter.  A thin
     ribbon connects the samples so the arc stays readable where two ghosts
     overlap, and a small HUD chip rides the head; the last three chip plates
     are echoed behind it, which is the "UI in motion also smears" half of the
     request.

     The library ships TBullet_Picture_OverlapShadow, which walks this same
     history, but its alpha ramp tops out at a fifth of the picture alpha - by
     design a subtle smear.  A demo about afterimages needs a visible ramp, so
     the ramp is here; the library primitive is left alone.

  02 TRAIL SIGNAL
     One chart point per history sample: the distance to the previous sample
     times sixty, i.e. pixels per second.  A reference line marks the mean of
     the visible window, so a change of speed is visible as a change of the
     curve's height against a fixed-looking band.

  WHAT THE LOG PROVES
    trail:engine / trail:span / trail:step / trail:inside / chart:render
    describe measured values; trail:state is ok only when the recorder filled
    up at least once, the sample spacing stayed within the jitter bound, every
    sample stayed inside the stage box and the chart rendered without error.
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
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.BulletMovementEngine,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { The one asset this page needs, beside the exe. }
  ASSET_COMET = '_comet.png';
  COMET_TEX = 128;

  { Engine cadence.  Every recorded step is exactly STEP_DT apart, which is
    what lets the chart label its points in seconds without a timestamp. }
  STEP_DT = 1 / 60;

  { Degrees per second the engine is allowed while it turns onto a segment.
    A low value throttles translation too, because the engine will not move until
    the roll has caught up, which makes the recorded spacing uneven. }
  ROLL_DPS = 180000;

  { The loop: LAPS turns of a Gerono lemniscate, sampled PTS_PER_LAP times.  The
    first and the last point coincide exactly, so a restart at the end of the
    path continues where the head stopped. }
  LAPS = 3;
  PTS_PER_LAP = 600;

  { History slots the page can hold.  The deck cap is a slider, never a hard
    limit of the renderer. }
  MAX_SAMPLES = 96;

  CAP_MIN = 6;
  CAP_MAX = 72;
  CAP_DEF = 28;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_DEF = 900;
  FADE_MIN = 0.15;
  FADE_MAX = 1.0;
  FADE_DEF = 0.75;

  { Page grid. }
  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { The movement engine only talks to its host through this interface: it reads
    the position and the roll angle when it needs them and writes them back after
    every step.  The callbacks are deliberately empty - this page does not need
    to know when a step happens, it samples the recorder instead. }
  TTrailMover = class(TCore_InterfacedObject_Intermediate,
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

  TTrailChartScene = class(TDemoScene)
  private
    FMover: TTrailMover;
    FEngine: TBulletMovementEngine;
    FPath: TV2L;

    { The last path amplitudes.  A resize that changes the stage box by more
      than a pixel rebuilds the loop, because the loop lives in normalised stage
      coordinates and its amplitude is what keeps the sprites inside the box. }
    FPathW: Single;
    FPathH: Single;
    FPathReady: Boolean;

    FStarted: Boolean;
    FLastTime: Double;
    FAcc: Double;

    FComet: TMRaster;
    FSlot: TRasterSlot;
    FLoaded: Boolean;
    FFromFile: Boolean;

    FChart: TChart;
    FSeries: TChartSeries;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartError: string;
    FChartMs: Double;

    { One entry per recorded sample, oldest first, in normalised stage space. }
    FSamples: array [0 .. MAX_SAMPLES - 1] of TVec2;
    FAngles: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    FSpeeds: array [0 .. MAX_SAMPLES - 1] of Single;
    FTurn: array [0 .. MAX_SAMPLES - 1] of Single;
    FTurnMean: Single;

    FHistoryN: Integer;
    FCap: Integer;
    FSpanPx: Single;
    FStepMean: Single;
    FStepMax: Single;
    FInside: Boolean;
    FSpritePx: Single;
    FLastSteps: Integer;
    FPosBefore: TVec2;
    FPosAfter: TVec2;
    FHeadPx: TDEVec;
    FRestarts: Integer;

    { Run accumulators.  The exit log describes the whole session, not only the
      last painted frame, so a sample taken right after a restart cannot make
      the report claim less than the run proved. }
    FSeenFull: Boolean;
    FSeenSpan: Single;
    FSeenJitter: Single;
    FInsideAll: Boolean;
    FChecks: Integer;

    FDrawMs: Double;

    procedure EnsureAssets;
    function AssetFile: string;
    procedure BuildCometRaster(var R: TMRaster; const AW, AH: Integer);
    procedure BuildPath(const ABox: TDERect);
    procedure RestartRun;
    procedure StepEngine(const Ctx: TDemoContext; const ASpeed: Single);
    procedure ReadHistory(const ABox: TDERect);
    procedure DrawStage(D: TDrawEngine; const R: TDERect; const AFade: Single);
    procedure DrawSignal(D: TDrawEngine; const R: TDERect);
    procedure DrawCards(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_291_TrailChartLabForm = class(TForm)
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
    FScene: TTrailChartScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _291_TrailChartLabForm: T_291_TrailChartLabForm;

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

{ Straight line blend of two colours, used for the ribbon and for the ramp
  between the cool ghost tail and the hot head. }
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

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

{ Content band, then a 70/30 split: the stage cell needs width for the tail,
  the chart cell needs enough plot area to keep its labels apart.  Every number
  is derived from the page size, so the page survives the window resize. }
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
  Result.CardRow := RectV2(Result.Content[0, 0],
    Result.StageCell[1, 1] + GUTTER, Result.Content[1, 0],
    Result.Content[1, 1]);
end;

{ Inner drawing box of a cell: the title band on top, the caption band at the
  bottom.  Nothing is ever painted outside it by this page. }
function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

{ One cell: accent bar, index, title, note line and a bordered box.  Identical
  for both cells, so it is written once. }
procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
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

function TTrailMover.GetBulletPosition: TVec2;
begin
  Result := P;
end;

procedure TTrailMover.SetBulletPosition(const Value: TVec2);
begin
  P := Value;
end;

function TTrailMover.GetBulletRollAngle: TGeoFloat;
begin
  Result := A;
end;

procedure TTrailMover.SetBulletRollAngle(const Value: TGeoFloat);
begin
  A := Value;
end;

procedure TTrailMover.StartBulletMovement;
begin
end;

procedure TTrailMover.DoneBulletMovement;
begin
end;

procedure TTrailMover.StartBulletRoll;
begin
end;

procedure TTrailMover.DoneBulletRoll;
begin
end;

procedure TTrailMover.StopBullet;
begin
end;

procedure TTrailMover.PauseBullet;
begin
end;

procedure TTrailMover.ResumeBullet;
begin
end;

procedure TTrailMover.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin
end;

procedure TTrailMover.BulletProgress(deltaTime: Double);
begin
end;

{ ------------------------------- the scene -------------------------------- }

constructor TTrailChartScene.Create;
begin
  Meta.FileBase := '_291_TrailChartLab';
  Meta.Title := 'TRAIL & SIGNAL';
  Meta.Subtitle :=
    'a picture flown by the movement engine, its recorder replayed as afterimages, its speed plotted live';
  Meta.Description :=
    'Z.BulletMovementEngine step history -> Z.DrawEngine afterimages + Z.DrawEngine.Chart';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, ' px/s');
  SetLiveParamSpec(2, 'FADE', FADE_MIN, FADE_MAX, FADE_DEF, '');
  PhaseCount := 1;

  FMover := TTrailMover.Create;
  FMover.P := Vec2(0.5, 0.5);
  FMover.A := 0;

  FEngine := TBulletMovementEngine.Create;
  FEngine.OnInterface := FMover;
  FEngine.MaxStepHistoryNum := CAP_DEF;
  FEngine.OperationMode := bmmBulletMovementPath;

  FPath := TV2L.Create;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'HEADING RATE  (deg/s)';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('deg');
  { One line series against those two columns.  The registry name is 'line';
    the params are the documented series parameters, not private fields. }
  { smooth=false on purpose: a spline through 1/60 s samples overshoots on
    steep segments, and an overshoot that leaves the axis range is clipped,
    which reads as a broken curve.  The polyline is the sample sequence. }
  FSeries := FChart.AddSeries('line', 'i', 'deg',
    'smooth=false;linewidth=2.2;marker=none');
  FSeries.Name := 'heading rate';
  FChartOk := False;
  FChartError := '';

  FCap := CAP_DEF;
  FInsideAll := True;
  FSpritePx := 64;
  FHeadPx := Vec2(0, 0);
end;

destructor TTrailChartScene.Destroy;
begin
  FChart.Free;
  FPath.Free;
  FEngine.Free;
  FMover.Free;
  FSlot.Free;
  FComet.Free;
  inherited;
end;

function TTrailChartScene.AssetFile: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + ASSET_COMET;
end;

{ The comet is arithmetic: a hot core, a halo that falls off as a squared
  radius, and a six lobed modulation that reads as rays.  Painted once and
  written beside the exe, where a user may replace it with real artwork of the
  same size. }
procedure TTrailChartScene.BuildCometRaster(var R: TMRaster; const AW,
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
        { Core: white hot, radius ~0.26.  Halo: cool, decaying. }
        Core := Power(MaxF(0, 1 - Dist / 0.26), 2.4);
        Halo := Power(MaxF(0, 1 - Dist), 2.0) * 0.55;
        Ang := ArcTan2(DY, DX);
        Rays := 0.72 + 0.28 * Power(Abs(Cos(Ang * 3)), 6);
        Alpha := EnsureRange((Core + Halo * Rays) * 1.05, 0, 1);
        Ramp := EnsureRange(Core * 1.5, 0, 1);
        { Cold rim is violet, the core is warm white: the same ramp the
          afterimage ribbon uses, so tail and head read as one object. }
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (0.62 + 0.38 * Ramp))),
          ClampByte(Round(255 * (0.30 + 0.62 * Ramp))),
          ClampByte(Round(255 * (0.86 - 0.52 * Ramp))),
          ClampByte(Round(Alpha * 255)));
      end;
  R.ReadyBits;
end;

procedure TTrailChartScene.EnsureAssets;
var
  F: string;
begin
  if FLoaded then
      Exit;
  FComet := TMRaster.Create;
  FSlot := TRasterSlot.Create;
  F := AssetFile;
  if FileExists(F) then
    begin
      try
        FComet.LoadFromFile(F);
        FFromFile := FComet.Width > 2;
      except
        FFromFile := False;
      end;
    end;
  if not FFromFile then
    begin
      BuildCometRaster(FComet, COMET_TEX, COMET_TEX);
      try
        FComet.SaveToFile(F);
      except
        { A read-only directory must not stop the page from drawing. }
      end;
    end;
  FComet.ReadyBits;
  FSlot.Invalidate;
  FLoaded := True;
end;

{ The loop is built in STAGE PIXEL space, not in a normalised box.

  That choice matters: a normalised box squeezed into a 847 x 314 cell makes one
  pixel of y count more than one pixel of x, so the same engine speed reads as
  fourteen px per step along the horizontal and six along the vertical, and the
  speed chart would then describe the cell's aspect ratio instead of the motion.
  In pixel space one unit is one pixel on both axes, so the numbers on the chart
  are the numbers on the screen.

  Amplitudes are capped by the free space around the sprite, so the ghosts never
  paint over the cell border: the engine cannot clip and this page does not ask
  it to. }
procedure TTrailChartScene.BuildPath(const ABox: TDERect);
var
  I, N: Integer;
  T, CX, CY, AX, AY: Single;
begin
  FPath.Clear;
  CX := (ABox[0, 0] + ABox[1, 0]) * 0.5;
  CY := (ABox[0, 1] + ABox[1, 1]) * 0.5;
  AX := (ABox[1, 0] - ABox[0, 0]) * 0.5 - FSpritePx * 0.55 - 6;
  AY := (ABox[1, 1] - ABox[0, 1]) * 0.5 - FSpritePx * 0.55 - 6;
  AX := MaxF(AX, 8);
  AY := MaxF(AY, 8);
  { A Gerono lemniscate: wide, closed, and curved gently enough that the chord
    between two samples is a fair measure of the arc they travelled.  A path
    with cusps would make the speed chart read low at every cusp, which is a
    property of the measurement, not of the motion. }
  N := LAPS * PTS_PER_LAP;
  for I := 0 to N do
    begin
      T := I / PTS_PER_LAP * 2 * Pi;
      FPath.Add(CX + AX * Sin(T), CY + AY * Sin(2 * T));
    end;
  FPathW := ABox[1, 0] - ABox[0, 0];
  FPathH := ABox[1, 1] - ABox[0, 1];
  FPathReady := True;
end;

{ A finished path leaves the engine inactive and its history empty; starting it
  again from the first point is seamless because the loop closes exactly. }
procedure TTrailChartScene.RestartRun;
begin
  if (FPath = nil) or (FPath.Count < 3) then
      Exit;
  FMover.P := FPath[0]^;
  FEngine.Start(FPath);
  Inc(FRestarts);
end;

procedure TTrailChartScene.StepEngine(const Ctx: TDemoContext;
  const ASpeed: Single);
var
  DT: Double;
  I: Integer;
begin
  FEngine.MaxStepHistoryNum := EnsureRange(Round(Ctx.LiveParam[0]),
    CAP_MIN, CAP_MAX);
  FCap := FEngine.MaxStepHistoryNum;
  { The path is in stage pixels, so the slider is already in engine units. }
  FEngine.MoveSpeed := ASpeed;
  FEngine.RollSpeed := ROLL_DPS;

  if not FStarted then
    begin
      { Prime the recorder so the very first painted frame already carries a
        tail instead of one dot. }
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      if not FEngine.Active then
          RestartRun;
      for I := 0 to 89 do
        begin
          if not FEngine.Active then
              RestartRun;
          FEngine.Progress(STEP_DT);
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
      if not FEngine.Active then
          RestartRun;
      if not FEngine.Active then
          Break;
      FEngine.Progress(STEP_DT);
      FAcc := FAcc - STEP_DT;
      Inc(I);
    end;
end;

{ Walks the engine recorder once and derives every number the page shows.  The
  queue is walked with a guard, because a corrupted Next pointer must not hang
  the paint.  Samples are already in stage pixels: the path is built in pixel
  space on purpose, see BuildPath. }
procedure TTrailChartScene.ReadHistory(const ABox: TDERect);
var
  P: TBulletMovementStepHistory.POrderStruct;
  I, Guard: Integer;
  D, Total, Jitter, R, DX, DY: Single;
begin
  FHistoryN := 0;
  Guard := 0;
  P := FEngine.StepHistory.Current;
  while (P <> nil) and (FHistoryN < MAX_SAMPLES) and (Guard < 4096) do
    begin
      FSamples[FHistoryN] := P^.Data.Position;
      FAngles[FHistoryN] := P^.Data.Angle;
      Inc(FHistoryN);
      Inc(Guard);
      P := P^.Next;
    end;

  FSpanPx := 0;
  FStepMean := 0;
  FStepMax := 0;
  Total := 0;
  FInside := True;
  if FHistoryN = 0 then
      Exit;

  for I := 1 to FHistoryN - 1 do
    begin
      DX := FSamples[I][0] - FSamples[I - 1][0];
      DY := FSamples[I][1] - FSamples[I - 1][1];
      D := Sqrt(DX * DX + DY * DY);
      FSpeeds[I] := D * 60;
      Total := Total + D;
      if D > FStepMax then
          FStepMax := D;
    end;
  if FHistoryN > 1 then
    begin
      FStepMean := Total / (FHistoryN - 1);
      FSpeeds[0] := FSpeeds[1];
    end
  else
      FSpeeds[0] := 0;

  { The recorder keeps a heading with every sample, so the page can plot the
    signal the engine itself had to compute to follow the path: how fast that
    heading turns.  The delta is wrapped, otherwise a crossing of the +-180
    seam would read as a full turn in one step. }
  Total := 0;
  if FHistoryN > 1 then
    begin
      for I := 1 to FHistoryN - 1 do
        begin
          D := FAngles[I] - FAngles[I - 1];
          while D > 180 do
              D := D - 360;
          while D < -180 do
              D := D + 360;
          FTurn[I] := D * 60;
          Total := Total + FTurn[I];
        end;
      FTurn[0] := FTurn[1];
      FTurnMean := Total / (FHistoryN - 1);
    end
  else
    begin
      FTurn[0] := 0;
      FTurnMean := 0;
    end;

  FHeadPx := Vec2(FSamples[FHistoryN - 1][0], FSamples[FHistoryN - 1][1]);
  FSpanPx := Sqrt(Sqr(FHeadPx[0] - FSamples[0][0]) +
    Sqr(FHeadPx[1] - FSamples[0][1]));

  { Every sprite must stay inside the box: the engine cannot clip, so the
    geometry is what keeps the page tidy. }
  R := FSpritePx * 0.52;
  for I := 0 to FHistoryN - 1 do
    if (FSamples[I][0] - R < ABox[0, 0]) or (FSamples[I][0] + R > ABox[1, 0]) or
      (FSamples[I][1] - R < ABox[0, 1]) or (FSamples[I][1] + R > ABox[1, 1]) then
      begin
        FInside := False;
        Break;
      end;

  { Run accumulators for the exit report. }
  Inc(FChecks);
  if FHistoryN >= FCap then
      FSeenFull := True;
  if FSpanPx > FSeenSpan then
      FSeenSpan := FSpanPx;
  if FStepMean > 0 then
    begin
      Jitter := FStepMax / FStepMean;
      if (FHistoryN >= 8) and (Jitter > FSeenJitter) then
          FSeenJitter := Jitter;
    end;
  if (FHistoryN >= 2) and not FInside then
      FInsideAll := False;
end;
procedure TTrailChartScene.DrawStage(D: TDrawEngine; const R: TDERect;
  const AFade: Single);
var
  Box: TDERect;
  W, H: Single;
  X, Y, GX, GY, T, Sc, Al, Ang, Half, VX, VY: Single;
  I, N: Integer;
  Ghost, Hot, Ribbon: TDEColor;
  Sour, Dest: TDERect;
  Bmp: TBitmap;
  ChipW, ChipH, CX, CY: Single;
  QX, QY: Single;
  Speed: Single;
  S: string;
begin
  CellChrome(D, R, AmberColor, '01', 'TRAIL STAGE',
    'one sprite per recorded sample, oldest and faintest first');
  Box := CellBoxOf(R);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 60) or (H < 60) then
      Exit;

  { A dot grid gives the eye a fixed frame of reference: the tail must move
    against something that does not. }
  D.FillBox(Box, C(0.020, 0.030, 0.048, 1));
  GY := Box[0, 1] + 16;
  while GY < Box[1, 1] do
    begin
      GX := Box[0, 0] + 16;
      while GX < Box[1, 0] do
        begin
          D.FillBox(RectV2(GX, GY, GX + 1.6, GY + 1.6), C(0.30, 0.42, 0.58, 0.16));
          GX := GX + 26;
        end;
      GY := GY + 26;
    end;

  { The orbit itself, faint: it is where the head will be, not where it was. }
  if FPathReady and (FPath.Count > 2) then
    begin
      I := 0;
      while I + 2 < FPath.Count do
        begin
          VX := FPath[I]^[0];
          VY := FPath[I]^[1];
          D.DrawLine(Vec2(VX, VY), Vec2(FPath[I + 2]^[0], FPath[I + 2]^[1]),
            C(0.35, 0.50, 0.70, 0.10), 1);
          Inc(I, 6);
        end;
    end;

  N := FHistoryN;
  if N < 1 then
    begin
      TextCenter(D, Box, 'engine warming up', 12, MutedColor);
      Exit;
    end;

  Bmp := FSlot.BitmapOf(FComet);
  Sour := RectV2(0, 0, FComet.Width, FComet.Height);
  Ghost := C(0.45, 0.28, 0.95, 1);
  Hot := C(1.00, 0.66, 0.20, 1);
  Ribbon := C(0.62, 0.40, 1.00, 1);

  { Ribbon: segment colour follows the same ramp as the sprites. }
  if N >= 2 then
    for I := 1 to N - 1 do
      begin
        T := I / (N - 1);
        D.DrawLine(Vec2(FSamples[I - 1][0], FSamples[I - 1][1]),
          Vec2(FSamples[I][0], FSamples[I][1]),
          WithAlpha(Mix(Ribbon, Hot, T), 0.10 + 0.55 * T * T), 1.6);
      end;

  { Afterimages.  Size and alpha both ramp with age, alpha with a square so the
    tail fades fast and the head keeps a solid presence. }
  if Bmp <> nil then
    for I := 0 to N - 2 do
      begin
        T := (I + 1) / N;
        Sc := 0.22 + 0.63 * T;
        Al := EnsureRange(AFade * (0.05 + 0.60 * T * T), 0, 1);
        Half := FSpritePx * Sc * 0.5;
        X := FSamples[I][0];
        Y := FSamples[I][1];
        Dest := RectV2(X - Half, Y - Half, X + Half, Y + Half);
        D.DrawPicture(Bmp, Sour, Dest, FAngles[I], Al);
      end;

  { Head: the newest sample at full presence.  No extra halo: the sprite is
    already a glow, and a second ellipse under it only muddies the core. }
  Ang := FAngles[N - 1];
  Half := FSpritePx * 0.5;
  if Bmp <> nil then
      D.DrawPicture(Bmp, Sour, RectV2(FHeadPx[0] - Half, FHeadPx[1] - Half,
        FHeadPx[0] + Half, FHeadPx[1] + Half), Ang, EnsureRange(AFade, 0, 1));

  { The HUD chip: a small readout that rides the head.  Its echoes are drawn at
    the older sample positions, so the plate really follows the same recorded
    motion instead of a guessed offset. }
  Speed := FSpeeds[N - 1];
  S := Format('%.0f px/s', [Speed]);
  ChipW := D.GetTextSize(S, 11)[0] + 26;
  ChipH := 24;

  CX := FHeadPx[0] + Half * 0.9;
  CY := FHeadPx[1] - Half * 1.2;
  if CX + ChipW > Box[1, 0] - 6 then
      CX := FHeadPx[0] - Half * 0.9 - ChipW;
  CX := EnsureRange(CX, Box[0, 0] + 6, Box[1, 0] - 6 - ChipW);
  CY := EnsureRange(CY, Box[0, 1] + 6, Box[1, 1] - 6 - ChipH);

  { The plate is a child of the sprite, so it has to smear with it.  A plate
    copied at the older sample positions would land on top of itself (the
    spacing is 15 px, the plate is 80 px wide) and the labels would pile up;
    a thin tapering streak through the plate centres reads as the same motion
    blur without the clutter. }
  if N >= 4 then
    begin
      GX := EnsureRange(CX + (FSamples[N - 4][0] - FSamples[N - 1][0]),
        Box[0, 0] + 4, Box[1, 0] - 4 - ChipW);
      GY := EnsureRange(CY + (FSamples[N - 4][1] - FSamples[N - 1][1]),
        Box[0, 1] + 4, Box[1, 1] - 4 - ChipH);
      for I := N - 3 to N - 1 do
        begin
          T := (I - (N - 4)) / 3;
          QX := EnsureRange(CX + (FSamples[I][0] - FSamples[N - 1][0]),
            Box[0, 0] + 4, Box[1, 0] - 4 - ChipW);
          QY := EnsureRange(CY + (FSamples[I][1] - FSamples[N - 1][1]),
            Box[0, 1] + 4, Box[1, 1] - 4 - ChipH);
          D.DrawLine(Vec2(GX + ChipW * 0.5, GY + ChipH * 0.5),
            Vec2(QX + ChipW * 0.5, QY + ChipH * 0.5),
            C(1.0, 0.72, 0.32, 0.05 + 0.20 * T), 2.4);
          GX := QX;
          GY := QY;
        end;
    end;
  D.FillBox(RectV2(CX, CY, CX + ChipW, CY + ChipH), C(0.06, 0.10, 0.16, 0.86));
  D.DrawBox(RectV2(CX, CY, CX + ChipW, CY + ChipH), C(1.0, 0.72, 0.32, 0.95), 1);
  D.DrawText(S, 11, RectV2(CX + 6, CY + 4, CX + ChipW - 4, CY + ChipH - 2),
    InkColor, False);

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('history %d of %d  /  tail %.0f px  /  spacing %.1f px',
    [N, FCap, FSpanPx, FStepMean]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'alpha and size ramp with sample age; the head is drawn from the same queue',
    10, MutedColor);
end;

procedure TTrailChartScene.DrawSignal(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, N: Integer;
  Total, Mean, D0: Double;
  Clock: TStopwatch;
begin
  CellChrome(D, R, AccentColor, '02', 'TRAIL SIGNAL',
    'what the recorder had to turn, sample by sample, to trace the left panel');
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  N := FHistoryN;
  if N < 3 then
    begin
      TextCenter(D, Plot, 'collecting history', 12, MutedColor);
      TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
        'waiting for the recorder to fill', 10, InkColor);
      Exit;
    end;

  { One row per sample of the visible window.  The table is resized, not
    cleared: the series stays bound to the same two columns. }
  Total := 0;
  for I := 0 to N - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('deg', I, FTurn[I]);
    end;
  FChart.Data.RowCount := N;
  Mean := FTurnMean;

  FChart.ClearReferences;
  FChart.AddReferenceLine(Mean, cadHorizontal, 'mean');

  Clock := TStopwatch.StartNew;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := Clock.Elapsed.TotalMilliseconds;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  D0 := 0;
  if N >= 2 then
      D0 := FStepMean;
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('mean %.0f deg/s  /  step %.1f px  /  %.1f ms', [Mean, D0, FChartMs]),
    10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'the heading stored in each sample, differenced; the mean line is the window mean',
    10, MutedColor);
end;

procedure TTrailChartScene.DrawCards(D: TDrawEngine; const R: TDERect);
begin
  StatCard(D, ColumnRect(R, 0, 4, CARD_GUTTER),
    'HISTORY', Format('%d / %d', [FHistoryN, FCap]),
    'samples in the engine recorder', AccentColor);
  StatCard(D, ColumnRect(R, 1, 4, CARD_GUTTER),
    'TAIL', Format('%.0f px', [FSpanPx]),
    Format('max %.0f px, %d pts', [FSeenSpan, FHistoryN]), AmberColor);
  StatCard(D, ColumnRect(R, 2, 4, CARD_GUTTER),
    'STEP', Format('%.1f px', [FStepMean]),
    Format('max %.1f px, jitter %.2f', [FStepMax, FSeenJitter]), GreenColor);
  StatCard(D, ColumnRect(R, 3, 4, CARD_GUTTER),
    'FRAME', Format('%.1f ms', [FDrawMs]),
    Format('chart %.1f ms, %d renders', [FChartMs, FChartRenders]), PinkColor);
end;

function TTrailChartScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay, Lay2: TPageLayout;
  Ok: Boolean;
  Box, Box2: TDERect;
begin
  Ok := True;
  ALog.Add(Format('trail:engine cap=%d seen_max=%d full=%s restarts=%d checks=%d',
    [FCap, FHistoryN, BoolToStr(FSeenFull, True), FRestarts, FChecks]));
  if FHistoryN >= 4 then
  ALog.Add(Format('trail:span px=%.1f seen_max=%.1f', [FSpanPx, FSeenSpan]));
  ALog.Add(Format('trail:step mean=%.2f max=%.2f jitter=%.2f',
    [FStepMean, FStepMax, FSeenJitter]));
  ALog.Add(Format('trail:inside all=%s last=%s',
    [BoolToStr(FInsideAll, True), BoolToStr(FInside, True)]));
  ALog.Add('chart:rows=' + IntToStr(FChart.Data.RowCount) + ' series=' + IntToStr(FChart.SeriesCount));
  ALog.Add('chart:diag=' + StringReplace(FChart.LastDiagnostics, sLineBreak, ' | ', [rfReplaceAll]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));

  Lay := LayoutOf(1600, 900);
  Box := CellBoxOf(Lay.StageCell);
  Lay2 := LayoutOf(1280, 720);
  Box2 := CellBoxOf(Lay2.SignalCell);
  ALog.Add(Format('layout 1600x900 stage=%.0fx%.0f signal=%.0fx%.0f', [
    Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1]]));
  ALog.Add(Format('layout 1280x720 signal=%.0fx%.0f cards=%.0f',
    [Box2[1, 0] - Box2[0, 0], Box2[1, 1] - Box2[0, 1],
    Lay2.CardRow[1, 1] - Lay2.CardRow[0, 1]]));

  { Geometry: the two cells must not overlap, and both inner boxes must have
    room for their content at the smallest supported page. }
  if Lay.StageCell[1, 0] + 1 > Lay.SignalCell[0, 0] then
    begin
      ALog.Add('trail:fail cells overlap at 1600x900');
      Ok := False;
    end;
  if (Box[1, 0] - Box[0, 0] < 300) or (Box[1, 1] - Box[0, 1] < 150) then
    begin
      ALog.Add('trail:fail stage box too small at 1600x900');
      Ok := False;
    end;
  if (Box2[1, 0] - Box2[0, 0] < 240) or (Box2[1, 1] - Box2[0, 1] < 80) then
    begin
      ALog.Add('trail:fail chart box too small at 1280x720');
      Ok := False;
    end;

  { Motion: the recorder must have filled at least once, and the spacing must
    stay near-uniform, which is what a real 1/60 s cadence gives.  A restart
    seam inside the window shows up as a jitter spike; the bound catches it. }
  if not FSeenFull then
    begin
      ALog.Add('trail:fail recorder never filled to the cap');
      Ok := False;
    end;
  if FSeenSpan < 8 then
    begin
      ALog.Add('trail:fail tail never separated from the head');
      Ok := False;
    end;
  if FSeenJitter >= 3.0 then
    begin
      ALog.Add(Format('trail:fail sample jitter %.2f', [FSeenJitter]));
      Ok := False;
    end;
  if not FInsideAll then
    begin
      ALog.Add('trail:fail a sample left the stage box');
      Ok := False;
    end;
  if (not FChartOk) or (FChartError <> '') then
    begin
      ALog.Add('trail:fail chart did not render');
      Ok := False;
    end;
  if (not FLoaded) or (not FFromFile) then
    ALog.Add(Format('trail:asset comet=%s from_file=%s',
      [BoolToStr(FLoaded, True), BoolToStr(FFromFile, True)]));

  if Ok then
      ALog.Add('trail:state=ok')
  else
      ALog.Add('trail:state=fail');
  Result := Ok;
end;

procedure TTrailChartScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  W, H, Fade, Speed: Single;
  Clock: TStopwatch;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Sprite size follows the stage, so the tail keeps its proportion at any
    window size.  The amplitude then follows the sprite: that is the whole
    no-clip strategy of this series. }
  FSpritePx := EnsureRange(MinF(W, H) * 0.13, 26, 52);

  { The path is in pixels, so any resize that changes the stage box has to
    rebuild it; the amplitudes are re-derived from the free space. }
  if (not FPathReady) or (Abs(W - FPathW) > 0.5) or (Abs(H - FPathH) > 0.5) then
    begin
      BuildPath(Box);
      RestartRun;
    end;

  Speed := Ctx.LiveParam[1];
  Fade := Ctx.LiveParam[2];

  Clock := TStopwatch.StartNew;
  StepEngine(Ctx, Speed);
  ReadHistory(Box);

  DrawHeader(D, Ctx, '291 TRAIL', 'TRAIL & SIGNAL',
    'a motion recorder replayed as afterimages, and the same samples plotted live',
    'Z.BULLETMOVEMENTENGINE  /  Z.DRAWENGINE.CHART', 'HISTORY -> AFTERIMAGE');

  DrawStage(D, Lay.StageCell, Fade);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := Clock.Elapsed.TotalMilliseconds;
  DrawFooter(D, Ctx,
    'the tail is the engine step history, not an animation curve; the chart differences the heading carried by those same samples',
    Format('%.1f ms  /  %d SAMPLES  /  %.0f px/s', [FDrawMs, FHistoryN, Speed]));
end;

procedure TTrailChartScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

{ ------------------------------- the window -------------------------------- }

procedure T_291_TrailChartLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TTrailChartScene.Create;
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

procedure T_291_TrailChartLabForm.FormShow(Sender: TObject);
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

procedure T_291_TrailChartLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_291_TrailChartLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_291_TrailChartLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_291_TrailChartLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_291_TrailChartLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_291_TrailChartLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_291_TrailChartLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_291_TrailChartLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_291_TrailChartLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_291_TrailChartLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_291_TrailChartLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_291_TrailChartLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

end.
