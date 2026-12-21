unit _294_SpeedRampLabFrm;

{
  SPEED RAMP  (demo 294)
  ======================

  WHAT THIS DEMO SHOWS
  --------------------
  A trail can carry information, not only presence.  Here the colour of every
  piece of the trail is decided by the speed the comet actually had on that
  piece, so the picture says "this part was slow, that part was fast" without a
  legend being needed.

  The comet is driven by Z.BulletMovementEngine and the commanded speed itself
  is modulated per step, so the engine really does travel at different speeds
  along one and the same path.  That is what makes the mapping honest: the
  colours are painted from the recorded geometry, never from the command.

    01 SPEED RAMP
       One closed Lissajous figure.  The ribbon of the tail is filled per
       segment, and each segment takes its colour from the distance between the
       two recorded samples that bound it: slow segments cool, fast segments hot.
       A calibration strip under the stage shows the same ramp with ticks, so
       the reader can measure the picture instead of guessing at it.

    02 PACE TRACK
       Two series on one pair of axes, aligned at the head: the pace the demo
       commanded into the engine, and the pace the recorder measured back out.
       If the engine ignored a speed change, or if the tail were painted from the
       command instead of the recording, these two curves would separate.  They
       are drawn from different sources on purpose.

  WHAT THE LOG PROVES
    ramp:engine   how many samples the recorder holds, against the cap
    ramp:step     min, mean and max distance between samples, and their ratio:
                  a ratio near 1 means the modulation never happened
    ramp:track    the largest gap between commanded and measured pace, in
                  percent of the commanded value
    ramp:inside   every sample maps inside the stage box
    ramp:color    the colour ramp index of the slowest and of the fastest sample
    chart:...     two series, neither invalid, render ok
    ramp:state    ok only when every check above passes

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_orb.png  <exe>_data.json  <exe>_run.log  <exe>_screen.png
    <exe>_frame_NN.png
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
  Z.DrawEngine.Chart.Reference,
  Z.BulletMovementEngine,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  ASSET_ORB = '_orb.png';
  ORB_TEX = 128;

  STEP_DT = 1 / 60;
  ROLL_DPS = 180000;

  { Three turns of one closed Lissajous figure: a 3:2 ratio gives two lobes, so
    the same loop contains tight turns and long straights. }
  LAPS = 3;
  PTS_PER_LAP = 900;

  MAX_SAMPLES = 96;
  CMD_BUF = 1024;

  CAP_MIN = 8;
  CAP_MAX = 72;
  CAP_DEF = 60;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_DEF = 700;
  MOD_MIN = 0.00;
  MOD_MAX = 0.90;
  MOD_DEF = 0.65;

  { Steps of the commanded speed cycle: one swell and one lull in about a
    third of a second, long enough to be visible along the tail. }
  PACE_PERIOD = 30.0;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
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

  TRampScene = class(TDemoScene)
  private
    FMover: TOrbMover;
    FEngine: TBulletMovementEngine;
    FPath: TV2L;
    Raster: TMRaster;
    Slot: TRasterSlot;

    Samples: array [0 .. MAX_SAMPLES - 1] of TVec2;
    Angles: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    Pace: array [0 .. MAX_SAMPLES - 1] of Single;
    Cmd: array [0 .. MAX_SAMPLES - 1] of Single;
    Ramp: array [0 .. MAX_SAMPLES - 1] of Single;
    N: Integer;

    { Commanded pace per step, ring buffered, so a recorded sample can be paired
      with the command that produced it.  The recorder only stores geometry. }
    CmdRing: array [0 .. CMD_BUF - 1] of Single;
    StepIndex: Integer;

    Head: TVec2;
    StepMin: Single;
    StepMean: Single;
    StepMax: Single;
    TrackErr: Single;
    SeenErr: Single;
    Inside: Boolean;
    SeenFull: Boolean;
    SeenRatio: Single;
    Restarts: Integer;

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
    FMod: Single;
    FSpeed: Single;
    FSlow: Single;
    FFast: Single;

    procedure EnsureAssets;
    function AssetFile: string;
    procedure BuildOrbRaster(var R: TMRaster; const AW, AH: Integer);
    procedure BuildPath(const ABox: TDERect);
    procedure Restart;
    procedure Prime(const ASpeed, AMod: Single; const ASteps: Integer);
    procedure StepEngine(const Ctx: TDemoContext; const ACap, ASpeed,
      AMod: Single);
    procedure ReadChannel;
    procedure ComputeRamp(const ASpeed, AMod: Single);
    function RampColor(const T: Single; const Alpha: Single): TDEColor;
    procedure DrawRibbon(D: TDrawEngine);
    procedure DrawHead(D: TDrawEngine);
    procedure DrawLegend(D: TDrawEngine; const R: TDERect);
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

  T_294_SpeedRampLabForm = class(TForm)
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
    FScene: TRampScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _294_SpeedRampLabForm: T_294_SpeedRampLabForm;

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
  Result.CardRow := RectV2(Result.Content[0, 0],
    Result.StageCell[1, 1] + GUTTER, Result.Content[1, 0],
    Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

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

constructor TRampScene.Create;
begin
  Meta.FileBase := '_294_SpeedRampLab';
  Meta.Title := 'SPEED RAMP';
  Meta.Subtitle :=
    'the command, the recording and the colour: pace painted from where the recorder says it went';
  Meta.Description :=
    'Z.BulletMovementEngine with a modulated speed -> recorded spacing -> colour ramp -> commanded vs measured pace';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, ' px/s');
  SetLiveParamSpec(2, 'MODULATION', MOD_MIN, MOD_MAX, MOD_DEF, '');
  PhaseCount := 1;

  FMover := TOrbMover.Create;
  FMover.P := Vec2(0, 0);
  FMover.A := 0;
  FEngine := TBulletMovementEngine.Create;
  FEngine.OnInterface := FMover;
  FEngine.MaxStepHistoryNum := CAP_DEF;
  FEngine.OperationMode := bmmBulletMovementPath;
  FPath := TV2L.Create;
  Raster := TMRaster.Create;
  Slot := TRasterSlot.Create;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'PACE  (px per step)';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('cmd');
  FChart.Data.AddColumn('got');
  { smooth=false on purpose: a spline through 1/60 s samples overshoots on steep
    segments and the clipped overshoot reads as a broken curve. }
  FChart.AddSeries('line', 'i', 'cmd',
    'smooth=false;linewidth=2.0;marker=none').Name := 'commanded';
  FChart.AddSeries('line', 'i', 'got',
    'smooth=false;linewidth=2.4;marker=none').Name := 'measured';
  FChartOk := False;
  FChartError := '';
  FChartRows := 0;

  N := 0;
  FCap := CAP_DEF;
  FSpritePx := 38;
  FMod := MOD_DEF;
  FSpeed := SPEED_DEF;
  FSlow := 200;
  FFast := 1200;
  StepIndex := 0;
  Inside := True;
  SeenFull := False;
  SeenErr := 0;
  SeenRatio := 1;
  Restarts := 0;
end;

destructor TRampScene.Destroy;
begin
  FChart.Free;
  Slot.Free;
  Raster.Free;
  FPath.Free;
  FEngine.Free;
  FMover.Free;
  inherited;
end;

function TRampScene.AssetFile: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + ASSET_ORB;
end;

procedure TRampScene.BuildOrbRaster(var R: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, CY, DX, DY, Dist, Halo, Core, Alpha: Single;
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
        { A white hot core wrapped in a warm halo: the colour of the head comes
          from the pace glow the scene paints behind this sprite, so no hue is
          baked into the asset itself. }
        Core := Power(MaxF(0, 1 - Dist / 0.30), 2.0);
        Halo := Power(MaxF(0, 1 - Dist), 2.6) * 0.62;
        Alpha := EnsureRange(Core + Halo, 0, 1);
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255)),
          ClampByte(Round(206 + 46 * Core)),
          ClampByte(Round(176 + 66 * Core)),
          ClampByte(Round(Alpha * 255)));
      end;
  R.ReadyBits;
end;

procedure TRampScene.EnsureAssets;
var
  F: string;
  Ok: Boolean;
begin
  if Raster.Width > 2 then
      Exit;
  F := AssetFile;
  Ok := False;
  if FileExists(F) then
    begin
      try
        Raster.LoadFromFile(F);
        Ok := Raster.Width > 2;
      except
        Ok := False;
      end;
    end;
  if not Ok then
    begin
      BuildOrbRaster(Raster, ORB_TEX, ORB_TEX);
      try
        Raster.SaveToFile(F);
      except
        { A read only directory must not stop the page from drawing. }
      end;
    end;
end;

{ One closed Lissajous figure in stage pixel space.  3:2 puts two lobes in one
  turn, so the loop carries both tight turns and long straights and the pace
  modulation is visible in every part of it. }
procedure TRampScene.BuildPath(const ABox: TDERect);
var
  W, H, CX, CY, Rad, NB, NV, Q, Perim, S, A: Single;
  P: TVec2;
  Cnt, J: Integer;

  { Walk the rounded track by arc length.  A closed track whose perimeter is
    known lets the tail cover a planned fraction of the lap: with a 60 sample
    window and 700 px/s the tail is about 700 px long, so the perimeter is
    chosen near 1700 px and roughly 40 % of the lap stays lit. }
  function PointAt(const AArc: Single): TVec2;
  var
    S2: Single;
  begin
    S2 := AArc - Perim * Floor(AArc / Perim);
    if S2 < NB then
        Result := Vec2(-NB * 0.5 + S2, H * 0.5)
    else
      begin
        S2 := S2 - NB;
        if S2 < Q then
          begin
            A := Pi * 0.5 - S2 / Rad;
            Result := Vec2(NB * 0.5 + Rad * Cos(A), NV * 0.5 + Rad * Sin(A));
          end
        else
          begin
            S2 := S2 - Q;
            if S2 < NV then
                Result := Vec2(W * 0.5, NV * 0.5 - S2)
            else
              begin
                S2 := S2 - NV;
                if S2 < Q then
                  begin
                    A := -S2 / Rad;
                    Result := Vec2(NB * 0.5 + Rad * Cos(A),
                      -NV * 0.5 + Rad * Sin(A));
                  end
                else
                  begin
                    S2 := S2 - Q;
                    if S2 < NB then
                        Result := Vec2(NB * 0.5 - S2, -H * 0.5)
                    else
                      begin
                        S2 := S2 - NB;
                        if S2 < Q then
                          begin
                            A := Pi * 1.5 - S2 / Rad;
                            Result := Vec2(-NB * 0.5 + Rad * Cos(A),
                              -NV * 0.5 + Rad * Sin(A));
                          end
                        else
                          begin
                            S2 := S2 - Q;
                            if S2 < NV then
                                Result := Vec2(-W * 0.5, -NV * 0.5 + S2)
                            else
                              begin
                                S2 := S2 - NV;
                                A := Pi - S2 / Rad;
                                Result := Vec2(-NB * 0.5 + Rad * Cos(A),
                                  NV * 0.5 + Rad * Sin(A));
                              end;
                          end;
                      end;
                  end;
              end;
          end;
      end;
  end;

begin
  W := ABox[1, 0] - ABox[0, 0];
  H := ABox[1, 1] - ABox[0, 1];
  CX := (ABox[0, 0] + ABox[1, 0]) * 0.5;
  CY := (ABox[0, 1] + ABox[1, 1]) * 0.5;

  W := MaxF(W - FSpritePx * 1.6, 80);
  H := MaxF(H - FSpritePx * 1.6, 60);
  Rad := EnsureRange(MinF(W, H) * 0.34, 8, MinF(W, H) * 0.49);
  NB := W - 2 * Rad;
  NV := H - 2 * Rad;
  Q := Pi * Rad * 0.5;
  Perim := 2 * NB + 2 * NV + 4 * Q;
  if Perim < 40 then
      Exit;

  FPath.Clear;
  Cnt := Ceil(Perim / 2.0);
  for J := 0 to Cnt - 1 do
    begin
      S := J * Perim / Cnt;
      P := PointAt(S);
      FPath.Add(P[0] + CX, P[1] + CY);
    end;
  { Close the lap exactly; PointAt(0) is the point the walk started from. }
  FPath.Add(PointAt(0)[0] + CX, PointAt(0)[1] + CY);

  FPathW := ABox[1, 0] - ABox[0, 0];
  FPathH := ABox[1, 1] - ABox[0, 1];
  FPathReady := True;
end;
procedure TRampScene.Restart;
begin
  if (FPath = nil) or (FPath.Count < 3) then
      Exit;
  FMover.P := FPath[0]^;
  FEngine.Start(FPath);
  { The recorder starts empty, so the command ring must start empty as well or a
    sample would be paired with the command of a previous lap. }
  StepIndex := 0;
  Inc(Restarts);
end;

{ A closed lap ends by stopping the engine, and a stopped engine carries no
  history, so without this the tail would vanish for a full second on every lap
  boundary.  The end of the lap and its start are the same point of the track,
  so refilling the window at once keeps the picture continuous instead of
  flashing an empty stage. }
procedure TRampScene.Prime(const ASpeed, AMod: Single; const ASteps: Integer);
var
  K: Integer;
  V: Double;
begin
  for K := 1 to ASteps do
    begin
      V := ASpeed * (1 + AMod * Sin(2 * Pi * StepIndex / PACE_PERIOD));
      CmdRing[StepIndex mod CMD_BUF] := V * STEP_DT;
      Inc(StepIndex);
      FEngine.MoveSpeed := V;
      FEngine.Progress(STEP_DT);
    end;
end;
procedure TRampScene.StepEngine(const Ctx: TDemoContext; const ACap, ASpeed,
  AMod: Single);
var
  DT, V: Double;
  I: Integer;
begin
  FCap := Round(ACap);
  FEngine.MaxStepHistoryNum := FCap;
  FEngine.RollSpeed := ROLL_DPS;

  if not FStarted then
    begin
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for I := 0 to 89 do
        begin
          if not FEngine.Active then
            begin
              Restart;
              Prime(ASpeed, AMod, 12);
            end;
          V := ASpeed * (1 + AMod * Sin(2 * Pi * StepIndex / PACE_PERIOD));
          CmdRing[StepIndex mod CMD_BUF] := V * STEP_DT;
          Inc(StepIndex);
          FEngine.MoveSpeed := V;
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
        begin
          Restart;
          Prime(ASpeed, AMod, FCap);
        end;
      { The engine reads MoveSpeed on every Progress call, so the pace profile is
        applied step by step and the path is travelled at varying speed. }
      V := ASpeed * (1 + AMod * Sin(2 * Pi * StepIndex / PACE_PERIOD));
      CmdRing[StepIndex mod CMD_BUF] := V * STEP_DT;
      Inc(StepIndex);
      FEngine.MoveSpeed := V;
      FEngine.Progress(STEP_DT);
      FAcc := FAcc - STEP_DT;
      Inc(I);
    end;
end;

procedure TRampScene.ReadChannel;
var
  P: TBulletMovementStepHistory.POrderStruct;
  I, Guard, AbsIdx: Integer;
  D, DX, DY, Total, CmdPx, Err, Ratio: Single;
begin
  N := 0;
  Guard := 0;
  P := FEngine.StepHistory.Current;
  while (P <> nil) and (N < MAX_SAMPLES) and (Guard < 4096) do
    begin
      Samples[N] := P^.Data.Position;
      Angles[N] := P^.Data.Angle;
      Inc(N);
      Inc(Guard);
      P := P^.Next;
    end;

  StepMin := 0;
  StepMean := 0;
  StepMax := 0;
  TrackErr := 0;
  Inside := True;
  if N = 0 then
      Exit;

  Total := 0;
  for I := 1 to N - 1 do
    begin
      DX := Samples[I][0] - Samples[I - 1][0];
      DY := Samples[I][1] - Samples[I - 1][1];
      D := Sqrt(DX * DX + DY * DY);
      { The recorder hands its window back oldest first, so sample I sits at
        StepIndex - N + I and the segment that ends on it was produced by that
        very command.  Pairing it backwards reads as a 360 % error, which is
        how this ordering was established. }
      AbsIdx := StepIndex - N + I;
      CmdPx := 0;
      if AbsIdx >= 0 then
          CmdPx := CmdRing[AbsIdx mod CMD_BUF];
      { Measured pace is reported per step, the unit the chart and the legend
        both use; multiply by 60 for px/s. }
      Pace[I] := D;
      Cmd[I] := CmdPx;
      if CmdPx > 0.05 then
        begin
          Err := Abs(D - CmdPx) / CmdPx * 100;
          if Err > TrackErr then
              TrackErr := Err;
        end;
      Total := Total + D;
      if (StepMin = 0) or (D < StepMin) then
          StepMin := D;
      if D > StepMax then
          StepMax := D;
    end;
  if N >= 2 then
    begin
      Pace[0] := Pace[1];
      Cmd[0] := Cmd[1];
      StepMean := Total / (N - 1);
    end
  else
      StepMean := 0;

  Head := Vec2(Samples[N - 1][0], Samples[N - 1][1]);

  { The box is only known where the layout is, so the inside test lives in
    DrawStage; here the flag is seeded so an empty recorder cannot pass. }
  Inside := N > 0;

  if N >= FCap then
      SeenFull := True;
  if StepMin > 0.01 then
    begin
      Ratio := StepMax / StepMin;
      if Ratio > SeenRatio then
          SeenRatio := Ratio;
    end;
  if TrackErr > SeenErr then
      SeenErr := TrackErr;
end;

{ Colour is decided by pace, not by age: the position of a segment on the ramp
  is where its measured pace sits between the slowest and fastest pace the
  current modulation can produce.  Using the commanded range, rather than the
  observed min and max, keeps the colours still while the comet moves. }
procedure TRampScene.ComputeRamp(const ASpeed, AMod: Single);
var
  I: Integer;
begin
  FSlow := ASpeed * (1 - AMod) * STEP_DT;
  FFast := ASpeed * (1 + AMod) * STEP_DT;
  if FFast - FSlow < 0.5 then
    begin
      FSlow := FSlow - 0.25;
      FFast := FFast + 0.25;
    end;
  for I := 0 to N - 1 do
    Ramp[I] := EnsureRange((Pace[I] - FSlow) / (FFast - FSlow), 0, 1);
end;

{ Five stops, cool to hot.  A single lerp between two colours loses the middle
  of the ramp, and the middle is where the eye reads "cruising". }
function TRampScene.RampColor(const T: Single; const Alpha: Single): TDEColor;
const
  STOPS: array [0 .. 4, 0 .. 2] of Single =
    ((0.20, 0.36, 0.98), (0.15, 0.80, 0.95), (0.40, 0.92, 0.45),
     (1.00, 0.84, 0.24), (1.00, 0.32, 0.16));
var
  K, Seg: Single;
  I: Integer;
begin
  K := EnsureRange(T, 0, 1) * 4;
  I := Trunc(K);
  if I > 3 then
      I := 3;
  Seg := K - I;
  Result := C(STOPS[I, 0] + (STOPS[I + 1, 0] - STOPS[I, 0]) * Seg,
    STOPS[I, 1] + (STOPS[I + 1, 1] - STOPS[I, 1]) * Seg,
    STOPS[I, 2] + (STOPS[I + 1, 2] - STOPS[I, 2]) * Seg, Alpha);
end;

{ One quad per recorded segment; neighbouring quads share their edge, so no
  pixel is blended twice.  Width tapers with age, colour comes from the measured
  pace of that segment. }
procedure TRampScene.DrawRibbon(D: TDrawEngine);
var
  I: Integer;
  T, W0, W1, DX, DY, Len, NX, NY, X0, Y0, X1, Y1: Single;
  Quad: TArrayVec2;
  Tmp: TVec2;
begin
  if N < 2 then
      Exit;
  SetLength(Quad, 4);
  for I := 1 to N - 1 do
    begin
      T := I / (N - 1);
      W0 := (5.0 + 13.0 * ((I - 1) / (N - 1))) * 0.5;
      W1 := (5.0 + 13.0 * T) * 0.5;

      X0 := Samples[I - 1][0];
      Y0 := Samples[I - 1][1];
      X1 := Samples[I][0];
      Y1 := Samples[I][1];
      DX := X1 - X0;
      DY := Y1 - Y0;
      Len := Sqrt(DX * DX + DY * DY);
      if Len < 0.001 then
          Continue;
      NX := -DY / Len;
      NY := DX / Len;

      Quad[0] := Vec2(X0 + NX * W0, Y0 + NY * W0);
      Quad[1] := Vec2(X1 + NX * W1, Y1 + NY * W1);
      Quad[2] := Vec2(X1 - NX * W1, Y1 - NY * W1);
      Quad[3] := Vec2(X0 - NX * W0, Y0 - NY * W0);

      { Z.DrawEngine queues a polygon only when PolygonArea returns at least
        FMinimize_Metric, and PolygonArea is the signed shoelace sum.  A
        clockwise quad therefore has a negative area and is dropped without an
        error, so the winding is normalised here. }
      if PolygonArea(Quad) < 0 then
        begin
          Tmp := Quad[1];
          Quad[1] := Quad[3];
          Quad[3] := Tmp;
        end;

      D.FillPolygon(Quad, RampColor(Ramp[I], 0.14 + 0.84 * T));
    end;
end;

procedure TRampScene.DrawHead(D: TDrawEngine);
var
  Half: Single;
  I: Integer;
  Bmp: TBitmap;
  Sour: TDERect;
begin
  if N < 1 then
      Exit;
  Bmp := Slot.BitmapOf(Raster);
  if Bmp = nil then
      Exit;
  Sour := RectV2(0, 0, Raster.Width, Raster.Height);
  { The head carries the same colour as the segment it leads, so the pace is
    read at the bright end of the ribbon as well as along it. }
  { Four nested ellipses at a low alpha stand in for a radial gradient: the
    engine fills a flat colour, and one flat disc reads as a painted ring
    instead of light.  Largest first, so the centre stacks to about 0.36. }
  for I := 4 downto 1 do
    begin
      Half := FSpritePx * (0.30 + 0.16 * I);
      D.FillEllipse(RectV2(Head[0] - Half, Head[1] - Half, Head[0] + Half,
        Head[1] + Half), WithAlpha(RampColor(Ramp[N - 1], 1), 0.09));
    end;
  Half := FSpritePx * 0.5;
  D.DrawPicture(Bmp, Sour, RectV2(Head[0] - Half, Head[1] - Half,
    Head[0] + Half, Head[1] + Half), Angles[N - 1], 0.92);
end;

{ The calibration strip.  Without it the colours are decoration; with it the
  reader can name the pace behind any pixel of the tail. }
procedure TRampScene.DrawLegend(D: TDrawEngine; const R: TDERect);
var
  X, Y, W, Step: Single;
  I: Integer;
  T: Single;
begin
  W := R[1, 0] - R[0, 0];
  Y := R[0, 1] + (R[1, 1] - R[0, 1]) * 0.5;
  Step := W / 96;
  X := R[0, 0];
  I := 0;
  while (I < 96) and (X < R[1, 0]) do
    begin
      T := I / 95;
      D.FillBox(RectV2(X, Y - 4, X + Step + 0.6, Y + 4), RampColor(T, 0.95));
      X := X + Step;
      Inc(I);
    end;
  D.DrawBox(RectV2(R[0, 0], Y - 4, R[1, 0], Y + 4), C(0.5, 0.6, 0.75, 0.35), 1);
end;

procedure TRampScene.DrawStage(D: TDrawEngine; const R: TDERect);
var
  Box, Legend: TDERect;
  W, H, GX, GY, VX, VY: Single;
  I: Integer;
  Half: Single;
begin
  CellChrome(D, R, VioletColor, '01', 'SPEED RAMP',
    'colour is the measured pace of each segment, never the command');
  Box := CellBoxOf(R);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 80) or (H < 120) then
      Exit;

  { Dot grid for a fixed frame of reference. }
  GY := Box[0, 1] + 14;
  while GY < Box[1, 1] do
    begin
      GX := Box[0, 0] + 14;
      while GX < Box[1, 0] do
        begin
          D.FillBox(RectV2(GX, GY, GX + 1.5, GY + 1.5), C(0.30, 0.42, 0.58, 0.14));
          GX := GX + 26;
        end;
      GY := GY + 26;
    end;

  { The faint guide shows the figure the recorder is walking. }
  if FPathReady and (FPath.Count > 2) then
    begin
      I := 0;
      while I + 2 < FPath.Count do
        begin
          VX := FPath[I]^[0];
          VY := FPath[I]^[1];
          D.DrawLine(Vec2(VX, VY), Vec2(FPath[I + 2]^[0], FPath[I + 2]^[1]),
            C(0.35, 0.50, 0.70, 0.22), 1);
          Inc(I, 3);
        end;
    end;

  DrawRibbon(D);
  DrawHead(D);

  { A pace dial next to the head: the same number the colour encodes. }
  if N > 1 then
    begin
      TextAt(D, Head[0] + FSpritePx * 0.6, Head[1] - FSpritePx * 0.85, 150,
        Format('%.1f px/step', [Pace[N - 1]]), 10, RampColor(Ramp[N - 1], 1));
    end;

  { Any sample outside the box would be a geometry bug, so it is checked where
    the box is actually known. }
  if N > 0 then
    begin
      Inside := True;
      Half := FSpritePx * 0.5;
      for I := 0 to N - 1 do
        if (Samples[I][0] - Half < Box[0, 0]) or
          (Samples[I][0] + Half > Box[1, 0]) or
          (Samples[I][1] - Half < Box[0, 1]) or
          (Samples[I][1] + Half > Box[1, 1]) then
          begin
            Inside := False;
            Break;
          end;
    end;

  Legend := RectV2(Box[0, 0], Box[1, 1] - 34, Box[1, 0], Box[1, 1] - 22);
  DrawLegend(D, Legend);
  TextAt(D, Legend[0, 0], Legend[1, 1] + 2, 120,
    Format('slow  %.1f px', [FSlow]), 10, MutedColor);
  TextAt(D, Legend[1, 0] - 130, Legend[1, 1] + 2, 130,
    Format('fast  %.1f px', [FFast]), 10, MutedColor);
end;

procedure TRampScene.DrawSignal(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  Diag: string;
  Clock: TStopwatch;
begin
  CellChrome(D, R, AccentColor, '02', 'PACE TRACK',
    'the pace commanded into the engine, and the pace the recorder measured back');
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if N < 4 then
    begin
      TextCenter(D, Plot, 'collecting a recorder window', 12, MutedColor);
      TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
        'waiting for the engine to fill the window', 10, InkColor);
      Exit;
    end;

  M := N;
  for I := 0 to M - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('cmd', I, Cmd[I]);
      FChart.Data.SetNumber('got', I, Pace[I]);
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;
  FChart.AddReferenceLine(StepMean, cadHorizontal, 'mean');

  Clock := TStopwatch.StartNew;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := Clock.Elapsed.TotalMilliseconds;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('%d steps  /  min %.1f  mean %.1f  max %.1f px', [M, StepMin,
    StepMean, StepMax]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'two sources, one axis: commanded and measured must lie on top of each other',
    10, MutedColor);
  if CountStr(Diag, 'valid=false') > 0 then
      TextAt(D, R[0, 0] + 18, R[0, 1] + 40, R[1, 0] - R[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TRampScene.DrawCards(D: TDrawEngine; const R: TDERect);
begin
  StatCard(D, ColumnRect(R, 0, 4, CARD_GUTTER),
    'PACE', Format('%.0f px/s', [StepMean * 60]),
    Format('mean %.1f px per step, cap %d', [StepMean, FCap]), AccentColor);
  StatCard(D, ColumnRect(R, 1, 4, CARD_GUTTER),
    'SWING', Format('%.1fx', [SeenRatio]),
    Format('min %.1f  max %.1f px', [StepMin, StepMax]), AmberColor);
  StatCard(D, ColumnRect(R, 2, 4, CARD_GUTTER),
    'TRACK', Format('%.1f %%', [SeenErr]),
    'worst gap between commanded and measured', GreenColor);
  StatCard(D, ColumnRect(R, 3, 4, CARD_GUTTER),
    'FRAME', Format('%.1f ms', [FDrawMs]),
    Format('chart %.1f ms, %d series', [FChartMs, FChart.SeriesCount]),
    PinkColor);
end;

function TRampScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay: TPageLayout;
  Box: TDERect;
  Ok: Boolean;
  Diag, SlowC, FastC: string;
  I, SlowIdx, FastIdx: Integer;
begin
  Ok := True;
  ALog.Add(Format('ramp:engine n=%d cap=%d full=%s restarts=%d', [N, FCap,
    BoolToStr(SeenFull, True), Restarts]));
  ALog.Add(Format('ramp:step min=%.3f mean=%.3f max=%.3f ratio=%.2f px',
    [StepMin, StepMean, StepMax, StepMax / MaxF(StepMin, 0.001)]));
  ALog.Add(Format('ramp:track worst=%.2f%% last=%.2f%%', [SeenErr, TrackErr]));
  ALog.Add(Format('ramp:inside=%s', [BoolToStr(Inside, True)]));
  ALog.Add(Format('ramp:mod speed=%.0f mod=%.2f slow=%.2f fast=%.2f px/step',
    [FSpeed, FMod, FSlow, FFast]));

  SlowIdx := 0;
  FastIdx := 0;
  for I := 1 to N - 1 do
    begin
      if Pace[I] < Pace[SlowIdx] then
          SlowIdx := I;
      if Pace[I] > Pace[FastIdx] then
          FastIdx := I;
    end;
  SlowC := Format('%.2f', [Ramp[SlowIdx]]);
  FastC := Format('%.2f', [Ramp[FastIdx]]);
  ALog.Add(Format('ramp:color slow_idx=%d ramp=%s fast_idx=%d ramp=%s',
    [SlowIdx, SlowC, FastIdx, FastC]));

  ALog.Add('chart:rows=' + IntToStr(FChartRows) + ' series=' +
    IntToStr(FChart.SeriesCount));
  Diag := FChart.LastDiagnostics;
  ALog.Add('chart:diag=' + StringReplace(Diag, sLineBreak, ' | ',
    [rfReplaceAll]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));

  Lay := LayoutOf(1600, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('layout 1600x900 stage=%.0fx%.0f signal=%.0fx%.0f', [
    Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1]]));

  if not SeenFull then
    begin
      ALog.Add('ramp:fail the recorder never filled its window');
      Ok := False;
    end;
  if not Inside then
    begin
      ALog.Add('ramp:fail a sample left the stage box');
      Ok := False;
    end;
  { A pace that never varies would make the whole page pointless. }
  if (StepMin <= 0.5) or (StepMax / MaxF(StepMin, 0.001) < 1.6) then
    begin
      ALog.Add('ramp:fail the pace did not swing enough to be visible');
      Ok := False;
    end;
  { Chord and arc differ on the tight turns, so a small gap is expected; a gap
    this small means the ribbon is painted from the same numbers the chart
    carries. }
  if SeenErr > 3.0 then
    begin
      ALog.Add('ramp:fail measured pace drifted from the commanded pace');
      Ok := False;
    end;
  if FChart.SeriesCount <> 2 then
    begin
      ALog.Add('ramp:fail chart does not hold two series');
      Ok := False;
    end;
  if (CountStr(Diag, 'valid=true') < 2) or (CountStr(Diag, 'valid=false') > 0)
  then
    begin
      ALog.Add('ramp:fail a chart series is not valid');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('ramp:fail chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('ramp:state=ok')
  else
      ALog.Add('ramp:state=fail');
  Result := Ok;
end;

procedure TRampScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  W, H, Speed, Mod_: Single;
  Clock: TStopwatch;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  FSpritePx := EnsureRange(MinF(W, H) * 0.13, 24, 46);

  if (not FPathReady) or (Abs(W - FPathW) > 0.5) or (Abs(H - FPathH) > 0.5) then
    begin
      BuildPath(Box);
      Restart;
    end;

  Speed := Ctx.LiveParam[1];
  Mod_ := Ctx.LiveParam[2];
  FSpeed := Speed;
  FMod := Mod_;

  Clock := TStopwatch.StartNew;
  StepEngine(Ctx, Ctx.LiveParam[0], Speed, Mod_);
  ReadChannel;
  ComputeRamp(Speed, Mod_);

  DrawHeader(D, Ctx, '294 RAMP', 'SPEED RAMP',
    'the colour of a segment is the pace it was measured at, and the chart holds the command against that measurement',
    'Z.BULLETMOVEMENTENGINE  /  SPEED -> COLOUR', 'PACE -> INK');

  DrawStage(D, Lay.StageCell);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := Clock.Elapsed.TotalMilliseconds;
  DrawFooter(D, Ctx,
    'one engine, one path, pace modulated every step: the ribbon is painted from recorded spacing, the chart from the command beside it',
    Format('%.1f ms  /  %d STEPS  /  %.0f px/s  /  mod %.2f',
    [FDrawMs, N, Speed, Mod_]));
end;

procedure TRampScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

{ ------------------------------- the window -------------------------------- }

procedure T_294_SpeedRampLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TRampScene.Create;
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

procedure T_294_SpeedRampLabForm.FormShow(Sender: TObject);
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

procedure T_294_SpeedRampLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_294_SpeedRampLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_294_SpeedRampLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_294_SpeedRampLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_294_SpeedRampLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_294_SpeedRampLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_294_SpeedRampLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_294_SpeedRampLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_294_SpeedRampLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_294_SpeedRampLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_294_SpeedRampLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_294_SpeedRampLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

end.
