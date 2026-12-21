unit _292_PairTrailLabFrm;

{
  PAIR TRAILS  (demo 292)
  =======================

  TWO RECORDERS, NO SHARING
  -------------------------
  Demo 291 showed that one movement engine records a motion and that the
  recorder can be replayed as afterimages.  This page asks the next question:
  what happens with two independent motions?

  Two pictures fly the same closed loop, each under its own
  Z.BulletMovementEngine instance and at its own commanded speed.  Each engine
  owns its own path object, its own step history and its own cap, so:

    01 PAIR STAGE   trail A is painted from recorder A only, trail B from
                    recorder B only.  The two tails have distinct palettes and
                    distinct plates, and a thin tether joins the two heads with
                    the live distance between them - the tether is the cheapest
                    way to show that the two motions really are independent and
                    not one motion drawn twice.
    02 PAIR SIGNAL  one chart, one pair of axes, two line series: the heading
                    rate carried by recorder A and by recorder B.  The series
                    are aligned at the head (index 0 is the newest sample of
                    each recorder), so the two curves compare the same slice of
                    time even when the two recorders do not hold the same number
                    of samples.

  WHAT THE LOG PROVES
    pair:engine   cap, filled window, restart count, per channel
    pair:step     mean / max / jitter of the sample spacing, per channel
    pair:inside   every sample of both channels maps inside the stage box
    pair:sep      min and max distance between the two heads during the run;
                  a page that accidentally drives one engine twice would report
                  a maximum near zero
    chart:series  the chart must report two series and neither may be invalid
    pair:state    ok only when all of the above pass

  WHY NOT ONE ENGINE WITH TWO PICTURES
    TBulletMovementEngine is a single cursor: one position, one heading, one
    history.  Sharing it would make both tails identical, which is exactly the
    demo the page is trying not to be.

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_orb_a.png  <exe>_orb_b.png  <exe>_data.json  <exe>_run.log
    <exe>_screen.png  <exe>_frame_NN.png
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
  { The two sprites, beside the exe.  Separate files on purpose: a user may
    replace one orb with real artwork and keep the other as the built-in. }
  ASSET_ORB_A = '_orb_a.png';
  ASSET_ORB_B = '_orb_b.png';
  ORB_TEX = 128;

  { Every recorded step is exactly STEP_DT apart, which is what lets the chart
    label its points in seconds without carrying a timestamp. }
  STEP_DT = 1 / 60;

  { Degrees per second the engine may use while it turns onto a segment.  Too
    low a value throttles translation as well, because the engine will not move
    until the roll has caught up, and the recorded spacing becomes uneven. }
  ROLL_DPS = 180000;

  { The loop: LAPS turns of a Gerono lemniscate, sampled PTS_PER_LAP times.
    Both engines fly this geometry; they only start at different offsets. }
  LAPS = 3;
  PTS_PER_LAP = 600;

  MAX_SAMPLES = 96;

  CAP_MIN = 6;
  CAP_MAX = 72;
  CAP_DEF = 28;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_A_DEF = 900;
  SPEED_B_DEF = 620;

  { Page grid. }
  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { The engine talks to its host only through this interface: it reads the
    position and the roll angle when it needs them and writes them back after
    every step.  The callbacks stay empty - this page samples the recorder
    instead of reacting to every step. }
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

  { One channel is one engine plus everything read back from it.  Keeping the
    readback in its own object makes it impossible for the paint code to walk
    the wrong queue: there is no global "current samples" anywhere. }
  TOrb = class
  public
    Name: string;
    Mover: TOrbMover;
    Engine: TBulletMovementEngine;
    Path: TV2L;
    Raster: TMRaster;
    Slot: TRasterSlot;

    { One entry per recorded sample, oldest first, in stage pixels. }
    Samples: array [0 .. MAX_SAMPLES - 1] of TVec2;
    Angles: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    Turn: array [0 .. MAX_SAMPLES - 1] of Single;
    N: Integer;

    Head: TVec2;
    StepMean: Single;
    StepMax: Single;
    SpanPx: Single;
    TurnMean: Single;
    TurnAbsMax: Single;
    Inside: Boolean;

    { Run accumulators: the exit log describes the session, not the last frame. }
    SeenSpan: Single;
    SeenJitter: Single;
    SeenFull: Boolean;
    Restarts: Integer;

    { Palette: rim colour for the sprite and the ribbon, hot colour for the head. }
    Rim: TDEColor;
    Hot: TDEColor;
    constructor Create(const AName: string);
    destructor Destroy; override;
  end;

  TPairTrailScene = class(TDemoScene)
  private
    FA: TOrb;
    FB: TOrb;

    FPathW: Single;
    FPathH: Single;
    FPathReady: Boolean;

    FStarted: Boolean;
    FLastTime: Double;
    FAcc: Double;

    FChart: TChart;
    FSeriesA: TChartSeries;
    FSeriesB: TChartSeries;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    FCap: Integer;
    FSpritePx: Single;
    FDrawMs: Double;

    { Distance between the two heads: the run minimum and maximum are used as a
      proof that two independent motions are being driven. }
    FSepSeenMin: Single;
    FSepSeenMax: Single;

    procedure EnsureAssets;
    function AssetFile(const ASuffix: string): string;
    procedure BuildOrbRaster(var R: TMRaster; const AW, AH: Integer;
      const ARimR, ARimG, ARimB: Single);
    procedure BuildPaths(const ABox: TDERect);
    procedure RestartChannel(O: TOrb);
    procedure StepEngines(const Ctx: TDemoContext; const ACap, ASpeedA,
      ASpeedB: Single);
    procedure ReadChannel(O: TOrb; const ABox: TDERect);
    procedure DrawTail(D: TDrawEngine; O: TOrb; const AFade: Single);
    procedure DrawPlate(D: TDrawEngine; O: TOrb; const ABox: TDERect;
      const ASpeed: Single);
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

  T_292_PairTrailLabForm = class(TForm)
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
    FScene: TPairTrailScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _292_PairTrailLabForm: T_292_PairTrailLabForm;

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

{ Straight line blend of two colours.  Used for the ribbon and for the ramp
  between a cool tail and a hot head. }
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

function Dist2(const A, B: TVec2): Single;
begin
  Result := Sqrt(Sqr(A[0] - B[0]) + Sqr(A[1] - B[1]));
end;

{ Counts non overlapping occurrences; used to read the chart diagnostics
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

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

{ Content band, then a 70/30 split.  The stage cell needs the width for two
  tails, the chart cell needs a plot area wide enough for two series labels. }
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

{ Inner drawing box of a cell: title band on top, caption band at the bottom. }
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

{ ------------------------------- one channel ------------------------------ }

constructor TOrb.Create(const AName: string);
begin
  inherited Create;
  Name := AName;
  Mover := TOrbMover.Create;
  Mover.P := Vec2(0, 0);
  Mover.A := 0;
  Engine := TBulletMovementEngine.Create;
  Engine.OnInterface := Mover;
  Engine.MaxStepHistoryNum := CAP_DEF;
  Engine.OperationMode := bmmBulletMovementPath;
  Path := TV2L.Create;
  Raster := TMRaster.Create;
  Slot := TRasterSlot.Create;
  N := 0;
  Head := Vec2(0, 0);
  Inside := True;
  SeenFull := False;
  SeenSpan := 0;
  SeenJitter := 0;
  Restarts := 0;
end;

destructor TOrb.Destroy;
begin
  Slot.Free;
  Raster.Free;
  Path.Free;
  Engine.Free;
  Mover.Free;
  inherited;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TPairTrailScene.Create;
begin
  Meta.FileBase := '_292_PairTrailLab';
  Meta.Title := 'PAIR TRAILS';
  Meta.Subtitle :=
    'two pictures, two movement engines, two recorders: each tail is its own history';
  Meta.Description :=
    'Z.BulletMovementEngine x2 -> two step histories -> Z.DrawEngine afterimages + one two series chart';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED A', SPEED_MIN, SPEED_MAX, SPEED_A_DEF, ' px/s');
  SetLiveParamSpec(2, 'SPEED B', SPEED_MIN, SPEED_MAX, SPEED_B_DEF, ' px/s');
  PhaseCount := 1;

  FA := TOrb.Create('A');
  FA.Rim := C(0.62, 0.30, 0.86, 1);
  FA.Hot := C(1.00, 0.66, 0.20, 1);

  FB := TOrb.Create('B');
  FB.Rim := C(0.16, 0.62, 0.92, 1);
  FB.Hot := C(0.70, 1.00, 0.98, 1);

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'HEADING RATE  (deg/s)  A vs B';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('a');
  FChart.Data.AddColumn('b');
  { Two series over the same index column.  The registry name is 'line'; the
    params are documented series parameters, not private fields.  Colours are
    assigned from the theme palette in the order the series are added. }
  { smooth=false on purpose: a spline through 1/60 s samples overshoots on
    steep segments, and an overshoot that leaves the axis range is clipped,
    which reads as a broken curve.  The polyline is the sample sequence. }
  FSeriesA := FChart.AddSeries('line', 'i', 'a',
    'smooth=false;linewidth=2.2;marker=none');
  FSeriesA.Name := 'A heading';
  FSeriesB := FChart.AddSeries('line', 'i', 'b',
    'smooth=false;linewidth=2.2;marker=none');
  FSeriesB.Name := 'B heading';
  FChartOk := False;
  FChartError := '';
  FChartRows := 0;

  FCap := CAP_DEF;
  FSpritePx := 64;
  FSepSeenMin := 1E9;
  FSepSeenMax := 0;
end;

destructor TPairTrailScene.Destroy;
begin
  FChart.Free;
  FB.Free;
  FA.Free;
  inherited;
end;

function TPairTrailScene.AssetFile(const ASuffix: string): string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + ASuffix;
end;

{ An orb is arithmetic: a hot core, a halo that falls off as a squared radius,
  and a six lobed modulation that reads as rays.  Painted once per channel and
  written beside the exe, where either file may be replaced by real artwork of
  the same size. }
procedure TPairTrailScene.BuildOrbRaster(var R: TMRaster; const AW,
  AH: Integer; const ARimR, ARimG, ARimB: Single);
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
        Core := Power(MaxF(0, 1 - Dist / 0.26), 2.4);
        Halo := Power(MaxF(0, 1 - Dist), 2.0) * 0.55;
        Ang := ArcTan2(DY, DX);
        Rays := 0.72 + 0.28 * Power(Abs(Cos(Ang * 3)), 6);
        Alpha := EnsureRange((Core + Halo * Rays) * 1.05, 0, 1);
        Ramp := EnsureRange(Core * 1.5, 0, 1);
        { The rim keeps the channel colour, the core goes to warm white, which is
          the same ramp the ribbon uses so tail and head read as one object. }
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (ARimR + (1 - ARimR) * Ramp))),
          ClampByte(Round(255 * (ARimG + (1 - ARimG) * Ramp))),
          ClampByte(Round(255 * (ARimB + (1 - ARimB) * Ramp))),
          ClampByte(Round(Alpha * 255)));
      end;
  R.ReadyBits;
end;

procedure TPairTrailScene.EnsureAssets;
var
  F: string;
  OkA, OkB: Boolean;
begin
  if (FA.Raster.Width > 2) and (FB.Raster.Width > 2) then
      Exit;

  F := AssetFile(ASSET_ORB_A);
  OkA := False;
  if FileExists(F) then
    begin
      try
        FA.Raster.LoadFromFile(F);
        OkA := FA.Raster.Width > 2;
      except
        OkA := False;
      end;
    end;
  if not OkA then
    begin
      BuildOrbRaster(FA.Raster, ORB_TEX, ORB_TEX, FA.Rim[0], FA.Rim[1],
        FA.Rim[2]);
      try
        FA.Raster.SaveToFile(F);
      except
        { A read-only directory must not stop the page from drawing. }
      end;
    end;

  F := AssetFile(ASSET_ORB_B);
  OkB := False;
  if FileExists(F) then
    begin
      try
        FB.Raster.LoadFromFile(F);
        OkB := FB.Raster.Width > 2;
      except
        OkB := False;
      end;
    end;
  if not OkB then
    begin
      BuildOrbRaster(FB.Raster, ORB_TEX, ORB_TEX, FB.Rim[0], FB.Rim[1],
        FB.Rim[2]);
      try
        FB.Raster.SaveToFile(F);
      except
      end;
    end;
end;

{ Both paths are built in STAGE PIXEL space: one unit is one pixel on both
  axes, so a chord between two samples is a fair measure of the arc they
  travelled and the numbers on the chart are the numbers on the screen.

  Channel B flies the same geometry but starts a third of a lap later; its path
  array is rotated and closed again, so its own recorder still sees a closed
  loop and a restart continues where B stopped. }
procedure TPairTrailScene.BuildPaths(const ABox: TDERect);
var
  I, N, K, J: Integer;
  T, CX, CY, AX, AY: Single;
  PX, PY: array of Single;
begin
  CX := (ABox[0, 0] + ABox[1, 0]) * 0.5;
  CY := (ABox[0, 1] + ABox[1, 1]) * 0.5;
  AX := (ABox[1, 0] - ABox[0, 0]) * 0.5 - FSpritePx * 0.55 - 6;
  AY := (ABox[1, 1] - ABox[0, 1]) * 0.5 - FSpritePx * 0.55 - 6;
  AX := MaxF(AX, 8);
  AY := MaxF(AY, 8);

  N := LAPS * PTS_PER_LAP;
  SetLength(PX, N);
  SetLength(PY, N);
  for I := 0 to N - 1 do
    begin
      T := I / PTS_PER_LAP * 2 * Pi;
      { Gerono lemniscate: wide, closed, and curved gently enough that the chord
        between two samples stays a fair measure of the arc. }
      PX[I] := CX + AX * Sin(T);
      PY[I] := CY + AY * Sin(2 * T);
    end;

  FA.Path.Clear;
  for I := 0 to N - 1 do
      FA.Path.Add(PX[I], PY[I]);
  FA.Path.Add(PX[0], PY[0]);

  K := N div 3;
  FB.Path.Clear;
  for I := 0 to N - 1 do
    begin
      J := (I + K) mod N;
      FB.Path.Add(PX[J], PY[J]);
    end;
  FB.Path.Add(PX[K], PY[K]);

  FPathW := ABox[1, 0] - ABox[0, 0];
  FPathH := ABox[1, 1] - ABox[0, 1];
  FPathReady := True;
end;

{ A finished path leaves the engine inactive and its history empty; starting it
  again from the first point is seamless because the loop closes exactly. }
procedure TPairTrailScene.RestartChannel(O: TOrb);
begin
  if (O.Path = nil) or (O.Path.Count < 3) then
      Exit;
  O.Mover.P := O.Path[0]^;
  O.Engine.Start(O.Path);
  Inc(O.Restarts);
end;

{ Both engines are stepped the same number of times per frame, so the two
  recorders stay on the same clock even though they cover different distances. }
procedure TPairTrailScene.StepEngines(const Ctx: TDemoContext;
  const ACap, ASpeedA, ASpeedB: Single);
var
  DT: Double;
  I: Integer;
begin
  FA.Engine.MaxStepHistoryNum := Round(ACap);
  FB.Engine.MaxStepHistoryNum := Round(ACap);
  FCap := Round(ACap);

  { The paths are in stage pixels, so the slider is already in engine units. }
  FA.Engine.MoveSpeed := ASpeedA;
  FB.Engine.MoveSpeed := ASpeedB;
  FA.Engine.RollSpeed := ROLL_DPS;
  FB.Engine.RollSpeed := ROLL_DPS;

  if not FStarted then
    begin
      { Prime both recorders so the very first painted frame already carries two
        tails instead of two dots. }
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for I := 0 to 89 do
        begin
          if not FA.Engine.Active then
              RestartChannel(FA);
          if not FB.Engine.Active then
              RestartChannel(FB);
          FA.Engine.Progress(STEP_DT);
          FB.Engine.Progress(STEP_DT);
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
      if not FA.Engine.Active then
          RestartChannel(FA);
      if not FB.Engine.Active then
          RestartChannel(FB);
      if (not FA.Engine.Active) or (not FB.Engine.Active) then
          Break;
      FA.Engine.Progress(STEP_DT);
      FB.Engine.Progress(STEP_DT);
      FAcc := FAcc - STEP_DT;
      Inc(I);
    end;
end;

{ Walks one recorder and derives every number the page shows for that channel.
  The queue is walked with a guard, because a corrupted Next pointer must not
  hang the paint. }
procedure TPairTrailScene.ReadChannel(O: TOrb; const ABox: TDERect);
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

  O.SpanPx := 0;
  O.StepMean := 0;
  O.StepMax := 0;
  O.TurnMean := 0;
  O.TurnAbsMax := 0;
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

  { The recorder keeps a heading with every sample; differencing that heading is
    the signal the chart plots.  The delta is wrapped, otherwise a crossing of
    the +-180 seam would read as a full turn in one step. }
  Total := 0;
  if O.N > 1 then
    begin
      for I := 1 to O.N - 1 do
        begin
          D := O.Angles[I] - O.Angles[I - 1];
          while D > 180 do
              D := D - 360;
          while D < -180 do
              D := D + 360;
          O.Turn[I] := D * 60;
          if Abs(O.Turn[I]) > O.TurnAbsMax then
              O.TurnAbsMax := Abs(O.Turn[I]);
          Total := Total + O.Turn[I];
        end;
      O.Turn[0] := O.Turn[1];
      O.TurnMean := Total / (O.N - 1);
    end
  else
      O.Turn[0] := 0;

  O.Head := Vec2(O.Samples[O.N - 1][0], O.Samples[O.N - 1][1]);
  O.SpanPx := Dist2(O.Head, O.Samples[0]);

  { Every sprite must stay inside the box: the engine cannot clip, so geometry
    is what keeps the page tidy. }
  R := FSpritePx * 0.52;
  for I := 0 to O.N - 1 do
    if (O.Samples[I][0] - R < ABox[0, 0]) or (O.Samples[I][0] + R > ABox[1, 0]) or
      (O.Samples[I][1] - R < ABox[0, 1]) or (O.Samples[I][1] + R > ABox[1, 1]) then
      begin
        O.Inside := False;
        Break;
      end;

  if O.N >= FCap then
      O.SeenFull := True;
  if O.SpanPx > O.SeenSpan then
      O.SeenSpan := O.SpanPx;
  if (O.N >= 8) and (O.StepMean > 0) then
    begin
      Jitter := O.StepMax / O.StepMean;
      if Jitter > O.SeenJitter then
          O.SeenJitter := Jitter;
    end;
end;

{ One tail: ribbon, afterimages, head.  Everything comes from O.Samples, so a
  channel cannot borrow the other channel's motion. }
procedure TPairTrailScene.DrawTail(D: TDrawEngine; O: TOrb; const AFade: Single);
var
  I: Integer;
  T, Sc, Al, Half, X, Y: Single;
  Sour, Dest: TDERect;
  Bmp: TBitmap;
begin
  if O.N < 1 then
      Exit;
  Bmp := O.Slot.BitmapOf(O.Raster);
  if Bmp = nil then
      Exit;
  Sour := RectV2(0, 0, O.Raster.Width, O.Raster.Height);

  { Ribbon: segment colour follows the same ramp as the sprites. }
  if O.N >= 2 then
    for I := 1 to O.N - 1 do
      begin
        T := I / (O.N - 1);
        D.DrawLine(Vec2(O.Samples[I - 1][0], O.Samples[I - 1][1]),
          Vec2(O.Samples[I][0], O.Samples[I][1]),
          WithAlpha(Mix(O.Rim, O.Hot, T), 0.08 + 0.42 * T * T), 1.5);
      end;

  { Afterimages: size and alpha both ramp with age, alpha with a square so the
    tail fades fast and the head keeps a solid presence. }
  for I := 0 to O.N - 2 do
    begin
      T := (I + 1) / O.N;
      Sc := 0.22 + 0.63 * T;
      Al := EnsureRange(AFade * (0.05 + 0.60 * T * T), 0, 1);
      Half := FSpritePx * Sc * 0.5;
      X := O.Samples[I][0];
      Y := O.Samples[I][1];
      Dest := RectV2(X - Half, Y - Half, X + Half, Y + Half);
      D.DrawPicture(Bmp, Sour, Dest, O.Angles[I], Al);
    end;

  { Head: the newest sample at full presence. }
  Half := FSpritePx * 0.5;
  D.DrawPicture(Bmp, Sour, RectV2(O.Head[0] - Half, O.Head[1] - Half,
    O.Head[0] + Half, O.Head[1] + Half), O.Angles[O.N - 1], EnsureRange(AFade, 0, 1));
end;

{ The plate that rides a head, plus a tapering streak through the last few plate
  centres: the plate is a child of the sprite, so it has to smear with it. }
procedure TPairTrailScene.DrawPlate(D: TDrawEngine; O: TOrb; const ABox: TDERect;
  const ASpeed: Single);
var
  S: string;
  ChipW, ChipH, CX, CY, GX, GY, QX, QY, T: Single;
  I: Integer;
begin
  S := Format('%s %d px/s', [O.Name, Round(ASpeed)]);
  ChipW := D.GetTextSize(S, 10)[0] + 20;
  ChipH := 22;

  { The plate sits clear of the sprite: it is a child of the head, not a mask on
    top of it. }
  CX := O.Head[0] + FSpritePx * 0.78;
  CY := O.Head[1] - FSpritePx * 1.30;
  if CX + ChipW > ABox[1, 0] - 6 then
      CX := O.Head[0] - FSpritePx * 0.78 - ChipW;
  CX := EnsureRange(CX, ABox[0, 0] + 6, ABox[1, 0] - 6 - ChipW);
  CY := EnsureRange(CY, ABox[0, 1] + 6, ABox[1, 1] - 6 - ChipH);

  if O.N >= 4 then
    begin
      GX := EnsureRange(CX + (O.Samples[O.N - 4][0] - O.Head[0]),
        ABox[0, 0] + 4, ABox[1, 0] - 4 - ChipW);
      GY := EnsureRange(CY + (O.Samples[O.N - 4][1] - O.Head[1]),
        ABox[0, 1] + 4, ABox[1, 1] - 4 - ChipH);
      for I := O.N - 3 to O.N - 1 do
        begin
          T := (I - (O.N - 4)) / 3;
          QX := EnsureRange(CX + (O.Samples[I][0] - O.Head[0]),
            ABox[0, 0] + 4, ABox[1, 0] - 4 - ChipW);
          QY := EnsureRange(CY + (O.Samples[I][1] - O.Head[1]),
            ABox[0, 1] + 4, ABox[1, 1] - 4 - ChipH);
          D.DrawLine(Vec2(GX + ChipW * 0.5, GY + ChipH * 0.5),
            Vec2(QX + ChipW * 0.5, QY + ChipH * 0.5),
            WithAlpha(O.Rim, 0.06 + 0.22 * T), 2.2);
          GX := QX;
          GY := QY;
        end;
    end;

  D.FillBox(RectV2(CX, CY, CX + ChipW, CY + ChipH), C(0.06, 0.10, 0.16, 0.86));
  D.DrawBox(RectV2(CX, CY, CX + ChipW, CY + ChipH), O.Hot, 1);
  D.DrawText(S, 10, RectV2(CX + 5, CY + 4, CX + ChipW - 4, CY + ChipH - 2),
    InkColor, False);
end;

procedure TPairTrailScene.DrawStage(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  W, H, GX, GY, VX, VY, DX, DY, T, E, Sep: Single;
  I: Integer;
begin
  CellChrome(D, R, VioletColor, '01', 'PAIR STAGE',
    'two recorders, two tails: A warm, B cool, nothing shared');
  Box := CellBoxOf(R);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Sep := 0;
  if (W < 60) or (H < 60) then
      Exit;

  { Dot grid: a fixed frame of reference, so the tails are seen to move. }
  GY := Box[0, 1] + 16;
  while GY < Box[1, 1] do
    begin
      GX := Box[0, 0] + 16;
      while GX < Box[1, 0] do
        begin
          D.FillBox(RectV2(GX, GY, GX + 1.6, GY + 1.6),
            C(0.30, 0.42, 0.58, 0.16));
          GX := GX + 26;
        end;
      GY := GY + 26;
    end;

  { The loop itself, faint: where the heads will be, not where they were. }
  if FPathReady and (FA.Path.Count > 2) then
    begin
      I := 0;
      while I + 2 < FA.Path.Count do
        begin
          VX := FA.Path[I]^[0];
          VY := FA.Path[I]^[1];
          D.DrawLine(Vec2(VX, VY), Vec2(FA.Path[I + 2]^[0], FA.Path[I + 2]^[1]),
            C(0.35, 0.50, 0.70, 0.10), 1);
          Inc(I, 6);
        end;
    end;

  if (FA.N < 1) and (FB.N < 1) then
    begin
      TextCenter(D, Box, 'both recorders warming up', 12, MutedColor);
      Exit;
    end;

  DrawTail(D, FB, 0.75);
  DrawTail(D, FA, 0.75);

  { Tether: the live distance between the two heads.  Dashed on purpose - a
    solid line would read as a route, and this is a measurement, not a path. }
  if (FA.N > 0) and (FB.N > 0) then
    begin
      Sep := Dist2(FA.Head, FB.Head);
      if Sep > 8 then
        begin
          DX := (FB.Head[0] - FA.Head[0]) / Sep;
          DY := (FB.Head[1] - FA.Head[1]) / Sep;
          T := 0;
          while T < Sep do
            begin
              E := MinF(T + 7, Sep);
              D.DrawLine(Vec2(FA.Head[0] + DX * T, FA.Head[1] + DY * T),
                Vec2(FA.Head[0] + DX * E, FA.Head[1] + DY * E),
                C(0.70, 0.84, 1.0, 0.34), 1.4);
              T := E + 6;
            end;
        end;
    end;
  if FA.N > 0 then
      DrawPlate(D, FA, Box, FA.StepMean * 60);
  if FB.N > 0 then
      DrawPlate(D, FB, Box, FB.StepMean * 60);

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('A %d/%d %.1f px step  /  B %d/%d %.1f px step  /  heads %.0f px apart', [FA.N, FCap,
    FA.StepMean, FB.N, FCap, FB.StepMean, Sep]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'plates read the measured spacing, not the commanded speed', 10, MutedColor);
end;

procedure TPairTrailScene.DrawSignal(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, M, JA, JB: Integer;
  Clock: TStopwatch;
begin
  CellChrome(D, R, AccentColor, '02', 'PAIR SIGNAL',
    'both heading rates on one pair of axes, aligned at the head');
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  M := FA.N;
  if FB.N < M then
      M := FB.N;
  if M < 3 then
    begin
      TextCenter(D, Plot, 'collecting both histories', 12, MutedColor);
      TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
        'waiting for both recorders to fill', 10, InkColor);
      Exit;
    end;

  { Aligned at the head: index 0 is the newest sample of each recorder, so the
    two curves cover the same slice of time even when the windows differ in
    length right after a restart. }
  JA := FA.N - M;
  JB := FB.N - M;
  for I := 0 to M - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('a', I, FA.Turn[JA + I]);
      FChart.Data.SetNumber('b', I, FB.Turn[JB + I]);
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;

  Clock := TStopwatch.StartNew;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := Clock.Elapsed.TotalMilliseconds;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('A mean %.0f deg/s   /   B mean %.0f deg/s   /   %.1f ms',
    [FA.TurnMean, FB.TurnMean, FChartMs]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'heading stored per sample, differenced; both series share one x axis',
    10, MutedColor);
end;

procedure TPairTrailScene.DrawCards(D: TDrawEngine; const R: TDERect);
begin
  StatCard(D, ColumnRect(R, 0, 4, CARD_GUTTER),
    'HISTORY', Format('%d / %d', [FA.N, FB.N]),
    Format('A / B samples, cap %d', [FCap]), AccentColor);
  StatCard(D, ColumnRect(R, 1, 4, CARD_GUTTER),
    'STEP A', Format('%.1f px', [FA.StepMean]),
    Format('max %.1f, jitter %.2f', [FA.StepMax, FA.SeenJitter]), VioletColor);
  StatCard(D, ColumnRect(R, 2, 4, CARD_GUTTER),
    'STEP B', Format('%.1f px', [FB.StepMean]),
    Format('max %.1f, jitter %.2f', [FB.StepMax, FB.SeenJitter]), AmberColor);
  StatCard(D, ColumnRect(R, 3, 4, CARD_GUTTER),
    'FRAME', Format('%.1f ms', [FDrawMs]),
    Format('chart %.1f ms, %d series', [FChartMs, FChart.SeriesCount]),
    PinkColor);
end;

function TPairTrailScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay, Lay2: TPageLayout;
  Box, Box2: TDERect;
  Ok: Boolean;
  Diag: string;
begin
  Ok := True;
  ALog.Add(Format('pair:engine a cap=%d seen=%d full=%s restarts=%d / b cap=%d seen=%d full=%s restarts=%d',
    [FCap, FA.N, BoolToStr(FA.SeenFull, True), FA.Restarts,
    FCap, FB.N, BoolToStr(FB.SeenFull, True), FB.Restarts]));
  ALog.Add(Format('pair:step a mean=%.2f max=%.2f jitter=%.2f / b mean=%.2f max=%.2f jitter=%.2f',
    [FA.StepMean, FA.StepMax, FA.SeenJitter, FB.StepMean, FB.StepMax,
    FB.SeenJitter]));
  ALog.Add(Format('pair:inside a=%s b=%s',
    [BoolToStr(FA.Inside, True), BoolToStr(FB.Inside, True)]));
  ALog.Add(Format('pair:sep px min=%.1f max=%.1f',
    [FSepSeenMin, FSepSeenMax]));
  ALog.Add(Format('pair:turn a mean=%.1f absmax=%.1f / b mean=%.1f absmax=%.1f deg/s',
    [FA.TurnMean, FA.TurnAbsMax, FB.TurnMean, FB.TurnAbsMax]));
  ALog.Add('chart:rows=' + IntToStr(FChartRows) + ' series=' +
    IntToStr(FChart.SeriesCount));
  Diag := FChart.LastDiagnostics;
  ALog.Add('chart:diag=' + StringReplace(Diag, sLineBreak, ' | ',
    [rfReplaceAll]));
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
  ALog.Add(Format('layout 1280x720 signal=%.0fx%.0f cards=%.0f', [
    Box2[1, 0] - Box2[0, 0], Box2[1, 1] - Box2[0, 1],
    Lay2.CardRow[1, 1] - Lay2.CardRow[0, 1]]));

  if Lay.StageCell[1, 0] + 1 > Lay.SignalCell[0, 0] then
    begin
      ALog.Add('pair:fail cells overlap at 1600x900');
      Ok := False;
    end;
  if (Box[1, 0] - Box[0, 0] < 300) or (Box[1, 1] - Box[0, 1] < 150) then
    begin
      ALog.Add('pair:fail stage box too small at 1600x900');
      Ok := False;
    end;

  { Both recorders must have filled up at least once, and neither may read out
    of its box. }
  if not (FA.SeenFull and FB.SeenFull) then
    begin
      ALog.Add('pair:fail a recorder never filled its window');
      Ok := False;
    end;
  if not (FA.Inside and FB.Inside) then
    begin
      ALog.Add('pair:fail a sample left the stage box');
      Ok := False;
    end;
  if (FA.SeenJitter > 3.0) or (FB.SeenJitter > 3.0) then
    begin
      ALog.Add('pair:fail sample spacing jitter above 3.0');
      Ok := False;
    end;

  { Two motions, not one: the heads must have separated by more than a sprite. }
  if FSepSeenMax < FSpritePx * 1.5 then
    begin
      ALog.Add('pair:fail the two heads never separated');
      Ok := False;
    end;

  { Two series, both valid: the diagnostics string is the chart's own verdict. }
  if FChart.SeriesCount <> 2 then
    begin
      ALog.Add('pair:fail chart does not hold two series');
      Ok := False;
    end;
  if (CountStr(Diag, 'valid=true') < 2) or (CountStr(Diag, 'valid=false') > 0) then
    begin
      ALog.Add('pair:fail a chart series is not valid');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('pair:fail chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('pair:state=ok')
  else
      ALog.Add('pair:state=fail');
  Result := Ok;
end;

procedure TPairTrailScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  W, H, SpeedA, SpeedB, Sep: Single;
  Clock: TStopwatch;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Sprite size follows the stage, so the tails keep their proportion at any
    window size; the path amplitude then follows the sprite. }
  FSpritePx := EnsureRange(MinF(W, H) * 0.13, 26, 52);

  { The paths live in pixels, so any resize that changes the stage box rebuilds
    them, and both engines start over from their own first point. }
  if (not FPathReady) or (Abs(W - FPathW) > 0.5) or (Abs(H - FPathH) > 0.5) then
    begin
      BuildPaths(Box);
      RestartChannel(FA);
      RestartChannel(FB);
    end;

  SpeedA := Ctx.LiveParam[1];
  SpeedB := Ctx.LiveParam[2];

  Clock := TStopwatch.StartNew;
  StepEngines(Ctx, Ctx.LiveParam[0], SpeedA, SpeedB);
  ReadChannel(FA, Box);
  ReadChannel(FB, Box);

  if (FA.N > 0) and (FB.N > 0) then
    begin
      Sep := Dist2(FA.Head, FB.Head);
      if Sep < FSepSeenMin then
          FSepSeenMin := Sep;
      if Sep > FSepSeenMax then
          FSepSeenMax := Sep;
    end;

  DrawHeader(D, Ctx, '292 PAIR', 'PAIR TRAILS',
    'two pictures, two engines, two recorders: each tail is its own history and neither can borrow the other',
    'Z.BULLETMOVEMENTENGINE x2  /  Z.DRAWENGINE.CHART', 'TWO RECORDERS');

  DrawStage(D, Lay.StageCell);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := Clock.Elapsed.TotalMilliseconds;
  DrawFooter(D, Ctx,
    'the tether is the live distance between the two heads; the chart plots the heading each recorder carried',
    Format('%.1f ms  /  A %d  B %d SAMPLES  /  %.0f + %.0f px/s',
    [FDrawMs, FA.N, FB.N, SpeedA, SpeedB]));
end;

procedure TPairTrailScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

{ ------------------------------- the window -------------------------------- }

procedure T_292_PairTrailLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TPairTrailScene.Create;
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

procedure T_292_PairTrailLabForm.FormShow(Sender: TObject);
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

procedure T_292_PairTrailLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_292_PairTrailLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_292_PairTrailLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_292_PairTrailLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_292_PairTrailLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_292_PairTrailLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_292_PairTrailLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_292_PairTrailLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_292_PairTrailLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_292_PairTrailLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_292_PairTrailLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_292_PairTrailLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

end.
