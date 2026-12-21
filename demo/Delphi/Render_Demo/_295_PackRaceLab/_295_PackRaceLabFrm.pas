unit _295_PackRaceLabFrm;

{
  PACK RACE  (demo 295)
  =====================

  WHAT THIS DEMO SHOWS
  --------------------
  One recorder answers "where was this body".  Three recorders answering at the
  same time answer a harder question: who is ahead, and when did that change.

  Three comets run the same closed track, each driven by its own
  Z.BulletMovementEngine and each keeping its own history window.  All three
  pulse on the same period with different phases and amplitudes, so the order on
  the track keeps changing several times per period.  Every comet
  paints its own ribbon from its own recording, which means the picture on the
  left and the curve on the right come from the same numbers.

  The chart plots the *lead* of each comet: its accumulated distance minus the
  smallest of the three at that same step, in pixels of track.  A crossing of two
  curves is an overtake, so the visual and the numeric claim can be checked
  against each other.

    01 PACK RACE   three ribbons on one track, one hue each, the heads tagged
    02 LEAD TRACK  accumulated distance per comet, three series, crossings read
                   as overtakes

  WHAT THE LOG PROVES
    race:engine   how many samples each recorder holds, against the cap
    race:pace     the pace each comet is actually travelling at, px per step
    race:lead     the largest spread between first and last place
    race:cross    overtakes seen inside the window, and since the run started
    race:inside   every sample of every comet stays inside the stage box
    chart:...     three series, none invalid, render ok
    race:state    ok only when every check above passes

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

  MAX_SAMPLES = 96;
  RING_BUF = 1024;
  RUNNERS = 3;

  CAP_MIN = 8;
  CAP_MAX = 72;
  CAP_DEF = 54;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_DEF = 640;
  SPREAD_MIN = 0.00;
  SPREAD_MAX = 1.00;
  SPREAD_DEF = 0.80;

  { Base multipliers: the three do not share a mean pace, otherwise the order
    is decided by the integral of a sine and the pack stays tied to within a
    few pixels.  A slight spread in mean speed makes the pack string out, and
    the pulses on top are what bring them back together and past each other. }
  { All three share one period and differ only in phase: the gap between any
    two of them is then a sine of that same period, so every pair really does
    swap twice per period instead of drifting apart for good.  The amplitudes
    differ so the pack stretches and compresses instead of sliding as a block. }
  LANE_PX = 11.0;
  PACE_PERIOD = 64.0;
  AMP_A = 0.30;
  AMP_B = 0.55;
  AMP_C = 0.55;
  PHASE_A = 0.0;
  PHASE_B = 2.0;
  PHASE_C = 4.0;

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

  { One comet with everything it owns: its mover, its engine, its own history,
    its own distance ring and its own colours.  Nothing is shared between two
    runners except the track, which is read only. }
  TRunner = record
    Mover: TOrbMover;
    Engine: TBulletMovementEngine;
    Sample: array [0 .. MAX_SAMPLES - 1] of TVec2;
    Angle: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    N: Integer;
    Ring: array [0 .. RING_BUF - 1] of Single;
    Dist: Double;
    LastStep: Single;
    Laps: Integer;
    Head: TVec2;
    Hue: TDEColor;
    Tag: string;
    Inside: Boolean;
  end;

  TRaceScene = class(TDemoScene)
  private
    R: array [0 .. RUNNERS - 1] of TRunner;
    FTrack: TV2L;
    Raster: TMRaster;
    Slot: TRasterSlot;

    StepIndex: Integer;
    NMin: Integer;
    PaceStep: array [0 .. RUNNERS - 1] of Single;
    LeadMax: Single;
    CrossWin: Integer;
    CrossTotal: Integer;
    SeenFull: Boolean;
    FullSeen: array [0 .. RUNNERS - 1] of Boolean;
    { Steps the lead chart can show: the ring is written every step by every
      runner, so this does not depend on how full the ribbons happen to be. }
    ChSteps: Integer;
    { Sign of the gap for the three pairs (A/B, A/C, B/C) on the previous step,
      so a flip while stepping is an overtake and can be counted once. }
    Sign3: array [0 .. 2] of Integer;

    FTrackW: Single;
    FTrackH: Single;
    FTrackReady: Boolean;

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
    FSpeed: Single;
    FSpread: Single;
    FDrawMs: Double;

    procedure EnsureAssets;
    function AssetFile: string;
    procedure BuildOrbRaster(var RA: TMRaster; const AW, AH: Integer);
    procedure BuildTrack(const ABox: TDERect);
    procedure StartRunner(const AIndex: Integer);
    procedure ResetAll;
    procedure StepAll(const Ctx: TDemoContext; const ACap, ASpeed,
      ASpread: Single);
    procedure ReadRunner(const AIndex: Integer);
    function PaceOf(const AIndex, AStep: Integer; const ASpeed,
      ASpread: Single): Double;
    function RunnerDistAt(const AIndex, ABack: Integer): Single;
    procedure UpdateCrossings;
    function HueOf(const AIndex: Integer): TDEColor;
    function TagOf(const AIndex: Integer): string;
    procedure DrawRibbon(D: TDrawEngine; const AIndex: Integer);
    procedure DrawHeads(D: TDrawEngine);
    procedure DrawStage(D: TDrawEngine; const Rc: TDERect);
    procedure DrawLead(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_295_PackRaceLabForm = class(TForm)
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
    FScene: TRaceScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _295_PackRaceLabForm: T_295_PackRaceLabForm;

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

function WithAlpha(const A: TDEColor; const Alpha: Single): TDEColor;
begin
  Result := C(A[0], A[1], A[2], EnsureRange(Alpha, 0, 1));
end;

{ Opaque colour interpolation.  A translucent tail that fades with alpha cannot
  be drawn as per sample quads: two quads that overlap by half a pixel blend
  twice and every join turns into a bright rung.  Mixing towards the panel
  colour gives the same fade on a flat background and stays opaque, so the
  overlap is invisible. }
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
  Result.CardRow := RectV2(Result.Content[0, 0],
    Result.StageCell[1, 1] + GUTTER, Result.Content[1, 0],
    Result.Content[1, 1]);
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

constructor TRaceScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_295_PackRaceLab';
  Meta.Title := 'PACK RACE';
  Meta.Subtitle :=
    'three recorders on one track: the chart is who leads, and a crossing is an overtake';
  Meta.Description :=
    'three Z.BulletMovementEngine runners -> three history windows -> per runner ribbon -> lead curves';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, ' px/s');
  SetLiveParamSpec(2, 'SPREAD', SPREAD_MIN, SPREAD_MAX, SPREAD_DEF, '');
  PhaseCount := 1;

  FTrack := TV2L.Create;
  Raster := TMRaster.Create;
  Slot := TRasterSlot.Create;

  for I := 0 to RUNNERS - 1 do
    begin
      R[I].Mover := TOrbMover.Create;
      R[I].Mover.P := Vec2(0, 0);
      R[I].Mover.A := 0;
      R[I].Engine := TBulletMovementEngine.Create;
      R[I].Engine.OnInterface := R[I].Mover;
      R[I].Engine.MaxStepHistoryNum := CAP_DEF;
      R[I].Engine.OperationMode := bmmBulletMovementPath;
      R[I].N := 0;
      R[I].Dist := 0;
      R[I].LastStep := 0;
      R[I].Laps := 0;
      R[I].Inside := True;
      R[I].Hue := HueOf(I);
      R[I].Tag := TagOf(I);
      FullSeen[I] := False;
    end;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'GAP to pack mean (px)';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('a');
  FChart.Data.AddColumn('b');
  FChart.Data.AddColumn('c');
  { smooth=false: a spline through 1/60 s samples overshoots where a comet
    surges, and a clipped overshoot reads as a broken curve. }
  FChart.AddSeries('line', 'i', 'a',
    'smooth=false;linewidth=2.4;marker=none').Name := 'A phase 0';
  FChart.AddSeries('line', 'i', 'b',
    'smooth=false;linewidth=2.4;marker=none').Name := 'B phase 2';
  FChart.AddSeries('line', 'i', 'c',
    'smooth=false;linewidth=2.4;marker=none').Name := 'C phase 4';
  FChartOk := False;
  FChartError := '';
  FChartRows := 0;

  StepIndex := 0;
  NMin := 0;
  FCap := CAP_DEF;
  FSpritePx := 34;
  FSpeed := SPEED_DEF;
  FSpread := SPREAD_DEF;
  LeadMax := 0;
  CrossWin := 0;
  CrossTotal := 0;
  SeenFull := False;
  FTrackReady := False;
  FTrackW := 0;
  FTrackH := 0;
end;

destructor TRaceScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to RUNNERS - 1 do
    begin
      R[I].Engine.Free;
      R[I].Mover.Free;
    end;
  FChart.Free;
  Slot.Free;
  Raster.Free;
  FTrack.Free;
  inherited;
end;

function TRaceScene.HueOf(const AIndex: Integer): TDEColor;
begin
  case AIndex of
    0:
      Result := C(0.26, 0.76, 1.00, 1);
    1:
      Result := C(0.45, 0.95, 0.55, 1);
  else
    Result := C(1.00, 0.72, 0.28, 1);
  end;
end;

function TRaceScene.TagOf(const AIndex: Integer): string;
begin
  case AIndex of
    0:
      Result := 'A';
    1:
      Result := 'B';
  else
    Result := 'C';
  end;
end;

function TRaceScene.AssetFile: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + Meta.FileBase + ASSET_ORB;
end;

procedure TRaceScene.BuildOrbRaster(var RA: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, CY, DX, DY, Dist, Halo, Core, Alpha: Single;
begin
  if RA = nil then
      Exit;
  RA.SetSize(AW, AH);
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
            RA.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        { White hot core in a soft halo.  The hue is painted by the scene, so
          one asset serves all three runners. }
        Core := Power(MaxF(0, 1 - Dist / 0.30), 2.0);
        Halo := Power(MaxF(0, 1 - Dist), 2.6) * 0.62;
        Alpha := EnsureRange(Core + Halo, 0, 1);
        RA.Pixel[X, Y] := RColor(255, ClampByte(Round(206 + 46 * Core)),
          ClampByte(Round(176 + 66 * Core)), ClampByte(Round(Alpha * 255)));
      end;
  RA.ReadyBits;
end;

procedure TRaceScene.EnsureAssets;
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

{ A closed rounded track walked by arc length.  The perimeter is known, so the
  length of a tail can be planned: at 640 px/s a 54 sample window is about
  580 px of track against roughly 1700 px per lap. }
procedure TRaceScene.BuildTrack(const ABox: TDERect);
var
  W, H, CX, CY, Rad, NB, NV, Q, Perim, S, A: Single;
  Cnt, J: Integer;
  P: TVec2;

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

  W := MaxF(W - FSpritePx * 2.2, 80);
  H := MaxF(H - FSpritePx * 2.2, 60);
  Rad := EnsureRange(MinF(W, H) * 0.34, 8, MinF(W, H) * 0.49);
  NB := W - 2 * Rad;
  NV := H - 2 * Rad;
  Q := Pi * Rad * 0.5;
  Perim := 2 * NB + 2 * NV + 4 * Q;
  if Perim < 40 then
      Exit;

  FTrack.Clear;
  Cnt := Ceil(Perim / 2.0);
  for J := 0 to Cnt - 1 do
    begin
      S := J * Perim / Cnt;
      P := PointAt(S);
      FTrack.Add(P[0] + CX, P[1] + CY);
    end;
  FTrack.Add(PointAt(0)[0] + CX, PointAt(0)[1] + CY);

  FTrackW := ABox[1, 0] - ABox[0, 0];
  FTrackH := ABox[1, 1] - ABox[0, 1];
  FTrackReady := True;
end;

function TRaceScene.PaceOf(const AIndex, AStep: Integer; const ASpeed,
  ASpread: Single): Double;
begin
  case AIndex of
    0:
      Result := ASpeed * (1 + AMP_A * ASpread *
        Sin(2 * Pi * AStep / PACE_PERIOD + PHASE_A));
    1:
      Result := ASpeed * (1 + AMP_B * ASpread *
        Sin(2 * Pi * AStep / PACE_PERIOD + PHASE_B));
  else
    Result := ASpeed * (1 + AMP_C * ASpread *
      Sin(2 * Pi * AStep / PACE_PERIOD + PHASE_C));
  end;
end;

procedure TRaceScene.StartRunner(const AIndex: Integer);
begin
  if (FTrack = nil) or (FTrack.Count < 3) then
      Exit;
  R[AIndex].Mover.P := FTrack[0]^;
  R[AIndex].Engine.Start(FTrack);
  Inc(R[AIndex].Laps);
end;

{ A full reset is the only place the ribbon is emptied: a lap wrap on its own
  must not touch it, the stage tail is continuous across laps. }
procedure TRaceScene.ResetAll;
var
  I: Integer;
begin
  StepIndex := 0;
  for I := 0 to RUNNERS - 1 do
    begin
      R[I].Dist := 0;
      R[I].LastStep := 0;
      R[I].Laps := 0;
      R[I].N := 0;
      FullSeen[I] := False;
      StartRunner(I);
    end;
  CrossWin := 0;
  CrossTotal := 0;
  LeadMax := 0;
  Sign3[0] := 0;
  Sign3[1] := 0;
  Sign3[2] := 0;
  FStarted := False;
end;

procedure TRaceScene.StepAll(const Ctx: TDemoContext; const ACap, ASpeed,
  ASpread: Single);
var
  DT, V: Double;
  I, K: Integer;
  Started: Boolean;
begin
  FCap := Round(ACap);
  for I := 0 to RUNNERS - 1 do
      R[I].Engine.MaxStepHistoryNum := FCap;
  for I := 0 to RUNNERS - 1 do
      R[I].Engine.RollSpeed := ROLL_DPS;

  if not FStarted then
    begin
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for K := 0 to 89 do
        begin
          for I := 0 to RUNNERS - 1 do
            begin
              Started := R[I].Engine.Active;
              if not Started then
                begin
                  StartRunner(I);
                end;
              V := PaceOf(I, StepIndex, ASpeed, ASpread);
              R[I].LastStep := V * STEP_DT;
              R[I].Dist := R[I].Dist + V * STEP_DT;
              R[I].Ring[StepIndex mod RING_BUF] := R[I].Dist;
              R[I].Engine.MoveSpeed := V;
              R[I].Engine.Progress(STEP_DT);
              { One ribbon sample per simulation step, not per painted frame:
                the auto run paints three frames but simulates hundreds of
                steps, and the tail has to follow the simulation. }
              ReadRunner(I);
              if (FCap > 0) and (R[I].N >= FCap) then
                  FullSeen[I] := True;
            end;
          Inc(StepIndex);
          UpdateCrossings;
        end;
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
      { All three engines take the same step at the same instant, so their rings
        share one index and the lead curve compares like with like. }
      for I := 0 to RUNNERS - 1 do
        begin
          if not R[I].Engine.Active then
              StartRunner(I);
          V := PaceOf(I, StepIndex, ASpeed, ASpread);
          R[I].LastStep := V * STEP_DT;
          R[I].Dist := R[I].Dist + V * STEP_DT;
              R[I].Ring[StepIndex mod RING_BUF] := R[I].Dist;
          R[I].Engine.MoveSpeed := V;
          R[I].Engine.Progress(STEP_DT);
          ReadRunner(I);
          if (FCap > 0) and (R[I].N >= FCap) then
              FullSeen[I] := True;
        end;
      Inc(StepIndex);
      UpdateCrossings;
      FAcc := FAcc - STEP_DT;
      Inc(K);
    end;
end;

{ The engine restarts its own recorder every time a runner completes a lap, so
  right after a wrap its list holds only a few nodes and a tail copied straight
  from it would blink short.  The stage therefore keeps its own continuous
  ribbon: one new head sample per step, oldest dropped.  The track is closed and
  sample zero is the start point, so the seam is exact - no jump at the wrap. }
procedure TRaceScene.ReadRunner(const AIndex: Integer);
var
  P: TBulletMovementStepHistory.POrderStruct;
  Guard, J, Cap: Integer;
  Newest: TVec2;
  NewAngle: Single;
  Found: Boolean;
begin
  Newest := Vec2(0, 0);
  NewAngle := 0;
  Found := False;
  P := R[AIndex].Engine.StepHistory.Current;
  Guard := 0;
  while (P <> nil) and (Guard < 4096) do
    begin
      Newest := P^.Data.Position;
      NewAngle := P^.Data.Angle;
      Found := True;
      Inc(Guard);
      P := P^.Next;
    end;
  if not Found then
      Exit;

  { A wrap may hand the same node twice; appending it again would only add a
    zero-length segment, so the tail is left alone. }
  if (R[AIndex].N > 0) and
     (Abs(R[AIndex].Sample[R[AIndex].N - 1][0] - Newest[0]) < 0.01) and
     (Abs(R[AIndex].Sample[R[AIndex].N - 1][1] - Newest[1]) < 0.01) then
    begin
      R[AIndex].Head := Newest;
      Exit;
    end;

  Cap := FCap;
  if Cap < 2 then
      Cap := 2;
  if Cap > MAX_SAMPLES then
      Cap := MAX_SAMPLES;
  if R[AIndex].N >= Cap then
    begin
      for J := 0 to Cap - 2 do
        begin
          R[AIndex].Sample[J] := R[AIndex].Sample[J + 1];
          R[AIndex].Angle[J] := R[AIndex].Angle[J + 1];
        end;
      R[AIndex].N := Cap - 1;
    end;
  R[AIndex].Sample[R[AIndex].N] := Newest;
  R[AIndex].Angle[R[AIndex].N] := NewAngle;
  Inc(R[AIndex].N);
  R[AIndex].Head := Newest;
end;

function TRaceScene.RunnerDistAt(const AIndex, ABack: Integer): Single;
var
  Abs: Integer;
begin
  Abs := StepIndex - 1 - ABack;
  if Abs < 0 then
      Result := 0
  else
      Result := R[AIndex].Ring[Abs mod RING_BUF];
end;

{ Two comets swap places when the sign of their gap changes between two steps.
  All three pairs are tracked while stepping, so the running total survives the
  window sliding past the moment of the pass. }
procedure TRaceScene.UpdateCrossings;
const
  PA: array [0 .. 2] of Integer = (0, 0, 1);
  PB: array [0 .. 2] of Integer = (1, 2, 2);
var
  Pair, S: Integer;
begin
  for Pair := 0 to 2 do
    begin
      if R[PA[Pair]].Dist < R[PB[Pair]].Dist then
          S := -1
      else if R[PA[Pair]].Dist > R[PB[Pair]].Dist then
          S := 1
      else
          S := 0;
      if (S <> 0) and (Sign3[Pair] <> 0) and (S <> Sign3[Pair]) then
          Inc(CrossTotal);
      if S <> 0 then
          Sign3[Pair] := S;
    end;
end;

{ Each runner is drawn on its own lane: a lateral offset of a few pixels only.
  The path, the arc length and every distance stay exactly the same - the offset
  is a display channel, the way a running track gives each athlete a lane, so
  three tails that are seconds apart do not hide inside each other. }
procedure TRaceScene.DrawRibbon(D: TDrawEngine; const AIndex: Integer);
var
  I, N: Integer;
  T, Lane, W0, W1, DX, DY, Len, NX, NY, TX, TY, Lap: Single;
  Quad: TArrayVec2;
  Tmp: TVec2;
  Hue: TDEColor;
begin
  N := R[AIndex].N;
  if N < 2 then
      Exit;
  Hue := R[AIndex].Hue;
  Lane := (AIndex - 1) * LANE_PX;
  SetLength(Quad, 4);
  for I := 1 to N - 1 do
    begin
      T := I / (N - 1);
      W0 := (2.0 + 5.0 * ((I - 1) / (N - 1))) * 0.5;
      W1 := (2.0 + 5.0 * T) * 0.5;

      DX := R[AIndex].Sample[I][0] - R[AIndex].Sample[I - 1][0];
      DY := R[AIndex].Sample[I][1] - R[AIndex].Sample[I - 1][1];
      Len := Sqrt(DX * DX + DY * DY);
      if Len < 0.001 then
          Continue;
      NX := -DY / Len;
      NY := DX / Len;
      TX := DX / Len;
      TY := DY / Len;

      { Each segment is stretched by half a pixel at both ends.  Two quads that
        only share an edge leave a one pixel dark line at every join, because
        the edges are anti aliased against the background; a small overlap turns
        the tail back into one band. }
      Lap := 0.6;

      Quad[0] := Vec2(R[AIndex].Sample[I - 1][0] - TX * Lap + NX * (Lane + W0),
        R[AIndex].Sample[I - 1][1] - TY * Lap + NY * (Lane + W0));
      Quad[1] := Vec2(R[AIndex].Sample[I][0] + TX * Lap + NX * (Lane + W1),
        R[AIndex].Sample[I][1] + TY * Lap + NY * (Lane + W1));
      Quad[2] := Vec2(R[AIndex].Sample[I][0] + TX * Lap + NX * (Lane - W1),
        R[AIndex].Sample[I][1] + TY * Lap + NY * (Lane - W1));
      Quad[3] := Vec2(R[AIndex].Sample[I - 1][0] - TX * Lap + NX * (Lane - W0),
        R[AIndex].Sample[I - 1][1] - TY * Lap + NY * (Lane - W0));

      { Z.DrawEngine queues a polygon only when PolygonArea, which is the signed
        shoelace sum, reaches FMinimize_Metric.  A clockwise quad is therefore
        dropped in silence, so the winding is normalised here. }
      if PolygonArea(Quad) < 0 then
        begin
          Tmp := Quad[1];
          Quad[1] := Quad[3];
          Quad[3] := Tmp;
        end;

      { Opaque colour mixed towards the panel instead of a translucent one.  Two
        overlapping translucent quads composite twice and leave a bright ladder
        along the tail; an opaque mix cannot, because the second layer simply
        covers the first with the same colour.  The fade is unchanged: at the
        tail the hue sits almost on the panel colour, at the head it is the
        pure hue. }
      D.FillPolygon(Quad, MixColor(PanelColor, Hue, 0.16 + 0.84 * T));
    end;
end;

procedure TRaceScene.DrawHeads(D: TDrawEngine);
var
  I, K: Integer;
  Half, Lane, DX, DY, Len, NX, NY, HX, HY: Single;
  Bmp: TBitmap;
  Sour: TDERect;
  Hue: TDEColor;
begin
  Bmp := Slot.BitmapOf(Raster);
  if Bmp = nil then
      Exit;
  Sour := RectV2(0, 0, Raster.Width, Raster.Height);

  for I := 0 to RUNNERS - 1 do
    begin
      if R[I].N < 1 then
          Continue;
      Hue := R[I].Hue;
      Lane := (I - 1) * LANE_PX;

      { The head has to sit on the same lane as its tail: the normal comes from
        the last segment, so head and ribbon cannot drift apart. }
      NX := 0;
      NY := 0;
      if R[I].N >= 2 then
        begin
          DX := R[I].Sample[R[I].N - 1][0] - R[I].Sample[R[I].N - 2][0];
          DY := R[I].Sample[R[I].N - 1][1] - R[I].Sample[R[I].N - 2][1];
          Len := Sqrt(DX * DX + DY * DY);
          if Len > 0.001 then
            begin
              NX := -DY / Len;
              NY := DX / Len;
            end;
        end;
      HX := R[I].Head[0] + NX * Lane;
      HY := R[I].Head[1] + NY * Lane;

      { Nested ellipses stand in for a radial gradient: the engine fills a flat
        colour, and one flat disc would read as a painted ring, not light. }
      for K := 3 downto 1 do
        begin
          Half := FSpritePx * (0.34 + 0.17 * K);
          D.FillEllipse(RectV2(HX - Half, HY - Half, HX + Half, HY + Half),
            WithAlpha(Hue, 0.085));
        end;
      Half := FSpritePx * 0.5;
      D.DrawPicture(Bmp, Sour, RectV2(HX - Half, HY - Half, HX + Half,
        HY + Half), R[I].Angle[R[I].N - 1], 0.95);
      { A hue dot in the middle of the white body: when two heads overlap for a
        moment, the colour still says which one is which. }
      D.FillEllipse(RectV2(HX - 4, HY - 4, HX + 4, HY + 4), Hue);
      TextAt(D, HX + FSpritePx * 0.55, HY - FSpritePx * 0.95, 30, R[I].Tag, 11,
        Hue);
    end;
end;
procedure TRaceScene.DrawStage(D: TDrawEngine; const Rc: TDERect);
var
  Box: TDERect;
  W, H, GX, GY, VX, VY: Single;
  I, K, Best: Integer;
  Half: Single;
  Order: array [0 .. RUNNERS - 1] of Integer;
begin
  CellChrome(D, Rc, VioletColor, '01', 'PACK RACE',
    'three recorders, one track, one hue each: the order keeps changing');
  Box := CellBoxOf(Rc);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 80) or (H < 120) then
      Exit;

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

  if FTrackReady and (FTrack.Count > 2) then
    begin
      I := 0;
      while I + 2 < FTrack.Count do
        begin
          VX := FTrack[I]^[0];
          VY := FTrack[I]^[1];
          D.DrawLine(Vec2(VX, VY), Vec2(FTrack[I + 2]^[0], FTrack[I + 2]^[1]),
            C(0.35, 0.50, 0.70, 0.22), 1);
          Inc(I, 3);
        end;
    end;

  { Ribbons are drawn back to front: the trailing comet first, the leader last,
    so the leading ribbon is never hidden under a slower one.  Three runners is
    few enough for a selection sort written out on the spot. }
  for I := 0 to RUNNERS - 1 do
      Order[I] := I;
  for I := 0 to RUNNERS - 2 do
    for K := I + 1 to RUNNERS - 1 do
      if R[Order[K]].Dist < R[Order[I]].Dist then
        begin
          Best := Order[I];
          Order[I] := Order[K];
          Order[K] := Best;
        end;
  for I := 0 to RUNNERS - 1 do
      DrawRibbon(D, Order[I]);
  DrawHeads(D);

  if NMin > 0 then
    begin
      Half := FSpritePx * 0.5;
      for I := 0 to RUNNERS - 1 do
        begin
          R[I].Inside := R[I].N > 0;
          for K := 0 to R[I].N - 1 do
            if (R[I].Sample[K][0] - Half < Box[0, 0]) or
              (R[I].Sample[K][0] + Half > Box[1, 0]) or
              (R[I].Sample[K][1] - Half < Box[0, 1]) or
              (R[I].Sample[K][1] + Half > Box[1, 1]) then
              begin
                R[I].Inside := False;
                Break;
              end;
        end;
    end;

  { Three entry legend instead of a colour ramp: the hues name the runners. }
  GX := Box[0, 0];
  GY := Box[1, 1] - 22;
  for I := 0 to RUNNERS - 1 do
    begin
      D.FillBox(RectV2(GX, GY + 3, GX + 10, GY + 13), R[I].Hue);
      TextAt(D, GX + 15, GY, 150, Format('%s  %.0f px/s', [R[I].Tag,
        PaceStep[I] * 60]), 10, InkColor);
      GX := GX + 170;
    end;
end;

procedure TRaceScene.DrawLead(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M, K: Integer;
  Diag: string;
  Clock: TStopwatch;
  DMean: array [0 .. MAX_SAMPLES - 1] of Single;
  Val: Single;
begin
  CellChrome(D, Rc, AccentColor, '02', 'LEAD TRACK',
    'measured distance minus the pack mean; where two curves cross, one overtook');
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  M := ChSteps;
  if M < 4 then
    begin
      TextCenter(D, Plot, 'collecting the three windows', 12, MutedColor);
      Exit;
    end;

  for I := 0 to M - 1 do
    begin
      { Index 0 is the oldest sample in the window, so time runs left to right
        and the head is the right hand edge.  The three curves are plotted
        against the pack mean, not against the last place: with the minimum as
        the zero line a curve can only touch zero, and nothing ever crosses. }
      DMean[I] := 0;
      for K := 0 to RUNNERS - 1 do
          DMean[I] := DMean[I] + RunnerDistAt(K, M - 1 - I);
      DMean[I] := DMean[I] / RUNNERS;
    end;

  for I := 0 to M - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      Val := RunnerDistAt(0, M - 1 - I) - DMean[I];
      FChart.Data.SetNumber('a', I, Val);
      Val := RunnerDistAt(1, M - 1 - I) - DMean[I];
      FChart.Data.SetNumber('b', I, Val);
      Val := RunnerDistAt(2, M - 1 - I) - DMean[I];
      FChart.Data.SetNumber('c', I, Val);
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
    Format('%d steps  /  spread %.0f px  /  %d crossings in view', [M, LeadMax,
    CrossWin]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    'a crossing is a place on the track, not a speed spike: the tails say the same',
    10, MutedColor);
  if CountStr(Diag, 'valid=false') > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TRaceScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
begin
  StatCard(D, ColumnRect(Rc, 0, 4, CARD_GUTTER),
    'SPREAD', Format('%.0f px', [LeadMax]),
    'first to last place, in track pixels', AccentColor);
  StatCard(D, ColumnRect(Rc, 1, 4, CARD_GUTTER),
    'XING', IntToStr(CrossTotal),
    Format('%d inside this window', [CrossWin]), AmberColor);
  StatCard(D, ColumnRect(Rc, 2, 4, CARD_GUTTER),
    'LAPS', Format('%d / %d / %d', [R[0].Laps, R[1].Laps, R[2].Laps]),
    'closed laps completed by A / B / C', GreenColor);
  StatCard(D, ColumnRect(Rc, 3, 4, CARD_GUTTER),
    'FRAME', Format('%.1f ms', [FDrawMs]),
    Format('chart %.1f ms, %d series', [FChartMs, FChart.SeriesCount]),
    PinkColor);
end;

function TRaceScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay: TPageLayout;
  Box: TDERect;
  Ok: Boolean;
  Diag, S: string;
  I: Integer;
begin
  Ok := True;
  S := '';
  for I := 0 to RUNNERS - 1 do
      S := S + BoolToStr(FullSeen[I], True) + ' ';
  ALog.Add(Format('race:engine a=%d b=%d c=%d cap=%d seen=%s', [R[0].N, R[1].N,
    R[2].N, FCap, Trim(S)]));
  ALog.Add(Format('race:pace a=%.2f b=%.2f c=%.2f px/step speed=%.0f spread=%.2f',
    [PaceStep[0], PaceStep[1], PaceStep[2], FSpeed, FSpread]));
  ALog.Add(Format('race:lead max=%.1f px  dist=%.0f/%.0f/%.0f', [LeadMax,
    R[0].Dist, R[1].Dist, R[2].Dist]));
  ALog.Add(Format('race:cross window=%d total=%d', [CrossWin, CrossTotal]));
  ALog.Add(Format('race:inside a=%s b=%s c=%s', [BoolToStr(R[0].Inside, True),
    BoolToStr(R[1].Inside, True), BoolToStr(R[2].Inside, True)]));
  ALog.Add(Format('race:rows nmin=%d chsteps=%d chartrows=%d', [NMin, ChSteps,
    FChartRows]));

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

  for I := 0 to RUNNERS - 1 do
    if not FullSeen[I] then
      begin
        ALog.Add('race:fail recorder ' + R[I].Tag +
          ' never filled its window');
        Ok := False;
      end;
  { A chart drawn from fewer steps than a window would hide the very overtakes
    it exists to show, so the page refuses to call itself done too early. }
  if ChSteps < 20 then
    begin
      ALog.Add(Format('race:fail only %d steps of lead history', [ChSteps]));
      Ok := False;
    end;
  for I := 0 to RUNNERS - 1 do
    if not R[I].Inside then
      begin
        ALog.Add('race:fail runner ' + R[I].Tag + ' left the stage box');
        Ok := False;
      end;
  { The overtakes have to happen inside the window that is on screen.  Counting
    only the running total would let start up jitter pass for a race. }
  if CrossWin < 2 then
    begin
      ALog.Add(Format('race:fail only %d overtakes inside the window',
        [CrossWin]));
      Ok := False;
    end;
  if FChart.SeriesCount <> RUNNERS then
    begin
      ALog.Add('race:fail chart does not hold three series');
      Ok := False;
    end;
  if (CountStr(Diag, 'valid=true') < RUNNERS) or
    (CountStr(Diag, 'valid=false') > 0) then
    begin
      ALog.Add('race:fail a chart series is not valid');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('race:fail chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('race:state=ok')
  else
      ALog.Add('race:state=fail');
  Result := Ok;
end;

procedure TRaceScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  W, H, Speed, Spread: Single;
  Clock: TStopwatch;
  I, M, K: Integer;
  DTop, DBot: Single;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  FSpritePx := EnsureRange(MinF(W, H) * 0.095, 20, 34);

  if (not FTrackReady) or (Abs(W - FTrackW) > 0.5) or
    (Abs(H - FTrackH) > 0.5) then
    begin
      BuildTrack(Box);
      ResetAll;
    end;

  Speed := Ctx.LiveParam[1];
  Spread := Ctx.LiveParam[2];
  FSpeed := Speed;
  FSpread := Spread;

  Clock := TStopwatch.StartNew;
  StepAll(Ctx, Ctx.LiveParam[0], Speed, Spread);

  NMin := MAX_SAMPLES;
  for I := 0 to RUNNERS - 1 do
    begin
      if R[I].N < NMin then
          NMin := R[I].N;
    end;
  if NMin = MAX_SAMPLES then
      NMin := 0;
  for I := 0 to RUNNERS - 1 do
    if (FCap > 0) and (R[I].N >= FCap) then
        FullSeen[I] := True;
  ChSteps := StepIndex;
  if ChSteps > FCap then
      ChSteps := FCap;
  if ChSteps > MAX_SAMPLES then
      ChSteps := MAX_SAMPLES;

  for I := 0 to RUNNERS - 1 do
      PaceStep[I] := R[I].LastStep;

  { The lead is the distance of each comet minus the smallest of the three, so
    the last runner sits on zero at every step.  Within the window the crossings
    can be recounted from the ring alone, which is the number the caption shows;
    the running total is kept while stepping, so it cannot be lost when the
    window slides past an overtake. }
  LeadMax := 0;
  CrossWin := 0;
  if ChSteps >= 4 then
    begin
      for M := 0 to ChSteps - 1 do
        begin
          DTop := RunnerDistAt(0, M);
          DBot := DTop;
          for I := 1 to RUNNERS - 1 do
            begin
              DTop := MaxF(DTop, RunnerDistAt(I, M));
              DBot := MinF(DBot, RunnerDistAt(I, M));
            end;
          if (DTop - DBot) > LeadMax then
              LeadMax := DTop - DBot;
        end;

      for M := 0 to ChSteps - 2 do
        for I := 0 to RUNNERS - 2 do
          for K := I + 1 to RUNNERS - 1 do
            if ((RunnerDistAt(I, M) - RunnerDistAt(K, M)) *
              (RunnerDistAt(I, M + 1) - RunnerDistAt(K, M + 1))) < 0 then
                Inc(CrossWin);
    end;

  DrawHeader(D, Ctx, '295 RACE', 'PACK RACE',
    'three engines, three recorders, one track: the chart is the running order and its crossings are overtakes',
    'Z.BULLETMOVEMENTENGINE  /  3 RECORDERS', 'ORDER -> INK');

  DrawStage(D, Lay.StageCell);
  DrawLead(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := Clock.Elapsed.TotalMilliseconds;
  DrawFooter(D, Ctx,
    'each ribbon comes from its own recorder; the curves come from accumulated distance, so a crossing is a real pass on the track',
    Format('%.1f ms  /  %d px window  /  %.0f px/s base  /  spread %.2f',
    [FDrawMs, NMin, Speed, Spread]));
end;

procedure TRaceScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

{ ------------------------------- the window -------------------------------- }

procedure T_295_PackRaceLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TRaceScene.Create;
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

procedure T_295_PackRaceLabForm.FormShow(Sender: TObject);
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

procedure T_295_PackRaceLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_295_PackRaceLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_295_PackRaceLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_295_PackRaceLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_295_PackRaceLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_295_PackRaceLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_295_PackRaceLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_295_PackRaceLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_295_PackRaceLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_295_PackRaceLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_295_PackRaceLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_295_PackRaceLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

end.
