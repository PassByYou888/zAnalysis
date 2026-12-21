unit _292_PairTrailLabScene;
{ PAIR TRAILS -- two movement engines, two step recorders, two tails, one chart.

    01 PAIR STAGE   trail A is replayed from recorder A only, trail B from
                    recorder B only.  Different palettes, different plates, and a
                    dashed tether between the two heads that carries the live
                    distance - the tether is what makes "two motions" visible.
    02 PAIR SIGNAL  the heading rate each recorder carried, one line series per
                    channel, on one pair of axes, aligned at the head.

  The whole point of the page is that the two channels do not touch: each one
  owns its engine, its path, its raster and its readback, so no paint routine can
  walk the wrong queue.  One engine with two pictures is explicitly not the
  design - a single TBulletMovementEngine is a single cursor, and sharing it
  would make both tails identical.

  Paths are built in STAGE PIXEL space, not in a normalised box: a normalised box
  squeezed into a wide cell would make one pixel of y count more than one pixel
  of x, so the plotted numbers would describe the cell's aspect ratio instead of
  the motion.  The engine cannot clip either, so the loop amplitude is derived
  from the free space around the sprite and every sample is checked against the
  stage box.

  Assets, written beside the exe on first run and reusable afterwards:
    _292_PairTrailLab_orb_a.png, _292_PairTrailLab_orb_b.png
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
  { Two sprites, two files on purpose: either may be replaced by real artwork
    and the other may stay procedural. }
  ASSET_ORB_A = '_orb_a.png';
  ASSET_ORB_B = '_orb_b.png';
  ORB_TEX = 128;

  { Engine cadence.  Every recorded step is exactly STEP_DT apart, which is what
    lets the chart index its points without carrying a timestamp. }
  STEP_DT = 1 / 60;

  { Degrees per second allowed while turning onto a segment.  Too low a value
    throttles translation as well - the engine will not move until the roll has
    caught up - and the recorded spacing becomes uneven. }
  ROLL_DPS = 180000;

  { The loop: LAPS turns of a Gerono lemniscate, sampled PTS_PER_LAP times.  The
    last point coincides with the first, so a restart is seamless. }
  LAPS = 3;
  PTS_PER_LAP = 600;

  { History slots this page can hold.  The deck cap is a slider, not a hard
    limit of the renderer. }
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
    every step.  The callbacks stay empty because this page samples the recorder
    instead of reacting to every step. }
  TPairMover = class(TCore_InterfacedObject_Intermediate,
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
    readback in its own object is what makes it impossible for the paint code to
    walk the other channel's queue: there is no global "current samples". }
  TPairOrb = class
  public
    Name: string;
    Mover: TPairMover;
    Engine: TBulletMovementEngine;
    Path: TV2L;
    Raster: TMRaster;
    FromFile: Boolean;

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

    { Palette: rim colour for sprites and ribbon, hot colour for the plate. }
    Rim: TDEColor;
    Hot: TDEColor;

    constructor Create(const AName: string; const ARim, AHot: TDEColor);
    destructor Destroy; override;
  end;

  { Content band, then a 61.5 / 38.5 split, then a card row.  All numbers derive
    from the page size, so the page survives the window resize. }
  TPairLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TPairTrailScene = class(TDemoScene)
  private
    FA: TPairOrb;
    FB: TPairOrb;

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

    { Distance between the two heads: the run minimum and maximum are the proof
      that two independent motions are being driven. }
    FSepNow: Single;
    FSepSeenMin: Single;
    FSepSeenMax: Single;

    procedure EnsureAssets;
    procedure BuildOrbRaster(var R: TMRaster; const AW, AH: Integer;
      const ARim, AHot: TDEColor);
    procedure BuildPaths(const ABox: TDERect);
    procedure RestartChannel(O: TPairOrb);
    procedure StepEngines(const Ctx: TDemoContext;
      const ACap, ASpeedA, ASpeedB: Single);
    procedure ReadChannel(O: TPairOrb; const ABox: TDERect);
    procedure DrawTail(D: TDrawEngine; O: TPairOrb);
    procedure DrawPlate(D: TDrawEngine; O: TPairOrb; const ABox: TDERect;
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

function NewPairTrailScene: TDemoScene;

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

{ RColor takes bytes; every channel value on this page is a 0..1 Single first. }
function ClampByte(const V: Integer): Byte;
begin
  if V < 0 then
      Result := 0
  else if V > 255 then
      Result := 255
  else
      Result := V;
end;

{ Straight line blend of two colours, used for the ribbon and for the ramp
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

{ Counts non overlapping occurrences.  Used to read the chart's own diagnostics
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

{ DrawText does not clip, so a caption wider than its cell paints over its
  neighbour instead of wrapping.  Measure first, with the backend's 17 percent
  width under-report corrected, and let the caller pick a shorter wording. }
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

{ Equal columns of a row, with a gutter.  Local because this page is the only
  one that lays four cards out in a single row. }
function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

{ Content band, then a 70 / 30 vertical split.  The stage needs the width for two
  tails; the chart needs a plot area wide enough for two series and a legend. }
function LayoutOf(const AW, AH: Integer): TPairLayout;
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

{ Inner drawing box of a cell: title band on top, caption band at the bottom. }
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

function FormatFloatDot(const AFmt: string; const V: Single): string;
begin
  Result := Format(AFmt, [V]);
end;

{ ------------------------------- the mover -------------------------------- }

function TPairMover.GetBulletPosition: TVec2;
begin
  Result := P;
end;

procedure TPairMover.SetBulletPosition(const Value: TVec2);
begin
  P := Value;
end;

function TPairMover.GetBulletRollAngle: TGeoFloat;
begin
  Result := A;
end;

procedure TPairMover.SetBulletRollAngle(const Value: TGeoFloat);
begin
  A := Value;
end;

procedure TPairMover.StartBulletMovement;
begin
end;

procedure TPairMover.DoneBulletMovement;
begin
end;

procedure TPairMover.StartBulletRoll;
begin
end;

procedure TPairMover.DoneBulletRoll;
begin
end;

procedure TPairMover.StopBullet;
begin
end;

procedure TPairMover.PauseBullet;
begin
end;

procedure TPairMover.ResumeBullet;
begin
end;

procedure TPairMover.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin
end;

procedure TPairMover.BulletProgress(deltaTime: Double);
begin
end;

{ ------------------------------- one channel ------------------------------ }

constructor TPairOrb.Create(const AName: string; const ARim, AHot: TDEColor);
begin
  inherited Create;
  Name := AName;
  Rim := ARim;
  Hot := AHot;

  Mover := TPairMover.Create;
  Mover.P := Vec2(0, 0);
  Mover.A := 0;

  Engine := TBulletMovementEngine.Create;
  Engine.OnInterface := Mover;
  Engine.MaxStepHistoryNum := CAP_DEF;
  Engine.OperationMode := bmmBulletMovementPath;

  Path := TV2L.Create;
  Raster := TMRaster.Create;
  FromFile := False;

  N := 0;
  Head := Vec2(0, 0);
  Inside := True;
  SeenFull := False;
  SeenSpan := 0;
  SeenJitter := 0;
  Restarts := 0;
end;

destructor TPairOrb.Destroy;
begin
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
    'Z.BulletMovementEngine x2 -> two step histories -> afterimage tails + one two series chart';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED A', SPEED_MIN, SPEED_MAX, SPEED_A_DEF, ' px/s');
  SetLiveParamSpec(2, 'SPEED B', SPEED_MIN, SPEED_MAX, SPEED_B_DEF, ' px/s');

  { Warm rim / warm plate for A, cool rim / pale plate for B.  Two palettes that
    cannot be confused at a glance are half of what the page argues. }
  FA := TPairOrb.Create('A', C(0.62, 0.30, 0.86, 1), C(1.00, 0.66, 0.20, 1));
  FB := TPairOrb.Create('B', C(0.16, 0.62, 0.92, 1), C(0.70, 1.00, 0.98, 1));

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'HEADING RATE';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  { Above the plot, not inside it: a 100 px legend inside a 274 px plot would
    sit on top of the curves in the narrow window layout. }
  FChart.Legend.Position := clpTop;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('a');
  FChart.Data.AddColumn('b');

  { Two series over the same index column.  smooth=false on purpose: a spline
    through 1/60 s samples overshoots on the steep segments, and an overshoot
    that leaves the axis range is clipped, which reads as a broken curve.  The
    polyline is the sample sequence. }
  FSeriesA := FChart.AddSeries('line', 'i', 'a',
    'smooth=false;linewidth=2.2;marker=none');
  FSeriesA.Name := 'A heading';
  FSeriesA.Color := C(0.72, 0.46, 0.98, 1);
  FSeriesB := FChart.AddSeries('line', 'i', 'b',
    'smooth=false;linewidth=2.2;marker=none');
  FSeriesB.Name := 'B heading';
  FSeriesB.Color := C(0.34, 0.82, 1.00, 1);

  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartMs := 0;

  FCap := CAP_DEF;
  FSpritePx := 40;
  FSepSeenMin := 1E9;
  FSepSeenMax := 0;
  FSepNow := 0;
  FPathReady := False;
end;

destructor TPairTrailScene.Destroy;
begin
  FChart.Free;
  FB.Free;
  FA.Free;
  inherited;
end;

function OrbFile(const ASuffix: string): string;
begin
  { ArtifactPath resolves against the exe folder and prefixes the exe name, so a
    copied exe finds its pictures beside itself and nowhere else. }
  Result := ArtifactPath(ASuffix);
end;

{ An orb is arithmetic: a hot core, a halo that falls off as a squared radius,
  and a six lobed modulation that reads as rays.  Painted once per channel and
  written beside the exe, where either file may be replaced by real artwork. }
procedure TPairTrailScene.BuildOrbRaster(var R: TMRaster; const AW, AH: Integer;
  const ARim, AHot: TDEColor);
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
        Core := Power(MaxF(0, 1 - Dist / 0.30), 2.3);
        Halo := Power(MaxF(0, 1 - Dist), 1.9) * 0.68;
        Ang := ArcTan2(DY, DX);
        Rays := 0.72 + 0.28 * Power(Abs(Cos(Ang * 3)), 6);
        Alpha := EnsureRange((Core + Halo * Rays) * 1.12, 0, 1);
        Ramp := EnsureRange(Core * 1.5, 0, 1);
        { The rim keeps the channel colour and the core goes towards the channel
          plate colour, which is the same ramp the ribbon uses, so a tail and its
          head read as one object. }
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (ARim[0] + (AHot[0] - ARim[0]) * Ramp))),
          ClampByte(Round(255 * (ARim[1] + (AHot[1] - ARim[1]) * Ramp))),
          ClampByte(Round(255 * (ARim[2] + (AHot[2] - ARim[2]) * Ramp))),
          ClampByte(Round(Alpha * 255)));
      end;
  R.ReadyBits;
end;

procedure TPairTrailScene.EnsureAssets;
var
  F: string;
  Ok: Boolean;
  I: Integer;
  O: TPairOrb;
  Suffix: string;
begin
  if (FA.Raster.Width > 2) and (FB.Raster.Width > 2) then
      Exit;

  for I := 0 to 1 do
    begin
      if I = 0 then
        begin
          O := FA;
          Suffix := ASSET_ORB_A;
        end
      else
        begin
          O := FB;
          Suffix := ASSET_ORB_B;
        end;
      if O.Raster.Width > 2 then
          Continue;

      F := OrbFile(Suffix);
      Ok := False;
      if FileExists(F) then
        begin
          try
            O.Raster.LoadFromFile(F);
            Ok := O.Raster.Width > 2;
          except
            Ok := False;
          end;
        end;
      if not Ok then
        begin
          BuildOrbRaster(O.Raster, ORB_TEX, ORB_TEX, O.Rim, O.Hot);
          try
            O.Raster.SaveToFile(F);
          except
            { A read-only directory must not stop the page from drawing. }
          end;
        end;
      O.FromFile := Ok;
      O.Raster.ReadyBits;
    end;
end;

{ Both paths are built in STAGE PIXEL space: one unit is one pixel on both axes,
  so the chord between two samples is a fair measure of the arc they travelled
  and the numbers on the chart are the numbers on the screen.

  Channel B flies the same geometry but starts a third of a lap later: its path
  array is rotated and closed again, so its own recorder still sees a closed loop
  and a restart continues where B stopped. }
procedure TPairTrailScene.BuildPaths(const ABox: TDERect);
var
  I, N, K, J: Integer;
  T, CX, CY, AX, AY: Single;
  PX, PY: array of Single;
begin
  CX := (ABox[0, 0] + ABox[1, 0]) * 0.5;
  CY := (ABox[0, 1] + ABox[1, 1]) * 0.5;
  AX := (ABox[1, 0] - ABox[0, 0]) * 0.5 - FSpritePx * 0.60 - 6;
  AY := (ABox[1, 1] - ABox[0, 1]) * 0.5 - FSpritePx * 0.60 - 6;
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
procedure TPairTrailScene.RestartChannel(O: TPairOrb);
begin
  if (O.Path = nil) or (O.Path.Count < 3) then
      Exit;
  O.Mover.P := O.Path[0]^;
  O.Engine.Start(O.Path);
  Inc(O.Restarts);
end;

{ Both engines are stepped the same number of times per frame, so the two
  recorders stay on the same clock even though they cover different distances
  per step. }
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
procedure TPairTrailScene.ReadChannel(O: TPairOrb; const ABox: TDERect);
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

  { Every sprite must stay inside the box: the engine cannot clip, so geometry is
    what keeps the page tidy. }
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
  channel cannot borrow the other channel's motion.

  The alpha floor matters: an afterimage under about 0.15 alpha is invisible on
  this background no matter how correct its geometry is, so the ramp starts at
  0.16 and reaches full only at the head. }
procedure TPairTrailScene.DrawTail(D: TDrawEngine; O: TPairOrb);
var
  I: Integer;
  T, Sc, Al, Half, X, Y: Single;
  Sour, Dest: TDERect;
begin
  if (O.N < 1) or (O.Raster.Width < 3) then
      Exit;
  Sour := RectV2(0, 0, O.Raster.Width, O.Raster.Height);

  { Ribbon: the segment colour follows the same ramp as the sprites. }
  if O.N >= 2 then
    for I := 1 to O.N - 1 do
      begin
        T := I / (O.N - 1);
        D.DrawLine(Vec2(O.Samples[I - 1][0], O.Samples[I - 1][1]),
          Vec2(O.Samples[I][0], O.Samples[I][1]),
          WithAlpha(Mix(O.Rim, O.Hot, T), 0.20 + 0.46 * T * T), 2.4);
      end;

  { Afterimages: size and alpha both ramp with age, alpha with a square so the
    tail fades fast and the head keeps a solid presence. }
  for I := 0 to O.N - 2 do
    begin
      T := (I + 1) / O.N;
      Sc := 0.26 + 0.64 * T;
      Al := EnsureRange(0.20 + 0.56 * T * T, 0, 1);
      Half := FSpritePx * Sc * 0.5;
      X := O.Samples[I][0];
      Y := O.Samples[I][1];
      Dest := RectV2(X - Half, Y - Half, X + Half, Y + Half);
      D.DrawPicture(O.Raster, Sour, Dest, O.Angles[I], Al);
    end;

  { Head: the newest sample at full presence. }
  Half := FSpritePx * 0.5;
  D.DrawPicture(O.Raster, Sour, RectV2(O.Head[0] - Half, O.Head[1] - Half,
    O.Head[0] + Half, O.Head[1] + Half), O.Angles[O.N - 1], 1.0);
end;

{ The plate that rides a head, plus a tapering streak through the last few plate
  centres: the plate is a child of the sprite, so it has to smear with it.

  GetTextSize under-reports by roughly 17 percent on this backend, hence the
  1.20 factor before the chip is padded. }
procedure TPairTrailScene.DrawPlate(D: TDrawEngine; O: TPairOrb;
  const ABox: TDERect; const ASpeed: Single);
var
  S: string;
  ChipW, ChipH, CX, CY, GX, GY, QX, QY, T: Single;
  I: Integer;
begin
  S := Format('%s %d px/s', [O.Name, Round(ASpeed)]);
  ChipW := D.GetTextSize(S, 10)[0] * 1.20 + 20;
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
            WithAlpha(O.Rim, 0.10 + 0.26 * T), 2.2);
          GX := QX;
          GY := QY;
        end;
    end;

  D.FillBox(RectV2(CX, CY, CX + ChipW, CY + ChipH), C(0.06, 0.10, 0.16, 0.90));
  D.DrawBox(RectV2(CX, CY, CX + ChipW, CY + ChipH), O.Hot, 1);
  D.DrawText(S, 10, RectV2(CX + 6, CY + 4, CX + ChipW - 4, CY + ChipH - 2),
    InkColor, False);
end;

procedure TPairTrailScene.DrawStage(D: TDrawEngine; const R: TDERect);
var
  Box: TDERect;
  W, H, GX, GY, VX, VY, DX, DY, T, E: Single;
  I: Integer;
  S: string;
begin
  CellChrome(D, R, VioletColor, '01', 'PAIR STAGE',
    'two recorders, two tails: A warm, B cool, nothing shared');
  Box := CellBoxOf(R);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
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

  DrawTail(D, FB);
  DrawTail(D, FA);

  { Tether: the live distance between the two heads.  Dashed on purpose - a solid
    line would read as a route, and this is a measurement, not a path. }
  if (FA.N > 0) and (FB.N > 0) then
    begin
      FSepNow := Dist2(FA.Head, FB.Head);
      if FSepNow > 8 then
        begin
          DX := (FB.Head[0] - FA.Head[0]) / FSepNow;
          DY := (FB.Head[1] - FA.Head[1]) / FSepNow;
          T := 0;
          while T < FSepNow do
            begin
              E := MinF(T + 7, FSepNow);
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

  { DrawText does not clip, so a caption wider than its cell paints over the
    neighbour.  Measure first - with the backend's 17 percent under-report
    corrected - and fall back to the short form when the long one will not fit. }
  S := Format('A %d/%d %.1f px step  /  B %d/%d %.1f px step  /  heads %.0f px apart',
    [FA.N, FCap, FA.StepMean, FB.N, FCap, FB.StepMean, FSepNow]);
  if not FitsText(D, S, 10, R[1, 0] - R[0, 0] - 36) then
      S := Format('A %d/%d %.1f px  /  B %d/%d %.1f px  /  %.0f px apart',
      [FA.N, FCap, FA.StepMean, FB.N, FCap, FB.StepMean, FSepNow]);
  if not FitsText(D, S, 10, R[1, 0] - R[0, 0] - 36) then
      S := Format('A %d  B %d  /  %.0f px apart',
      [FA.N, FB.N, FSepNow]);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    S, 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    'plates read the measured spacing, not the commanded speed', 10, MutedColor);
end;

procedure TPairTrailScene.DrawSignal(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, M, JA, JB: Integer;
  T0: Double;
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

  { Aligned at the head: index 0 is the newest slice of each recorder, so the two
    curves cover the same slice of time even when the windows differ in length
    right after a restart. }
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

  { PerfMs is the only clock fine enough here: Now has a ~15 ms tick, which
    rounds a sub-millisecond chart render to zero and makes the report lie. }
  T0 := PerfMs;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := PerfMs - T0;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('A mean %.0f deg/s   /   B mean %.0f deg/s   /   %.2f ms',
    [FA.TurnMean, FB.TurnMean, FChartMs]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    CaptionFor(D, 'heading stored per sample, differenced; both series share one x axis',
    'heading differenced per sample', R[1, 0] - R[0, 0] - 36), 10, MutedColor);
end;

procedure TPairTrailScene.DrawCards(D: TDrawEngine; const R: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'HISTORY';
  Values[0] := Format('%d / %d', [FA.N, FB.N]);
  Notes[0] := Format('A / B samples, cap %d', [FCap]);
  Accents[0] := AccentColor;
  Labels[1] := 'STEP A';
  Values[1] := Format('%.1f px', [FA.StepMean]);
  Notes[1] := Format('max %.1f, jitter %.2f', [FA.StepMax, FA.SeenJitter]);
  Accents[1] := VioletColor;
  Labels[2] := 'STEP B';
  Values[2] := Format('%.1f px', [FB.StepMean]);
  Notes[2] := Format('max %.1f, jitter %.2f', [FB.StepMax, FB.SeenJitter]);
  Accents[2] := AmberColor;
  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FDrawMs]);
  Notes[3] := Format('chart %.2f ms, %d series', [FChartMs, FChart.SeriesCount]);
  Accents[3] := PinkColor;

  { StatCard needs about 76 px: 14 for the label, 44 for a 30 pt value and 18 for
    the note.  Below that the value is printed outside its own card, so the row
    degrades to one metric per line with the value right aligned. }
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

function TPairTrailScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay, Lay2: TPairLayout;
  Box, Box2: TDERect;
  Ok: Boolean;
  Diag: string;
begin
  Ok := True;
  ALog.Add(Format('pair:engine a cap=%d seen=%d full=%s restarts=%d / b cap=%d seen=%d full=%s restarts=%d',
    [FCap, FA.N, BoolToStr(FA.SeenFull, True), FA.Restarts,
    FCap, FB.N, BoolToStr(FB.SeenFull, True), FB.Restarts]));
  ALog.Add(Format('pair:step a mean=%.2f max=%.2f / b mean=%.2f max=%.2f',
    [FA.StepMean, FA.StepMax, FB.StepMean, FB.StepMax]));
  ALog.Add(Format('pair:jitter a=%.2f b=%.2f', [FA.SeenJitter, FB.SeenJitter]));
  ALog.Add(Format('pair:inside a=%s b=%s',
    [BoolToStr(FA.Inside, True), BoolToStr(FB.Inside, True)]));
  ALog.Add(Format('pair:sep px min=%.1f max=%.1f now=%.1f',
    [FSepSeenMin, FSepSeenMax, FSepNow]));
  ALog.Add(Format('pair:turn a mean=%.1f absmax=%.1f / b mean=%.1f absmax=%.1f deg/s',
    [FA.TurnMean, FA.TurnAbsMax, FB.TurnMean, FB.TurnAbsMax]));
  ALog.Add(Format('pair:asset a_from_file=%s b_from_file=%s tex=%dx%d',
    [BoolToStr(FA.FromFile, True), BoolToStr(FB.FromFile, True),
    FA.Raster.Width, FA.Raster.Height]));
  { Heads and the oldest sample of each channel, in the pixel space the stage
    draws in: the numbers make a screenshot comparable with the report. }
  if (FA.N > 1) and (FB.N > 1) then
      ALog.Add(Format('pair:head a=(%.1f,%.1f) b=(%.1f,%.1f) a0=(%.1f,%.1f) b0=(%.1f,%.1f)',
      [FA.Head[0], FA.Head[1], FB.Head[0], FB.Head[1],
      FA.Samples[0][0], FA.Samples[0][1], FB.Samples[0][0], FB.Samples[0][1]]));
  ALog.Add('chart:rows=' + IntToStr(FChartRows) + ' series=' +
    IntToStr(FChart.SeriesCount));
  Diag := FChart.LastDiagnostics;
  ALog.Add('chart:diag=' + StringReplace(Diag, sLineBreak, ' | ',
    [rfReplaceAll]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));

  Lay := LayoutOf(1600, 900);
  Box := CellBoxOf(Lay.StageCell);
  Lay2 := LayoutOf(1240, 900);
  Box2 := CellBoxOf(Lay2.SignalCell);
  ALog.Add(Format('pair:layout 1600x900 stage=%.0fx%.0f signal=%.0fx%.0f cards=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    Lay.CardRow[1, 1] - Lay.CardRow[0, 1]]));
  ALog.Add(Format('pair:layout 1240x900 stage=%.0fx%.0f signal=%.0fx%.0f',
    [CellBoxOf(Lay2.StageCell)[1, 0] - CellBoxOf(Lay2.StageCell)[0, 0],
    CellBoxOf(Lay2.StageCell)[1, 1] - CellBoxOf(Lay2.StageCell)[0, 1],
    Box2[1, 0] - Box2[0, 0], Box2[1, 1] - Box2[0, 1]]));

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

  { Both recorders must have filled at least once, and neither may read out of
    its box. }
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

{ -------------------------------- the page -------------------------------- }

procedure TPairTrailScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPairLayout;
  Box: TDERect;
  W, H, SpeedA, SpeedB: Single;
  T0: Double;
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

  T0 := PerfMs;
  StepEngines(Ctx, Ctx.LiveParam[0], SpeedA, SpeedB);
  ReadChannel(FA, Box);
  ReadChannel(FB, Box);

  if (FA.N > 0) and (FB.N > 0) then
    begin
      FSepNow := Dist2(FA.Head, FB.Head);
      if FSepNow < FSepSeenMin then
          FSepSeenMin := FSepNow;
      if FSepNow > FSepSeenMax then
          FSepSeenMax := FSepNow;
    end;

  DrawHeader(D, Ctx, '292 PAIR', 'PAIR TRAILS',
    'two pictures, two engines, two recorders: each tail is its own history and neither can borrow the other');

  DrawStage(D, Lay.StageCell);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := PerfMs - T0;
  DrawFooter(D, Ctx,
    'the tether is the live distance between the two heads; each tail replays only its own recorder');
end;

procedure TPairTrailScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

function NewPairTrailScene: TDemoScene;
begin
  Result := TPairTrailScene.Create;
end;

end.
