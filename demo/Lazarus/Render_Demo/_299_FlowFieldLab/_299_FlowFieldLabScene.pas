unit _299_FlowFieldLabScene;

{ Delphi 13 / FMX demo _299_FlowFieldLab, ported to Lazarus 4.8 + FPC 3.2.2.

  CURL FLOW FIELD
  ---------------
  Value noise -> a full turn of angle -> one Euler step per particle -> a five
  point ring of past positions -> the magnitude of the same noise as colour.
  The left cell is the advected swarm, the right cell is the distribution of the
  magnitude the swarm is coloured by, and the four cards carry the cost of one
  advection, one queue and one flush.

  PORT NOTE 1 - THE FIELD IS SAMPLED, NOT STORED
  ----------------------------------------------
  There is no texture and no precomputed grid anywhere in this demo.  Every
  streak is four thin lines whose end points are noise samples taken in the frame
  that draws them, which is what makes the tick grid a live reading of the field
  rather than a picture of one.

  PORT NOTE 2 - SUB-STEPS, OR THE TRAIL RING FALLS APART
  -----------------------------------------------------
  The original advances the swarm once per repaint.  In a live window that is
  about 60 steps a second and the ring of five samples is a 80 ms streak; in the
  automated capture the frames are 0.9 s apart, the five samples are then 0.9 s
  of travel apart, and the seam test - which drops any segment wider than a
  quarter of the field, because that is a wrap and not a move - rejects nearly
  every segment.  The picture collapses into dots.

  The advection is therefore sub-stepped: the frame delta is split into steps of
  at most 1/60 s, capped at SUB_MAX of them, and the ring is written once per
  sub-step.  A live window and a captured frame now show the same field at the
  same clock, and the number of sub-steps is reported so the frame cost can be
  read against it.

  Live: PARTICLES (swarm size), FIELD ZOOM, FLOW SPEED.
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { The series registry is filled by unit initialisation: naming the series unit
    is what makes 'line' resolvable, and leaving it out is a run time error. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit;

const
  P_MAX = 3000;
  P_MIN = 200;
  P_DEF = 1200;

  { Samples held per particle.  Five points make four segments, which is the
    shortest ring that still reads as a curve rather than a stub. }
  TRAIL_N = 5;

  { The same noise drives the angle and the speed; 1.3 is the top of the speed
    band (0.15 + 1.15), so it is also the scale of the colour ramp. }
  MAG_SCALE = 1.3;
  BINS = 16;

  { A frame may not advance more than this, and never in steps wider than 1/60 s. }
  SUB_DT = 1 / 60;
  SUB_MAX = 8;

  { How much time one ring sample stands for.  Recording a sample per sub-step
    would make the streak's length depend on the frame rate: a live window steps
    once a frame and a capture steps eight times, so the same ring would be 16 ms
    of travel in one and 133 ms in the other.  Gating the ring on a clock hands
    both of them the same 140 ms of history. }
  TRAIL_DT = 0.035;

  ZOOM_MIN = 0.4;
  ZOOM_MAX = 4.0;
  ZOOM_DEF = 1.4;
  SPEED_MIN = 0.2;
  SPEED_MAX = 3.0;
  SPEED_DEF = 1.0;

  { The field tick grid: enough ticks to show the flow, few enough that the
    swarm stays the subject. }
  TICK_COLS = 34;
  TICK_ROWS = 18;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { One advected particle: where it is, how hard the field is pushing it, and the
    last five positions it passed. }
  TFlowParticle = record
    X, Y: Single;
    Mag: Single;
    Trail: array [0 .. TRAIL_N - 1] of TVec2;
    Head: Integer;
  end;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TFlowScene = class(TDemoScene)
  private
    P: array [0 .. P_MAX - 1] of TFlowParticle;
    Live: Integer;
    FZoom: Single;
    FSpeed: Single;

    LastTime: Double;
    RingAcc: Single;
    Substeps: Integer;
    Hist: array [0 .. BINS - 1] of Single;

    AvgMag: Double;
    P95Mag: Double;
    StepMs: Double;
    { Four stages, each with its own paint time and its own flush: see Render. }
    SwarmPaint: Double;
    FlushSwarm: Double;
    ChartPaint: Double;
    FlushChart: Double;
    FlushPage: Double;
    FlushTail: Double;
    FrameMs: Double;
    TrailSegs: Integer;
    TickSegs: Integer;
    TickMs: Double;
    SwarmMs: Double;
    StageW: Single;
    StageH: Single;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    SampleCount: Integer;

    procedure Spawn;
    procedure Step(const Ctx: TDemoContext);
    procedure DrawTicks(D: TDrawEngine; const Box: TDERect;
      const ATime: Double);
    procedure DrawField(D: TDrawEngine; const Box: TDERect; const ATime: Double);
    procedure DrawLegend(D: TDrawEngine; const Box: TDERect);
    procedure DrawSignal(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewFlowFieldScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ Clamp through parameters, never through a cast: in FPC `Single(1)` is a hard
  reinterpretation of the memory at that address, not a conversion, so it reads 0. }
function ClampS(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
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
  Top, StageW_: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW_ := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW_, Result.Content[0, 1] + Top);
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
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ ------------------------------- the field -------------------------------- }

{ A 2D lattice hash.  The field has to be a pure function of its coordinates so
  that a captured frame and a live frame of the same clock are the same picture;
  a random number generator anywhere in here would break that. }
function Hash2(const IX, IY, ASeed: Integer): Single;
var
  H: Cardinal;
begin
  H := Cardinal(IX) * 374761393 + Cardinal(IY) * 668265263 +
    Cardinal(ASeed) * 1274126177;
  H := H xor (H shr 13);
  H := H * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $FFFFFF;
end;

function SmoothT(const T: Single): Single; inline;
begin
  Result := T * T * (3 - 2 * T);
end;

{ Bilinear value noise on the lattice above, faded with the cubic smooth step so
  the field has no visible grid axis to advect along. }
function ValueNoise(const X, Y: Single; const ASeed: Integer): Single;
var
  IX, IY: Integer;
  FX, FY, SX, SY: Single;
  A, B, Cc, Dd: Single;
begin
  IX := Floor(X);
  IY := Floor(Y);
  FX := SmoothT(X - IX);
  FY := SmoothT(Y - IY);
  A := Hash2(IX, IY, ASeed);
  B := Hash2(IX + 1, IY, ASeed);
  Cc := Hash2(IX, IY + 1, ASeed);
  Dd := Hash2(IX + 1, IY + 1, ASeed);
  SX := A + (B - A) * FX;
  SY := Cc + (Dd - Cc) * FX;
  Result := SX + (SY - SX) * FY;
end;

{ Four octaves of the same noise, halving in amplitude and doubling in frequency,
  normalised back to 0..1 so the magnitude band of the page stays meaningful. }
function Fbm(const X, Y: Single; const AOctaves, ASeed: Integer): Single;
var
  I: Integer;
  Amp, Freq, Sum, Norm: Single;
begin
  Amp := 1;
  Freq := 1;
  Sum := 0;
  Norm := 0;
  for I := 0 to AOctaves - 1 do
    begin
      Sum := Sum + ValueNoise(X * Freq, Y * Freq, ASeed + I * 71) * Amp;
      Norm := Norm + Amp;
      Amp := Amp * 0.5;
      Freq := Freq * 2.03;
    end;
  if Norm > 0 then
      Result := Sum / Norm
  else
      Result := 0;
end;

{ The colour ramp of the page: cold still water at one end, hot fast flow at the
  other.  Six stops, interpolated in bytes, so a magnitude and a colour are the
  same number and the histogram on the right explains the picture on the left. }
function Heat(const T: Single): TDEColor;
const
  STOP: array [0 .. 5, 0 .. 2] of Byte = (
    (8, 14, 34), (26, 62, 118), (18, 138, 156),
    (96, 196, 140), (232, 196, 84), (255, 246, 218));
var
  V, F: Single;
  I: Integer;
  R, G, B: Single;
begin
  V := ClampS(T, 0, 1) * 5;
  I := Trunc(V);
  if I > 4 then
      I := 4;
  F := V - I;
  R := STOP[I, 0] + (STOP[I + 1, 0] - STOP[I, 0]) * F;
  G := STOP[I, 1] + (STOP[I + 1, 1] - STOP[I, 1]) * F;
  B := STOP[I, 2] + (STOP[I + 1, 2] - STOP[I, 2]) * F;
  Result := C(R / 255, G / 255, B / 255, 1);
end;

{ -------------------------------- the scene -------------------------------- }

constructor TFlowScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_299_FlowFieldLab';
  Meta.Title := 'CURL FLOW FIELD';
  Meta.Subtitle :=
    'up to three thousand particles advected through the curl of a value noise field';
  Meta.Description :=
    'fbm value noise -> angle field -> euler advection -> five point trail ring -> heat ramp on magnitude';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'PARTICLES', P_MIN, P_MAX, P_DEF, '');
  SetLiveParamSpec(1, 'FIELD ZOOM', ZOOM_MIN, ZOOM_MAX, ZOOM_DEF, 'x');
  SetLiveParamSpec(2, 'FLOW SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');

  for I := 0 to P_MAX - 1 do
    begin
      P[I].X := 0;
      P[I].Y := 0;
      P[I].Mag := 0;
      P[I].Head := 0;
    end;

  { A chart is a feature, not a precondition: built under a guard so a series that
    failed to register costs this cell and not the page. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'MAGNITUDE HISTOGRAM';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=false;linewidth=2.2;marker=none').Name := 'particles';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  FZoom := ZOOM_DEF;
  FSpeed := SPEED_DEF;
  Spawn;
end;

destructor TFlowScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ Every particle starts on the lattice hash, so two runs of the same exe show the
  same field at the same clock and a capture is comparable with a live frame. }
procedure TFlowScene.Spawn;
var
  I, J: Integer;
begin
  for I := 0 to P_MAX - 1 do
    begin
      P[I].X := Hash2(I, 11, 91);
      P[I].Y := Hash2(I, 23, 17);
      P[I].Mag := 0.5;
      P[I].Head := TRAIL_N - 1;
      for J := 0 to TRAIL_N - 1 do
          P[I].Trail[J] := Vec2(P[I].X, P[I].Y);
    end;
  Live := P_MIN;
end;

{ Advection.  The frame delta is split into steps of at most 1/60 s (see the unit
  header): the field is sampled at the zoomed position, stretched to a little over
  a full turn and turned again by the clock so the whole picture drifts instead of
  freezing into a still life.  The magnitude of the same noise becomes the speed
  and, through the ramp, the colour. }
procedure TFlowScene.Step(const Ctx: TDemoContext);
var
  I, K, N: Integer;
  DT, Sub, T, A, Mag: Single;
  DoRecord: Boolean;
  Acc: Single;
begin
  if LastTime <= 0 then
      DT := SUB_DT
  else
      DT := Ctx.Time - LastTime;
  if DT <= 0 then
      DT := SUB_DT;
  { A capture renders frames 0.9 s apart and a live window renders them 0.02 s
    apart.  Neither may advance the swarm by its whole gap: the travel is capped at
    SUB_MAX sub-steps and spent in steps of at most 1/60 s, so the ring always spans
    about 0.13 s of motion and a captured frame is the same kind of picture as a
    live one. }
  if DT > SUB_MAX * SUB_DT then
      DT := SUB_MAX * SUB_DT;

  N := Round(DT / SUB_DT);
  if N < 1 then
      N := 1;
  if N > SUB_MAX then
      N := SUB_MAX;
  Substeps := N;
  Sub := DT / N;

  for K := 1 to N do
    begin
      { Sub-steps walk up to the frame clock, so the last one is exactly the frame
        that is about to be drawn. }
      T := Ctx.Time - (N - K) * Sub;
      Acc := RingAcc + Sub;
      DoRecord := Acc >= TRAIL_DT;
      if DoRecord then
          Acc := 0;
      for I := 0 to Live - 1 do
        begin
          A := Fbm(P[I].X * FZoom * 2.4 + 7.3, P[I].Y * FZoom * 2.4 - 3.1, 3,
            7) * 9.4248 + T * 0.4;
          Mag := 0.15 + 1.15 * Fbm(P[I].X * FZoom * 1.3 - 9.1,
            P[I].Y * FZoom * 1.3 + 4.7, 2, 23);

          P[I].X := P[I].X + Cos(A) * Mag * Sub * 0.55 * FSpeed;
          P[I].Y := P[I].Y + Sin(A) * Mag * Sub * 0.55 * FSpeed;
          if P[I].X < 0 then
              P[I].X := P[I].X + 1
          else if P[I].X > 1 then
              P[I].X := P[I].X - 1;
          if P[I].Y < 0 then
              P[I].Y := P[I].Y + 1
          else if P[I].Y > 1 then
              P[I].Y := P[I].Y - 1;

          P[I].Mag := Mag;
          if DoRecord then
            begin
              P[I].Head := (P[I].Head + 1) mod TRAIL_N;
              P[I].Trail[P[I].Head] := Vec2(P[I].X, P[I].Y);
            end;
        end;
      RingAcc := Acc;
    end;

  LastTime := Ctx.Time;
end;

{ The tick grid is the field itself, sampled: one short stroke per lattice cell,
  pointing where a particle there would be pushed.  It is drawn first and dimly so
  the swarm reads on top of it. }
procedure TFlowScene.DrawTicks(D: TDrawEngine; const Box: TDERect;
  const ATime: Double);
var
  IX, IY: Integer;
  W, H, CX, CY, A, L, NX, NY, AL: Single;
  U, V: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  L := Min(W / TICK_COLS, H / TICK_ROWS) * 0.38;
  AL := 0.22;
  TickSegs := 0;
  for IY := 0 to TICK_ROWS - 1 do
    for IX := 0 to TICK_COLS - 1 do
      begin
        U := (IX + 0.5) / TICK_COLS;
        V := (IY + 0.5) / TICK_ROWS;
        A := Fbm(U * FZoom * 2.4 + 7.3, V * FZoom * 2.4 - 3.1, 3, 7) * 9.4248 +
          ATime * 0.4;
        CX := Box[0, 0] + U * W;
        CY := Box[0, 1] + V * H;
        NX := Cos(A) * L;
        NY := Sin(A) * L;
        Col := C(0.34, 0.55, 0.72, AL);
        D.DrawLine(Vec2(CX - NX, CY - NY), Vec2(CX + NX, CY + NY), Col, 1.0);
        Inc(TickSegs);
      end;
end;

{ The swarm.  The ring is walked from the oldest sample to the head, one segment
  at a time; a jump wider than a quarter of the field is not a move but the
  particle crossing the seam, and joining those two points would paint a ruled
  line across the whole page, so that segment is dropped.  Each segment is
  coloured by the magnitude of the moment it was laid down, which cools the tail
  and heats the head - the ramp is read as a speed, not as decoration. }
procedure TFlowScene.DrawField(D: TDrawEngine; const Box: TDERect;
  const ATime: Double);
var
  I, J, K0, K1: Integer;
  W, H, X, Y, AX, AY, BX, BY, T0, T1: Single;
  Segs: Integer;
  P0: Double;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Segs := 0;

  { The two layers are timed apart: the tick grid is a fixed 600 primitives and the
    swarm scales with PARTICLES, so a slow frame has to say which of them it was. }
  P0 := PerfMs;
  DrawTicks(D, Box, ATime);
  TickMs := PerfMs - P0;
  P0 := PerfMs;

  for I := 0 to Live - 1 do
    begin
      { Oldest first: the tail is the coldest end of the ramp. }
      for J := 0 to TRAIL_N - 2 do
        begin
          K0 := (P[I].Head + 1 + J) mod TRAIL_N;
          K1 := (P[I].Head + 2 + J) mod TRAIL_N;
          AX := P[I].Trail[K0][0];
          AY := P[I].Trail[K0][1];
          BX := P[I].Trail[K1][0];
          BY := P[I].Trail[K1][1];
          if (Abs(BX - AX) > 0.25) or (Abs(BY - AY) > 0.25) then
              Continue;
          { A ring slot that has not been written yet sits exactly on its
            neighbour.  Drawing that as a zero length anti-aliased line paints a
            dot per slot - four thousand of them - and makes the first frames look
            like noise; the segment is skipped instead. }
          if (Abs(BX - AX) * W + Abs(BY - AY) * H) < 0.75 then
              Continue;
          T0 := (J + 1) / (TRAIL_N - 1);
          T1 := (J + 2) / (TRAIL_N - 1);
          D.DrawLine(
            Vec2(Box[0, 0] + AX * W, Box[0, 1] + AY * H),
            Vec2(Box[0, 0] + BX * W, Box[0, 1] + BY * H),
            Heat(P[I].Mag / MAG_SCALE * (0.45 + 0.55 * T1)), 1.3);
          Inc(Segs);
        end;

      X := Box[0, 0] + P[I].X * W;
      Y := Box[0, 1] + P[I].Y * H;
      { A square head at three pixels: at this size the difference to a round dot
        is invisible, and a filled box costs a third of a tessellated ellipse on the
        software renderer this port has to live with. }
      D.FillBox(RectV2(X - 1.5, Y - 1.5, X + 1.5, Y + 1.5),
        Heat(P[I].Mag / MAG_SCALE));
    end;
  TrailSegs := Segs;
  SwarmMs := PerfMs - P0;
end;

{ A ramp bar in the corner of the stage: the picture's colour key, drawn from the
  same Heat() the streaks use, so the key cannot drift away from the picture. }
procedure TFlowScene.DrawLegend(D: TDrawEngine; const Box: TDERect);
const
  LW = 132;
  LH = 7;
  SLICES = 24;
var
  I: Integer;
  Bar, Back: TDERect;
  X0, SliceW: Single;
begin
  if (Box[1, 0] - Box[0, 0]) < LW + 40 then
      Exit;
  Back := RectV2(Box[0, 0] + 8, Box[1, 1] - 40, Box[0, 0] + 8 + LW + 24,
    Box[1, 1] - 8);
  D.FillBox(Back, C(0.02, 0.03, 0.05, 0.85));
  Bar := RectV2(Back[0, 0] + 12, Back[0, 1] + 8, Back[0, 0] + 12 + LW,
    Back[0, 1] + 8 + LH);
  SliceW := LW / SLICES;
  X0 := Bar[0, 0];
  for I := 0 to SLICES - 1 do
    D.FillBox(RectV2(X0 + I * SliceW, Bar[0, 1], X0 + (I + 1) * SliceW,
      Bar[1, 1]), Heat(I / (SLICES - 1)));
  TextAt(D, Bar[0, 0], Bar[1, 1] + 3, LW,
    'still                        fast', 8.5, MutedColor);
end;

{ -------------------------------- the chart -------------------------------- }

procedure TFlowScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B: Integer;
  Sum, S2, Sd: Double;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  { The histogram and the two numbers on the caption come out of one pass over the
    swarm, so the shape and the mean can never disagree. }
  for I := 0 to BINS - 1 do
      Hist[I] := 0;
  Sum := 0;
  S2 := 0;
  for I := 0 to Live - 1 do
    begin
      B := Trunc(P[I].Mag / MAG_SCALE * (BINS - 0.01));
      if B < 0 then
          B := 0;
      if B > BINS - 1 then
          B := BINS - 1;
      Hist[B] := Hist[B] + 1;
      Sum := Sum + P[I].Mag;
      S2 := S2 + P[I].Mag * P[I].Mag;
    end;
  if Live > 0 then
      AvgMag := Sum / Live
  else
      AvgMag := 0;
  if Live > 1 then
      Sd := Sqrt(Max(0, S2 / Live - AvgMag * AvgMag))
  else
      Sd := 0;
  P95Mag := AvgMag + 1.65 * Sd;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if FChart = nil then
    begin
      TextCenter(D, Plot, 'chart unavailable, see the run log', 12, AmberColor);
      Exit;
    end;
  if Live < 2 then
    begin
      TextCenter(D, Plot, 'spawning the swarm', 12, MutedColor);
      Exit;
    end;

  for I := 0 to BINS - 1 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[I]);
    end;
  FChart.Data.RowCount := BINS;
  FChartRows := BINS;
  FChart.ClearReferences;

  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  { Two caption lines, each with a shorter fallback: the window renders this cell
    422 px wide and a sentence that fits the 1600 px page would run under the
    sidebar there, which reads as a clipped caption and is exactly what a page
    must not do. }
  Cap := Format('mean %.3f  /  p95 %.3f  /  %d particles in %d bins',
    [AvgMag, P95Mag, Live, BINS]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('mean %.3f  /  p95 %.3f', [AvgMag, P95Mag]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'colour and reading are the same number';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'the ramp is this histogram';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TFlowScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);
  StageW := Box[1, 0] - Box[0, 0];
  StageH := Box[1, 1] - Box[0, 1];

  DrawHeader(D, Ctx, '299 FLOW', 'CURL FLOW FIELD',
    'value noise, a turn of it, and a thousand short walks through the result');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'ADVECTED PARTICLES',
    'each streak is the last five samples of one particle: direction from the field, colour from its magnitude',
    'four segments per particle, coloured by magnitude');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'FIELD MAGNITUDE',
    'the distribution of the field the trails are coloured by',
    'the distribution behind the colours');

  if (StageW < 60) or (StageH < 60) then
      Exit;

  D.FillBox(Box, C(0.014, 0.021, 0.036, 1));
end;

procedure TFlowScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'SWARM SIZE';
  Values[0] := Format('%d', [Live]);
  Notes[0] := Format('%.2f ms advect  /  %.2f ms paint', [StepMs, SwarmPaint]);
  Accents[0] := AccentColor;

  Labels[1] := 'MEAN FIELD';
  Values[1] := Format('%.3f', [AvgMag]);
  Notes[1] := Format('p95 %.3f  /  zoom %.1fx  /  speed %.1fx', [P95Mag, FZoom,
    FSpeed]);
  Accents[1] := GreenColor;

  { The one number that makes the picture's cost legible: the swarm is drawn with
    cheap primitives, but there are thousands of them and the backend charges per
    primitive, so the flush is the bill and the paint time is only the queue. }
  Labels[2] := 'STAGE COST';
  Values[2] := Format('%.2f ms', [SwarmPaint + FlushSwarm]);
  Notes[2] := Format('%d segments + %d ticks  /  %.2f ms flush', [TrailSegs,
    TickSegs, FlushSwarm]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.2f ms', [FrameMs]);
  Notes[3] := Format('%d frames  /  %d sub-steps  /  +%.1f ms cards',
    [SampleCount, Substeps, FlushTail]);
  Accents[3] := PinkColor;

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

procedure TFlowScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud: string;
  HudW: Single;
  T0: Double;
begin
  Live := Round(ClampS(Ctx.LiveParam[0], P_MIN, P_MAX));
  FZoom := ClampS(Ctx.LiveParam[1], ZOOM_MIN, ZOOM_MAX);
  FSpeed := ClampS(Ctx.LiveParam[2], SPEED_MIN, SPEED_MAX);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  { The frame is flushed stage by stage.  An immediate mode backend charges per
    primitive, so "the frame is slow" is not a diagnosis: the page chrome, the
    swarm and the chart are three very different primitive counts, and this demo
    exists to say which of them the milliseconds went to.  Each stage pays its own
    flush and all four are reported. }
  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  FlushPage := PerfMs - T0;

  Box := CellBoxOf(Lay.StageCell);

  { Advance first, draw second: a frame that drew the seed lattice and then stepped
    would show a picture of where the swarm was before the frame it is labelled with,
    and the first frame would have no trail at all. }
  T0 := PerfMs;
  Step(Ctx);
  StepMs := PerfMs - T0;

  T0 := PerfMs;
  DrawField(D, Box, Ctx.Time);
  DrawLegend(D, Box);
  { A compact reading of what the stage is doing, top left, so the sub-step count
    is visible on the page and not only in the log.  It sits on its own dark plate:
    drawn straight onto the swarm it is unreadable wherever a streak passes. }
  Hud := Format('%d particles  /  %d sub-steps  /  %d segments', [Live, Substeps,
    TrailSegs]);
  HudW := Min(StageW - 20, D.GetTextSize(Hud, 9)[0] * 1.20 + 16);
  D.FillBox(RectV2(Box[0, 0] + 8, Box[0, 1] + 6, Box[0, 0] + 8 + HudW,
    Box[0, 1] + 26), C(0.02, 0.03, 0.05, 0.86));
  TextAt(D, Box[0, 0] + 16, Box[0, 1] + 9, HudW - 16, Hud, 9,
    C(0.62, 0.74, 0.86, 1));
  SwarmPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  FlushSwarm := PerfMs - T0;

  T0 := PerfMs;
  DrawSignal(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  FlushChart := PerfMs - T0;

  { The four stage numbers are summed before the cards are drawn, so the card and
    the footer quote the frame they are drawn on and not the one before it.  The
    cards' own paint and flush are reported separately as the tail. }
  FrameMs := StepMs + FlushPage + SwarmPaint + FlushSwarm + ChartPaint +
    FlushChart;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx, Format('the field is sampled, not stored: %d particles, ' +
    '%d segments, %.2f ms frame', [Live, TrailSegs, FrameMs]));
  D.Flush;
  FlushTail := PerfMs - T0;

  LastTime := Ctx.Time;
  Inc(SampleCount);
end;

procedure TFlowScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TFlowScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('flow:particles live=%d zoom=%.2f speed=%.2f frames=%d',
    [Live, FZoom, FSpeed, SampleCount]));
  ALog.Add(Format('flow:field mean=%.4f p95=%.4f bins=%d', [AvgMag, P95Mag, BINS]));
  ALog.Add(Format('flow:time step=%.3f frame=%.3f total=%.3f', [StepMs, FrameMs,
    FrameMs + FlushTail]));
  ALog.Add(Format('flow:stage page=%.2f paint=%.2f flush=%.2f', [FlushPage,
    SwarmPaint, FlushSwarm]));
  ALog.Add(Format('flow:stage chart paint=%.2f flush=%.2f tail=%.2f',
    [ChartPaint, FlushChart, FlushTail]));
  ALog.Add(Format('flow:trails segments=%d ticks=%d substeps=%d',
    [TrailSegs, TickSegs, Substeps]));
  ALog.Add(Format('flow:paint ticks=%.2f ms (%d) swarm=%.2f ms (%d)',
    [TickMs, TickSegs, SwarmMs, TrailSegs]));
  ALog.Add('chart:render ok=' + BoolToStr(FChartOk, True) +
    Format(' renders=%d', [FChartRenders]));
  if FChart <> nil then
      ALog.Add(Format('chart:rows=%d series=%d', [FChartRows,
        FChart.SeriesCount]))
  else
      ALog.Add('chart:rows=0 series=0 (no chart object) err="' + FChartError + '"');

  if Live < P_MIN then
    begin
      ALog.Add('flow:fail fewer than two hundred particles');
      Ok := False;
    end;
  if AvgMag < 0.2 then
    begin
      ALog.Add(Format('flow:fail the field is nearly still (mean %.3f)', [AvgMag]));
      Ok := False;
    end;
  if TrailSegs <= 0 then
    begin
      ALog.Add('flow:fail no trail segment survived the seam test');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('flow:fail the advection was never measured');
      Ok := False;
    end;
  if FlushSwarm <= 0 then
    begin
      ALog.Add('flow:fail the swarm flush was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('flow:fail the chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('flow:state=ok')
  else
      ALog.Add('flow:state=fail');
  Result := Ok;
end;

function NewFlowFieldScene: TDemoScene;
begin
  Result := TFlowScene.Create;
end;

end.
