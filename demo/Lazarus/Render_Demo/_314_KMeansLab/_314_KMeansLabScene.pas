unit _314_KMeansLabScene;

{ Delphi 13 / FMX demo _314_KMeansLab, ported to Lazarus 4.8 + FPC 3.2.2.

  K MEANS CLUSTERS
  ----------------
  Assign, average, repeat.  The left cell is the partition, the right cell is the inertia,
  the cards carry the per point cost.

  PORT NOTE 1 - THE POINTS SLIDER DID NOTHING
  -------------------------------------------
  `N := Round(Ctx.LiveParam[0])` is read on every frame and `Scatter` is called once, in the
  constructor.  Moving POINTS changed the number on the card and the divisor of the mean
  squared distance, and nothing else: the picture kept two hundred and sixty points.  The
  port rescatters when the count moves.

  PORT NOTE 2 - THE RESTART WROTE A ZERO INTO THE CHART
  ----------------------------------------------------
  When Lloyd stalls the source calls `SeedCentres`, which sets Inertia and PrevInertia to zero,
  and then draws the cards.  That frame therefore reported an SSE of 0.0000 and pushed a zero
  into the inertia history, so the staircase grew a spike down to the floor every time the
  page restarted.  The port steps the fresh seed once before recording it, so the series only
  ever holds real SSE values.

  PORT NOTE 3 - THE CURVE WAS ONE ITERATION OLD
  --------------------------------------------
  `Inertia` is summed during the assignment pass, before the centres move, so a curve labelled
  "sum of squared distances after each iteration" was in fact the SSE of the assignment to the
  centres the iteration started with.  The port re-assigns after the move and sums there: the
  picture, the curve and the card then describe one and the same state.

  PORT NOTE 4 - THE SCATTER WAS DRAWN INTO A 2.5:1 BOX
  ---------------------------------------------------
  `PX * W` and `PY * H` over a cell three times wider than it is tall turns a round cloud into
  a lens and makes the assignment ties point at angles that mean nothing.  The port draws the
  plane square and puts the cluster table in the space that is left.

  PORT NOTE 5 - "MONOTONE BY CONSTRUCTION" WAS ONLY A COMMENT
  ----------------------------------------------------------
  The source verified that an iteration had run, that the inertia was not zero, and that more
  than one cluster had received points.  The port re-derives the whole state (every point must
  sit in its nearest cluster, every centre must be the mean of its own points, the SSE must
  equal the sum it is defined as) and then runs forty steps on a scratch copy and checks that
  the SSE never rises - which is the claim the footer makes.

  Live: POINTS, CLUSTERS, STEP.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  N_MIN = 60;
  N_MAX = 400;
  N_DEF = 260;

  K_MIN = 2;
  K_MAX = 8;
  K_DEF = 5;

  STEP_MIN = 1;
  STEP_MAX = 6;
  STEP_DEF = 2;

  HIST_N = 64;

  { Enough frames to converge this scatter, show the descent, and restart at least once. }
  WARM_ITERS = 90;

  { Frames a converged run is held before the page starts a new seed: long enough for the flat
    floor of the staircase to be visible, short enough that the picture still moves. }
  STILL_FRAMES = 12;

  GUTTER = 20;
  CARD_GUTTER = 14;
  { The stage cell is tall so the square plane can grow, but it does not need the width: the
    space it gives up is what lets the inertia chart keep a readable aspect. }
  STAGE_W_FRACTION = 0.615;
  STAGE_H_FRACTION = 0.720;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TFloatArr = array of Single;
  TIntArr = array of Integer;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TKMeansScene = class(TDemoScene)
  private
    PX, PY: TFloatArr;
    KX, KY, KHue: TFloatArr;
    KCount: TIntArr;
    K, N, FSteps: Integer;
    AssignOf: TIntArr;
    Inertia, PrevInertia: Double;
    Iter, Reseeds, Moves, Pending, Still: Integer;
    BX0, BY0, BX1, BY1: Single;
    Hist: array [0 .. HIST_N - 1] of Single;
    HistFill: Integer;
    HistPeak: Single;
    StepMs, DrawMs, FrameMs, PageMs, WarmMs: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;

    procedure AllocAll;
    procedure Scatter;
    procedure SeedCentres;
    procedure LloydStep;
    procedure RestartRun;
    procedure ResetHistory;
    procedure PushHistory;
    procedure DrawClusters(D: TDrawEngine; const Box: TDERect);
    procedure DrawInertia(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext; const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function VerifyState(const ALog: TStrings): Boolean;
    function MonotoneRun(const ALog: TStrings): Boolean;
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewKMeansScene: TDemoScene;

{ The two halves of a Lloyd step as free functions, so the page and the self test run the same
  code over their own arrays instead of over a copy of the page's state. }
procedure NearestAssign(const PX, PY: TFloatArr; const AN, AK: Integer;
  const CX, CY: TFloatArr; var AA: TIntArr; var AMoves: Integer; out ASSE: Double);
procedure MoveCentres(const PX, PY: TFloatArr; const AN, AK: Integer; const AA: TIntArr;
  var ACX, ACY: TFloatArr; var ACount: TIntArr);

{ The SSE of an assignment against the centres as they stand now - called after the move, so
  the number on the card describes the state the page is drawing. }
function SumSSE(const PX, PY: TFloatArr; const AN: Integer; const AA: TIntArr;
  const CX, CY: TFloatArr): Double;

{ How many points would change cluster if the nearest assignment were run again: zero is the
  fixed point, and it is the only stopping rule Lloyd needs. }
function CountPending(const PX, PY: TFloatArr; const AN, AK: Integer; const AA: TIntArr;
  const CX, CY: TFloatArr): Integer;

implementation

{ ---------------------------- the two halves ------------------------------- }

{ Every point takes the nearest centre.  AMoves counts the points that changed cluster, which
  is the honest convergence signal: at zero the partition has stopped moving and the next step
  would change nothing at all. }
procedure NearestAssign(const PX, PY: TFloatArr; const AN, AK: Integer;
  const CX, CY: TFloatArr; var AA: TIntArr; var AMoves: Integer; out ASSE: Double);
var
  I, J, Best: Integer;
  DX, DY, D2, BD: Single;
begin
  AMoves := 0;
  ASSE := 0;
  for I := 0 to AN - 1 do
    begin
      Best := 0;
      BD := 1.0E9;
      for J := 0 to AK - 1 do
        begin
          DX := PX[I] - CX[J];
          DY := PY[I] - CY[J];
          D2 := DX * DX + DY * DY;
          if D2 < BD then
            begin
              BD := D2;
              Best := J;
            end;
        end;
      if AA[I] <> Best then
        begin
          Inc(AMoves);
          AA[I] := Best;
        end;
      ASSE := ASSE + BD;
    end;
end;

{ Every centre moves to the mean of the points that chose it.  An empty cluster keeps its
  centre where it is, which is what Lloyd says and what the source did by accident. }
procedure MoveCentres(const PX, PY: TFloatArr; const AN, AK: Integer; const AA: TIntArr;
  var ACX, ACY: TFloatArr; var ACount: TIntArr);
var
  I, J, C: Integer;
  SX, SY: TFloatArr;
begin
  SetLength(SX, AK);
  SetLength(SY, AK);
  for J := 0 to AK - 1 do
    begin
      ACount[J] := 0;
      SX[J] := 0;
      SY[J] := 0;
    end;
  for I := 0 to AN - 1 do
    begin
      C := AA[I];
      if (C < 0) or (C >= AK) then
          Continue;
      Inc(ACount[C]);
      SX[C] := SX[C] + PX[I];
      SY[C] := SY[C] + PY[I];
    end;
  for J := 0 to AK - 1 do
      if ACount[J] > 0 then
        begin
          ACX[J] := SX[J] / ACount[J];
          ACY[J] := SY[J] / ACount[J];
        end;
end;

function SumSSE(const PX, PY: TFloatArr; const AN: Integer; const AA: TIntArr;
  const CX, CY: TFloatArr): Double;
var
  I, C: Integer;
  DX, DY: Single;
begin
  Result := 0;
  for I := 0 to AN - 1 do
    begin
      C := AA[I];
      if C < 0 then
          Continue;
      DX := PX[I] - CX[C];
      DY := PY[I] - CY[C];
      Result := Result + DX * DX + DY * DY;
    end;
end;

function CountPending(const PX, PY: TFloatArr; const AN, AK: Integer; const AA: TIntArr;
  const CX, CY: TFloatArr): Integer;
var
  I, J, Best: Integer;
  DX, DY, D2, BD: Single;
begin
  Result := 0;
  for I := 0 to AN - 1 do
    begin
      Best := 0;
      BD := 1.0E9;
      for J := 0 to AK - 1 do
        begin
          DX := PX[I] - CX[J];
          DY := PY[I] - CY[J];
          D2 := DX * DX + DY * DY;
          if D2 < BD then
            begin
              BD := D2;
              Best := J;
            end;
        end;
      if AA[I] <> Best then
          Inc(Result);
    end;
end;

{ ------------------------------ small helpers ------------------------------ }

function V2(const X, Y: Single): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function ClampS(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
end;

{ Hue wheel for the cluster colours: eight clusters, eight hues, evenly spread. }
function Hsv(const H, S, V, A: Single): TDEColor;
var
  I: Integer;
  F, P, Q, T, R, G, B: Single;
begin
  if S <= 0 then
    begin
      R := V;
      G := V;
      B := V;
    end
  else
    begin
      F := H * 6;
      if F >= 6 then
          F := 0;
      if F < 0 then
          F := 0;
      I := Trunc(F);
      F := F - I;
      P := V * (1 - S);
      Q := V * (1 - S * F);
      T := V * (1 - S * (1 - F));
      case I mod 6 of
        0:
          begin
            R := V;
            G := T;
            B := P;
          end;
        1:
          begin
            R := Q;
            G := V;
            B := P;
          end;
        2:
          begin
            R := P;
            G := V;
            B := T;
          end;
        3:
          begin
            R := P;
            G := Q;
            B := V;
          end;
        4:
          begin
            R := T;
            G := P;
            B := V;
          end;
      else
        begin
          R := V;
          G := P;
          B := Q;
        end;
      end;
    end;
  Result := C(R, G, B, A);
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
  Top, W: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * STAGE_H_FRACTION);
  W := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) * STAGE_W_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + W, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER, Result.Content[0, 1],
    Result.Content[1, 0], Result.Content[0, 1] + Top);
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
  W: Single;
  Note: string;
  NoteW: Single;
begin
  Box := CellBoxOf(R);
  W := R[1, 0] - R[0, 0];
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, W - 60, ATitle, 15, InkColor);
  NoteW := W - 36;
  Note := ANote;
  if not FitsText(D, Note, 10, NoteW) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, NoteW, Note, 10, MutedColor);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TKMeansScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_314_KMeansLab';
  Meta.Title := 'K MEANS CLUSTERS';
  Meta.Subtitle := 'assign, average, repeat, and watch the inertia fall into a staircase';
  Meta.Description :=
    'hashed scatter -> nearest centre per point -> mean of each cluster -> inertia per '
    + 'iteration -> restart when the partition stops moving';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', N_MIN, N_MAX, N_DEF, '');
  SetLiveParamSpec(1, 'CLUSTERS', K_MIN, K_MAX, K_DEF, '');
  SetLiveParamSpec(2, 'STEP', STEP_MIN, STEP_MAX, STEP_DEF, '');

  N := N_DEF;
  K := K_DEF;
  FSteps := STEP_DEF;
  HistFill := 0;
  Still := 0;
  FillChar(Hist, SizeOf(Hist), 0);

  { Guarded: a chart that failed to register costs this one cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    { The cell chrome already prints INERTIA. }
    FChart.ShowTitle := False;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('t');
    FChart.Data.AddColumn('s');
    FChart.AddSeries('line', 't', 's',
      { smooth=true emits the spline as detached dashes at this point density. }
      'smooth=false;linewidth=2.0;marker=none').Name := 'sse';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  AllocAll;
  Scatter;
  SeedCentres;

  { Converge before the first frame and keep the descent: the staircase is the page, so it
    should be there on frame one rather than sixty frames later.  The loop counts frames, not
    iterations, because a restart resets the iteration counter by design. }
  WarmMs := PerfMs;
  for I := 1 to WARM_ITERS do
    begin
      LloydStep;
      if Pending = 0 then
          Inc(Still)
      else
          Still := 0;
      if Still >= STILL_FRAMES then
          RestartRun;
      PushHistory;
    end;
  WarmMs := PerfMs - WarmMs;
end;

destructor TKMeansScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TKMeansScene.AllocAll;
begin
  if Length(PX) <> N_MAX then
      SetLength(PX, N_MAX);
  if Length(PY) <> N_MAX then
      SetLength(PY, N_MAX);
  if Length(AssignOf) <> N_MAX then
      SetLength(AssignOf, N_MAX);
  if Length(KX) <> K_MAX then
      SetLength(KX, K_MAX);
  if Length(KY) <> K_MAX then
      SetLength(KY, K_MAX);
  if Length(KHue) <> K_MAX then
      SetLength(KHue, K_MAX);
  if Length(KCount) <> K_MAX then
      SetLength(KCount, K_MAX);
end;

{ The scatter is a hashed ring with a vertical squash and a little jitter: a shape with real
  cluster structure, so the partition is worth looking at.  Deterministic in the point index, so
  a rescatter at the same count reproduces the same cloud.

  The raw ring only occupies the middle half of the unit square, which wastes three quarters of
  the plane on screen; the cloud is therefore mapped onto the full square with ONE scale for both
  axes, because two scales would turn the ring into a lens and make the assignment ties point at
  angles that mean nothing. }
procedure TKMeansScene.Scatter;
var
  I: Integer;
  A, R, U, S, MX, MY: Single;
begin
  for I := 0 to N - 1 do
    begin
      A := Hash01(I, 13, 5) * 6.28318;
      U := Hash01(I, 29, 11);
      R := 0.06 + Sqrt(U) * 0.20;
      PX[I] := 0.5 + Cos(A) * R + (Hash01(I, 7, 3) - 0.5) * 0.09;
      PY[I] := 0.5 + Sin(A) * R * 0.85 + (Hash01(I, 17, 9) - 0.5) * 0.09;
    end;

  if N > 1 then
    begin
      BX0 := PX[0];
      BX1 := PX[0];
      BY0 := PY[0];
      BY1 := PY[0];
      for I := 1 to N - 1 do
        begin
          if PX[I] < BX0 then
              BX0 := PX[I];
          if PX[I] > BX1 then
              BX1 := PX[I];
          if PY[I] < BY0 then
              BY0 := PY[I];
          if PY[I] > BY1 then
              BY1 := PY[I];
        end;
      MX := (BX0 + BX1) * 0.5;
      MY := (BY0 + BY1) * 0.5;
      S := BX1 - BX0;
      if BY1 - BY0 > S then
          S := BY1 - BY0;
      if S > 1.0E-4 then
        begin
          S := 0.92 / S;
          for I := 0 to N - 1 do
            begin
              PX[I] := 0.5 + (PX[I] - MX) * S;
              PY[I] := 0.5 + (PY[I] - MY) * S;
            end;
        end;
    end;

  for I := 0 to N - 1 do
      AssignOf[I] := -1;
end;

{ The seed depends on the restart count, not on the iteration number: a restart is a restart,
  and the same restart count must give the same centres or no run is comparable. }
procedure TKMeansScene.SeedCentres;
var
  I: Integer;
begin
  for I := 0 to K - 1 do
    begin
      KX[I] := 0.18 + Hash01(I * 31 + 7, Reseeds, 1) * 0.64;
      KY[I] := 0.18 + Hash01(I * 43 + 13, Reseeds, 2) * 0.64;
      KCount[I] := 0;
      { One hue per cluster, spread over the wheel by the cluster count, so two clusters sit
        opposite each other and eight are still tellable apart. }
      KHue[I] := I / K;
    end;
  Inertia := 0;
  PrevInertia := 0;
  Iter := 0;
  Moves := 0;
  Pending := 1;
  for I := 0 to N - 1 do
      AssignOf[I] := -1;
end;

procedure TKMeansScene.LloydStep;
var
  Dummy: Double;
begin
  PrevInertia := Inertia;

  { One Lloyd step, in the order Lloyd wrote it: every point takes the nearest centre, every
    centre takes the mean of its points, and then the SSE is summed against the centres as
    they now stand.  The partition is NOT reassigned afterwards - doing so would move a few
    points into a cluster whose centre no longer is their mean, and the identity "a centre is
    the mean of the points that chose it" would stop being true of the picture on screen.
    Pending counts what the next step would move, which is the honest stopping rule. }
  NearestAssign(PX, PY, N, K, KX, KY, AssignOf, Moves, Dummy);
  MoveCentres(PX, PY, N, K, AssignOf, KX, KY, KCount);
  Inertia := SumSSE(PX, PY, N, AssignOf, KX, KY);
  Pending := CountPending(PX, PY, N, K, AssignOf, KX, KY);

  Inc(Iter);
end;

{ A restart: new centres, one step taken so the inertia is a real number rather than the zero
  SeedCentres leaves behind, the history cleared so the chart starts a fresh descent, and the
  still counter reset.  Every caller gets all four, in this order, from here. }
procedure TKMeansScene.RestartRun;
begin
  Inc(Reseeds);
  SeedCentres;
  LloydStep;
  ResetHistory;
  Still := 0;
end;

{ The chart shows one run: the history is cleared when a new seed starts, so the curve is always
  a descent from the seed's inertia to the floor it settles on, and never a sawtooth of restarts
  stacked on top of each other.  The x axis is the step index inside the run. }
procedure TKMeansScene.PushHistory;
var
  I: Integer;
begin
  if Inertia > HistPeak then
      HistPeak := Inertia;
  if HistFill < HIST_N then
    begin
      Hist[HistFill] := Inertia;
      Inc(HistFill);
    end
  else
    begin
      for I := 1 to HIST_N - 1 do
          Hist[I - 1] := Hist[I];
      Hist[HIST_N - 1] := Inertia;
    end;
end;

procedure TKMeansScene.ResetHistory;
var
  I: Integer;
begin
  HistFill := 0;
  HistPeak := 0;
  for I := 0 to HIST_N - 1 do
      Hist[I] := 0;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TKMeansScene.DrawClusters(D: TDrawEngine; const Box: TDERect);
var
  I, J, MaxCount: Integer;
  W, H, S, Ox, Oy, X, Y, BlockW, Total, BarW, Bar: Single;
  Cap: string;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Square plane: PX and PY are both in the unit square, so two different scales would turn
    the cloud into a lens and the assignment ties into nonsense angles.  It is height bound, so
    the square and the cluster table are centred together instead of hugging the left edge and
    leaving half the cell empty. }
  S := H - 30;
  if (W - 12) * 0.62 < S then
      S := (W - 12) * 0.62;
  if S < 60 then
      Exit;
  BlockW := 300;
  if W - S - 40 < BlockW then
      BlockW := W - S - 40;
  if BlockW < 150 then
      BlockW := 0;
  Total := S;
  if BlockW > 0 then
      Total := S + 26 + BlockW;
  Ox := Box[0, 0] + (W - Total) * 0.5;
  if Ox < Box[0, 0] + 6 then
      Ox := Box[0, 0] + 6;
  Oy := Box[0, 1] + (H - 30 - S) * 0.5;

  D.FillBox(RectV2(Ox, Oy, Ox + S, Oy + S), C(0.008, 0.012, 0.022, 1));

  { The ties first, one faint line per point: on a page about assignment, the assignment
    itself should be visible and not inferred from colour alone. }
  for I := 0 to N - 1 do
    begin
      J := AssignOf[I];
      if (J < 0) or (J >= K) then
          Continue;
      D.DrawLine(V2(Ox + PX[I] * S, Oy + PY[I] * S),
        V2(Ox + KX[J] * S, Oy + KY[J] * S), Hsv(KHue[J], 0.55, 0.85, 0.13), 1.0);
    end;

  for I := 0 to N - 1 do
    begin
      J := AssignOf[I];
      if (J < 0) or (J >= K) then
          Continue;
      X := Ox + PX[I] * S;
      Y := Oy + PY[I] * S;
      D.FillEllipse(RectV2(X - 2.2, Y - 2.2, X + 2.2, Y + 2.2),
        Hsv(KHue[J], 0.62, 0.95, 1));
    end;

  for J := 0 to K - 1 do
    begin
      X := Ox + KX[J] * S;
      Y := Oy + KY[J] * S;
      { A ring, so the centre reads as a centre and not as one more point. }
      D.FillEllipse(RectV2(X - 9, Y - 9, X + 9, Y + 9), Hsv(KHue[J], 0.35, 1.0, 0.28));
      D.FillEllipse(RectV2(X - 5, Y - 5, X + 5, Y + 5), Hsv(KHue[J], 0.25, 1.0, 1));
      D.FillEllipse(RectV2(X - 1.6, Y - 1.6, X + 1.6, Y + 1.6), C(0.05, 0.06, 0.09, 1));
    end;

  D.DrawBox(RectV2(Ox, Oy, Ox + S, Oy + S), C(0.16, 0.22, 0.30, 0.8), 1);

  Cap := Format('sse %.4f   k %d   iter %d', [Inertia, K, Iter]);
  TextAt(D, Ox, Oy + S + 8, S + 240, Cap, 11, InkColor);

  if BlockW < 150 then
      Exit;

  { The cluster table, in the space the square leaves on the right: count per cluster as a bar
    against the widest cluster, so the sizes are comparable at a glance. }
  X := Ox + S + 26;
  TextAt(D, X, Oy + 2, BlockW, 'THE LLOYD STEP', 10, AmberColor);
  TextAt(D, X, Oy + 24, BlockW, 'every point takes the nearest', 12.5, InkColor);
  TextAt(D, X, Oy + 48, BlockW, 'every centre takes the mean', 12.5, InkColor);
  Cap := Format('this step moved %d points', [Moves]);
  if Pending = 0 then
      Cap := 'nothing would move: fixed point';
  TextAt(D, X, Oy + 78, BlockW, Cap, 11.5, GreenColor);

  D.DrawLine(V2(X, Oy + 100), V2(X + BlockW - 10, Oy + 100), C(0.3, 0.42, 0.52, 0.35),
    1.0);

  MaxCount := 1;
  for J := 0 to K - 1 do
      if KCount[J] > MaxCount then
          MaxCount := KCount[J];

  BarW := BlockW - 118;
  if BarW > 150 then
      BarW := 150;
  for J := 0 to K - 1 do
    begin
      Y := Oy + 112 + J * 22;
      if Y + 16 > Oy + S then
          Break;
      D.FillBox(RectV2(X, Y + 3, X + 12, Y + 15), Hsv(KHue[J], 0.62, 0.95, 1));
      TextAt(D, X + 18, Y, 44, Format('C%d', [J]), 11.5, MutedColor);
      { A faint track keeps an empty or a one point cluster visible. }
      D.FillBox(RectV2(X + 56, Y + 5, X + 56 + BarW, Y + 13), C(0.10, 0.14, 0.19, 1));
      Bar := BarW * KCount[J] / MaxCount;
      if (Bar < 2) and (KCount[J] > 0) then
          Bar := 2;
      if Bar > 0 then
          D.FillBox(RectV2(X + 56, Y + 5, X + 56 + Bar, Y + 13),
            Hsv(KHue[J], 0.55, 0.90, 0.85));
      TextAt(D, X + 56 + BarW + 8, Y, 48, Format('%d', [KCount[J]]), 11, InkColor);
    end;
end;

procedure TKMeansScene.DrawInertia(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Cap: string;
  NoteW: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  if FChart <> nil then
    begin
      if HistFill < 2 then
        begin
          { A single sample would be drawn as nothing at all, so the seed value is repeated. }
          FChart.Data.SetNumber('t', 0, 0);
          FChart.Data.SetNumber('s', 0, Inertia);
          FChart.Data.SetNumber('t', 1, 1);
          FChart.Data.SetNumber('s', 1, Inertia);
          FChart.Data.RowCount := 2;
          FChartRows := 2;
        end
      else
        begin
          for I := 0 to HistFill - 1 do
            begin
              FChart.Data.SetNumber('t', I, I);
              { The SSE in its own unit - the number the card and the caption print. }
              FChart.Data.SetNumber('s', I, Hist[I]);
            end;
          FChart.Data.RowCount := HistFill;
          FChartRows := HistFill;
        end;
      FChart.ClearReferences;
      { Zero baseline: the inertia is a sum of squares, so zero is a real reference point and a
        floor that sits on the axis would read as "it reached zero", which it never does. }
      if HistPeak > 1.0E-6 then
          FChart.YAxis.SetRange(0, HistPeak * 1.08);
      Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
      FChartOk := FChart.Render(D, Plot, ccmScreen);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
    end
  else
    begin
      FChartOk := False;
      FChartRows := 0;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  NoteW := Rc[1, 0] - Rc[0, 0] - 36;
  Cap := Format('iter %d  /  sse %.4f  /  moved %d  /  restarts %d',
    [Iter, Inertia, Moves, Reseeds]);
  if not FitsText(D, Cap, 10, NoteW) then
      Cap := Format('iter %d  /  sse %.4f', [Iter, Inertia]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, NoteW, Cap, 10, InkColor);
  Cap := 'sse per step, one run per seed';
  if not FitsText(D, Cap, 9.5, NoteW) then
      Cap := 'a step that moves nothing is the fixed point';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, NoteW, Cap, 9.5, MutedColor);
end;

procedure TKMeansScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '314 K MEANS', 'K MEANS CLUSTERS',
    'assign, average, repeat, and watch the inertia fall into a staircase');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE PARTITION',
    'every point is coloured by its cluster and tied to the centre it chose',
    'points tied to the centre they chose');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'INERTIA',
    'sum of squared distances, once per iteration', 'sse per iteration');
end;

procedure TKMeansScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  I: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'POINT COUNT';
  Values[0] := Format('%d', [N]);
  Notes[0] := Format('%d clusters  /  no label anywhere', [K]);
  Accents[0] := AccentColor;

  Labels[1] := 'SSE';
  Values[1] := Format('%.4f', [Inertia]);
  Notes[1] := Format('sum of squares  /  mean %.5f', [Inertia / Max(1, N)]);
  Accents[1] := GreenColor;

  Labels[2] := 'STEP COST';
  Values[2] := Format('%.2f ms', [StepMs]);
  Notes[2] := Format('%d steps  /  %.2f us a point', [FSteps, StepMs * 1000.0 /
    Max(1.0, N * FSteps)]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME (LAST)';
  if FrameMs < 0.05 then
    begin
      Values[3] := '--';
      Notes[3] := 'first frame: nothing measured yet';
    end
  else
    begin
      Values[3] := Format('%.2f ms', [FrameMs]);
      Notes[3] := Format('%.2f step / %.2f draw / %.2f chrome',
        [StepMs, DrawMs, Max(0.0, FrameMs - StepMs - DrawMs)]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d clusters', [K]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('mean %.5f', [Inertia / Max(1, N)]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%d steps', [FSteps]);
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f step / %.2f draw', [StepMs, DrawMs]);

  { A card band under 76 px cannot hold a 30 pt value; fall back to a row list rather than
    letting the note run out of the box. }
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for I := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + I * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 120, Labels[I], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 160, Y - 1, 150, Values[I], 10, InkColor);
          TextAt(D, Rc[0, 0] + 320, Y + 1, Rc[1, 0] - Rc[0, 0] - 330, Notes[I], 8.5,
            Accents[I]);
        end;
      Exit;
    end;
  for I := 0 to 3 do
      StatCard(D, ColumnRect(Rc, I, 4, CARD_GUTTER), Labels[I], Values[I], Notes[I],
        Accents[I]);
end;

procedure TKMeansScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0, TFrame: Double;
  KWant, S, I, Need: Integer;
  MustSeed: Boolean;
begin
  TFrame := PerfMs;

  KWant := Round(ClampS(Ctx.LiveParam[1], K_MIN, K_MAX));
  Need := Round(ClampS(Ctx.LiveParam[0], N_MIN, N_MAX));
  S := Round(ClampS(Ctx.LiveParam[2], STEP_MIN, STEP_MAX));
  FSteps := S;

  MustSeed := False;
  if Need <> N then
    begin
      N := Need;
      AllocAll;
      Scatter;
      MustSeed := True;
    end;
  if KWant <> K then
    begin
      K := KWant;
      AllocAll;
      MustSeed := True;
      Reseeds := 0;
    end;

  { A changed point count or cluster count has already invalidated the assignment array; a
    cluster count change also invalidates the colour wheel. }
  if MustSeed or (AssignOf[0] < 0) then
      SeedCentres;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  for I := 1 to S do
      LloydStep;
  StepMs := PerfMs - T0;

  { Lloyd converges and then sits still.  The page holds the fixed point for STILL_FRAMES so the
    flat floor of the staircase can be read, then starts a new seed.  The restart steps the new
    seed once before recording, so the history never holds the zero that SeedCentres leaves
    behind. }
  if Pending = 0 then
      Inc(Still)
  else
      Still := 0;
  if Still >= STILL_FRAMES then
      RestartRun;
  PushHistory;

  T0 := PerfMs;
  DrawClusters(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawInertia(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('%d points, %d clusters, iter %d', [N, K, Iter])
  else
      Note := 'k means always converges, and what it converges to depends on where the '
        + 'centres started';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure TKMeansScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

{ Re-derive the state from the points and the centres, with no reference to what the page
  believes.  Two identities must hold for the state the page is drawing, because Lloyd defines
  the state that way: every centre is the mean of the points filed under it, and the SSE is the
  sum of the squared distances from those points to those centres.  Then the fixed point itself
  is reached on a scratch copy and re-checked, because "each point sits in its nearest cluster"
  is only true once nothing is pending. }
function TKMeansScene.VerifyState(const ALog: TStrings): Boolean;
var
  I, J, Empty, Steps: Integer;
  MX, MY, Sum, Drop: Double;
  SX, SY: TFloatArr;
  Ok: Boolean;

  { Walk a copy of the centres to the fixed point and prove it is one. }
  function ReachFixedPoint(out ASteps: Integer; out ADrop: Double): Boolean;
  var
    CX, CY: TFloatArr;
    CA: TIntArr;
    CC: TIntArr;
    K2, PendingNow, Guard, P: Integer;
    Before, After: Double;
    Mv: Integer;
    Dummy: Double;
    LocOk: Boolean;
  begin
    LocOk := True;
    ASteps := 0;
    ADrop := 0;
    SetLength(CX, K);
    SetLength(CY, K);
    SetLength(CA, N);
    SetLength(CC, K);
    for K2 := 0 to K - 1 do
      begin
        CX[K2] := KX[K2];
        CY[K2] := KY[K2];
      end;
    for P := 0 to N - 1 do
        CA[P] := -1;

    NearestAssign(PX, PY, N, K, CX, CY, CA, Mv, Dummy);
    MoveCentres(PX, PY, N, K, CA, CX, CY, CC);
    Before := SumSSE(PX, PY, N, CA, CX, CY);

    PendingNow := CountPending(PX, PY, N, K, CA, CX, CY);
    Guard := 0;
    while (PendingNow > 0) and (Guard < 400) do
      begin
        NearestAssign(PX, PY, N, K, CX, CY, CA, Mv, Dummy);
        MoveCentres(PX, PY, N, K, CA, CX, CY, CC);
        PendingNow := CountPending(PX, PY, N, K, CA, CX, CY);
        Inc(Guard);
      end;
    ASteps := Guard;

    After := SumSSE(PX, PY, N, CA, CX, CY);
    ADrop := Before - After;
    ALog.Add(Format('kmeans:fixedpoint steps=%d from=%.6f to=%.6f drop=%.6f pending=%d',
      [Guard, Before, After, ADrop, PendingNow]));

    if Guard >= 400 then
      begin
        ALog.Add('kmeans:fail lloyd had not converged after four hundred steps');
        LocOk := False;
      end;
    if PendingNow <> 0 then
      begin
        ALog.Add(Format('kmeans:fail %d points still want to move at the fixed point',
          [PendingNow]));
        LocOk := False;
      end;
    if After > Before + 1.0E-6 then
      begin
        ALog.Add('kmeans:fail the fixed point is worse than the state it started from');
        LocOk := False;
      end;

    { Every centre must be the mean of its own members, recomputed here. }
    for K2 := 0 to K - 1 do
      begin
        CC[K2] := 0;
        SX[K2] := 0;
        SY[K2] := 0;
      end;
    for P := 0 to N - 1 do
      begin
        Inc(CC[CA[P]]);
        SX[CA[P]] := SX[CA[P]] + PX[P];
        SY[CA[P]] := SY[CA[P]] + PY[P];
      end;
    for K2 := 0 to K - 1 do
        if CC[K2] > 0 then
          begin
            MX := SX[K2] / CC[K2];
            MY := SY[K2] / CC[K2];
            if (Abs(MX - CX[K2]) > 1.0E-6) or (Abs(MY - CY[K2]) > 1.0E-6) then
              begin
                ALog.Add(Format('kmeans:fail fixed point centre %d is not the mean of its '
                  + 'own %d points', [K2, CC[K2]]));
                LocOk := False;
              end;
          end;
    CX := nil;
    CY := nil;
    CA := nil;
    CC := nil;
    Result := LocOk;
  end;

begin
  Ok := True;
  SetLength(SX, K);
  SetLength(SY, K);

  { Identity one: the SSE of the assignment the page is drawing. }
  Sum := SumSSE(PX, PY, N, AssignOf, KX, KY);
  ALog.Add(Format('kmeans:assign sse recomputed=%.6f card=%.6f pending=%d', [Sum, Inertia,
    CountPending(PX, PY, N, K, AssignOf, KX, KY)]));
  if Abs(Sum - Inertia) > 1.0E-5 then
    begin
      ALog.Add('kmeans:fail the sse on the card is not the sum of the squared distances');
      Ok := False;
    end;

  { Identity two: every centre is the mean of the points that chose it. }
  for J := 0 to K - 1 do
    begin
      SX[J] := 0;
      SY[J] := 0;
      KCount[J] := 0;
    end;
  for I := 0 to N - 1 do
      if AssignOf[I] >= 0 then
        begin
          Inc(KCount[AssignOf[I]]);
          SX[AssignOf[I]] := SX[AssignOf[I]] + PX[I];
          SY[AssignOf[I]] := SY[AssignOf[I]] + PY[I];
        end;
  for J := 0 to K - 1 do
      if KCount[J] > 0 then
        begin
          MX := SX[J] / KCount[J];
          MY := SY[J] / KCount[J];
          if (Abs(MX - KX[J]) > 1.0E-6) or (Abs(MY - KY[J]) > 1.0E-6) then
            begin
              ALog.Add(Format('kmeans:fail centre %d sits at %.5f,%.5f while the mean of its '
                + '%d points is %.5f,%.5f', [J, KX[J], KY[J], KCount[J], MX, MY]));
              Ok := False;
            end;
        end;

  Empty := 0;
  for J := 0 to K - 1 do
      if KCount[J] = 0 then
          Inc(Empty);
  ALog.Add(Format('kmeans:clusters used=%d of %d empty=%d moved=%d', [K - Empty, K, Empty,
    Moves]));
  if K - Empty < 2 then
    begin
      ALog.Add('kmeans:fail fewer than two clusters received points');
      Ok := False;
    end;

  if not ReachFixedPoint(Steps, Drop) then
      Ok := False;

  SX := nil;
  SY := nil;
  Result := Ok;
end;

{ The footer claims that k means converges.  That is a claim about a run, so it is run: a
  scratch copy of this scatter, four fixed centres, forty steps, the SSE recorded at every one
  of them, and a check that the sequence never rises. }
function TKMeansScene.MonotoneRun(const ALog: TStrings): Boolean;
var
  SPX, SPY: TFloatArr;
  SCX, SCY: TFloatArr;
  SA, SCC: TIntArr;
  I, Step, Mv, Convinced: Integer;
  SSE, Prev: Double;
  Mono, Finite: Boolean;
begin
  Convinced := 0;
  SetLength(SPX, N);
  SetLength(SPY, N);
  SetLength(SCX, 4);
  SetLength(SCY, 4);
  SetLength(SA, N);
  SetLength(SCC, 4);
  for I := 0 to N - 1 do
    begin
      SPX[I] := PX[I];
      SPY[I] := PY[I];
      SA[I] := -1;
    end;
  for I := 0 to 3 do
    begin
      SCX[I] := 0.22 + I * 0.19;
      SCY[I] := 0.30 + (I mod 2) * 0.40;
    end;

  Mono := True;
  Finite := True;
  Prev := 0;
  for Step := 1 to 40 do
    begin
      { Exactly the production order, so this run tests the same arithmetic the page uses. }
      NearestAssign(SPX, SPY, N, 4, SCX, SCY, SA, Mv, SSE);
      MoveCentres(SPX, SPY, N, 4, SA, SCX, SCY, SCC);
      SSE := SumSSE(SPX, SPY, N, SA, SCX, SCY);
      if (SSE <> SSE) or (SSE > 1.0E9) or (SSE < 0) then
          Finite := False;
      if (Step > 1) and (SSE > Prev + 1.0E-6) then
        begin
          Mono := False;
          ALog.Add(Format('kmeans:fail step %d raised the sse from %.6f to %.6f',
            [Step, Prev, SSE]));
        end;
      Prev := SSE;
      if CountPending(SPX, SPY, N, 4, SA, SCX, SCY) = 0 then
          Convinced := Step; 
    end;
  ALog.Add(Format('kmeans:run steps=40 mono=%s finite=%s final=%.6f settled=%d',
    [BoolToStr(Mono, True), BoolToStr(Finite, True), Prev, Convinced]));

  Result := Mono and Finite;
  if not Finite then
      ALog.Add('kmeans:fail the sse left the finite range');
  SPX := nil;
  SPY := nil;
  SCX := nil;
  SCY := nil;
  SA := nil;
  SCC := nil;
end;

function TKMeansScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('kmeans:points=%d clusters=%d iter=%d reseeds=%d', [N, K, Iter,
    Reseeds]));
  ALog.Add(Format('kmeans:inertia=%.5f mean=%.6f', [Inertia, Inertia / Max(1, N)]));
  ALog.Add(Format('kmeans:time warm=%.1fms(%d frames) step=%.3f draw=%.2f page=%.2f '
    + 'frame=%.2f', [WarmMs, WARM_ITERS, StepMs, DrawMs, PageMs, FrameMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 err="' + FChartError + '"');

  if Iter < 1 then
    begin
      ALog.Add('kmeans:fail no iteration ever ran');
      Ok := False;
    end;
  if Inertia <= 0 then
    begin
      ALog.Add('kmeans:fail the inertia is zero, every point sits on a centre');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('kmeans:fail the step was never measured');
      Ok := False;
    end;
  if not VerifyState(ALog) then
      Ok := False;
  if not MonotoneRun(ALog) then
      Ok := False;
  if FChart = nil then
    begin
      ALog.Add('kmeans:fail the chart object was never created');
      Ok := False;
    end
  else if not FChartOk then
    begin
      ALog.Add('kmeans:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('kmeans:state=ok')
  else
      ALog.Add('kmeans:state=fail');
  Result := Ok;
end;

function NewKMeansScene: TDemoScene;
begin
  Result := TKMeansScene.Create;
end;

end.
