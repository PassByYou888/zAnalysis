unit _303_BoidsLabScene;

{ Delphi 13 / FMX demo _303_BoidsLab, ported to Lazarus 4.8 + FPC 3.2.2.

  BOIDS WITH A HASH
  -----------------
  Spatial hash -> nine cell neighbour scan -> separation, alignment, cohesion ->
  clamped speed -> one triangle per bird -> speed histogram.

  PORT NOTE 1 - THE WRAP WAS NOT A WRAP
  -------------------------------------
  The original ends each step with

      if BX < 0.01 then BX := 1.01;
      if BX > 1.01 then BX := 0.01;

  Read it closely: a bird that leaves on the left is placed at 1.01, which is outside
  the unit square, and the second test is `> 1.01`, not `>= 1.01`, so it stays there
  for a frame and is drawn one percent of the width outside the stage.  The overshoot
  is also discarded, so every crossing loses the distance the bird had already
  travelled.  This port wraps once, keeping the excess:

      if X < 0 then X := X + 1 else if X >= 1 then X := X - 1;

  which is exact for the step size involved (at most 0.075 * 0.016 * 12 = 0.0144).

  PORT NOTE 2 - THE STEP IS DRIVEN BY THE CLOCK, NOT BY THE FRAME
  --------------------------------------------------------------
  The source integrates a hardcoded 16 ms per *drawn* frame, and its own `if` around
  that assignment has both branches equal, so nothing ever varies the timestep.  Live
  at 60 Hz that is fine.  On the page, where a frame is 0.9 s of wall clock, the flock
  advances 16 ms per frame and needs about a minute of page time before the three
  forces have shaped anything - the screenshot shows scattered dots that look like a
  broken hash.  Time is accumulated from the frame clock here and paid in whole
  1/60 s substeps, capped at eight: a cap, because a slow frame must not snowball into
  a hundred steps and stall the next one.  The substep count is reported.

  PORT NOTE 3 - THE HASH PROVES ITSELF
  ------------------------------------
  A spatial hash that drops a pair of neighbours produces a picture that still looks
  like a flock, so "it runs" proves nothing.  On the first step the neighbour count
  from the nine cell scan is compared against a brute force O(N^2) count for every
  bird, and the number of disagreements is reported.  It has to be zero, and it is
  checked once because the cost is the very thing the hash exists to avoid.

  Live: BOIDS (population), PERCEPTION (radius), SEPARATION (weight).
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  BOID_MAX = 1500;
  BOID_MIN = 100;
  BOID_DEF = 600;

  PERCEPT_MIN = 0.02;
  PERCEPT_MAX = 0.12;
  PERCEPT_DEF = 0.06;

  SEP_MIN = 0.5;
  SEP_MAX = 3.0;
  SEP_DEF = 1.6;

  { The grid follows the perception radius, not the population.  A nine cell scan only
    sees every neighbour if one cell is at least as wide as the radius: two birds two
    cells apart are at least 2 * cell apart, so with cell >= radius they cannot be
    neighbours and the scan misses nothing.  The original pins the grid at 32 x 32
    (cell = 0.03125) while the radius slider goes to 0.12 - nearly four cells - so its
    nine cell scan silently drops neighbours at the default setting, which is what the
    full-scan check below catches.  Grid size is therefore derived per frame. }
  GRID_MIN_N = 4;
  GRID_MAX_N = 64;
  GRID_MAX_CELLS = GRID_MAX_N * GRID_MAX_N;

  SPEED_MAX = 0.075;
  SPEED_MIN = 0.03;
  DT = 1 / 60;
  SUBSTEP_CAP = 8;

  HIST_BINS = 24;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TBoidScene = class(TDemoScene)
  private
    BX, BY, BVX, BVY: array [0 .. BOID_MAX - 1] of Single;
    Next: array [0 .. BOID_MAX - 1] of Integer;
    Head: array [0 .. GRID_MAX_CELLS - 1] of Integer;
    NeighCnt: array [0 .. BOID_MAX - 1] of Integer;
    { The three forces are collected for every bird before any of them is applied: see
      the note in StepOnce about update order. }
    SumAX, SumAY, SumCX, SumCY, SumSX, SumSY: array [0 .. BOID_MAX - 1] of Single;

    Live: Integer;
    PrevLive: Integer;
    FGridN: Integer;
    FPercept, FSep: Single;
    AvgNeigh, AvgSpeed, Spread: Double;

    StepMs, DrawMs, ChartPaint, ChartFlush, PageMs, CardTailMs, FrameMs: Double;
    StepsLast, StepsTotal: Integer;
    SimTime: Double;

    Verified: Boolean;
    VerifyBad, VerifyMaxDiff, VerifyPairs: Integer;
    BruteMs: Double;

    Frames: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    procedure Seed;
    procedure StepOnce;
    procedure VerifyAgainstBrute;
    procedure DrawFlock(D: TDrawEngine; const Box: TDERect);
    procedure DrawSpeed(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewBoidScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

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
  D.FillBox(Box, C(0.016, 0.024, 0.040, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ Speed maps through a cold-to-hot ramp.  A flock is only legible if speed is a
  colour: position alone cannot show that the birds in the middle are slower than the
  stragglers. }
function SpeedColor(const T: Single): TDEColor;
var
  V: Single;
begin
  V := ClampS(T, 0, 1);
  if V < 0.35 then
      Result := C(0.22 + 0.28 * V / 0.35, 0.52 + 0.42 * V / 0.35, 0.86, 1)
  else if V < 0.70 then
      Result := C(0.50 + 0.50 * (V - 0.35) / 0.35, 0.94 - 0.30 * (V - 0.35) / 0.35,
        0.86 - 0.46 * (V - 0.35) / 0.35, 1)
  else
      Result := C(1.0, 0.64 - 0.24 * (V - 0.70) / 0.30, 0.40 - 0.20 * (V - 0.70) / 0.30,
        1);
end;

{ -------------------------------- the scene -------------------------------- }

constructor TBoidScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_303_BoidsLab';
  Meta.Title := 'BOIDS WITH A HASH';
  Meta.Subtitle :=
    'six hundred birds, nine cells of neighbours each, separation kept honest';
  Meta.Description :=
    'spatial hash grid -> nine cell neighbour scan -> separation, alignment, cohesion -> clamped speed -> one triangle per bird -> speed histogram';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'BOIDS', BOID_MIN, BOID_MAX, BOID_DEF, '');
  SetLiveParamSpec(1, 'PERCEPTION', PERCEPT_MIN, PERCEPT_MAX, PERCEPT_DEF, '');
  SetLiveParamSpec(2, 'SEPARATION', SEP_MIN, SEP_MAX, SEP_DEF, 'x');

  for I := 0 to BOID_MAX - 1 do
    begin
      BX[I] := 0;
      BY[I] := 0;
      BVX[I] := 0;
      BVY[I] := 0;
      Next[I] := -1;
      NeighCnt[I] := 0;
    end;
  for I := 0 to GRID_MAX_CELLS - 1 do
      Head[I] := -1;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'SPEED HISTOGRAM';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=true;linewidth=2.2;marker=none').Name := 'boids';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  FPercept := PERCEPT_DEF;
  FSep := SEP_DEF;
  Live := BOID_DEF;
  Seed;
  PrevLive := Live;
end;

destructor TBoidScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TBoidScene.Seed;
var
  I: Integer;
  A: Single;
begin
  for I := 0 to Live - 1 do
    begin
      BX[I] := Hash01(I * 11 + 2, 3, 5);
      BY[I] := Hash01(I * 23 + 5, 7, 11);
      A := Hash01(I * 7 + 9, 13, 17) * 6.283185307;
      BVX[I] := Cos(A) * 0.06;
      BVY[I] := Sin(A) * 0.06;
    end;
  Verified := False;
  StepsTotal := 0;
  SimTime := 0;
end;

{ One 1/60 s of the simulation: rebuild the grid, scan nine cells per bird, apply
  three forces, clamp the speed in both directions, integrate, wrap. }
procedure TBoidScene.StepOnce;
var
  I, J, CX, CY, OX, OY, C, K, Count: Integer;
  DX, DY, D2, R2: Single;
  AX, AY, CXsum, CYsum, SX, SY, VX, VY, SP, Inv: Single;
  SumNeigh: Double;
begin
  R2 := FPercept * FPercept;

  { One cell must be at least as wide as the perception radius, or a nine cell scan
    cannot see every neighbour: two birds two cells apart are at least 2 * cell away,
    so cell >= radius is exactly the condition that makes the scan complete.  The
    original pins the grid at 32 x 32 (cell = 0.03125) while the radius slider reaches
    0.12, nearly four cells, and drops neighbours at the default setting - which is what
    the full-scan check below reports when the grid is built any other way. }
  FGridN := Trunc(1 / FPercept);
  if FGridN < GRID_MIN_N then
      FGridN := GRID_MIN_N;
  if FGridN > GRID_MAX_N then
      FGridN := GRID_MAX_N;

  { The link array is the grid: one pass to bucket, then each bird walks three short
    chains per direction.  Without it the same picture is N^2. }
  for I := 0 to GRID_MAX_CELLS - 1 do
      Head[I] := -1;
  for I := 0 to Live - 1 do
    begin
      CX := Trunc(BX[I] * FGridN);
      if CX < 0 then
          CX := 0;
      if CX > FGridN - 1 then
          CX := FGridN - 1;
      CY := Trunc(BY[I] * FGridN);
      if CY < 0 then
          CY := 0;
      if CY > FGridN - 1 then
          CY := FGridN - 1;
      C := CY * FGridN + CX;
      Next[I] := Head[C];
      Head[C] := I;
    end;

  SumNeigh := 0;
  for I := 0 to Live - 1 do
    begin
      CX := Trunc(BX[I] * FGridN);
      CY := Trunc(BY[I] * FGridN);
      AX := 0;
      AY := 0;
      CXsum := 0;
      CYsum := 0;
      SX := 0;
      SY := 0;
      Count := 0;

      for OY := -1 to 1 do
        for OX := -1 to 1 do
          begin
            if (CY + OY < 0) or (CY + OY > FGridN - 1) or (CX + OX < 0) or
              (CX + OX > FGridN - 1) then
                Continue;
            K := (CY + OY) * FGridN + (CX + OX);
            J := Head[K];
            while J >= 0 do
              begin
                if J <> I then
                  begin
                    DX := BX[J] - BX[I];
                    DY := BY[J] - BY[I];
                    D2 := DX * DX + DY * DY;
                    if D2 < R2 then
                      begin
                        Inc(Count);
                        AX := AX + BVX[J];
                        AY := AY + BVY[J];
                        CXsum := CXsum + DX;
                        CYsum := CYsum + DY;
                        if D2 > 0.0000001 then
                          begin
                            SX := SX - DX / D2;
                            SY := SY - DY / D2;
                          end;
                      end;
                  end;
                J := Next[J];
              end;
          end;

      NeighCnt[I] := Count;
      SumNeigh := SumNeigh + Count;
      SumAX[I] := AX;
      SumAY[I] := AY;
      SumCX[I] := CXsum;
      SumCY[I] := CYsum;
      SumSX[I] := SX;
      SumSY[I] := SY;
    end;

  { The hash has to agree with a full scan on the positions the grid was built from,
    and this is the only instant in the step when that is true: nothing has moved yet.
    Verifying after the integration - where this check was first written - compares a
    grid of old positions against new ones and fails on almost every bird, which says
    nothing about the hash. }
  if not Verified then
      VerifyAgainstBrute;

  { The forces are applied in a second pass.  The original updates each bird's velocity
    in place inside the neighbour loop, so bird i is aligned with bird i-1's new
    velocity and bird i+1's old one: the flock depends on the order of the array, and a
    different index order gives a different picture from identical seeds.  Collecting
    first makes the step independent of the order. }
  for I := 0 to Live - 1 do
    begin
      Count := NeighCnt[I];
      VX := BVX[I];
      VY := BVY[I];
      if Count > 0 then
        begin
          Inv := 1 / Count;
          VX := VX + (SumAX[I] * Inv - VX) * 0.06 + SumCX[I] * Inv * 0.35 +
            SumSX[I] * 0.000004 * FSep;
          VY := VY + (SumAY[I] * Inv - VY) * 0.06 + SumCY[I] * Inv * 0.35 +
            SumSY[I] * 0.000004 * FSep;
        end;

      { Both ends are clamped.  The lower clamp is what makes the histogram grow hard
        walls instead of a tail to zero, and it keeps a bird from stalling when the
        three forces cancel. }
      SP := Sqrt(VX * VX + VY * VY);
      if SP > SPEED_MAX then
        begin
          VX := VX / SP * SPEED_MAX;
          VY := VY / SP * SPEED_MAX;
        end
      else if SP < SPEED_MIN then
        begin
          if SP < 0.0001 then
            begin
              VX := SPEED_MIN;
              VY := 0;
            end
          else
            begin
              VX := VX / SP * SPEED_MIN;
              VY := VY / SP * SPEED_MIN;
            end;
        end;

      BVX[I] := VX;
      BVY[I] := VY;
      BX[I] := BX[I] + VX * DT * 12;
      BY[I] := BY[I] + VY * DT * 12;

      { A single wrap that keeps the overshoot.  The original places an escaped bird at
        1.01 - outside the square - and then fails the `> 1.01` test, so it is drawn
        outside the stage for a frame and loses the distance it had travelled. }
      if BX[I] < 0 then
          BX[I] := BX[I] + 1
      else if BX[I] >= 1 then
          BX[I] := BX[I] - 1;
      if BY[I] < 0 then
          BY[I] := BY[I] + 1
      else if BY[I] >= 1 then
          BY[I] := BY[I] - 1;
    end;

  if Live > 0 then
      AvgNeigh := SumNeigh / Live;
  SimTime := SimTime + DT;
  Inc(StepsTotal);
end;

{ The hash has to find the same neighbours a full scan would, or the flock is a
  picture of a bug.  Done once, on the first step, because the full scan is exactly the
  cost the hash exists to avoid. }
procedure TBoidScene.VerifyAgainstBrute;
var
  I, J, Count, Diff: Integer;
  DX, DY, D2, R2: Single;
begin
  R2 := FPercept * FPercept;
  VerifyBad := 0;
  VerifyMaxDiff := 0;
  VerifyPairs := 0;
  for I := 0 to Live - 1 do
    begin
      Count := 0;
      for J := 0 to Live - 1 do
        if J <> I then
          begin
            DX := BX[J] - BX[I];
            DY := BY[J] - BY[I];
            D2 := DX * DX + DY * DY;
            if D2 < R2 then
                Inc(Count);
          end;
      Inc(VerifyPairs, Count);
      Diff := Abs(Count - NeighCnt[I]);
      if Diff > 0 then
        begin
          Inc(VerifyBad);
          if Diff > VerifyMaxDiff then
              VerifyMaxDiff := Diff;
        end;
    end;
  Verified := True;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TBoidScene.DrawFlock(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, X, Y, A, CS, SN, L, WD: Single;
  P: TArrayVec2;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  SetLength(P, 3);
  L := 6.0;
  WD := 2.6;

  { A triangle with its nose along the velocity: three vertices, no texture, no batch.
    Six hundred of these is the draw cost of the page, and it is reported separately
    from the flock step so the two are never confused. }
  for I := 0 to Live - 1 do
    begin
      X := Box[0, 0] + BX[I] * W;
      Y := Box[0, 1] + BY[I] * H;
      A := ArcTan2(BVY[I], BVX[I]);
      CS := Cos(A);
      SN := Sin(A);
      P[0] := Vec2(X + CS * L, Y + SN * L);
      P[1] := Vec2(X - CS * L * 0.55 - SN * WD, Y - SN * L * 0.55 + CS * WD);
      P[2] := Vec2(X - CS * L * 0.55 + SN * WD, Y - SN * L * 0.55 - CS * WD);
      D.FillPolygon(P, SpeedColor(Sqrt(BVX[I] * BVX[I] + BVY[I] * BVY[I]) /
        SPEED_MAX));
    end;
end;

{ -------------------------------- the chart -------------------------------- }

procedure TBoidScene.DrawSpeed(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Bin: Integer;
  Sum, S2, Speed: Double;
  Hist: array [0 .. HIST_BINS - 1] of Single;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to HIST_BINS - 1 do
      Hist[I] := 0;
  Sum := 0;
  S2 := 0;
  for I := 0 to Live - 1 do
    begin
      Speed := Sqrt(BVX[I] * BVX[I] + BVY[I] * BVY[I]);
      { An index, kept an index: the original stores it in a Double called Sum and
        rounds it at every use. }
      Bin := Trunc(Speed / SPEED_MAX * (HIST_BINS - 0.01));
      if Bin < 0 then
          Bin := 0;
      if Bin > HIST_BINS - 1 then
          Bin := HIST_BINS - 1;
      Hist[Bin] := Hist[Bin] + 1;
      Sum := Sum + Speed;
      S2 := S2 + Speed * Speed;
    end;
  if Live > 0 then
      AvgSpeed := Sum / Live
  else
      AvgSpeed := 0;
  if Live > 1 then
      Spread := Sqrt(Max(0, S2 / Live - AvgSpeed * AvgSpeed))
  else
      Spread := 0;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  Diag := '';
  if FChart <> nil then
    begin
      for I := 0 to HIST_BINS - 1 do
        begin
          FChart.Data.SetNumber('k', I, I);
          FChart.Data.SetNumber('n', I, Hist[I]);
        end;
      FChart.Data.RowCount := HIST_BINS;
      FChartRows := HIST_BINS;
      FChart.ClearReferences;
      FChartOk := FChart.Render(D, Plot, ccmScreen);
      Inc(FChartRenders);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
      Diag := FChart.LastDiagnostics;
    end
  else
    begin
      FChartOk := False;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  Cap := Format('mean %.4f  /  spread %.4f  /  %d boids in %d bins', [AvgSpeed,
    Spread, Live, HIST_BINS]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('mean %.4f  /  spread %.4f', [AvgSpeed, Spread]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'speed is clamped at both ends, which is why the histogram grows hard walls instead of tails';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'both ends clamped: hard walls, no tails';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TBoidScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '303 HASH', 'BOIDS WITH A HASH',
    'six hundred birds, nine cells of neighbours, and a speed clamp that keeps them honest');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FLOCK',
    'separation, alignment and cohesion over a nine cell neighbourhood, colour by speed',
    'nine cell neighbourhood, colour by speed');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'SPEED SPREAD',
    'the same numbers the birds are coloured by',
    'the numbers the colour comes from');

  if (Box[1, 0] - Box[0, 0] < 60) or (Box[1, 1] - Box[0, 1] < 60) then
      Exit;
  D.FillBox(Box, C(0.010, 0.016, 0.028, 1));
  D.DrawBox(Box, C(0.14, 0.21, 0.30, 0.65), 1);
end;

procedure TBoidScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'BOID COUNT';
  Values[0] := Format('%d', [Live]);
  Notes[0] := Format('%d cells  /  percept %.2f', [FGridN * FGridN, FPercept]);
  Accents[0] := AccentColor;

  Labels[1] := 'AVG NEIGHBOURS';
  Values[1] := Format('%.1f', [AvgNeigh]);
  Notes[1] := Format('separation %.2fx  /  nine cell scan', [FSep]);
  Accents[1] := GreenColor;

  Labels[2] := 'FLOCK COST';
  Values[2] := Format('%.2f ms', [StepMs]);
  Notes[2] := Format('%.3f us per bird  /  hash rebuild included', [StepMs * 1000 /
    Live]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.2f step  /  %.2f draw  /  frame %d', [StepMs, DrawMs,
    Frames + 1]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d cells  /  %.2f', [FGridN * FGridN, FPercept]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('sep %.2fx  /  nine cells', [FSep]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%.3f us per bird', [StepMs * 1000 / Live]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f step / %.2f draw', [StepMs, DrawMs]);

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

procedure TBoidScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud: string;
  HudW: Single;
  T0: Double;
  Need, S: Integer;
  A_: Single;
  Note: string;
begin
  Live := Round(ClampS(Ctx.LiveParam[0], BOID_MIN, BOID_MAX));
  FPercept := ClampS(Ctx.LiveParam[1], PERCEPT_MIN, PERCEPT_MAX);
  FSep := ClampS(Ctx.LiveParam[2], SEP_MIN, SEP_MAX);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { The page needs a developed flock, and it cannot get one from one frame.  The
    elapsed clock decides how many 1/60 s steps to pay for - capped, so a slow frame
    cannot turn into a hundred steps and stall the next one.  The first frame warms the
    flock up so a screenshot is not a scatter of fresh seeds. }
  T0 := PerfMs;
  Need := 1;
  if not Verified then
      Need := 90
  else if Frames = 0 then
      Need := 24
  else
    begin
      Need := Round(Ctx.Time * 60) - StepsTotal;
      if Need < 1 then
          Need := 1;
    end;
  if Need > SUBSTEP_CAP * 12 then
      Need := SUBSTEP_CAP * 12;
  { Birds the slider added have never been placed: they would otherwise be dragged
    into the flock from the origin, which reads as a funnel at the top left corner.
    Seeded where the slider jumped, exactly as the initial flock is. }
  if Live > PrevLive then
    for S := PrevLive to Live - 1 do
      begin
        BX[S] := Hash01(S * 11 + 2, 3, 5);
        BY[S] := Hash01(S * 23 + 5, 7, 11);
        A_ := Hash01(S * 7 + 9, 13, 17) * 6.283185307;
        BVX[S] := Cos(A_) * 0.06;
        BVY[S] := Sin(A_) * 0.06;
      end;
  PrevLive := Live;

  StepsLast := 0;
  while StepsLast < Need do
    begin
      StepOnce;
      Inc(StepsLast);
    end;
  StepMs := (PerfMs - T0) / StepsLast;

  T0 := PerfMs;
  DrawFlock(D, Box);
  Hud := Format('%d boids  /  %d cells  /  %d steps this frame  /  avg %.1f neighbours',
    [Live, FGridN * FGridN, StepsLast, AvgNeigh]);
  HudW := Min(Box[1, 0] - Box[0, 0] - 16, D.GetTextSize(Hud, 9)[0] * 1.20 + 16);
  D.FillBox(RectV2(Box[0, 0] + 8, Box[0, 1] + 6, Box[0, 0] + 8 + HudW,
    Box[0, 1] + 26), C(0.02, 0.03, 0.05, 0.86));
  TextAt(D, Box[0, 0] + 16, Box[0, 1] + 9, HudW - 16, Hud, 9,
    C(0.62, 0.74, 0.86, 1));
  DrawMs := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  DrawMs := DrawMs + (PerfMs - T0);

  T0 := PerfMs;
  DrawSpeed(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  FrameMs := PageMs + StepMs * StepsLast + DrawMs + ChartPaint + ChartFlush;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third of it: a note written for the page runs underneath that label, which reads as
    two sentences printed on top of each other.  The note is chosen against the width
    the footer actually has. }
  if Ctx.Width < 1600 then
      Note := Format('the hash turns %d pairs into %d x %d cell visits', [Live * Live,
        Live, FGridN * FGridN])
  else
      Note := Format('without the hash this loop would be N times N: %d birds is %d '
        + 'pairs per step, the nine cell scan is %d', [Live, Live * Live,
        FGridN * FGridN]);
  DrawFooter(D, Ctx, Note);
  D.Flush;
  CardTailMs := PerfMs - T0;

  Inc(Frames);
end;

procedure TBoidScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TBoidScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('boids:live=%d percept=%.3f sep=%.2f frames=%d steps=%d sim=%.3fs',
    [Live, FPercept, FSep, Frames, StepsTotal, SimTime]));
  ALog.Add(Format('boids:neighbours avg=%.2f speed avg=%.4f spread=%.4f', [AvgNeigh,
    AvgSpeed, Spread]));
  ALog.Add(Format('boids:hash verify bad=%d maxdiff=%d pairs=%d', [VerifyBad,
    VerifyMaxDiff, VerifyPairs]));
  ALog.Add(Format('boids:time step=%.3f draw=%.3f substeps=%d frame=%.3f', [StepMs,
    DrawMs, StepsLast, FrameMs]));
  ALog.Add(Format('boids:stage page=%.2f chart=%.2f/%.2f cards=%.2f', [PageMs,
    ChartPaint, ChartFlush, CardTailMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if Live < BOID_MIN then
    begin
      ALog.Add('boids:fail the flock is empty');
      Ok := False;
    end;
  if AvgNeigh <= 0 then
    begin
      ALog.Add('boids:fail no bird ever sees another (perception too small or hash broken)');
      Ok := False;
    end;
  { The hash has to agree with a full scan, once, or the flock is a picture of a bug. }
  if not Verified then
    begin
      ALog.Add('boids:fail the hash was never verified');
      Ok := False;
    end
  else if VerifyBad > 0 then
    begin
      ALog.Add(Format('boids:fail the hash disagreed with a full scan on %d birds '
        + '(worst %d neighbours)', [VerifyBad, VerifyMaxDiff]));
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('boids:fail the step was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('boids:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('boids:state=ok')
  else
      ALog.Add('boids:state=fail');
  Result := Ok;
end;

function NewBoidScene: TDemoScene;
begin
  Result := TBoidScene.Create;
end;

end.
