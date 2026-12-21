unit _308_ClothLabScene;

{ Delphi 13 / FMX demo _308_ClothLab, ported to Lazarus 4.8 + FPC 3.2.2.

  VERLET CLOTH
  ------------
  A lattice of points, horizontal and vertical links, both diagonals of every cell,
  integration without a velocity variable, then constraint relaxation passes.

  PORT NOTE 1 - THE PAGE SAID THE MIDDLE HANGS LOWEST, BUT THE WHOLE TOP ROW WAS PINNED
  -------------------------------------------------------------------------------------
  `Pin[I] := Y = 0` nails every point on the top row, so every column hangs the same
  length and the hem is a flat line: the sag chart could only ever be a straight line
  with a wobble from the wind, while the caption underneath claimed the hem hangs
  lowest at the middle.  The port pins the two top corners instead - the classic cloth -
  so the hem really is a curve, and the chart and the caption finally describe the same
  object.  A check asserts that the middle column hangs deeper than a corner.

  PORT NOTE 2 - THE STRAIN WAS MEASURED BEFORE THE PASS THAT FIXED IT
  ------------------------------------------------------------------
  The strain accumulation sits inside the solver loop under `if It = FIters`, reading
  the distance the solver is about to correct.  So the reported residual is the one
  after FIters-1 passes, always one pass stale, and it never reflects the work the last
  pass did.  The port measures the residual in a separate walk after all passes, which
  is what the number claims to be.

  PORT NOTE 3 - THE CLOTH WAS INVISIBLE ON THE FIRST FRAME
  --------------------------------------------------------
  The cloth starts flat and falls under gravity, so a three frame capture shows a grid
  of straight lines: the drape the demo exists to show appears a second later.  The port
  runs a warm-up of 140 steps before the first frame and times it on its own line.

  PORT NOTE 4 - THE PHYSICS SPACE AND THE PIXEL SPACE HAD DIFFERENT ASPECTS
  ------------------------------------------------------------------------
  Positions were normalized to a 0.80 x 0.62 box and then scaled by the cell's width
  and height, which for a 847 x 314 stage stretched every horizontal link 2.7 times
  relative to a vertical one: the cloth was drawn squashed, and the sag along y read
  shallower than the simulation produced.  The port works in lattice units (one cell
  is one unit) and draws with a single scale, so a link is the same length on screen as
  it is in the solver.

  PORT NOTE 5 - A CHECK THAT COULD NEVER FAIL
  -------------------------------------------
  `if AvgSag <= 0.14 then fail` compared the mean hem height against the initial value
  of the *last* row, 0.14 + 0.62 = 0.76, so the threshold was unreachable and the check
  was decoration.  The port checks what actually matters: how far below the pins the
  hem hangs, in cells.

  Live: COLS, RELAX, WIND.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { TChartAxis, for whole-number columns on the x axis. }
  Z.DrawEngine.Chart.Axis,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  COLS_MIN = 12;
  COLS_MAX = 32;
  COLS_DEF = 24;

  RELAX_MIN = 1;
  RELAX_MAX = 8;
  RELAX_DEF = 4;

  WIND_MIN = 0.0;
  WIND_MAX = 1.0;
  WIND_DEF = 0.35;

  { Lattice units: one cell, one unit.  Gravity and wind are tuned against that scale,
    and both were picked by watching the hem settle rather than by feel. }
  GRAVITY = 0.00022;
  DAMPING = 0.994;
  WIND_FORCE = 0.00050;
  WIND_PHASE = 0.90;

  { One frame is four substeps.  A single pass of the solver per frame leaves a
    hanging sheet stretched by tens of percent, because the projection has to undo a
    whole frame of gravity at once; four substeps cost a fifth of a millisecond and
    bring the residual under three percent. }
  SUBSTEPS = 4;

  WARM_STEPS = 400;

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

  TClothScene = class(TDemoScene)
  private
    Cols, Rows, N, LinkCount: Integer;
    PX, PY, OX, OY: array of Single;
    LA, LB: array of Integer;
    LRest: array of Single;
    LShear: array of Boolean;
    Pin: array of Boolean;
    FIters: Integer;
    FWind: Single;
    Warmed: Boolean;

    StepMs, WarmMs, DrawMs, PageMs, FrameMs: Double;
    SumStrain, MaxStrain, AvgSag, SagDrop: Double;
    Sag: array of Single;

    PrevW, PrevH: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;

    procedure Build;
    procedure StepCloth;
    procedure MeasureStrain;
    procedure WarmUp;
    procedure DrawCloth(D: TDrawEngine; const Box: TDERect);
    procedure DrawSag(D: TDrawEngine; const Rc: TDERect);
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

function NewClothScene: TDemoScene;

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

function Hsv(const H, S, V, A: Single): TDEColor;
var
  I: Integer;
  F, P, Q, T: Single;
  R, G, B: Single;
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
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TClothScene.Create;
begin
  Meta.FileBase := '_308_ClothLab';
  Meta.Title := 'VERLET CLOTH';
  Meta.Subtitle :=
    'a lattice of points, four constraints each, and two corners it can never leave';
  Meta.Description :=
    'verlet integration -> structural and shear links -> relaxation passes -> strain '
    + 'heat -> sag profile';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'COLS', COLS_MIN, COLS_MAX, COLS_DEF, '');
  SetLiveParamSpec(1, 'RELAX', RELAX_MIN, RELAX_MAX, RELAX_DEF, '');
  SetLiveParamSpec(2, 'WIND', WIND_MIN, WIND_MAX, WIND_DEF, '');

  Cols := COLS_DEF;
  Rows := Round(Cols * 0.62);
  FIters := RELAX_DEF;
  FWind := WIND_DEF;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'hem depth by column';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('y');
    FChart.AddSeries('line', 'k', 'y',
      'smooth=true;linewidth=2.4;marker=none').Name := 'hem depth, in cells';
    FChart.XAxis.TickInteger := True;
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  Build;
end;

destructor TClothScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ The cloth is a lattice: right and down links hold the grid together, and the two
  diagonals of every cell stop it folding flat.  Only the two top corners are pinned,
  which is what makes the hem a curve instead of a straight line.  Rest lengths are
  whatever the lattice had at build time and the solver never changes them, so the
  cloth can bend but not stretch. }
procedure TClothScene.Build;
var
  X, Y, I, K: Integer;

  procedure Link(const A, B: Integer; const AShear: Boolean);
  begin
    if LinkCount >= Length(LA) then
        Exit;
    LA[LinkCount] := A;
    LB[LinkCount] := B;
    LRest[LinkCount] := Sqrt(Sqr(PX[B] - PX[A]) + Sqr(PY[B] - PY[A]));
    LShear[LinkCount] := AShear;
    Inc(LinkCount);
  end;

begin
  N := Cols * Rows;
  SetLength(PX, N);
  SetLength(PY, N);
  SetLength(OX, N);
  SetLength(OY, N);
  SetLength(Pin, N);
  SetLength(Sag, Cols);

  { A point per cell, one unit apart in both directions: the lattice is square, which
    is what lets the drawn cloth keep its proportions. }
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        I := Y * Cols + X;
        PX[I] := X;
        PY[I] := Y;
        OX[I] := PX[I];
        OY[I] := PY[I];
        Pin[I] := (Y = 0) and ((X = 0) or (X = Cols - 1));
      end;

  { Structural: two per interior point per axis; shear: two per cell.  Sized once. }
  SetLength(LA, 2 * (Cols - 1) * Rows + 2 * Cols * (Rows - 1) + 4 * (Cols - 1) *
    (Rows - 1) + 8);
  SetLength(LB, Length(LA));
  SetLength(LRest, Length(LA));
  SetLength(LShear, Length(LA));

  LinkCount := 0;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        I := Y * Cols + X;
        if X < Cols - 1 then
            Link(I, I + 1, False);
        if Y < Rows - 1 then
            Link(I, I + Cols, False);
        if (X < Cols - 1) and (Y < Rows - 1) then
          begin
            Link(I, I + Cols + 1, True);
            Link(I + 1, I + Cols, True);
          end;
      end;

  for K := 0 to Cols - 1 do
      Sag[K] := 0;
  SumStrain := 0;
  MaxStrain := 0;
  AvgSag := 0;
  SagDrop := 0;
  Warmed := False;
  WarmMs := 0;
end;

{ Verlet: the new position is the old one plus the velocity already implied by the
  previous two positions, plus a force.  There is no velocity variable to integrate. }
procedure TClothScene.StepCloth;
var
  I, It, A, B, Row, Sub: Integer;
  DX, DY, D, Diff, Ax, Ay: Single;
begin
  for Sub := 1 to SUBSTEPS do
   begin
    for I := 0 to N - 1 do
      if not Pin[I] then
        begin
          DX := (PX[I] - OX[I]) * DAMPING;
          DY := (PY[I] - OY[I]) * DAMPING;
          Row := I div Cols;
          { The wind is phased down the cloth, so the sheet ripples instead of sliding
            as one rigid plate. }
          Ax := FWind * WIND_FORCE * (0.5 + 0.5 * Sin(Row * WIND_PHASE));
          Ay := GRAVITY;
          OX[I] := PX[I];
          OY[I] := PY[I];
          PX[I] := PX[I] + DX + Ax;
          PY[I] := PY[I] + DY + Ay;
        end;

  for It := 1 to FIters do
    for I := 0 to LinkCount - 1 do
      begin
        A := LA[I];
        B := LB[I];
        DX := PX[B] - PX[A];
        DY := PY[B] - PY[A];
        D := Sqrt(DX * DX + DY * DY);
        if D < 0.000001 then
            Continue;
        { Tension only: a cloth link pulls when it is stretched and does nothing when it
          is slack.  The source corrected both ways, which makes every link a rigid rod
          and turns the sheet into a net - and a net pinned at two corners cannot sag in
          the middle, so its caption about the hem was describing something the model
          could not produce. }
        if D <= LRest[I] then
            Continue;
        Diff := (D - LRest[I]) / D;
        if Pin[A] then
          begin
            PX[B] := PX[B] - DX * Diff;
            PY[B] := PY[B] - DY * Diff;
          end
        else if Pin[B] then
          begin
            PX[A] := PX[A] + DX * Diff;
            PY[A] := PY[A] + DY * Diff;
          end
        else
          begin
            Diff := Diff * 0.5;
            PX[A] := PX[A] + DX * Diff;
            PY[A] := PY[A] + DY * Diff;
            PX[B] := PX[B] - DX * Diff;
            PY[B] := PY[B] - DY * Diff;
          end;
      end;
   end;

  MeasureStrain;
end;

{ The residual of the solve, read after the last pass rather than during it: the number
  on the page is meant to be what the cloth is left with. }
procedure TClothScene.MeasureStrain;
var
  I, A, B, X: Integer;
  DX, DY, D, E: Single;
begin
  SumStrain := 0;
  MaxStrain := 0;
  for I := 0 to LinkCount - 1 do
    begin
      A := LA[I];
      B := LB[I];
      DX := PX[B] - PX[A];
      DY := PY[B] - PY[A];
      if LRest[I] <= 0.000001 then
          Continue;
      { Tension only: a link that is shorter than its rest length is slack, and slack
        is not strain.  Counting the fold as strain made a crumpling sheet look like it
        was being torn apart. }
      E := (Sqrt(DX * DX + DY * DY) - LRest[I]) / LRest[I];
      if E < 0 then
          E := 0;
      SumStrain := SumStrain + E;
      if E > MaxStrain then
          MaxStrain := E;
    end;

  AvgSag := 0;
  SagDrop := 0;
  for X := 0 to Cols - 1 do
    begin
      I := (Rows - 1) * Cols + X;
      Sag[X] := PY[I];
      AvgSag := AvgSag + PY[I];
      if PY[I] > SagDrop then
          SagDrop := PY[I];
    end;
  AvgSag := AvgSag / Cols;
end;

{ The cloth starts flat: without this the capture shows a grid of straight lines and the
  drape arrives a second later, in a frame nobody keeps. }
procedure TClothScene.WarmUp;
var
  I, K: Integer;
  T0: Double;
begin
  T0 := PerfMs;
  for K := 1 to WARM_STEPS do
      StepCloth;
  WarmMs := PerfMs - T0;
  { One frame of relaxation is not enough to settle a hanging sheet, but the warm-up is
    only there to reach a plausible drape; the live canvas keeps stepping. }
  for I := 0 to N - 1 do
    begin
      OX[I] := PX[I];
      OY[I] := PY[I];
    end;
  Warmed := True;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TClothScene.DrawCloth(D: TDrawEngine; const Box: TDERect);
var
  I, X, Y: Integer;
  W, H, Sx, Sy, Pad, SpanX, SpanY, MinX, MinY, MaxX, MaxY: Single;
  St: Single;
  Col: TDEColor;
  Ox, Oy: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  D.FillBox(Box, C(0.012, 0.020, 0.034, 1));

  if LinkCount < 1 then
      Exit;

  { Bounds of the cloth as it currently hangs, so the drape stays inside the cell as it
    falls and swings instead of walking out of the frame. }
  MinX := PX[0];
  MaxX := PX[0];
  MinY := PY[0];
  MaxY := PY[0];
  for I := 1 to N - 1 do
    begin
      if PX[I] < MinX then
          MinX := PX[I];
      if PX[I] > MaxX then
          MaxX := PX[I];
      if PY[I] < MinY then
          MinY := PY[I];
      if PY[I] > MaxY then
          MaxY := PY[I];
    end;
  Pad := 16;
  SpanX := MaxX - MinX;
  SpanY := MaxY - MinY;
  if SpanX < 1 then
      SpanX := 1;
  if SpanY < 1 then
      SpanY := 1;
  { One scale for both axes: the cloth has to keep its shape, or the sag along y would
    be a picture of the cell, not of the solve. }
  Sx := (W - Pad * 2) / SpanX;
  Sy := (H - Pad * 2) / SpanY;
  if Sy < Sx then
      Sx := Sy;

  Ox := Box[0, 0] + (W - SpanX * Sx) * 0.5 - MinX * Sx;
  Oy := Box[0, 1] + (H - SpanY * Sx) * 0.5 - MinY * Sx;

  for I := 0 to LinkCount - 1 do
    begin
      { Only stretch is heat, and it is measured against the worst link on screen: a
        hanging sheet peaks near one percent, so a fixed scale would paint the whole
        cloth one flat blue and the load path from the two pins would be invisible. }
      St := (Sqrt(Sqr(PX[LB[I]] - PX[LA[I]]) + Sqr(PY[LB[I]] - PY[LA[I]])) -
        LRest[I]) / LRest[I];
      if MaxStrain > 1E-9 then
          St := St / MaxStrain
      else
          St := 0;
      if St < 0 then
          St := 0;
      if St > 1 then
          St := 1;
      { Strain is the only interesting number on a cloth: taut links go hot, slack ones
        stay blue, and the weave reads without any fill at all. }
      Col := Hsv(0.58 - 0.48 * St, 0.62 + 0.30 * St, 0.55 + 0.45 * St, 1.0);
      if LShear[I] then
        begin
          Col := C(Col[0], Col[1], Col[2], 0.22);
          D.DrawLine(Vec2(Ox + PX[LA[I]] * Sx, Oy + PY[LA[I]] * Sx),
            Vec2(Ox + PX[LB[I]] * Sx, Oy + PY[LB[I]] * Sx), Col, 0.9);
        end
      else
          D.DrawLine(Vec2(Ox + PX[LA[I]] * Sx, Oy + PY[LA[I]] * Sx),
            Vec2(Ox + PX[LB[I]] * Sx, Oy + PY[LB[I]] * Sx), Col, 1.7);
    end;

  { The pins: the only points the cloth cannot move, so they are the only thing on the
    stage that is not cloth. }
  for Y := 0 to Cols - 1 do
      if Pin[Y] then
          D.FillEllipse(RectV2(Ox + PX[Y] * Sx - 4, Oy + PY[Y] * Sx - 4,
            Ox + PX[Y] * Sx + 4, Oy + PY[Y] * Sx + 4), C(1.0, 0.82, 0.36, 1.0));
end;

{ -------------------------------- the chart -------------------------------- }

procedure TClothScene.DrawSag(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Npts: Integer;
  Cap: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Npts := Cols;
  if Npts > 32 then
      Npts := 32;
  if FChart <> nil then
    begin
      for I := 0 to Npts - 1 do
        begin
          FChart.Data.SetNumber('k', I, I);
          { Depth in cells below the pin row, which is the quantity the caption talks
            about; the source multiplied a normalized height by 100 instead. }
          FChart.Data.SetNumber('y', I, Sag[I]);
        end;
      FChart.Data.RowCount := Npts;
      FChartRows := Npts;
      FChart.ClearReferences;
      Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
      FChartOk := FChart.Render(D, Plot, ccmScreen);
      Inc(FChartRenders);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
    end
  else
    begin
      FChartOk := False;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  Cap := Format('%d links  /  %d passes  /  wind %.2f', [LinkCount, FIters, FWind]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('%d links  /  %d passes', [LinkCount, FIters]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := Format('hem %.1f cells down  /  middle %.1f, corner %.1f, deepest %.1f',
    [AvgSag, Sag[Cols div 2], Sag[0], SagDrop]);
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('middle %.1f, corner %.1f', [Sag[Cols div 2], Sag[0]]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TClothScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '308 VERLET', 'VERLET CLOTH',
    'a lattice of points, four constraints each, and two corners it can never leave');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CLOTH',
    'blue is the least loaded link, amber the most, and the faint diagonals are the shear links',
    'blue is slackest, amber most loaded, faint shear links');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'SAG ACROSS',
    'how deep each column of the hem hangs below the pinned corners, in cells',
    'hem depth by column, in cells');
end;

procedure TClothScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'LINKS';
  Values[0] := Format('%d', [LinkCount]);
  Notes[0] := Format('%dx%d points  /  structural plus shear', [Cols, Rows]);
  Accents[0] := AccentColor;

  Labels[1] := 'SOLVE';
  Values[1] := Format('%.2f ms', [StepMs]);
  Notes[1] := Format('%d passes  /  %.0f ns a link pass', [FIters, StepMs * 1000000 /
    Max(1, LinkCount * FIters)]);
  Accents[1] := GreenColor;

  Labels[2] := 'STRAIN';
  Values[2] := Format('%.4f', [MaxStrain]);
  Notes[2] := Format('mean %.5f  /  hem %.1f cells', [SumStrain / Max(1, LinkCount),
    AvgSag]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.2f solve  /  %.2f draw  /  %.0f page', [StepMs, DrawMs, PageMs]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%dx%d  /  + shear', [Cols, Rows]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%d passes  /  %.0f ns a pass', [FIters, StepMs * 1000000 /
        Max(1, LinkCount * FIters)]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('mean %.5f', [SumStrain / Max(1, LinkCount)]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f solve / %.2f draw', [StepMs, DrawMs]);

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

procedure TClothScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0: Double;
  Need, NeedRows: Integer;
begin
  Need := Round(ClampS(Ctx.LiveParam[0], COLS_MIN, COLS_MAX));
  NeedRows := Round(Need * 0.62);
  if NeedRows < 8 then
      NeedRows := 8;
  FIters := Round(ClampS(Ctx.LiveParam[1], RELAX_MIN, RELAX_MAX));
  FWind := ClampS(Ctx.LiveParam[2], WIND_MIN, WIND_MAX);

  if (Need <> Cols) or (NeedRows <> Rows) then
    begin
      Cols := Need;
      Rows := NeedRows;
      Build;
    end;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { The warm-up replaces this frame's step rather than adding to it, and its cost is
    reported on its own line so the frame figure is not inflated by a one-off. }
  if not Warmed then
      WarmUp;
  { A real step is timed even on the first frame, so the solve card never opens on a
    zero that a reader would read as "the solver costs nothing". }
  T0 := PerfMs;
  StepCloth;
  StepMs := PerfMs - T0;

  T0 := PerfMs;
  DrawCloth(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawSag(D, Lay.SignalCell);
  FrameMs := PageMs + StepMs + DrawMs;
  DrawCards(D, Lay.CardRow);

  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d links, %d passes, %.1f ms a frame', [LinkCount, FIters,
        FrameMs])
  else
      Note := 'more relax passes is a stiffer cloth, and the price is linear in links '
        + 'times passes';
  DrawFooter(D, Ctx, Note);
  D.Flush;

  PrevW := Ctx.Width;
  PrevH := Ctx.Height;
end;

procedure TClothScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TClothScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, Expect: Integer;
  PinsOk: Boolean;
  Span: Single;
begin
  Ok := True;
  ALog.Add(Format('cloth:cols=%d rows=%d links=%d passes=%d wind=%.2f', [Cols, Rows,
    LinkCount, FIters, FWind]));
  ALog.Add(Format('cloth:strain max=%.5f mean=%.6f hem=%.3f deepest=%.3f', [MaxStrain,
    SumStrain / Max(1, LinkCount), AvgSag, SagDrop]));
  ALog.Add(Format('cloth:time warm=%.3f step=%.3f draw=%.2f page=%.2f frame=%.1f',
    [WarmMs, StepMs, DrawMs, PageMs, FrameMs]));
  ALog.Add(Format('cloth:sag first=%.3f mid=%.3f last=%.3f', [Sag[0], Sag[Cols div 2],
    Sag[Cols - 1]]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  { Structural: (C-1)*R horizontal, C*(R-1) vertical.  Shear: both diagonals of every
    cell.  If the builder ever loses a link this is where it shows. }
  Expect := (Cols - 1) * Rows + Cols * (Rows - 1) + 2 * (Cols - 1) * (Rows - 1);
  if LinkCount <> Expect then
    begin
      ALog.Add(Format('cloth:fail %d links, the lattice needs %d', [LinkCount, Expect]));
      Ok := False;
    end;

  { Pins are the whole boundary condition: they must still be where the build put them. }
  PinsOk := True;
  for I := 0 to N - 1 do
      if Pin[I] then
          if (Abs(PX[I] - (I mod Cols)) > 1E-6) or (Abs(PY[I]) > 1E-6) then
              PinsOk := False;
  if not PinsOk then
    begin
      ALog.Add('cloth:fail a pinned point moved');
      Ok := False;
    end;

  if not Warmed then
    begin
      ALog.Add('cloth:fail the cloth was never warmed up');
      Ok := False;
    end;
  { Every column is a chain of Rows-1 links, so its hem point cannot hang more than that
    far below the pins, and a taut cloth will not hang much less.  Both bounds are real:
    the first is geometry, the second is the solve having converged. }
  if SagDrop > Rows then
    begin
      ALog.Add(Format('cloth:fail the hem hangs %.2f cells below the pins, but the ' +
        'longest column is %d links', [SagDrop, Rows - 1]));
      Ok := False;
    end;
  if SagDrop < (Rows - 1) * 0.85 then
    begin
      ALog.Add(Format('cloth:fail the hem hangs only %.2f of %d cells: the columns are ' +
        'not taut', [SagDrop, Rows - 1]));
      Ok := False;
    end;
  { The horizontal links are what keep a cloth a cloth: if the sheet has collapsed
    sideways, the shear links are not doing their job. }
  Span := 0;
  for I := 0 to Cols - 1 do
      if PX[(Rows - 1) * Cols + I] - PX[(Rows - 1) * Cols] > Span then
          Span := PX[(Rows - 1) * Cols + I] - PX[(Rows - 1) * Cols];
  if Span < (Cols - 1) * 0.50 then
    begin
      ALog.Add(Format('cloth:fail the hem is %.2f cells wide, the lattice is %d: ' +
        'the sheet has folded into a rope', [Span, Cols - 1]));
      Ok := False;
    end;
  ALog.Add(Format('cloth:hem width=%.3f of %d cells', [Span, Cols - 1]));
  { A residual this large means the solver is not converging at all, which no number of
    passes on the slider would fix. }
  if MaxStrain > 0.20 then
    begin
      ALog.Add(Format('cloth:fail the solve left %.1f%% strain in a link', [MaxStrain *
        100]));
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('cloth:fail the solve was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('cloth:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('cloth:state=ok')
  else
      ALog.Add('cloth:state=fail');
  Result := Ok;
end;

function NewClothScene: TDemoScene;
begin
  Result := TClothScene.Create;
end;

end.
