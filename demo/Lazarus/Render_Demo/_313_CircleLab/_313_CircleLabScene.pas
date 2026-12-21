unit _313_CircleLabScene;

{ Delphi 13 / FMX demo _313_CircleLab, ported to Lazarus 4.8 + FPC 3.2.2.

  SMALLEST ENCLOSING CIRCLE
  -------------------------
  Support, rescan, support again.  The left cell is the circle, the right cell is its radius
  over prefixes, the cards carry the test count.

  PORT NOTE 1 - THE CHART PLOTTED A HUNDRED TIMES THE RADIUS ON THE CARD
  ---------------------------------------------------------------------
  `Grow[I] * 100` on the chart, `radius %.4f` on the caption and `%.4f` on the card.  Three
  numbers for one quantity, two of them in different units, and the reader has no way to tell
  which is which.  The port plots the radius.

  PORT NOTE 2 - THE PAGE NEVER CHECKED THAT THE CIRCLE WAS THE SMALLEST
  --------------------------------------------------------------------
  The source checks that every point is inside the circle it just built.  A circle of radius
  ten around every point passes that.  The port also checks that the support points sit on
  the boundary - that is what makes the circle optimal rather than merely containing - and
  compares the whole answer against an exhaustive search over all pairs and all triples on a
  small prefix, which is the only check that can catch an incremental pass that quit early.

  PORT NOTE 3 - THE CLAIM ABOUT THE ORDER WAS NEVER MEASURED
  ----------------------------------------------------------
  The footer says a good order keeps the support small, and the page never tries two orders.
  The port solves the same points in the natural order and in the reversed order, and checks
  that both find the same circle at very different test counts: the answer is a property of
  the point set, the cost is a property of the order.

  PORT NOTE 4 - MONOTONE BY CONSTRUCTION, UNTIL SOMETHING BREAKS IT
  ----------------------------------------------------------------
  The radius of the smallest circle of a prefix cannot fall as the prefix grows, and the whole
  chart rests on that.  The port checks it on the sampled curve instead of trusting the
  theorem through a bug.

  Live: POINTS, SPREAD, SEED.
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
  POINTS_MIN = 20;
  POINTS_MAX = 400;
  POINTS_DEF = 220;

  SPREAD_MIN = 0.05;
  SPREAD_MAX = 0.45;
  SPREAD_DEF = 0.26;

  SEED_MIN = 0.0;
  SEED_MAX = 1.0;
  SEED_DEF = 0.42;

  GROW_N = 64;

  { The exhaustive check runs on this many points: all pairs and all triples of them, which is
    ten thousand circles and four hundred thousand containment tests. }
  BRUTE_N = 40;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  { Displacement inside Sqr(CR) that still counts as inside: the comparisons are in squared
    normalised units, where a point on the boundary differs from it by rounding only. }
  INSIDE_EPS = 1.0E-6;

  { How far a support point may sit off the circle before the support is wrong. }
  BOUNDARY_EPS = 1.0E-3;

type
  TIntArr = array of Integer;
  TFloatArr = array of Single;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TCircleScene = class(TDemoScene)
  private
    PX, PY: TFloatArr;
    PointCount: Integer;
    FSpread, FSeed: Single;
    CX, CY, CR: Single;
    Support: TIntArr;
    SupportCount: Integer;
    Grow: array [0 .. GROW_N - 1] of Single;
    BuildMs, DrawMs, FrameMs, PageMs, WarmMs: Double;
    Tests, TestsReversed: Integer;
    RadiusReversed, RadiusBrute: Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;

    procedure AllocPoints;
    procedure Scatter;
    function Inside(const AX, AY: Single): Boolean;
    function SolveOrder(const AOrder: TIntArr; out ACX, ACY, ACR: Single;
      out ATests, ASupportCount: Integer; out ASupport: TIntArr;
      out AGrow: TFloatArr): Boolean;
    procedure BuildCircle;
    procedure DrawCircle(D: TDrawEngine; const Box: TDERect);
    procedure DrawGrow(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext; const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckOptimal(const ALog: TStrings): Boolean;
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewCircleScene: TDemoScene;

implementation

function V2(const X, Y: Single): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

procedure Stroke(D: TDrawEngine; const P: TArrayVec2; const AColor: TDEColor;
  const AWidth: Single);
var
  I: Integer;
begin
  if Length(P) < 2 then
      Exit;
  for I := 0 to Length(P) - 2 do
      D.DrawLine(V2(P[I][0], P[I][1]), V2(P[I + 1][0], P[I + 1][1]), AColor, AWidth);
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
  StageW_ := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) * STAGE_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW_, Result.Content[0, 1] + Top);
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
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15, InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10, MutedColor);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TCircleScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_313_CircleLab';
  Meta.Title := 'SMALLEST ENCLOSING CIRCLE';
  Meta.Subtitle := 'three points at a time, and a circle that can never shrink again';
  Meta.Description :=
    'hashed scatter -> incremental support -> circumcircle of two or three -> radius per '
    + 'prefix -> running growth';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', POINTS_MIN, POINTS_MAX, POINTS_DEF, '');
  SetLiveParamSpec(1, 'SPREAD', SPREAD_MIN, SPREAD_MAX, SPREAD_DEF, '');
  SetLiveParamSpec(2, 'SEED', SEED_MIN, SEED_MAX, SEED_DEF, '');

  PointCount := POINTS_DEF;
  FSpread := SPREAD_DEF;
  FSeed := SEED_DEF;
  SupportCount := 0;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    { The cell chrome already says RADIUS GROWTH. }
    FChart.ShowTitle := False;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('t');
    FChart.Data.AddColumn('r');
    FChart.AddSeries('line', 't', 'r',
      { smooth=true in this chart build emits the spline as detached dashes at this point
        density, so the curve reads as a broken line.  A polyline through the samples is the
        honest shape anyway: the radius only moves when the support changes. }
      'smooth=false;linewidth=2.0;marker=none').Name := 'radius';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  AllocPoints;
  Scatter;
  { Timed separately: the build is what the page is about, so it is measured before the clock
    the cards report is started. }
  WarmMs := PerfMs;
  BuildCircle;
  WarmMs := PerfMs - WarmMs;
  for I := 0 to GROW_N - 1 do
      if Grow[I] <= 0 then
          Grow[I] := CR;
end;

destructor TCircleScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TCircleScene.AllocPoints;
begin
  if Length(PX) <> POINTS_MAX then
      SetLength(PX, POINTS_MAX);
  if Length(PY) <> POINTS_MAX then
      SetLength(PY, POINTS_MAX);
  if Length(Support) <> 3 then
      SetLength(Support, 3);
end;

{ A polar scatter with an elliptical bias, so the answer is not a circle for free. }
procedure TCircleScene.Scatter;
var
  I: Integer;
  A, R, U: Single;
begin
  for I := 0 to PointCount - 1 do
    begin
      A := Hash01(I, 11, 3) * 6.28318 + FSeed * 6.28318;
      U := Hash01(I, 19, 7);
      R := Sqrt(U) * FSpread * 1.7;
      PX[I] := 0.5 + Cos(A) * R;
      PY[I] := 0.5 + Sin(A) * R * 0.82;
    end;
end;

function TCircleScene.Inside(const AX, AY: Single): Boolean;
begin
  Result := Sqr(AX - CX) + Sqr(AY - CY) <= Sqr(CR) + INSIDE_EPS;
end;

{ Incremental Welzl on an explicit order: take the points in the given order, and whenever one
  falls outside the circle it becomes part of the support, which forces a second and then a
  third pass over the points before it.  The circle only ever grows, so the final radius is
  the smallest one that holds every point of the prefix.

  The circle state lives in the caller's fields for the page run and in local variables for
  the order comparison, which is why the routine takes an order and returns everything it
  found instead of reading the page's fields. }
function TCircleScene.SolveOrder(const AOrder: TIntArr; out ACX, ACY, ACR: Single;
  out ATests, ASupportCount: Integer; out ASupport: TIntArr; out AGrow: TFloatArr): Boolean;
var
  I, J, K, N, K2, Filled: Integer;
  LX, LY, LR: Single;
  LSup: TIntArr;

  function InsideL(const X, Y: Single): Boolean;
  begin
    Result := Sqr(X - LX) + Sqr(Y - LY) <= Sqr(LR) + INSIDE_EPS;
  end;

  procedure From2L(const A, B: Integer);
  var
    IA, IB: Integer;
  begin
    IA := AOrder[A];
    IB := AOrder[B];
    LX := (PX[IA] + PX[IB]) * 0.5;
    LY := (PY[IA] + PY[IB]) * 0.5;
    LR := Sqrt(Sqr(PX[IA] - PX[IB]) + Sqr(PY[IA] - PY[IB])) * 0.5;
    LSup[0] := IA;
    LSup[1] := IB;
    ASupportCount := 2;
  end;

  procedure From3L(const A, B, C: Integer);
  var
    IA, IB, IC: Integer;
    AX_, AY_, BX_, BY_, DX_, DY_, E, F, D: Single;
  begin
    IA := AOrder[A];
    IB := AOrder[B];
    IC := AOrder[C];
    AX_ := PX[IA];
    AY_ := PY[IA];
    BX_ := PX[IB] - AX_;
    BY_ := PY[IB] - AY_;
    DX_ := PX[IC] - AX_;
    DY_ := PY[IC] - AY_;
    D := 2 * (BX_ * DY_ - BY_ * DX_);
    if Abs(D) < 1.0E-7 then
      begin
        From2L(A, B);
        if Sqr(PX[IC] - LX) + Sqr(PY[IC] - LY) > Sqr(LR) + INSIDE_EPS then
          begin
            From2L(A, C);
            if Sqr(PX[IB] - LX) + Sqr(PY[IB] - LY) > Sqr(LR) + INSIDE_EPS then
                From2L(B, C);
          end;
        Exit;
      end;
    E := Sqr(BX_) + Sqr(BY_);
    F := Sqr(DX_) + Sqr(DY_);
    LX := AX_ + (DY_ * E - BY_ * F) / D;
    LY := AY_ + (BX_ * F - DX_ * E) / D;
    LR := Sqrt(Sqr(LX - AX_) + Sqr(LY - AY_));
    LSup[0] := IA;
    LSup[1] := IB;
    LSup[2] := IC;
    ASupportCount := 3;
    if (LX <> LX) or (LY <> LY) or (LR <> LR) or (LR > 1.0E5) then
      begin
        From2L(A, B);
        if Sqr(PX[IC] - LX) + Sqr(PY[IC] - LY) > Sqr(LR) + INSIDE_EPS then
            From2L(A, C);
      end;
  end;

begin
  N := Length(AOrder);
  Result := N > 0;
  SetLength(LSup, 3);
  SetLength(AGrow, GROW_N);
  if N = 0 then
    begin
      ACX := 0;
      ACY := 0;
      ACR := 0;
      ATests := 0;
      ASupportCount := 0;
      Exit;
    end;

  LX := PX[AOrder[0]];
  LY := PY[AOrder[0]];
  LR := 0;
  LSup[0] := AOrder[0];
  LSup[1] := AOrder[0];
  LSup[2] := AOrder[0];
  ASupportCount := 1;
  ATests := 0;
  Filled := 0;

  for I := 1 to N - 1 do
    begin
      Inc(ATests);
      if not InsideL(PX[AOrder[I]], PY[AOrder[I]]) then
        begin
          From2L(I, 0);
          for J := 0 to I - 1 do
            begin
              Inc(ATests);
              if not InsideL(PX[AOrder[J]], PY[AOrder[J]]) then
                begin
                  From2L(I, J);
                  for K := 0 to J - 1 do
                    begin
                      Inc(ATests);
                      if not InsideL(PX[AOrder[K]], PY[AOrder[K]]) then
                          From3L(I, J, K);
                    end;
                end;
            end;
        end;

      { The radius is sampled as the loop runs, which is the only way to plot a curve that can
        only step up: it is the state of the same search.  Bucketed by I * GROW_N div N rather
        than by a stride, because a stride leaves the last bucket on the radius from before the
        final point was added and the curve then ends below the number on the card. }
      K2 := (I * GROW_N) div N;
      if (K2 >= 0) and (K2 < GROW_N) then
        begin
          AGrow[K2] := LR;
          if K2 + 1 > Filled then
              Filled := K2 + 1;
        end;
    end;
  while Filled < GROW_N do
    begin
      AGrow[Filled] := LR;
      Inc(Filled);
    end;

  ACX := LX;
  ACY := LY;
  ACR := LR;
  ASupport := LSup;

  { Every point of the prefix must be inside the circle this pass produced.  A pass that quit
    early passes every other test on the page. }
  Result := True;
  for I := 0 to N - 1 do
      if Sqr(PX[AOrder[I]] - LX) + Sqr(PY[AOrder[I]] - LY) > Sqr(LR) + INSIDE_EPS then
        begin
          Result := False;
          Break;
        end;
end;

procedure TCircleScene.BuildCircle;
var
  Order, Sup: TIntArr;
  I, Cnt: Integer;
  GT: TFloatArr;
begin
  SetLength(Order, PointCount);
  for I := 0 to PointCount - 1 do
      Order[I] := I;

  SolveOrder(Order, CX, CY, CR, Tests, Cnt, Sup, GT);
  SupportCount := Cnt;
  for I := 0 to 2 do
      if I < Length(Sup) then
          Support[I] := Sup[I]
      else
          Support[I] := 0;
  for I := 0 to GROW_N - 1 do
      if I < Length(GT) then
          Grow[I] := GT[I]
      else
          Grow[I] := CR;
  Order := nil;
  Sup := nil;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TCircleScene.DrawCircle(D: TDrawEngine; const Box: TDERect);
var
  I, J: Integer;
  W, H, S, Ox, Oy, A, X, Y: Single;
  P: TArrayVec2;
  Cap: string;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { One scale for both axes: a smallest circle drawn as an ellipse is a page that argues
    against its own title.  Square and centred, with six pixels of air. }
  S := H - 12;
  if (W - 12) * 0.62 < S then
      S := (W - 12) * 0.62;
  if S < 60 then
      Exit;
  Ox := Box[0, 0] + 6;
  if Box[1, 0] - (Ox + S + 26 + 250) <= 200 then
      Ox := Ox + Max(0.0, (W - (S + 26 + 210)) * 0.5);
  Oy := Box[0, 1] + (H - S) * 0.5;

  D.DrawBox(RectV2(Ox, Oy, Ox + S, Oy + S), C(0.14, 0.20, 0.28, 0.7), 1);

  for I := 0 to PointCount - 1 do
    begin
      X := Ox + PX[I] * S;
      Y := Oy + PY[I] * S;
      D.FillEllipse(RectV2(X - 1.8, Y - 1.8, X + 1.8, Y + 1.8), C(0.40, 0.58, 0.76, 1));
    end;

  { The circle is a stroke of ninety six chords: the engine has no arc, and a polygon of
    chords is exactly what a circle is at this size. }
  SetLength(P, 97);
  for I := 0 to 96 do
    begin
      A := I / 96 * 6.28318;
      P[I] := V2(Ox + CX * S + Cos(A) * CR * S, Oy + CY * S + Sin(A) * CR * S);
    end;
  Stroke(D, P, C(1.0, 0.74, 0.30, 1.0), 2.6);

  for I := 0 to SupportCount - 1 do
    begin
      J := Support[I];
      if (J < 0) or (J >= PointCount) then
          Continue;
      X := Ox + PX[J] * S;
      Y := Oy + PY[J] * S;
      D.FillEllipse(RectV2(X - 5, Y - 5, X + 5, Y + 5), C(1.0, 0.95, 0.72, 1.0));
    end;

  X := Ox + CX * S;
  Y := Oy + CY * S;
  D.FillEllipse(RectV2(X - 2.4, Y - 2.4, X + 2.4, Y + 2.4), C(1.0, 0.35, 0.45, 1.0));

  Cap := Format('r %.4f  centre %.3f %.3f', [CR, CX, CY]);
  TextAt(D, Ox, Oy + S + 8, S + 200, Cap, 11, InkColor);

  { The method, in the width the square leaves over.  Skipped rather than squeezed when the
    cell is the narrow one. }
  if Box[1, 0] - (Ox + S + 250) <= 200 then
      Exit;
  X := Ox + S + 34;
  Cap := 'THE METHOD';
  TextAt(D, X, Oy + 4, 260, Cap, 10, AmberColor);
  Cap := 'grow, rescan, grow again';
  TextAt(D, X, Oy + 30, 300, Cap, 13, InkColor);
  Cap := 'a point outside becomes support';
  TextAt(D, X, Oy + 56, 300, Cap, 12, MutedColor);
  Cap := 'two or three points fix the circle';
  TextAt(D, X, Oy + 78, 300, Cap, 12, MutedColor);
  Cap := 'pale dots: the support';
  TextAt(D, X, Oy + 118, 300, Cap, 11, MutedColor);
  Cap := 'red dot: the centre it forces';
  TextAt(D, X, Oy + 138, 300, Cap, 11, MutedColor);
  Cap := Format('%d tests, this order', [Tests]);
  TextAt(D, X, Oy + 172, 300, Cap, 11, GreenColor);
  Cap := 'the order changes the cost';
  TextAt(D, X, Oy + 192, 300, Cap, 11, MutedColor);
end;

procedure TCircleScene.DrawGrow(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Cap: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  if FChart <> nil then
    begin
      for I := 0 to GROW_N - 1 do
        begin
          FChart.Data.SetNumber('t', I, I);
          { The radius in its own unit, the same number the card and the caption print. }
          FChart.Data.SetNumber('r', I, Grow[I]);
        end;
      FChart.Data.RowCount := GROW_N;
      FChartRows := GROW_N;
      FChart.ClearReferences;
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
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  Cap := Format('radius %.4f  /  support %d  /  %d point tests', [CR, SupportCount, Tests]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('r %.4f  /  %d tests', [CR, Tests]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36, Cap, 10,
    InkColor);
  Cap := 'the radius never falls: each prefix can only push the circle out';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'each prefix can only push the circle out';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36, Cap,
    9.5, MutedColor);
end;

procedure TCircleScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '313 CIRCLE', 'SMALLEST ENCLOSING CIRCLE',
    'three points at a time, and a circle that can never shrink again');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CIRCLE',
    'pale points are the support, and the red dot is the centre it forces',
    'pale dots support, red dot centre');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'RADIUS GROWTH',
    'one radius per prefix of the point order', 'radius per prefix');
end;

procedure TCircleScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'POINT COUNT';
  Values[0] := Format('%d', [PointCount]);
  Notes[0] := Format('support %d  /  three is the most it can be', [SupportCount]);
  Accents[0] := AccentColor;

  Labels[1] := 'RADIUS';
  Values[1] := Format('%.4f', [CR]);
  Notes[1] := Format('centre %.3f %.3f  /  normalised', [CX, CY]);
  Accents[1] := GreenColor;

  Labels[2] := 'BUILD COST';
  Values[2] := Format('%.2f ms', [BuildMs]);
  Notes[2] := Format('%d tests  /  %.2f us a test', [Tests, BuildMs * 1000.0 /
    Max(1.0, Tests)]);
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
      Notes[3] := Format('%.2f build / %.2f draw / %.2f chrome', [BuildMs, DrawMs,
        FrameMs - BuildMs - DrawMs]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('support %d of 3', [SupportCount]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('centre %.3f %.3f', [CX, CY]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%d tests', [Tests]);
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f build / %.2f draw', [BuildMs, DrawMs]);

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
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K], 8.5,
            Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K], Notes[K],
        Accents[K]);
end;

procedure TCircleScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0, TFrame: Double;
  Need: Integer;
begin
  TFrame := PerfMs;

  Need := Round(ClampS(Ctx.LiveParam[0], POINTS_MIN, POINTS_MAX));
  FSpread := ClampS(Ctx.LiveParam[1], SPREAD_MIN, SPREAD_MAX);
  FSeed := ClampS(Ctx.LiveParam[2], SEED_MIN, SEED_MAX);
  if Need <> PointCount then
      begin
        PointCount := Need;
        Scatter;
      end;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { Rebuilt every frame in the source, because the scatter moves with the sliders; the cost
    of that is on the card. }
  T0 := PerfMs;
  Scatter;
  BuildCircle;
  BuildMs := PerfMs - T0;

  T0 := PerfMs;
  DrawCircle(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawGrow(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('%d points, %d tests, radius %.4f', [PointCount, Tests, CR])
  else
      Note := 'the third pass is the expensive one, which is why a good order keeps the '
        + 'support small';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure TCircleScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

{ Exhaustive smallest circle over the first N points: every pair is a diameter, every triple
  is a circumcircle, keep the smallest one that holds them all.  Slow, obvious, and impossible
  to be incrementally wrong - which is exactly what a check of an incremental algorithm
  needs to be. }
function BruteCircle(const PX, PY: TFloatArr; const N: Integer; out AX, AY,
  AR: Single): Boolean;
var
  I, J, K: Integer;
  BX, BY, BR, TX, TY, TR, E, F, D, AXX, AYY, BXX, BYY, DXX, DYY: Single;
  Ok: Boolean;

  function Holds(const CXc, CYc, R: Single): Boolean;
  var
    Q: Integer;
  begin
    Result := True;
    for Q := 0 to N - 1 do
        if Sqr(PX[Q] - CXc) + Sqr(PY[Q] - CYc) > Sqr(R) + 1.0E-5 then
          begin
            Result := False;
            Exit;
          end;
  end;

begin
  Result := False;
  BX := 0;
  BY := 0;
  BR := 1.0E9;
  Ok := False;

  for I := 0 to N - 1 do
    for J := I + 1 to N - 1 do
      begin
        TX := (PX[I] + PX[J]) * 0.5;
        TY := (PY[I] + PY[J]) * 0.5;
        TR := Sqrt(Sqr(PX[I] - PX[J]) + Sqr(PY[I] - PY[J])) * 0.5;
        if (TR < BR) and Holds(TX, TY, TR) then
          begin
            BX := TX;
            BY := TY;
            BR := TR;
            Ok := True;
          end;
      end;

  for I := 0 to N - 1 do
    for J := I + 1 to N - 1 do
      for K := J + 1 to N - 1 do
        begin
          AXX := PX[I];
          AYY := PY[I];
          BXX := PX[J] - AXX;
          BYY := PY[J] - AYY;
          DXX := PX[K] - AXX;
          DYY := PY[K] - AYY;
          D := 2 * (BXX * DYY - BYY * DXX);
          if Abs(D) < 1.0E-9 then
              Continue;
          E := Sqr(BXX) + Sqr(BYY);
          F := Sqr(DXX) + Sqr(DYY);
          TX := AXX + (DYY * E - BYY * F) / D;
          TY := AYY + (BXX * F - DXX * E) / D;
          TR := Sqrt(Sqr(TX - AXX) + Sqr(TY - AYY));
          if (TR < BR) and Holds(TX, TY, TR) then
            begin
              BX := TX;
              BY := TY;
              BR := TR;
              Ok := True;
            end;
        end;

  AX := BX;
  AY := BY;
  AR := BR;
  Result := Ok;
end;

function TCircleScene.CheckOptimal(const ALog: TStrings): Boolean;
var
  Order, Sup: TIntArr;
  I, Cnt, CntRev, TestsRev, N: Integer;
  Rc, Ry, Rr, MaxOff, DX, DY, Dist, MonoMin: Single;
  Dummy: TFloatArr;
  OnBoundary: Boolean;
  Mono: Boolean;
begin
  Result := True;

  { 1. The support points sit on the boundary.  A circle that merely contains the points can
       have any radius; the ones that touch it are what make this one the smallest. }
  OnBoundary := True;
  MaxOff := 0;
  for I := 0 to SupportCount - 1 do
    begin
      if (Support[I] < 0) or (Support[I] >= PointCount) then
        begin
          OnBoundary := False;
          Continue;
        end;
      DX := PX[Support[I]] - CX;
      DY := PY[Support[I]] - CY;
      Dist := Sqrt(Sqr(DX) + Sqr(DY));
      if Abs(Dist - CR) > MaxOff then
          MaxOff := Abs(Dist - CR);
      if Abs(Dist - CR) > BOUNDARY_EPS then
          OnBoundary := False;
    end;
  ALog.Add(Format('circle:support n=%d maxoff=%.2e boundary=%s', [SupportCount, MaxOff,
    BoolToStr(OnBoundary, True)]));

  { 2. Every point inside. }
  for I := 0 to PointCount - 1 do
      if not Inside(PX[I], PY[I]) then
        begin
          ALog.Add(Format('circle:fail point %d sits outside the circle', [I]));
          Result := False;
          Break;
        end;

  { 3. The recorded growth curve never falls. }
  Mono := True;
  MonoMin := Grow[0];
  for I := 1 to GROW_N - 1 do
    begin
      if Grow[I] + 1.0E-6 < Grow[I - 1] then
          Mono := False;
      if Grow[I] < MonoMin then
          MonoMin := Grow[I];
    end;
  ALog.Add(Format('circle:grow monotone=%s min=%.5f first=%.5f last=%.5f',
    [BoolToStr(Mono, True), MonoMin, Grow[0], Grow[GROW_N - 1]]));

  { 4. The same points in the reversed order must give the same circle at a different cost. }
  SetLength(Order, PointCount);
  for I := 0 to PointCount - 1 do
      Order[I] := PointCount - 1 - I;
  SolveOrder(Order, Rc, Ry, Rr, TestsRev, CntRev, Sup, Dummy);
  TestsReversed := TestsRev;
  RadiusReversed := Rr;
  ALog.Add(Format('circle:order natural=%d tests r=%.6f  reversed=%d tests r=%.6f  '
    + 'same=%s', [Tests, CR, TestsRev, Rr, BoolToStr(Abs(Rr - CR) <= 1.0E-5, True)]));
  if Abs(Rr - CR) > 1.0E-5 then
    begin
      ALog.Add('circle:fail the two orders found different circles');
      Result := False;
    end;

  { 5. Exhaustive comparison on a prefix small enough to enumerate: all pairs, all triples. }
  N := PointCount;
  if N > BRUTE_N then
      N := BRUTE_N;
  if N >= 3 then
    begin
      SetLength(Order, N);
      for I := 0 to N - 1 do
          Order[I] := I;
      SolveOrder(Order, Rc, Ry, Rr, Cnt, CntRev, Sup, Dummy);
      if BruteCircle(PX, PY, N, Rc, Ry, RadiusBrute) then
        begin
          ALog.Add(Format('circle:brute n=%d incremental=%.6f exhaustive=%.6f delta=%.2e',
            [N, Rr, RadiusBrute, Abs(Rr - RadiusBrute)]));
          if Abs(Rr - RadiusBrute) > 1.0E-4 then
            begin
              ALog.Add('circle:fail the incremental pass is not the smallest circle: the '
                + 'exhaustive search found a smaller one');
              Result := False;
            end;
        end;
    end;

  if not OnBoundary then
    begin
      ALog.Add('circle:fail a support point is not on the boundary');
      Result := False;
    end;
  if not Mono then
    begin
      ALog.Add('circle:fail the growth curve falls, which it cannot');
      Result := False;
    end;
  if SupportCount < 2 then
    begin
      ALog.Add('circle:fail fewer than two support points for more than one point');
      Result := False;
    end;
end;

function TCircleScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('circle:points=%d spread=%.2f seed=%.2f', [PointCount, FSpread, FSeed]));
  ALog.Add(Format('circle:radius=%.5f centre=%.4f,%.4f support=%d', [CR, CX, CY,
    SupportCount]));
  ALog.Add(Format('circle:tests=%d time=%.3f(build) %.2f(draw) %.2f(page) %.2f(frame)',
    [Tests, BuildMs, DrawMs, PageMs, FrameMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"', [BoolToStr(FChartOk,
        True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if PointCount < POINTS_MIN then
    begin
      ALog.Add('circle:fail the scatter was never built');
      Ok := False;
    end;
  if CR <= 0 then
    begin
      ALog.Add('circle:fail the circle has no radius');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('circle:fail the build was never measured');
      Ok := False;
    end;

  if not CheckOptimal(ALog) then
      Ok := False;

  if not FChartOk then
    begin
      ALog.Add('circle:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('circle:state=ok')
  else
      ALog.Add('circle:state=fail');
  Result := Ok;
end;

function NewCircleScene: TDemoScene;
begin
  Result := TCircleScene.Create;
end;

end.
