unit _304_RibbonLabScene;

{ Delphi 13 / FMX demo _304_RibbonLab, ported to Lazarus 4.8 + FPC 3.2.2.

  CATMULL ROM RIBBON
  ------------------
  Sixteen controls -> periodic spline -> samples -> tangents -> two rims -> stroked
  body -> curvature profile.

  PORT NOTE 1 - THE CURVATURE CHART WAS NOT CURVATURE
  ---------------------------------------------------
  The source fills its 32 buckets with

      A0 := (Path[I+1].X - Path[I-1].X); A0 := A0 / A2;      // normalised tangent
      Curv[Round(I / Samples * 31)] += Abs(A0);

  which is the absolute x component of the unit tangent, bucketed - a histogram of
  direction, not of bending.  A circle that turns evenly scores as high at its sides as
  at the top, so the caption's claim that the strip pinches where the profile spikes
  cannot be true: the profile is not measuring the pinch.  Curvature here is the turn
  per unit arc, |wrap(angle[i+1] - angle[i])| / arclength[i].

  PORT NOTE 2 - THE TENSION SLIDER DID NOTHING
  --------------------------------------------
  FTension is read from the slider, printed on a card, and never used: the spline is
  hardwired to Catmull-Rom.  The cardinal form

      A0 = -s t^3 + 2s t^2 - s t
      A1 = (2-s) t^3 + (s-3) t^2 + 1
      A2 = (s-2) t^3 + (3-2s) t^2 + s t
      A3 = s t^3 - s t^2

  is exactly the original coefficients at s = 0.5 and the polygon through the controls
  at s = 0, so the slider now does what its label says and the default picture is
  unchanged.

  PORT NOTE 3 - TRUNCATED SAMPLES LEFT STALE POINTS
  -------------------------------------------------
  Each of the sixteen segments is given `S div 16` steps, so at S = 100 only 96 of the
  requested 100 path points are written and the last four keep whatever the previous
  frame left there: the strip grows four spikes that appear to fire off into space.  The
  remainder is spread over the first segments here, so every requested sample is
  written whatever the slider says.

  PORT NOTE 4 - A CLOSED OUTLINE NEEDS A CLOSING SEGMENT
  ------------------------------------------------------
  The outline is the left rim forwards followed by the right rim backwards.  Stroking
  that array as one polyline joins the two rims at the far end but never returns from
  the last point to the first, so the near end of a deliberately closed ribbon has a
  gap in its edge.  The closing segment is drawn.

  PORT NOTE 5 - THREE DIFFERENT IDEAS OF "WIDTH" IN ONE PICTURE
  -------------------------------------------------------------
  The source offsets its rims inside the unit square and then multiplies x by the box
  width and y by the box height, while stroking the body at `width * boxwidth * 0.62`.
  On a stage that is 847 wide and 330 high that gives a normal stretched 2.6 times in
  y, a body about a third of the rim spacing, and a band far wider than the concavities
  it turns through - which is why the loop reads as a filled blob instead of a strip.
  Everything with a length - tangent, normal, half width, curvature - is computed in
  pixels here, after the path has been mapped to the box, and the half width is scaled
  by the box's short side so the band is isotropic.  That is also what makes
  `kappa * halfwidth >= 1` a real condition for the rims to cross inside a turn, so the
  pinch count is a measurement rather than a claim.

  Invariant: a closed simple curve turns exactly once, so the signed sum of its turn
  angles is 2*pi.  It is checked every frame.

  Live: SAMPLES, WIDTH (in units of the stage short side), TENSION.
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit;

const
  CTRL_N = 16;
  SAMPLES_MIN = 32;
  SAMPLES_MAX = 256;
  SAMPLES_DEF = 160;

  WIDTH_MIN = 0.005;
  WIDTH_MAX = 0.070;
  WIDTH_DEF = 0.028;

  TENSION_MIN = 0.0;
  TENSION_MAX = 1.0;
  TENSION_DEF = 0.5;

  BUCKETS = 32;
  PATH_MAX = SAMPLES_MAX;
  RIBBON_MAX = PATH_MAX * 2;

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

  TRibbonScene = class(TDemoScene)
  private
    Ctrl: array [0 .. CTRL_N - 1] of TVec2;
    Path: array [0 .. PATH_MAX - 1] of TVec2;
    { The stage, in pixels: path, rims, half width and curvature all live here, so
      every length in the picture carries the same unit. }
    PX, PY: array [0 .. PATH_MAX - 1] of Single;
    RimX, RimY: array [0 .. RIBBON_MAX - 1] of Single;
    HalfPx: array [0 .. PATH_MAX - 1] of Single;
    Kappa: array [0 .. PATH_MAX - 1] of Single;
    Bucket: array [0 .. BUCKETS - 1] of Single;
    RibbonLen: Integer;

    FLive, FWidth, FTension: Single;
    Samples: Integer;
    Frames: Integer;

    PathLenPx, TurnTotal, CurvPeak, MinRadiusPx, ShortSide: Double;
    PinchCount: Integer;

    BuildMs, DrawMs, DrawFlush, ChartPaint, ChartFlush, PageMs, CardTailMs,
      FrameMs: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    procedure PlaceControls(const ATime: Double);
    procedure BuildPath;
    procedure BuildStrip(const Box: TDERect);
    procedure DrawRibbon(D: TDrawEngine; const Box: TDERect);
    procedure DrawCurv(D: TDrawEngine; const Rc: TDERect);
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

function NewRibbonScene: TDemoScene;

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
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

function HsvColor(const H, S, V, A: Single): TDEColor;
var
  HH, F, P, Q, T: Single;
  I: Integer;
  R, G, B: Single;
begin
  HH := Frac(Abs(H)) * 6;
  I := Trunc(HH);
  F := HH - I;
  P := V * (1 - S);
  Q := V * (1 - S * F);
  T := V * (1 - S * (1 - F));
  case I mod 6 of
    0: begin R := V; G := T; B := P; end;
    1: begin R := Q; G := V; B := P; end;
    2: begin R := P; G := V; B := T; end;
    3: begin R := P; G := Q; B := V; end;
    4: begin R := T; G := P; B := V; end;
  else
    begin R := V; G := P; B := Q; end;
  end;
  Result := C(R, G, B, A);
end;

{ Signed turn from one tangent angle to the next, folded into (-pi, pi].  Without the
  fold a pair that crosses the -pi/+pi seam contributes 2*pi of phantom turning. }
function TurnDelta(const AFrom, ATo: Single): Single;
begin
  Result := ATo - AFrom;
  while Result > Pi do
      Result := Result - 2 * Pi;
  while Result < -Pi do
      Result := Result + 2 * Pi;
end;

{ --------------------------------- the scene ------------------------------- }

constructor TRibbonScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_304_RibbonLab';
  Meta.Title := 'CATMULL ROM RIBBON';
  Meta.Subtitle :=
    'a closed spline turned into a strip by offsetting its own normals';
  Meta.Description :=
    'sixteen controls -> cardinal spline sampling -> pixel space tangents -> two rims at a local half width -> stroked body -> curvature profile';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SAMPLES', SAMPLES_MIN, SAMPLES_MAX, SAMPLES_DEF, '');
  SetLiveParamSpec(1, 'WIDTH', WIDTH_MIN, WIDTH_MAX, WIDTH_DEF, '');
  SetLiveParamSpec(2, 'TENSION', TENSION_MIN, TENSION_MAX, TENSION_DEF, '');

  for I := 0 to CTRL_N - 1 do
      Ctrl[I] := Vec2(0.5, 0.5);
  for I := 0 to PATH_MAX - 1 do
    begin
      Path[I] := Vec2(0.5, 0.5);
      PX[I] := 0;
      PY[I] := 0;
      HalfPx[I] := 2;
      Kappa[I] := 0;
    end;
  for I := 0 to BUCKETS - 1 do
      Bucket[I] := 0;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'CURVATURE PROFILE';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=true;linewidth=2.2;marker=none').Name := 'curvature';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  FLive := SAMPLES_DEF;
  FWidth := WIDTH_DEF;
  FTension := TENSION_DEF;
  PlaceControls(0);
  BuildPath;
end;

destructor TRibbonScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ Sixteen points around a loop whose radius wobbles with the clock.  The loop stays
  closed, so the spline has no ends and the strip has no seam to hide. }
procedure TRibbonScene.PlaceControls(const ATime: Double);
var
  I: Integer;
  A, R: Single;
begin
  for I := 0 to CTRL_N - 1 do
    begin
      A := I / CTRL_N * 6.283185307;
      R := 0.30 + 0.10 * Sin(3 * A + ATime * 0.7) + 0.04 * Sin(5 * A - ATime * 1.1);
      Ctrl[I] := Vec2(0.5 + R * Cos(A), 0.5 + R * Sin(A) * 0.86);
    end;
end;

{ Cardinal spline through the controls, sampled into the unit square.  The curve is
  what the strip is built from, never the controls. }
procedure TRibbonScene.BuildPath;
var
  I, J, S, Steps, Extra, Count, Idx: Integer;
  P0, P1, P2, P3: TVec2;
  T, T2, T3, S_, A0, A1, A2, A3: Single;
begin
  S := Round(FLive);
  if S < SAMPLES_MIN then
      S := SAMPLES_MIN;
  if S > SAMPLES_MAX then
      S := SAMPLES_MAX;
  Samples := S;
  S_ := FTension;

  { The remainder of the division is spread over the first segments: the source gives
    every segment `S div 16` steps and silently leaves the last S mod 16 path points
    holding the previous frame's coordinates, which the next frame draws as spikes. }
  Steps := S div CTRL_N;
  Extra := S mod CTRL_N;
  if Steps < 1 then
      Steps := 1;
  Idx := 0;
  for I := 0 to CTRL_N - 1 do
    begin
      P0 := Ctrl[(I + CTRL_N - 1) mod CTRL_N];
      P1 := Ctrl[I];
      P2 := Ctrl[(I + 1) mod CTRL_N];
      P3 := Ctrl[(I + 2) mod CTRL_N];
      Count := Steps;
      if I < Extra then
          Inc(Count);
      for J := 0 to Count - 1 do
        begin
          T := J / Count;
          T2 := T * T;
          T3 := T2 * T;
          A0 := -S_ * T3 + 2 * S_ * T2 - S_ * T;
          A1 := (2 - S_) * T3 + (S_ - 3) * T2 + 1;
          A2 := (S_ - 2) * T3 + (3 - 2 * S_) * T2 + S_ * T;
          A3 := S_ * T3 - S_ * T2;
          if Idx < PATH_MAX then
              Path[Idx] := Vec2(
                A0 * P0[0] + A1 * P1[0] + A2 * P2[0] + A3 * P3[0],
                A0 * P0[1] + A1 * P1[1] + A2 * P2[1] + A3 * P3[1]);
          Inc(Idx);
        end;
    end;
end;

{ Map to pixels, then take tangents, curvature, half widths and rims in pixels.  Doing
  this before the mapping - as the source does - means "width" is measured in the unit
  square, which the stage then stretches by its aspect ratio. }
procedure TRibbonScene.BuildStrip(const Box: TDERect);
var
  I, J: Integer;
  W, H, DX, DY, L, Arc, Ang, AngPrev, DAng: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  ShortSide := Min(W, H);

  for I := 0 to Samples - 1 do
    begin
      PX[I] := Box[0, 0] + Path[I][0] * W;
      PY[I] := Box[0, 1] + Path[I][1] * H;
    end;

  PathLenPx := 0;
  TurnTotal := 0;
  CurvPeak := 0;
  MinRadiusPx := 0;
  PinchCount := 0;
  RibbonLen := Samples * 2;
  AngPrev := 0;

  for I := 0 to Samples - 1 do
    begin
      J := (I + 1) mod Samples;
      DX := PX[J] - PX[(I + Samples - 1) mod Samples];
      DY := PY[J] - PY[(I + Samples - 1) mod Samples];
      L := Sqrt(DX * DX + DY * DY);
      if L < 0.000001 then
          L := 0.000001;
      DX := DX / L;
      DY := DY / L;

      Arc := Sqrt(Sqr(PX[J] - PX[I]) + Sqr(PY[J] - PY[I]));
      PathLenPx := PathLenPx + Arc;

      { The half width breathes along the strip: that is what makes it read as cloth
        rather than as a pipe.  It is scaled by the short side of the stage, so the
        band keeps its proportions when the window is resized instead of becoming a
        ribbon in portrait and a wall in landscape. }
      HalfPx[I] := FWidth * ShortSide * (0.55 + 0.45 * (0.5 + 0.5 *
        Sin(I / Samples * 12.566)));

      RimX[I] := PX[I] - DY * HalfPx[I];
      RimY[I] := PY[I] + DX * HalfPx[I];
      RimX[Samples * 2 - 1 - I] := PX[I] + DY * HalfPx[I];
      RimY[Samples * 2 - 1 - I] := PY[I] - DX * HalfPx[I];

      Ang := ArcTan2(DY, DX);
      if I = 0 then
          AngPrev := ArcTan2(PY[1] - PY[Samples - 1], PX[1] - PX[Samples - 1]);
      DAng := TurnDelta(AngPrev, Ang);
      AngPrev := Ang;
      if Arc > 0.000001 then
          Kappa[I] := Abs(DAng) / Arc
      else
          Kappa[I] := 0;
      TurnTotal := TurnTotal + DAng;

      if Kappa[I] > CurvPeak then
        begin
          CurvPeak := Kappa[I];
          MinRadiusPx := 1 / Kappa[I];
        end;
      { The rims cross on the inside of a turn once the half width exceeds the radius
        of curvature, which is exactly kappa * halfwidth >= 1.  In pixels both factors
        carry the same unit, so the product is dimensionless and the count means
        something. }
      if Kappa[I] * HalfPx[I] >= 1 then
          Inc(PinchCount);
    end;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TRibbonScene.DrawRibbon(D: TDrawEngine; const Box: TDERect);
var
  I, J: Integer;
  HW, CX, CY: Single;
  BodyCol, RimCol: TDEColor;
begin
  { Opaque on purpose: a translucent body is drawn as %d overlapping segments and\n    every seam blends twice, which reads as a woven texture the demo does not have. }
  BodyCol := HsvColor(0.52, 0.58, 0.90, 1.0);
  RimCol := HsvColor(0.55, 0.55, 1.0, 0.90);

  { One thick segment per sample pair, each at its own half width: a single polygon of
    three hundred vertices does not survive this engine's fill path, but stitched short
    segments do, and the rims then lie exactly on the body edge. }
  for I := 0 to Samples - 1 do
    begin
      J := (I + 1) mod Samples;
      HW := HalfPx[I] + HalfPx[J];
      if HW < 1.2 then
          HW := 1.2;
      D.DrawLine(Vec2(PX[I], PY[I]), Vec2(PX[J], PY[J]), BodyCol, HW);
    end;

  { Left rim forwards, right rim backwards, and closed: the closing segment is the one
    the source never draws, which leaves a gap at the near end of a closed ribbon. }
  for I := 0 to RibbonLen - 1 do
      D.DrawLine(Vec2(RimX[I], RimY[I]), Vec2(RimX[(I + 1) mod RibbonLen],
        RimY[(I + 1) mod RibbonLen]), RimCol, 1.4);

  { The controls, so the spline that drives all of this stays visible. }
  for I := 0 to CTRL_N - 1 do
    begin
      CX := Box[0, 0] + Ctrl[I][0] * (Box[1, 0] - Box[0, 0]);
      CY := Box[0, 1] + Ctrl[I][1] * (Box[1, 1] - Box[0, 1]);
      D.FillEllipse(RectV2(CX - 3.5, CY - 3.5, CX + 3.5, CY + 3.5),
        C(1.0, 0.85, 0.35, 0.95));
    end;
end;

{ -------------------------------- the chart -------------------------------- }

procedure TRibbonScene.DrawCurv(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B: Integer;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to BUCKETS - 1 do
      Bucket[I] := 0;
  for I := 0 to Samples - 1 do
    begin
      B := Round(I / Samples * (BUCKETS - 1));
      if B < 0 then
          B := 0;
      if B > BUCKETS - 1 then
          B := BUCKETS - 1;
      { The bucket keeps the peak inside it, not the mean: a turn of a single sample has
        to survive the bucketing, or the spike that pinches the strip is averaged away
        and the profile stops describing the picture. }
      if Kappa[I] > Bucket[B] then
          Bucket[B] := Kappa[I];
    end;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  Diag := '';
  if FChart <> nil then
    begin
      for I := 0 to BUCKETS - 1 do
        begin
          FChart.Data.SetNumber('k', I, I);
          { Times a thousand: curvature is per pixel, around 0.01 on the gentle
            stretches, and a chart of 0.01 is a flat line. }
          FChart.Data.SetNumber('n', I, Bucket[I] * 1000);
        end;
      FChart.Data.RowCount := BUCKETS;
      FChartRows := BUCKETS;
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

  Cap := Format('%d samples  /  %.0f px path  /  min radius %.0f px  /  %d pinch',
    [Samples, PathLenPx, MinRadiusPx, PinchCount]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('%.0f px  /  r %.0f px  /  %d pinch', [PathLenPx, MinRadiusPx,
        PinchCount]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'turn per pixel of arc; where a turn is tighter than the half width, the two rims cross';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'turn per pixel; tighter than the half width = rims cross';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TRibbonScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '304 SPLINE', 'CATMULL ROM RIBBON',
    'a closed spline offset by its own normals until it becomes a strip of cloth');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE STRIP',
    'sixteen controls, a periodic cardinal spline, a body stroked at its local width',
    'a periodic spline, stroked at its local width');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'CURVATURE',
    'turn per unit arc along the path, peak per bucket',
    'turn per unit arc, peak per bucket');

  if (Box[1, 0] - Box[0, 0] < 60) or (Box[1, 1] - Box[0, 1] < 60) then
      Exit;
  D.FillBox(Box, C(0.010, 0.016, 0.030, 1));
end;

procedure TRibbonScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'SAMPLES';
  Values[0] := Format('%d', [Samples]);
  Notes[0] := Format('16 controls  /  width %.3f', [FWidth]);
  Accents[0] := AccentColor;

  Labels[1] := 'TURN TOTAL';
  Values[1] := Format('%.3f', [TurnTotal]);
  Notes[1] := Format('%.0f px path  /  tension %.2f', [PathLenPx, FTension]);
  Accents[1] := GreenColor;

  Labels[2] := 'BUILD COST';
  Values[2] := Format('%.3f ms', [BuildMs]);
  Notes[2] := Format('%d rim points  /  %.2f us per sample', [RibbonLen, BuildMs *
    1000 / Samples]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.3f build  /  %.2f draw  /  frame %d', [BuildMs, DrawMs,
    Frames + 1]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('16 ctrl  /  %.3f w', [FWidth]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%.0f px  /  t %.2f', [PathLenPx, FTension]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%d rims  /  %.2f us', [RibbonLen, BuildMs * 1000 / Samples]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.3f build / %.2f draw', [BuildMs, DrawMs]);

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

procedure TRibbonScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud, Note: string;
  HudW: Single;
  T0: Double;
begin
  FLive := Round(ClampS(Ctx.LiveParam[0], SAMPLES_MIN, SAMPLES_MAX));
  FWidth := ClampS(Ctx.LiveParam[1], WIDTH_MIN, WIDTH_MAX);
  FTension := ClampS(Ctx.LiveParam[2], TENSION_MIN, TENSION_MAX);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  PlaceControls(Ctx.Time);
  BuildPath;
  BuildStrip(Box);
  BuildMs := PerfMs - T0;

  T0 := PerfMs;
  DrawRibbon(D, Box);
  Hud := Format('%d samples  /  %.0f px path  /  turn %.3f  /  min r %.0f px', [Samples,
    PathLenPx, TurnTotal, MinRadiusPx]);
  HudW := Min(Box[1, 0] - Box[0, 0] - 16, D.GetTextSize(Hud, 9)[0] * 1.20 + 16);
  D.FillBox(RectV2(Box[0, 0] + 8, Box[0, 1] + 6, Box[0, 0] + 8 + HudW,
    Box[0, 1] + 26), C(0.02, 0.03, 0.05, 0.86));
  TextAt(D, Box[0, 0] + 16, Box[0, 1] + 9, HudW - 16, Hud, 9,
    C(0.62, 0.74, 0.86, 1));
  DrawMs := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  DrawFlush := PerfMs - T0;

  T0 := PerfMs;
  DrawCurv(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  FrameMs := PageMs + BuildMs + DrawMs + DrawFlush + ChartPaint + ChartFlush;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d pairs, %d rim points, %.3f ms build', [Samples, RibbonLen,
        BuildMs])
  else
      Note := Format('the body is stroked segment by segment at its own local width: '
        + '%d pairs, %d rim points, every length in pixels', [Samples, RibbonLen]);
  DrawFooter(D, Ctx, Note);
  D.Flush;
  CardTailMs := PerfMs - T0;

  Inc(Frames);
end;

procedure TRibbonScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TRibbonScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  TurnErr: Double;
begin
  Ok := True;
  ALog.Add(Format('ribbon:samples=%d width=%.3f tension=%.2f frames=%d', [Samples,
    FWidth, FTension, Frames]));
  ALog.Add(Format('ribbon:path px=%.1f short_side=%.0f', [PathLenPx, ShortSide]));
  ALog.Add(Format('ribbon:curvature peak=%.5f per px  min_radius=%.1f px  pinch=%d',
    [CurvPeak, MinRadiusPx, PinchCount]));
  ALog.Add(Format('ribbon:rim points=%d (expected %d)', [RibbonLen, Samples * 2]));
  ALog.Add(Format('ribbon:time build=%.3f draw=%.3f flush=%.3f frame=%.3f', [BuildMs,
    DrawMs, DrawFlush, FrameMs]));
  ALog.Add(Format('ribbon:stage page=%.2f chart=%.2f/%.2f cards=%.2f', [PageMs,
    ChartPaint, ChartFlush, CardTailMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if RibbonLen <> Samples * 2 then
    begin
      ALog.Add('ribbon:fail the outline does not match the sample count');
      Ok := False;
    end;
  if PathLenPx < 100 then
    begin
      ALog.Add('ribbon:fail the path collapsed');
      Ok := False;
    end;
  { A closed simple curve turns once: the signed sum of its turn angles is 2*pi
    whatever its shape.  If the sampler, the tangent or the wrap is wrong, this is the
    first number that moves.  The residual is sampling: a chord turns slightly less
    than the arc it replaces. }
  TurnErr := Abs(Abs(TurnTotal) - 2 * Pi);
  ALog.Add(Format('ribbon:turn invariant err=%.4f (want 0 up to sampling)', [TurnErr]));
  if TurnErr > 0.35 then
    begin
      ALog.Add('ribbon:fail the closed curve did not turn exactly once');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('ribbon:fail the build was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('ribbon:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('ribbon:state=ok')
  else
      ALog.Add('ribbon:state=fail');
  Result := Ok;
end;

function NewRibbonScene: TDemoScene;
begin
  Result := TRibbonScene.Create;
end;

end.
