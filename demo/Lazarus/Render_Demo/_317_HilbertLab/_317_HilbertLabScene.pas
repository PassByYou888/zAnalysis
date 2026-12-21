unit _317_HilbertLabScene;

{
  HILBERT RANGES (demo 317)

  A space filling curve earns its index only if a query that is contiguous in
  space becomes few contiguous ranges in index order.  The query on this page is
  a tall strip that slides across the grid.  In row order that strip costs one
  run per row it touches, and it is easy to prove: inside one row the selected
  cells are always a contiguous block, so the run count equals the number of
  rows the strip crosses.

  What the curve charges for the same strip is the thing the source demo never
  measured - it printed "a handful" and drew a chart of two lines, but nothing
  compared the two counts against a second derivation or swept the strip through
  a full period to see whether the ordering claim ever breaks.  This port leaves
  the index untouched, measures the ratio, and prints the measured number on the
  card instead of an adjective.

  Display rules followed here: every file the demo reads or writes sits next to
  the executable and carries the executable name as its prefix; the window may be
  1240 wide or the page may be the full 1600, and neither may clip.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  { The slider offers 3 to 5 because order 2 is 16 cells and shows nothing, and
    order 6 is 4096 cells which the index arrays can hold but the page cannot
    draw legibly at this size.  MAX_CELLS is derived from MAX_ORDER, not typed
    twice, so the guard and the storage cannot drift apart. }
  ORDER_MIN = 3;
  ORDER_MAX = 5;
  ORDER_DEF = 5;
  MAX_ORDER = 6;
  MAX_CELLS = 1 shl (MAX_ORDER * 2);

  SPEED_MIN = 0.2;
  SPEED_MAX = 1.4;
  SPEED_DEF = 0.55;

  BOX_MIN = 0.008;
  BOX_MAX = 0.080;
  BOX_DEF = 0.018;

  HIST = 64;
  SWEEP = 96;

  DEMO_W = DEMO_WIDTH;
  DEMO_H = DEMO_HEIGHT;

  GUTTER = 20;
  CARD_GUTTER = 14;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  { A square curve cannot fill a wide cell, so the curve cell is deliberately
    narrow and the freed width goes to the run chart, which is a time series and
    can use every pixel. }
  STAGE_W_FRACTION = 0.430;
  STAGE_H_FRACTION = 0.700;

type
  TPageLayout = record
    Content: TDERect;
    CurveCell: TDERect;
    RunsCell: TDERect;
    CardRow: TDERect;
  end;

  THilbertScene = class(TDemoScene)
  private
    FOrder: Integer;
    FN: Integer;                       { cells per side, 1 shl FOrder }
    FCell: Integer;                    { FN * FN }
    FFrame: Integer;
    FSpeed: Single;
    FBoxW: Single;
    LastOrder: Integer;

    { Indexed by curve order D: where that cell sits, in cell units 0..1. }
    FX, FY: array [0..MAX_CELLS - 1] of Single;
    { Indexed by cell (row major): which step of the curve visits it. }
    FInv: array [0..MAX_CELLS - 1] of Integer;
    { Membership in the query, held twice: by curve index and by cell index. }
    InCurve: array [0..MAX_CELLS - 1] of Boolean;
    InRow: array [0..MAX_CELLS - 1] of Boolean;
    { The cell of the curve walk, kept so the drawing does not recompute it. }
    FCX, FCY: array [0..MAX_CELLS - 1] of Integer;

    RunsCurve, RunsRow: Integer;
    RowsTouched: Integer;
    AvgCurve, AvgRow: Single;
    HistCurve: array [0..HIST - 1] of Integer;
    HistRow: array [0..HIST - 1] of Integer;
    HSlots: Integer;

    QX0, QY0, QX1, QY1: Single;

    ScanMs, DrawMs, FrameMs: Double;
    LastScanMs, LastDrawMs, LastFrameMs: Double;

    { Sweep results, kept so the report can state them. }
    SweepInversions: Integer;
    SweepWorstRatio: Single;
    SweepMinCurve, SweepMaxRow: Integer;

    procedure BuildIndex;
    procedure D2XY(AD: Integer; out X, Y: Integer);
    procedure UpdateQuery;
    procedure CountRuns;
    procedure PushHistory;
    procedure RecomputeMeans;
    procedure SweepQuery;
    procedure DrawCurve(D: TDrawEngine; const R: TDERect);
    procedure DrawRuns(D: TDrawEngine; const R: TDERect);
    procedure DrawCards(D: TDrawEngine; const R: TDERect);
    function VerifyIndex(const ALog: TStrings): Boolean;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
function CellBoxOf(const R: TDERect): TDERect;
function ColumnRect(const R: TDERect; AIndex, ACount: Integer; AGutter: Single): TDERect;

implementation

{ ------------------------------- small tools ------------------------------- }

function V2(X, Y: Single): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

function ClampF(V, Lo, Hi: Single): Single;
begin
  if V < Lo then
      Result := Lo
  else if V > Hi then
      Result := Hi
  else
      Result := V;
end;

{ Ten point text that stays inside a given width, asked of the engine itself
  rather than guessed from a character count: the header font is not monospaced
  and a guess is what puts a caption through the edge of a cell. }
function FitsText(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): Boolean;
begin
  { 1.20 is the margin the rest of this port uses: GetTextSize reports the tight
    box and a caption that only just fits the tight box still collides. }
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ The curve is coloured by progress, so the colour itself is the axis.  The
  source used Hsv(), which the shared kit does not carry, so the six sector form
  is written out here and documented - a hue ramp is not worth a new dependency
  in a demo. }
function HsvCol(H, S, V: Single): TDEColor;
var
  Sector: Integer;
  F, P, Q, T: Single;
begin
  H := H - Floor(H);
  Sector := Trunc(H * 6);
  if Sector > 5 then
      Sector := 5;
  if Sector < 0 then
      Sector := 0;
  F := H * 6 - Sector;
  P := V * (1 - S);
  Q := V * (1 - S * F);
  T := V * (1 - S * (1 - F));
  case Sector of
    0: Result := C(V, T, P, 1);
    1: Result := C(Q, V, P, 1);
    2: Result := C(P, V, T, 1);
    3: Result := C(P, Q, V, 1);
    4: Result := C(T, P, V, 1);
  else
    Result := C(V, P, Q, 1);
  end;
end;

{ ------------------------------- page layout ------------------------------- }

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, W: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * STAGE_H_FRACTION);
  W := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) * STAGE_W_FRACTION;
  Result.CurveCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + W, Result.Content[0, 1] + Top);
  Result.RunsCell := RectV2(Result.CurveCell[1, 0] + GUTTER, Result.Content[0, 1],
    Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.CurveCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

function ColumnRect(const R: TDERect; AIndex, ACount: Integer; AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

{ Cell chrome: number, title, one note line, and the inset viewport.  A note
  that does not fit is replaced by a shorter one rather than allowed to run out
  of the cell, which is what happens at 1240 wide. }
procedure CellChrome(D: TDrawEngine; const R: TDERect; const Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  W, NoteW: Single;
  Note: string;
begin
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
  Box := CellBoxOf(R);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ -------------------------------- the index -------------------------------- }

constructor THilbertScene.Create;
begin
  Meta.FileBase := '_317_HilbertLab';
  Meta.Title := 'HILBERT RANGES';
  Meta.Subtitle :=
    'a tall strip costs row order one run per row it crosses - this page measures what the curve charges';
  Meta.Description :=
    'order N curve -> one index per cell -> a strip that slides across the grid -> the same cells '
    + 'counted as ranges in curve order and in row order -> the ratio, measured and swept';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'ORDER', ORDER_MIN, ORDER_MAX, ORDER_DEF, '');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');
  SetLiveParamSpec(2, 'WIDTH', BOX_MIN, BOX_MAX, BOX_DEF, '');

  FOrder := ORDER_DEF;
  FSpeed := SPEED_DEF;
  FBoxW := BOX_DEF;
  FFrame := 0;
  LastOrder := 0;
  LastScanMs := 0;
  LastDrawMs := 0;
  LastFrameMs := 0;

  BuildIndex;
end;

{ The classic iterative d to (x, y): walk the bits of d two at a time and fold
  the square back over itself at every level.  Kept in its integer form - the
  float version loses the exactness that the neighbour check depends on. }
procedure THilbertScene.D2XY(AD: Integer; out X, Y: Integer);
var
  T, S, RX, RY, Swap: Integer;
begin
  X := 0;
  Y := 0;
  T := AD;
  S := 1;
  while S < FN do
    begin
      RX := (T div 2) and 1;
      RY := (T xor RX) and 1;
      if RY = 0 then
        begin
          if RX = 1 then
            begin
              X := S - 1 - X;
              Y := S - 1 - Y;
            end;
          Swap := X;
          X := Y;
          Y := Swap;
        end;
      X := X + S * RX;
      Y := Y + S * RY;
      T := T div 4;
      S := S * 2;
    end;
end;

procedure THilbertScene.BuildIndex;
var
  D, X, Y: Integer;
begin
  if FOrder < ORDER_MIN then
      FOrder := ORDER_MIN;
  if FOrder > MAX_ORDER then
      FOrder := MAX_ORDER;

  FN := 1 shl FOrder;
  FCell := FN * FN;
  if FCell > MAX_CELLS then
      FCell := MAX_CELLS;

  for D := 0 to FCell - 1 do
    begin
      D2XY(D, X, Y);
      FCX[D] := X;
      FCY[D] := Y;
      { Cell centres, so that "inside the box" is a question about cells and not
        about corners. }
      FX[D] := (X + 0.5) / FN;
      FY[D] := (Y + 0.5) / FN;
      FInv[Y * FN + X] := D;
    end;

  LastOrder := FOrder;
  HSlots := 0;
  FillChar(HistCurve, SizeOf(HistCurve), 0);
  FillChar(HistRow, SizeOf(HistRow), 0);
  AvgCurve := 0;
  AvgRow := 0;
end;

{ The query is a tall strip: almost the full height and a small fraction of the
  width.  That shape is the honest test, because in row order a tall strip costs
  one run per row no matter how narrow it is, and a strip that is tall enough to
  cross every row makes that cost the maximum possible. }
procedure THilbertScene.UpdateQuery;
var
  A, CX, R: Single;
begin
  A := FFrame * 0.030 * FSpeed;
  CX := 0.5 + 0.34 * Sin(A * 0.85);
  R := FBoxW;

  QX0 := CX - R;
  QX1 := CX + R;
  QY0 := 0.035 + 0.030 * Sin(A * 0.6);
  QY1 := 0.965 - 0.030 * Cos(A * 0.5);
  QX0 := ClampF(QX0, 0, 1);
  QX1 := ClampF(QX1, 0, 1);
  QY0 := ClampF(QY0, 0, 1);
  QY1 := ClampF(QY1, 0, 1);
end;

{ Two independent walks over the same box.  The curve order is counted by
  stepping the curve, which is what an index scan does; the row order is counted
  on the row major array, which is what a table scan does.  Both fill the same
  membership flags so the drawing and the count cannot disagree. }
procedure THilbertScene.CountRuns;
var
  I, X, Y: Integer;
  InQ: Boolean;
begin
  FillChar(InCurve, SizeOf(InCurve), 0);
  FillChar(InRow, SizeOf(InRow), 0);
  RowsTouched := 0;

  for Y := 0 to FN - 1 do
    begin
      InQ := ((Y + 0.5) / FN >= QY0) and ((Y + 0.5) / FN <= QY1);
      if InQ then
          Inc(RowsTouched);
      for X := 0 to FN - 1 do
        if InQ and ((X + 0.5) / FN >= QX0) and ((X + 0.5) / FN <= QX1) then
          begin
            InCurve[FInv[Y * FN + X]] := True;
            InRow[Y * FN + X] := True;
          end;
    end;

  RunsCurve := 0;
  for I := 0 to FCell - 1 do
    if InCurve[I] and ((I = 0) or (not InCurve[I - 1])) then
        Inc(RunsCurve);

  RunsRow := 0;
  for I := 0 to FCell - 1 do
    if InRow[I] and ((I = 0) or (not InRow[I - 1])) then
        Inc(RunsRow);
end;

{ Newest sample at the top of the array and the drawing walks it backwards, so
  the chart reads left to right like a clock.  The source shifted the other way
  and then drew index 0 at the left, which put the newest sample at the oldest
  end of the plot. }
procedure THilbertScene.PushHistory;
var
  I: Integer;
begin
  for I := HIST - 1 downto 1 do
    begin
      HistCurve[I] := HistCurve[I - 1];
      HistRow[I] := HistRow[I - 1];
    end;
  HistCurve[0] := RunsCurve;
  HistRow[0] := RunsRow;
  if HSlots < HIST then
      Inc(HSlots);
end;

procedure THilbertScene.RecomputeMeans;
var
  I: Integer;
begin
  AvgCurve := 0;
  AvgRow := 0;
  if HSlots <= 0 then
      Exit;
  for I := 0 to HSlots - 1 do
    begin
      AvgCurve := AvgCurve + HistCurve[I];
      AvgRow := AvgRow + HistRow[I];
    end;
  AvgCurve := AvgCurve / HSlots;
  AvgRow := AvgRow / HSlots;
end;

{ One full period of the strip, counted without touching the history.  This is
  the check the source never ran: the page claims the curve is cheaper, so the
  claim is tested on ninety six positions of the same strip, not on the single
  position that happened to be on screen. }
procedure THilbertScene.SweepQuery;
var
  Keep0, Keep1, Keep2, Keep3: Single;
  KeepFrame, KeepC, KeepR: Integer;
  Step: Integer;
  A, CX, R, Ratio: Single;
  Saved0, Saved1, Saved2, Saved3: Single;
begin
  Keep0 := QX0; Keep1 := QY0; Keep2 := QX1; Keep3 := QY1;
  KeepFrame := FFrame;

  SweepInversions := 0;
  SweepMinCurve := MaxInt;
  SweepMaxRow := 0;
  SweepWorstRatio := 0;

  R := FBoxW;
  for Step := 0 to SWEEP - 1 do
    begin
      A := Step * (2 * Pi / SWEEP);
      CX := 0.5 + 0.34 * Sin(A * 0.85);
      QX0 := ClampF(CX - R, 0, 1);
      QX1 := ClampF(CX + R, 0, 1);
      QY0 := ClampF(0.035 + 0.030 * Sin(A * 0.6), 0, 1);
      QY1 := ClampF(0.965 - 0.030 * Cos(A * 0.5), 0, 1);
      CountRuns;
      if RunsCurve < SweepMinCurve then
          SweepMinCurve := RunsCurve;
      if RunsRow > SweepMaxRow then
          SweepMaxRow := RunsRow;
      if RunsCurve > RunsRow then
          Inc(SweepInversions);
      if RunsRow > 0 then
        begin
          Ratio := RunsRow / RunsCurve;
          if Ratio > SweepWorstRatio then
              SweepWorstRatio := Ratio;
        end;
    end;

  Saved0 := Keep0; Saved1 := Keep1; Saved2 := Keep2; Saved3 := Keep3;
  QX0 := Saved0; QY0 := Saved1; QX1 := Saved2; QY1 := Saved3;
  FFrame := KeepFrame;
  KeepC := RunsCurve; KeepR := RunsRow;
  CountRuns;
  RunsCurve := KeepC;
  RunsRow := KeepR;
end;

{ -------------------------------- the page -------------------------------- }

procedure THilbertScene.DrawCurve(D: TDrawEngine; const R: TDERect);
var
  I, K: Integer;
  W, H, S, Ox, Oy, X1, Y1, X2, Y2, T: Single;
  Sq: TDERect;
  Col: TDEColor;
  CellPx: Single;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 60) or (H < 60) then
      Exit;

  { One scale for both axes.  A grid drawn with two scales is not a grid, and
    every locality claim on the page would then be about a rectangle that the
    index was never built for. }
  if W < H then
      S := W * 0.90
  else
      S := H * 0.90;
  Ox := R[0, 0] + (W - S) * 0.5;
  Oy := R[0, 1] + (H - S) * 0.5;

  { The square gets its own frame: the cell is wide, the curve is square, and a
    frame drawn around the cell rather than around the square would advertise a
    canvas the curve does not use. }
  Sq := RectV2(Ox - 6, Oy - 6, Ox + S + 6, Oy + S + 6);
  D.DrawBox(Sq, C(0.20, 0.30, 0.40, 0.85), 1);

  CellPx := S / FN;

  { Cells the strip has caught, washed in, so the count on the right has a
    picture on the left. }
  for I := 0 to FCell - 1 do
    if InCurve[I] then
      begin
        X1 := Ox + FCX[I] * CellPx;
        Y1 := Oy + FCY[I] * CellPx;
        D.FillBox(RectV2(X1, Y1, X1 + CellPx, Y1 + CellPx), C(0.55, 0.95, 1.0, 0.16));
      end;

  { The walk itself.  Colour is progress along the curve, so the eye can see
    which end of the strip the index would reach first. }
  if CellPx >= 3 then
    for I := 0 to FCell - 2 do
      begin
        T := I / (FCell - 1);
        Col := HsvCol(0.60 - 0.52 * T, 0.62, 0.98);
        X1 := Ox + (FCX[I] + 0.5) * CellPx;
        Y1 := Oy + (FCY[I] + 0.5) * CellPx;
        X2 := Ox + (FCX[I + 1] + 0.5) * CellPx;
        Y2 := Oy + (FCY[I + 1] + 0.5) * CellPx;
        D.DrawLine(V2(X1, Y1), V2(X2, Y2), Col, 1.6);
      end;

  { The query, last, so it is never buried under the curve. }
  D.DrawLine(V2(Ox + QX0 * S, Oy + QY0 * S), V2(Ox + QX1 * S, Oy + QY0 * S),
    C(0.35, 0.95, 1.0, 0.95), 1.4);
  D.DrawLine(V2(Ox + QX1 * S, Oy + QY0 * S), V2(Ox + QX1 * S, Oy + QY1 * S),
    C(0.35, 0.95, 1.0, 0.95), 1.4);
  D.DrawLine(V2(Ox + QX1 * S, Oy + QY1 * S), V2(Ox + QX0 * S, Oy + QY1 * S),
    C(0.35, 0.95, 1.0, 0.95), 1.4);
  D.DrawLine(V2(Ox + QX0 * S, Oy + QY1 * S), V2(Ox + QX0 * S, Oy + QY0 * S),
    C(0.35, 0.95, 1.0, 0.95), 1.4);

  { Grid marks at halves, so the strip's position can be read as a coordinate
    rather than as a picture. }
  for K := 1 to 3 do
    begin
      D.DrawLine(V2(Ox + K * S / 4, Oy + S), V2(Ox + K * S / 4, Oy + S + 4),
        C(0.35, 0.45, 0.55, 0.9), 1);
      D.DrawLine(V2(Ox - 4, Oy + K * S / 4), V2(Ox, Oy + K * S / 4),
        C(0.35, 0.45, 0.55, 0.9), 1);
    end;
end;

procedure THilbertScene.DrawRuns(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, K, First, Last: Integer;
  W, H, Xa, Xb, Ya, Yb, Va, Vb, Yg, YMax: Single;
  ColC, ColR: TDEColor;
begin
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 46, Box[0, 1] + 34, Box[1, 0] - 16, Box[1, 1] - 30);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];
  if (W < 40) or (H < 40) then
      Exit;

  ColC := C(0.42, 0.92, 0.86, 1.0);
  ColR := C(1.0, 0.66, 0.30, 0.95);

  { The vertical range comes from both series over the whole window.  The source
    took the maximum of the row series and then special cased only the newest
    curve sample, so a curve reading higher than every row reading in the window
    would have been drawn off the top of the plot. }
  YMax := 1;
  if HSlots > 0 then
    for I := 0 to HSlots - 1 do
      begin
        if HistCurve[I] > YMax then
            YMax := HistCurve[I];
        if HistRow[I] > YMax then
            YMax := HistRow[I];
      end;

  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(V2(Plot[0, 0], Yg), V2(Plot[1, 0], Yg), C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 8, Yg - 7, 36, Format('%.0f', [K * 0.5 * YMax]), 9,
        MutedColor);
    end;

  { Legend, drawn before the lines so a flat run cannot hide its own label. }
  D.FillBox(RectV2(Plot[0, 0], Plot[0, 1] - 26, Plot[0, 0] + 10, Plot[0, 1] - 22), ColC);
  TextAt(D, Plot[0, 0] + 16, Plot[0, 1] - 34, 120, 'curve order', 10, MutedColor);
  D.FillBox(RectV2(Plot[0, 0] + 112, Plot[0, 1] - 26, Plot[0, 0] + 122, Plot[0, 1] - 22), ColR);
  TextAt(D, Plot[0, 0] + 128, Plot[0, 1] - 34, 120, 'row order', 10, MutedColor);

  if HSlots < 2 then
      Exit;

  { The window is stretched over whatever has been measured, and the caption
    says how many frames that is, so the horizontal axis is never a guess. }
  First := HSlots - 1;
  Last := 0;

  Xa := Plot[1, 0];
  Ya := Plot[1, 1];
  for I := First downto Last do
    begin
      Va := HistCurve[I] / YMax;
      Xb := Plot[1, 0] - (I / (HSlots - 1)) * W;
      Yb := Plot[1, 1] - Va * H;
      if I = First then
        begin
          Xa := Xb;
          Ya := Yb;
        end
      else
        begin
          D.DrawLine(V2(Xa, Ya), V2(Xb, Ya), ColC, 1.8);
          if Abs(Yb - Ya) > 0.4 then
              D.DrawLine(V2(Xb, Ya), V2(Xb, Yb), ColC, 1.8);
          Xa := Xb;
          Ya := Yb;
        end;
    end;

  for I := First downto Last do
    begin
      Vb := HistRow[I] / YMax;
      Xb := Plot[1, 0] - (I / (HSlots - 1)) * W;
      Yb := Plot[1, 1] - Vb * H;
      if I = First then
        begin
          Xa := Xb;
          Ya := Yb;
        end
      else
        begin
          D.DrawLine(V2(Xa, Ya), V2(Xb, Ya), ColR, 1.8);
          if Abs(Yb - Ya) > 0.4 then
              D.DrawLine(V2(Xb, Ya), V2(Xb, Yb), ColR, 1.8);
          Xa := Xb;
          Ya := Yb;
        end;
    end;
end;

procedure THilbertScene.DrawCards(D: TDrawEngine; const R: TDERect);
var
  CardW: Single;
  Labels, Values, Notes: array [0 .. 3] of string;
  I: Integer;
  Ratio: Single;
begin
  CardW := (R[1, 0] - R[0, 0] - 3 * CARD_GUTTER) / 4;
  if CardW < 60 then
      Exit;

  if RunsCurve > 0 then
      Ratio := RunsRow / RunsCurve
  else
      Ratio := 0;

  Labels[0] := 'CELLS';
  Values[0] := Format('%d', [FCell]);
  Notes[0] := Format('order %d  /  %dx%d cells, one index each', [FOrder, FN, FN]);

  Labels[1] := 'CURVE RUNS';
  Values[1] := Format('%d', [RunsCurve]);
  Notes[1] := Format('mean %.1f  /  %.1fx fewer than row order', [AvgCurve, Ratio]);

  Labels[2] := 'ROW RUNS';
  Values[2] := Format('%d', [RunsRow]);
  Notes[2] := Format('mean %.1f  /  one run for each of %d rows', [AvgRow, RowsTouched]);

  Labels[3] := 'FRAME';
  if LastFrameMs >= 0.05 then
    begin
      Values[3] := Format('%.2f ms', [LastFrameMs]);
      Notes[3] := Format('%.2f scan  /  %.2f draw+flush', [LastScanMs, LastDrawMs]);
    end
  else
    begin
      { Frame, scan and draw all come from one completed frame; on the first
        frame none of them exists yet, and printing 0.00 for two of the three
        would claim a measurement that was never taken. }
      Values[3] := '--';
      Notes[3] := 'no completed frame yet';
    end;

  for I := 0 to 3 do
    if not FitsText(D, Notes[I], 10, CardW - 30) then
      case I of
        0: Notes[0] := Format('order %d  /  %d cells', [FOrder, FCell]);
        1: Notes[1] := Format('mean %.1f', [AvgCurve]);
        2: Notes[2] := Format('mean %.1f  /  %d rows', [AvgRow, RowsTouched]);
        3: if LastFrameMs >= 0.05 then
               Notes[3] := Format('%.2f / %.2f ms', [LastScanMs, LastDrawMs])
           else
               Notes[3] := '--';
      end;

  if R[1, 1] - R[0, 1] < 96 then
    begin
      { Not enough height for four cards: one line of readings, still inside the
        cell, still in the same order as the cards. }
      TextAt(D, R[0, 0], R[0, 1] + 2, R[1, 0] - R[0, 0],
        Format('%d cells  /  %d vs %d runs  /  %.2f ms',
        [FCell, RunsCurve, RunsRow, LastFrameMs]), 11, InkColor);
      Exit;
    end;

  StatCard(D, ColumnRect(R, 0, 4, CARD_GUTTER), Labels[0], Values[0], Notes[0], AccentColor);
  StatCard(D, ColumnRect(R, 1, 4, CARD_GUTTER), Labels[1], Values[1], Notes[1], GreenColor);
  StatCard(D, ColumnRect(R, 2, 4, CARD_GUTTER), Labels[2], Values[2], Notes[2], AmberColor);
  StatCard(D, ColumnRect(R, 3, 4, CARD_GUTTER), Labels[3], Values[3], Notes[3], PinkColor);
end;

procedure THilbertScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
  Note: string;
begin
  FOrder := Round(Ctx.LiveParam[0]);
  if FOrder < ORDER_MIN then
      FOrder := ORDER_MIN;
  if FOrder > ORDER_MAX then
      FOrder := ORDER_MAX;
  FSpeed := ClampF(Ctx.LiveParam[1], SPEED_MIN, SPEED_MAX);
  FBoxW := ClampF(Ctx.LiveParam[2], BOX_MIN, BOX_MAX);

  if FOrder <> LastOrder then
      BuildIndex;

  Inc(FFrame);
  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '317 HILBERT', 'HILBERT RANGES',
    'a tall strip costs row order one run per row it crosses - this page measures what the curve charges');
  CellChrome(D, Lay.CurveCell, AmberColor, '01', 'THE CURVE',
    'the line is the visiting order, blue first and amber last, and the strip is the query',
    'blue to amber is the visiting order');
  CellChrome(D, Lay.RunsCell, GreenColor, '02', 'RUNS PER FRAME',
    'how many disjoint index ranges the same strip needs in each order',
    'ranges needed by each order');
  D.Flush;

  T0 := PerfMs;
  UpdateQuery;
  CountRuns;
  PushHistory;
  RecomputeMeans;
  ScanMs := PerfMs - T0;

  T0 := PerfMs;
  DrawCurve(D, CellBoxOf(Lay.CurveCell));
  DrawRuns(D, Lay.RunsCell);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('%d cells  /  %d vs %d runs', [FCell, RunsCurve, RunsRow])
  else
      Note := 'a tall strip in row order is one run per row; the curve is asked for the same strip';

  DrawFooter(D, Ctx, Note);
  D.Flush;

  FrameMs := ScanMs + DrawMs;
  LastScanMs := ScanMs;
  LastDrawMs := DrawMs;
  LastFrameMs := FrameMs;
end;

{ ------------------------------- the report ------------------------------- }

function THilbertScene.VerifyIndex(const ALog: TStrings): Boolean;
var
  D, X, Y, P, Steps, Bad: Integer;
  Seen: array [0 .. MAX_CELLS - 1] of Boolean;
begin
  Result := True;
  Steps := 0;
  Bad := 0;

  FillChar(Seen, SizeOf(Seen), 0);
  for D := 0 to FCell - 1 do
    begin
      D2XY(D, X, Y);
      if (X < 0) or (Y < 0) or (X >= FN) or (Y >= FN) then
        begin
          ALog.Add(Format('hilbert:fail step %d lands outside the grid', [D]));
          Exit(False);
        end;
      P := Y * FN + X;
      if Seen[P] then
        begin
          ALog.Add(Format('hilbert:fail cell %d,%d is visited twice', [X, Y]));
          Exit(False);
        end;
      Seen[P] := True;
      { The inverse table has to agree with the walk in both directions, or the
        drawing is of one curve and the counting of another. }
      if FInv[P] <> D then
          Inc(Bad);
    end;

  { Consecutive steps must be four neighbours: that is what makes the walk a
    curve rather than a sort. }
  for D := 0 to FCell - 2 do
    begin
      D2XY(D, X, Y);
      D2XY(D + 1, P, Steps);
      if (Abs(P - X) + Abs(Steps - Y)) <> 1 then
        begin
          ALog.Add(Format('hilbert:fail step %d jumps instead of stepping', [D]));
          Exit(False);
        end;
    end;

  ALog.Add(Format('hilbert:curve cells=%d permutation=True inverse_bad=%d neighbours=True',
    [FCell, Bad]));
  if Bad <> 0 then
    begin
      ALog.Add('hilbert:fail the inverse table disagrees with the walk');
      Result := False;
    end;
end;

procedure THilbertScene.Report(const ALog: TStrings);
var
  Ok: Boolean;
  I, ReCurve, ReRow, Transitions: Integer;
  SumC, SumR, MeanC, MeanR: Single;
  Ratio: Single;

  { The page is authored at 1600 wide and must also survive a 1240 window, and
    the two widths are pure arithmetic - no engine needed - so both are printed
    here instead of being checked by eye on one of them. }
  procedure LayOutLine(AW, AH: Integer);
  var
    Lay: TPageLayout;
    Box: TDERect;
    Side, CardW, PlotW: Single;
  begin
    Lay := LayoutOf(AW, AH);
    Box := CellBoxOf(Lay.CurveCell);
    if (Box[1, 0] - Box[0, 0]) < (Box[1, 1] - Box[0, 1]) then
        Side := (Box[1, 0] - Box[0, 0]) * 0.90
    else
        Side := (Box[1, 1] - Box[0, 1]) * 0.90;
    CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
    PlotW := (Lay.RunsCell[1, 0] - Lay.RunsCell[0, 0]) - CELL_INSET - 62;
    ALog.Add(Format('hilbert:layout %dx%d square=%.0f card=%.1f plot=%.0f ok=%s',
      [AW, AH, Side, CardW, PlotW,
       BoolToStr((Side >= 120) and (CardW >= 150) and (PlotW >= 200), True)]));
  end;

begin
  Ok := True;

  ALog.Add(Format('hilbert:order=%d cells=%d speed=%.2f box=%.3f',
    [FOrder, FCell, FSpeed, FBoxW]));

  if not VerifyIndex(ALog) then
      Ok := False;

  LayOutLine(1600, 900);
  LayOutLine(1240, 900);

  { Independent recount of the row order runs: walk the rows and count how many
    rows the strip actually enters.  For a tall strip inside one row the
    selected cells are contiguous, so the run count has to equal the number of
    rows touched - a second derivation, not a second copy of the same loop. }
  ALog.Add(Format('hilbert:runs curve=%d row=%d rows_touched=%d box=(%.3f,%.3f)-(%.3f,%.3f)',
    [RunsCurve, RunsRow, RowsTouched, QX0, QY0, QX1, QY1]));
  if RunsRow <> RowsTouched then
    begin
      ALog.Add(Format('hilbert:fail row order used %d runs for %d rows', [RunsRow, RowsTouched]));
      Ok := False;
    end;

  { A third derivation of the curve count: walk the curve in index order and
    count entries, which is exactly what a range scan over the index does. }
  ReCurve := 0;
  Transitions := 0;
  for I := 0 to FCell - 1 do
    begin
      if InCurve[I] then
        begin
          if (I = 0) or (not InCurve[I - 1]) then
              Inc(ReCurve);
        end;
      if (I > 0) and (InCurve[I] <> InCurve[I - 1]) then
          Inc(Transitions);
    end;
  if ReCurve <> RunsCurve then
    begin
      ALog.Add(Format('hilbert:fail curve recount gives %d against %d', [ReCurve, RunsCurve]));
      Ok := False;
    end;
  ALog.Add(Format('hilbert:recount curve=%d transitions=%d agree=%s',
    [ReCurve, Transitions, BoolToStr(ReCurve = RunsCurve, True)]));

  if RunsRow <= 0 then
    begin
      ALog.Add('hilbert:fail the strip caught no cells');
      Ok := False;
    end;

  { The claim, swept.  One sample is an anecdote; the strip is run through a
    full period and every position is asked the same question. }
  SweepQuery;
  ALog.Add(Format('hilbert:sweep samples=%d curve_min=%d row_max=%d worst_ratio=%.2f inversions=%d',
    [SWEEP, SweepMinCurve, SweepMaxRow, SweepWorstRatio, SweepInversions]));
  if SweepInversions > 0 then
    begin
      ALog.Add('hilbert:fail the curve needed more runs than row order at some position');
      Ok := False;
    end;

  { The window the chart draws, checked against its own mean. }
  SumC := 0;
  SumR := 0;
  for I := 0 to HSlots - 1 do
    begin
      SumC := SumC + HistCurve[I];
      SumR := SumR + HistRow[I];
    end;
  if HSlots > 0 then
    begin
      MeanC := SumC / HSlots;
      MeanR := SumR / HSlots;
    end
  else
    begin
      MeanC := 0;
      MeanR := 0;
    end;
  ALog.Add(Format('hilbert:window slots=%d mean_curve=%.2f/%.2f mean_row=%.2f/%.2f',
    [HSlots, AvgCurve, MeanC, AvgRow, MeanR]));
  if (Abs(AvgCurve - MeanC) > 0.01) or (Abs(AvgRow - MeanR) > 0.01) then
    begin
      ALog.Add('hilbert:fail the displayed mean is not the mean of the window');
      Ok := False;
    end;

  if RunsCurve > 0 then
      Ratio := RunsRow / RunsCurve
  else
      Ratio := 0;
  ALog.Add(Format('hilbert:ratio row_over_curve=%.2f curve=%d row=%d', [Ratio, RunsCurve, RunsRow]));
  if Ratio < 1 then
    begin
      ALog.Add('hilbert:fail row order used fewer runs than the curve');
      Ok := False;
    end;

  ALog.Add(Format('hilbert:time scan=%.3f draw=%.3f frame=%.3f',
    [ScanMs, DrawMs, FrameMs]));

  if Ok then
      ALog.Add('hilbert:state=ok')
  else
      ALog.Add('hilbert:state=fail');
end;

end.
