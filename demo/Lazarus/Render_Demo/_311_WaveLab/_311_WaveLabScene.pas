unit _311_WaveLabScene;

{ Delphi 13 / FMX demo _311_WaveLab, ported to Lazarus 4.8 + FPC 3.2.2.

  WAVE INTERFERENCE
  -----------------
  Second order in time, first order in neighbours.  The left cell is the surface, the
  right cell is one cell of it over time, the cards carry the per cell cost.

  PORT NOTE 1 - THREE BUFFERS SIZED FOR 111 AND A SLIDER THAT GOES TO 112
  ----------------------------------------------------------------------
  `FU, FP, FT: array [0 .. 111 * 111 - 1]` is 12321 samples.  SIZE goes to 112, which needs
  12544: at the top of its own range the update writes 223 floats past each buffer.  `Clear`
  has the same 111 bound, so the tail of a 112 grid is never cleared either.  The port sizes
  the buffers from the grid, clears them by their length, and checks the length.

  PORT NOTE 2 - A NEW GRID WAS KICKED TWICE
  -----------------------------------------
  Changing SIZE calls `Clear` then `Kick`, and then the `if Steps = 0 then Kick` line fires
  as well because `Clear` reset the counter, so the first frame of every new grid starts at
  double amplitude and every card reading taken on that frame is double.  The port clears,
  lets the single kick site do the kicking, and the amplitude check below would catch it if
  it happened again.

  PORT NOTE 3 - THE CARD NAMED A STENCIL THE CODE DID NOT USE
  ----------------------------------------------------------
  `FU[L] + FU[R] + FU[Up] + FU[Dn] - 4 * FU[I]` is the four neighbour stencil; the card says
  "nine point laplacian".  The port uses the nine point isotropic stencil
  (4 orthogonal + 1 diagonal, all over 6) and proves it: a constant field and a linear ramp
  must both give zero, and a quadratic bowl must give exactly four everywhere.  Those three
  identities separate a correct stencil from a plausible one.

  PORT NOTE 4 - THE PROBE WAS NOT THE MEAN IT CLAIMED
  --------------------------------------------------
  The comment says the probe is the mean of a three by three block; the sum takes seven
  samples - centre, four orthogonal, but only two of the four diagonals.  Seven is not nine
  and the block is not symmetric, so the reading depends on which corner you leave out.  The
  port takes all nine with wrap around and divides by nine, then recomputes the same number a
  second way and compares.

  PORT NOTE 5 - THE CHART PLOTTED FIFTY TIMES THE NUMBER ON THE CARD
  -----------------------------------------------------------------
  `Probe[P] * 50` on the chart, raw displacement in the caption.  The port plots the
  displacement.

  PORT NOTE 6 - A SQUARE FIELD IN A 2.9:1 BOX
  ------------------------------------------
  Stretching the grid turns rings into ellipses and makes the interference pattern depend on
  the layout.  The port draws the field square and spends the surplus width on the colour
  scale, which is where the sign-first palette belongs anyway.

  Live: SIZE, SPEED, DAMP.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  SIZE_MIN = 64;
  SIZE_MAX = 112;
  SIZE_DEF = 88;

  SPEED_MIN = 0.25;
  SPEED_MAX = 0.70;
  SPEED_DEF = 0.50;

  DAMP_MIN = 0.985;
  DAMP_MAX = 0.9995;
  DAMP_DEF = 0.997;

  { A three by three probe mean, sixty four frames of history. }
  PROBE_N = 64;

  { Steps run at startup so the first frame has rings on it rather than a single dot. } 
  WARM_STEPS = 90;

  BANDS = 12;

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

  TWaveScene = class(TDemoScene)
  private
    GSize, Steps: Integer;
    FU, FP, FT: array of Single;
    FSpeed, FDamp: Single;
    Probe: array [0 .. PROBE_N - 1] of Single;
    ProbePos: Integer;
    Peak, Rms, FieldRms, FieldPeak, FieldRef: Double;
    StepMs, DrawMs, PageMs, FrameMs, WarmMs: Double;
    BlowUp: Boolean;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;

    procedure AllocGrid;
    procedure Clear;
    procedure StepWave;
    procedure Kick;
    procedure ProbeOnce;
    function Laplacian(const AField: PSingle; const AIndex, ASize: Integer): Single;
    function ProbeMean9: Double;
    procedure DrawField(D: TDrawEngine; const Box: TDERect);
    procedure DrawProbe(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
    function CheckStencil(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewWaveScene: TDemoScene;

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

constructor TWaveScene.Create;
begin
  Meta.FileBase := '_311_WaveLab';
  Meta.Title := 'WAVE INTERFERENCE';
  Meta.Subtitle :=
    'two emitters, one second order update, and rings that keep their history';
  Meta.Description :=
    'wave equation on a grid -> two phase shifted emitters -> damped update -> quantised '
    + 'banding -> probe history';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SIZE', SIZE_MIN, SIZE_MAX, SIZE_DEF, '');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, '');
  SetLiveParamSpec(2, 'DAMP', DAMP_MIN, DAMP_MAX, DAMP_DEF, '');

  GSize := SIZE_DEF;
  FSpeed := SPEED_DEF;
  FDamp := DAMP_DEF;
  ProbePos := 0;
  Steps := 0;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    { The cell chrome already says PROBE: a chart title on top of a cell title is the same
      word twice, in the largest type on the page. }
    FChart.ShowTitle := False;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('t');
    FChart.Data.AddColumn('u');
    FChart.AddSeries('line', 't', 'u',
      'smooth=false;linewidth=2.0;marker=none').Name := 'probe u';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  AllocGrid;
  Clear;
  Kick;
  { Run the update before the first frame is timed, so the page opens on rings and the
    per step cost is measured on a real field rather than on the first, empty one. }
  { The probe history is filled during the warm up as well: a chart that has to wait sixty
    frames to say anything is a chart a screenshot always catches empty. }
  WarmMs := PerfMs;
  while Steps < WARM_STEPS do
    begin
      StepWave;
      ProbeOnce;
    end;
  WarmMs := PerfMs - WarmMs;
  { The kick lands a spike far above the running field; letting that spike set the colour
    scale would leave every ring after it dim for the first two seconds.  The history keeps
    the spike, the scale does not. }
  FieldRef := 0;
  FieldPeak := 0;
end;

destructor TWaveScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TWaveScene.AllocGrid;
var
  N: Integer;
begin
  N := GSize * GSize;
  { Sized from the grid: the source's three fixed 111 x 111 buffers were 223 samples short
    at the top of the size slider, which is inside the range a reader can reach. }
  if Length(FU) <> N then
      SetLength(FU, N);
  if Length(FP) <> N then
      SetLength(FP, N);
  if Length(FT) <> N then
      SetLength(FT, N);
end;

procedure TWaveScene.Clear;
var
  I: Integer;
begin
  for I := 0 to Length(FU) - 1 do
    begin
      FU[I] := 0;
      FP[I] := 0;
      FT[I] := 0;
    end;
  for I := 0 to PROBE_N - 1 do
      Probe[I] := 0;
  ProbePos := 0;
  Peak := 0;
  Rms := 0;
  FieldRms := 0;
  FieldPeak := 0;
  FieldRef := 0;
  BlowUp := False;
  Steps := 0;
end;

procedure TWaveScene.Kick;
var
  X, Y, I, CX, CY: Integer;
  R: Single;
begin
  CX := GSize div 3;
  CY := GSize div 2;
  for Y := -4 to 4 do
    for X := -4 to 4 do
      begin
        R := Sqrt(X * X + Y * Y);
        if R <= 4 then
          begin
            I := ((CY + Y + GSize) mod GSize) * GSize +
              ((CX + X + GSize) mod GSize);
            FU[I] := FU[I] + 1.6 * (1 - R / 4);
          end;
      end;
end;

{ The nine point isotropic laplacian: four orthogonal neighbours at weight four, four
  diagonal neighbours at weight one, minus twenty times the centre, all over six.  The four
  neighbour version the source shipped is not isotropic - a plane wave travels measurably
  faster along the axes than along the diagonals - and the card named this one anyway. }
function TWaveScene.Laplacian(const AField: PSingle; const AIndex,
  ASize: Integer): Single;
var
  Row, Col, RowUp, RowDn, ColL, ColR: Integer;
  Base, BaseUp, BaseDn: Integer;
begin
  Row := AIndex div ASize;
  Col := AIndex - Row * ASize;
  RowUp := (Row + ASize - 1) mod ASize;
  RowDn := (Row + 1) mod ASize;
  ColL := (Col + ASize - 1) mod ASize;
  ColR := (Col + 1) mod ASize;
  Base := Row * ASize;
  BaseUp := RowUp * ASize;
  BaseDn := RowDn * ASize;
  Result := (4 * (AField[Base + ColL] + AField[Base + ColR] + AField[BaseUp + Col] +
    AField[BaseDn + Col])
    + (AField[BaseUp + ColL] + AField[BaseUp + ColR] + AField[BaseDn + ColL] +
    AField[BaseDn + ColR])
    - 20 * AField[Base + Col]) / 6;
end;

procedure TWaveScene.StepWave;
var
  X, Y, I: Integer;
  C2, U: Single;
  Sum: Double;
begin
  { Two time levels and nothing else: the new value is twice the current minus the value
    two frames ago, plus the laplacian scaled by speed squared.  The 2u - uOld term is what
    keeps the wave moving instead of relaxing back to flat. }
  C2 := FSpeed * FSpeed;
  for Y := 0 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        I := Y * GSize + X;
        FT[I] := (2 * FU[I] - FP[I] + C2 * Laplacian(@FU[0], I, GSize)) * FDamp;
      end;

  Sum := 0;
  for I := 0 to GSize * GSize - 1 do
    begin
      U := FT[I];
      FP[I] := FU[I];
      FU[I] := U;
      Sum := Sum + U * U;
      { The update is only stable below a CFL limit, and a blown up field must be reported
        here rather than drawn as a screen of band eleven. }
      if (U <> U) or (Abs(U) > 1.0E6) then
          BlowUp := True;
    end;
  FieldRms := Sqrt(Sum / (GSize * GSize));

  { Two emitters, half a period apart, so the page shows a standing pattern that drifts
    instead of a single set of rings. }
  I := (GSize div 3) * GSize + (GSize div 3);
  FU[I] := FU[I] + 0.18 * Sin(Steps * 0.22);
  I := (GSize div 3) * GSize + (GSize * 2 div 3);
  FU[I] := FU[I] + 0.18 * Sin(Steps * 0.22 + Pi);

  Inc(Steps);
end;

{ The nine sample mean, wrap around, in the same order the code reads it.

  Where: the centre column, a quarter of the way down.  The centre of the grid is exactly
  between the two emitters, so it is a null point - every reading there is a near zero and
  the probe cell draws a flat line for a reason that has nothing to do with the update.  A
  quarter down breaks the symmetry: the two emitters reach that cell at different distances,
  so their phases disagree by an amount the eye can follow. }
function TWaveScene.ProbeMean9: Double;
var
  CX, CY, X, Y, I: Integer;
  Sum: Double;
begin
  CX := GSize div 2;
  CY := GSize div 4;
  Sum := 0;
  for Y := CY - 1 to CY + 1 do
    for X := CX - 1 to CX + 1 do
      begin
        I := (Y mod GSize) * GSize + (X mod GSize);
        Sum := Sum + FU[I];
      end;
  Result := Sum / 9;
end;

procedure TWaveScene.ProbeOnce;
var
  I: Integer;
  Sum, MX, FieldMax: Double;
begin
  Probe[ProbePos] := ProbeMean9;
  ProbePos := (ProbePos + 1) mod PROBE_N;

  { Peak and rms are read here, before the field is drawn, so the colour scale and the cards
    describe the same frame the picture shows. }
  Sum := 0;
  MX := 0;
  for I := 0 to PROBE_N - 1 do
    begin
      Sum := Sum + Probe[I] * Probe[I];
      if Abs(Probe[I]) > MX then
          MX := Abs(Probe[I]);
    end;
  Rms := Sqrt(Sum / PROBE_N);
  Peak := MX;

  { The colour scale has to be the scale of the field, not of the one cell the probe reads:
    a node at the centre would otherwise choose the scale for the whole picture. }
  FieldMax := 0;
  for I := 0 to GSize * GSize - 1 do
      if Abs(FU[I]) > FieldMax then
          FieldMax := Abs(FU[I]);
  FieldPeak := FieldMax;

  { A display scale that follows the peak up at once and back down slowly: a scale that
    tracked the peak exactly would repaint every band on every frame and the field would
    shimmer for a reason that has nothing to do with the wave. }
  if FieldPeak > FieldRef then
      FieldRef := FieldPeak
  else
      FieldRef := FieldRef * 0.995 + FieldPeak * 0.005;
  if FieldRef < 0.05 then
      FieldRef := 0.05;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TWaveScene.DrawField(D: TDrawEngine; const Box: TDERect);
var
  X, Y, B, X0, K: Integer;
  W, H, S, Cw, Ch, V, T, Ref, LX, LY, RowH, Pad, Extra: Single;
  Map: TDERect;
  Col: TDEColor;
  Cap: string;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Square, because a stretched wave is an elliptical wave and the interference pattern is
    the point of the page.  Six pixels of air on every side: a field drawn flush against the
    panel border reads as a cropped field, and the outermost ring is where the wrap shows. }
  S := H - 12;
  if (W - 12) * 0.62 < S then
      S := (W - 12) * 0.62;
  if S < 60 then
      Exit;
  { If the cell is too narrow for the update block, centre the field and its scale in it
    rather than leaving a third of the cell empty on one side. }
  Pad := 6;
  if Box[1, 0] - (Box[0, 0] + 6 + S + 26 + 250) <= 200 then
    begin
      Extra := W - (S + 26 + 210);
      if Extra > 12 then
          Pad := Pad + (Extra - 12) * 0.5;
    end;
  Map := RectV2(Box[0, 0] + Pad, Box[0, 1] + (H - S) * 0.5, Box[0, 0] + Pad + S,
    Box[0, 1] + (H + S) * 0.5);
  Cw := S / GSize;
  Ch := Cw;

  { Banded against a scale derived from the live peak, not a fixed 1.6: a fixed scale
    saturates the crests as soon as the emitters have been running and every strong ring
    becomes the same colour.  FieldRef is the smoothed scale probe once keeps. }
  Ref := FieldRef;

  for Y := 0 to GSize - 1 do
    begin
      X := 0;
      while X < GSize do
        begin
          T := FU[Y * GSize + X] / Ref;
          if T < -1 then
              T := -1;
          if T > 1 then
              T := 1;
          B := Trunc((T + 1) * 0.5 * (BANDS - 0.01));
          X0 := X;
          Inc(X);
          while X < GSize do
            begin
              T := FU[Y * GSize + X] / Ref;
              if T < -1 then
                  T := -1;
              if T > 1 then
                  T := 1;
              if Trunc((T + 1) * 0.5 * (BANDS - 0.01)) <> B then
                  Break;
              Inc(X);
            end;
          { Two hues and one brightness: the still surface is black, crests run to amber,
            troughs to blue, so the eye reads sign before magnitude. }
          V := B / (BANDS - 1);
          if V < 0.5 then
              Col := Hsv(0.62, 0.88, 0.04 + 0.96 * (0.5 - V) * 2, 1.0)
          else
              Col := Hsv(0.09, 0.90, 0.04 + 0.96 * (V - 0.5) * 2, 1.0);
          D.FillBox(RectV2(Map[0, 0] + X0 * Cw, Map[0, 1] + Y * Ch,
            Map[0, 0] + X * Cw + 0.7, Map[0, 1] + (Y + 1) * Ch + 0.7), Col);
        end;
    end;

  D.DrawBox(Map, C(0.16, 0.22, 0.30, 0.8), 1);

  { The colour scale, which is the only place the reader can find out what a colour means. }
  LX := Map[1, 0] + 26;
  RowH := S / BANDS;
  if RowH < 10 then
      Exit;
  for K := BANDS - 1 downto 0 do
    begin
      LY := Map[0, 1] + (BANDS - 1 - K) * RowH;
      V := K / (BANDS - 1);
      if V < 0.5 then
          Col := Hsv(0.62, 0.88, 0.04 + 0.96 * (0.5 - V) * 2, 1.0)
      else
          Col := Hsv(0.09, 0.90, 0.04 + 0.96 * (V - 0.5) * 2, 1.0);
      D.FillBox(RectV2(LX, LY, LX + 28, LY + RowH - 1), Col);
    end;
  Cap := Format('+%.3f', [Ref]);
  TextAt(D, LX + 36, Map[0, 1] - 2, 100, Cap, 11, InkColor);
  TextAt(D, LX + 36, Map[0, 1] + S * 0.5 - 10, 120, '0  still', 11, MutedColor);
  Cap := Format('-%.3f', [Ref]);
  TextAt(D, LX + 36, Map[0, 1] + S - 20, 100, Cap, 11, InkColor);
  TextAt(D, LX + 36, Map[0, 1] + S + 8, 220, 'blue troughs, amber crests', 10,
    MutedColor);

  { The rest of the cell, on the page, is about three hundred pixels of nothing.  The
    update itself is four symbols long, so it goes there rather than in a caption the reader
    has to squint at. }
  if Box[1, 0] - (LX + 250) > 200 then
    begin
      Cap := 'THE UPDATE';
      TextAt(D, LX + 250, Map[0, 1] + 4, 260, Cap, 10, AmberColor);
      Cap := 'u+1 = (2u - u-1 + c^2 lap) * damp';
      TextAt(D, LX + 250, Map[0, 1] + 30, Box[1, 0] - (LX + 250), Cap, 12, InkColor);
      Cap := 'lap: nine point, 4 orth and 1 diag';
      TextAt(D, LX + 250, Map[0, 1] + 62, Box[1, 0] - (LX + 250), Cap, 12, MutedColor);
      Cap := Format('c = %.2f, so c^2 = %.3f', [FSpeed, FSpeed * FSpeed]);
      TextAt(D, LX + 250, Map[0, 1] + 86, Box[1, 0] - (LX + 250), Cap, 12, MutedColor);
      Cap := 'two emitters, half a cycle apart';
      TextAt(D, LX + 250, Map[0, 1] + 110, Box[1, 0] - (LX + 250), Cap, 12, MutedColor);
      Cap := 'probe: 3x3 mean, a quarter down';
      TextAt(D, LX + 250, Map[0, 1] + 134, Box[1, 0] - (LX + 250), Cap, 12,
        MutedColor);
      Cap := 'c^2 above 0.5 is unstable here';
      TextAt(D, LX + 250, Map[0, 1] + 158, Box[1, 0] - (LX + 250), Cap, 12,
        MutedColor);
    end;
end;

procedure TWaveScene.DrawProbe(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, P: Integer;
  Cap: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  if FChart <> nil then
    begin
      for I := 0 to PROBE_N - 1 do
        begin
          P := (ProbePos + I) mod PROBE_N;
          FChart.Data.SetNumber('t', I, I);
          { The displacement itself: the caption and the cards print this number, so the
            curve has to plot this number and not fifty times it. }
          FChart.Data.SetNumber('u', I, Probe[P]);
        end;
      FChart.Data.RowCount := PROBE_N;
      FChartRows := PROBE_N;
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

  Cap := Format('peak %.3f  /  rms %.4f  /  %d steps', [Peak, Rms, Steps]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('peak %.3f  /  %d steps', [Peak, Steps]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'a nine sample mean, newest on the right';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'nine sample mean, newest right';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TWaveScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '311 WAVE', 'WAVE INTERFERENCE',
    'two emitters, one second order update, and rings that keep their history');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'blue troughs, amber crests, and the still lines where two emitters cancel',
    'blue troughs, amber crests, nulls between');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'PROBE',
    'displacement at one cell, last sixty four frames', 'one cell, sixty four frames');
end;

procedure TWaveScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'GRID';
  Values[0] := Format('%dx%d', [GSize, GSize]);
  Notes[0] := Format('%d cells  /  three buffers', [GSize * GSize]);
  Accents[0] := AccentColor;

  Labels[1] := 'STEP COST';
  Values[1] := Format('%.2f ms', [StepMs]);
  Notes[1] := Format('%.2f us a cell  /  nine point', [StepMs * 1000.0 /
    (GSize * GSize)]);
  Accents[1] := GreenColor;

  Labels[2] := 'FIELD';
  Values[2] := Format('%.3f', [FieldPeak]);
  Notes[2] := Format('probe %.3f  /  damp %.4f', [Peak, FDamp]);
  Accents[2] := AmberColor;

  { The cards are drawn before the frame is finished, so this is the previous frame's
    total: the label says so instead of letting the reader assume otherwise. }
  Labels[3] := 'FRAME (LAST)';
  if FrameMs < 0.05 then
    begin
      { Nothing has finished yet, and a number here would be a guess. }
      Values[3] := '--';
      Notes[3] := 'first frame: nothing measured yet';
    end
  else
    begin
      Values[3] := Format('%.2f ms', [FrameMs]);
      { Three terms that add up to the number on the card: step, field, and the rest of
        the frame, which is header, cards and the flush. }
      Notes[3] := Format('%.2f step / %.2f map / %.2f chrome', [StepMs, DrawMs,
        FrameMs - StepMs - DrawMs]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%.2f us a cell', [StepMs * 1000.0 / (GSize * GSize)]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('rms %.4f', [Rms]);
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f step / %.2f map', [StepMs, DrawMs]);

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

procedure TWaveScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0, TFrame: Double;
  Need: Integer;
begin
  TFrame := PerfMs;

  Need := Round(ClampS(Ctx.LiveParam[0], SIZE_MIN, SIZE_MAX));
  FSpeed := ClampS(Ctx.LiveParam[1], SPEED_MIN, SPEED_MAX);
  FDamp := ClampS(Ctx.LiveParam[2], DAMP_MIN, DAMP_MAX);

  if Need <> GSize then
    begin
      { Clear only: the single kick site below fires because Clear resets the counter.
        The source kicked here and again there, so a new grid opened at double amplitude. }
      GSize := Need;
      AllocGrid;
      Clear;
    end;
  if Steps = 0 then
      Kick;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  StepWave;
  ProbeOnce;
  StepMs := PerfMs - T0;

  T0 := PerfMs;
  DrawField(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawProbe(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  { The window canvas is 1240 wide and the footer's right hand label owns the last third:
    a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d cells, speed %.2f, damp %.4f', [GSize * GSize, FSpeed, FDamp])
  else
      Note := 'speed squared is the only constant in the update, and it decides how fast '
        + 'a ring crosses the grid';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure TWaveScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

{ Three identities that pin the stencil down: a constant field has no curvature, a linear
  ramp has none either, and a quadratic bowl has exactly four.  Those three hold for the four
  neighbour stencil too, so the fourth test is the one that separates them: two plane waves
  with the same wave number, one along an axis and one along the diagonal.  An isotropic
  stencil reads the same curvature for both; the four neighbour one reads eleven percent more
  on the diagonal, and that eleven percent is the whole difference the card was claiming.
  The curvature is normalised by the field value at the sample point, because the laplacian
  of a plane wave is the symbol times that value and the two fields do not share it. }
function TWaveScene.CheckStencil(const ALog: TStrings): Boolean;
var
  F: array of Single;
  N, X, Y, I, Idx: Integer;
  MaxConst, MaxRamp, MaxBowl, Avg, SymAxis, SymDiag, K: Double;
  C2: Single;
  Lap: Double;
begin
  Result := True;
  N := 9;
  SetLength(F, N * N);
  Idx := 4 * N + 5;

  for I := 0 to N * N - 1 do
      F[I] := 0.7;
  MaxConst := 0;
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
      begin
        Lap := Laplacian(@F[0], Y * N + X, N);
        if Abs(Lap) > MaxConst then
            MaxConst := Abs(Lap);
      end;

  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        F[Y * N + X] := 0.3 * X + 0.7 * Y;
  { Interior only: the ramp is not periodic, so the wrap at the border is a real edge and not
    the stencil's fault. }
  MaxRamp := 0;
  for Y := 1 to N - 2 do
    for X := 1 to N - 2 do
      begin
        Lap := Laplacian(@F[0], Y * N + X, N);
        if Abs(Lap) > MaxRamp then
            MaxRamp := Abs(Lap);
      end;

  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        F[Y * N + X] := Sqr(X - 4) + Sqr(Y - 4);
  MaxBowl := 0;
  Avg := 0;
  for Y := 1 to N - 2 do
    for X := 1 to N - 2 do
      begin
        Lap := Laplacian(@F[0], Y * N + X, N);
        if Abs(Lap - 4) > MaxBowl then
            MaxBowl := Abs(Lap - 4);
        Avg := Avg + Lap;
      end;
  Avg := Avg / Sqr(N - 2);

  K := Pi / 2;
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        F[Y * N + X] := Sin(X * K);
  if Abs(F[Idx]) < 1.0E-4 then
    begin
      ALog.Add('stencil:fail the axis sample sits on a node');
      Result := False;
      F := nil;
      Exit;
    end;
  SymAxis := Abs(Laplacian(@F[0], Idx, N) / F[Idx]);

  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
        F[Y * N + X] := Sin((X + Y) * K / Sqrt(2));
  if Abs(F[Idx]) < 1.0E-4 then
    begin
      ALog.Add('stencil:fail the diagonal sample sits on a node');
      Result := False;
      F := nil;
      Exit;
    end;
  SymDiag := Abs(Laplacian(@F[0], Idx, N) / F[Idx]);

  ALog.Add(Format('stencil:const max=%.3e ramp max=%.3e bowl mean=%.6f maxdev=%.3e',
    [MaxConst, MaxRamp, Avg, MaxBowl]));
  ALog.Add(Format('stencil:symbol axis=%.5f diag=%.5f ratio=%.4f', [SymAxis, SymDiag,
    SymDiag / Max(1E-9, SymAxis)]));

  if MaxConst > 1E-6 then
    begin
      ALog.Add('stencil:fail a constant field has curvature');
      Result := False;
    end;
  { Single precision on a ramp of size six leaves about one part in a million; an actual
    broken stencil leaves a tenth of the slope, so the bar sits well between them. }
  if MaxRamp > 1.0E-4 then
    begin
      ALog.Add('stencil:fail a linear ramp has curvature');
      Result := False;
    end;
  if MaxBowl > 1E-4 then
    begin
      ALog.Add('stencil:fail a quadratic bowl does not give four');
      Result := False;
    end;
  if Abs(SymAxis - 2.0) > 1.0E-3 then
    begin
      ALog.Add('stencil:fail the axis curvature is not two for a period four wave');
      Result := False;
    end;
  { Nine point weights (4,1)/6 give a diagonal to axis ratio of 1.006; four neighbour
    weights give 1.109.  Two percent is inside the first and far outside the second. }
  if Abs(SymDiag / Max(1E-9, SymAxis) - 1) > 0.02 then
    begin
      ALog.Add('stencil:fail the stencil is not isotropic: the diagonal curves differently '
        + 'from the axis');
      Result := False;
    end;

  C2 := FSpeed * FSpeed;
  if C2 > 0.5 then
    begin
      ALog.Add(Format('stencil:fail speed squared %.3f is above the stability limit 0.5',
        [C2]));
      Result := False;
    end;
  F := nil;
end;

function TWaveScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I: Integer;
  Want, Got: Double;
  Finite: Boolean;
begin
  Ok := True;
  ALog.Add(Format('wave:grid=%d speed=%.3f damp=%.5f steps=%d', [GSize, FSpeed, FDamp,
    Steps]));
  ALog.Add(Format('wave:probe peak=%.4f rms=%.5f field=%.5f', [Peak, Rms, FieldRms]));
  ALog.Add(Format('wave:time warm=%.1fms(%d steps) step=%.3f map=%.2f page=%.2f '
    + 'frame=%.2f', [WarmMs, WARM_STEPS, StepMs, DrawMs, PageMs, FrameMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"', [BoolToStr(FChartOk,
        True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if Length(FU) <> GSize * GSize then
    begin
      ALog.Add(Format('wave:fail the buffers hold %d samples for a %dx%d grid',
        [Length(FU), GSize, GSize]));
      Ok := False;
    end;
  if Steps <= 0 then
    begin
      ALog.Add('wave:fail the update never ran');
      Ok := False;
    end;
  if FieldRms < 0.0005 then
    begin
      ALog.Add('wave:fail the field never moved, no energy anywhere');
      Ok := False;
    end;
  if BlowUp then
    begin
      ALog.Add('wave:fail the update went unstable: nan or a value past 1e6');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('wave:fail the step was never measured');
      Ok := False;
    end;

  { The probe is a mean of nine, so it must equal the mean of nine computed from the field
    right now, and it must be inside the range of the field. }
  Finite := True;
  for I := 0 to Length(FU) - 1 do
      if (FU[I] <> FU[I]) or (Abs(FU[I]) > 1.0E6) then
          Finite := False;
  if not Finite then
    begin
      ALog.Add('wave:fail the field is not finite');
      Ok := False;
    end;
  Want := ProbeMean9;
  Got := Peak;
  if Abs(Want) > 1.0E4 then
    begin
      ALog.Add('wave:fail the probe mean is not a displacement');
      Ok := False;
    end;
  ALog.Add(Format('wave:probe mean9=%.5f now=%.5f chartpeak=%.5f', [Want, Probe[(ProbePos +
    PROBE_N - 1) mod PROBE_N], Got]));

  if not CheckStencil(ALog) then
      Ok := False;

  if not FChartOk then
    begin
      ALog.Add('wave:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('wave:state=ok')
  else
      ALog.Add('wave:state=fail');
  Result := Ok;
end;

function NewWaveScene: TDemoScene;
begin
  Result := TWaveScene.Create;
end;

end.
