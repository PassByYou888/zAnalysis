unit _305_ReactionLabScene;

{ Delphi 13 / FMX demo _305_ReactionLab, ported to Lazarus 4.8 + FPC 3.2.2.

  GRAY SCOTT FIELDS
  -----------------
  Two coupled scalar fields, one five point laplacian, feed and kill, one explicit
  Euler step a pass, two passes a frame.  Twelve seeds are dropped into a uniform A
  and the reaction eats its way outwards.

  PORT NOTE 1 - SIX STEPS IS NOT A PATTERN
  ----------------------------------------
  The source steps twice per frame and never warms the field up, so its three frame
  page shows the twelve seed dots almost exactly as they were dropped, blurred.
  Gray-Scott needs O(1000) steps before fronts form; the demo's own subtitle ("dots
  that refuse to stay dots") describes a picture the code never reaches.  The port
  runs WARM_STEPS passes once before the first frame, times that separately, and then
  steps twice a frame from there.  The warm-up is charged to its own number so it is
  never read as the per frame cost.

  PORT NOTE 2 - THE GRID SLIDER SCRAMBLED THE FIELD
  -------------------------------------------------
  GSize is read straight from the slider and every index is rebuilt from it, but the
  arrays are only seeded in the constructor.  Moving GRID from 96 to 64 leaves 9216
  cells of 96 wide data being read as 4096 cells of 64 wide data: rows shear into
  each other and the field becomes noise.  A size change now reseeds and rewarms.

  PORT NOTE 3 - THE HISTOGRAM WAS ONE WALL AND A DEAD TAIL
  -------------------------------------------------------
  `B := Trunc(V * 23.99 * 3.0)` with a clamp at 23: the x3 gain throws every cell
  above 0.333 into the top bucket, and every cell that never met B - most of the grid
  - into bucket 0.  The chart is therefore a single bar with a flat run beside it, and
  the caption's "the left of the chart is a wall" describes the arithmetic rather than
  the field.  The port plots only the cells that actually reacted, over a stated
  interval, and prints how many cells never reacted at all.

  PORT NOTE 4 - "NINE POINT LAPLACIAN", FOUR NEIGHBOURS
  -----------------------------------------------------
  The subtitle and the code comment both say nine point; the stencil reads four
  neighbours.  The text now says five point, which is what the arithmetic is.

  PORT NOTE 5 - ONE FILLED BOX PER CELL, AND A HALF RESOLUTION PAGE
  -----------------------------------------------------------------
  At 96 a side the source decides the picture is too expensive and draws 2x2 blocks
  averaged, so the pattern on the page is 48x48 while the field is 96x96: the page
  shows a downsampled field and calls it the field.  A texel per cell written into a
  raster and drawn as one quad costs a row fill per row instead of a draw command per
  cell, which is what makes full resolution affordable.  The rasters are allocated
  once at the largest grid and the source rectangle does the resizing, because the GL
  backend caches one tile set per raster instance and only re-uploads on IsChanged.

  PORT NOTE 6 - THE FIELD WAS DRAWN INTO A BOX THAT IS NOT SQUARE
  ---------------------------------------------------------------
  The source maps its square grid straight onto the cell box, which is about 800 by
  314: every spot becomes a 2.5:1 dash in one direction.  Gray-Scott spots are round
  by construction, so the port draws the field square at the cell's full height.  The
  space left over carries a second view - a zoom of the window with the most B in it
  - and the colour scale, so nothing is stretched to fill.

  Live: GRID, FEED, KILL.
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  GRID_MIN = 64;
  GRID_MAX = 128;
  GRID_DEF = 96;

  FEED_MIN = 0.010;
  FEED_MAX = 0.090;
  FEED_DEF = 0.036;

  KILL_MIN = 0.045;
  KILL_MAX = 0.070;
  KILL_DEF = 0.062;

  { One warm-up, once, so the first frame is a pattern and not twelve dots. }
  WARM_STEPS = 1200;
  STEPS_PER_FRAME = 2;

  DA = 0.16;
  DB = 0.08;
  DT = 1.0;

  BUCKETS = 24;
  { The top of the histogram axis, in units of B.  Everything the reaction produces
    lives below half; the cells that never reacted are counted, not plotted. }
  BIN_HI = 0.50;
  EMPTY_EPS = 0.010;

  { Colour gain from B to full brightness.  The seeds start at 0.9 and the fronts
    settle near 0.35, so a 3.2 gain puts the fronts most of the way up the ramp. }
  GAIN = 3.2;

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

  TReactionScene = class(TDemoScene)
  private
    { Two fields and two scratch fields, published by swapping references: the source
      moves 9216 singles twice a frame to do the same thing. }
    FA, FB, TA, TB: array of Single;
    { Wrapped neighbour columns and rows, built once per grid size. }
    ColL, ColR, RowU, RowD: array of Integer;

    GSize, AllocSize: Integer;
    FFeed, FKill: Single;
    Steps, WarmSteps: Integer;
    NeedsWarm: Boolean;

    Hist: array [0 .. BUCKETS - 1] of Integer;
    EmptyCount: Integer;
    MeanB, PeakB: Double;

    FView, FZoom: TMRaster;
    ZoomSize, ZoomX0, ZoomY0: Integer;

    Frames: Integer;
    StepMs, WarmMs, RasterMs, FieldMs, FieldFlush, ChartPaint, ChartFlush,
      PageMs, CardTailMs, FrameMs: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    procedure EnsureBuffers(const N: Integer);
    procedure Seed;
    procedure WarmUp;
    procedure StepField;
    procedure StepFields(const ACount: Integer);
    procedure ComputeStats;
    procedure RefreshRasters;
    procedure DrawField(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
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

function NewReactionScene: TDemoScene;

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

procedure HsvToRgb(const H, S, V: Single; out R, G, B: Single);
var
  HH, F, P, Q, T: Single;
  I: Integer;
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
end;

function ByteOf(const V: Single): Byte;
var
  T: Single;
begin
  T := V * 255;
  if T < 0 then
      T := 0;
  if T > 255 then
      T := 255;
  Result := Round(T);
end;

{ The demo's colour ramp, unchanged from the source: near black where nothing has
  happened, teal through amber where A and B are eating each other.  Written as bytes
  so a 16000 texel fill stays a few multiplies per texel. }
procedure FieldRgb(const V: Single; out R, G, B: Single);
var
  { Not "Gain": Pascal identifiers ignore case, so that local would shadow the GAIN
    constant and the first line would read itself. }
  Amt: Single;
begin
  Amt := V * GAIN;
  if Amt > 1 then
      Amt := 1;
  if Amt < 0 then
      Amt := 0;
  HsvToRgb(0.58 - 0.52 * Amt, 0.88, 0.06 + 0.94 * Amt, R, G, B);
end;

{ Raster texels are packed bytes, engine fills take a float vector: one ramp, two
  packings. }
function FieldColor(const V: Single): TRColor;
var
  R, G, B: Single;
begin
  FieldRgb(V, R, G, B);
  Result := RColor(ByteOf(R), ByteOf(G), ByteOf(B), 255);
end;

function FieldInk(const V: Single): TDEColor;
var
  R, G, B: Single;
begin
  FieldRgb(V, R, G, B);
  Result := C(R, G, B, 1.0);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TReactionScene.Create;
begin
  Meta.FileBase := '_305_ReactionLab';
  Meta.Title := 'GRAY SCOTT FIELDS';
  Meta.Subtitle :=
    'two chemicals, one laplacian, and twelve dots that refuse to stay dots';
  Meta.Description :=
    'two scalar fields -> five point laplacian -> feed and kill -> explicit euler -> one texel per cell -> concentration histogram';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'GRID', GRID_MIN, GRID_MAX, GRID_DEF, '');
  SetLiveParamSpec(1, 'FEED', FEED_MIN, FEED_MAX, FEED_DEF, '');
  SetLiveParamSpec(2, 'KILL', KILL_MIN, KILL_MAX, KILL_DEF, '');
  FFeed := FEED_DEF;
  FKill := KILL_DEF;
  NeedsWarm := True;
  EnsureBuffers(GRID_DEF);

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'B CONCENTRATION';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('b');
    FChart.Data.AddColumn('cells');
    FChart.AddSeries('line', 'b', 'cells',
      'smooth=true;linewidth=2.2;marker=none').Name := 'cells that reacted';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;
end;

destructor TReactionScene.Destroy;
begin
  if FView <> nil then
      DisposeObject(FView);
  if FZoom <> nil then
      DisposeObject(FZoom);
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ Buffers, neighbour tables and rasters all follow the grid size, so they are built in
  one place.  The source rebuilds none of them when the slider moves.

  The rasters are sized for the largest grid once and never reallocated: the GL
  backend keeps one tile set per raster instance and re-uploads it on IsChanged, so a
  raster that is freed while a texture still points at it would leave the cache
  reading a released source.  Drawing a smaller grid is a source rectangle. }
procedure TReactionScene.EnsureBuffers(const N: Integer);
var
  I: Integer;
begin
  if (N = AllocSize) and (Length(FA) = N * N) then
      Exit;

  AllocSize := N;
  { Seed indexes with GSize, so it has to move with the allocation: the constructor
    calls this while GSize is still zero, and a mod GSize on a zero grid raises. }
  GSize := N;
  SetLength(FA, N * N);
  SetLength(FB, N * N);
  SetLength(TA, N * N);
  SetLength(TB, N * N);

  { The source does two modulos per cell per step - 35000 integer divisions a frame at
    96 - for a table that never changes. }
  SetLength(ColL, N);
  SetLength(ColR, N);
  SetLength(RowU, N);
  SetLength(RowD, N);
  for I := 0 to N - 1 do
    begin
      ColL[I] := (I + N - 1) mod N;
      ColR[I] := (I + 1) mod N;
      RowU[I] := (I + N - 1) mod N;
      RowD[I] := (I + 1) mod N;
    end;

  if FView = nil then
    begin
      FView := NewRaster();
      FView.SetSize(GRID_MAX, GRID_MAX, RColor(0, 0, 0, 255));
    end;
  if FZoom = nil then
    begin
      FZoom := NewRaster();
      FZoom.SetSize(GRID_MAX div 2, GRID_MAX div 2, RColor(0, 0, 0, 255));
    end;

  ZoomSize := N div 2;
  NeedsWarm := True;
  Seed;
end;

procedure TReactionScene.Seed;
var
  I, K, CX, CY, DX, DY: Integer;
  R2: Single;
begin
  if GSize < 2 then
      Exit;
  for I := 0 to High(FA) do
    begin
      FA[I] := 1.0;
      FB[I] := 0;
    end;

  { Twelve dots of B dropped into a uniform A; everything after this is the field
    pushing them apart and feeding on itself. }
  for K := 0 to 11 do
    begin
      CX := Trunc(Hash01(K * 17 + 3, 91, 7) * (GSize - 1));
      CY := Trunc(Hash01(K * 29 + 7, 33, 11) * (GSize - 1));
      for DY := -4 to 4 do
        for DX := -4 to 4 do
          begin
            R2 := DX * DX + DY * DY;
            if R2 <= 12 then
              begin
                I := ((CY + DY + GSize) mod GSize) * GSize +
                  ((CX + DX + GSize) mod GSize);
                FA[I] := 0.40;
                FB[I] := 0.90;
              end;
          end;
    end;

  Steps := 0;
  WarmSteps := 0;
  MeanB := 0;
  PeakB := 0;
  EmptyCount := 0;
end;

{ One explicit Euler step of the Gray-Scott pair.  A is fed in at F and consumed at
  F + K; the only coupling is A times B squared. }
procedure TReactionScene.StepField;
var
  X, Y, C, Row: Integer;
  A, B, LA, LB, ABB, NA, NB: Single;
  PA, PB, QA, QB, Tmp: array of Single;
  RU, RD: Integer;
begin
  PA := FA;
  PB := FB;
  QA := TA;
  QB := TB;

  for Y := 0 to GSize - 1 do
    begin
      Row := Y * GSize;
      RU := RowU[Y] * GSize;
      RD := RowD[Y] * GSize;
      for X := 0 to GSize - 1 do
        begin
          C := Row + X;
          A := PA[C];
          B := PB[C];
          LA := PA[Row + ColL[X]] + PA[Row + ColR[X]] + PA[RU + X] + PA[RD + X]
            - 4 * A;
          LB := PB[Row + ColL[X]] + PB[Row + ColR[X]] + PB[RU + X] + PB[RD + X]
            - 4 * B;
          ABB := A * B * B;

          NA := A + DT * (DA * LA - ABB + FFeed * (1 - A));
          NB := B + DT * (DB * LB + ABB - (FKill + FFeed) * B);
          if NA < 0 then
              NA := 0
          else if NA > 1 then
              NA := 1;
          if NB < 0 then
              NB := 0
          else if NB > 1 then
              NB := 1;
          QA[C] := NA;
          QB[C] := NB;
        end;
    end;

  { Publish by swapping references instead of copying 9216 singles. }
  Tmp := FA;
  FA := TA;
  TA := Tmp;
  Tmp := FB;
  FB := TB;
  TB := Tmp;

  Inc(Steps);
end;

procedure TReactionScene.StepFields(const ACount: Integer);
var
  I: Integer;
begin
  for I := 1 to ACount do
      StepField;
end;

procedure TReactionScene.WarmUp;
var
  T0: Double;
begin
  if not NeedsWarm then
      Exit;
  T0 := PerfMs;
  StepFields(WARM_STEPS);
  WarmMs := PerfMs - T0;
  WarmSteps := WARM_STEPS;
  Steps := WARM_STEPS;
  NeedsWarm := False;
end;

procedure TReactionScene.ComputeStats;
var
  I, B: Integer;
  V: Single;
  Sum: Double;
begin
  for I := 0 to BUCKETS - 1 do
      Hist[I] := 0;
  Sum := 0;
  PeakB := 0;
  EmptyCount := 0;
  for I := 0 to GSize * GSize - 1 do
    begin
      V := FB[I];
      Sum := Sum + V;
      if V > PeakB then
          PeakB := V;
      if V < EMPTY_EPS then
          Inc(EmptyCount)
      else
        begin
          B := Trunc(V / BIN_HI * BUCKETS);
          if B < 0 then
              B := 0;
          if B > BUCKETS - 1 then
              B := BUCKETS - 1;
          Inc(Hist[B]);
        end;
    end;
  MeanB := Sum / (GSize * GSize);
end;

{ Pick the window with the most B in it, then copy it into the zoom raster.  A centre
  crop would show empty A most of the time; the interesting cell moves as the fronts
  grow. }
procedure TReactionScene.RefreshRasters;
var
  X, Y, DX, DY, Step_, Best, Sum, N: Integer;
  Row: PRColorArray;
begin
  if (FView = nil) or (FZoom = nil) then
      Exit;

  N := GSize;
  for Y := 0 to N - 1 do
    begin
      Row := FView.ScanLine[Y];
      if Row <> nil then
        for X := 0 to N - 1 do
            Row^[X] := FieldColor(FB[Y * N + X]);
    end;
  FView.IsChanged := True;

  Step_ := ZoomSize div 4;
  if Step_ < 1 then
      Step_ := 1;
  Best := -1;
  ZoomX0 := 0;
  ZoomY0 := 0;
  Y := 0;
  while Y <= N - ZoomSize do
    begin
      X := 0;
      while X <= N - ZoomSize do
        begin
          { Sample every other cell: the score only has to rank windows, and at four
            samples per cell it costs a quarter as much. }
          Sum := 0;
          DY := 0;
          while DY < ZoomSize do
            begin
              DX := 0;
              while DX < ZoomSize do
                begin
                  if FB[(Y + DY) * N + X + DX] > 0.05 then
                      Inc(Sum);
                  DX := DX + 2;
                end;
              DY := DY + 2;
            end;
          if Sum > Best then
            begin
              Best := Sum;
              ZoomX0 := X;
              ZoomY0 := Y;
            end;
          X := X + Step_;
        end;
      Y := Y + Step_;
    end;

  for Y := 0 to ZoomSize - 1 do
    begin
      Row := FZoom.ScanLine[Y];
      if Row = nil then
          Continue;
      for X := 0 to ZoomSize - 1 do
          Row^[X] := FieldColor(FB[(ZoomY0 + Y) * N + ZoomX0 + X]);
    end;
  FZoom.IsChanged := True;
end;

{ A 9 pt label needs a plate of its own: any caption over a colour ramp ends up white
  on white the moment the field is bright under it. }
procedure LabelChip(D: TDrawEngine; const X, Y, AMaxW: Single; const AText: string);
var
  TW: Single;
begin
  TW := D.GetTextSize(AText, 9)[0] * 1.20;
  if TW > AMaxW then
      TW := AMaxW;
  D.FillBox(RectV2(X - 4, Y - 3, X + TW + 6, Y + 15), C(0.02, 0.03, 0.05, 0.80));
  TextAt(D, X, Y, AMaxW, AText, 9, C(0.86, 0.92, 0.98, 1));
end;

{ --------------------------------- the stage ------------------------------- }

procedure TReactionScene.DrawField(D: TDrawEngine; const Box: TDERect);
var
  W, H, Side, Gap, LegendW, Y1, X1, X2, LX, BW, Top, Bh, V: Single;
  K: Integer;
  R1, R2, ZR, Bar: TDERect;
  Chip: string;
begin
  if (FView = nil) or (FZoom = nil) then
      Exit;
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  Gap := 20;
  { Room for the bar plus its three labels, measured from the same offsets used to
    draw them, so the group can be centred instead of drifting to the left. }
  LegendW := 24 + 16 + 120;
  Side := (W - Gap - LegendW) / 2;
  if Side > H then
      Side := H;
  { The legend is worth a strip of text but not a smaller field: on the 1240 wide
    window canvas it would cost a third of the height, so it goes and the two views
    take the room.  The ramp is stated on the caption instead. }
  if (Side < 60) or (Side < H - 24) then
    begin
      LegendW := 0;
      Side := (W - Gap) / 2;
      if Side > H then
          Side := H;
    end;
  if Side < 40 then
      Exit;

  Y1 := Box[0, 1] + (H - Side) * 0.5;
  X1 := Box[0, 0] + (W - (Side * 2 + Gap + LegendW)) * 0.5;
  if X1 < Box[0, 0] then
      X1 := Box[0, 0];
  X2 := X1 + Side + Gap;
  R1 := RectV2(X1, Y1, X1 + Side, Y1 + Side);
  R2 := RectV2(X2, Y1, X2 + Side, Y1 + Side);

  D.DrawPicture(FView, RectV2(0, 0, GSize, GSize), R1, 1.0);
  D.DrawPicture(FZoom, RectV2(0, 0, ZoomSize, ZoomSize), R2, 1.0);
  D.DrawBox(R1, C(0.30, 0.40, 0.50, 0.70), 1);
  D.DrawBox(R2, C(0.30, 0.40, 0.50, 0.70), 1);

  { Where the zoom came from, drawn on the overview. }
  ZR := RectV2(X1 + ZoomX0 / GSize * Side, Y1 + ZoomY0 / GSize * Side,
    X1 + (ZoomX0 + ZoomSize) / GSize * Side,
    Y1 + (ZoomY0 + ZoomSize) / GSize * Side);
  D.DrawBox(ZR, C(1.0, 0.82, 0.35, 0.90), 1.4);

  { A bare white label over a hot front disappears; every chip gets its own dark
    plate first. }
  Chip := Format('FULL %d x %d', [GSize, GSize]);
  LabelChip(D, X1 + 6, Y1 + 5, Side - 12, Chip);
  Chip := Format('ZOOM %.1fx  MOST B', [Side / ZoomSize]);
  LabelChip(D, X2 + 6, Y1 + 5, Side - 12, Chip);

  if LegendW > 0 then
    begin
      LX := X2 + Side + 24;
      Bar := RectV2(LX, Y1 + 26, LX + 16, Y1 + Side - 26);
      Bh := (Bar[1, 1] - Bar[0, 1]) / 48;
      for K := 0 to 47 do
        begin
          V := 1 - K / 47;
          Top := Bar[0, 1] + K * Bh;
          { The bar is the ramp itself, so it is fed the B value that would produce
            this brightness rather than a brightness directly. }
          D.FillBox(RectV2(Bar[0, 0], Top, Bar[1, 0], Top + Bh + 0.6),
            FieldInk(V / GAIN));
        end;
      D.DrawBox(Bar, C(0.30, 0.40, 0.50, 0.70), 1);
      BW := LX + 22;
      TextAt(D, BW, Y1 + 20, 95, Format('B %.2f', [1 / GAIN]), 9,
        C(0.72, 0.82, 0.90, 1));
      TextAt(D, BW, Y1 + Side * 0.5 - 8, 95, Format('B %.2f', [0.5 / GAIN]), 9,
        MutedColor);
      TextAt(D, BW, Y1 + Side - 34, 95, 'B 0.00', 9, MutedColor);
      Chip := 'brightness = B x 3.2';
      if not FitsText(D, Chip, 9, Bar[0, 0] - BW + 60) then
          Chip := 'B x 3.2';
      TextAt(D, BW, Y1 + Side - 16, 120, Chip, 9, MutedColor);
    end;
end;

{ -------------------------------- the chart -------------------------------- }

procedure TReactionScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Diag := '';
  if FChart <> nil then
    begin
      for I := 0 to BUCKETS - 1 do
        begin
          { The x column carries the bin's B value, not its index: the axis then reads
            in concentration and the shape is comparable between runs. }
          FChart.Data.SetNumber('b', I, (I + 0.5) / BUCKETS * BIN_HI);
          FChart.Data.SetNumber('cells', I, Hist[I]);
        end;
      FChart.Data.RowCount := BUCKETS;
      FChartRows := BUCKETS;
      FChart.ClearReferences;
      Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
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

  Cap := Format('mean B %.4f  /  peak %.3f  /  %d of %d cells never reacted',
    [MeanB, PeakB, EmptyCount, GSize * GSize]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('mean %.4f  /  peak %.3f  /  %d never reacted', [MeanB, PeakB,
        EmptyCount]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'cells that never met B are counted, not plotted: one bar for them would flatten the rest';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'cells that never met B are counted, not plotted';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TReactionScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '305 PDE', 'GRAY SCOTT FIELDS',
    'two chemicals, one laplacian, and twelve dots that refuse to stay dots');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'A is fed in, B is consumed, and where they meet the pattern eats the rest',
    'A is fed in, B is consumed, the fronts eat the rest');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'CONCENTRATION',
    'how much B sits in each of twenty four buckets across 0 to 0.5',
    'cells per bucket of B, 0 to 0.5');

  if (Box[1, 0] - Box[0, 0] < 60) or (Box[1, 1] - Box[0, 1] < 60) then
      Exit;
  D.FillBox(Box, C(0.010, 0.016, 0.030, 1));
end;

procedure TReactionScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y, PerCell: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  PerCell := StepMs * 1000 / (GSize * GSize * STEPS_PER_FRAME);

  Labels[0] := 'GRID';
  Values[0] := Format('%dx%d', [GSize, GSize]);
  Notes[0] := Format('%d cells  /  %d steps run', [GSize * GSize, Steps]);
  Accents[0] := AccentColor;

  Labels[1] := 'STEP COST';
  Values[1] := Format('%.2f ms', [StepMs]);
  Notes[1] := Format('%.3f us per cell pass  /  five point', [PerCell]);
  Accents[1] := GreenColor;

  Labels[2] := 'MEAN B';
  Values[2] := Format('%.4f', [MeanB]);
  Notes[2] := Format('feed %.3f  /  kill %.3f  /  warm %.0f ms', [FFeed, FKill,
    WarmMs]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.2f step  /  %.2f field + quads', [StepMs, FieldMs]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d cells / %d steps', [GSize * GSize, Steps]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%.3f us per cell', [PerCell]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('F %.3f  K %.3f', [FFeed, FKill]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f step / %.2f draw', [StepMs, FieldMs]);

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

procedure TReactionScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud, Note, Cap: string;
  T0: Double;
begin
  GSize := Round(ClampS(Ctx.LiveParam[0], GRID_MIN, GRID_MAX));
  FFeed := ClampS(Ctx.LiveParam[1], FEED_MIN, FEED_MAX);
  FKill := ClampS(Ctx.LiveParam[2], KILL_MIN, KILL_MAX);
  EnsureBuffers(GSize);
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { The one time warm-up is charged to its own number: a page that showed it as a
    frame cost would look twenty times slower than it runs. }
  WarmUp;

  T0 := PerfMs;
  StepFields(STEPS_PER_FRAME);
  StepMs := PerfMs - T0;

  { Statistics belong to the step, not to the chart: the stage caption quotes mean and
    peak before the chart cell is drawn, and a caption built from stale zeros is the
    first thing a reader would see. }
  ComputeStats;

  T0 := PerfMs;
  RefreshRasters;
  RasterMs := PerfMs - T0;

  T0 := PerfMs;
  DrawField(D, Box);
  FieldMs := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  FieldFlush := PerfMs - T0;

  { The field owns the whole cell box, so its reading goes in the caption strip
    underneath rather than over the picture. }
  Hud := Format('%d x %d  /  %d steps  /  mean B %.4f  /  peak %.3f  /  %d px a cell',
    [GSize, GSize, Steps, MeanB, PeakB, Round(Min(Box[1, 0] - Box[0, 0],
    Box[1, 1] - Box[0, 1]) / GSize)]);
  Cap := Hud;
  if not FitsText(D, Cap, 10, Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36) then
      Cap := Format('%d x %d  /  %d steps  /  mean B %.4f  /  peak %.3f', [GSize,
        GSize, Steps, MeanB, PeakB]);

  T0 := PerfMs;
  DrawHist(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  TextAt(D, Lay.StageCell[0, 0] + 18, Lay.StageCell[1, 1] - CAPTION_H + 8,
    Lay.StageCell[1, 0] - Lay.StageCell[0, 0] - 36, Cap, 10, InkColor);

  FrameMs := PageMs + StepMs + RasterMs + FieldMs + FieldFlush + ChartPaint +
    ChartFlush;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d x %d cells at %.2f us a cell pass, %.1f ms a frame',
        [GSize, GSize, StepMs * 1000 / (GSize * GSize * STEPS_PER_FRAME), FrameMs])
  else
      Note := Format('feed and kill decide the whole picture: %.0f ms of warm-up, then '
        + '%d cells at %.2f us a cell pass, one texel per cell', [WarmMs,
        GSize * GSize, StepMs * 1000 / (GSize * GSize * STEPS_PER_FRAME)]);
  DrawFooter(D, Ctx, Note);
  D.Flush;
  CardTailMs := PerfMs - T0;

  Inc(Frames);
end;

procedure TReactionScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TReactionScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I: Integer;
  V, Lo, Hi: Single;
begin
  Ok := True;
  ALog.Add(Format('reaction:grid=%d feed=%.4f kill=%.4f steps=%d warm=%d cells=%d',
    [GSize, FFeed, FKill, Steps, WarmSteps, GSize * GSize]));
  ALog.Add(Format('reaction:meanB=%.5f peakB=%.4f empty=%d of %d', [MeanB, PeakB,
    EmptyCount, GSize * GSize]));
  ALog.Add(Format('reaction:time warm=%.1f step=%.3f raster=%.3f field=%.3f '
    + 'flush=%.3f frame=%.1f', [WarmMs, StepMs, RasterMs, FieldMs, FieldFlush,
    FrameMs]));
  ALog.Add(Format('reaction:stage page=%.2f chart=%.2f/%.2f cards=%.2f', [PageMs,
    ChartPaint, ChartFlush, CardTailMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  { The scheme clamps every cell into 0..1, so any value outside that interval means
    the step itself is wrong, not the picture. }
  Lo := 1;
  Hi := 0;
  for I := 0 to GSize * GSize - 1 do
    begin
      V := FB[I];
      if IsNan(V) then
        begin
          ALog.Add('reaction:fail a field value is NaN');
          Ok := False;
          Break;
        end;
      if V < Lo then
          Lo := V;
      if V > Hi then
          Hi := V;
    end;
  ALog.Add(Format('reaction:range lo=%.5f hi=%.5f (want 0..1)', [Lo, Hi]));
  if (Lo < -0.00001) or (Hi > 1.00001) then
    begin
      ALog.Add('reaction:fail the field left the clamped interval');
      Ok := False;
    end;

  if GSize < GRID_MIN then
    begin
      ALog.Add('reaction:fail the grid was never sized');
      Ok := False;
    end;
  if PeakB <= 0.001 then
    begin
      ALog.Add('reaction:fail no reaction at all, B stayed flat');
      Ok := False;
    end;
  if WarmSteps < WARM_STEPS then
    begin
      ALog.Add('reaction:fail the field was never warmed up');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('reaction:fail the step was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('reaction:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('reaction:state=ok')
  else
      ALog.Add('reaction:state=fail');
  Result := Ok;
end;

function NewReactionScene: TDemoScene;
begin
  Result := TReactionScene.Create;
end;

end.
