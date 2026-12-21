unit _312_LifeLabScene;

{ Delphi 13 / FMX demo _312_LifeLab, ported to Lazarus 4.8 + FPC 3.2.2.

  LIFE ON A GRID
  --------------
  Count neighbours, apply two rules, draw what is left.  The left cell is the field, the
  right cell is the population over time, the cards carry the per generation cost.

  PORT NOTE 1 - TWO OF THE THREE SLIDERS DID NOTHING
  --------------------------------------------------
  Param 2 is captioned FADE and its value is stored into FSpeed, which nothing reads: the
  ghost decay is a literal 0.86 inside Generation.  Param 1 is SOUP, and changing it does
  nothing at all until the grid happens to be reseeded, because Seed only ever runs on the
  first frame.  The port gives fade the decay it names and reseeds when the soup moves.

  PORT NOTE 2 - THE EXTINCTION GUARD ZEROED THE FRAME IT SAVED
  ------------------------------------------------------------
  `if Pop < 6 then Seed` runs after the population has been recorded and before the cards
  are drawn, and Seed sets Pop to zero, so the frame that saved the grid reported a density
  of 0.000 and an empty history - and the extinction check below it could never have caught
  a real extinction anyway, because the guard had already hidden it.  The port reseeds after
  counting the new soup, and counts it again rather than assuming zero.

  PORT NOTE 3 - THE FIELD WAS A 16:9 LATTICE DRAWN IN A 2.8:1 CELL
  ----------------------------------------------------------------
  96 by 54 square cells drawn across a cell nearly three times wider than it is tall turns
  every cell into a wide rectangle.  Life survives that, but the picture stops being the
  lattice the rules run on.  The port draws square cells and centres the lattice.

  PORT NOTE 4 - NOTHING ON THE PAGE WAS EVER TESTED
  ------------------------------------------------
  The source checks that some generation ran and that the grid is not empty, which is true
  of any program that draws something.  The port tests the rule itself on known patterns -
  the block must not change, the blinker must have period two, the glider must land one cell
  down and right after four generations, and the same glider on the edge must wrap - plus
  the bookkeeping identity that the population change equals births minus deaths.

  Live: SPEED (generations a frame), SOUP, FADE.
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
  GRID_W = 96;
  GRID_H = 54;

  GENS_MIN = 1;
  GENS_MAX = 8;
  GENS_DEF = 2;

  SOUP_MIN = 0.15;
  SOUP_MAX = 0.45;
  SOUP_DEF = 0.30;

  FADE_MIN = 0.0;
  FADE_MAX = 1.0;
  FADE_DEF = 0.55;

  { Generations run before the first frame, so the page opens on a settled lattice instead
    of on uniform noise, and the history opens with sixty four real points. }
  WARM_GENS = 120;
  HIST_N = 64;

  { A grid this thin has stopped being a soup; the page starts a new one. }
  EXTINCT_BELOW = 8;

  { Cells are coloured by how long they have survived, up to this many generations. }
  AGE_TOP = 40;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TBoolArr = array of Boolean;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TLifeScene = class(TDemoScene)
  private
    GW, GH: Integer;
    CA, CB: TBoolArr;
    Age: array of Integer;
    Ghost: array of Single;
    FSpeed, FSoup, FFade, FLastSoup: Single;
    Seeded: Boolean;
    StepMs, DrawMs, FrameMs, PageMs, WarmMs: Double;
    Pop, PrevPop, Births, Deaths, Gen, Reseeds: Integer;
    PopHist: array [0 .. HIST_N - 1] of Single;
    HistPos: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;

    procedure AllocGrid;
    procedure Seed;
    procedure Generation;
    procedure PushHistory;
    procedure DrawCells(D: TDrawEngine; const Box: TDERect);
    procedure DrawPop(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext; const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function SelfTest(const ALog: TStrings): Boolean;
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewLifeScene: TDemoScene;

implementation

{ ---------------------------- the rule, once ------------------------------- }

{ Birth on exactly three, survival on two or three, nothing else.  One sweep, one temporary
  grid, eight neighbours with wrapping edges.

  The rule lives in a free function so the page and the self test run the same code: a test
  that reimplements the thing it is testing proves only that its author can type the rule
  twice. }
function NeighbourCount(const S: TBoolArr; const AW, AH, X, Y: Integer): Integer;
var
  DX, DY, NX, NY: Integer;
begin
  Result := 0;
  for DY := -1 to 1 do
    for DX := -1 to 1 do
      if (DX <> 0) or (DY <> 0) then
        begin
          { Branch instead of mod: eight modulo operations a cell cost two milliseconds a
            generation on this grid, and the whole rule is eight neighbour reads. }
          NX := X + DX;
          if NX < 0 then
              NX := AW - 1
          else if NX >= AW then
              NX := 0;
          NY := Y + DY;
          if NY < 0 then
              NY := AH - 1
          else if NY >= AH then
              NY := 0;
          if S[NY * AW + NX] then
              Inc(Result);
        end;
end;

procedure StepGrid(const Src: TBoolArr; const AW, AH: Integer; var Dst: TBoolArr;
  out ABirths, ADeaths, APop: Integer);
var
  X, Y, I, Cnt: Integer;
  A, B: Boolean;
begin
  ABirths := 0;
  ADeaths := 0;
  APop := 0;
  if Length(Dst) <> AW * AH then
      SetLength(Dst, AW * AH)
  else if (@Dst[0] = @Src[0]) then
      { Two grid variables can point at one array, and then the sweep reads what it has
        already overwritten: the block test passed, the blinker test did not, and the bug was
        in the test harness rather than in the rule. }
      raise Exception.Create('StepGrid: source and destination are the same array');
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        I := Y * AW + X;
        Cnt := NeighbourCount(Src, AW, AH, X, Y);
        A := Src[I];
        B := (Cnt = 3) or (A and (Cnt = 2));
        Dst[I] := B;
        if B then
          begin
            Inc(APop);
            if not A then
                Inc(ABirths);
          end
        else if A then
            Inc(ADeaths);
      end;
end;

function CountLive(const S: TBoolArr; const N: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to N - 1 do
      if S[I] then
          Inc(Result);
end;

{ True when A equals B shifted by (DX, DY) with wrapping, which is what a moving pattern does
  on a torus: cell (x, y) of A must equal cell (x - DX, y - DY) of B.  The sign is the whole
  test - read the other way round it asks whether the pattern moved backwards, and a correct
  glider fails it. }
function SameShifted(const A, B: TBoolArr; const AW, AH, DX, DY: Integer): Boolean;
var
  X, Y, SX, SY: Integer;
begin
  Result := True;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        SX := (X - DX + AW) mod AW;
        SY := (Y - DY + AH) mod AH;
        if A[Y * AW + X] <> B[SY * AW + SX] then
          begin
            Result := False;
            Exit;
          end;
      end;
end;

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

{ Teal at birth, amber once a cell has survived AGE_TOP generations.  One function for the
  cells and for the legend swatch, so the legend cannot drift away from the picture. }
function AgeColor(const AAge: Integer): TDEColor;
var
  L: Single;
begin
  L := AAge;
  if L > AGE_TOP then
      L := AGE_TOP;
  if L < 0 then
      L := 0;
  L := L / AGE_TOP;
  Result := Hsv(0.53 - 0.42 * L, 0.65, 0.55 + 0.45 * L, 1.0);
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
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TLifeScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_312_LifeLab';
  Meta.Title := 'LIFE ON A GRID';
  Meta.Subtitle :=
    'two rules, one neighbour count, and a population that finds its own level';
  Meta.Description :=
    'hashed soup -> eight neighbour count -> birth and survival masks -> age tinted cells -> '
    + 'population history';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SPEED', GENS_MIN, GENS_MAX, GENS_DEF, '');
  SetLiveParamSpec(1, 'SOUP', SOUP_MIN, SOUP_MAX, SOUP_DEF, '');
  SetLiveParamSpec(2, 'FADE', FADE_MIN, FADE_MAX, FADE_DEF, '');

  GW := GRID_W;
  GH := GRID_H;
  FSpeed := GENS_DEF;
  FSoup := SOUP_DEF;
  FLastSoup := FSoup;
  FFade := FADE_DEF;
  Gen := 0;
  Reseeds := 0;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.ShowTitle := False;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('t');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 't', 'n',
      { smooth=true in this chart build emits the spline as detached dashes at this point
        density; a polyline through the samples is what the chart is for. }
      'smooth=false;linewidth=2.0;marker=none').Name := 'alive';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  AllocGrid;
  Seed;

  { Settle the lattice before the first frame is timed, and record the descent from soup to
    whatever this soup settles at, so the chart has a history on frame one. }
  WarmMs := PerfMs;
  while Gen < WARM_GENS do
    begin
      Generation;
      if (Gen mod 2) = 0 then
          PushHistory;
      if Pop < EXTINCT_BELOW then
        begin
          { Warm up can die out; that is a property of the soup, and a new one is drawn. }
          Seed;
          Inc(Reseeds);
        end;
    end;
  WarmMs := PerfMs - WarmMs;
  for I := 0 to HIST_N - 1 do
      if PopHist[I] <= 0 then
          PopHist[I] := Pop;
end;

destructor TLifeScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

procedure TLifeScene.AllocGrid;
var
  N: Integer;
begin
  N := GW * GH;
  if Length(CA) <> N then
      SetLength(CA, N);
  if Length(CB) <> N then
      SetLength(CB, N);
  if Length(Age) <> N then
      SetLength(Age, N);
  if Length(Ghost) <> N then
      SetLength(Ghost, N);
end;

procedure TLifeScene.Seed;
var
  I: Integer;
begin
  for I := 0 to Length(CA) - 1 do
    begin
      CA[I] := False;
      CB[I] := False;
      Age[I] := 0;
      Ghost[I] := 0;
    end;
  { Deterministic: the same soup number gives the same soup on every run, so the checks and
    the pictures can be compared across builds. }
  for I := 0 to GW * GH - 1 do
      CA[I] := Hash01(I, 7, 3) < FSoup;
  for I := 0 to HIST_N - 1 do
      PopHist[I] := 0;
  HistPos := 0;
  Gen := 0;
  Pop := CountLive(CA, GW * GH);
  PrevPop := Pop;
  Births := 0;
  Deaths := 0;
  Seeded := True;
  { The grid is seeded, so it is alive even if this soup is sparse; without this the frame
    that reseeded would report the zero the source left in Pop. }
  PushHistory;
end;

procedure TLifeScene.PushHistory;
begin
  PopHist[HistPos] := Pop;
  HistPos := (HistPos + 1) mod HIST_N;
end;

procedure TLifeScene.Generation;
var
  I: Integer;
  Decay: Single;
begin
  PrevPop := Pop;
  StepGrid(CA, GW, GH, CB, Births, Deaths, Pop);

  { Fade is the parameter the deck has always called FADE: how fast a dead cell's last
    imprint leaves the screen.  Zero means the imprint never goes, one means it goes fast. }
  { Per generation, not per frame: at three generations a frame a decay of 0.86 leaves the
    imprint one frame and the cells never look like they just died. }
  Decay := 1 - 0.12 * FFade;
  for I := 0 to GW * GH - 1 do
    begin
      CA[I] := CB[I];
      if CA[I] then
        begin
          if Age[I] < 10000 then
              Inc(Age[I]);
          Ghost[I] := 1.0;
        end
      else
        begin
          Age[I] := 0;
          Ghost[I] := Ghost[I] * Decay;
        end;
    end;
  Inc(Gen);
end;

{ --------------------------------- the stage ------------------------------- }

procedure TLifeScene.DrawCells(D: TDrawEngine; const Box: TDERect);
var
  X, Y, I, SH: Integer;
  W, H, Cs, GX, GY, Extra, LX, LY: Single;
  G: Single;
  Cap: string;
  K: Integer;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Square cells.  The source divided by the cell rectangle in each axis independently, so
    every cell on a 96 by 54 lattice drawn across a 2.8:1 box became a wide rectangle. }
  Cs := H / GH;
  if W / GW < Cs then
      Cs := W / GW;
  if Cs < 1 then
      Exit;
  Extra := W - GW * Cs;
  GX := Box[0, 0];
  GY := Box[0, 1];
  { Centre the lattice when it is narrower than the cell, so the leftover space is split
    between the two sides and not dumped on the right. }
  if Extra > 260 then
      GX := GX + (Extra - 240) * 0.5
  else
      GX := GX + Extra * 0.5;

  D.FillBox(RectV2(GX, GY, GX + GW * Cs, GY + GH * Cs), C(0.008, 0.012, 0.022, 1));

  for Y := 0 to GH - 1 do
    for X := 0 to GW - 1 do
      begin
        I := Y * GW + X;
        if CA[I] then
            D.FillBox(RectV2(GX + X * Cs, GY + Y * Cs, GX + (X + 1) * Cs - 0.4,
              GY + (Y + 1) * Cs - 0.4), AgeColor(Age[I]))
        else if Ghost[I] > 0.08 then
          begin
            G := Ghost[I];
            { Opaque, because a fill with alpha is not a blend on every backend: the ghost
              is drawn as a colour that is dark enough to mean "fading". }
            D.FillBox(RectV2(GX + X * Cs, GY + Y * Cs, GX + (X + 1) * Cs - 0.4,
              GY + (Y + 1) * Cs - 0.4), C(0.10 * G, 0.19 * G, 0.24 * G, 1));
          end;
      end;
  D.DrawBox(RectV2(GX, GY, GX + GW * Cs, GY + GH * Cs), C(0.16, 0.22, 0.30, 0.8), 1);

  { The rules are two lines long, and the leftover width is where they belong: a reader who
    sees a pattern wants to know the rule that produced it.  Skipped rather than squeezed
    when the cell is the narrow one. }
  if Box[1, 0] - (GX + GW * Cs + 40) < 220 then
      Exit;

  LX := GX + GW * Cs + 34;
  Cap := 'THE RULE';
  TextAt(D, LX, GY + 2, 260, Cap, 10, AmberColor);
  Cap := 'birth: exactly three';
  TextAt(D, LX, GY + 28, 300, Cap, 13, InkColor);
  Cap := 'survive: two or three';
  TextAt(D, LX, GY + 54, 300, Cap, 13, InkColor);
  Cap := 'everything else dies';
  TextAt(D, LX, GY + 80, 300, Cap, 13, MutedColor);

  Cap := 'AGE';
  TextAt(D, LX, GY + 118, 200, Cap, 10, AmberColor);
  SH := 8;
  for K := 0 to 7 do
    begin
      LY := GY + 140 + K * SH;
      D.FillBox(RectV2(LX, LY, LX + 44, LY + SH - 2),
        AgeColor(Round(AGE_TOP * K / 7)));
    end;
  TextAt(D, LX + 54, GY + 138, 200, 'newborn', 11, MutedColor);
  TextAt(D, LX + 54, GY + 140 + 7 * SH - 4, 200, '40+ gens', 11, MutedColor);
  Cap := 'the faint cells are the';
  TextAt(D, LX, GY + 232, 300, Cap, 11, MutedColor);
  Cap := 'ones that just died';
  TextAt(D, LX, GY + 252, 300, Cap, 11, MutedColor);
end;

procedure TLifeScene.DrawPop(D: TDrawEngine; const Rc: TDERect);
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
      for I := 0 to HIST_N - 1 do
        begin
          P := (HistPos + I) mod HIST_N;
          FChart.Data.SetNumber('t', I, I);
          { The population itself, the number the caption prints. }
          FChart.Data.SetNumber('n', I, PopHist[P]);
        end;
      FChart.Data.RowCount := HIST_N;
      FChartRows := HIST_N;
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

  Cap := Format('gen %d  /  alive %d  /  born %d  /  died %d', [Gen, Pop, Births, Deaths]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('gen %d  /  alive %d', [Gen, Pop]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36, Cap,
    10, InkColor);
  Cap := 'the level a soup settles at is not a rule of the game, it is a property of the '
    + 'starting pattern';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'the level a soup settles at is a property of the soup';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36, Cap,
    9.5, MutedColor);
end;

procedure TLifeScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '312 LIFE', 'LIFE ON A GRID',
    'two rules, one neighbour count, and a population that finds its own level');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'teal is newborn, amber is old, and the faint cells are the ones that just died',
    'teal newborn, amber old, faint ones just died');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'POPULATION',
    'alive cells per generation, last sixty four', 'alive cells, last sixty four');
end;

procedure TLifeScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y, Density: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  if GW * GH > 0 then
      Density := Pop / (GW * GH)
  else
      Density := 0;

  Labels[0] := 'GRID';
  Values[0] := Format('%dx%d', [GW, GH]);
  Notes[0] := Format('%d cells  /  wrapped edges', [GW * GH]);
  Accents[0] := AccentColor;

  Labels[1] := 'GENERATION COST';
  Values[1] := Format('%.2f ms', [StepMs]);
  Notes[1] := Format('%d a frame  /  %.2f us a gen', [Round(FSpeed),
    StepMs * 1000.0 / Max(1.0, Round(FSpeed))]);
  Accents[1] := GreenColor;

  Labels[2] := 'DENSITY';
  Values[2] := Format('%.3f', [Density]);
  Notes[2] := Format('alive %d  /  soup %.2f', [Pop, FSoup]);
  Accents[2] := AmberColor;

  { Drawn before the frame ends, so this is the previous frame: the label says so. }
  Labels[3] := 'FRAME (LAST)';
  if FrameMs < 0.05 then
    begin
      Values[3] := '--';
      Notes[3] := 'first frame: nothing measured yet';
    end
  else
    begin
      Values[3] := Format('%.2f ms', [FrameMs]);
      Notes[3] := Format('%.2f step / %.2f cells / %.2f chrome', [StepMs, DrawMs,
        FrameMs - StepMs - DrawMs]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%.2f us a gen', [StepMs * 1000.0 / Max(1.0, Round(FSpeed))]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('alive %d', [Pop]);
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f step / %.2f cells', [StepMs, DrawMs]);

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

procedure TLifeScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0, TFrame: Double;
  K, Gens: Integer;
begin
  TFrame := PerfMs;

  Gens := Round(ClampS(Ctx.LiveParam[0], GENS_MIN, GENS_MAX));
  FSoup := ClampS(Ctx.LiveParam[1], SOUP_MIN, SOUP_MAX);
  FFade := ClampS(Ctx.LiveParam[2], FADE_MIN, FADE_MAX);
  FSpeed := Gens;

  { A soup slider that does nothing until the grid happens to die is not a soup slider. }
  if Abs(FSoup - FLastSoup) > 0.005 then
    begin
      FLastSoup := FSoup;
      Seed;
    end;
  if not Seeded then
      Seed;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  for K := 1 to Gens do
      Generation;
  StepMs := PerfMs - T0;

  PushHistory;

  { The source reseeded here and then drew a grid that had just reported a population of
    zero.  Reseed after counting, and count the new soup rather than assuming it. }
  if Pop < EXTINCT_BELOW then
    begin
      Seed;
      Inc(Reseeds);
    end;

  T0 := PerfMs;
  DrawCells(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawPop(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('%d cells, %d gens a frame, soup %.2f', [GW * GH, Gens, FSoup])
  else
      Note := 'birth on exactly three, survive on two or three: every pattern on this page '
        + 'is a consequence of that line';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure TLifeScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

{ Four patterns whose behaviour is not a matter of opinion, run through the same StepGrid the
  page runs:
    block     - a 2x2 still life must not change
    blinker   - three in a row must turn, and turn back
    glider    - must land one down and one right after four generations
    edge      - the same glider at the corner must wrap, which is the only way to see the
                modulo arithmetic is right
  Then the bookkeeping identity: a generation's population change is births minus deaths. }
function TLifeScene.SelfTest(const ALog: TStrings): Boolean;
var
  A, B: TBoolArr;
  W, H, I, G, Births_, Deaths_, Pop_: Integer;
  BlockOk, Blink1, Blink2, GlideOk, WrapOk, BookOk: Boolean;
  PopBefore, PopBlock, PopBlink, PopGlide, PopWrap: Integer;
begin
  Result := True;

  { The block. }
  W := 6;
  H := 6;
  SetLength(A, W * H);
  for I := 0 to W * H - 1 do
      A[I] := False;
  A[2 * W + 2] := True;
  A[2 * W + 3] := True;
  A[3 * W + 2] := True;
  A[3 * W + 3] := True;
  StepGrid(A, W, H, B, Births_, Deaths_, Pop_);
  BlockOk := (Pop_ = 4) and SameShifted(A, B, W, H, 0, 0);
  PopBlock := Pop_;

  { The blinker: three in a row, vertical, then back. }
  W := 7;
  H := 7;
  SetLength(A, W * H);
  for I := 0 to W * H - 1 do
      A[I] := False;
  A[3 * W + 2] := True;
  A[3 * W + 3] := True;
  A[3 * W + 4] := True;
  StepGrid(A, W, H, B, Births_, Deaths_, Pop_);
  Blink1 := (Pop_ = 3) and B[2 * W + 3] and B[3 * W + 3] and B[4 * W + 3];
  A := Copy(B, 0, Length(B));
  StepGrid(A, W, H, B, Births_, Deaths_, Pop_);
  Blink2 := (Pop_ = 3) and B[3 * W + 2] and B[3 * W + 3] and B[3 * W + 4];
  PopBlink := Pop_;

  { The glider, away from the edges, four generations, one cell down and right. }
  W := 12;
  H := 12;
  SetLength(A, W * H);
  for I := 0 to W * H - 1 do
      A[I] := False;
  A[2 * W + 2] := True;
  A[3 * W + 3] := True;
  A[4 * W + 1] := True;
  A[4 * W + 2] := True;
  A[4 * W + 3] := True;
  SetLength(B, 0);
  for G := 1 to 4 do
    begin
      StepGrid(A, W, H, B, Births_, Deaths_, Pop_);
      A := Copy(B, 0, Length(B));
      SetLength(B, 0);
    end;
  { Rebuild the starting glider to compare against. }
  SetLength(B, W * H);
  for I := 0 to W * H - 1 do
      B[I] := False;
  B[2 * W + 2] := True;
  B[3 * W + 3] := True;
  B[4 * W + 1] := True;
  B[4 * W + 2] := True;
  B[4 * W + 3] := True;
  GlideOk := (Pop_ = 5) and SameShifted(A, B, W, H, 1, 1);
  PopGlide := Pop_;

  { The same glider in the corner: after four generations it must have wrapped. }
  W := 10;
  H := 10;
  SetLength(A, W * H);
  for I := 0 to W * H - 1 do
      A[I] := False;
  A[0 * W + 0] := True;
  A[1 * W + 1] := True;
  A[2 * W + 9] := True;
  A[2 * W + 0] := True;
  A[2 * W + 1] := True;
  SetLength(B, 0);
  for G := 1 to 4 do
    begin
      StepGrid(A, W, H, B, Births_, Deaths_, Pop_);
      A := Copy(B, 0, Length(B));
      SetLength(B, 0);
    end;
  SetLength(B, W * H);
  for I := 0 to W * H - 1 do
      B[I] := False;
  B[0 * W + 0] := True;
  B[1 * W + 1] := True;
  B[2 * W + 9] := True;
  B[2 * W + 0] := True;
  B[2 * W + 1] := True;
  WrapOk := (Pop_ = 5) and SameShifted(A, B, W, H, 1, 1);
  PopWrap := Pop_;

  { The identity, on the live grid: what the population did must equal what the counters
    say it did, or one of the two is lying and both are on the page. }
  PopBefore := PrevPop;
  BookOk := (Pop - PopBefore) = (Births - Deaths);

  ALog.Add(Format('rule:block still=%s pop=%d (want 4)', [BoolToStr(BlockOk, True),
    PopBlock]));
  ALog.Add(Format('rule:blinker turn=%s back=%s pop=%d (want 3)', [BoolToStr(Blink1,
    True), BoolToStr(Blink2, True), PopBlink]));
  ALog.Add(Format('rule:glider moved(1,1) after 4=%s pop=%d (want 5)', [BoolToStr(GlideOk,
    True), PopGlide]));
  ALog.Add(Format('rule:edge glider wrapped=%s pop=%d (want 5)', [BoolToStr(WrapOk,
    True), PopWrap]));
  ALog.Add(Format('rule:book pop %d->%d born %d died %d delta=%d identity=%s',
    [PopBefore, Pop, Births, Deaths, Pop - PopBefore, BoolToStr(BookOk, True)]));

  if not BlockOk then
    begin
      ALog.Add('rule:fail the block did not stay still');
      Result := False;
    end;
  if not (Blink1 and Blink2) then
    begin
      ALog.Add('rule:fail the blinker does not have period two');
      Result := False;
    end;
  if not GlideOk then
    begin
      ALog.Add('rule:fail the glider did not move one down and one right in four');
      Result := False;
    end;
  if not WrapOk then
    begin
      ALog.Add('rule:fail the glider did not wrap at the edge');
      Result := False;
    end;
  if not BookOk then
    begin
      ALog.Add('rule:fail the population change does not equal births minus deaths');
      Result := False;
    end;
  A := nil;
  B := nil;
end;

function TLifeScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('life:grid=%dx%d cells=%d gens=%d soup=%.2f fade=%.2f',
    [GW, GH, GW * GH, Gen, FSoup, FFade]));
  ALog.Add(Format('life:pop=%d births=%d deaths=%d reseeds=%d gen=%d',
    [Pop, Births, Deaths, Reseeds, Gen]));
  ALog.Add(Format('life:time warm=%.1fms(%d gens) step=%.3f cells=%.2f page=%.2f '
    + 'frame=%.2f', [WarmMs, WARM_GENS, StepMs, DrawMs, PageMs, FrameMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if Length(CA) <> GW * GH then
    begin
      ALog.Add(Format('life:fail the buffers hold %d cells for a %dx%d grid',
        [Length(CA), GW, GH]));
      Ok := False;
    end;
  if Gen < 2 then
    begin
      ALog.Add('life:fail no generation ever ran');
      Ok := False;
    end;
  if Pop <= 0 then
    begin
      ALog.Add('life:fail the grid went extinct');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('life:fail the generation was never measured');
      Ok := False;
    end;

  if not SelfTest(ALog) then
      Ok := False;

  if not FChartOk then
    begin
      ALog.Add('life:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('life:state=ok')
  else
      ALog.Add('life:state=fail');
  Result := Ok;
end;

function NewLifeScene: TDemoScene;
begin
  Result := TLifeScene.Create;
end;

end.
