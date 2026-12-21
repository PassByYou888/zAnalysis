unit _309_TerrainLabScene;

{ Delphi 13 / FMX demo _309_TerrainLab, ported to Lazarus 4.8 + FPC 3.2.2.

  CONTOUR TERRAIN
  ---------------
  Two noise fields - one for the height, one to warp where it is sampled - then eight
  contour bands, the band steps as contours, and one row of the field as a profile.

  PORT NOTE 1 - THE FIELD ARRAY WAS TWO HUNDRED SAMPLES TOO SMALL
  --------------------------------------------------------------
  `FH: array [0 .. 95 * 95 - 1] of Single` is 9025 samples, and the SIZE slider goes to
  96, which needs 9216.  At the top of its own range the source writes 191 floats past
  the end of the array - straight through the fields that follow it in the object, so
  the warp value, the timings and the cache keys are all fair game.  It only shows when
  a reader drags SIZE to the maximum, which is the sort of bug that survives a review.
  The port sizes the field from the grid it is about to fill, and checks the length.

  PORT NOTE 2 - THE FRAME CARD ADDED A COST THAT WAS NEVER PAID TWICE
  -------------------------------------------------------------------
  `FRAME := BuildMs + DrawMs` puts the whole field build inside the per frame figure,
  but the field is rebuilt only when a slider moves: on every other frame the card
  charges the reader for work that did not happen, and on a cached frame it reports the
  previous build's cost as if it were current.  The constructor's own build is not timed
  at all, so the FIELD COST card can say "cached" forever and the real cost of the
  default field never appears anywhere.  The port times every build, keeps "last build"
  and "this frame" apart, and reports the rebuild count next to both.

  PORT NOTE 3 - THE HEADER PROMISED DETERMINISM AND NOTHING CHECKED IT
  --------------------------------------------------------------------
  "Nothing is generated twice" is the first line of the unit comment.  The port builds
  the field twice with the same three numbers and compares a checksum, once, and says so
  in the log.

  PORT NOTE 4 - THE CHART WAS IN A UNIT NOBODY NAMED
  --------------------------------------------------
  The profile was multiplied by 100 before plotting, so a height of 0.42 appeared as 42
  with no axis title explaining it.  The port plots the height itself, which is the same
  number the contour bands are cut from.

  PORT NOTE 5 - THE TWO CELLS DID NOT POINT AT EACH OTHER
  -------------------------------------------------------
  The caption says the chart is the middle row of the map, and nothing on the map said
  which row that was.  The port draws the sampled row across the map, so the reader can
  see the cut instead of taking it on faith.

  Live: SIZE, OCTAVES, WARP.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { TChartAxis, for whole-number samples on the x axis. }
  Z.DrawEngine.Chart.Axis,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  SIZE_MIN = 48;
  SIZE_MAX = 96;
  SIZE_DEF = 72;

  OCT_MIN = 2;
  OCT_MAX = 6;
  OCT_DEF = 4;

  WARP_MIN = 0.0;
  WARP_MAX = 1.0;
  WARP_DEF = 0.4;

  BANDS = 8;

  { Seeds for the two fields: the height field and the warp that moves its sample. }
  SEED_HEIGHT = 7;
  SEED_WARP = 11;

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

  TTerrainScene = class(TDemoScene)
  private
    GSize, FOct: Integer;
    FH: array of Single;
    FWarp: Single;
    BuildMs, DrawMs, PageMs, FrameMs: Double;
    CacheSize, CacheOct: Integer;
    CacheWarp: Single;
    Rebuilds: Integer;
    MinH, MaxH, MeanH: Double;
    Profile: array of Single;
    ProfileRow: Integer;
    BandCount: array [0 .. BANDS - 1] of Integer;
    BandsUsed: Integer;

    DetChecked: Boolean;
    Deterministic: Boolean;
    LastChecksum: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;

    procedure Build;
    function Checksum: Double;
    procedure CheckDeterminism;
    function BandOf(const IX, IY: Integer; const ASpan: Single): Integer;
    function BandColor(const B: Integer): TDEColor;
    procedure DrawMap(D: TDrawEngine; const Box: TDERect);
    procedure DrawProfile(D: TDrawEngine; const Rc: TDERect);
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

function NewTerrainScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function Plural(const N: Integer; const AWord: string): string;
begin
  if N = 1 then
      Result := AWord
  else
      Result := AWord + 's';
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

constructor TTerrainScene.Create;
begin
  Meta.FileBase := '_309_TerrainLab';
  Meta.Title := 'CONTOUR TERRAIN';
  Meta.Subtitle :=
    'a height field, eight contour bands, and the ridgelines fall out of both';
  Meta.Description :=
    'value noise fbm with a warp term -> height grid -> contour banding -> ridge lines '
    + 'where the band steps -> elevation profile';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SIZE', SIZE_MIN, SIZE_MAX, SIZE_DEF, '');
  SetLiveParamSpec(1, 'OCTAVES', OCT_MIN, OCT_MAX, OCT_DEF, '');
  SetLiveParamSpec(2, 'WARP', WARP_MIN, WARP_MAX, WARP_DEF, '');

  GSize := SIZE_DEF;
  FOct := OCT_DEF;
  FWarp := WARP_DEF;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'height along the cut';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('h');
    FChart.AddSeries('line', 'k', 'h',
      'smooth=false;linewidth=2.2;marker=none').Name := 'height, 0 to 1';
    FChart.XAxis.TickInteger := True;
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  { Timed, because the cost of the field a reader is looking at has to be on the page,
    not only the cost of the next one. }
  BuildMs := 0;
  Build;
  { Counted at the call site: the identity check below builds the field too, and a
    reader should not see a diagnostic reported as work the picture needed. }
  Inc(Rebuilds);
  CheckDeterminism;
end;

destructor TTerrainScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ Two noise fields instead of one: the first is the terrain, the second moves the
  sampling point sideways, which is what turns round blobs into ridges and valleys that
  look pushed up rather than drawn. }
procedure TTerrainScene.Build;
var
  X, Y, I, N: Integer;
  U, V, Wx, Wy, H, T0: Single;
  K: Integer;
begin
  N := GSize * GSize;
  { Sized from the grid, not from a constant that happened to be 95: the slider goes to
    96, and the source's fixed 95 x 95 array was written past its end at that size. }
  if Length(FH) <> N then
      SetLength(FH, N);
  if Length(Profile) <> GSize then
      SetLength(Profile, GSize);

  MinH := 1.0E9;
  MaxH := -1.0E9;
  MeanH := 0;
  for K := 0 to BANDS - 1 do
      BandCount[K] := 0;

  T0 := PerfMs;
  for Y := 0 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        U := X / (GSize - 1);
        V := Y / (GSize - 1);
        Wx := Fbm2D(U * 3.5 + 11.3, V * 3.5 + 4.7, 3, SEED_WARP) * FWarp * 0.55;
        Wy := Fbm2D(U * 3.5 + 21.9, V * 3.5 + 17.1, 3, SEED_WARP) * FWarp * 0.55;
        H := Fbm2D(U * 4.2 + Wx, V * 4.2 + Wy, FOct, SEED_HEIGHT);
        FH[Y * GSize + X] := H;
        if H < MinH then
            MinH := H;
        if H > MaxH then
            MaxH := H;
        MeanH := MeanH + H;
      end;
  BuildMs := PerfMs - T0;
  MeanH := MeanH / N;

  ProfileRow := GSize div 2;
  I := ProfileRow * GSize;
  for X := 0 to GSize - 1 do
      Profile[X] := FH[I + X];

  { Band occupancy, counted once here: the map's palette is not the only thing that
    depends on it, the check below does too. }
  BandsUsed := 0;
  if (MaxH - MinH) > 1E-6 then
    begin
      for Y := 0 to GSize - 1 do
        for X := 0 to GSize - 1 do
            Inc(BandCount[BandOf(X, Y, MaxH - MinH)]);
      for K := 0 to BANDS - 1 do
          if BandCount[K] > 0 then
              Inc(BandsUsed);
    end;

  CacheSize := GSize;
  CacheOct := FOct;
  CacheWarp := FWarp;
end;

function TTerrainScene.BandOf(const IX, IY: Integer;
  const ASpan: Single): Integer;
var
  T: Single;
begin
  if ASpan <= 1E-6 then
      Exit(0);
  T := (FH[IY * GSize + IX] - MinH) / ASpan * (BANDS - 0.01);
  Result := Trunc(T);
  if Result < 0 then
      Result := 0;
  if Result > BANDS - 1 then
      Result := BANDS - 1;
end;

function TTerrainScene.BandColor(const B: Integer): TDEColor;
var
  T: Single;
begin
  { Deep blue-green for the valley floor, through green, to a warm ochre for the peaks:
    one continuous ramp, because a contour map is a single quantity, not eight things. }
  T := B / (BANDS - 1);
  Result := Hsv(0.56 - 0.50 * T, 0.62, 0.16 + 0.72 * T, 1.0);
end;

{ A cheap order-dependent checksum of the whole field: enough to tell two builds apart
  without keeping a copy of one. }
function TTerrainScene.Checksum: Double;
var
  I: Integer;
  S: Double;
begin
  S := 0;
  for I := 0 to Length(FH) - 1 do
      S := S + FH[I] * (1 + (I mod 37) * 0.017);
  Result := S;
end;

{ "Nothing is generated twice" is the claim in the unit comment, so it is measured once:
  the same three numbers must produce the same field, bit for bit. }
procedure TTerrainScene.CheckDeterminism;
var
  First: Double;
begin
  First := Checksum;
  Build;
  LastChecksum := Checksum;
  Deterministic := Abs(LastChecksum - First) < 1E-9;
  DetChecked := True;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TTerrainScene.DrawMap(D: TDrawEngine; const Box: TDERect);
var
  X, Y, B, X0, BL, BU, K: Integer;
  W, H, S, Cw, Ch, Span, Lx, Ly, RowH, BarMax, GroupW, Off: Single;
  Map: TDERect;
  Total: Integer;
  Cap: string;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Span := MaxH - MinH;
  if Span < 0.0001 then
      Span := 1;

  { Square cells, or the contours lean.  The stage cell is nearly three times wider than
    it is tall, and stretching a 72 x 72 grid across it would turn every 45 degree ridge
    into a flat one; the source did exactly that.  The map takes the height it has, and
    the surplus width becomes the band legend - a second reading of the same counts
    instead of empty panel. }
  S := H;
  if W * 0.62 < S then
      S := W * 0.62;
  { The map and its legend are one composition, centred together, or the pair sits hard
    against the left edge with a hole on the right. }
  GroupW := S + 26 + 148 + 200 + 56;
  Off := (W - GroupW) * 0.5;
  if Off < 0 then
      Off := 0;
  Map := RectV2(Box[0, 0] + Off, Box[0, 1] + (H - S) * 0.5, Box[0, 0] + Off + S,
    Box[0, 1] + (H + S) * 0.5);
  Cw := S / GSize;
  Ch := Cw;

  { Run length first: a banded row is a short list of constant runs, so one box per run
    draws exactly the same picture as one box per cell for a fraction of the calls. }
  for Y := 0 to GSize - 1 do
    begin
      X := 0;
      while X < GSize do
        begin
          B := BandOf(X, Y, Span);
          X0 := X;
          Inc(X);
          while (X < GSize) and (BandOf(X, Y, Span) = B) do
              Inc(X);
          D.FillBox(RectV2(Map[0, 0] + X0 * Cw, Map[0, 1] + Y * Ch,
            Map[0, 0] + X * Cw + 0.7, Map[0, 1] + (Y + 1) * Ch + 0.7), BandColor(B));
        end;
    end;

  { Contours only where the band actually steps. }
  for Y := 0 to GSize - 1 do
    for X := 1 to GSize - 1 do
      begin
        B := BandOf(X, Y, Span);
        BL := BandOf(X - 1, Y, Span);
        if BL <> B then
            D.DrawLine(Vec2(Map[0, 0] + X * Cw, Map[0, 1] + Y * Ch),
              Vec2(Map[0, 0] + X * Cw, Map[0, 1] + (Y + 1) * Ch),
              C(0.02, 0.03, 0.05, 0.62), 1.1);
      end;
  for Y := 1 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        B := BandOf(X, Y, Span);
        BU := BandOf(X, Y - 1, Span);
        if BU <> B then
            D.DrawLine(Vec2(Map[0, 0] + X * Cw, Map[0, 1] + Y * Ch),
              Vec2(Map[0, 0] + (X + 1) * Cw, Map[0, 1] + Y * Ch),
              C(0.02, 0.03, 0.05, 0.62), 1.1);
      end;

  { The row the chart is cut from, drawn on the map so the two cells point at each
    other instead of asking the reader to believe the caption. }
  D.DrawLine(Vec2(Map[0, 0], Map[0, 1] + (ProfileRow + 0.5) * Ch),
    Vec2(Map[1, 0], Map[0, 1] + (ProfileRow + 0.5) * Ch), C(1.0, 0.94, 0.55, 0.95), 1.6);

  { The legend: eight bands, their measured height interval, and how much of the field
    each one owns.  Highest band at the top, which is the way the map reads. }
  Lx := Map[1, 0] + 26;
  RowH := S / BANDS;
  BarMax := Box[1, 0] - Lx - 200;
  if BarMax > 200 then
      BarMax := 200;
  if (BarMax < 50) or (RowH < 18) then
      Exit;
  Total := GSize * GSize;
  for K := BANDS - 1 downto 0 do
    begin
      Ly := Map[0, 1] + (BANDS - 1 - K) * RowH + RowH * 0.5;
      D.FillBox(RectV2(Lx, Ly - 8, Lx + 28, Ly + 7), BandColor(K));
      D.DrawBox(RectV2(Lx, Ly - 8, Lx + 28, Ly + 7), C(0.30, 0.38, 0.48, 0.55), 1);
      Cap := Format('%.3f - %.3f', [MinH + Span * K / BANDS, MinH + Span * (K + 1) /
        BANDS]);
      TextAt(D, Lx + 38, Ly - 9, 104, Cap, 11, InkColor);
      D.FillBox(RectV2(Lx + 148, Ly - 5, Lx + 148 + BarMax, Ly + 5),
        C(0.10, 0.14, 0.20, 1));
      D.FillBox(RectV2(Lx + 148, Ly - 5, Lx + 148 + BarMax * BandCount[K] / Total,
        Ly + 5), BandColor(K));
      TextAt(D, Lx + 148 + BarMax + 10, Ly - 8, 46,
        Format('%.0f%%', [100 * BandCount[K] / Total]), 10, MutedColor);
    end;
end;

{ -------------------------------- the chart -------------------------------- }

procedure TTerrainScene.DrawProfile(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Npts: Integer;
  Cap: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Npts := GSize;
  if FChart <> nil then
    begin
      for I := 0 to Npts - 1 do
        begin
          FChart.Data.SetNumber('k', I, I);
          { The height itself, not a hundred times the height: this is the same number
            the contour bands are cut from. }
          FChart.Data.SetNumber('h', I, Profile[I]);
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

  Cap := Format('range %.3f  /  mean %.3f  /  %d octaves', [MaxH - MinH, MeanH, FOct]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('range %.3f  /  %d octaves', [MaxH - MinH, FOct]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := Format('row %d of the map, the band the yellow line runs along', [ProfileRow]);
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('row %d of the map', [ProfileRow]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TTerrainScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '309 TERRAIN', 'CONTOUR TERRAIN',
    'a height field, eight contour bands, and the ridgelines fall out of both');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE MAP',
    'band edges are contours, and the warp term is why they are not circles',
    'band edges are contours, warped by a second field');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'ELEVATION',
    'the row under the yellow line, plotted as it is, 0 to 1 noise height',
    'the row under the yellow line');
end;

procedure TTerrainScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'GRID';
  Values[0] := Format('%dx%d', [GSize, GSize]);
  Notes[0] := Format('%d samples  /  cached until a slider moves', [GSize * GSize]);
  Accents[0] := AccentColor;

  Labels[1] := 'FIELD COST';
  Values[1] := Format('%.2f ms', [BuildMs]);
  Notes[1] := Format('%d octaves  /  %d %s  /  last build', [FOct, Rebuilds,
    Plural(Rebuilds, 'rebuild')]);
  Accents[1] := GreenColor;

  Labels[2] := 'HEIGHT RANGE';
  Values[2] := Format('%.3f', [MaxH - MinH]);
  Notes[2] := Format('warp %.2f  /  %d of %d bands used', [FWarp, BandsUsed, BANDS]);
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
      Values[3] := Format('%.1f ms', [FrameMs]);
      Notes[3] := Format('%.0f page  /  %.2f map  /  %d %s', [PageMs, DrawMs, Rebuilds,
        Plural(Rebuilds, 'build')]);
    end;
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d samples  /  cached', [GSize * GSize]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%d octaves  /  %d %s', [FOct, Rebuilds,
        Plural(Rebuilds, 'build')]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('warp %.2f  /  %d bands', [FWarp, BandsUsed]);
  { Only the measured note has a shorter form: the first frame's placeholder must not be
    replaced by timings it does not have. }
  if (FrameMs >= 0.05) and not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.0f page / %.2f map', [PageMs, DrawMs]);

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

procedure TTerrainScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0, TFrame: Double;
  Need, NeedOct: Integer;
  NeedWarp: Single;
begin
  { Whole frame, chart and cards included: the source reported build plus map only, so
    its frame figure missed the two cells that take the longest. }
  TFrame := PerfMs;
  Need := Round(ClampS(Ctx.LiveParam[0], SIZE_MIN, SIZE_MAX));
  NeedOct := Round(ClampS(Ctx.LiveParam[1], OCT_MIN, OCT_MAX));
  NeedWarp := ClampS(Ctx.LiveParam[2], WARP_MIN, WARP_MAX);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { The field depends on three numbers, so it is rebuilt when one of them moves and
    reused otherwise: a still picture should not pay for itself sixty times a second. }
  if (Need <> CacheSize) or (NeedOct <> CacheOct) or
    (Abs(NeedWarp - CacheWarp) > 0.0005) then
    begin
      GSize := Need;
      FOct := NeedOct;
      FWarp := NeedWarp;
      Build;
      Inc(Rebuilds);
    end;

  T0 := PerfMs;
  DrawMap(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawProfile(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it.  The cards are drawn before
    the frame is finished, so they carry the previous frame's total; the footer says
    something that cannot go stale instead. }
  if Ctx.Width < 1600 then
      Note := Format('%d samples, %d octaves, %d of %d bands', [GSize * GSize, FOct,
        BandsUsed, BANDS])
  else
      Note := 'one more octave is one more multiply per sample, and one more scale of '
        + 'ridge on the map';
  DrawFooter(D, Ctx, Note);
  D.Flush;
  FrameMs := PerfMs - TFrame;
end;

procedure TTerrainScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TTerrainScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, X: Integer;
  ProfileOk: Boolean;
  BandSum: Integer;
begin
  Ok := True;
  ALog.Add(Format('terrain:grid=%d octaves=%d warp=%.2f', [GSize, FOct, FWarp]));
  ALog.Add(Format('terrain:range=%.4f mean=%.4f bands=%d/%d', [MaxH - MinH, MeanH,
    BandsUsed, BANDS]));
  ALog.Add(Format('terrain:time build=%.3f map=%.3f page=%.2f frame=%.1f rebuilds=%d',
    [BuildMs, DrawMs, PageMs, FrameMs, Rebuilds]));
  ALog.Add(Format('terrain:deterministic=%s checksum=%.6f', [BoolToStr(Deterministic,
    True), LastChecksum]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  { The field has to be exactly the grid it claims: the source's fixed array was 191
    samples short at the top of the slider, and that is the kind of thing that does not
    announce itself. }
  if Length(FH) <> GSize * GSize then
    begin
      ALog.Add(Format('terrain:fail the field holds %d samples for a %dx%d grid',
        [Length(FH), GSize, GSize]));
      Ok := False;
    end;

  BandSum := 0;
  for I := 0 to BANDS - 1 do
      BandSum := BandSum + BandCount[I];
  if BandSum <> GSize * GSize then
    begin
      ALog.Add(Format('terrain:fail the bands cover %d of %d samples', [BandSum, GSize *
        GSize]));
      Ok := False;
    end;

  ProfileOk := True;
  for X := 0 to GSize - 1 do
      if Abs(Profile[X] - FH[ProfileRow * GSize + X]) > 1E-9 then
          ProfileOk := False;
  if not ProfileOk then
    begin
      ALog.Add('terrain:fail the profile is not the row it claims to be');
      Ok := False;
    end;
  if ProfileRow <> GSize div 2 then
    begin
      ALog.Add('terrain:fail the cut is not the middle row');
      Ok := False;
    end;

  if (MaxH - MinH) < 0.05 then
    begin
      ALog.Add('terrain:fail the field is flat, noise did nothing');
      Ok := False;
    end;
  { Eight bands and a noise field: five of them in use is the least that still reads as
    a contour map rather than a single flat colour. }
  if BandsUsed < 5 then
    begin
      ALog.Add(Format('terrain:fail only %d of %d bands are occupied', [BandsUsed,
        BANDS]));
      Ok := False;
    end;
  if not DetChecked then
    begin
      ALog.Add('terrain:fail determinism was never checked');
      Ok := False;
    end
  else if not Deterministic then
    begin
      ALog.Add('terrain:fail the same three numbers produced two different fields');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('terrain:fail the field was never timed');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('terrain:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('terrain:state=ok')
  else
      ALog.Add('terrain:state=fail');
  Result := Ok;
end;

function NewTerrainScene: TDemoScene;
begin
  Result := TTerrainScene.Create;
end;

end.
