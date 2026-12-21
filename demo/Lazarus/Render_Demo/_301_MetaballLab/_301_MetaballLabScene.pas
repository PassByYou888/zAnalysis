unit _301_MetaballLabScene;

{ Delphi 13 / FMX demo _301_MetaballLab, ported to Lazarus 4.8 + FPC 3.2.2.

  METABALL ISOLINE
  ----------------
  Scalar field -> grid sampling -> marching squares -> triple stroke.
  Eight wandering masses push a field out; the page draws the curve where that
  field crosses a threshold, and the chart shows the field averaged down each
  column, which is where the curve has to cross too.

  PORT NOTE 1 - SAMPLE THE LATTICE, NOT THE CELLS
  -----------------------------------------------
  The original asks the field for four corners of every cell, so every lattice
  vertex is evaluated four times: 96 x 96 cells means 36864 evaluations for 9409
  distinct points.  The field is a sum over every blob, which makes that waste the
  dominant cost of the frame.  The lattice is sampled once here - (N+1)^2 points -
  and the cells read their corners out of it.  The page reports both numbers, so
  the saving is visible rather than claimed.

  PORT NOTE 2 - THE SADDLE CELL IS DECIDED BY THE CENTRE
  -----------------------------------------------------
  When all four edges of a cell cross the level, two contour segments enter the
  cell and the pairing decides whether they run past each other or around.  The
  original pairs them in reading order - (top,right) and (bottom,left) - and says in
  a comment that it does not consult the centre value.  That is right for half of
  the saddles and wrong for the other half, where it draws the two segments as a
  crossing X that the field never had.  The pairing here follows the standard rule:
  fetch the centre value, and if the centre is inside the level the two inside
  corners are joined through it, otherwise they are separate pockets.

  PORT NOTE 3 - NOTHING IS CACHED
  -------------------------------
  The masses drift on coprime Lissajous loops, so no two frames agree and every
  frame re-samples and re-crosses the whole grid.  That is the point of the page:
  the cost card is a measurement of the construction, not of a cache.

  Live: BLOBS (sources), ISO LEVEL (threshold), GRID (cells per axis).
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { The series registry is filled by unit initialisation: naming the series unit
    is what makes 'line' resolvable, and leaving it out is a run time error. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit;

const
  BLOB_MAX = 24;
  BLOB_MIN = 3;
  BLOB_DEF = 8;

  ISO_MIN = 0.2;
  ISO_MAX = 1.0;
  ISO_DEF = 0.5;

  GRID_MIN = 16;
  GRID_MAX = 96;
  GRID_DEF = 56;

  { The field is sampled per cell corner, so the lattice is one wider than the grid
    in each direction. }
  LATTICE_MAX = (GRID_MAX + 1) * (GRID_MAX + 1);

  PROFILE_N = 64;
  PROFILE_ROWS = 16;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { One metaball: a centre that wanders on a Lissajous and the mass it carries. }
  TBlob = record
    X, Y: Single;
    M: Single;
  end;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TMetaballScene = class(TDemoScene)
  private
    Blobs: array [0 .. BLOB_MAX - 1] of TBlob;
    Live: Integer;
    FIso: Single;
    Grid: Integer;

    { The sampled lattice, row major, (Grid+1)^2 valid entries. }
    Lattice: array [0 .. LATTICE_MAX - 1] of Single;

    SampleCountCells: Integer;
    SampleCountPoints: Integer;
    SegCount: Integer;
    SaddleCount: Integer;
    OddCorner: Integer;
    Cross: array [0 .. PROFILE_N - 1] of Single;
    AvgField, PeakField: Double;

    MoveMs: Double;
    SampleMs: Double;
    StrokeMs: Double;
    StrokeFlush: Double;
    ChartPaint: Double;
    ChartFlush: Double;
    PageMs: Double;
    CardTailMs: Double;
    FrameMs: Double;
    StageW: Single;
    StageH: Single;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    Frames: Integer;

    procedure MoveBlobs(const ATime: Double);
    function FieldAt(const X, Y: Single): Single;
    procedure SampleLattice;
    procedure DrawContours(D: TDrawEngine; const Box: TDERect);
    procedure DrawSignal(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMetaballScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ Clamp through parameters, never through a cast: in FPC `Single(1)` is a hard
  reinterpretation of the memory at that address, not a conversion, so it reads 0. }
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
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ HSV to RGBA, hue in turns.  Local because the FMX demo took it from
  MotionDemo.Kit, and a demo in this port carries its own small helpers. }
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

{ A 2D lattice hash, so the masses carry the same weights on every run. }
function Hash2(const IX, IY: Integer): Single;
var
  H: Cardinal;
begin
  H := Cardinal(IX) * 374761393 + Cardinal(IY) * 668265263 + 2246822519;
  H := H xor (H shr 13);
  H := H * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $FFFFFF;
end;

{ -------------------------------- the scene -------------------------------- }

constructor TMetaballScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_301_MetaballLab';
  Meta.Title := 'METABALL ISOLINE';
  Meta.Subtitle :=
    'eight wandering masses and the curve where their summed field crosses the threshold';
  Meta.Description :=
    'metaball field on a sampling lattice -> marching squares per cell -> iso contour drawn three times for weight -> field profile on the chart';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'BLOBS', BLOB_MIN, BLOB_MAX, BLOB_DEF, '');
  SetLiveParamSpec(1, 'ISO LEVEL', ISO_MIN, ISO_MAX, ISO_DEF, '');
  SetLiveParamSpec(2, 'GRID', GRID_MIN, GRID_MAX, GRID_DEF, '');

  for I := 0 to BLOB_MAX - 1 do
    begin
      Blobs[I].X := 0.5;
      Blobs[I].Y := 0.5;
      Blobs[I].M := 1;
    end;
  for I := 0 to PROFILE_N - 1 do
      Cross[I] := 0;

  { A chart is a feature, not a precondition: built under a guard so a series that
    failed to register costs this cell and not the page. }
  { The profile has to be plotted in log10.  The field is a sum of inverse quartic
    potentials, so it spans four decades - hundreds on a mass, thousandths halfway
    between two - while the level lives between 0.2 and 1.0.  On a linear axis the
    level sits on the floor and the caption's claim that the two views agree cannot
    be checked by eye.  One axis unit per decade, plus a flat reference series at
    log10(iso), and the crossing is a crossing again. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'FIELD PROFILE (log10)';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.Data.AddColumn('i');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=true;linewidth=2.2;marker=none').Name := 'field';
    FChart.AddSeries('line', 'k', 'i',
      'smooth=false;linewidth=1.6;marker=none').Name := 'iso';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  FIso := ISO_DEF;
  Grid := GRID_DEF;
  Live := BLOB_DEF;
  MoveBlobs(0);
  SampleLattice;
end;

destructor TMetaballScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ The masses drift on coprime Lissajous loops, so the picture never repeats on a
  short cycle and every frame has to be re-sampled. }
procedure TMetaballScene.MoveBlobs(const ATime: Double);
var
  I: Integer;
begin
  for I := 0 to Live - 1 do
    begin
      Blobs[I].X := 0.5 + 0.34 * Sin(ATime * (0.31 + 0.07 * I) + I * 1.7);
      Blobs[I].Y := 0.5 + 0.32 * Cos(ATime * (0.27 + 0.05 * I) + I * 2.3);
      Blobs[I].M := 0.6 + 0.5 * Hash2(I * 7 + 5, 31);
    end;
end;

{ Sum of inverse quartic potentials: the cheapest field that still looks like
  liquid, because two nearby masses add up and the iso curve around them fuses into
  one shape long before the circles touch. }
function TMetaballScene.FieldAt(const X, Y: Single): Single;
var
  I: Integer;
  DX, DY: Single;
begin
  Result := 0;
  for I := 0 to Live - 1 do
    begin
      DX := X - Blobs[I].X;
      DY := Y - Blobs[I].Y;
      Result := Result + Blobs[I].M * 0.00005 / Sqr(DX * DX + DY * DY + 0.0004);
    end;
end;

{ One pass over the lattice, (Grid+1)^2 points, row major.  The cells then read
  four corners instead of evaluating the field four times. }
procedure TMetaballScene.SampleLattice;
var
  I, J, N: Integer;
  W: Single;
begin
  N := Grid;
  if N < GRID_MIN then
      N := GRID_MIN;
  if N > GRID_MAX then
      N := GRID_MAX;
  W := 1 / N;
  for J := 0 to N do
    for I := 0 to N do
        Lattice[J * (N + 1) + I] := FieldAt(I * W, J * W);
  SampleCountPoints := (N + 1) * (N + 1);
  SampleCountCells := N * N;
end;

{ Marching squares over the sampled lattice.  Each cell looks at its four corners,
  places one crossing per crossed edge by linear interpolation, and joins the
  crossings: two of them for a simple cell, four for a saddle. }
procedure TMetaballScene.DrawContours(D: TDrawEngine; const Box: TDERect);
var
  I, J, N, Base, Cnt: Integer;
  W, H, CW, CH, V0, V1, V2, V3, Cen, T: Single;
  PX, PY: array [0 .. 3] of Single;
  Outer, Middle, Inner: TDEColor;
  In0, In1, In2, In3: Boolean;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  N := Grid;
  if N < GRID_MIN then
      N := GRID_MIN;
  if N > GRID_MAX then
      N := GRID_MAX;
  CW := W / N;
  CH := H / N;

  SegCount := 0;
  SaddleCount := 0;
  OddCorner := 0;

  Outer := C(0.10, 0.62, 0.95, 0.22);
  Middle := C(0.35, 0.86, 0.98, 0.55);
  Inner := C(0.92, 1.0, 1.0, 0.95);

  for J := 0 to N - 1 do
    for I := 0 to N - 1 do
      begin
        Base := J * (N + 1) + I;
        V0 := Lattice[Base];
        V1 := Lattice[Base + 1];
        V2 := Lattice[Base + N + 2];
        V3 := Lattice[Base + N + 1];

        In0 := V0 >= FIso;
        In1 := V1 >= FIso;
        In2 := V2 >= FIso;
        In3 := V3 >= FIso;
        Cnt := 0;

        { Edge order: 0 top (V0-V1), 1 right (V1-V2), 2 bottom (V2-V3), 3 left
          (V3-V0).  The crossing sits where the linear interpolant meets the level,
          which is why the contour is smooth rather than snapped to the grid. }
        if In0 <> In1 then
          begin
            if V1 <> V0 then
                T := (FIso - V0) / (V1 - V0)
            else
                T := 0.5;
            PX[Cnt] := Box[0, 0] + (I + T) * CW;
            PY[Cnt] := Box[0, 1] + J * CH;
            Inc(Cnt);
          end;
        if In1 <> In2 then
          begin
            if V2 <> V1 then
                T := (FIso - V1) / (V2 - V1)
            else
                T := 0.5;
            PX[Cnt] := Box[0, 0] + (I + 1) * CW;
            PY[Cnt] := Box[0, 1] + (J + T) * CH;
            Inc(Cnt);
          end;
        if In2 <> In3 then
          begin
            if V3 <> V2 then
                T := (FIso - V2) / (V3 - V2)
            else
                T := 0.5;
            PX[Cnt] := Box[0, 0] + (I + 1 - T) * CW;
            PY[Cnt] := Box[0, 1] + (J + 1) * CH;
            Inc(Cnt);
          end;
        if In3 <> In0 then
          begin
            if V0 <> V3 then
                T := (FIso - V3) / (V0 - V3)
            else
                T := 0.5;
            PX[Cnt] := Box[0, 0] + I * CW;
            PY[Cnt] := Box[0, 1] + (J + 1 - T) * CH;
            Inc(Cnt);
          end;

        if Cnt = 2 then
          begin
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]), Outer, 9.0);
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]), Middle, 3.4);
            D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]), Inner, 1.2);
            Inc(SegCount);
          end
        else if Cnt = 4 then
          begin
            { The saddle.  The centre decides which pair of crossings belongs
              together: inside the level, the two inside corners are joined through
              the middle and the outside corners are separate pockets (top,right)
              and (bottom,left); outside it is the other way round.  Pairing in
              reading order - what the original does - draws an X here, and the
              field never had one. }
            Inc(SaddleCount);
            Cen := (V0 + V1 + V2 + V3) * 0.25;
            if (Cen >= FIso) = (In0 and In2) then
              begin
                D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]), Outer, 9.0);
                D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]), Middle, 3.4);
                D.DrawLine(Vec2(PX[0], PY[0]), Vec2(PX[1], PY[1]), Inner, 1.2);
                D.DrawLine(Vec2(PX[2], PY[2]), Vec2(PX[3], PY[3]), Outer, 9.0);
                D.DrawLine(Vec2(PX[2], PY[2]), Vec2(PX[3], PY[3]), Middle, 3.4);
                D.DrawLine(Vec2(PX[2], PY[2]), Vec2(PX[3], PY[3]), Inner, 1.2);
              end
            else
              begin
                D.DrawLine(Vec2(PX[3], PY[3]), Vec2(PX[0], PY[0]), Outer, 9.0);
                D.DrawLine(Vec2(PX[3], PY[3]), Vec2(PX[0], PY[0]), Middle, 3.4);
                D.DrawLine(Vec2(PX[3], PY[3]), Vec2(PX[0], PY[0]), Inner, 1.2);
                D.DrawLine(Vec2(PX[1], PY[1]), Vec2(PX[2], PY[2]), Outer, 9.0);
                D.DrawLine(Vec2(PX[1], PY[1]), Vec2(PX[2], PY[2]), Middle, 3.4);
                D.DrawLine(Vec2(PX[1], PY[1]), Vec2(PX[2], PY[2]), Inner, 1.2);
              end;
            Inc(SegCount, 2);
          end
        else if Cnt = 1 then
          begin
            { One crossing cannot happen on a closed contour.  It is counted instead
              of drawn: a non-zero number here means the level sits exactly on a
              corner and the interpolation divided by a zero span. }
            Inc(OddCorner);
          end;
      end;

  { The masses themselves, so the eye can connect a curve to the source that
    pulled it out.  Radius in field units, not pixels, so the dots keep their
    meaning at any grid. }
  for I := 0 to Live - 1 do
      D.FillEllipse(
        RectV2(Box[0, 0] + (Blobs[I].X - 0.008) * W,
          Box[0, 1] + (Blobs[I].Y - 0.012) * H,
          Box[0, 0] + (Blobs[I].X + 0.008) * W,
          Box[0, 1] + (Blobs[I].Y + 0.012) * H),
        HsvColor(0.55 + 0.1 * I, 0.55, 0.95, 0.9));
end;

{ -------------------------------- the chart -------------------------------- }

procedure TMetaballScene.DrawSignal(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, J: Integer;
  Sum, Peak: Double;
  Cap, Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  { The profile is the field averaged down each column, sixteen rows deep.  It is
    the same field the contour is cut from, so where this line crosses the level the
    curve above has to pass - two views of one number. }
  Sum := 0;
  Peak := 0;
  for I := 0 to PROFILE_N - 1 do
    begin
      Cross[I] := 0;
      for J := 0 to PROFILE_ROWS - 1 do
          Cross[I] := Cross[I] + FieldAt(I / (PROFILE_N - 1), J / (PROFILE_ROWS - 1));
      Cross[I] := Cross[I] / PROFILE_ROWS;
      Sum := Sum + Cross[I];
      if Cross[I] > Peak then
          Peak := Cross[I];
    end;
  AvgField := Sum / PROFILE_N;
  PeakField := Peak;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if FChart = nil then
    begin
      TextCenter(D, Plot, 'chart unavailable, see the run log', 12, AmberColor);
      Exit;
    end;

  for I := 0 to PROFILE_N - 1 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Log10(Max(Cross[I], 1E-6)));
      FChart.Data.SetNumber('i', I, Log10(FIso));
    end;
  FChart.Data.RowCount := PROFILE_N;
  FChartRows := PROFILE_N;
  FChart.ClearReferences;

  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  { Two caption lines, each with a shorter fallback: the window renders this cell
    422 px wide and a sentence that fits the 1600 px page would run under the
    sidebar there, which reads as a clipped caption and is exactly what a page
    must not do. }
  Cap := Format('column mean %.3f  /  peak %.3f  /  iso %.2f', [AvgField, PeakField,
    FIso]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('mean %.3f  /  peak %.3f', [AvgField, PeakField]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'column mean of the same field, log10; the flat line is the iso level, so every crossing is a place the contour above must thread';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'log10 column mean, flat line = iso level';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'log10 mean, flat line = iso';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TMetaballScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);
  StageW := Box[1, 0] - Box[0, 0];
  StageH := Box[1, 1] - Box[0, 1];

  DrawHeader(D, Ctx, '301 ISO', 'METABALL ISOLINE',
    'the curve where eight wandering inverse quartic potentials add up to the threshold');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'ISO CONTOUR',
    'sampled once per lattice point, crossed edge by edge, drawn three times for weight',
    'sampled, crossed, drawn three times');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'FIELD PROFILE (LOG10)',
    'the field averaged down each column, sixteen rows deep, one axis unit per decade',
    'the field down each column, log10');

  if (StageW < 60) or (StageH < 60) then
      Exit;
  D.FillBox(Box, C(0.014, 0.021, 0.036, 1));
end;

procedure TMetaballScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y, CardW: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'BLOB COUNT';
  Values[0] := Format('%d', [Live]);
  Notes[0] := Format('iso %.2f  /  grid %d x %d', [FIso, Grid, Grid]);
  Accents[0] := AccentColor;

  Labels[1] := 'CONTOUR';
  Values[1] := Format('%d seg', [SegCount]);
  Notes[1] := Format('%d cells  /  %d lattice samples  /  %d saddles', [SampleCountCells,
    SampleCountPoints, SaddleCount]);
  Accents[1] := GreenColor;

  { Sampling the lattice once instead of the corners per cell is a factor of four,
    and the card says the two counts so the saving is a number and not a claim. }
  Labels[2] := 'FIELD COST';
  Values[2] := Format('%.2f ms', [SampleMs + StrokeMs]);
  Notes[2] := Format('%.2f ms sample  /  %.2f ms stroke', [SampleMs, StrokeMs]);
  Accents[2] := AmberColor;

  Labels[3] := 'PEAK';
  Values[3] := Format('%.2f', [PeakField]);
  { Frames counts the ones already finished, and this card is being drawn on the next
    one, so the number reported is the frame the reader is looking at. }
  Notes[3] := Format('mean %.2f  /  frame %d  /  %.1f ms flush', [AvgField,
    Frames + 1, StrokeFlush]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  { The window lays the four cards out 268 px wide, the page 358.  A note written for
    the page runs straight off the right edge of the window card and is cut mid word,
    which reads as a broken card, so each note is chosen against the width it has. }
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('iso %.2f  /  grid %d', [FIso, Grid]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('%d cells  /  %d samples', [SampleCountCells,
        SampleCountPoints]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%.2f sample  /  %.2f stroke', [SampleMs, StrokeMs]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('mean %.2f  /  frame %d', [AvgField, Frames + 1]);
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

procedure TMetaballScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud: string;
  HudW: Single;
  T0: Double;
begin
  Live := Round(ClampS(Ctx.LiveParam[0], BLOB_MIN, BLOB_MAX));
  FIso := ClampS(Ctx.LiveParam[1], ISO_MIN, ISO_MAX);
  Grid := Round(ClampS(Ctx.LiveParam[2], GRID_MIN, GRID_MAX));

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  MoveBlobs(Ctx.Time);
  MoveMs := PerfMs - T0;

  T0 := PerfMs;
  SampleLattice;
  SampleMs := PerfMs - T0;

  Box := CellBoxOf(Lay.StageCell);
  T0 := PerfMs;
  DrawContours(D, Box);
  Hud := Format('%d blobs  /  %d cells  /  %d lattice samples', [Live,
    SampleCountCells, SampleCountPoints]);
  HudW := Min(StageW - 20, D.GetTextSize(Hud, 9)[0] * 1.20 + 16);
  D.FillBox(RectV2(Box[0, 0] + 8, Box[0, 1] + 6, Box[0, 0] + 8 + HudW,
    Box[0, 1] + 26), C(0.02, 0.03, 0.05, 0.86));
  TextAt(D, Box[0, 0] + 16, Box[0, 1] + 9, HudW - 16, Hud, 9,
    C(0.62, 0.74, 0.86, 1));
  StrokeMs := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  StrokeFlush := PerfMs - T0;

  T0 := PerfMs;
  DrawSignal(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  { Summed before the cards are drawn, so the card and the footer quote the frame
    they are drawn on and not the one before it. }
  FrameMs := PageMs + MoveMs + SampleMs + StrokeMs + StrokeFlush + ChartPaint +
    ChartFlush;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx, Format('nothing is tessellated and nothing is cached: %d '
    + 'samples, %d segments, %.2f ms', [SampleCountPoints, SegCount, FrameMs]));
  D.Flush;
  CardTailMs := PerfMs - T0;

  Inc(Frames);
end;

procedure TMetaballScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TMetaballScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('metaball:blobs live=%d iso=%.2f grid=%d frames=%d', [Live, FIso,
    Grid, Frames]));
  ALog.Add(Format('metaball:contour segs=%d saddles=%d odd_corners=%d', [SegCount,
    SaddleCount, OddCorner]));
  ALog.Add(Format('metaball:grid cells=%d samples=%d (one per lattice point)',
    [SampleCountCells, SampleCountPoints]));
  ALog.Add(Format('metaball:field mean=%.4f peak=%.4f', [AvgField, PeakField]));
  ALog.Add(Format('metaball:time move=%.3f sample=%.3f stroke=%.3f frame=%.3f',
    [MoveMs, SampleMs, StrokeMs, FrameMs]));
  ALog.Add(Format('metaball:stage page=%.2f flush=%.2f chart=%.2f/%.2f cards=%.2f',
    [PageMs, StrokeFlush, ChartPaint, ChartFlush, CardTailMs]));
  ALog.Add('chart:render ok=' + BoolToStr(FChartOk, True) +
    Format(' renders=%d', [FChartRenders]));
  if FChart <> nil then
      ALog.Add(Format('chart:rows=%d series=%d', [FChartRows,
        FChart.SeriesCount]))
  else
      ALog.Add('chart:rows=0 series=0 (no chart object) err="' + FChartError + '"');

  if SegCount < 8 then
    begin
      ALog.Add('metaball:fail the contour vanished');
      Ok := False;
    end;
  if PeakField <= 0.05 then
    begin
      ALog.Add('metaball:fail the field is flat');
      Ok := False;
    end;
  { A closed contour has an even number of crossings on every cell it touches, so a
    cell with a single crossing means the level landed exactly on a corner.  It is
    reported rather than hidden: it is a measurement of the level, not a crash. }
  if OddCorner > 0 then
      ALog.Add(Format('metaball:note %d cells had an odd crossing', [OddCorner]));
  if StrokeMs <= 0 then
    begin
      ALog.Add('metaball:fail the contour was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('metaball:fail the chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('metaball:state=ok')
  else
      ALog.Add('metaball:state=fail');
  Result := Ok;
end;

function NewMetaballScene: TDemoScene;
begin
  Result := TMetaballScene.Create;
end;

end.
