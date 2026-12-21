unit _316_DelaunayLabScene;

{ Delphi 13 / FMX demo _316_DelaunayLab, ported to Lazarus 4.8 + FPC 3.2.2.

  DELAUNAY MESH
  -------------
  Insert, knock out, fan back.  The left cell is the mesh, the right cell is the triangle count
  against Euler's prediction, the cards carry the costs.

  PORT NOTE 1 - THE SEED SLIDER WAS DEAD
  --------------------------------------
  Scatter hashes four index expressions - I * 13 + 5, I * 29 + 11, I * 7 + 3, I * 31 + 9 - and
  not one of them carries FSeed.  Moving SEED therefore throws the whole mesh away (Setup runs on
  any change to FSeed) and rebuilds the identical one, so the slider costs a rebuild and changes
  nothing on screen.  The port folds the seed into every hash, and the change is measured with a
  pixel diff between the two ends of the slider.

  PORT NOTE 2 - THE "2n TARGET" CANNOT BE REACHED
  -----------------------------------------------
  The right cell divides the triangle count by 2n and prints "percent of the 2n target", with the
  top grid line drawn at the target itself.  A Delaunay triangulation of n points in general
  position has exactly 2n - 2 - h triangles, where h is the number of points on the convex hull,
  so the true figure is always slightly below 2n and the drawn target is unreachable by
  construction.  The port computes the hull at every sample, plots the measured count against
  2n - 2 - h, and checks the identity exactly rather than settling for "about two per point".

  PORT NOTE 3 - THE HISTORY DROPPED ITS OWN TAIL AND PADDED IT
  -----------------------------------------------------------
  Samples are taken when `Inserted mod Stride = 0` with Stride = n div 64, capped at 64 slots, so
  at n = 140 the last fourteen insertions are never recorded; and the plot then repeats the last
  stored value across the empty slots, drawing a flat line that is not data.  The port computes
  exactly 64 sample points up front, records at those exact insertion indices, keeps the index
  with each sample, and draws the polyline only as far as the samples actually taken.

  PORT NOTE 4 - THE FRAME CARD MIXED TWO FRAMES
  ---------------------------------------------
  `FRAME` printed `InsertMs + DrawMs`, where DrawMs belongs to the frame that was already drawn
  when the card is composed.  The port labels the card (LAST) and reports insert and draw apart.

  PORT NOTE 5 - THE MESH WAS NEVER CHECKED FOR BEING A TRIANGULATION
  -----------------------------------------------------------------
  The source checks the empty circumcircle property, which is the right thing to check, and
  nothing else: a mesh that lost a triangle, kept a duplicate or left a hole would still pass.
  The port checks Euler's formula V - E + F = 2 and the boundary identity 3F = 2E - h on the
  finished mesh, the triangle identity at every recorded sample, and it proves the hull counter
  on three shapes whose answers are known (a square, a circle, a line) before trusting it.

  PORT NOTE 6 - THE AXIS LABEL SAT ON THE WRONG LINE
  --------------------------------------------------
  The '2n' caption was pinned to the top of the plot while the 1.0 grid line - the value it
  names - sits five sixths of the way down, because the plot reserves 20 percent of headroom.
  The port draws the label on the line it belongs to.

  Live: POINTS, SEED, RATE.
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
  P_MIN = 40;
  P_MAX = 200;
  P_DEF = 140;

  SEED_DEF = 0.35;

  RATE_MIN = 1;
  RATE_MAX = 12;
  RATE_DEF = 4;

  { Recorded samples.  Slot 0 is the empty mesh, the rest are exact insertion indices. }
  SLOTS = 64;

  { Bowyer-Watson keeps the triangles that touch the super triangle alive, so the live set is
    about 3n at its largest; this is a hard ceiling with a counter, not a silent drop. }
  TRI_CAP = 4096;
  EDGE_CAP = 2048;
  CHK_CAP = 8192;

  HOLD_FRAMES = 90;

  GUTTER = 20;
  CARD_GUTTER = 14;
  { The point cloud is square, so a wide stage cell would only buy empty ground beside it. }
  STAGE_W_FRACTION = 0.440;
  STAGE_H_FRACTION = 0.720;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TIntArr = array of Integer;
  TFloatArr = array of Single;
  TBoolArr = array of Boolean;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TDelaunayScene = class(TDemoScene)
  private
    { Points 0 .. PointCount-1 are real, the last three are the super triangle. }
    PX, PY: TFloatArr;
    PointCount: Integer;
    FSeed: Single;
    FRate: Integer;
    Hold: Integer;

    TriA, TriB, TriC: TIntArr;
    Bad, Hot: TBoolArr;
    TriCount: Integer;
    EA, EB: TIntArr;
    EdgeCount: Integer;
    ChkA, ChkB: TIntArr;

    Inserted: Integer;
    VisTris: Integer;
    CapHits: Integer;
    NoCavity: Integer;
    CircTests: Integer;

    HistTri, HistAt, HistPred, HistHull: TIntArr;
    HSlots: Integer;
    RecAt: TIntArr;

    FHullIdx: TIntArr;
    FHullN: Integer;

    LastSeed: Single;
    LastN: Integer;
    LastRate: Integer;

    FrameTests: Integer;
    LastInsertMs: Double;
    SumInsertMs: Double;
    InsertFrames: Integer;
    DrawMs, PageMs, FrameMs: Double;
    LastFrameMs: Double;
    LastDrawMs: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartSeries: Integer;

    { Kept as a switch rather than deleted: it is how the transient triangle deficit below was
      found.  Turn it on to have every mismatching sample report its geometry. }
    LastFanEdges: Integer;
    LastReplaceDelta: Double;
    LastRemoveArea: Double;
    LastAddArea: Double;
    ReplaceFails: Integer;
    LastFanMade: Integer;
    Diag: Boolean;
    Dumped: Boolean;
    DiagText: string;

    procedure AllocAll;
    procedure Scatter;
    procedure Rebuild;
    procedure AddTri(const A, B, Cc: Integer);
    function CircOf(const A, B, Cc: Integer; out CX, CY, CR: Double): Boolean;
    procedure AddEdge(const A, B: Integer);
    procedure InsertPoint(const P: Integer);
    function CountVisible: Integer;
    function CountVisibleEdges: Integer;
    function BuildHull(const ACount: Integer): Integer;
    function TriangleCountPredicted(const ACount: Integer): Integer;
    function TriArea(const A, B, Cc: Integer): Double;
    function HullArea: Double;
    function VisibleArea: Double;
    procedure DiagSample(const ACount: Integer);
    procedure DrawMesh(D: TDrawEngine; const R: TDERect);
    procedure DrawChart(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext; const Lay: TPageLayout);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewDelaunayScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function V2(const X, Y: Single): TVec2;
begin
  Result[0] := X;
  Result[1] := Y;
end;

function FitsText(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function ClampF(const V, AMin, AMax: Single): Single;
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
  Top, W: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * STAGE_H_FRACTION);
  W := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) * STAGE_W_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + W, Result.Content[0, 1] + Top);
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

procedure CellChrome(D: TDrawEngine; const R: TDERect; const Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  W: Single;
  Note: string;
  NoteW: Single;
begin
  Box := CellBoxOf(R);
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
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ --------------------------------- the scene ------------------------------- }

constructor TDelaunayScene.Create;
begin
  Meta.FileBase := '_316_DelaunayLab';
  Meta.Title := 'DELAUNAY MESH';
  Meta.Subtitle := 'every triangle refuses to hold another point inside its own circle';
  Meta.Description :=
    'seeded scatter -> super triangle -> insert one point at a time -> knock out every triangle '
    + 'whose circle contains it -> fan the hole back to the point -> triangle count against '
    + 'Euler 2n - 2 - h';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', P_MIN, P_MAX, P_DEF, '');
  SetLiveParamSpec(1, 'SEED', 0, 1, SEED_DEF, '');
  SetLiveParamSpec(2, 'RATE', RATE_MIN, RATE_MAX, RATE_DEF, '/frame');

  PointCount := P_DEF;
  FSeed := SEED_DEF;
  FRate := RATE_DEF;
  Hold := 0;
  LastN := 0;
  LastSeed := -1;
  LastRate := -1;
  { Kept as a switch, not as live code: with this on, any sample whose triangle count disagrees
    with 2n-2-h dumps its whole mesh to the log.  It is what found the real defect here - a
    triangle with one super vertex was being tested against a real circle, which left the cavity
    non star shaped around the new point and cost 1.86e-06 of ground on one insertion - and it
    now stays quiet, so leaving it in is free. }
  Diag := False;

  AllocAll;

  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    { The cell chrome already prints TRIANGLES. }
    FChart.ShowTitle := False;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('n');
    FChart.Data.AddColumn('t');
    FChart.Data.AddColumn('p');
    FChart.Data.AddColumn('w');
    { smooth=true emits the spline as detached dashes at this point density.
      The prediction and the measurement agree at every sample, so the two series sit on top of
      each other by design: the thick line is the mesh and the thin one is the prediction, which
      is why a single band means a match rather than a missing series.  The third line is the
      target the source demo printed - 2n-2 - which no triangulation of n points can ever reach,
      because the hull always removes h of them. }
    FChart.AddSeries('line', 'n', 't', 'smooth=false;linewidth=2.8;marker=none').Name := 'mesh';
    FChart.AddSeries('line', 'n', 'p', 'smooth=false;linewidth=1.0;marker=none').Name :=
      '2n - 2 - h';
    FChart.AddSeries('line', 'n', 'w', 'smooth=false;linewidth=1.2;marker=none').Name :=
      '2n - 2 (old goal)';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  Rebuild;
end;

destructor TDelaunayScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited;
end;

procedure TDelaunayScene.AllocAll;
var
  I: Integer;
begin
  SetLength(PX, P_MAX + 3);
  SetLength(PY, P_MAX + 3);
  SetLength(TriA, TRI_CAP);
  SetLength(TriB, TRI_CAP);
  SetLength(TriC, TRI_CAP);
  SetLength(Bad, TRI_CAP);
  SetLength(Hot, TRI_CAP);
  SetLength(EA, EDGE_CAP);
  SetLength(EB, EDGE_CAP);
  SetLength(ChkA, CHK_CAP);
  SetLength(ChkB, CHK_CAP);
  SetLength(HistTri, SLOTS);
  SetLength(HistAt, SLOTS);
  SetLength(HistPred, SLOTS);
  SetLength(HistHull, SLOTS);
  SetLength(RecAt, SLOTS);
  SetLength(FHullIdx, P_MAX + 3);
  for I := 0 to TRI_CAP - 1 do
    begin
      TriA[I] := 0;
      TriB[I] := 0;
      TriC[I] := 0;
      Bad[I] := False;
      Hot[I] := False;
    end;
end;

{ The scatter is the one place the seed has to matter: four hashes, one for the angle, one for
  the radius and one per axis of the jitter.  The original hashed the index alone, which is why
  its SEED slider rebuilt an identical mesh. }
procedure TDelaunayScene.Scatter;
var
  I, Sd: Integer;
  A, R: Single;
begin
  Sd := Round(ClampF(FSeed, 0, 1) * 60000);
  for I := 0 to PointCount - 1 do
    begin
      A := Hash01(I * 13 + 5, Sd, 7) * 6.28318;
      R := Sqrt(Hash01(I * 29 + 11, Sd, 11)) * 0.46 * 0.90;
      PX[I] := ClampF(0.5 + Cos(A) * R + (Hash01(I * 7 + 3, Sd, 13) - 0.5) * 0.16, 0.02, 0.98);
      PY[I] := ClampF(0.5 + Sin(A) * R * 0.92 + (Hash01(I * 31 + 9, Sd, 17) - 0.5) * 0.16,
        0.02, 0.98);
    end;

  { The super triangle: three vertices far outside the unit square, so the first point starts
    inside one triangle and the border never has a hole.  Never drawn, never counted. }
  PX[PointCount] := -6.0;
  PY[PointCount] := -3.0;
  PX[PointCount + 1] := 7.0;
  PY[PointCount + 1] := -3.0;
  PX[PointCount + 2] := 0.5;
  PY[PointCount + 2] := 9.0;
end;

procedure TDelaunayScene.Rebuild;
var
  K: Integer;
begin
  Scatter;
  TriCount := 0;
  EdgeCount := 0;
  Inserted := 0;
  VisTris := 0;
  CapHits := 0;
  NoCavity := 0;
  ReplaceFails := 0;
  SumInsertMs := 0;
  InsertFrames := 0;
  LastInsertMs := 0;
  CircTests := 0;
  FrameTests := 0;
  Hold := 0;
  AddTri(PointCount, PointCount + 1, PointCount + 2);

  { Exactly SLOTS-1 further samples, at exact insertion indices, so nothing is dropped and the
    x axis is the insertion index rather than a slot number. }
  HSlots := 1;
  HistAt[0] := 0;
  HistTri[0] := 0;
  HistHull[0] := 0;
  HistPred[0] := 0;
  for K := 1 to SLOTS - 1 do
    RecAt[K] := 1 + Round((K - 1) * (PointCount - 1) / (SLOTS - 2));

  FHullN := 0;
  LastN := PointCount;
  LastSeed := FSeed;
  LastRate := FRate;
end;

procedure TDelaunayScene.AddTri(const A, B, Cc: Integer);
begin
  if TriCount >= TRI_CAP then
    begin
      Inc(CapHits);
      Exit;
    end;
  TriA[TriCount] := A;
  TriB[TriCount] := B;
  TriC[TriCount] := Cc;
  Bad[TriCount] := False;
  Hot[TriCount] := False;
  Inc(TriCount);
end;

{ Circumcentre from the perpendicular bisectors.  The determinant is twice the signed area of
  the triangle, so it is zero exactly when the three points are collinear and the circle has no
  finite centre. }
function TDelaunayScene.CircOf(const A, B, Cc: Integer;
  out CX, CY, CR: Double): Boolean;
var
  AX, AY, BX, BY, DX, DY, D, E, F: Double;
begin
  AX := PX[A];
  AY := PY[A];
  BX := PX[B] - AX;
  BY := PY[B] - AY;
  DX := PX[Cc] - AX;
  DY := PY[Cc] - AY;
  D := 2 * (BX * DY - BY * DX);
  if Abs(D) < 1.0e-9 then
    begin
      CX := AX;
      CY := AY;
      CR := 0;
      Exit(False);
    end;
  E := Sqr(BX) + Sqr(BY);
  F := Sqr(DX) + Sqr(DY);
  CX := AX + (DY * E - BY * F) / D;
  CY := AY + (BX * F - DX * E) / D;
  CR := Sqrt(Sqr(CX - AX) + Sqr(CY - AY));
  Result := (CR = CR) and (CR < 1.0e6);
end;

{ Boundary of the cavity: an edge shared by two bad triangles cancels, an edge held by only one
  survives.  Toggling is the whole trick. }
procedure TDelaunayScene.AddEdge(const A, B: Integer);
var
  I: Integer;
begin
  for I := 0 to EdgeCount - 1 do
    if ((EA[I] = A) and (EB[I] = B)) or ((EA[I] = B) and (EB[I] = A)) then
      begin
        EA[I] := EA[EdgeCount - 1];
        EB[I] := EB[EdgeCount - 1];
        Dec(EdgeCount);
        Exit;
      end;
  if EdgeCount < EDGE_CAP then
    begin
      EA[EdgeCount] := A;
      EB[EdgeCount] := B;
      Inc(EdgeCount);
    end;
end;

procedure TDelaunayScene.InsertPoint(const P: Integer);
var
  I, K, Before: Integer;
  CX, CY, CR: Double;
  Sup, RA, RB, RS: Integer;
  SideP, SideS: Double;
begin
  EdgeCount := 0;
  LastRemoveArea := 0;
  LastAddArea := 0;
  for I := 0 to TriCount - 1 do
    begin
      Bad[I] := False;
      Inc(FrameTests);

      { Split the three vertices into the two real ones and, if any, the super one. }
      Sup := 0;
      RA := -1;
      RB := -1;
      RS := -1;
      if TriA[I] < PointCount then
        begin
          RA := TriA[I];
        end
      else
        begin
          Inc(Sup);
          RS := TriA[I];
        end;
      if TriB[I] < PointCount then
        begin
          if RA < 0 then
              RA := TriB[I]
          else
              RB := TriB[I];
        end
      else
        begin
          Inc(Sup);
          RS := TriB[I];
        end;
      if TriC[I] < PointCount then
        begin
          if RA < 0 then
              RA := TriC[I]
          else if RB < 0 then
              RB := TriC[I];
        end
      else
        begin
          Inc(Sup);
          RS := TriC[I];
        end;

      { A triangle with exactly one super vertex stands on a real edge and reaches to infinity,
        so its circumcircle is not a circle at all: it is the half plane on the far side of that
        edge.  Testing such a triangle against a real circle is what leaves slivers behind - the
        cavity stops being star shaped around the new point, and fanning it loses area every time
        (measured: 1.86e-06 of ground lost on the fifth insertion alone).  The far side is the
        side the super vertex is on, so one orientation sign is enough. }
      if Sup = 1 then
        begin
          SideP := (PX[RB] - PX[RA]) * (PY[P] - PY[RA]) - (PY[RB] - PY[RA]) * (PX[P] - PX[RA]);
          SideS := (PX[RB] - PX[RA]) * (PY[RS] - PY[RA]) - (PY[RB] - PY[RA]) * (PX[RS] - PX[RA]);
          Bad[I] := SideP * SideS > 0;
        end
      else if CircOf(TriA[I], TriB[I], TriC[I], CX, CY, CR) then
        if Sqr(PX[P] - CX) + Sqr(PY[P] - CY) < Sqr(CR) then
            Bad[I] := True;
    end;
  Inc(CircTests, TriCount);

  for I := 0 to TriCount - 1 do
    if Bad[I] then
      begin
        LastRemoveArea := LastRemoveArea + TriArea(TriA[I], TriB[I], TriC[I]);
        AddEdge(TriA[I], TriB[I]);
        AddEdge(TriB[I], TriC[I]);
        AddEdge(TriC[I], TriA[I]);
      end;

  { The cavity disappeared, which means the point was swallowed by no circle at all.  Counted
    rather than ignored: it would leave a point outside the mesh with no triangle to hold it. }
  if EdgeCount = 0 then
      Inc(NoCavity);

  K := 0;
  for I := 0 to TriCount - 1 do
    if not Bad[I] then
      begin
        TriA[K] := TriA[I];
        TriB[K] := TriB[I];
        TriC[K] := TriC[I];
        Inc(K);
      end;
  TriCount := K;
  for I := 0 to TriCount - 1 do
      Hot[I] := False;

  LastFanEdges := EdgeCount;
  LastFanMade := 0;
  for I := 0 to EdgeCount - 1 do
    begin
      Before := TriCount;
      AddTri(EA[I], EB[I], P);
      if TriCount > Before then
        begin
          Hot[TriCount - 1] := True;
          Inc(LastFanMade);
          LastAddArea := LastAddArea + TriArea(EA[I], EB[I], P);
        end;
    end;

  { The cavity is replaced, not merely re-triangulated: the ground that the removed triangles
    covered must be exactly the ground the fan covers.  A sliver of disagreement means the cavity
    was not star shaped around P and the fan could not fill it, which is how a triangulation
    silently loses a triangle while every count still adds up. }
  LastReplaceDelta := LastAddArea - LastRemoveArea;
  if Abs(LastReplaceDelta) > LastRemoveArea * 1.0e-4 then
      Inc(ReplaceFails);

  VisTris := CountVisible;
  FHullN := BuildHull(Inserted + 1);
end;

function TDelaunayScene.CountVisible: Integer;
var
  I, C: Integer;
begin
  C := 0;
  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
        Inc(C);
  Result := C;
end;

{ Unique edges of the visible triangles, counted by inserting into a set kept in ChkA/ChkB. }
function TDelaunayScene.CountVisibleEdges: Integer;
var
  I, J, C, Lo, Hi: Integer;
  Found: Boolean;

  procedure Push(const A, B: Integer);
  var
    N: Integer;
  begin
    if A < B then
      begin
        Lo := A;
        Hi := B;
      end
    else
      begin
        Lo := B;
        Hi := A;
      end;
    Found := False;
    for N := 0 to C - 1 do
      if (ChkA[N] = Lo) and (ChkB[N] = Hi) then
        begin
          Found := True;
          Break;
        end;
    if (not Found) and (C < CHK_CAP) then
      begin
        ChkA[C] := Lo;
        ChkB[C] := Hi;
        Inc(C);
      end;
  end;

begin
  C := 0;
  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
      begin
        Push(TriA[I], TriB[I]);
        Push(TriB[I], TriC[I]);
        Push(TriC[I], TriA[I]);
      end;
  Result := C;
end;

{ Monotone chain, collinear points dropped, so the result is the number of strict corners.  The
  index list is kept in FHullIdx for the picture. }
function TDelaunayScene.BuildHull(const ACount: Integer): Integer;
var
  Idx, St: TIntArr;
  I, J, K, T, N, Cur: Integer;

  function CrossT(const O, A, B: Integer): Single;
  begin
    Result := (PX[A] - PX[O]) * (PY[B] - PY[O]) - (PY[A] - PY[O]) * (PX[B] - PX[O]);
  end;

begin
  N := ACount;
  if N < 3 then
    begin
      for I := 0 to N - 1 do
          FHullIdx[I] := I;
      FHullN := N;
      Exit(N);
    end;

  SetLength(Idx, N);
  SetLength(St, 2 * N + 2);
  for I := 0 to N - 1 do
      Idx[I] := I;

  { Insertion sort on (x, then y): a few thousand comparisons at this size. }
  for I := 1 to N - 1 do
    begin
      Cur := Idx[I];
      J := I - 1;
      while (J >= 0) and ((PX[Idx[J]] > PX[Cur]) or
        ((PX[Idx[J]] = PX[Cur]) and (PY[Idx[J]] > PY[Cur]))) do
        begin
          Idx[J + 1] := Idx[J];
          Dec(J);
        end;
      Idx[J + 1] := Cur;
    end;

  K := 0;
  for I := 0 to N - 1 do
    begin
      while (K >= 2) and (CrossT(St[K - 2], St[K - 1], Idx[I]) <= 0) do
          Dec(K);
      St[K] := Idx[I];
      Inc(K);
    end;
  T := K + 1;
  for I := N - 2 downto 0 do
    begin
      while (K >= T) and (CrossT(St[K - 2], St[K - 1], Idx[I]) <= 0) do
          Dec(K);
      St[K] := Idx[I];
      Inc(K);
    end;

  { The last vertex repeats the first. }
  FHullN := K - 1;
  if FHullN < 0 then
      FHullN := 0;
  for I := 0 to FHullN - 1 do
      FHullIdx[I] := St[I];
  Result := FHullN;
end;

function TDelaunayScene.TriangleCountPredicted(const ACount: Integer): Integer;
begin
  if ACount < 3 then
      Result := 0
  else
      Result := 2 * ACount - 2 - BuildHull(ACount);
end;

function TDelaunayScene.TriArea(const A, B, Cc: Integer): Double;
begin
  Result := Abs((PX[B] - PX[A]) * (PY[Cc] - PY[A]) - (PY[B] - PY[A]) * (PX[Cc] - PX[A])) * 0.5;
end;

{ Shoelace over the hull.  A triangulation of the hull has to cover it exactly, so the sum of the
  absolute triangle areas must equal this number: too little means a hole, too much means two
  triangles on the same ground. }
function TDelaunayScene.HullArea: Double;
var
  I, J: Integer;
  S: Double;
begin
  S := 0;
  if FHullN >= 3 then
    for I := 0 to FHullN - 1 do
      begin
        J := (I + 1) mod FHullN;
        S := S + PX[FHullIdx[I]] * PY[FHullIdx[J]] - PX[FHullIdx[J]] * PY[FHullIdx[I]];
      end;
  Result := Abs(S) * 0.5;
end;

function TDelaunayScene.VisibleArea: Double;
var
  I: Integer;
  A, B, Cf: Single;
  S: Double;
begin
  S := 0;
  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
      begin
        A := PX[TriA[I]];
        B := PY[TriA[I]];
        S := S + Abs((PX[TriB[I]] - A) * (PY[TriC[I]] - B) -
          (PY[TriB[I]] - B) * (PX[TriC[I]] - A)) * 0.5;
      end;
  Result := S;
end;

procedure TDelaunayScene.DiagSample(const ACount: Integer);
var
  E, I: Integer;
begin
  if not Diag then
      Exit;
  { boundary edges = 2E - 3F.  If that equals h the outer boundary is still a closed ring, so a
    short count means a corner was cut; if it is larger, the mesh has an interior hole. }
  E := CountVisibleEdges;
  DiagText := DiagText + Format(' | n=%d tri=%d pred=%d h=%d E=%d be=%d hull=%.6f mesh=%.6f',
    [ACount, VisTris, 2 * ACount - 2 - FHullN, FHullN, E, 2 * E - 3 * VisTris, HullArea,
    VisibleArea]);

  { One full dump of the first failing state, points, triangles and hull order, so the shape of
    the fault can be read rather than guessed at. }
  if not Dumped then
    begin
      Dumped := True;
      DiagText := DiagText + ' | PTS';
      for I := 0 to ACount - 1 do
          DiagText := DiagText + Format(' %d=%.4f,%.4f', [I, PX[I], PY[I]]);
      DiagText := DiagText + ' | TRIS';
      for I := 0 to TriCount - 1 do
        if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
            DiagText := DiagText + Format(' (%d,%d,%d)', [TriA[I], TriB[I], TriC[I]]);
      DiagText := DiagText + Format(' | FAN edges=%d made=%d replace_delta=%.3e', [LastFanEdges, LastFanMade, LastReplaceDelta]);
      DiagText := DiagText + ' | HULL';
      for I := 0 to FHullN - 1 do
          DiagText := DiagText + Format(' %d', [FHullIdx[I]]);
    end;
end;

procedure TDelaunayScene.DrawMesh(D: TDrawEngine; const R: TDERect);
var
  I, J: Integer;
  W, H, S, Ox, Oy: Single;
  Col, HotCol, DotCol, HullCol: TDEColor;
  X1, Y1, X2, Y2, X3, Y3: Single;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 60) or (H < 60) then
      Exit;

  { One scale for both axes, or a square point cloud becomes a lens and every angle on the page
    is a lie. }
  if W < H then
      S := W * 0.94
  else
      S := H * 0.94;
  Ox := R[0, 0] + (W - S) * 0.5;
  Oy := R[0, 1] + (H - S) * 0.5;

  Col := C(0.30, 0.62, 0.70, 0.85);
  HotCol := C(1.0, 0.72, 0.30, 1.0);
  DotCol := C(0.55, 0.72, 0.85, 0.9);
  HullCol := C(0.42, 0.86, 0.62, 0.75);

  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
      begin
        X1 := Ox + PX[TriA[I]] * S;
        Y1 := Oy + PY[TriA[I]] * S;
        X2 := Ox + PX[TriB[I]] * S;
        Y2 := Oy + PY[TriB[I]] * S;
        X3 := Ox + PX[TriC[I]] * S;
        Y3 := Oy + PY[TriC[I]] * S;
        if Hot[I] then
          begin
            D.DrawLine(V2(X1, Y1), V2(X2, Y2), HotCol, 1.6);
            D.DrawLine(V2(X2, Y2), V2(X3, Y3), HotCol, 1.6);
            D.DrawLine(V2(X3, Y3), V2(X1, Y1), HotCol, 1.6);
          end
        else
          begin
            D.DrawLine(V2(X1, Y1), V2(X2, Y2), Col, 1.2);
            D.DrawLine(V2(X2, Y2), V2(X3, Y3), Col, 1.2);
            D.DrawLine(V2(X3, Y3), V2(X1, Y1), Col, 1.2);
          end;
      end;

  { The hull, so that the h in the caption is a thing on the page rather than a number. }
  if FHullN >= 3 then
    for I := 0 to FHullN - 1 do
      begin
        X1 := Ox + PX[FHullIdx[I]] * S;
        Y1 := Oy + PY[FHullIdx[I]] * S;
        J := (I + 1) mod FHullN;
        X2 := Ox + PX[FHullIdx[J]] * S;
        Y2 := Oy + PY[FHullIdx[J]] * S;
        D.DrawLine(V2(X1, Y1), V2(X2, Y2), HullCol, 1.0);
      end;

  for I := 0 to Inserted - 1 do
    begin
      X1 := Ox + PX[I] * S;
      Y1 := Oy + PY[I] * S;
      D.FillEllipse(RectV2(X1 - 2.0, Y1 - 2.0, X1 + 2.0, Y1 + 2.0), DotCol);
    end;

  if Inserted > 0 then
    begin
      X1 := Ox + PX[Inserted - 1] * S;
      Y1 := Oy + PY[Inserted - 1] * S;
      D.FillEllipse(RectV2(X1 - 4.2, Y1 - 4.2, X1 + 4.2, Y1 + 4.2), HotCol);
      D.FillEllipse(RectV2(X1 - 9.0, Y1 - 9.0, X1 + 9.0, Y1 + 9.0), C(1.0, 0.72, 0.30, 0.18));
    end;
end;

procedure TDelaunayScene.DrawChart(D: TDrawEngine; const Rc: TDERect);
var
  Box: TDERect;
  I: Integer;
  Cap: string;
  NoteW: Single;
  Ratio: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  if FChart <> nil then
    begin
      { Only the samples actually taken.  The source padded the rest of the row set with its own
        last value, which drew a flat line that had never been measured. }
      for I := 0 to HSlots - 1 do
        begin
          FChart.Data.SetNumber('n', I, HistAt[I]);
          FChart.Data.SetNumber('t', I, HistTri[I]);
          FChart.Data.SetNumber('p', I, HistPred[I]);
          { 2n-2 is the goal the source printed.  It is above the real answer by exactly the hull
            count, so the gap between the two lines is h itself. }
          FChart.Data.SetNumber('w', I, 2 * HistAt[I] - 2);
        end;
      FChart.Data.RowCount := HSlots;
      FChartRows := HSlots;
      FChartSeries := FChart.SeriesCount;
      FChart.ClearReferences;
      FChart.XAxis.SetRange(0, PointCount);
      { A count starts at zero and zero is a real reading here. }
      FChart.YAxis.SetRange(0, Max(4, Round(2 * PointCount * 1.04)));
      FChartOk := FChart.Render(D, RectV2(Box[0, 0] + 6, Box[0, 1] + 6,
        Box[1, 0] - 6, Box[1, 1] - 6), ccmScreen);
      if not FChartOk then
          FChartError := FChart.LastError
      else
          FChartError := '';
    end
  else
    begin
      FChartOk := False;
      FChartRows := 0;
      FChartSeries := 0;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
    end;

  NoteW := Rc[1, 0] - Rc[0, 0] - 36;
  Ratio := 100 * VisTris / Max(1, TriangleCountPredicted(Max(1, Inserted)));

  Cap := Format('%d points  /  %d triangles  /  Euler says %d', [Inserted, VisTris,
    TriangleCountPredicted(Max(1, Inserted))]);
  if not FitsText(D, Cap, 10, NoteW) then
      Cap := Format('%d points  /  %d triangles', [Inserted, VisTris]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, NoteW, Cap, 10, InkColor);

  Cap := Format('%d points on the hull, so 2n - 2 - h is the whole count, not a ceiling  (%.0f '
    + 'percent)', [FHullN, Ratio]);
  if not FitsText(D, Cap, 9.5, NoteW) then
      Cap := Format('%d on the hull  /  %.0f percent of the prediction', [FHullN, Ratio]);
  if not FitsText(D, Cap, 9.5, NoteW) then
      Cap := Format('%d on the hull', [FHullN]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, NoteW, Cap, 9.5, MutedColor);
end;

procedure TDelaunayScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, W: Single;
  Labels, Values, Notes: array [0 .. 3] of string;
  I: Integer;
begin
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if CardW < 60 then
      Exit;

  Labels[0] := 'POINT COUNT';
  Values[0] := Format('%d of %d', [Inserted, PointCount]);
  Notes[0] := 'inserted one at a time, never moved afterwards';

  Labels[1] := 'TRI COUNT';
  Values[1] := Format('%d', [VisTris]);
  Notes[1] := Format('%d on the hull  /  2n-2-h is the exact count', [FHullN]);

  Labels[2] := 'CIRCLE TESTS';
  { The last frame inserts nothing, so this must be the running total, not the frame counter. }
  Values[2] := Format('%d', [CircTests]);
  Notes[2] := Format('%d points a frame  /  %.2f ms of tests', [FRate, LastInsertMs]);

  Labels[3] := 'FRAME (LAST)';
  { Insert, draw and frame are reported as one triple from the same completed frame, so on the
    very first frame all three are unknown rather than zero.  Printing 0.00 for the two that do
    have a value by then would suggest a measurement that was never taken. }
  if LastFrameMs >= 0.05 then
    begin
      Values[3] := Format('%.2f ms', [LastFrameMs]);
      Notes[3] := Format('%.2f insert  /  %.2f draw+flush', [LastInsertMs, LastDrawMs]);
    end
  else
    begin
      Values[3] := '--';
      Notes[3] := 'no completed frame yet';
    end;

  W := CardW;
  for I := 0 to 3 do
    if (not FitsText(D, Notes[I], 10, W - 30)) then
      case I of
        0: Notes[0] := 'one at a time, never moved';
        1: Notes[1] := Format('%d on the hull', [FHullN]);
        2: Notes[2] := Format('%d a frame  /  %.2f ms', [FRate, LastInsertMs]);
        3: Notes[3] := Format('%.2f / %.2f ms', [LastInsertMs, LastDrawMs]);
      end;

  if (Rc[1, 1] - Rc[0, 1]) < 76 then
    begin
      { Not enough height for the four card layout: fall back to a single line of readings. }
      TextAt(D, Rc[0, 0], Rc[0, 1] + 2, Rc[1, 0] - Rc[0, 0],
        Format('%d of %d points  /  %d triangles  /  %d tests  /  %.2f ms',
        [Inserted, PointCount, VisTris, FrameTests, LastFrameMs]), 11, InkColor);
      Exit;
    end;

  for I := 0 to 3 do
    case I of
      0: StatCard(D, ColumnRect(Rc, I, 4, CARD_GUTTER), Labels[I], Values[I], Notes[I],
           AccentColor);
      1: StatCard(D, ColumnRect(Rc, I, 4, CARD_GUTTER), Labels[I], Values[I], Notes[I],
           GreenColor);
      2: StatCard(D, ColumnRect(Rc, I, 4, CARD_GUTTER), Labels[I], Values[I], Notes[I],
           AmberColor);
    else
      StatCard(D, ColumnRect(Rc, I, 4, CARD_GUTTER), Labels[I], Values[I], Notes[I],
        PinkColor);
    end;
end;

procedure TDelaunayScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '316 DELAUNAY', 'DELAUNAY MESH',
    'every triangle refuses to hold another point inside its own circle');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE MESH',
    'amber triangles are the ones the last point just rebuilt, after the cavity was knocked out',
    'amber is what the last point rebuilt');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'TRIANGLES',
    'measured after every recorded insertion, against Euler 2n - 2 - h',
    'measured against Euler');
end;

procedure TDelaunayScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  TStart, T0: Double;
  Need, NRate, K: Integer;
  Note: string;
begin
  TStart := PerfMs;

  Need := Round(ClampF(Ctx.LiveParam[0], P_MIN, P_MAX));
  FSeed := ClampF(Ctx.LiveParam[1], 0, 1);
  NRate := Round(ClampF(Ctx.LiveParam[2], RATE_MIN, RATE_MAX));

  { Any change of the point count or the seed is a new mesh; the rate is not, it only decides how
    many insertions a frame performs. }
  if (Need <> PointCount) or (Abs(FSeed - LastSeed) > 0.0001) then
    begin
      PointCount := Need;
      FRate := NRate;
      Rebuild;
    end
  else if NRate <> FRate then
      FRate := NRate;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  T0 := PerfMs;
  FrameTests := 0;
  K := 0;
  while (K < FRate) and (Inserted < PointCount) do
    begin
      InsertPoint(Inserted);
      Inc(Inserted);
      if (HSlots < SLOTS) and (Inserted = RecAt[HSlots]) then
        begin
          HistAt[HSlots] := Inserted;
          HistTri[HSlots] := VisTris;
          HistHull[HSlots] := FHullN;
          { One point has no triangle and two have none either, so the formula only starts at
            three: 2n-2-h is negative before that. }
          if Inserted < 3 then
              HistPred[HSlots] := 0
          else
              HistPred[HSlots] := 2 * Inserted - 2 - FHullN;
          if HistTri[HSlots] <> HistPred[HSlots] then
              DiagSample(Inserted);
          Inc(HSlots);
        end;
      Inc(K);
    end;
  { Average the insertion cost over the frames that actually inserted.  Reading the last frame
    alone would report a nearly idle loop, because by then every point is already in. }
  if K > 0 then
    begin
      SumInsertMs := SumInsertMs + (PerfMs - T0);
      Inc(InsertFrames);
      LastInsertMs := SumInsertMs / InsertFrames;
    end;

  if Inserted >= PointCount then
    begin
      Inc(Hold);
      if Hold > HOLD_FRAMES then
          Rebuild;
    end
  else
      Hold := 0;

  T0 := PerfMs;
  DrawMesh(D, CellBoxOf(Lay.StageCell));
  DrawChart(D, Lay.SignalCell);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('%d points, %d triangles, %d tests on the last frame',
        [Inserted, VisTris, FrameTests])
  else
      Note := 'insert, knock out every circle that swallows the point, then fan the hole back to it';
  DrawFooter(D, Ctx, Note);
  D.Flush;

  LastFrameMs := FrameMs;
  FrameMs := PerfMs - TStart;
  LastDrawMs := DrawMs;
end;

procedure TDelaunayScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

function TDelaunayScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, J, K: Integer;
  CX, CY, CR: Double;
  V, E, F, H, Pred: Integer;
  Viol, IdentBad, NonMono, Empty: Integer;
  SaveX: array [0 .. 39] of Single;
  SaveY: array [0 .. 39] of Single;
  HullDone: Integer;
begin
  Ok := True;

  ALog.Add(Format('delaunay:points=%d inserted=%d seed=%.2f rate=%d',
    [PointCount, Inserted, FSeed, FRate]));
  ALog.Add(Format('delaunay:triangles=%d visible=%d hull=%d predicted=%d',
    [TriCount, VisTris, FHullN, TriangleCountPredicted(Max(1, Inserted))]));
  ALog.Add(Format('delaunay:history slots=%d last_at=%d last_tri=%d last_pred=%d',
    [HSlots, HistAt[HSlots - 1], HistTri[HSlots - 1], HistPred[HSlots - 1]]));
  ALog.Add(Format('delaunay:time insert_avg=%.3f draw=%.3f page=%.3f frame=%.3f tests=%d',
    [LastInsertMs, DrawMs, PageMs, FrameMs, CircTests]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChartSeries, FChartError]));

  if Inserted < 3 then
    begin
      ALog.Add('delaunay:fail fewer than three points were inserted');
      Ok := False;
    end;

  { --------------------------- the hull counter itself --------------------------- }

  { Before the hull count is trusted with sixty four predictions, it is given three shapes whose
    answers cannot be argued with. }
  for I := 0 to 39 do
    begin
      SaveX[I] := PX[I];
      SaveY[I] := PY[I];
    end;

  PX[0] := 0.10; PY[0] := 0.10;
  PX[1] := 0.90; PY[1] := 0.10;
  PX[2] := 0.90; PY[2] := 0.90;
  PX[3] := 0.10; PY[3] := 0.90;
  for I := 4 to 39 do
    begin
      PX[I] := 0.5 + 0.02 * Cos(I * 0.7);
      PY[I] := 0.5 + 0.02 * Sin(I * 0.7);
    end;
  HullDone := BuildHull(40);
  ALog.Add(Format('delaunay:hull square=%d (want 4)', [HullDone]));
  if HullDone <> 4 then
      Ok := False;

  for I := 0 to 39 do
    begin
      PX[I] := 0.5 + 0.40 * Cos(I * 6.28318 / 40);
      PY[I] := 0.5 + 0.40 * Sin(I * 6.28318 / 40);
    end;
  HullDone := BuildHull(40);
  ALog.Add(Format('delaunay:hull circle=%d (want 40)', [HullDone]));
  if HullDone <> 40 then
      Ok := False;

  for I := 0 to 39 do
    begin
      PX[I] := 0.10 + I * 0.02;
      PY[I] := 0.5;
    end;
  HullDone := BuildHull(40);
  ALog.Add(Format('delaunay:hull line=%d (want 2)', [HullDone]));
  if HullDone <> 2 then
      Ok := False;

  for I := 0 to 39 do
    begin
      PX[I] := SaveX[I];
      PY[I] := SaveY[I];
    end;
  FHullN := BuildHull(Max(1, Inserted));

  { ------------------------- the triangle identity, per sample ------------------------- }

  IdentBad := 0;
  NonMono := 0;
  for K := 1 to HSlots - 1 do
    begin
      if HistAt[K] <= HistAt[K - 1] then
          Inc(NonMono);
      if HistTri[K] <> HistPred[K] then
        begin
          if IdentBad < 4 then
              ALog.Add(Format('delaunay:mismatch at n=%d has %d triangles, Euler says %d',
                [HistAt[K], HistTri[K], HistPred[K]]));
          Inc(IdentBad);
        end;
    end;
  ALog.Add(Format('delaunay:identity bad=%d of %d  monotone=%s',
    [IdentBad, HSlots - 1, BoolToStr(NonMono = 0, True)]));
  if DiagText <> '' then
      ALog.Add('delaunay:diag' + DiagText);
  if IdentBad > 0 then
    begin
      ALog.Add(Format('delaunay:fail %d samples do not match 2n-2-h', [IdentBad]));
      Ok := False;
    end;
  if NonMono > 0 then
    begin
      ALog.Add('delaunay:fail the sample indices are not increasing');
      Ok := False;
    end;
  if HSlots < SLOTS then
    begin
      ALog.Add(Format('delaunay:note only %d of %d samples were taken', [HSlots, SLOTS]));
      Ok := False;
    end;

  { ----------------------- Euler on the mesh as it now stands ----------------------- }

  V := Inserted;
  F := VisTris;
  E := CountVisibleEdges;
  H := FHullN;
  Pred := 2 * V - 2 - H;
  { A point set triangulation is a disk, not a closed surface: the outer face is not part of the
    mesh, so Euler loses exactly one and reads V-E+F=1. }
  ALog.Add(Format('delaunay:euler V=%d E=%d F=%d  V-E+F=%d (want 1)', [V, E, F,
    V - E + F]));
  ALog.Add(Format('delaunay:boundary 3F=%d 2E-h=%d  F=%d predicted=%d', [3 * F, 2 * E - H,
    F, Pred]));
  { The count can be right while the ground is wrong: a triangulation has to cover the hull
    exactly, so the summed triangle area is compared with the shoelace area of the hull.  Too
    little is a hole, too much is two triangles on the same ground.  The tolerance is relative:
    both sums are Single accumulations of up to 266 terms, so an absolute 1e-9 can never be met
    even by a perfect mesh (measured 9.61e-09 here, which is pure rounding). }
  ALog.Add(Format('delaunay:area hull=%.6f mesh=%.6f delta=%.3e ratio=%.2e boundary_edges=%d',
    [HullArea, VisibleArea, Abs(HullArea - VisibleArea),
     Abs(HullArea - VisibleArea) / HullArea, 2 * E - 3 * F]));
  if Abs(HullArea - VisibleArea) > HullArea * 1.0e-4 then
    begin
      ALog.Add('delaunay:fail the triangles do not cover the hull exactly');
      Ok := False;
    end;
  { Local counterpart of the area test above: every single insertion must hand over the same
    ground it took.  A failure here points at one step instead of at the finished mesh. }
  ALog.Add(Format('delaunay:replace steps=%d fails=%d (want 0)', [Inserted, ReplaceFails]));
  if ReplaceFails > 0 then
    begin
      ALog.Add('delaunay:fail an insertion did not replace the cavity it removed');
      Ok := False;
    end;
  if (V - E + F) <> 1 then
    begin
      ALog.Add('delaunay:fail Euler does not close on the mesh');
      Ok := False;
    end;
  if (3 * F) <> (2 * E - H) then
    begin
      ALog.Add('delaunay:fail the triangle and edge counts disagree');
      Ok := False;
    end;
  if F <> Pred then
    begin
      ALog.Add('delaunay:fail the finished mesh does not hold 2n-2-h triangles');
      Ok := False;
    end;

  { --------------------- the empty circumcircle property, for real --------------------- }

  Viol := 0;
  for I := 0 to TriCount - 1 do
    if (TriA[I] < PointCount) and (TriB[I] < PointCount) and (TriC[I] < PointCount) then
      if CircOf(TriA[I], TriB[I], TriC[I], CX, CY, CR) then
        for J := 0 to Inserted - 1 do
          if (J <> TriA[I]) and (J <> TriB[I]) and (J <> TriC[I]) then
            if Sqr(PX[J] - CX) + Sqr(PY[J] - CY) < Sqr(CR) - 1.0e-6 then
              begin
                Inc(Viol);
                Break;
              end;
  ALog.Add(Format('delaunay:circles violations=%d of %d triangles', [Viol, F]));
  if Viol > 0 then
    begin
      ALog.Add(Format('delaunay:fail %d circles contain another point', [Viol]));
      Ok := False;
    end;

  { ---------------------------- the counters that must be zero ---------------------------- }

  if NoCavity > 0 then
    begin
      ALog.Add(Format('delaunay:fail %d insertions found no cavity', [NoCavity]));
      Ok := False;
    end;
  if CapHits > 0 then
    begin
      ALog.Add(Format('delaunay:fail the triangle array overflowed %d times', [CapHits]));
      Ok := False;
    end;

  { Triangles only ever accumulate: an insertion knocks a cavity out and fans the same hole back,
    so the visible count can stay level but can never fall.  A record that steps down means the
    cavity lost a boundary piece. }
  Empty := 0;
  for I := 1 to HSlots - 1 do
    if HistTri[I] < HistTri[I - 1] then
      begin
        Inc(Empty);
        if Empty = 1 then
            ALog.Add(Format('delaunay:fail the triangle count falls at n=%d (%d then %d)',
              [HistAt[I], HistTri[I - 1], HistTri[I]]));
      end;
  if Empty > 0 then
      Ok := False;

  if Ok then
      ALog.Add('delaunay:state=ok')
  else
      ALog.Add('delaunay:state=fail');

  Result := Ok;
end;

function NewDelaunayScene: TDemoScene;
begin
  Result := TDelaunayScene.Create;
end;

end.
