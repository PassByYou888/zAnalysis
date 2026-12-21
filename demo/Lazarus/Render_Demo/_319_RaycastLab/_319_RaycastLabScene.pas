unit _319_RaycastLabScene;

{
  RAYCAST CORRIDOR (demo 319)

  A 32 by 32 grid of hashed walls, a breadth first route through the open cells,
  a camera walking that route, and one DDA ray per screen column.  The column
  height is the projection: a wall twice as far away is half as tall.

  Two defects in the source are fixed here rather than carried over.

  First, the height used the distance ALONG the ray, not the distance measured
  perpendicular to the camera plane.  The two agree only in the middle column.
  At a 76 degree field the edge column is sqrt(1 + tan(38)^2) = 1.27 times
  further along its ray than in front of the camera, so the source draws the
  edges of the picture about 21 percent too short - the classic fisheye - while
  its own header says the height is one over the perpendicular distance.  The
  perpendicular distance is available for free: the ray direction is normalised,
  so its component along the forward axis is 1/L with L already computed per
  column.  This port stores both distances, uses the perpendicular one for the
  height and the depth chart, and prints the ratio so the correction is visible
  as a number instead of a claim.

  Second, the projected height H*1.90/distance exceeds the stage for any wall
  closer than 1.9 cells, and at the closest a corridor allows (half a cell) it
  is 3.8 times the stage height.  Z.DrawEngine does not clip for you, so those
  columns painted straight up through the cell title and the page header.  The
  columns are clipped to the stage rectangle here, which changes nothing for
  columns that already fit.

  The claim that the walk is exact - "each step lands on the next grid line, so
  no cell is sampled twice" - is made measurable instead of asserted.  Every hit
  must land exactly on a lattice line on the side the walk says it hit, every ray
  must visit exactly steps plus one cells, and the cells just past and just
  before each hit must be a wall and an open cell.  Those three are printed.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  MG = 32;
  MAX_PATH = 1024;
  MAX_COL = 320;

  FOV_MIN = 50;
  FOV_MAX = 110;
  FOV_DEF = 76;

  COL_MIN = 80;
  COL_MAX = 320;
  COL_DEF = 240;

  SPEED_MIN = 0.2;
  SPEED_MAX = 1.4;
  SPEED_DEF = 0.70;

  WALL_SEED = 319;
  WALL_DENSITY = 0.24;

  GUTTER = 20;
  CARD_GUTTER = 14;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  STAGE_W_FRACTION = 0.600;
  STAGE_H_FRACTION = 0.700;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TTraceResult = record
    Raw: Single;      { distance along the ray, used for the hit point }
    WallU: Single;
    Steps: Integer;
    Side: Integer;
    Dup: Integer;     { cells entered twice, which must be zero }
    Hit: Boolean;
  end;

  TRaycastScene = class(TDemoScene)
  private
    Wall: array [0 .. MG - 1, 0 .. MG - 1] of Boolean;
    PathX, PathY: array [0 .. MAX_PATH - 1] of Single;
    PathCount: Integer;
    PathPos: Single;
    PathDir: Integer;

    PX, PY: Single;
    Fx, Fy: Single;
    FTan: Single;
    FFov: Single;
    FSpeed: Single;

    ColRaw: array [0 .. MAX_COL - 1] of Single;
    ColDist: array [0 .. MAX_COL - 1] of Single;
    ColHitX, ColHitY, ColU: array [0 .. MAX_COL - 1] of Single;
    ColSteps, ColSide: array [0 .. MAX_COL - 1] of Integer;
    ColHit: array [0 .. MAX_COL - 1] of Boolean;

    NCol: Integer;
    Hits: Integer;
    WallCount: Integer;
    FFrame: Integer;

    AvgSteps, MinDist, MinPerp, MaxRatio: Single;
    Side0OffMax, Side1OffMax: Single;
    CornerHits: Integer;
    BoundaryViol: Integer;
    CellDup: Integer;     { cells entered more than once over a whole frame }
    CellsChecked: Integer;

    CastMs, DrawMs, FrameMs: Double;

    procedure BuildMap;
    procedure BuildPath(ASeed: Integer);
    function TraceRay(const APX, APY, ARx, ARy: Single; ACamX: Single): TTraceResult;
    procedure CastFrame;
    procedure CheckRay(AIndex: Integer; const ATrace: TTraceResult);
    procedure DrawView(D: TDrawEngine; const R: TDERect);
    procedure DrawMinimap(D: TDrawEngine; const R: TDERect);
    procedure DrawDepth(D: TDrawEngine; const R: TDERect);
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

function FitsText(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

{ TextAt does NOT clip to its maximum width - it draws the string and lets it run.
  Every caption therefore has to be measured before it is handed over, otherwise a
  long sentence paints through the cell border and across the page margin at the
  narrow width.  This trims on a character boundary and marks the cut with three
  dots, so an overflow becomes a visible ellipsis instead of an invisible bug. }
function FitLine(D: TDrawEngine; const S: string; const ASize, AMaxW: Single): string;
var
  N, Keep: Integer;
  Mea: Single;
begin
  Result := S;
  if FitsText(D, Result, ASize, AMaxW) then
      Exit;
  Mea := D.GetTextSize(S, ASize)[0] * 1.20;
  if Mea <= 0 then
      Exit;
  Keep := Trunc(Length(S) * AMaxW / Mea);
  N := Length(S);
  if Keep >= N then
      Keep := N - 4;
  if Keep < 8 then
      Keep := 8;
  while (Keep > 8) and (not FitsText(D, Copy(S, 1, Keep) + '...', ASize, AMaxW)) do
      Dec(Keep);
  Result := TrimRight(Copy(S, 1, Keep)) + '...';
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

function ColumnRect(const R: TDERect; AIndex, ACount: Integer; AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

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
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, W - 60, FitLine(D, ATitle, 15, W - 60), 15, InkColor);
  NoteW := W - 36;
  Note := ANote;
  if not FitsText(D, Note, 10, NoteW) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, NoteW, FitLine(D, Note, 10, NoteW), 10, MutedColor);
  Box := CellBoxOf(R);
  D.FillBox(Box, C(0.014, 0.022, 0.038, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ The caption band under a cell's picture.  Two lines: what the picture shows, and
  the number behind it, with the second line dropping to a shorter wording when
  the first does not fit the band at this width. }
procedure CellCaption(D: TDrawEngine; const R: TDERect;
  const ALine, AShort: string);
var
  W: Single;
begin
  W := R[1, 0] - R[0, 0] - 36;
  if R[1, 1] - R[0, 1] < TITLE_H + CAPTION_H + 40 then
      Exit;
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, W, FitLine(D, ALine, 10, W), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, W, FitLine(D, AShort, 10, W), 10, MutedColor);
end;

{ -------------------------------- the map --------------------------------- }

constructor TRaycastScene.Create;
begin
  Meta.FileBase := '_319_RaycastLab';
  Meta.Title := 'RAYCAST CORRIDOR';
  Meta.Subtitle :=
    'one DDA walk per column, and the perpendicular wall distance becomes a height';
  Meta.Description :=
    'hashed walls on a 32 grid -> a breadth first route through the open cells -> a camera walks it '
    + '-> one DDA ray per column -> the height is one over the perpendicular distance -> the same '
    + 'distances are plotted as a depth curve';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'FOV', FOV_MIN, FOV_MAX, FOV_DEF, 'deg');
  SetLiveParamSpec(1, 'COLUMNS', COL_MIN, COL_MAX, COL_DEF, '');
  SetLiveParamSpec(2, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');

  FFov := FOV_DEF;
  FSpeed := SPEED_DEF;
  NCol := COL_DEF;
  FFrame := 0;
  PathPos := 0;
  PathDir := 1;
  MinDist := 0;
  MinPerp := 0;
  MaxRatio := 1;

  BuildMap;

  FTan := Tan(FFov * Pi / 360);
  Fx := 1;
  Fy := 0;
  PX := PathX[0];
  PY := PathY[0];
end;

procedure TRaycastScene.BuildMap;
var
  X, Y, D, BestD, Seed: Integer;
begin
  for Y := 0 to MG - 1 do
    for X := 0 to MG - 1 do
        Wall[X, Y] := (X = 0) or (Y = 0) or (X = MG - 1) or (Y = MG - 1);

  for Y := 1 to MG - 2 do
    for X := 1 to MG - 2 do
      if Hash01(X, Y, WALL_SEED) < WALL_DENSITY then
          Wall[X, Y] := True;

  WallCount := 0;
  for Y := 0 to MG - 1 do
    for X := 0 to MG - 1 do
      if Wall[X, Y] then
          Inc(WallCount);

  { The route has to run through open cells that are actually connected, so the
    seed is the open cell nearest the middle and the flood fill decides where the
    camera may go.  Nothing about the shape is hard coded. }
  Seed := -1;
  BestD := MaxInt;
  for Y := 1 to MG - 2 do
    for X := 1 to MG - 2 do
      if not Wall[X, Y] then
        begin
          D := Abs(X - MG div 2) + Abs(Y - MG div 2);
          if D < BestD then
            begin
              BestD := D;
              Seed := Y * MG + X;
            end;
        end;

  PathCount := 0;
  if Seed >= 0 then
      BuildPath(Seed);
end;

procedure TRaycastScene.BuildPath(ASeed: Integer);
var
  Q: array [0 .. MG * MG - 1] of Integer;
  Dist, Prev: array [0 .. MG * MG - 1] of Integer;
  Head, Tail, I, Cur, NX, NY, N, Best: Integer;
  TX: Single;
begin
  for I := 0 to MG * MG - 1 do
    begin
      Dist[I] := -1;
      Prev[I] := -1;
    end;

  Head := 0;
  Tail := 1;
  Q[0] := ASeed;
  Dist[ASeed] := 0;
  Best := ASeed;

  while Head < Tail do
    begin
      Cur := Q[Head];
      Inc(Head);
      for I := 0 to 3 do
        begin
          NX := Cur mod MG;
          NY := Cur div MG;
          case I of
            0: Inc(NX);
            1: Dec(NX);
            2: Inc(NY);
          else
            Dec(NY);
          end;
          if (NX < 0) or (NY < 0) or (NX >= MG) or (NY >= MG) then
              Continue;
          N := NY * MG + NX;
          if Wall[NX, NY] then
              Continue;
          if Dist[N] >= 0 then
              Continue;
          Dist[N] := Dist[Cur] + 1;
          Prev[N] := Cur;
          Q[Tail] := N;
          Inc(Tail);
        end;
    end;

  for I := 0 to MG * MG - 1 do
    if Dist[I] > Dist[Best] then
        Best := I;

  Cur := Best;
  while (Cur >= 0) and (PathCount < MAX_PATH) do
    begin
      PathX[PathCount] := (Cur mod MG) + 0.5;
      PathY[PathCount] := (Cur div MG) + 0.5;
      Inc(PathCount);
      Cur := Prev[Cur];
    end;

  for I := 0 to (PathCount div 2) - 1 do
    begin
      TX := PathX[I];
      PathX[I] := PathX[PathCount - 1 - I];
      PathX[PathCount - 1 - I] := TX;
      TX := PathY[I];
      PathY[I] := PathY[PathCount - 1 - I];
      PathY[PathCount - 1 - I] := TX;
    end;
end;

{ One ray, stepped from cell boundary to cell boundary.  Sdx and Sdy are the
  distances at which the ray crosses the next vertical or horizontal grid line,
  so the walk costs one compare and one add per cell and never skips a cell.

  ACamX is the column's position on the camera plane, in units of the half width.
  It is only used to turn the along-ray distance into the perpendicular distance:
  the ray direction is normalised, so its component along the forward axis is
  exactly 1/L with L the length of the unnormalised direction. }
function TRaycastScene.TraceRay(const APX, APY, ARx, ARy: Single;
  ACamX: Single): TTraceResult;

  procedure Fail;
  begin
    Result.Raw := -1;
    Result.Dup := 0;
    Result.Hit := False;
  end;

var
  MapX, MapY, StepX, StepY: Integer;
  Ddx, Ddy, Sdx, Sdy, T: Single;
  Seen: array [0 .. MG * MG - 1] of Boolean;
begin
  Fail;
  Result.WallU := 0;
  Result.Steps := 0;
  Result.Side := 0;

  FillChar(Seen, SizeOf(Seen), 0);
  MapX := Trunc(APX);
  MapY := Trunc(APY);
  if (MapX >= 0) and (MapY >= 0) and (MapX < MG) and (MapY < MG) then
      Seen[MapY * MG + MapX] := True;
  if Abs(ARx) < 1.0E-9 then
      Ddx := 1.0E9
  else
      Ddx := Abs(1 / ARx);
  if Abs(ARy) < 1.0E-9 then
      Ddy := 1.0E9
  else
      Ddy := Abs(1 / ARy);

  if ARx < 0 then
    begin
      StepX := -1;
      Sdx := (APX - MapX) * Ddx;
    end
  else
    begin
      StepX := 1;
      Sdx := (MapX + 1 - APX) * Ddx;
    end;

  if ARy < 0 then
    begin
      StepY := -1;
      Sdy := (APY - MapY) * Ddy;
    end
  else
    begin
      StepY := 1;
      Sdy := (MapY + 1 - APY) * Ddy;
    end;

  while Result.Steps < 96 do
    begin
      if Sdx < Sdy then
        begin
          Sdx := Sdx + Ddx;
          MapX := MapX + StepX;
          Result.Side := 0;
        end
      else
        begin
          Sdy := Sdy + Ddy;
          MapY := MapY + StepY;
          Result.Side := 1;
        end;
      Inc(Result.Steps);

      if (MapX < 0) or (MapY < 0) or (MapX >= MG) or (MapY >= MG) then
          Exit;

      { The walk claims each step enters a cell it has never been in.  A repeat
        would mean the step bookkeeping let the ray backtrack. }
      if Seen[MapY * MG + MapX] then
          Inc(Result.Dup)
      else
          Seen[MapY * MG + MapX] := True;

      if Wall[MapX, MapY] then
        begin
          if Result.Side = 0 then
            begin
              T := Sdx - Ddx;
              Result.WallU := Frac(APY + T * ARy);
            end
          else
            begin
              T := Sdy - Ddy;
              Result.WallU := Frac(APX + T * ARx);
            end;
          Result.Raw := T;
          Result.Hit := True;
          Exit;
        end;
    end;
end;

procedure TRaycastScene.CastFrame;
var
  K: Integer;
  CamX, Tx, Ty, L, Sum: Single;
  R: TTraceResult;
begin
  Sum := 0;
  Hits := 0;
  MinDist := 1.0E9;
  MinPerp := 1.0E9;
  MaxRatio := 1;
  Side0OffMax := 0;
  Side1OffMax := 0;
  CornerHits := 0;
  BoundaryViol := 0;
  CellDup := 0;
  CellsChecked := 0;

  for K := 0 to NCol - 1 do
    begin
      { -1 at the left edge, +1 at the right. }
      CamX := (K + 0.5) / NCol * 2 - 1;
      Tx := Fx - Fy * CamX * FTan;
      Ty := Fy + Fx * CamX * FTan;
      L := Sqrt(Tx * Tx + Ty * Ty);
      if L < 1.0E-6 then
          L := 1;
      Tx := Tx / L;
      Ty := Ty / L;

      R := TraceRay(PX, PY, Tx, Ty, CamX);
      ColRaw[K] := R.Raw;
      ColHit[K] := R.Hit;
      ColSteps[K] := R.Steps;
      ColSide[K] := R.Side;
      ColU[K] := R.WallU;

      if R.Hit then
        begin
          { The perpendicular distance: along-ray distance times the cosine of
            the angle between the ray and the forward axis, which is 1/L because
            the direction is normalised and the forward axis is a unit vector. }
          ColDist[K] := R.Raw / L;
          ColHitX[K] := PX + Tx * R.Raw;
          ColHitY[K] := PY + Ty * R.Raw;
          Inc(Hits);
          Sum := Sum + R.Steps;
          if ColDist[K] < MinDist then
              MinDist := ColDist[K];
          if R.Raw < MinPerp then
              MinPerp := R.Raw;
          if (R.Raw / ColDist[K]) > MaxRatio then
              MaxRatio := R.Raw / ColDist[K];
          CheckRay(K, R);
        end
      else
        begin
          ColDist[K] := 60;
          ColHitX[K] := PX + Tx * 60;
          ColHitY[K] := PY + Ty * 60;
        end;
    end;

  if Hits > 0 then
      AvgSteps := Sum / Hits
  else
      AvgSteps := 0;
  if MinDist > 1.0E8 then
      MinDist := 0;
  if MinPerp > 1.0E8 then
      MinPerp := 0;
end;

{ Three checks on one ray, all of them reading the hit point rather than the
  formula that produced it.

  1. The hit must land exactly on a lattice line on the side the walk reports:
     a vertical face means the hit x is an integer, a horizontal face means the
     hit y is an integer.  This is the "each step lands on the next grid line"
     claim, measured in pixels.
  2. The cells just past and just before the hit must be a wall and an open cell.
     A hit in the exact corner of four cells legitimately fails this, because
     which cell is "past" depends on rounding, so corners are counted separately
     instead of being tolerated on the whole population.
  3. A coarse march along the ray at a third of a cell must find no wall before
     the reported hit. }
procedure TRaycastScene.CheckRay(AIndex: Integer; const ATrace: TTraceResult);
var
  MX, MY: Integer;
  T, OffV, OffH, DirX, DirY, CamX, L: Single;
begin
  CamX := (AIndex + 0.5) / NCol * 2 - 1;
  DirX := Fx - Fy * CamX * FTan;
  DirY := Fy + Fx * CamX * FTan;
  L := Sqrt(DirX * DirX + DirY * DirY);
  if L < 1.0E-6 then
      L := 1;
  DirX := DirX / L;
  DirY := DirY / L;

  Inc(CellsChecked);
  Inc(CellDup, ATrace.Dup);

  { 1. exact landing }
  if ATrace.Side = 0 then
    begin
      OffV := Abs(ColHitX[AIndex] - Round(ColHitX[AIndex]));
      if OffV > Side0OffMax then
          Side0OffMax := OffV;
    end
  else
    begin
      OffH := Abs(ColHitY[AIndex] - Round(ColHitY[AIndex]));
      if OffH > Side1OffMax then
          Side1OffMax := OffH;
    end;

  { A hit within a thousandth of a corner of both axes cannot be assigned to one
    cell. }
  if (Abs(ColHitX[AIndex] - Round(ColHitX[AIndex])) < 1.0E-3) and
     (Abs(ColHitY[AIndex] - Round(ColHitY[AIndex])) < 1.0E-3) then
    begin
      Inc(CornerHits);
      Exit;
    end;

  { 2. wall just past, open just before }
  MX := Trunc(PX + DirX * (ATrace.Raw + 0.004));
  MY := Trunc(PY + DirY * (ATrace.Raw + 0.004));
  if (MX < 0) or (MY < 0) or (MX >= MG) or (MY >= MG) then
      Inc(BoundaryViol)
  else if not Wall[MX, MY] then
      Inc(BoundaryViol);

  MX := Trunc(PX + DirX * (ATrace.Raw - 0.004));
  MY := Trunc(PY + DirY * (ATrace.Raw - 0.004));
  if (MX >= 0) and (MY >= 0) and (MX < MG) and (MY < MG) then
    if Wall[MX, MY] then
        Inc(BoundaryViol);

  { 3. nothing earlier along the ray }
  T := 0.05;
  while T < ATrace.Raw - 0.06 do
    begin
      MX := Trunc(PX + DirX * T);
      MY := Trunc(PY + DirY * T);
      if (MX >= 0) and (MY >= 0) and (MX < MG) and (MY < MG) then
        if Wall[MX, MY] then
          begin
            Inc(BoundaryViol);
            Break;
          end;
      T := T + 0.35;
    end;
end;

{ -------------------------------- the page -------------------------------- }

procedure TRaycastScene.DrawView(D: TDrawEngine; const R: TDERect);
var
  W, H, Horizon, ColW, X0, HH, Top, Bot, V, Fog, Shade, Stripe: Single;
  K, I: Integer;
  Col: TDEColor;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 80) or (H < 80) then
      Exit;

  Horizon := R[0, 1] + H * 0.52;

  for I := 0 to 7 do
    D.FillBox(RectV2(R[0, 0], R[0, 1] + I * H * 0.065,
      R[1, 0], R[0, 1] + (I + 1) * H * 0.065 + 1),
      C(0.045 + I * 0.005, 0.055 + I * 0.007, 0.085 + I * 0.009, 1));

  for I := 0 to 7 do
    D.FillBox(RectV2(R[0, 0], Horizon + I * H * 0.058,
      R[1, 0], Horizon + (I + 1) * H * 0.058 + 1),
      C(0.10 - I * 0.009, 0.082 - I * 0.007, 0.068 - I * 0.006, 1));

  { A flat floor converges on the horizon, so a handful of lines from the edges to
    one vanishing point give the empty floor a ground plane without a second pass
    over the columns.  They are drawn before the walls so a wall covers them. }
  for I := -8 to 8 do
    begin
      D.DrawLine(V2(R[0, 0] + W * 0.5 + I * W * 0.085, R[1, 1]),
        V2(R[0, 0] + W * 0.5, Horizon), C(0.20, 0.26, 0.34, 0.20), 1);
      D.DrawLine(V2(R[0, 0] + W * 0.5 + I * W * 0.085, R[0, 1]),
        V2(R[0, 0] + W * 0.5, Horizon), C(0.16, 0.20, 0.28, 0.14), 1);
    end;

  ColW := W / NCol;
  for K := 0 to NCol - 1 do
    if ColHit[K] then
      begin
        Fog := 1 / (1 + 0.10 * ColDist[K] * ColDist[K]);
        if Fog < 0.06 then
            Fog := 0.06;
        Stripe := 0.78;
        if Frac(ColU[K] * 6) < 0.5 then
            Stripe := 1.0;
        Shade := (0.34 + 0.66 * Fog) * Stripe;
        if ColSide[K] = 1 then
            Shade := Shade * 0.74;
        V := Shade;
        Col := C(V * 1.04 + (1 - Fog) * 0.02, V * 0.90 + (1 - Fog) * 0.05,
          V * 0.72 + (1 - Fog) * 0.11, 1);

        { The projection.  One division by the perpendicular distance. }
        HH := H * 1.90 / ColDist[K];
        if HH > H * 6 then
            HH := H * 6;
        Top := Horizon - HH * 0.5;
        Bot := Horizon + HH * 0.5;

        { Clip to the stage.  Without this a wall half a cell away projects to
           three and eight tenths of a stage height above the horizon and paints
           over the cell title and the page header, because the rasteriser does
           not clip for you. }
        if Top < R[0, 1] then
            Top := R[0, 1];
        if Bot > R[1, 1] then
            Bot := R[1, 1];

        X0 := R[0, 0] + K * ColW;
        if Bot > Top then
            D.FillBox(RectV2(X0, Top, X0 + ColW + 0.6, Bot), Col);
      end;

  D.DrawLine(V2(R[0, 0], Horizon), V2(R[1, 0], Horizon), C(0.30, 0.36, 0.44, 0.5), 1);
end;

procedure TRaycastScene.DrawMinimap(D: TDrawEngine; const R: TDERect);
var
  S, X, Y, K, MX, MY, Rad: Integer;
  BaseX, BaseY: Single;
begin
  S := 168;
  if R[1, 1] - R[0, 1] < 300 then
      S := 120;
  Rad := Round(S / MG);
  if Rad < 2 then
      Rad := 2;

  BaseX := R[1, 0] - S - 12;
  BaseY := R[0, 1] + 34;

  D.FillBox(RectV2(BaseX - 2, BaseY - 18, BaseX + S + 2, BaseY + S + 2),
    C(0.03, 0.04, 0.06, 0.90));

  for Y := 0 to MG - 1 do
    for X := 0 to MG - 1 do
      if Wall[X, Y] then
          D.FillBox(RectV2(BaseX + X * Rad, BaseY + Y * Rad,
            BaseX + (X + 1) * Rad - 1, BaseY + (Y + 1) * Rad - 1),
            C(0.34, 0.44, 0.58, 0.95));

  { The route the camera walks, so the motion in the view has a source. }
  for K := 1 to PathCount - 1 do
      D.DrawLine(V2(BaseX + PathX[K - 1] * Rad, BaseY + PathY[K - 1] * Rad),
        V2(BaseX + PathX[K] * Rad, BaseY + PathY[K] * Rad), C(1.0, 0.72, 0.30, 0.55), 1);

  for K := 0 to NCol - 1 do
    if (K mod 9 = 0) and ColHit[K] then
        D.DrawLine(V2(BaseX + PX * Rad, BaseY + PY * Rad),
          V2(BaseX + ColHitX[K] * Rad, BaseY + ColHitY[K] * Rad),
          C(0.42, 0.86, 0.92, 0.18), 1);

  MX := Round(BaseX + PX * Rad);
  MY := Round(BaseY + PY * Rad);
  D.DrawLine(V2(MX, MY), V2(MX + Fx * 9, MY + Fy * 9), C(1.0, 0.95, 0.80, 1), 2);
  D.FillBox(RectV2(MX - 2, MY - 2, MX + 2, MY + 2), C(1, 1, 1, 1));

  { Above the grid, not on it: the panel top is 18 pixels above the first row, so
    the title gets 16 of them and the grid keeps a gap. }
  TextAt(D, BaseX, BaseY - 16, S, 'MAP AND ROUTE', 9, MutedColor);
end;

procedure TRaycastScene.DrawDepth(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  K, N, Mark: Integer;
  W, H, Xa, Ya, Xb, Yb, DMax, V: Single;
begin
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 44, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];
  if (W < 40) or (H < 40) then
      Exit;

  DMax := 1;
  for K := 0 to NCol - 1 do
    if ColDist[K] > DMax then
        DMax := ColDist[K];

  for K := 0 to 2 do
    begin
      Ya := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(V2(Plot[0, 0], Ya), V2(Plot[1, 0], Ya), C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 4, Ya - 7, 40, Format('%.0f', [K * 0.5 * DMax]), 9, MutedColor);
    end;

  { Both ends of the curve are clamped like every other sample.  The source drew
    the first point straight from ColDist[0] without the negative test the loop
    body uses, so a first column that missed painted above the plot. }
  N := NCol;
  V := ColDist[0];
  if V < 0 then
      V := DMax;
  Xa := Plot[0, 0];
  Ya := Plot[1, 1] - V / DMax * H;
  for K := 1 to N - 1 do
    begin
      Xb := Plot[0, 0] + K / (N - 1) * W;
      V := ColDist[K];
      if V < 0 then
          V := DMax;
      Yb := Plot[1, 1] - V / DMax * H;
      D.DrawLine(V2(Xa, Ya), V2(Xb, Yb), C(0.42, 0.86, 0.92, 0.95), 1.6);
      Xa := Xb;
      Ya := Yb;
    end;

  Mark := Round(MinDist / DMax * W);
  D.DrawLine(V2(Plot[0, 0] + Mark, Plot[0, 1]), V2(Plot[0, 0] + Mark, Plot[1, 1]),
    C(1.0, 0.72, 0.30, 0.85), 1.4);
end;

procedure TRaycastScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
  I0, I1, I2, NX: Integer;
  F, L, CardW: Single;
  Note, S0, S1, S2, S3, N0, N1, N2, N3: string;
begin
  FFov := ClampF(Ctx.LiveParam[0], FOV_MIN, FOV_MAX);
  NCol := Round(Ctx.LiveParam[1]);
  if NCol < COL_MIN then
      NCol := COL_MIN;
  if NCol > COL_MAX then
      NCol := COL_MAX;
  FSpeed := ClampF(Ctx.LiveParam[2], SPEED_MIN, SPEED_MAX);
  FTan := Tan(FFov * Pi / 360);

  Inc(FFrame);

  { Walk the route, bounce at both ends, and take the heading from a few cells
    ahead and behind so a turn is smooth instead of a ninety degree snap. }
  if PathCount > 1 then
    begin
      PathPos := PathPos + 0.055 * FSpeed * PathDir;
      if PathPos >= PathCount - 1 then
        begin
          PathPos := PathCount - 1;
          PathDir := -1;
        end;
      if PathPos <= 0 then
        begin
          PathPos := 0;
          PathDir := 1;
        end;
    end;

  I0 := Trunc(PathPos);
  if I0 < 0 then
      I0 := 0;
  if I0 > PathCount - 1 then
      I0 := PathCount - 1;
  I1 := I0 + 1;
  if I1 > PathCount - 1 then
      I1 := PathCount - 1;
  F := PathPos - I0;
  PX := PathX[I0] + (PathX[I1] - PathX[I0]) * F;
  PY := PathY[I0] + (PathY[I1] - PathY[I0]) * F;

  I2 := I0 + 3 * PathDir;
  if I2 < 0 then
      I2 := 0;
  if I2 > PathCount - 1 then
      I2 := PathCount - 1;
  NX := I0 - 3 * PathDir;
  if NX < 0 then
      NX := 0;
  if NX > PathCount - 1 then
      NX := PathCount - 1;
  Fx := PathX[I2] - PathX[NX];
  Fy := PathY[I2] - PathY[NX];
  L := Sqrt(Fx * Fx + Fy * Fy);
  if L < 1.0E-6 then
    begin
      Fx := 1;
      Fy := 0;
    end
  else
    begin
      Fx := Fx / L;
      Fy := Fy / L;
    end;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '319 RAYCAST', 'RAYCAST CORRIDOR',
    'one DDA walk per column, and the perpendicular wall distance becomes a height');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CORRIDOR',
    'one ray per column; height is one over the perpendicular distance',
    'one ray per column');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'DEPTH PER COLUMN',
    'the same distances plotted straight; the picture is this curve turned sideways',
    'the same distances, plotted');
  D.Flush;

  T0 := PerfMs;
  CastFrame;
  CastMs := PerfMs - T0;

  T0 := PerfMs;
  DrawView(D, CellBoxOf(Lay.StageCell));
  DrawMinimap(D, CellBoxOf(Lay.StageCell));
  DrawDepth(D, Lay.SignalCell);

  { Both cells reserve a caption band under their picture and the band has to be
    used: two empty 58 pixel strips above the cards read as a layout that ran out
    of content. }
  CellCaption(D, Lay.StageCell,
    'bright is near, dark is far; the horizon is where floor meets ceiling',
    Format('%.2f cells to the nearest wall, measured perpendicular', [MinDist]));
  CellCaption(D, Lay.SignalCell,
    'parallel wall gives a flat step; a corner gives a knee',
    Format('amber marks the nearest wall, %.2f cells out', [MinDist]));
  D.Flush;
  DrawMs := PerfMs - T0;
  FrameMs := CastMs + DrawMs;

  { Cards: the four readings under the picture.  Each note is checked against the
    card width and falls back to a shorter line rather than running out of the
    card at 1240. }
  CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
  if Lay.CardRow[1, 1] - Lay.CardRow[0, 1] >= 96 then
    begin
      S0 := Format('%d', [NCol]);
      N0 := Format('rays a frame  /  %.0f deg field of view', [FFov]);
      if not FitsText(D, N0, 10, CardW - 30) then
          N0 := Format('%d rays  /  %.0f deg', [NCol, FFov]);

      S1 := Format('%.1f', [AvgSteps]);
      N1 := 'cells crossed per ray, one compare and one add each';
      if not FitsText(D, N1, 10, CardW - 30) then
          N1 := 'cells crossed per ray';

      S2 := Format('%.2f', [MinDist]);
      N2 := 'nearest wall this frame, perpendicular cells';
      if not FitsText(D, N2, 10, CardW - 30) then
          N2 := 'nearest wall, perpendicular';

      if FrameMs >= 0.05 then
        begin
          S3 := Format('%.2f ms', [FrameMs]);
          N3 := Format('%.2f cast  /  %.2f draw+flush', [CastMs, DrawMs]);
          if not FitsText(D, N3, 10, CardW - 30) then
              N3 := Format('%.2f / %.2f ms', [CastMs, DrawMs]);
        end
      else
        begin
          { A frame that never completed has no time to show, and printing a
            rounded zero next to a dash is what the neighbour demos had to fix. }
          S3 := '--';
          N3 := 'no completed frame yet';
        end;

      StatCard(D, ColumnRect(Lay.CardRow, 0, 4, CARD_GUTTER), 'COLUMNS', S0, N0, AccentColor);
      StatCard(D, ColumnRect(Lay.CardRow, 1, 4, CARD_GUTTER), 'AVG STEPS', S1, N1, GreenColor);
      StatCard(D, ColumnRect(Lay.CardRow, 2, 4, CARD_GUTTER), 'NEAR WALL', S2, N2, AmberColor);
      StatCard(D, ColumnRect(Lay.CardRow, 3, 4, CARD_GUTTER), 'FRAME', S3, N3, PinkColor);
    end
  else
      TextAt(D, Lay.CardRow[0, 0], Lay.CardRow[0, 1] + 2, Lay.CardRow[1, 0] - Lay.CardRow[0, 0],
        Format('%d rays  /  %.1f steps a ray  /  nearest wall %.2f  /  %.2f ms',
        [NCol, AvgSteps, MinDist, FrameMs]), 11, InkColor);
  D.Flush;

  if Ctx.Width < 1600 then
      Note := Format('%d rays  /  %d walls  /  %.1f deg', [NCol, WallCount, FFov])
  else
      Note := 'the walk is exact: every hit lands on a lattice line, and every ray visits steps plus one cells';

  DrawFooter(D, Ctx, Note);
  D.Flush;
end;

procedure TRaycastScene.Report(const ALog: TStrings);
var
  Ok: Boolean;
  I, Breaks, CamBad: Integer;
  MX, MY: Integer;

  procedure LayOutLine(AW, AH: Integer);
  var
    Lay: TPageLayout;
    Box: TDERect;
    CardW: Single;
  begin
    Lay := LayoutOf(AW, AH);
    Box := CellBoxOf(Lay.StageCell);
    CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
    ALog.Add(Format('raycast:layout %dx%d stage=%.0fx%.0f card=%.1f ok=%s',
      [AW, AH, Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1], CardW,
       BoolToStr(((Box[1, 0] - Box[0, 0]) >= 500) and (CardW >= 150), True)]));
  end;

begin
  Ok := True;

  ALog.Add(Format('raycast:map=%dx%d walls=%d route=%d cells', [MG, MG, WallCount, PathCount]));
  ALog.Add(Format('raycast:columns=%d fov=%.0f tan=%.3f hits=%d', [NCol, FFov, FTan, Hits]));
  ALog.Add(Format('raycast:steps avg=%.2f  perp near=%.3f  raw near=%.3f  edge ratio=%.3f',
    [AvgSteps, MinDist, MinPerp, MaxRatio]));

  if PathCount < 12 then
    begin
      ALog.Add('raycast:fail the route is too short');
      Ok := False;
    end;

  Breaks := 0;
  for I := 0 to PathCount - 2 do
    begin
      MX := Round(Abs(PathX[I + 1] - PathX[I]));
      MY := Round(Abs(PathY[I + 1] - PathY[I]));
      if (MX + MY) <> 1 then
          Inc(Breaks);
      if Wall[Trunc(PathX[I + 1]), Trunc(PathY[I + 1])] then
          Inc(Breaks);
    end;
  ALog.Add(Format('raycast:route breaks=%d', [Breaks]));
  if Breaks > 0 then
    begin
      ALog.Add('raycast:fail the route leaves the open cells');
      Ok := False;
    end;

  CamBad := 0;
  if Wall[Trunc(PX), Trunc(PY)] then
      Inc(CamBad);
  ALog.Add(Format('raycast:camera in a wall=%d', [CamBad]));
  if CamBad > 0 then
    begin
      ALog.Add('raycast:fail the camera is inside a wall');
      Ok := False;
    end;

  { The exactness claim: the hit lands on a lattice line, measured per side. }
  ALog.Add(Format('raycast:exact side0_off=%.2e side1_off=%.2e',
    [Side0OffMax, Side1OffMax]));
  if (Side0OffMax > 1.0E-3) or (Side1OffMax > 1.0E-3) then
    begin
      ALog.Add('raycast:fail a hit point is not on the lattice line it claims');
      Ok := False;
    end;

  { The boundary claim, over every column rather than the source's 32 samples,
    with corner hits counted separately instead of tolerated. }
  ALog.Add(Format('raycast:boundary checks=%d violations=%d corners=%d',
    [CellsChecked, BoundaryViol, CornerHits]));
  ALog.Add(Format('raycast:cells entered twice=%d', [CellDup]));
  if CellDup > 0 then
    begin
      ALog.Add('raycast:fail a ray re-entered a cell it had already crossed');
      Ok := False;
    end;
  if BoundaryViol > 0 then
    begin
      ALog.Add('raycast:fail a hit is not the first wall along its ray');
      Ok := False;
    end;

  if Hits < NCol then
    begin
      ALog.Add(Format('raycast:note %d of %d rays left the map', [NCol - Hits, NCol]));
      Ok := False;
    end;

  { The fisheye factor has to be visible, because it is the geometry the fix is
    about: at a 76 degree field the edge column is 1.27 along-ray units per
    perpendicular unit. }
  if MaxRatio < 1.0 then
    begin
      ALog.Add('raycast:fail the perpendicular correction went the wrong way');
      Ok := False;
    end;

  LayOutLine(1600, 900);
  LayOutLine(1240, 900);

  ALog.Add(Format('raycast:time cast=%.2f draw=%.2f frame=%.2f', [CastMs, DrawMs, FrameMs]));

  if Ok then
      ALog.Add('raycast:state=ok')
  else
      ALog.Add('raycast:state=fail');
end;

end.
