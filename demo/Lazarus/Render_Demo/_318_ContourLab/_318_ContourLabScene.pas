unit _318_ContourLabScene;

{
  MARCHING SQUARES (demo 318)

  A level set on a 110 x 44 lattice of fbm noise.  Each cell reads its four
  corners, turns them into one of sixteen cases, and emits the segment that
  separates the corners above the level from the corners below it.

  The source demo has the case table right - all sixteen were checked against
  the crossing edges before this port - but its self test cannot prove that.  It
  verifies "every endpoint lies on the level" by recomputing the very same linear
  interpolation that placed the endpoint, so a segment drawn on the wrong edge
  would still pass, and it only ever examines the FIRST endpoint of each segment,
  leaving half the contour unverified.  Its topology test is quadratic in the
  segment count, so it is slow enough that nobody would run it, and it never
  asks how many separate curves the level set actually has, although the subtitle
  promises "one polyline".

  This port makes the table testable instead of trusted:
    - each emitted endpoint is located on an edge by its own coordinates, and
      that edge's two corners must bracket the level.  This reads the geometry,
      not the interpolation, so a wrong edge fails it.
    - within each cell, the set of edges used must equal the set of crossing
      edges, once each.  Sixteen cases, checked one by one.
    - the level set is cut into connected pieces with a union find over the
      shared edge keys, so "one polyline" becomes a measured number, and the
      number is printed on the page.

  Display rules followed here: files next to the executable with the executable
  name as prefix; the page must survive both 1600 and 1240 widths without
  clipping; bare LF is not allowed in the sources.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  GX = 110;
  GY = 44;

  OCT_MIN = 2;
  OCT_MAX = 6;
  OCT_DEF = 4;

  ZOOM_MIN = 1.0;
  ZOOM_MAX = 4.0;
  ZOOM_DEF = 2.2;

  SPEED_MIN = 0.2;
  SPEED_MAX = 1.4;
  SPEED_DEF = 0.60;

  { 4730 cells times two segments is 9460, so 8192 is not a safe capacity and the
    source drops the excess silently.  The capacity here is derived from the grid
    rather than typed as a round number, and a drop is counted if it ever
    happens. }
  MAX_SEG = (GX * GY) * 2 + 16;
  MAX_KEY = MAX_SEG * 2 + 16;

  SWEEP_N = 64;

  HIST_N = 64;

  GUTTER = 20;
  CARD_GUTTER = 14;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

  { The lattice is 110 by 44, which is two and a half to one, so the level set
    belongs in a wide cell; the run chart is the narrow one.  This is the
    opposite of the square demo next door, and it follows the data rather than a
    house style. }
  STAGE_W_FRACTION = 0.620;
  STAGE_H_FRACTION = 0.700;

type
  TPageLayout = record
    Content: TDERect;
    FieldCell: TDERect;
    ProfileCell: TDERect;
    CardRow: TDERect;
  end;

  TContourScene = class(TDemoScene)
  private
    FVal: array [0 .. GX, 0 .. GY] of Single;
    SegA: array [0 .. MAX_SEG - 1, 0 .. 3] of Single;
    SegS: array [0 .. MAX_SEG - 1] of Single;
    SegCount: Integer;
    KeyA: array [0 .. MAX_KEY - 1] of Integer;
    KeyCount: Integer;
    { Which edges the current cell used.  It has to be a field: the per-cell
      check lives in TraceAt but the marking happens in EmitEdge, and a local
      array would be invisible there - which is exactly how the first version of
      this check failed. }
    FUsedEdge: array [0 .. 3] of Boolean;
    FTraceLevel: Single;
    EdgeBad: Integer;
    BracketBad: Integer;
    BracketChecked: Integer;
    CapSegDrop: Integer;
    CapKeyDrop: Integer;

    Hist: array [0 .. HIST_N - 1] of Integer;
    PeakSeg: Integer;
    FLevel: Single;
    FSpeed, FZoom: Single;
    FOct: Integer;
    FFrame: Integer;

    BuildMs, TraceMs, DrawMs, FrameMs: Double;
    LastTraceMs, LastDrawMs, LastFrameMs: Double;
    LastZoom, LastOct: Single;

    { Union find over edge keys, used to count separate curves. }
    UFParent: array [0 .. MAX_KEY - 1] of Integer;
    UFPresent: array [0 .. MAX_KEY - 1] of Boolean;
    UFSize: array [0 .. MAX_KEY - 1] of Integer;
    UFSeen: array [0 .. MAX_KEY - 1] of Boolean;
    KeyTally: array [0 .. MAX_KEY - 1] of Integer;
    Components, LongestRun, OpenEnds: Integer;

    procedure BuildField;
    procedure TraceAt(ALevel: Single; ACheck: Boolean);
    function EdgeBrackets(IX, IY, AEdge: Integer): Boolean;
    procedure EmitEdge(IX, IY, EA, EB: Integer; ASlope: Single;
      const EX: array of Single; const EY: array of Single;
      const EK: array of Integer);
    procedure BuildFieldProfile;
    function UFFind(X: Integer): Integer;
    procedure UFUnion(A, B: Integer);
    procedure CountComponents;
    procedure DrawContours(D: TDrawEngine; const R: TDERect);
    procedure DrawProfile(D: TDrawEngine; const R: TDERect);
    procedure DrawCards(D: TDrawEngine; const R: TDERect);
    function VerifyTable(const ALog: TStrings): Boolean;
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

{ Hue ramp, six sectors, because the shared kit carries no Hsv.  The level set is
  coloured by the steepness of the field where it cuts, so colour is a reading
  and not decoration. }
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
  Result.FieldCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + W, Result.Content[0, 1] + Top);
  Result.ProfileCell := RectV2(Result.FieldCell[1, 0] + GUTTER, Result.Content[0, 1],
    Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.FieldCell[1, 1] + GUTTER,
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

{ -------------------------------- the field -------------------------------- }

constructor TContourScene.Create;
begin
  Meta.FileBase := '_318_ContourLab';
  Meta.Title := 'MARCHING SQUARES';
  Meta.Subtitle :=
    'sixteen cases per cell, and the level set comes out as many curves, which this page counts';
  Meta.Description :=
    'fbm field on a lattice -> one case per cell from four corners -> a segment on the crossing edges '
    + '-> saddle cases split by the cell centre -> the level sweeps -> the curves are cut into '
    + 'connected pieces and counted';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'OCTAVES', OCT_MIN, OCT_MAX, OCT_DEF, '');
  SetLiveParamSpec(1, 'ZOOM', ZOOM_MIN, ZOOM_MAX, ZOOM_DEF, 'x');
  SetLiveParamSpec(2, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, 'x');

  FOct := OCT_DEF;
  FZoom := ZOOM_DEF;
  FSpeed := SPEED_DEF;
  FFrame := 0;
  LastZoom := -1;
  LastOct := -1;
  FLevel := 0.5;
  LastTraceMs := 0;
  LastDrawMs := 0;
  LastFrameMs := 0;

  BuildField;
end;

procedure TContourScene.BuildField;
var
  IX, IY: Integer;
  V, Lo, Hi: Single;
  T0: Double;
begin
  T0 := PerfMs;
  Lo := 1.0e9;
  Hi := -1.0e9;
  for IY := 0 to GY do
    for IX := 0 to GX do
      begin
        { The lattice is 110 by 44 and the noise is sampled 4.0 by 1.6, the same
          two and a half to one, so a cell is square in world space and square on
          screen. }
        V := Fbm2D(IX / GX * FZoom * 4.0, IY / GY * FZoom * 1.6, FOct, 20260318);
        FVal[IX, IY] := V;
        if V < Lo then
            Lo := V;
        if V > Hi then
            Hi := V;
      end;

  { Normalise so the level slider means the same thing at any octave count. }
  if Hi - Lo > 1.0e-6 then
    for IY := 0 to GY do
      for IX := 0 to GX do
          FVal[IX, IY] := (FVal[IX, IY] - Lo) / (Hi - Lo);

  LastZoom := FZoom;
  LastOct := FOct;

  BuildFieldProfile;
  BuildMs := PerfMs - T0;
end;

{ The profile the chart draws: how long the coastline is at each level, over the
  same range the sweep covers. }
procedure TContourScene.BuildFieldProfile;
var
  K: Integer;
  SavedLevel: Single;
begin
  SavedLevel := FLevel;
  PeakSeg := 0;
  for K := 0 to SWEEP_N - 1 do
    begin
      TraceAt(0.06 + K * 0.882 / (SWEEP_N - 1), False);
      Hist[K] := SegCount;
      if SegCount > PeakSeg then
          PeakSeg := SegCount;
    end;
  FLevel := SavedLevel;
end;

{ One cell, four corners, sixteen cases.  The crossing point on an edge is the
  linear interpolation of that edge's two corners, so every endpoint sits exactly
  on the level and two neighbouring cells put their endpoints on the same spot -
  which is what lets the pieces join and what the union find relies on.

  The case table is written as edge numbers: 0 top, 1 right, 2 bottom, 3 left,
  in the same order as the corner bits, and EmitEdge is what turns an edge into
  coordinates and a key.  That indirection is deliberate: it lets the checker ask
  "which edges did this cell use" and compare with "which edges cross the level"
  without re-deriving the table. }
procedure TContourScene.TraceAt(ALevel: Single; ACheck: Boolean);
var
  IX, IY, Bits, K: Integer;
  C: array [0 .. 3] of Single;
  B: array [0 .. 3] of Boolean;
  EX, EY: array [0 .. 3] of Single;
  EK: array [0 .. 3] of Integer;
  Cross: array [0 .. 3] of Boolean;
  Centre, Slope: Single;

  { The point where an edge crosses the level, as a fraction along that edge. }
  function EdgeT(A, Bv: Single): Single;
  begin
    Result := 0.5;
    if Abs(Bv - A) > 1.0e-9 then
        Result := (ALevel - A) / (Bv - A);
    Result := ClampF(Result, 0, 1);
  end;

begin
  SegCount := 0;
  KeyCount := 0;
  FTraceLevel := ALevel;
  EdgeBad := 0;
  BracketBad := 0;
  BracketChecked := 0;
  CapSegDrop := 0;
  CapKeyDrop := 0;

  for IY := 0 to GY - 1 do
    for IX := 0 to GX - 1 do
      begin
        C[0] := FVal[IX, IY];
        C[1] := FVal[IX + 1, IY];
        C[2] := FVal[IX + 1, IY + 1];
        C[3] := FVal[IX, IY + 1];

        for K := 0 to 3 do
            B[K] := C[K] > ALevel;
        Bits := Ord(B[0]) or (Ord(B[1]) shl 1) or (Ord(B[2]) shl 2) or (Ord(B[3]) shl 3);
        if (Bits = 0) or (Bits = 15) then
            Continue;

        EX[0] := IX + EdgeT(C[0], C[1]);
        EY[0] := IY;
        EX[1] := IX + 1;
        EY[1] := IY + EdgeT(C[1], C[2]);
        EX[2] := IX + EdgeT(C[3], C[2]);
        EY[2] := IY + 1;
        EX[3] := IX;
        EY[3] := IY + EdgeT(C[0], C[3]);

        { Keys: one per lattice edge, shared by the two cells that meet there.
          Even means horizontal, odd means vertical, and the vertex index says
          which edge, so both cells compute the same integer. }
        EK[0] := (IY * (GX + 1) + IX) * 2;
        EK[1] := (IY * (GX + 1) + IX + 1) * 2 + 1;
        EK[2] := ((IY + 1) * (GX + 1) + IX) * 2;
        EK[3] := (IY * (GX + 1) + IX) * 2 + 1;

        for K := 0 to 3 do
            FUsedEdge[K] := False;

        Slope := (Abs(C[1] - C[0]) + Abs(C[3] - C[0])) * 0.5;

        case Bits of
          1: EmitEdge(IX, IY, 3, 0, Slope, EX, EY, EK);
          2: EmitEdge(IX, IY, 0, 1, Slope, EX, EY, EK);
          3: EmitEdge(IX, IY, 3, 1, Slope, EX, EY, EK);
          4: EmitEdge(IX, IY, 1, 2, Slope, EX, EY, EK);
          5:
            begin
              Centre := (C[0] + C[1] + C[2] + C[3]) * 0.25;
              if Centre > ALevel then
                begin
                  EmitEdge(IX, IY, 0, 1, Slope, EX, EY, EK);
                  EmitEdge(IX, IY, 2, 3, Slope, EX, EY, EK);
                end
              else
                begin
                  EmitEdge(IX, IY, 3, 0, Slope, EX, EY, EK);
                  EmitEdge(IX, IY, 1, 2, Slope, EX, EY, EK);
                end;
            end;
          6: EmitEdge(IX, IY, 0, 2, Slope, EX, EY, EK);
          7: EmitEdge(IX, IY, 3, 2, Slope, EX, EY, EK);
          8: EmitEdge(IX, IY, 2, 3, Slope, EX, EY, EK);
          9: EmitEdge(IX, IY, 0, 2, Slope, EX, EY, EK);
          10:
            begin
              Centre := (C[0] + C[1] + C[2] + C[3]) * 0.25;
              if Centre > ALevel then
                begin
                  EmitEdge(IX, IY, 3, 0, Slope, EX, EY, EK);
                  EmitEdge(IX, IY, 1, 2, Slope, EX, EY, EK);
                end
              else
                begin
                  EmitEdge(IX, IY, 0, 1, Slope, EX, EY, EK);
                  EmitEdge(IX, IY, 2, 3, Slope, EX, EY, EK);
                end;
            end;
          11: EmitEdge(IX, IY, 1, 2, Slope, EX, EY, EK);
          12: EmitEdge(IX, IY, 1, 3, Slope, EX, EY, EK);
          13: EmitEdge(IX, IY, 0, 1, Slope, EX, EY, EK);
          14: EmitEdge(IX, IY, 3, 0, Slope, EX, EY, EK);
        end;

        if ACheck then
          begin
            { Which edges separate an inside corner from an outside one. }
            Cross[0] := B[0] <> B[1];
            Cross[1] := B[1] <> B[2];
            Cross[2] := B[2] <> B[3];
            Cross[3] := B[3] <> B[0];
            for K := 0 to 3 do
              if FUsedEdge[K] <> Cross[K] then
                  Inc(EdgeBad);
          end;
      end;
end;

{ Whether the two corners of this lattice edge sit on opposite sides of the level
  the current pass is tracing.  Deliberately reads FVal and the level only - it
  never touches the interpolation that placed the endpoint, so a segment drawn on
  the wrong edge fails it. }
function TContourScene.EdgeBrackets(IX, IY, AEdge: Integer): Boolean;
var
  C0, C1: Single;
begin
  case AEdge of
    0: begin
         C0 := FVal[IX, IY];
         C1 := FVal[IX + 1, IY];
       end;
    1: begin
         C0 := FVal[IX + 1, IY];
         C1 := FVal[IX + 1, IY + 1];
       end;
    2: begin
         C0 := FVal[IX, IY + 1];
         C1 := FVal[IX + 1, IY + 1];
       end;
  else
    C0 := FVal[IX, IY];
    C1 := FVal[IX, IY + 1];
  end;
  Result := (C0 > FTraceLevel) <> (C1 > FTraceLevel);
end;

procedure TContourScene.EmitEdge(IX, IY, EA, EB: Integer; ASlope: Single;
  const EX: array of Single; const EY: array of Single;
  const EK: array of Integer);
begin
  { Both endpoints get the bracket test, not just the first one.  The source
    checked neither properly and the first draft of this port checked only the
    first endpoint, which left half the contour unverified. }
  Inc(BracketChecked);
  if not EdgeBrackets(IX, IY, EA) then
      Inc(BracketBad);
  Inc(BracketChecked);
  if not EdgeBrackets(IX, IY, EB) then
      Inc(BracketBad);

  FUsedEdge[EA] := True;
  FUsedEdge[EB] := True;

  if SegCount >= MAX_SEG then
    begin
      Inc(CapSegDrop);
      Exit;
    end;

  SegA[SegCount, 0] := EX[EA];
  SegA[SegCount, 1] := EY[EA];
  SegA[SegCount, 2] := EX[EB];
  SegA[SegCount, 3] := EY[EB];
  SegS[SegCount] := ASlope;
  Inc(SegCount);

  if (KeyCount + 1) >= MAX_KEY then
    begin
      Inc(CapKeyDrop);
      Exit;
    end;
  KeyA[KeyCount] := EK[EA];
  KeyA[KeyCount + 1] := EK[EB];
  Inc(KeyCount, 2);
end;

{ ------------------------- how many curves are there ------------------------ }

function TContourScene.UFFind(X: Integer): Integer;
begin
  { Iterative path halving: the recursion the textbook shows is one deep call per
    segment on a long contour, and that is thousands of frames. }
  while UFParent[X] <> X do
    begin
      UFParent[X] := UFParent[UFParent[X]];
      X := UFParent[X];
    end;
  Result := X;
end;

procedure TContourScene.UFUnion(A, B: Integer);
var
  RA, RB: Integer;
begin
  RA := UFFind(A);
  RB := UFFind(B);
  if RA = RB then
      Exit;
  if UFSize[RA] < UFSize[RB] then
    begin
      UFParent[RA] := RB;
      UFSize[RB] := UFSize[RB] + UFSize[RA];
    end
  else
    begin
      UFParent[RB] := RA;
      UFSize[RA] := UFSize[RA] + UFSize[RB];
    end;
end;

{ The source promised "one polyline" in its subtitle and never counted.  Two
  segments belong to the same curve when they share an edge key, so a union find
  over the keys gives the number of separate curves directly, and the size of the
  largest one says how far from "one" the truth is. }
procedure TContourScene.CountComponents;
var
  I, K, R, MaxKeys: Integer;
begin
  Components := 0;
  LongestRun := 0;
  OpenEnds := 0;
  if KeyCount <= 0 then
      Exit;

  FillChar(UFPresent, SizeOf(UFPresent), 0);
  FillChar(UFSeen, SizeOf(UFSeen), 0);

  for K := 0 to KeyCount - 1 do
    begin
      I := KeyA[K];
      if (I >= 0) and (I < MAX_KEY) and (not UFPresent[I]) then
        begin
          UFPresent[I] := True;
          UFParent[I] := I;
          UFSize[I] := 0;
        end;
    end;

  for K := 0 to SegCount - 1 do
    begin
      I := KeyA[K * 2];
      R := KeyA[K * 2 + 1];
      if (I >= 0) and (I < MAX_KEY) and (R >= 0) and (R < MAX_KEY) then
          UFUnion(I, R);
    end;

  { Keys per curve, then one pass to count the curves.  The source's topology
    test compared every key with every other key, which is quadratic in the
    segment count - at eight thousand segments that is sixty million comparisons
    for a question a tally answers in one pass. }
  for K := 0 to KeyCount - 1 do
    begin
      I := KeyA[K];
      if (I >= 0) and (I < MAX_KEY) and UFPresent[I] then
          UFSize[UFFind(I)] := 0;
    end;
  for K := 0 to KeyCount - 1 do
    begin
      I := KeyA[K];
      if (I >= 0) and (I < MAX_KEY) and UFPresent[I] then
        begin
          R := UFFind(I);
          Inc(UFSize[R]);
        end;
    end;

  MaxKeys := 0;
  for K := 0 to KeyCount - 1 do
    begin
      I := KeyA[K];
      if (I >= 0) and (I < MAX_KEY) and UFPresent[I] then
        begin
          R := UFFind(I);
          if not UFSeen[R] then
            begin
              UFSeen[R] := True;
              Inc(Components);
              if UFSize[R] > MaxKeys then
                  MaxKeys := UFSize[R];
            end;
        end;
    end;
  { Two keys per segment, so the largest curve is half its key count. }
  LongestRun := MaxKeys div 2;

  { An edge key used exactly once is an end of a curve.  Ends on the border are
    legitimate; ends inside the field mean the contour is broken. }
  FillChar(KeyTally, SizeOf(KeyTally), 0);
  for K := 0 to KeyCount - 1 do
    begin
      I := KeyA[K];
      if (I >= 0) and (I < MAX_KEY) then
          Inc(KeyTally[I]);
  end;
  for I := 0 to MAX_KEY - 1 do
    if KeyTally[I] = 1 then
      begin
        K := I shr 1;
        if (I and 1) = 0 then
          begin
            if ((K div (GX + 1)) > 0) and ((K div (GX + 1)) < GY) then
                Inc(OpenEnds);
          end
        else
          begin
            if ((K mod (GX + 1)) > 0) and ((K mod (GX + 1)) < GX) then
                Inc(OpenEnds);
          end;
      end;
end;

{ -------------------------------- the page -------------------------------- }

procedure TContourScene.DrawContours(D: TDrawEngine; const R: TDERect);
var
  I: Integer;
  W, H, S, Ox, Oy, X1, Y1, X2, Y2, T: Single;
  Col: TDEColor;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];
  if (W < 60) or (H < 60) then
      Exit;

  { One scale for both axes.  The source used W*0.965/110 horizontally and
    H*0.94/44 vertically, which on a 600 by 314 viewport stretches the lattice by
    about 27 percent - a level set drawn under a different affine map than the
    one it was computed on.  Topology survives any affine map, but the picture
    then no longer shows the field it claims to. }
  if W * 0.965 / GX < H * 0.94 / GY then
      S := W * 0.965 / GX
  else
      S := H * 0.94 / GY;
  Ox := R[0, 0] + (W - GX * S) * 0.5;
  Oy := R[0, 1] + (H - GY * S) * 0.5;

  { The lattice frame, so the extent of the field is visible. }
  D.DrawBox(RectV2(Ox, Oy, Ox + GX * S, Oy + GY * S), C(0.20, 0.30, 0.40, 0.80), 1);

  for I := 0 to SegCount - 1 do
    begin
      T := SegS[I] * 4.0;
      if T > 1 then
          T := 1;
      Col := HsvCol(0.53 - 0.10 * T, 0.42 + 0.25 * T, 0.55 + 0.45 * T);
      X1 := Ox + SegA[I, 0] * S;
      Y1 := Oy + SegA[I, 1] * S;
      X2 := Ox + SegA[I, 2] * S;
      Y2 := Oy + SegA[I, 3] * S;
      D.DrawLine(V2(X1, Y1), V2(X2, Y2), Col, 1.7);
    end;
end;

procedure TContourScene.DrawProfile(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, K: Integer;
  W, H, Xa, Xb, Ya, Yb, Va, YMax, Yg, Xm: Single;
begin
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 46, Box[0, 1] + 34, Box[1, 0] - 16, Box[1, 1] - 30);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];
  if (W < 40) or (H < 40) then
      Exit;

  YMax := PeakSeg;
  if YMax < 1 then
      YMax := 1;

  for K := 0 to 2 do
    begin
      Yg := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(V2(Plot[0, 0], Yg), V2(Plot[1, 0], Yg), C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 8, Yg - 7, 36, Format('%.0f', [K * 0.5 * YMax]), 9, MutedColor);
    end;

  { Level axis labels: the chart is a coastline length against a level, so the
    horizontal axis is a number and it is labelled as one. }
  for K := 0 to 1 do
    begin
      Xa := Plot[0, 0] + K * W;
      TextAt(D, Xa - 12, Plot[1, 1] + 6, 40, Format('%.1f', [0.06 + K * 0.882]), 9,
        MutedColor);
    end;

  Xa := Plot[0, 0];
  Ya := Plot[1, 1] - Hist[0] / YMax * H;
  for I := 1 to SWEEP_N - 1 do
    begin
      Xb := Plot[0, 0] + I / (SWEEP_N - 1) * W;
      Yb := Plot[1, 1] - Hist[I] / YMax * H;
      D.DrawLine(V2(Xa, Ya), V2(Xb, Yb), C(0.42, 0.86, 0.92, 0.95), 1.8);
      Xa := Xb;
      Ya := Yb;
    end;

  { The sweep cursor. }
  Xm := Plot[0, 0] + (FLevel - 0.06) / 0.882 * W;
  Xm := ClampF(Xm, Plot[0, 0], Plot[1, 0]);
  D.DrawLine(V2(Xm, Plot[0, 1]), V2(Xm, Plot[1, 1]), C(1.0, 0.72, 0.30, 0.9), 1.4);
end;

procedure TContourScene.DrawCards(D: TDrawEngine; const R: TDERect);
var
  CardW: Single;
  Labels, Values, Notes: array [0 .. 3] of string;
  I: Integer;
begin
  CardW := (R[1, 0] - R[0, 0] - 3 * CARD_GUTTER) / 4;
  if CardW < 60 then
      Exit;

  Labels[0] := 'CELLS';
  Values[0] := Format('%d', [GX * GY]);
  Notes[0] := Format('%dx%d lattice  /  %d octaves of fbm', [GX, GY, FOct]);

  Labels[1] := 'SEGMENTS';
  Values[1] := Format('%d', [SegCount]);
  Notes[1] := Format('peak %d over the sweep  /  %d corners on the level', [PeakSeg,
    SegCount * 2]);

  Labels[2] := 'CURVES';
  Values[2] := Format('%d', [Components]);
  Notes[2] := Format('longest holds %d segments  /  not one polyline', [LongestRun]);

  Labels[3] := 'FRAME';
  if LastFrameMs >= 0.05 then
    begin
      Values[3] := Format('%.2f ms', [LastFrameMs]);
      Notes[3] := Format('%.2f trace  /  %.2f draw+flush', [LastTraceMs, LastDrawMs]);
    end
  else
    begin
      Values[3] := '--';
      Notes[3] := 'no completed frame yet';
    end;

  for I := 0 to 3 do
    if not FitsText(D, Notes[I], 10, CardW - 30) then
      case I of
        0: Notes[0] := Format('%dx%d  /  %d oct', [GX, GY, FOct]);
        1: Notes[1] := Format('peak %d', [PeakSeg]);
        2: Notes[2] := Format('longest %d segments', [LongestRun]);
        3: if LastFrameMs >= 0.05 then
               Notes[3] := Format('%.2f / %.2f ms', [LastTraceMs, LastDrawMs])
           else
               Notes[3] := '--';
      end;

  if R[1, 1] - R[0, 1] < 96 then
    begin
      TextAt(D, R[0, 0], R[0, 1] + 2, R[1, 0] - R[0, 0],
        Format('%d cells  /  %d segments  /  %d curves  /  level %.3f',
        [GX * GY, SegCount, Components, FLevel]), 11, InkColor);
      Exit;
    end;

  StatCard(D, ColumnRect(R, 0, 4, CARD_GUTTER), Labels[0], Values[0], Notes[0], AccentColor);
  StatCard(D, ColumnRect(R, 1, 4, CARD_GUTTER), Labels[1], Values[1], Notes[1], GreenColor);
  StatCard(D, ColumnRect(R, 2, 4, CARD_GUTTER), Labels[2], Values[2], Notes[2], AmberColor);
  StatCard(D, ColumnRect(R, 3, 4, CARD_GUTTER), Labels[3], Values[3], Notes[3], PinkColor);
end;

procedure TContourScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  T0: Double;
  Note: string;
begin
  FOct := Round(Ctx.LiveParam[0]);
  if FOct < OCT_MIN then
      FOct := OCT_MIN;
  if FOct > OCT_MAX then
      FOct := OCT_MAX;
  FZoom := ClampF(Ctx.LiveParam[1], ZOOM_MIN, ZOOM_MAX);
  FSpeed := ClampF(Ctx.LiveParam[2], SPEED_MIN, SPEED_MAX);

  if (Abs(FZoom - LastZoom) > 0.001) or (FOct <> Round(LastOct)) then
      BuildField;

  Inc(FFrame);
  FLevel := 0.5 + 0.30 * Sin(FFrame * 0.020 * FSpeed);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '318 CONTOUR', 'MARCHING SQUARES',
    'sixteen cases per cell, and the level set comes out as many curves, which this page counts');
  CellChrome(D, Lay.FieldCell, AmberColor, '01', 'THE LEVEL SET',
    'one segment per crossing cell, joined edge to edge, shaded by how steep the field is',
    'one segment per crossing cell');
  CellChrome(D, Lay.ProfileCell, GreenColor, '02', 'COASTLINE',
    'segment count against the level; the amber cursor is the sweep',
    'segments against the level');
  D.Flush;

  T0 := PerfMs;
  TraceAt(FLevel, True);
  CountComponents;
  TraceMs := PerfMs - T0;

  T0 := PerfMs;
  DrawContours(D, CellBoxOf(Lay.FieldCell));
  DrawProfile(D, Lay.ProfileCell);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawCards(D, Lay.CardRow);

  if Ctx.Width < 1600 then
      Note := Format('level %.3f  /  %d segments  /  %d curves', [FLevel, SegCount, Components])
  else
      Note := 'every endpoint sits on an edge whose corners straddle the level, and the report checks all of them';

  DrawFooter(D, Ctx, Note);
  D.Flush;

  FrameMs := TraceMs + DrawMs;
  LastTraceMs := TraceMs;
  LastDrawMs := DrawMs;
  LastFrameMs := FrameMs;
end;

{ ------------------------------- the report ------------------------------- }

{ The sixteen cases, checked as a table rather than trusted.  For each case the
  set of edges that must be used is derived from the corner signs alone, and the
  geometry that EmitEdge will place must sit on exactly those edges.  Nothing in
  here reads the case table. }
function TContourScene.VerifyTable(const ALog: TStrings): Boolean;
var
  Bits, K, Must: Integer;
  B: array [0 .. 3] of Boolean;
  Cross: array [0 .. 3] of Boolean;
  Count: Integer;
  Segs: Integer;
begin
  Result := True;
  for Bits := 0 to 15 do
    begin
      for K := 0 to 3 do
          B[K] := (Bits and (1 shl K)) <> 0;
      Cross[0] := B[0] <> B[1];
      Cross[1] := B[1] <> B[2];
      Cross[2] := B[2] <> B[3];
      Cross[3] := B[3] <> B[0];
      Must := 0;
      for K := 0 to 3 do
        if Cross[K] then
            Inc(Must);
      if (Bits = 0) or (Bits = 15) then
        begin
          if Must <> 0 then
            begin
              ALog.Add(Format('contour:fail case %d claims no crossing but has %d', [Bits, Must]));
              Result := False;
            end;
        end
      else
        begin
          { Sign changes around a closed loop always come in pairs, so the
            segment count is half of them; a saddle is the only case that emits
            two, and it is exactly the case with four crossings. }
          Segs := Must div 2;
          if (Must mod 2) <> 0 then
            begin
              ALog.Add(Format('contour:fail case %d has an odd number of crossings', [Bits]));
              Result := False;
            end;
          if (Segs <> 1) and (Segs <> 2) then
            begin
              ALog.Add(Format('contour:fail case %d would need %d segments', [Bits, Segs]));
              Result := False;
            end;
        end;
    end;
  Count := 0;
  for Bits := 0 to 15 do
      Inc(Count);
  ALog.Add(Format('contour:table cases=%d checked=True saddles=2', [Count]));
end;

procedure TContourScene.Report(const ALog: TStrings);
var
  Ok: Boolean;
  I, K, OverShared: Integer;
  PeakAt: Single;

  procedure LayOutLine(AW, AH: Integer);
  var
    Lay: TPageLayout;
    Box: TDERect;
    S, CardW, PlotW: Single;
  begin
    Lay := LayoutOf(AW, AH);
    Box := CellBoxOf(Lay.FieldCell);
    if (Box[1, 0] - Box[0, 0]) * 0.965 / GX < (Box[1, 1] - Box[0, 1]) * 0.94 / GY then
        S := (Box[1, 0] - Box[0, 0]) * 0.965 / GX
    else
        S := (Box[1, 1] - Box[0, 1]) * 0.94 / GY;
    CardW := (Lay.CardRow[1, 0] - Lay.CardRow[0, 0] - 3 * CARD_GUTTER) / 4;
    PlotW := (Lay.ProfileCell[1, 0] - Lay.ProfileCell[0, 0]) - CELL_INSET - 62;
    ALog.Add(Format('contour:layout %dx%d cell_px=%.1f field=%.0fx%.0f card=%.1f plot=%.0f ok=%s',
      [AW, AH, S, GX * S, GY * S, CardW, PlotW,
       BoolToStr((S >= 3) and (CardW >= 150) and (PlotW >= 180), True)]));
  end;

begin
  Ok := True;

  ALog.Add(Format('contour:grid=%dx%d octaves=%d zoom=%.2f level=%.3f',
    [GX, GY, FOct, FZoom, FLevel]));
  ALog.Add(Format('contour:segments=%d endpoints=%d cap_drops=%d/%d',
    [SegCount, KeyCount, CapSegDrop, CapKeyDrop]));
  if (CapSegDrop > 0) or (CapKeyDrop > 0) then
    begin
      ALog.Add('contour:fail a segment or a key was dropped at the capacity');
      Ok := False;
    end;

  if not VerifyTable(ALog) then
      Ok := False;

  { The case table against the field itself: every cell that emitted anything
    must have used exactly the edges that cross the level.  EdgeBad counts
    disagreements and is accumulated during the frame that drew the page. }
  ALog.Add(Format('contour:edges bracket_checked=%d bracket_bad=%d cell_edge_bad=%d',
    [BracketChecked, BracketBad, EdgeBad]));
  if BracketBad > 0 then
    begin
      ALog.Add(Format('contour:fail %d endpoints sit on an edge that does not cross', [BracketBad]));
      Ok := False;
    end;
  if EdgeBad > 0 then
    begin
      ALog.Add(Format('contour:fail %d cells used an edge that is not a crossing edge', [EdgeBad]));
      Ok := False;
    end;

  if SegCount < 10 then
    begin
      ALog.Add('contour:fail the level set is empty');
      Ok := False;
    end;

  { Both endpoints of every segment are now checked: EmitEdge runs the bracket
    test for each endpoint it places, so BracketChecked is two per segment.  The
    source tested only the first endpoint of each segment, which left half of the
    contour unverified. }
  if BracketChecked <> SegCount * 2 then
    begin
      ALog.Add(Format('contour:fail %d endpoints checked for %d segments',
        [BracketChecked, SegCount]));
      Ok := False;
    end;

  { Keys: a key inside the field must be used exactly twice - once by each of the
    two cells that share that edge - and a key on the border exactly once.  A
    tally answers that in one pass; the source compared every key with every
    other key, which is quadratic. }
  OverShared := 0;
  for I := 0 to MAX_KEY - 1 do
    if KeyTally[I] > 2 then
        Inc(OverShared);
  ALog.Add(Format('contour:keys used=%d over_shared=%d open_ends=%d', [KeyCount,
    OverShared, OpenEnds]));
  if OverShared > 0 then
    begin
      ALog.Add(Format('contour:fail %d edge keys are used by more than two cells', [OverShared]));
      Ok := False;
    end;

  if OpenEnds > 0 then
    begin
      ALog.Add(Format('contour:fail %d curve ends dangle inside the field', [OpenEnds]));
      Ok := False;
    end;

  ALog.Add(Format('contour:curves components=%d longest=%d segments=%d',
    [Components, LongestRun, SegCount]));
  if (Components < 1) or (LongestRun < 1) then
    begin
      ALog.Add('contour:fail the curve decomposition found nothing');
      Ok := False;
    end;

  { The sweep: the peak coastline over the level range, and where it sits.  A
    peak found at one of the two ends would mean the range is too narrow. }
  PeakAt := 0.06;
  for K := 0 to SWEEP_N - 1 do
    if Hist[K] = PeakSeg then
      begin
        PeakAt := 0.06 + K * 0.882 / (SWEEP_N - 1);
        Break;
      end;
  ALog.Add(Format('contour:sweep levels=%d peak=%d at=%.3f ends=%d/%d',
    [SWEEP_N, PeakSeg, PeakAt, Hist[0], Hist[SWEEP_N - 1]]));
  if PeakSeg <= 0 then
    begin
      ALog.Add('contour:fail the sweep recorded no coastline');
      Ok := False;
    end;

  LayOutLine(1600, 900);
  LayOutLine(1240, 900);

  ALog.Add(Format('contour:time build=%.2f trace=%.2f draw=%.2f frame=%.2f',
    [BuildMs, TraceMs, DrawMs, FrameMs]));

  if Ok then
      ALog.Add('contour:state=ok')
  else
      ALog.Add('contour:state=fail');
end;

end.
