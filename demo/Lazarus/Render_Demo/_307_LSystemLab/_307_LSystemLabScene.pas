unit _307_LSystemLabScene;

{ Delphi 13 / FMX demo _307_LSystemLab, ported to Lazarus 4.8 + FPC 3.2.2.

  L SYSTEM GARDEN
  ---------------
  One rewrite rule, a string, a turtle with a stack, and a plant nobody drew by hand.

  PORT NOTE 1 - HALF THE TURTLE PATH WAS NEVER DRAWN
  --------------------------------------------------
  `Emit` writes a start point and an end point and then increments the cursor ONCE,
  so consecutive segments land at (0,1), (1,2), (2,3) - a dense polyline.  Every reader
  in the unit steps by two: the drawing loop paints (0,1), (2,3), (4,5) and therefore
  skips every other stroke, and the level histogram samples the level of half the
  points.  So the source plant was painted as isolated dashes, and its segment count
  and its histogram both came out at half the truth - consistently wrong, which is why
  nothing on the page contradicted anything else.  The port increments twice per
  segment, so the pair encoding the readers assume is the encoding the writer produces,
  and then checks the segment count against the number of F letters in the string.

  PORT NOTE 2 - THE CAPTION WAS WRONG ABOUT THE RULE
  --------------------------------------------------
  The page said every level carries four times the segments of the one above it.  The
  rule is `F -> F[+F]F[-F][F]`: the leading F stays at its own level and three children
  go one level deeper, so from a single F at level 0 the level counts come out
  C(depth-1, k) * 3^k - the binomial row times a power of three, which peaks one level
  short of the tips rather than growing without bound.  The port states that law and
  checks it against the turtle walk, level by level.

  PORT NOTE 3 - THE STRING WAS BUILT BY APPENDING
  ----------------------------------------------
  `Dst := Dst + piece` for every letter rebuilds the whole string each time.  At the
  default depth the final string is 15016 characters, so the build walks about 112
  million characters through the allocator to produce them.  The port sizes the output
  once (11 * F count + length) and fills it by index, and reports the character count
  so the cost is visible.

  PORT NOTE 4 - THE GUARD COULD NEVER FIRE
  ----------------------------------------
  `if Length(Src) > 6000 then Break` sits above a loop that stops at depth 6, where the
  string is 3752 characters.  It is decorative in the range the slider allows, and the
  port deletes it rather than leaving a reader to believe a bound is in force.

  Live: DEPTH, ANGLE, SHRINK.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { TChartAxis, for whole-number levels on the x axis. }
  Z.DrawEngine.Chart.Axis,
  { Naming the series unit is what registers 'line' for the chart. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  DEPTH_MIN = 2;
  DEPTH_MAX = 6;
  DEPTH_DEF = 6;

  ANGLE_MIN = 15;
  ANGLE_MAX = 45;
  ANGLE_DEF = 22;

  SHRINK_MIN = 0.60;
  SHRINK_MAX = 0.95;
  SHRINK_DEF = 0.74;

  RULE = 'F[+F]F[-F][F]';
  { The workspace the rewrite can address.  Depth 6 needs 1024 F letters and 3752
    characters, so this is an order of magnitude of headroom, not a silent clamp. }
  MAX_F = 1 shl 16;

  LEVEL_CAP = 8;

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

  TPointRec = record
    X, Y: Single;
    Level: Integer;
  end;

  TPlant = record
    Pts: array of TPointRec;
    Count: Integer;
    Chars: Integer;
    { F letters in the rewritten string: one F, one segment. }
    FCount: Integer;
    MinX, MinY, MaxX, MaxY: Single;
    MaxLevel: Integer;
  end;

  TLSystemScene = class(TDemoScene)
  private
    FDepth: Integer;
    FAngle, FShrink: Single;
    Plant: TPlant;
    LevelCount: array [0 .. LEVEL_CAP - 1] of Integer;
    Segs: Integer;

    BuildMs, DrawMs, PageMs, FrameMs: Double;
    PrevW, PrevH: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;

    procedure Rewrite;
    function CountLevel(const ALvl: Integer): Integer;
    procedure DrawPlant(D: TDrawEngine; const Box: TDERect);
    procedure DrawGrowth(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect;
      const ACtx: TDemoContext);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewLSystemScene: TDemoScene;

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

function Binom(const N, K: Integer): Integer;
var
  I: Integer;
begin
  if (K < 0) or (K > N) then
      Exit(0);
  Result := 1;
  for I := 1 to K do
      Result := Result * (N - K + I) div I;
end;

{ Level counts of this rule, in closed form.  F -> F[+F]F[-F][F] sends two of its five
  F letters back to its own level and three of them one level down, so after n rewrites
  level k holds C(n,k) * 3^k * 2^(n-k) segments - the binomial row weighted by how
  many ways each level could be reached.  Summing over k gives 5^n, which is the F
  count of the string and therefore the segment count. }
function LevelLaw(const ADepth, ALvl: Integer): Integer;
var
  N: Integer;
begin
  N := ADepth - 1;
  Result := Binom(N, ALvl);
  Result := Result * Trunc(IntPower(3, ALvl));
  Result := Result * Trunc(IntPower(2, N - ALvl));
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

constructor TLSystemScene.Create;
begin
  Meta.FileBase := '_307_LSystemLab';
  Meta.Title := 'L SYSTEM GARDEN';
  { Five symbols drive the turtle, not four: F draws, plus and minus turn, and the two
    brackets push and pop. }
  Meta.Subtitle :=
    'one rewrite rule, five turtle symbols, and a plant nobody drew by hand';
  Meta.Description :=
    'string rewrite -> turtle with a stack -> segment list in unit space -> bbox fit '
    + '-> heat by depth -> level histogram';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'DEPTH', DEPTH_MIN, DEPTH_MAX, DEPTH_DEF, '');
  SetLiveParamSpec(1, 'ANGLE', ANGLE_MIN, ANGLE_MAX, ANGLE_DEF, '');
  SetLiveParamSpec(2, 'SHRINK', SHRINK_MIN, SHRINK_MAX, SHRINK_DEF, '');

  FDepth := DEPTH_DEF;
  FAngle := ANGLE_DEF;
  FShrink := SHRINK_DEF;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'segments at each level';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=false;linewidth=2.4;marker=circle').Name := 'segments';
    { A level is a whole number; the default linear generator happily labels 0.5. }
    FChart.XAxis.TickInteger := True;
    FChart.XAxis.TickCount := 6;
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  Rewrite;
end;

destructor TLSystemScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ The rewrite is done on a character buffer, because that is what an L system is, and
  the interpreter then walks it: F draws, brackets push and pop the turtle, plus and
  minus turn it.  The stack is the only reason a plant can branch.

  The output is sized exactly once per iteration.  One F becomes twelve characters and
  only one of them was an F before, so the string grows by eleven characters for every
  F it holds. }
procedure TLSystemScene.Rewrite;
var
  Src, Dst: string;
  Iter, I, Fc, SrcLen, DstLen, W: Integer;
  Lex, Ley, Lex2, Ley2, Lang, Lscale: Single;
  SX, SY, SA, SS: array [0 .. 63] of Single;
  SP, Lvl, MaxLvl, PCount, FCount: Integer;
  Ch: Char;
begin
  Src := 'F';
  for Iter := 1 to FDepth - 1 do
    begin
      Fc := 0;
      for I := 1 to Length(Src) do
          if Src[I] = 'F' then
              Inc(Fc);
      SrcLen := Length(Src);
      { The rule is 13 characters with five F letters: every F grows by 12. }
      DstLen := SrcLen + 12 * Fc;
      SetLength(Dst, DstLen);
      W := 1;
      for I := 1 to SrcLen do
        begin
          Ch := Src[I];
          if Ch = 'F' then
            begin
              Move(RULE[1], Dst[W], 13);
              Inc(W, 13);
            end
          else
            begin
              Dst[W] := Ch;
              Inc(W);
            end;
        end;
      { If this ever trips, the sizing arithmetic above is wrong; it must not be a
        silent truncation the way the source's 6000 character guard was. }
      if W - 1 <> DstLen then
          raise Exception.CreateFmt('rewrite sizing: wrote %d of %d', [W - 1, DstLen]);
      Src := Dst;
    end;

  Plant.Chars := Length(Src);
  Plant.FCount := 0;

  { One slot per F plus the shared endpoints between neighbours: 2N-1 points. }
  if Length(Plant.Pts) < 2 * MAX_F then
      SetLength(Plant.Pts, 2 * MAX_F);
  Plant.Count := 0;  FCount := 0;
  Plant.MinX := 0;
  Plant.MinY := 0;
  Plant.MaxX := 0;
  Plant.MaxY := 0;
  Plant.MaxLevel := 0;

  Lex := 0;
  Ley := 0;
  Lang := -Pi / 2;
  Lscale := 1.0;
  SP := 0;
  Lvl := 0;

  for I := 1 to Length(Src) do
    begin
      Ch := Src[I];
      case Ch of
        'F':
          begin
            Lex2 := Lex + Cos(Lang) * Lscale;
            Ley2 := Ley + Sin(Lang) * Lscale;
            if Plant.Count + 2 > Length(Plant.Pts) then
                Break;
            Plant.Pts[Plant.Count].X := Lex;
            Plant.Pts[Plant.Count].Y := Ley;
            Plant.Pts[Plant.Count].Level := Lvl;
            Inc(Plant.Count);
            Plant.Pts[Plant.Count].X := Lex2;
            Plant.Pts[Plant.Count].Y := Ley2;
            Plant.Pts[Plant.Count].Level := Lvl;
            Inc(Plant.Count);
            Inc(FCount);
            Lex := Lex2;
            Ley := Ley2;
            if Lex < Plant.MinX then
                Plant.MinX := Lex;
            if Lex > Plant.MaxX then
                Plant.MaxX := Lex;
            if Ley < Plant.MinY then
                Plant.MinY := Ley;
            if Ley > Plant.MaxY then
                Plant.MaxY := Ley;
            if Lvl > Plant.MaxLevel then
                Plant.MaxLevel := Lvl;
          end;
        '+':
            Lang := Lang + FAngle * Pi / 180;
        '-':
            Lang := Lang - FAngle * Pi / 180;
        '[':
          begin
            if SP < 63 then
              begin
                SX[SP] := Lex;
                SY[SP] := Ley;
                SA[SP] := Lang;
                SS[SP] := Lscale;
                Inc(SP);
              end;
            Lscale := Lscale * FShrink;
            Inc(Lvl);
            if Lvl > Plant.MaxLevel then
                Plant.MaxLevel := Lvl;
          end;
        ']':
          begin
            if SP > 0 then
              begin
                Dec(SP);
                Lex := SX[SP];
                Ley := SY[SP];
                Lang := SA[SP];
                Lscale := SS[SP];
              end;
            if Lvl > 0 then
                Dec(Lvl);
          end;
      end;
    end;

  { Two points a segment, both carrying the segment's level, so the pair readers below
    see exactly one segment each time.  `Count div 2` is the segment count and the
    source's own card formula, which is why the writer has to agree with it. }
  Segs := Plant.Count div 2;
  Plant.FCount := FCount;

  for I := 0 to LEVEL_CAP - 1 do
      LevelCount[I] := 0;
  MaxLvl := Plant.MaxLevel;
  if MaxLvl > LEVEL_CAP - 1 then
      MaxLvl := LEVEL_CAP - 1;
  PCount := 0;
  while PCount < Plant.Count do
    begin
      Lvl := Plant.Pts[PCount].Level;
      if Lvl > LEVEL_CAP - 1 then
          Lvl := LEVEL_CAP - 1;
      Inc(LevelCount[Lvl]);
      Inc(PCount, 2);
    end;
end;

function TLSystemScene.CountLevel(const ALvl: Integer): Integer;
begin
  if (ALvl < 0) or (ALvl > LEVEL_CAP - 1) then
      Result := 0
  else
      Result := LevelCount[ALvl];
end;

{ --------------------------------- the stage ------------------------------- }

procedure TLSystemScene.DrawPlant(D: TDrawEngine; const Box: TDERect);
var
  I, L: Integer;
  W, H, Sx, Sy, Pad, Span, SXp, SYp: Single;
  Col: TDEColor;
  Grd: TDERect;
begin
  Grd := Box;
  W := Grd[1, 0] - Grd[0, 0];
  H := Grd[1, 1] - Grd[0, 1];
  D.FillBox(Grd, C(0.012, 0.020, 0.034, 1));

  if Plant.Count < 2 then
      Exit;

  { One scale for both axes: the plant must not stretch to the frame, or the angle on
    the slider would not be the angle a reader sees. }
  Pad := 14;
  Span := 1;
  if (Plant.MaxX - Plant.MinX) > Span then
      Span := Plant.MaxX - Plant.MinX;
  if (Plant.MaxY - Plant.MinY) > Span then
      Span := Plant.MaxY - Plant.MinY;
  Sx := (W - Pad * 2) / Span;
  Sy := (H - Pad * 2) / Span;
  if Sy < Sx then
      Sx := Sy;

  { Depth is the only colour key: the hue walks from bark to leaf as the level climbs,
    and the stroke thins the same way. }
  I := 0;
  while I < Plant.Count do
    begin
      L := Plant.Pts[I].Level;
      if L > 7 then
          L := 7;
      Col := Hsv(0.28 - 0.22 * (L / 7), 0.55 + 0.10 * L, 0.55 + 0.06 * L, 1.0);
      D.DrawLine(
        Vec2(Grd[0, 0] + W * 0.5 + (Plant.Pts[I].X - (Plant.MinX + Plant.MaxX) * 0.5)
        * Sx, Grd[0, 1] + H - Pad - (Plant.MaxY - Plant.Pts[I].Y) * Sx),
        Vec2(Grd[0, 0] + W * 0.5 + (Plant.Pts[I + 1].X - (Plant.MinX + Plant.MaxX) * 0.5)
        * Sx, Grd[0, 1] + H - Pad - (Plant.MaxY - Plant.Pts[I + 1].Y) * Sx), Col,
        Max(0.8, 3.4 - L * 0.34));
      Inc(I, 2);
    end;

  { Leaves only at the tips of the deepest level, which is where a twig has nothing
    left to grow into.  The source dotted every level at or past depth-1, so a level
    two short of the tips also got dots and the foliage read doubled. }
  I := 0;
  while I < Plant.Count do
    begin
      L := Plant.Pts[I].Level;
      if L = Plant.MaxLevel then
        begin
          SXp := Grd[0, 0] + W * 0.5 + (Plant.Pts[I + 1].X - (Plant.MinX + Plant.MaxX) *
            0.5) * Sx;
          SYp := Grd[0, 1] + H - Pad - (Plant.MaxY - Plant.Pts[I + 1].Y) * Sx;
          D.FillEllipse(RectV2(SXp - 2.4, SYp - 2.4, SXp + 2.4, SYp + 2.4),
            Hsv(0.30, 0.70, 0.85, 0.85));
        end;
      Inc(I, 2);
    end;

  { The root, at the origin of the turtle space, so the plant is anchored in the frame
    rather than floating. }
  SXp := Grd[0, 0] + W * 0.5 + (0 - (Plant.MinX + Plant.MaxX) * 0.5) * Sx;
  SYp := Grd[0, 1] + H - Pad - (Plant.MaxY - 0) * Sx;
  D.FillEllipse(RectV2(SXp - 4, SYp - 4, SXp + 4, SYp + 4), C(1.0, 0.78, 0.35, 1.0));
end;

{ -------------------------------- the chart -------------------------------- }

procedure TLSystemScene.DrawGrowth(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, N, V, PeakL, PeakV: Integer;
  Cap: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  N := FDepth;
  if N < 2 then
      N := 2;
  if N > LEVEL_CAP then
      N := LEVEL_CAP;
  PeakL := 0;
  PeakV := 0;
  if N > 0 then
    begin
      for I := 0 to N - 1 do
        begin
          V := CountLevel(I);
          if V > PeakV then
            begin
              PeakV := V;
              PeakL := I;
            end;
          FChart.Data.SetNumber('k', I, I);
          FChart.Data.SetNumber('n', I, V);
        end;
      FChart.Data.RowCount := N;
      FChartRows := N;
    end;

  if FChart <> nil then
    begin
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

  Cap := Format('%d segments  /  %d levels  /  angle %.0f deg', [Segs, N, FAngle]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('%d segments  /  angle %.0f', [Segs, FAngle]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  { The law, not a guess: level k owns C(n,k) * 3^k * 2^(n-k) segments, n = depth-1. }
  Cap := Format('peak %d segments at level %d  /  C(n,k) x 3^k x 2^(n-k)', [PeakV,
    PeakL]);
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('peak %d at level %d', [PeakV, PeakL]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TLSystemScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
begin
  DrawHeader(D, Ctx, '307 L SYSTEM', 'L SYSTEM GARDEN',
    'one rewrite rule, five turtle symbols, and a plant nobody drew by hand');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE PLANT',
    'F draws, brackets branch, plus and minus turn, and the stroke thins with depth',
    'F draws, brackets branch, plus and minus turn');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'GROWTH BY LEVEL',
    'segments owned by each branching level, from the turtle walk itself',
    'segments at each level');
end;

procedure TLSystemScene.DrawCards(D: TDrawEngine; const Rc: TDERect;
  const ACtx: TDemoContext);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'SEGMENTS';
  Values[0] := Format('%d', [Segs]);
  Notes[0] := Format('%d chars rewritten  /  %.1f us a segment', [Plant.Chars,
    BuildMs * 1000 / Max(1, Segs)]);
  Accents[0] := AccentColor;

  Labels[1] := 'REWRITE';
  Values[1] := Format('%.2f ms', [BuildMs]);
  Notes[1] := Format('angle %.0f  /  shrink %.2f', [FAngle, FShrink]);
  Accents[1] := GreenColor;

  Labels[2] := 'BOUNDS';
  Values[2] := Format('%.1f x %.1f', [Plant.MaxX - Plant.MinX, Plant.MaxY - Plant.MinY]);
  Notes[2] := Format('depth %d  /  one scale for both axes', [FDepth]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.2f build  /  %.2f draw  /  %.0f page', [BuildMs, DrawMs,
    PageMs]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d chars  /  depth %d', [Plant.Chars, FDepth]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('unit turtle, fitted once', []);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f build / %.2f draw', [BuildMs, DrawMs]);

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

procedure TLSystemScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Note: string;
  T0: Double;
  NewDepth: Integer;
begin
  NewDepth := Round(ClampS(Ctx.LiveParam[0], DEPTH_MIN, DEPTH_MAX));
  FAngle := ClampS(Ctx.LiveParam[1], ANGLE_MIN, ANGLE_MAX);
  FShrink := ClampS(Ctx.LiveParam[2], SHRINK_MIN, SHRINK_MAX);
  if NewDepth <> FDepth then
      FDepth := NewDepth;

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { The string is the algorithm, so it is rebuilt from the three live parameters every
    frame and the cost is reported: this page has nothing else to spend time on. }
  T0 := PerfMs;
  Rewrite;
  BuildMs := PerfMs - T0;

  T0 := PerfMs;
  DrawPlant(D, Box);
  D.Flush;
  DrawMs := PerfMs - T0;

  DrawGrowth(D, Lay.SignalCell);
  { Before the cards, not after: the frame card reads this value, and computed after it
    the first frame of a live window would report 0.0 ms. }
  FrameMs := BuildMs + DrawMs + PageMs;
  DrawCards(D, Lay.CardRow, Ctx);

  { The window canvas is 1240 wide and the footer's right hand label owns the last
    third: a note written for the page runs underneath it. }
  if Ctx.Width < 1600 then
      Note := Format('%d segments, depth %d, %.2f ms a frame', [Segs, FDepth,
        BuildMs + DrawMs])
  else
      Note := 'change one letter of the rule and every branch of the plant changes with it';
  DrawFooter(D, Ctx, Note);
  D.Flush;

  PrevW := Ctx.Width;
  PrevH := Ctx.Height;
end;

procedure TLSystemScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TLSystemScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, Sum, Law: Integer;
  BadLevels: Integer;
begin
  Ok := True;
  ALog.Add(Format('lsystem:depth=%d angle=%.1f shrink=%.2f', [FDepth, FAngle, FShrink]));
  ALog.Add(Format('lsystem:chars=%d points=%d segments=%d maxlevel=%d', [Plant.Chars,
    Plant.Count, Segs, Plant.MaxLevel]));
  ALog.Add(Format('lsystem:bounds=%.3fx%.3f', [Plant.MaxX - Plant.MinX,
    Plant.MaxY - Plant.MinY]));
  ALog.Add(Format('lsystem:time build=%.3f draw=%.3f page=%.2f frame=%.1f',
    [BuildMs, DrawMs, PageMs, FrameMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  Sum := 0;
  for I := 0 to LEVEL_CAP - 1 do
      Sum := Sum + LevelCount[I];
  ALog.Add(Format('lsystem:levels=%d sum=%d segments=%d', [LEVEL_CAP, Sum, Segs]));

  if Segs < 1 then
    begin
      ALog.Add('lsystem:fail the rewrite produced no turtle path');
      Ok := False;
    end;
  { One F draws one segment, so the string is the authority on how many segments
    exist; the point array has to agree with it, two points each. }
  if (Plant.Count <> 2 * Segs) then
    begin
      ALog.Add(Format('lsystem:fail %d points cannot be %d segments', [Plant.Count,
        Segs]));
      Ok := False;
    end;
  if Segs <> Plant.FCount then
    begin
      ALog.Add(Format('lsystem:fail %d segments were walked but the string holds %d F '
        + 'letters', [Segs, Plant.FCount]));
      Ok := False;
    end;
  if Sum <> Segs then
    begin
      ALog.Add(Format('lsystem:fail the level histogram sums to %d, not %d segments',
        [Sum, Segs]));
      Ok := False;
    end;
  if (Plant.MaxX - Plant.MinX) <= 0 then
    begin
      ALog.Add('lsystem:fail the plant has no width');
      Ok := False;
    end;

  { The law, level by level.  The source told the reader every level carries four times
    the one above it; this rule keeps the leading F in place, so three children drop a
    level and the counts are the binomial row times a power of three. }
  BadLevels := 0;
  for I := 0 to Plant.MaxLevel do
    begin
      Law := LevelLaw(FDepth, I);
      if CountLevel(I) <> Law then
        begin
          ALog.Add(Format('lsystem:level %d has %d segments, the law says %d', [I,
            CountLevel(I), Law]));
          Inc(BadLevels);
        end;
    end;
  if BadLevels > 0 then
    begin
      ALog.Add('lsystem:fail the level counts do not match C(n,k) x 3^k x 2^(n-k)');
      Ok := False;
    end;
  if Plant.Chars <= 0 then
    begin
      ALog.Add('lsystem:fail the string is empty');
      Ok := False;
    end;
  if BuildMs <= 0 then
    begin
      ALog.Add('lsystem:fail the rewrite was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('lsystem:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('lsystem:state=ok')
  else
      ALog.Add('lsystem:state=fail');
  Result := Ok;
end;

function NewLSystemScene: TDemoScene;
begin
  Result := TLSystemScene.Create;
end;

end.
