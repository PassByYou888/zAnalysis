unit _272_TspRouteLabScene;

{
  Render_Demo 272 - TSP Route Lab: the scene.

  Ported from S:\Render_Demo\_272_TspRouteLab\_272_TspRouteLabFrm.pas
  (TDemoTspLab).

  Cities are hash placed inside a unit square, so the same city count always
  gives exactly the same layout and the same tour - no clock, no random
  generator, the captures are reproducible.  Panel one draws the greedy nearest
  neighbour cycle thin and dim under the 2-opt cycle; panel two plots the tour
  length after every pass; panel three ranks the five worst hops that survived
  the local search.

  Z.Learn.TSP is used as is: NearestNeighborTour, TwoOptImprove (history out),
  TourLength and ValidateTour.  Only the picture is ported.

  Two host level corrections relative to the source:
    * panel geometry is derived from Ctx.Width, so the 1280 px window view does
      not clip the third panel;
    * stroked markers are gone (KB defect D3): 26 city dots are filled discs
      with a slightly larger dark disc underneath, which costs a fraction of a
      stroked ring and looks the same at this size.

  Live: CITIES, MAX PASSES.  Both are integers; the tour rebuilds only when one
  of them changes.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.Learn.Type_LIB, Z.Learn.TSP,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoTspLab = class(TDemoScene)
  private
    FCities: TSPPointArray;
    FTourNN, FTourOpt: TSPTour;
    FHistory: TSPDoubleArray;
    FLenNN, FLenOpt: Double;
    FPasses: Integer;
    FValid: Boolean;
    FCacheCount, FCachePasses: Integer;
    FInited: Boolean;
    FDrawMs: Double;
    procedure EnsureTours(Count, MaxPasses: Integer);
    procedure DrawFieldPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawHistoryPanel(D: TDrawEngine; const R: TDERect);
    procedure DrawFactsPanel(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTspRouteScene: TDemoScene;

implementation

const
  PANEL_TOP = 222;

function LabHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 13)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

{ Cities live in a unit square, hash placed: no clock, no random generator, so
  the same city count always gives the same layout and the same tour. }
procedure LabMakeCities(Count: Integer; out Cities: TSPPointArray);
var
  I: Integer;
begin
  SetLength(Cities, Count);
  for I := 0 to Count - 1 do
    begin
      Cities[I].X := 0.06 + 0.88 * LabHash(I, 17);
      Cities[I].Y := 0.06 + 0.88 * LabHash(I, 23);
      Cities[I].Name := 'C' + IntToStr(I);
    end;
end;

constructor TDemoTspLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '48_tsp_route_lab';
  Meta.Title := 'TSP Route Lab';
  Meta.Subtitle := 'nearest neighbour baseline, then 2-opt passes over the same cities';
  Meta.Description := 'Z.Learn.TSP: nearest neighbour tour, deterministic 2-opt improvement, validated permutation.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'CITIES', 12.0, 40.0, 26.0, '');
  SetLiveParamSpec(1, 'MAX PASSES', 1.0, 10.0, 6.0, '');
end;

procedure TDemoTspLab.EnsureTours(Count, MaxPasses: Integer);
var
  Cap: Integer;
begin
  if FInited and (Count = FCacheCount) and (MaxPasses = FCachePasses) then
      Exit;

  LabMakeCities(Count, FCities);
  NearestNeighborTour(FCities, 0, FTourNN);
  FLenNN := TourLength(FCities, FTourNN);

  { TwoOpt works on a copy so the greedy baseline stays intact for the picture. }
  SetLength(FTourOpt, Length(FTourNN));
  if Length(FTourNN) > 0 then
      Move(FTourNN[0], FTourOpt[0], Length(FTourNN) * SizeOf(Integer));
  Cap := MaxPasses;
  FLenOpt := TwoOptImprove(FCities, FTourOpt, Cap, FPasses, FHistory);
  FValid := ValidateTour(FTourOpt, Length(FCities));

  FCacheCount := Count;
  FCachePasses := MaxPasses;
  FInited := True;
end;

procedure TDemoTspLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  ColW, Gap, X: Single;
  Count, MaxPasses: Integer;
  Watch: Double;
begin
  Watch := PerfMs;
  Count := Round(Ctx.LiveParam[0]);
  MaxPasses := Round(Ctx.LiveParam[1]);
  EnsureTours(Count, MaxPasses);

  DrawHeader(D, Ctx, 'LEARNING  /  05', 'TSP Route Lab',
    'NearestNeighborTour baseline  /  TwoOptImprove passes  /  TourLength and ValidateTour');

  Gap := 16;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  X := 62;
  DrawFieldPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawHistoryPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));
  X := X + ColW + Gap;
  DrawFactsPanel(D, RectV2(X, PANEL_TOP, X + ColW, Ctx.Height - 92));

  FDrawMs := PerfMs - Watch;
  DrawFooter(D, Ctx, 'LIVE: city count / max passes   /   Z.Learn.TSP');
end;

procedure TDemoTspLab.DrawFieldPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  M: Single;
  I, J, K: Integer;
  P: TDEVec;
  SValid: string;
  W: Single;

  function Scr(const C: TSPPoint): TDEVec;
  begin
    Result := Vec2(Arena[0, 0] + 16 + C.X * M, Arena[0, 1] + 16 + C.Y * M);
  end;

begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 118);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'CITIES AND BOTH TOURS', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'faint = greedy, bright = after 2-opt', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  { One scale for both axes keeps the city geometry truthful: a unit square must
    stay square, otherwise every leg length in the picture is a lie. }
  M := Min(Arena[1, 0] - Arena[0, 0] - 32, Arena[1, 1] - Arena[0, 1] - 32);

  { Greedy baseline first, thin and dim, then the improved cycle on top. }
  for I := 0 to High(FTourNN) do
    begin
      J := FTourNN[I];
      K := FTourNN[(I + 1) mod Length(FTourNN)];
      D.DrawLine(Scr(FCities[J]), Scr(FCities[K]), C(0.95, 0.66, 0.28, 0.28), 1);
    end;
  for I := 0 to High(FTourOpt) do
    begin
      J := FTourOpt[I];
      K := FTourOpt[(I + 1) mod Length(FTourOpt)];
      D.DrawLine(Scr(FCities[J]), Scr(FCities[K]), C(0.35, 0.80, 0.95, 0.90), 2);
    end;

  for I := 0 to High(FCities) do
    begin
      P := Scr(FCities[I]);
      if I = 0 then
        begin
          { Depot: a filled square, the one marker that must not read as a city. }
          D.FillBox(RectV2(P[0] - 5, P[1] - 5, P[0] + 5, P[1] + 5),
            C(0.98, 0.55, 0.45, 1.0));
        end
      else
        begin
          D.FillEllipse(P, 4.6, C(0.05, 0.07, 0.09, 0.85));
          D.FillEllipse(P, 3.2, C(0.85, 0.90, 0.96, 1.0));
        end;
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 88, W,
    Format('%d cities  greedy %.1f  2-opt %.1f  gain %.1f %%',
    [Length(FCities), FLenNN, FLenOpt, (1 - FLenOpt / Max(0.0001, FLenNN)) * 100]),
    12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 62, W,
    'red square = depot, cycles start there', 11, MutedColor);
  if FValid then
      SValid := 'TRUE'
  else
      SValid := 'FALSE';
  TextAt(D, R[0, 0] + 18, R[1, 1] - 38, W, 'validate tour = ' + SValid, 11,
    C(0.42, 0.72, 0.90, 1.0));
end;

procedure TDemoTspLab.DrawHistoryPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  I: Integer;
  Pts: TArrayVec2;
  YLo, YHi, X0, Y0, Y1, V: Single;
  W: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 118);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'LENGTH PER PASS', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'tour length after every 2-opt pass', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  if Length(FHistory) = 0 then
    begin
      TextAt(D, Arena[0, 0] + 20, Arena[0, 1] + 30, W,
        'no pass was run', 12, MutedColor);
      Exit;
    end;

  YLo := FHistory[0];
  YHi := FHistory[0];
  for I := 0 to High(FHistory) do
    begin
      if FHistory[I] < YLo then
          YLo := FHistory[I];
      if FHistory[I] > YHi then
          YHi := FHistory[I];
    end;
  if YHi - YLo < 0.01 then
      YHi := YLo + 0.01;

  X0 := Arena[0, 0] + 40;
  Y0 := Arena[1, 1] - 70;
  Y1 := Arena[0, 1] + 40;
  SetLength(Pts, Length(FHistory));
  for I := 0 to High(FHistory) do
    begin
      V := (FHistory[I] - YLo) / (YHi - YLo);
      Pts[I] := Vec2(X0 + I * ((Arena[1, 0] - X0 - 30) / Max(1, High(FHistory))),
        Y0 - V * (Y0 - Y1));
    end;

  D.DrawLine(Vec2(Arena[0, 0] + 20, Y0), Vec2(Arena[1, 0] - 20, Y0),
    C(0.22, 0.30, 0.40, 1.0), 1);
  D.DrawLine(Vec2(Arena[0, 0] + 20, Y1), Vec2(Arena[1, 0] - 20, Y1),
    C(0.14, 0.20, 0.28, 1.0), 1);

  if Length(Pts) = 1 then
      D.FillEllipse(Pts[0], 4, C(0.35, 0.80, 0.95, 1.0))
  else
    begin
      D.DrawArrayLine(Pts, False, C(0.35, 0.80, 0.95, 0.95), 2);
      for I := 0 to High(Pts) do
          D.FillEllipse(Pts[I], 3.4, C(0.40, 0.88, 0.70, 1.0));
    end;

  TextAt(D, Arena[0, 0] + 20, Y1 - 22, 220, Format('%.1f', [YHi]), 10, MutedColor);
  TextAt(D, Arena[0, 0] + 20, Y0 + 8, 220, Format('%.1f', [YLo]), 10, MutedColor);
  TextAt(D, Arena[1, 0] - 150, Y0 + 8, 140, 'pass index', 10, MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    Format('passes = %d   start %.2f   end %.2f   gained %.2f',
    [FPasses, FHistory[0], FHistory[High(FHistory)],
    FHistory[0] - FHistory[High(FHistory)]]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'a pass with no improving swap stops early', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, W,
    '2-opt never lengthens: deltas are negative', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTspLab.DrawFactsPanel(D: TDrawEngine; const R: TDERect);
var
  Arena: TDERect;
  I, J, K: Integer;
  Legs: array [0 .. 4] of Double;
  LegA, LegB: array [0 .. 4] of Integer;
  MaxLeg: Integer;
  TmpLeg: Double;
  Slot, TmpA, TmpB: Integer;
  LegW, BarMax: Single;
  BaseY: Single;
  W: Single;

  function LegLen(A, B: Integer): Double;
  begin
    Result := Sqrt(Sqr(FCities[A].X - FCities[B].X) + Sqr(FCities[A].Y -
      FCities[B].Y));
  end;

begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 118);
  W := R[1, 0] - R[0, 0] - 36;

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, W, 'LONGEST LEGS OF THE TOUR', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 42, W,
    'the five worst hops 2-opt could not remove', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  for I := 0 to 4 do
    begin
      Legs[I] := -1;
      LegA[I] := 0;
      LegB[I] := 0;
    end;
  for I := 0 to High(FTourOpt) do
    begin
      J := FTourOpt[I];
      K := FTourOpt[(I + 1) mod Length(FTourOpt)];
      { Keep the five largest legs in a tiny insertion table: n is at most 40,
        so this is cheaper and clearer than sorting the whole tour. }
      TmpLeg := LegLen(J, K);
      for Slot := 0 to 4 do
        if TmpLeg > Legs[Slot] then
          begin
            for MaxLeg := 3 downto Slot do
              begin
                Legs[MaxLeg + 1] := Legs[MaxLeg];
                LegA[MaxLeg + 1] := LegA[MaxLeg];
                LegB[MaxLeg + 1] := LegB[MaxLeg];
              end;
            Legs[Slot] := TmpLeg;
            LegA[Slot] := J;
            LegB[Slot] := K;
            Break;
          end;
    end;

  if Legs[0] <= 0 then
      TextAt(D, Arena[0, 0] + 20, Arena[0, 1] + 30, W, 'not enough cities for a tour',
        12, MutedColor)
  else
    begin
      { Bars are laid out from the arena width so five of them always fit the
        368 px window column as well as the 485 px page column. }
      BaseY := Arena[1, 1] - 52;
      BarMax := Min(130, (Arena[1, 1] - Arena[0, 1]) - 120);
      LegW := Min(60, (Arena[1, 0] - Arena[0, 0] - 56) / 5 - 12);
      for I := 0 to 4 do
        begin
          D.FillBox(RectV2(Arena[0, 0] + 28 + I * (LegW + 12),
            BaseY - Legs[I] / Legs[0] * BarMax, Arena[0, 0] + 28 + I * (LegW + 12) + LegW,
            BaseY), C(0.95, 0.55, 0.35, 0.55));
          TextAt(D, Arena[0, 0] + 22 + I * (LegW + 12),
            BaseY - Legs[I] / Legs[0] * BarMax - 22, LegW + 16,
            Format('%.2f', [Legs[I]]), 10, InkColor);
          TextAt(D, Arena[0, 0] + 22 + I * (LegW + 12), BaseY + 8, LegW + 16,
            Format('%d-%d', [LegA[I], LegB[I]]), 10, MutedColor);
        end;
      D.DrawLine(Vec2(Arena[0, 0] + 20, BaseY), Vec2(Arena[1, 0] - 20, BaseY),
        C(0.22, 0.30, 0.40, 1.0), 1);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, W,
    Format('mean leg = %.3f   longest = %.3f   cities = %d',
    [FLenOpt / Max(1, Length(FCities)), Legs[0], Length(FCities)]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, W,
    'long surviving legs are real constraints', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, W,
    'labels are city indices, depot is 0', 11, C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTspLab.Report(const ALog: TStrings);
begin
  ALog.Add(Format('tsp: cities=%d nn=%.2f opt=%.2f passes=%d valid=%s queue_ms=%.2f',
    [Length(FCities), FLenNN, FLenOpt, FPasses,
    BoolToStr(FValid, 'true', 'false'), FDrawMs]));
end;

function NewTspRouteScene: TDemoScene;
begin
  Result := TDemoTspLab.Create;
end;

end.
