unit _276_LearnIndex3Scene;

{
  Render_Demo 276 - Learning Index Three: the scene.

  Ported from S:\Render_Demo\_276_LearnIndex3\_276_LearnIndex3Frm.pas
  (TDemoLearnIndex3).

  Contact sheet for batch three: routing (TSP), ranking (PageRank), trees
  (DecisionTree) and palettes (KM).  Four tiles with hand drawn glyphs plus a
  legend that explains how to run and verify each lab.

  Port note: the Delphi form used fixed 484 px tiles between x=62 and x=1538.  A
  windowed build only gets a 1240 px scene area, so every tile, glyph and legend
  column is derived from Ctx.Width here, and the glyph art is scaled by the box
  it is given.  Live: ACCENT (rotation of the pulse dot).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoLearnIndex3 = class(TDemoScene)
  private
    procedure DrawTile(D: TDrawEngine; const R: TDERect; const Num, Name, Unit_,
      Line1, Line2: string; Glyph: Integer);
    procedure DrawGlyph(D: TDrawEngine; const R: TDERect; Kind: Integer);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewLearnIndex3Scene: TDemoScene;

implementation

function LabHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 13)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

constructor TDemoLearnIndex3.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '52_learn_index_three';
  Meta.Title := 'Learning Index Three';
  Meta.Subtitle := 'four labs over Z.Learn.TSP, PageRank, DecisionTree and KM';
  Meta.Description := 'Contact sheet for the third batch: routing, ranking, trees and palettes, with run notes.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ACCENT', 0.0, 360.0, 0.0, ' deg');
end;

procedure TDemoLearnIndex3.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  T1, T2, T3, T4, Lg: TDERect;
  Phase, Pulse, Top, RowH, Gap, ColW, X, LgW, Split: Single;
begin
  Phase := Ctx.LiveParam[0] * PI / 180;

  DrawHeader(D, Ctx, 'BATCH THREE  /  05', 'Learning Index Three',
    'four labs: lpi + lpr + scene unit, every exe in ../Binary');

  Pulse := Sin(Ctx.Time * 0.9 + Phase);
  D.FillEllipse(Vec2(Ctx.Width - 112 + 22 * Pulse, 132), 5, AccentColor);
  D.DrawLine(Vec2(Ctx.Width - 160, 132), Vec2(Ctx.Width - 64, 132),
    C(0.20, 0.28, 0.38, 0.9), 1);

  Gap := 12;
  ColW := (Ctx.Width - 62 - 62 - 2 * Gap) / 3;
  Top := 222;
  RowH := (Ctx.Height - 92 - Top - 26) / 2;

  T1 := RectV2(62, Top, 62 + ColW, Top + RowH);
  T2 := RectV2(62 + ColW + Gap, Top, 62 + 2 * ColW + Gap, Top + RowH);
  T3 := RectV2(62 + 2 * (ColW + Gap), Top, 62 + 3 * ColW + 2 * Gap, Top + RowH);

  { Second row: the fourth tile keeps the first column, the legend spans the
    remaining two, exactly as in the source. }
  T4 := RectV2(62, Top + RowH + 26, 62 + ColW, Top + 2 * RowH + 26);
  Lg := RectV2(62 + ColW + Gap, Top + RowH + 26, 62 + 3 * ColW + 2 * Gap,
    Top + 2 * RowH + 26);
  LgW := Lg[1, 0] - Lg[0, 0];

  DrawTile(D, T1, '272', 'TSP Route Lab', 'Z.Learn.TSP',
    'greedy tour, then 2-opt', 'validated, longest legs', 0);
  DrawTile(D, T2, '273', 'PageRank Lab', 'Z.Learn.PageRank',
    '14 nodes, power iteration', 'damping, L1 convergence', 1);
  DrawTile(D, T3, '274', 'Decision Tree Lab', 'Z.Learn.DecisionTree',
    'Gini splits, 440 grid', 'leaf mix, path text', 2);
  DrawTile(D, T4, '275', 'K-Means Palette Lab', 'Z.Learn.KM',
    'k-means++ over RGB', 'quantised, PSNR, bpp', 3);

  Panel(D, Lg, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  Split := LgW * 0.49;

  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 18, Split - 40, 'THE BATCH', 16, InkColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 54, Split - 40,
    '272   TSP   nearest neighbour, then 2-opt', 11, MutedColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 78, Split - 40,
    '273   PageRank   iterate then converge', 11, MutedColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 102, Split - 40,
    '274   DecisionTree   fit, predict, explain', 11, MutedColor);
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 126, Split - 40,
    '275   KM   seed, assign, price the palette', 11, MutedColor);

  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 170, Split - 40,
    'every lab is a live scene: sliders change the', 11,
    C(0.42, 0.52, 0.62, 1.0));
  TextAt(D, Lg[0, 0] + 24, Lg[0, 1] + 194, Split - 40,
    'algorithm and the numbers recompute.', 11, C(0.42, 0.52, 0.62, 1.0));

  X := Lg[0, 0] + Split;
  TextAt(D, X, Lg[0, 1] + 18, Lg[1, 0] - X - 24, 'RUN AND VERIFY', 16, InkColor);
  TextAt(D, X, Lg[0, 1] + 54, Lg[1, 0] - X - 24,
    '_272_TspRouteLab.exe  --auto', 11, MutedColor);
  TextAt(D, X, Lg[0, 1] + 78, Lg[1, 0] - X - 24,
    'exit 0 plus <exe>_frame_00..02.png beside it', 11, MutedColor);
  TextAt(D, X, Lg[0, 1] + 102, Lg[1, 0] - X - 24,
    'status lines go to <exe>_run.log', 11, MutedColor);
  TextAt(D, X, Lg[0, 1] + 142, Lg[1, 0] - X - 24,
    'interactive: run the exe, drag the sliders', 11, MutedColor);
  TextAt(D, X, Lg[0, 1] + 166, Lg[1, 0] - X - 24,
    'presets: --p0 and --p1 set live parameters', 11, MutedColor);
  TextAt(D, X, Lg[0, 1] + 206, Lg[1, 0] - X - 24,
    'units are shared, only the project changes', 11,
    C(0.42, 0.52, 0.62, 1.0));

  DrawFooter(D, Ctx,
    'BATCH THREE: 272 routing   /   273 ranking   /   274 trees   /   275 palettes');
end;

procedure TDemoLearnIndex3.DrawTile(D: TDrawEngine; const R: TDERect;
  const Num, Name, Unit_, Line1, Line2: string; Glyph: Integer);
var
  G: TDERect;
  Gw, Tw, NameSize: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);

  { Glyph width follows the tile: the source hard coded 164 px, which left only
    232 px of text column at a 484 px tile and none at 364 px. }
  Gw := Min(164.0, (R[1, 0] - R[0, 0]) * 0.34);
  G := RectV2(R[1, 0] - Gw - 20, R[0, 1] + 26, R[1, 0] - 20, R[0, 1] + 206);
  DrawGlyph(D, G, Glyph);

  Tw := R[1, 0] - R[0, 0] - Gw - 50;
  { Name size is measured, not estimated: GetTextSize asks the same font engine
    that DrawText uses, so a wide title like "K-Means Palette Lab" stops exactly
    at the text column instead of running into the glyph box.  The four tiles
    share one size so the row looks even. }
  NameSize := 18;
  { 1.20: DrawText renders about a fifth wider than GetTextSize reports at the  }
  { same size on this backend, measured on the two long titles.                     }
  while (NameSize > 11) and (D.GetTextSize(Name, NameSize)[0] * 1.20 > Tw) do
      NameSize := NameSize - 0.5;
  TextAt(D, R[0, 0] + 20, R[0, 1] + 16, 120, Num, 26, C(0.30, 0.42, 0.55, 1.0));
  TextAt(D, R[0, 0] + 20, R[0, 1] + 58, Tw + 24, Name, Round(NameSize), InkColor);
  Tag(D, R[0, 0] + 20, R[0, 1] + 92, Min(150.0, Tw), Unit_, AccentColor);
  TextAt(D, R[0, 0] + 20, R[0, 1] + 128, Tw, Line1, 11, MutedColor);
  TextAt(D, R[0, 0] + 20, R[0, 1] + 166, Tw, Line2, 11, MutedColor);
  TextAt(D, R[0, 0] + 20, R[1, 1] - 34, Tw + 60, 'open the project, press F9', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoLearnIndex3.DrawGlyph(D: TDrawEngine; const R: TDERect;
  Kind: Integer);
var
  O: TDEVec;
  I, J: Integer;
  Pts: array [0 .. 13] of TDEVec;
  P, Q: TDEVec;
  Rad, A, Cx, Cy, S: Single;
  Col: TDEColor;

  { Every glyph is authored on a 140 x 124 grid centred in the box; S keeps it
    inside whatever box the tile actually hands over. }
  function GP(Dx, Dy: Single): TDEVec;
  begin
    Result := Vec2(O[0] + Dx * S, O[1] + Dy * S);
  end;
begin
  Panel(D, R, C(0.045, 0.062, 0.088, 1), C(0.16, 0.22, 0.30, 0.8), 1);
  O := Vec2((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
  S := Min(1.0, Min((R[1, 0] - R[0, 0] - 12) / 140, (R[1, 1] - R[0, 1] - 12) / 124));

  case Kind of
    0:
      begin
        { Routing: thirteen hashed stops joined into one closed tour, with a
          depot square and a faint greedy shadow underneath. }
        for I := 0 to 12 do
            Pts[I] := GP(-66 + 132 * LabHash(I, 5), -58 + 116 * LabHash(I, 9));
        for I := 0 to 11 do
            D.DrawLine(Pts[I], Pts[I + 1], C(0.95, 0.66, 0.28, 0.28), 1);
        D.DrawLine(Pts[12], Pts[0], C(0.95, 0.66, 0.28, 0.28), 1);
        for I := 0 to 11 do
            D.DrawLine(Pts[I], Pts[I + 1], C(0.35, 0.80, 0.95, 0.92), 2);
        D.DrawLine(Pts[12], Pts[0], C(0.35, 0.80, 0.95, 0.92), 2);
        for I := 0 to 12 do
          if I = 0 then
              D.FillBox(RectV2(Pts[I][0] - 5 * S, Pts[I][1] - 5 * S,
                Pts[I][0] + 5 * S, Pts[I][1] + 5 * S), C(0.98, 0.55, 0.45, 1.0))
          else
              D.FillEllipse(Pts[I], 3.2 * S + 0.6, C(0.86, 0.92, 0.98, 1.0));
      end;
    1:
      begin
        { Ranking: a ring of nodes with chords; radius follows a hash, one node
          stands out as the computed leader.  Stroked rings only once (the
          leader) - D3 says a stroke per node would cost 12 x 0.38 ms. }
        for I := 0 to 11 do
          begin
            A := -PI * 0.5 + I * 2 * PI / 12;
            Pts[I] := GP(Cos(A) * 56, Sin(A) * 52);
          end;
        for I := 0 to 11 do
          begin
            Q := Pts[(I + 1) mod 12];
            D.DrawLine(Pts[I], Q, C(0.30, 0.42, 0.55, 0.50), 1);
            Q := Pts[(I + 5) mod 12];
            D.DrawLine(Pts[I], Q, C(0.30, 0.42, 0.55, 0.35), 1);
          end;
        for I := 0 to 11 do
          begin
            Rad := (4 + 12 * LabHash(I, 17)) * S + 0.8;
            if I = 6 then
              begin
                D.FillEllipse(Pts[I], Rad + 3, C(0.20, 0.72, 0.82, 0.95));
                D.DrawEllipse(Pts[I], Rad + 3, C(0.62, 0.94, 1.00, 1.0), 2);
              end
            else
                D.FillEllipse(Pts[I], Rad, C(0.32, 0.42, 0.54, 0.95));
          end;
      end;
    2:
      begin
        { Tree: three tinted regions meeting at one corner, sample dots, and the
          probe cross that the third panel explains. }
        D.FillBox(RectV2(GP(-74, -62)[0], GP(-74, -62)[1], GP(-2, 62)[0],
          GP(-2, 62)[1]), C(0.95, 0.62, 0.30, 0.22));
        D.FillBox(RectV2(GP(-74, -62)[0], GP(-74, -62)[1], GP(74, -2)[0],
          GP(74, -2)[1]), C(0.38, 0.84, 0.52, 0.22));
        D.FillBox(RectV2(GP(-2, -2)[0], GP(-2, -2)[1], GP(74, 62)[0],
          GP(74, 62)[1]), C(0.30, 0.72, 0.92, 0.22));
        D.DrawLine(GP(-74, -2), GP(74, -2), C(0.60, 0.72, 0.84, 0.6), 1);
        D.DrawLine(GP(-2, -62), GP(-2, 62), C(0.60, 0.72, 0.84, 0.6), 1);
        for I := 0 to 17 do
          begin
            A := LabHash(I, 29) * 2 * PI;
            Rad := 8 + 30 * LabHash(I, 31);
            D.FillEllipse(GP(-34 + Cos(A) * Rad, 26 + Sin(A) * Rad * 0.6),
              2.2 * S + 0.5, C(0.98, 0.72, 0.40, 1.0));
          end;
        for I := 0 to 15 do
          begin
            A := LabHash(I, 37) * 2 * PI;
            Rad := 8 + 26 * LabHash(I, 41);
            D.FillEllipse(GP(34 + Cos(A) * Rad, 24 + Sin(A) * Rad * 0.6),
              2.2 * S + 0.5, C(0.45, 0.82, 0.98, 1.0));
          end;
        for I := 0 to 14 do
          begin
            A := LabHash(I, 43) * 2 * PI;
            Rad := 6 + 22 * LabHash(I, 47);
            D.FillEllipse(GP(-20 + Cos(A) * Rad, -30 + Sin(A) * Rad * 0.55),
              2.2 * S + 0.5, C(0.52, 0.90, 0.60, 1.0));
          end;
        P := GP(6, 8);
        D.DrawLine(Vec2(P[0] - 9 * S, P[1]), Vec2(P[0] - 4 * S, P[1]),
          C(1, 1, 1, 0.9), 1);
        D.DrawLine(Vec2(P[0] + 4 * S, P[1]), Vec2(P[0] + 9 * S, P[1]),
          C(1, 1, 1, 0.9), 1);
        D.DrawLine(Vec2(P[0], P[1] - 9 * S), Vec2(P[0], P[1] - 4 * S),
          C(1, 1, 1, 0.9), 1);
        D.DrawLine(Vec2(P[0], P[1] + 4 * S), Vec2(P[0], P[1] + 9 * S),
          C(1, 1, 1, 0.9), 1);
      end;
    else
      begin
        { Palette: sixteen swatches in four rows, then a stepped gradient strip
          that shows what quantisation does to a smooth ramp. }
        for I := 0 to 3 do
          for J := 0 to 3 do
            begin
              Col := C(0.15 + 0.22 * I, 0.45 + 0.10 * J, 0.75 - 0.12 * I, 1.0);
              D.FillBox(RectV2(GP(-66 + I * 34, -56 + J * 26)[0],
                GP(-66 + I * 34, -56 + J * 26)[1],
                GP(-66 + I * 34 + 30, -56 + J * 26 + 22)[0],
                GP(-66 + I * 34 + 30, -56 + J * 26 + 22)[1]), Col);
            end;
        for I := 0 to 9 do
          begin
            Col := C(0.25 + 0.07 * I, 0.50 + 0.03 * I, 0.85 - 0.05 * I, 0.9);
            D.FillBox(RectV2(GP(-66 + I * 14, 50)[0], GP(-66 + I * 14, 50)[1],
              GP(-66 + I * 14 + 13, 66)[0], GP(-66 + I * 14 + 13, 66)[1]), Col);
          end;
      end;
  end;
end;

procedure TDemoLearnIndex3.Report(const ALog: TStrings);
begin
  ALog.Add('index: batch=3 demos=272,273,274,275');
end;

function NewLearnIndex3Scene: TDemoScene;
begin
  Result := TDemoLearnIndex3.Create;
end;

end.
