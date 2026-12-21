unit _219_VectorPathsScene;

{
  Render_Demo 219 - Vector Paths: the scene.

  Ported from S:\Render_Demo\_219_VectorPaths\_219_VectorPathsFrm.pas
  (TDemoVectorPaths).  Geometry, point counts and colours are the original ones.

  The page is a path-language study: a 220 point Archimedean spiral drawn with
  DrawArrayLine, an 11 point star via FillPolygon, and a 120 point wave that is
  stroked twice - once through DrawOutSideSmoothArrayLine (the wide, rounded
  ribbon) and once through DrawArrayLine (the thin centre line).  That double
  stroke is the whole point of the demo, so both calls are kept.

  The footer names the real backend (OPENGL) instead of FMX.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoVectorPaths = class(TDemoScene)
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewVectorPathsScene: TDemoScene;

implementation

constructor TDemoVectorPaths.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '03_vector_paths';
  Meta.Title := 'Vector Paths';
  Meta.Subtitle := 'Polygons, spirals and a smoothed ribbon made from point arrays';
  Meta.Description := 'A path-language study built from FillPolygon and array-line commands.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPIRAL', 0.40, 1.60, 1.0, ' x');
  SetLiveParamSpec(1, 'STARSPIN', -180.0, 180.0, 0.0, ' deg');
  SetLiveParamSpec(2, 'WAVE', 0.0, 1.0, 0.50, '');
end;

procedure TDemoVectorPaths.Render(D: TDrawEngine; const Ctx: TDemoContext);
const
  CommandNames: array [0 .. 3] of string = ('ARRAY', 'POLYGON', 'SMOOTH', 'CLOSED');
  CommandNotes: array [0 .. 3] of string =
    ('point list', 'filled area', 'rounded stroke', 'first = last');
var
  R, Card, StarRect, RibbonRect: TDERect;
  i: Integer;
  Star, Spiral, Wave, Ribbon: TArrayVec2;
  Center, P: TDEVec;
  AngleRad, Radius, XStep: Single;
  T, ASpiral, AStar, AWave: Single;
begin
  T := Ctx.Time;
  ASpiral := Ctx.LiveParam[0];
  AStar := Ctx.LiveParam[1];
  AWave := Ctx.LiveParam[2];
  DrawHeader(D, Ctx, '03', 'Vector Paths',
    'Polygons, spirals and a smoothed ribbon made from point arrays');
  R := ContentRect;

  { Left card: an Archimedean-inspired spiral polyline. }
  Card := RectV2(62, 230, 560, 540);
  Panel(D, Card, PanelColor, C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('POLYLINE / SPIRAL', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 16, Card[1, 0] - 16, Card[0, 1] + 38),
    AccentColor, False);
  SetLength(Spiral, 220);
  Center := Vec2((Card[0, 0] + Card[1, 0]) * 0.5, (Card[0, 1] + Card[1, 1]) * 0.47);
  for i := 0 to High(Spiral) do
    begin
      AngleRad := i * 0.075 + Sin(T * 0.6) * 0.35 * AWave;
      Radius := (6 + i * 0.56) * ASpiral;
      Spiral[i] := Vec2(Center[0] + Cos(AngleRad) * Radius,
        Center[1] + Sin(AngleRad) * Radius);
    end;
  D.DrawArrayLine(Spiral, False, C(0.20, 0.80, 0.95, 0.88), 2.2);
  D.FillEllipse(RectV2(Center[0] - 7, Center[1] - 7, Center[0] + 7, Center[1] + 7),
    C(1.0, 0.72, 0.25, 0.95));

  { Center card: a filled star polygon and its edge. }
  Card := RectV2(580, 230, 1040, 540);
  Panel(D, Card, C(0.070, 0.090, 0.120, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('FILL + EDGE / STAR', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 16, Card[1, 0] - 16, Card[0, 1] + 38),
    AmberColor, False);
  StarRect := RectV2(Card[0, 0] + 30, Card[0, 1] + 58, Card[1, 0] - 30, Card[1, 1] - 26);
  Center := Vec2((StarRect[0, 0] + StarRect[1, 0]) * 0.5,
    (StarRect[0, 1] + StarRect[1, 1]) * 0.5);
  Radius := MinF(StarRect[1, 0] - StarRect[0, 0], StarRect[1, 1] - StarRect[0, 1]) * 0.44;
  SetLength(Star, 11);
  for i := 0 to 9 do
    begin
      AngleRad := DegToRad(-90 + i * 36 + AStar + Sin(T * 0.9) * 8.0);
      if Odd(i) then
        Radius := Radius * 0.44
      else if i > 0 then
        Radius := Radius / 0.44;
      Star[i] := Vec2(Center[0] + Cos(AngleRad) * Radius,
        Center[1] + Sin(AngleRad) * Radius);
    end;
  Star[10] := Star[0];
  D.FillPolygon(Star, C(0.96, 0.58, 0.18, 0.92));
  D.DrawArrayLine(Star, True, C(1.0, 0.90, 0.60, 1.0), 3);

  { Right card: a filled ribbon and a smooth center line. }
  Card := RectV2(1060, 230, R[1, 0], 540);
  Panel(D, Card, C(0.065, 0.085, 0.115, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('SMOOTH RIBBON', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 16, Card[1, 0] - 16, Card[0, 1] + 38),
    VioletColor, False);
  RibbonRect := RectV2(Card[0, 0] + 26, Card[0, 1] + 84, Card[1, 0] - 26, Card[1, 1] - 34);
  SetLength(Wave, 120);
  SetLength(Ribbon, 240);
  XStep := (RibbonRect[1, 0] - RibbonRect[0, 0]) / (Length(Wave) - 1);
  for i := 0 to High(Wave) do
    begin
      P[0] := RibbonRect[0, 0] + i * XStep;
      P[1] := RibbonRect[0, 1] + RectHeight(RibbonRect) * 0.5 +
        Sin(i * 0.11 + T * 1.6 + AWave * 3.0) * RectHeight(RibbonRect) * 0.18;
      Wave[i] := P;
      Ribbon[i] := P;
    end;
  for i := 0 to High(Wave) do
    begin
      P[0] := RibbonRect[1, 0] - i * XStep;
      P[1] := RibbonRect[0, 1] + RectHeight(RibbonRect) * 0.5 +
        Sin(i * 0.11 + 1.0 + T * 1.6 + AWave * 3.0) * RectHeight(RibbonRect) * 0.18;
      Ribbon[Length(Wave) + i] := P;
    end;
  D.FillPolygon(Ribbon, C(0.50, 0.30, 0.92, 0.38));
  { Both strokes stay: the wide rounded one is the ribbon outline, the thin one
    is the centre line the ribbon was built around. }
  D.DrawOutSideSmoothArrayLine(False, Wave, False, C(0.80, 0.68, 1.0, 0.95), 8);
  D.DrawArrayLine(Wave, False, C(0.20, 0.80, 0.95, 0.55), 1);

  { Bottom: path command notes and metrics. }
  Card := RectV2(62, 570, R[1, 0], R[1, 1]);
  Panel(D, Card, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('PATH COMMANDS / READ-ONLY OBSERVATIONS', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 36),
    GreenColor, False);

  for i := 0 to 3 do
    begin
      D.DrawText(CommandNames[i], 12,
        RectV2(Card[0, 0] + 24 + i * 350, Card[0, 1] + 48,
          Card[0, 0] + 220 + i * 350, Card[0, 1] + 66), MutedColor, False);
      D.DrawText(CommandNotes[i], 18,
        RectV2(Card[0, 0] + 24 + i * 350, Card[0, 1] + 72,
          Card[0, 0] + 300 + i * 350, Card[0, 1] + 104), InkColor, False);
    end;

  D.DrawText('The renderer stores commands; it does not store a retained scene graph.',
    11, RectV2(Card[0, 0] + 18, Card[1, 1] - 30, Card[1, 0] - 18, Card[1, 1] - 10),
    MutedColor, False);

  DrawFooter(D, Ctx,
    'LIVE PATH: spiral / star spin / wave  /  OUTPUT: ' + CanvasLabelLower);
end;

procedure TDemoVectorPaths.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  { Point counts are the demo's contract: 220 spiral samples, 11 star vertices
    (10 + the closing copy), 120 wave samples doubled into 240 ribbon points. }
  ALog.Add('points=spiral220,star11,wave120,ribbon240');
  ALog.Add('live=SPIRAL,STARSPIN,WAVE');
end;

function NewVectorPathsScene: TDemoScene;
begin
  Result := TDemoVectorPaths.Create;
end;

end.
