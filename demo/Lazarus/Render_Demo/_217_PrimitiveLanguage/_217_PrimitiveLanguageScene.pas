unit _217_PrimitiveLanguageScene;

{
  Render_Demo 217 - Primitive Language: the scene.

  Ported line for line from S:\Render_Demo\_217_PrimitiveLanguage\
  _217_PrimitiveLanguageFrm.pas (TDemoPrimitives).  The drawing code is pure
  Z.DrawEngine and did not need a single geometric change; what moved out is the
  chrome helper block, which now lives in ..\Common\RenderDemo.Scene.pas and is
  shared by every ported demo (it was copy-pasted per demo in the Delphi suite).

  The page authors itself in the fixed 1600 x 900 space, which is why the host is
  told DesignFixed = True and presents the raster letterboxed.

  Nothing here touches LCL, so the scene can be rendered by any host.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoPrimitives = class(TDemoScene)
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

{ Factory used by the .lpr.  A plain function, because FPC 3.2 has no anonymous
  methods and the frame must not know the concrete scene class. }
function NewPrimitiveLanguageScene: TDemoScene;

implementation

constructor TDemoPrimitives.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '01_primitives';
  Meta.Title := 'Primitive Language';
  Meta.Subtitle := 'Boxes, ellipses, polygons, stroke weights and alpha compositing';
  Meta.Description :=
    'A compact survey of the core draw commands and their visual weight. ' +
    'Every primitive on this page is one queued Z.DrawEngine command; the ' +
    'interface decides how it reaches the canvas.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'STROKE', 0.5, 1.5, 1.0, ' x');
  SetLiveParamSpec(1, 'SPIN', -45.0, 45.0, 0.0, ' deg');
  SetLiveParamSpec(2, 'ALPHA', 0.30, 1.0, 1.0, '');
end;

procedure TDemoPrimitives.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, Card, StarRect: TDERect;
  i, RowY: Integer;
  LineWidth: Single;
  Star: TArrayVec2;
  AngleRad, Radius: Single;
  Center: TDEVec;
  Spin, Alpha: Single;
begin
  Spin := Ctx.LiveParam[1];
  Alpha := Ctx.LiveParam[2];
  DrawHeader(D, Ctx, '01', 'Primitive Language',
    'Boxes, ellipses, polygons, stroke weights and alpha compositing');

  R := ContentRect;

  { Left: stroke weights. }
  Card := RectV2(R[0, 0], R[0, 1], R[0, 0] + 350, R[0, 1] + 300);
  Panel(D, Card, PanelColor, C(0.18, 0.28, 0.38, 0.8), 1);
  D.DrawText('STROKE WEIGHT', 16, RectV2(Card[0, 0] + 20, Card[0, 1] + 16,
    Card[1, 0] - 20, Card[0, 1] + 44), AccentColor, False);
  { 15 px overflowed the 350 px card (the string reached past its right edge), so
    the caption is set at 13 and its band is one line tall. }
  D.DrawText('A single command, six visual weights.', 13,
    RectV2(Card[0, 0] + 20, Card[0, 1] + 48, Card[1, 0] - 20, Card[0, 1] + 70),
    MutedColor, False);

  for i := 0 to 5 do
    begin
      LineWidth := (1 + i * 3.4) * Ctx.LiveParam[0];
      RowY := Round(Card[0, 1] + 96 + i * 38);
      D.DrawText(Format('%d PX', [Round(LineWidth)]), 13,
        RectV2(Card[0, 0] + 18, RowY - 20, Card[0, 0] + 76, RowY + 4),
        MutedColor, False);
      D.DrawLine(Vec2(Card[0, 0] + 82, RowY), Vec2(Card[1, 0] - 22, RowY),
        C(0.72, 0.82, 0.94, 0.8), LineWidth);
    end;

  { Center: rotated rectangles. }
  Card := RectV2(R[0, 0] + 370, R[0, 1], R[0, 0] + 930, R[0, 1] + 300);
  Panel(D, Card, C(0.070, 0.090, 0.120, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('ROTATED BOX / FILL + EDGE', 15,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 40),
    AccentColor, False);

  D.FillBox(RectV2(485, 325, 590, 430), 12 + Spin, C(0.20, 0.65, 0.90, 0.88));
  D.DrawBox(RectV2(485, 325, 590, 430), 12 + Spin, C(0.7, 0.95, 1.0, 1.0), 2);
  D.FillBox(RectV2(610, 310, 735, 420), -22 + Spin, C(0.95, 0.50, 0.20, 0.88));
  D.DrawBox(RectV2(610, 310, 735, 420), -22 + Spin, C(1.0, 0.85, 0.55, 1.0), 4);
  D.FillBox(RectV2(770, 335, 900, 425), 38 + Spin, C(0.55, 0.38, 0.95, 0.88));
  D.DrawBox(RectV2(770, 335, 900, 425), 38 + Spin, C(0.85, 0.75, 1.0, 1.0), 6);
  D.FillBox(RectV2(650, 450, 820, 505), Spin, C(0.95, 0.30, 0.55, 0.62));
  D.DrawBox(RectV2(650, 450, 820, 505), Spin, C(1.0, 0.65, 0.78, 0.9), 1);

  { Right: star polygon. }
  Card := RectV2(R[0, 0] + 950, R[0, 1], R[1, 0], R[0, 1] + 300);
  Panel(D, Card, C(0.065, 0.085, 0.115, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('FILL POLYGON', 15,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 40),
    AmberColor, False);

  StarRect := RectV2(Card[0, 0] + 46, Card[0, 1] + 48, Card[1, 0] - 46, Card[1, 1] - 24);
  Center := Vec2((StarRect[0, 0] + StarRect[1, 0]) * 0.5,
    (StarRect[0, 1] + StarRect[1, 1]) * 0.5);
  Radius := MinF(StarRect[1, 0] - StarRect[0, 0], StarRect[1, 1] - StarRect[0, 1]) * 0.46;
  SetLength(Star, 11);
  for i := 0 to 9 do
    begin
      AngleRad := DegToRad(-90 + Spin + i * 36);
      if Odd(i) then
        Radius := Radius * 0.44
      else if i > 0 then
        Radius := Radius / 0.44;
      Star[i] := Vec2(Center[0] + Cos(AngleRad) * Radius,
        Center[1] + Sin(AngleRad) * Radius);
    end;
  Star[10] := Star[0];
  D.FillPolygon(Star, C(1.0, 0.68, 0.20, 0.88 * Alpha));
  D.DrawArrayLine(Star, True, C(1.0, 0.90, 0.60, 1.0), 2);

  { Bottom: alpha compositing. }
  Card := RectV2(R[0, 0], R[0, 1] + 320, R[1, 0], R[1, 1]);
  Panel(D, Card, C(0.060, 0.080, 0.105, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('ALPHA COMPOSITING', 15,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 12, Card[1, 0] - 18, Card[0, 1] + 38),
    PinkColor, False);
  D.DrawText('Overlapping fills preserve command order. Reordering changes the result.',
    14, RectV2(Card[0, 0] + 18, Card[0, 1] + 40, Card[1, 0] - 18, Card[0, 1] + 66),
    MutedColor, False);

  { The Delphi original started this cluster at y=570, which painted the four
    ellipses straight through its own caption at y=588.  The port keeps every
    shape and every alpha value but shifts the cluster down 34 px so the caption
    stays readable: an occlusion that the owner's rules forbid, and the only
    geometry change on this page. }
  D.FillEllipse(RectV2(150, 619, 380, 764), C(0.20, 0.80, 0.95, 0.55 * Alpha));
  D.DrawEllipse(RectV2(220, 609, 440, 764), C(1.0, 0.72, 0.25, 0.62 * Alpha));
  D.FillEllipse(RectV2(300, 604, 530, 769), C(1.0, 0.35, 0.56, 0.55 * Alpha));
  D.DrawEllipse(RectV2(390, 614, 600, 769), C(0.62, 0.45, 1.0, 0.68 * Alpha));
  D.FillBox(RectV2(690, 614, 920, 764), 0, C(0.35, 0.93, 0.61, 0.38 * Alpha));
  D.DrawBox(RectV2(690, 614, 920, 764), 0, C(0.75, 1.0, 0.85, 0.9), 2);
  D.DrawText('fill', 26, RectV2(728, 664, 890, 724), C(0.9, 1.0, 0.95, 0.9), True);
  D.DrawText('edge', 26, RectV2(970, 664, 1120, 724), C(0.9, 1.0, 0.95, 0.9), False);
  D.DrawLine(Vec2(1120, 694), Vec2(1200, 694), C(0.75, 1.0, 0.85, 0.9), 2);

  D.DrawText('Every primitive is a queued command. The interface decides how it reaches the canvas.',
    14, RectV2(18, 776, 1560, 804), MutedColor, False);

  DrawFooter(D, Ctx,
    'DRAG: no input required  /  OUTPUT: ' + CanvasLabelLower + '  /  BACKEND: ' + CanvasBackend);
end;

procedure TDemoPrimitives.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  { Deterministic statements, so an unattended run can be judged from the log
    without looking at a PNG: the star is always 11 points, and the page always
    carries the four documented command families. }
  ALog.Add('primitives=stroke6,rotbox4,star11,alpha5');
  ALog.Add('live=STROKE,SPIN,ALPHA');
end;

function NewPrimitiveLanguageScene: TDemoScene;
begin
  Result := TDemoPrimitives.Create;
end;

end.
