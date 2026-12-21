unit _224_DirectCompositeScene;

{
  Render_Demo 224 - Direct Composite: the scene.

  Ported from S:\Render_Demo\_224_DirectComposite\_224_DirectCompositeFrm.pas
  (TDemoOffscreenRTT).

  Geometry is kept verbatim: eight scan bands, three rotated slabs, three
  ellipses, a rotated frame outline and an eleven point star - all drawn as
  primitives, in one pass, with no texture and no bitmap of the subject.

  One claim had to change.  The Delphi page says "no frame bitmap" because FMX
  paints the TDrawEngine command list straight onto TPaintBox.Canvas.  FPC has no
  FMX presenter, so this port rasterizes the command list once into the page
  raster and the OpenGL control presents that raster.  Writing the old wording
  here would be a false statement about the running code, so the right hand
  pipeline card and the footer describe the path this executable actually takes.
  The subject - one command list, executed once per repaint - is unchanged.

  Live: ROTATE (degrees), SCALE, PULSE (star radius).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoDirectComposite = class(TDemoScene)
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewDirectCompositeScene: TDemoScene;

implementation

constructor TDemoDirectComposite.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '08_direct_composite';
  Meta.Title := 'Direct Composite';
  Meta.Subtitle := 'Layered primitives, one command list, executed once per repaint';
  Meta.Description :=
    'Overlapping fills, rotated boxes, ellipses and a star polygon in one direct command pass.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ROTATE', -180.0, 180.0, 0.0, ' deg');
  SetLiveParamSpec(1, 'SCALE', 0.50, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'PULSE', 0.20, 2.0, 1.0, ' x');
end;

procedure TDemoDirectComposite.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, LeftCard, RightCard, Bottom: TDERect;
  I, J: Integer;
  CX, CY, S, Fit, Pulse, AngleRad, Radius, A, B: Single;
  Star: TArrayVec2;
  T: Double;
begin
  T := Ctx.Time;
  S := Ctx.LiveParam[1];
  Pulse := Ctx.LiveParam[2];
  AngleRad := DegToRad(Ctx.LiveParam[0]);

  DrawHeader(D, Ctx, '08', 'Direct Composite',
    'One command list, rasterized once and presented by the ' + CanvasWord + ' canvas');
  R := ContentRect;

  { Left: the composition itself.  Every element below is one draw command. }
  LeftCard := RectV2(62, 230, 1000, 690);
  Panel(D, LeftCard, C(0.030, 0.045, 0.065, 1.0), C(0.18, 0.28, 0.38, 0.8), 1);

  { The scan bands start 24 px lower than the Delphi page: its first band ran
    at 258..263, straight through the caption strip at 242..262, so the rule
    looked like strikethrough across both captions. }
  for I := 0 to 7 do
    D.FillBox(RectV2(82, 282 + I * 45, 980, 282 + I * 45 + 22),
      C(0.035, 0.075, 0.105, 0.32));
  D.FillBox(RectV2(82, 282, 980, 287), C(0.12, 0.72, 0.88, 1.0));

  { The Delphi page let the composition bleed past its card and over its own
    caption, which at the raster text metrics used here buried the caption.  The
    subject is kept, drawn at 78 % around the card centre so it stays inside the
    card and clear of the caption strip. }
  Fit := 0.78 * S;
  CX := 531;
  { Centre lifted 8 px so the rotated purple slab - the only element whose
    rotation pushes it further than its un-rotated box - stays clear of the card
    border. }
  CY := 450;

  { Rotated slabs behind the main subject. }
  D.FillBox(RectV2(CX - 280 * Fit, CY - 150 * Fit, CX + 30 * Fit, CY + 155 * Fit),
    AngleRad - 18, C(0.12, 0.48, 0.72, 0.55));
  D.FillBox(RectV2(CX - 210 * Fit, CY - 190 * Fit, CX + 210 * Fit, CY + 120 * Fit),
    AngleRad + 8, C(0.86, 0.42, 0.18, 0.42));
  D.FillBox(RectV2(CX - 80 * Fit, CY + 120 * Fit, CX + 250 * Fit, CY + 250 * Fit),
    AngleRad - 28, C(0.44, 0.26, 0.78, 0.48));

  D.FillEllipse(RectV2(CX - 300 * Fit, CY - 110 * Fit, CX - 40 * Fit, CY + 170 * Fit),
    C(0.15, 0.78, 0.92, 0.62));
  D.FillEllipse(RectV2(CX + 60 * Fit, CY - 145 * Fit, CX + 310 * Fit, CY + 140 * Fit),
    C(1.00, 0.55, 0.20, 0.58));
  D.FillEllipse(RectV2(CX - 40 * Fit, CY + 90 * Fit, CX + 230 * Fit, CY + 285 * Fit),
    C(0.72, 0.32, 0.92, 0.54));
  D.DrawEllipse(RectV2(CX - 300 * Fit, CY - 110 * Fit, CX + 310 * Fit, CY + 285 * Fit),
    C(0.55, 0.90, 1.0, 0.9));

  { The star is computed here and filled as one polygon, then outlined by the
    same point list - a closed line over the same buffer. }
  SetLength(Star, 11);
  Radius := 150 * Fit * Pulse;
  for J := 0 to 9 do
    begin
      A := -Pi / 2 + AngleRad + J * Pi / 5;
      if Odd(J) then
          B := Radius * 0.44
      else
          B := Radius;
      Star[J] := Vec2(CX + Cos(A) * B, CY + Sin(A) * B);
    end;
  Star[10] := Star[0];
  D.FillPolygon(Star, C(1.0, 0.86, 0.28, 0.78));
  D.DrawArrayLine(Star, True, C(1.0, 0.96, 0.72, 0.96), 2);

  D.DrawText('DIRECT COMPOSITION', 12,
    RectV2(LeftCard[0, 0] + 22, LeftCard[0, 1] + 12,
      LeftCard[0, 0] + 260, LeftCard[0, 1] + 32), AccentColor, False);
  D.DrawText('FILLBOX / FILLELLIPSE / FILLPOLYGON', 12,
    RectV2(LeftCard[1, 0] - 360, LeftCard[0, 1] + 12,
      LeftCard[1, 0] - 22, LeftCard[0, 1] + 32), MutedColor, False);
  D.DrawText('NO SUBJECT BITMAP', 10,
    RectV2(LeftCard[0, 0] + 22, LeftCard[1, 1] - 28,
      LeftCard[1, 0] - 22, LeftCard[1, 1] - 10), GreenColor, False);

  { Right: the pipeline this executable really runs. }
  RightCard := RectV2(1030, 230, 1538, 690);
  Panel(D, RightCard, C(0.040, 0.055, 0.080, 1.0), C(0.18, 0.28, 0.38, 0.8), 1);
  D.DrawText('LIVE PIPELINE', 12,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 14,
      RightCard[1, 0] - 20, RightCard[0, 1] + 36), AccentColor, False);
  D.DrawText('1  Scene queues primitives', 15,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 52,
      RightCard[1, 0] - 20, RightCard[0, 1] + 74), InkColor, False);
  D.DrawText('2  TDrawEngine rasterizes the page', 15,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 92,
      RightCard[1, 0] - 20, RightCard[0, 1] + 114), C(0.44, 0.92, 1.0, 1.0), False);
  D.DrawText('3  Flush commits the command list', 15,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 132,
      RightCard[1, 0] - 20, RightCard[0, 1] + 154), InkColor, False);
  D.DrawText('4  OpenGL backend uploads the page', 15,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 172,
      RightCard[1, 0] - 20, RightCard[0, 1] + 194), C(0.44, 0.92, 1.0, 1.0), False);
  D.DrawText('5  LCL paints the window', 15,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 212,
      RightCard[1, 0] - 20, RightCard[0, 1] + 234), InkColor, False);

  D.DrawText('The scene never touches the window.', 13,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 274,
      RightCard[1, 0] - 20, RightCard[0, 1] + 294), MutedColor, False);
  D.DrawText('The page raster is the only surface.', 13,
    RectV2(RightCard[0, 0] + 20, RightCard[0, 1] + 296,
      RightCard[1, 0] - 20, RightCard[0, 1] + 316), MutedColor, False);
  D.DrawText('Every repaint runs the same pass.', 11,
    RectV2(RightCard[0, 0] + 20, RightCard[1, 1] - 58,
      RightCard[1, 0] - 20, RightCard[1, 1] - 36), C(1.0, 0.82, 0.38, 1.0), False);
  D.DrawText('One raster. One upload. No scene graph.', 10,
    RectV2(RightCard[0, 0] + 20, RightCard[1, 1] - 28,
      RightCard[1, 0] - 20, RightCard[1, 1] - 10), GreenColor, False);

  { Bottom: what the two ends of the pipeline are. }
  Bottom := RectV2(62, 710, R[1, 0], R[1, 1]);
  Panel(D, Bottom, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('PAGE', 13, RectV2(Bottom[0, 0] + 20, Bottom[0, 1] + 14,
    Bottom[0, 0] + 180, Bottom[0, 1] + 32), MutedColor, False);
  D.DrawText('1600 x 900', 22, RectV2(Bottom[0, 0] + 20, Bottom[0, 1] + 34,
    Bottom[0, 0] + 280, Bottom[0, 1] + 70), InkColor, False);
  { The label sits above its arrow, not on it: the Delphi page drew the 11 pt
    caption across the rule, which reads as strikethrough. }
  D.DrawLine(Vec2(Bottom[0, 0] + 330, Bottom[0, 1] + 54),
    Vec2(Bottom[0, 0] + 520, Bottom[0, 1] + 54), C(0.3, 0.8, 1.0, 1.0), 2);
  D.DrawText('TDrawEngine', 13, RectV2(Bottom[0, 0] + 350, Bottom[0, 1] + 16,
    Bottom[0, 0] + 510, Bottom[0, 1] + 34), AccentColor, False);
  D.DrawText(CanvasWordUpper + ' canvas', 22, RectV2(Bottom[0, 0] + 560, Bottom[0, 1] + 34,
    Bottom[0, 0] + 900, Bottom[0, 1] + 70), InkColor, False);

  DrawFooter(D, Ctx,
    'LIVE: rotate / scale / pulse  /  OUTPUT: page raster presented by OpenGL');
end;

procedure TDemoDirectComposite.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  ALog.Add('primitives=8 bands,3 rotated slabs,3 ellipses,1 frame,11pt star');
  ALog.Add('passes=1 per repaint');
  ALog.Add('live=ROTATE,SCALE,PULSE');
end;

function NewDirectCompositeScene: TDemoScene;
begin
  Result := TDemoDirectComposite.Create;
end;

end.
