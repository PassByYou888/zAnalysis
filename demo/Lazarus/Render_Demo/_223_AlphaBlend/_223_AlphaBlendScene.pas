unit _223_AlphaBlendScene;

{
  Render_Demo 223 - Alpha and Blend: the scene.

  Ported from S:\Render_Demo\_223_AlphaBlend\_223_AlphaBlendFrm.pas
  (TDemoAlphaBlend).

  What the page has to demonstrate, and what the port keeps:
    * source-over is a property of the draw command, not of the layout: the same
      translucent rectangles are laid over a 16 px checker so the blend result is
      readable without any texture;
    * four alpha steps (20/45/70/95 %) in fixed 140 x 180 boxes, 180 px apart;
    * a glass panel built from 18 gradient slices plus two ellipses - no bitmap;
    * the arithmetic is printed on the page, so the picture and the formula
      cannot drift apart.

  Live: ALPHA (global multiplier), SHIFT (horizontal offset of the layers),
  MOTION (phase amplitude).

  Layout correction against the Delphi page: its last three captions on the
  right card were stacked 12 px apart at 11 pt, which made the second and third
  lines overlap.  They are now 24 px apart and end 8 px above the card edge.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoAlphaBlend = class(TDemoScene)
  private
    procedure DrawChecker(D: TDrawEngine; const R: TDERect; Tile: Integer);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewAlphaBlendScene: TDemoScene;

implementation

const
  CHECKER_TILE = 16;
  ALPHA_VALUES: array [0 .. 3] of Single = (0.20, 0.45, 0.70, 0.95);
  ALPHA_LABELS: array [0 .. 3] of string = ('20%', '45%', '70%', '95%');

constructor TDemoAlphaBlend.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '07_alpha_blend';
  Meta.Title := 'Alpha and Blend';
  Meta.Subtitle := 'Source alpha is folded into the draw command, not into the scene layout';
  Meta.Description := 'A direct checker field, translucent boxes and glass layers.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ALPHA', 0.10, 1.50, 1.0, ' x');
  SetLiveParamSpec(1, 'SHIFT', -60.0, 60.0, 0.0, ' px');
  SetLiveParamSpec(2, 'MOTION', 0.0, 2.0, 1.0, ' x');
end;

procedure TDemoAlphaBlend.DrawChecker(D: TDrawEngine; const R: TDERect; Tile: Integer);
var
  X, Y, CW, CH: Integer;
  Col: TDEColor;
begin
  CW := Round((R[1, 0] - R[0, 0]) / Tile);
  CH := Round((R[1, 1] - R[0, 1]) / Tile);
  for Y := 0 to CH - 1 do
    for X := 0 to CW - 1 do
      begin
        if ((X + Y) and 1) = 1 then
            Col := C(0.105, 0.145, 0.180, 1.0)
        else
            Col := C(0.055, 0.085, 0.115, 1.0);
        { The half pixel overlap hides the seam that integer rounding would leave
          between neighbouring tiles. }
        D.FillBox(RectV2(R[0, 0] + X * Tile, R[0, 1] + Y * Tile,
          R[0, 0] + (X + 1) * Tile + 0.5, R[0, 1] + (Y + 1) * Tile + 0.5), Col);
      end;
end;

procedure TDemoAlphaBlend.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  LeftCard, RightCard, Bottom, R, Glass, Overlay: TDERect;
  I, J: Integer;
  T, AAlpha, AShift, AMotion, Phase, L, W: Single;
begin
  T := Ctx.Time;
  AAlpha := Ctx.LiveParam[0];
  AShift := Ctx.LiveParam[1];
  AMotion := Ctx.LiveParam[2];
  Phase := Sin(T * 1.1) * 12.0 * AMotion;

  DrawHeader(D, Ctx, '07', 'Alpha and Blend',
    'Source alpha is folded into the draw command, not into the scene layout');
  R := ContentRect;

  { ---------------------------- left card -------------------------------- }
  LeftCard := RectV2(62, 230, 860, 690);
  Panel(D, LeftCard, C(0.035, 0.050, 0.070, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  DrawChecker(D, LeftCard, CHECKER_TILE);
  D.DrawBox(LeftCard, C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('CHECKER FIELD / 16 PX TILES  /  DIRECT', 13,
    RectV2(LeftCard[0, 0] + 18, LeftCard[0, 1] + 14,
      LeftCard[1, 0] - 18, LeftCard[0, 1] + 34), AccentColor, False);

  for I := 0 to 3 do
    begin
      D.FillBox(RectV2(100 + I * 180 + AShift + Phase, 350,
        240 + I * 180 + AShift + Phase, 530),
        C(0.25, 0.70, 1.00, ALPHA_VALUES[I] * AAlpha));
      D.DrawBox(RectV2(100 + I * 180 + AShift + Phase, 350,
        240 + I * 180 + AShift + Phase, 530), C(0.55, 0.85, 1.0, 0.95), 1);
      D.DrawText(ALPHA_LABELS[I], 22,
        RectV2(100 + I * 180 + AShift + Phase, 540,
          240 + I * 180 + AShift + Phase, 580), InkColor, False);
      D.DrawText('ALPHA', 12,
        RectV2(100 + I * 180 + AShift + Phase, 586,
          240 + I * 180 + AShift + Phase, 604), MutedColor, False);
    end;

  { Three overlapping discs: the same alpha rule, applied to a round primitive.
    The Delphi page put them at 305/355, which already grazed its caption line;
    with the raster text metrics used here that became a real collision, so the
    cluster moved down 34 px - it now overlaps the translucent boxes, which is
    the blend case worth showing, instead of the title. }
  D.FillEllipse(Vec2(240 + AShift, 339 + Phase), 46, C(0.3, 0.9, 1.0, 0.55 * AAlpha));
  D.FillEllipse(Vec2(305 + AShift, 339 - Phase), 46, C(1.0, 0.55, 0.25, 0.55 * AAlpha));
  D.FillEllipse(Vec2(272 + AShift, 389), 46, C(0.75, 0.4, 1.0, 0.55 * AAlpha));

  { ---------------------------- right card ------------------------------- }
  { The three caption lines end 2 px above the panel border at 690, which reads as
    text sitting on the edge; the card grows 12 px and the captions keep their
    spacing, so the last line has real padding under it. }
  RightCard := RectV2(910, 230, 1538, 702);
  Panel(D, RightCard, C(0.045, 0.060, 0.085, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  DrawChecker(D, RightCard, CHECKER_TILE);
  D.DrawBox(RightCard, C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('TRANSPARENT GLASS / DIRECT COMPOSITE', 13,
    RectV2(RightCard[0, 0] + 18, RightCard[0, 1] + 14,
      RightCard[1, 0] - 18, RightCard[0, 1] + 34), AccentColor, False);

  Glass := RectV2(RightCard[0, 0] + 60 + AShift, RightCard[0, 1] + 62,
    RightCard[1, 0] - 60 + AShift, RightCard[0, 1] + 300);
  L := Glass[1, 0] - Glass[0, 0];
  W := L / 18;
  for J := 0 to 17 do
      D.FillBox(RectV2(Glass[0, 0] + J * W, Glass[0, 1],
        Glass[0, 0] + (J + 1) * W + 0.5, Glass[1, 1]),
        C(0.28, 0.72, 1.0, 0.10 + 0.35 * (1.0 - Abs(J - 8.5) / 9.0)));
  D.FillEllipse(RectV2(Glass[0, 0] + L * 0.35 - 62, Glass[0, 1] + 48,
    Glass[0, 0] + L * 0.35 + 62, Glass[0, 1] + 114), C(1.0, 0.74, 0.32, 0.55 * AAlpha));
  D.FillEllipse(RectV2(Glass[0, 0] + L * 0.68 - 48, Glass[0, 1] + 38,
    Glass[0, 0] + L * 0.68 + 48, Glass[0, 1] + 122), C(1.0, 0.36, 0.58, 0.50 * AAlpha));
  D.DrawBox(Glass, C(0.35, 0.82, 0.98, 0.9), 1);

  Overlay := RectV2(RightCard[0, 0] + 170 - AShift + Phase, RightCard[0, 1] + 230,
    RightCard[1, 0] - 80 - AShift + Phase, RightCard[0, 1] + 380);
  D.FillBox(Overlay, C(0.35, 0.88, 1.0, 0.22 * AAlpha));

  { Three captions, 24 px apart: the Delphi page stacked them 12 px apart at
    11 pt and the last two lines sat on top of each other. }
  D.DrawText('TWO GLASS LAYERS / NO CHECKER BITMAP', 13,
    RectV2(RightCard[0, 0] + 30, RightCard[0, 1] + 386,
      RightCard[1, 0] - 30, RightCard[0, 1] + 404), GreenColor, False);
  D.DrawText(Format('SOURCE ALPHA: %.2f and %.2f', [0.82 * AAlpha, 0.40 * AAlpha]), 13,
    RectV2(RightCard[0, 0] + 30, RightCard[0, 1] + 410,
      RightCard[1, 0] - 30, RightCard[0, 1] + 428), InkColor, False);
  D.DrawText('The checker stays visible through every layer.', 13,
    RectV2(RightCard[0, 0] + 30, RightCard[0, 1] + 434,
      RightCard[1, 0] - 30, RightCard[0, 1] + 452), GreenColor, False);

  { ---------------------------- bottom band ------------------------------ }
  Bottom := RectV2(62, 710, R[1, 0], R[1, 1]);
  Panel(D, Bottom, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('src alpha', 13, RectV2(Bottom[0, 0] + 20, Bottom[0, 1] + 14,
    Bottom[0, 0] + 160, Bottom[0, 1] + 32), MutedColor, False);
  { 20 pt instead of 22 pt, and the note line keeps its distance: at 22 pt the
    descenders of the formula met the caption underneath. }
  D.DrawText('a = a / 255', 20, RectV2(Bottom[0, 0] + 20, Bottom[0, 1] + 30,
    Bottom[0, 0] + 260, Bottom[0, 1] + 62), InkColor, False);
  D.DrawText('dst = src * a + dst * (1 - a)', 20,
    RectV2(Bottom[0, 0] + 380, Bottom[0, 1] + 30,
      Bottom[0, 0] + 900, Bottom[0, 1] + 62), GreenColor, False);
  D.DrawText('Every tile, rectangle and ellipse uses the same source-over rule.', 10,
    RectV2(Bottom[0, 0] + 18, Bottom[1, 1] - 26,
      Bottom[1, 0] - 18, Bottom[1, 1] - 8), MutedColor, False);

  DrawFooter(D, Ctx, 'LIVE ALPHA: alpha / shift / motion  /  OUTPUT: ' + CanvasLabelLower);
end;

procedure TDemoAlphaBlend.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  ALog.Add('checker=16px tiles, 4 alpha steps 0.20/0.45/0.70/0.95');
  ALog.Add('glass=18 slices + 2 ellipses, no bitmap');
  ALog.Add('live=ALPHA,SHIFT,MOTION');
end;

function NewAlphaBlendScene: TDemoScene;
begin
  Result := TDemoAlphaBlend.Create;
end;

end.
