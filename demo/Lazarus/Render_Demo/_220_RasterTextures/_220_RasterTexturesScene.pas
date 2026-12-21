unit _220_RasterTexturesScene;

{
  Render_Demo 220 - Procedural Textures: the scene.

  Ported from S:\Render_Demo\_220_RasterTextures\_220_RasterTexturesFrm.pas
  (TDemoRasterTextures and its three card painters).

  The demo's argument is that a texture is a draw command, not a bitmap: the
  checker is a FillBox loop, the gradient is a 24x12 FillBox grid whose colour
  comes from the normalised cell coordinate, and the glow is five concentric
  FillEllipse rings per orb.  No raster is created anywhere in this scene, and
  the port keeps it that way - adding a TMRaster would silently turn the demo
  into the thing it argues against.

  Only the footer text changed: it names the OpenGL presenter, not FMX.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoRasterTextures = class(TDemoScene)
  private
    procedure DrawCheckerCard(D: TDrawEngine; const Card: TDERect;
      Tile: Single; ScrollX, ScrollY: Single);
    procedure DrawGradientCard(D: TDrawEngine; const Card: TDERect;
      ScrollX, ScrollY: Single);
    procedure DrawGlowCard(D: TDrawEngine; const Card: TDERect;
      Glow, T: Single);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewRasterTexturesScene: TDemoScene;

implementation

constructor TDemoRasterTextures.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '04_raster_textures';
  Meta.Title := 'Procedural Textures';
  Meta.Subtitle := 'Checker, gradient and glow drawn directly as Canvas commands';
  Meta.Description := 'Procedural pattern fields with no raster-to-bitmap bridge.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'TILE', 40.0, 110.0, 80.0, ' px');
  SetLiveParamSpec(1, 'SCROLL', -1.0, 1.0, 0.0, '');
  SetLiveParamSpec(2, 'GLOW', 0.20, 1.0, 0.90, '');
end;

procedure TDemoRasterTextures.DrawCheckerCard(D: TDrawEngine;
  const Card: TDERect; Tile: Single; ScrollX, ScrollY: Single);
var
  I, J: Integer;
  X, Y, Cell, Tiles: Single;
  Col: TDEColor;
begin
  { The tile count follows the declared tile size, so the slider really changes
    the pattern density instead of only its offset. }
  Tiles := Max(8, Round(16 / Max(0.1, Tile / 80)) * 4);
  Cell := (Card[1, 0] - Card[0, 0] - 56) / Tiles;
  for J := 0 to Round((Card[1, 1] - Card[0, 1] - 100) / Cell) do
    for I := 0 to Round(Tiles) do
      begin
        X := Card[0, 0] + 28 + I * Cell + ScrollX;
        Y := Card[0, 1] + 54 + J * Cell + ScrollY;
        if ((I + J) and 1) = 1 then
            Col := C(0.15, 0.24, 0.35, 1.0)
        else
            Col := C(0.06, 0.09, 0.13, 1.0);
        { +0.5 / +0.5 on the size closes the hairline seam between cells that
          the raster backend would otherwise leave at fractional positions. }
        D.FillBox(RectV2(X, Y, X + Cell + 0.5, Y + Cell + 0.5), Col);
      end;
end;

procedure TDemoRasterTextures.DrawGradientCard(D: TDrawEngine;
  const Card: TDERect; ScrollX, ScrollY: Single);
var
  I, J: Integer;
  X, Y, W, H, U, V: Single;
  Col: TDEColor;
begin
  W := (Card[1, 0] - Card[0, 0] - 72) / 24;
  H := (Card[1, 1] - Card[0, 1] - 150) / 12;
  for J := 0 to 11 do
    for I := 0 to 23 do
      begin
        X := Card[0, 0] + 36 + I * W + ScrollX;
        Y := Card[0, 1] + 54 + J * H + ScrollY;
        U := I / 23.0;
        V := J / 11.0;
        Col := C(0.11 + 0.15 * U, 0.35 + 0.35 * (1 - V * 0.4),
          0.59 + 0.31 * (1 - U), 1.0);
        D.FillBox(RectV2(X, Y, X + W + 0.5, Y + H + 1.5), Col);
      end;
  D.DrawBox(RectV2(Card[0, 0] + 36, Card[0, 1] + 54,
    Card[1, 0] - 36, Card[0, 1] + 246), C(0.7, 0.85, 1.0, 0.55), 1);
  for I := 0 to 5 do
    D.DrawLine(Vec2(Card[0, 0] + 36 + I * W * 4.8, Card[0, 1] + 54),
      Vec2(Card[0, 0] + 36 + I * W * 4.8, Card[0, 1] + 246),
      C(0.85, 0.95, 1.0, 0.12), 1);
end;

procedure TDemoRasterTextures.DrawGlowCard(D: TDrawEngine; const Card: TDERect;
  Glow, T: Single);
var
  I, J: Integer;
  CX, CY, A: Single;
  Col: TDEColor;
begin
  for I := 0 to 3 do
    begin
      CX := Card[0, 0] + 78 + I * 112 + Sin(T * 0.6 + I) * 5;
      CY := Card[0, 1] + 126 + Cos(T * 0.5 + I * 1.3) * 6;
      for J := 0 to 4 do
        begin
          A := (0.62 - J * 0.11) * Glow;
          case I mod 3 of
            0: Col := C(0.18, 0.74, 1.0, A);
            1: Col := C(1.0, 0.48, 0.24, A);
            else Col := C(0.72, 0.48, 1.0, A);
          end;
          D.FillEllipse(RectV2(CX - 46 + J * 8, CY - 46 + J * 8,
            CX + 46 - J * 8, CY + 46 - J * 8), Col);
        end;
      D.FillEllipse(RectV2(CX - 14, CY - 14, CX + 14, CY + 14),
        C(0.92, 0.98, 1.0, 0.9 * Glow));
      D.FillEllipse(RectV2(CX - 4, CY - 4, CX + 4, CY + 4),
        C(1.0, 1.0, 1.0, 1.0));
    end;
  D.DrawText('PROCEDURAL HALO / 5 RINGS PER ORB', 9,
    RectV2(Card[0, 0] + 18, Card[1, 1] - 28, Card[1, 0] - 18, Card[1, 1] - 10),
    MutedColor, False);
end;

procedure TDemoRasterTextures.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, Card, Sub: TDERect;
  I: Integer;
  T, ATile, AScroll, AGlow, ScrollX, ScrollY: Single;
begin
  T := Ctx.Time;
  ATile := Ctx.LiveParam[0];
  AScroll := Ctx.LiveParam[1];
  AGlow := Ctx.LiveParam[2];
  ScrollX := AScroll * 20.0 + Sin(T * 1.3) * 6.0;
  ScrollY := AScroll * 10.0 + Cos(T * 1.1) * 4.0;

  DrawHeader(D, Ctx, '04', 'Procedural Textures',
    'Checker, gradient and glow drawn directly as Canvas commands');
  R := ContentRect;

  Card := RectV2(62, 230, 540, 540);
  Panel(D, Card, PanelColor, C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('CHECKER / DIRECT TILES', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 16, Card[1, 0] - 16, Card[0, 1] + 38),
    AccentColor, False);
  DrawCheckerCard(D, Card, ATile, ScrollX, ScrollY);
  D.DrawText('D.FillBox loop / no bitmap', 10,
    RectV2(Card[0, 0] + 18, Card[1, 1] - 24, Card[1, 0] - 16, Card[1, 1] - 8),
    MutedColor, False);

  Card := RectV2(560, 230, 1000, 540);
  Panel(D, Card, C(0.070, 0.090, 0.120, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('GRADIENT / 24 x 12 CELLS', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 16, Card[1, 0] - 16, Card[0, 1] + 38),
    GreenColor, False);
  DrawGradientCard(D, Card, ScrollX, ScrollY);
  D.DrawText('R/G/B derived from normalized cell x/y', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 258, Card[1, 0] - 18, Card[0, 1] + 278),
    MutedColor, False);

  Card := RectV2(1020, 230, R[1, 0], 540);
  Panel(D, Card, C(0.065, 0.085, 0.115, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('GLOW / DIRECT HALO', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 16, Card[1, 0] - 16, Card[0, 1] + 38),
    VioletColor, False);
  DrawGlowCard(D, Card, AGlow, T);

  Card := RectV2(62, 570, R[1, 0], R[1, 1]);
  Panel(D, Card, C(0.060, 0.080, 0.108, 1.0), C(0.2, 0.3, 0.4, 0.6), 1);
  D.DrawText('PATTERN PRODUCTION / DIRECT', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 36),
    AmberColor, False);

  Sub := RectV2(Card[0, 0] + 24, Card[0, 1] + 50, Card[0, 0] + 104, Card[0, 1] + 130);
  for I := 0 to 3 do
    begin
      D.FillBox(Sub, C(0.06 + I * 0.03, 0.12 + I * 0.04, 0.20 + I * 0.04, 1.0));
      D.FillBox(RectV2(Sub[0, 0] + I * 20, Sub[0, 1] + I * 20,
        Sub[0, 0] + I * 20 + 20, Sub[0, 1] + I * 20 + 20),
        C(0.20, 0.60, 0.82, 0.65));
    end;
  Sub := RectV2(Card[0, 0] + 150, Card[0, 1] + 50, Card[0, 0] + 310, Card[0, 1] + 130);
  for I := 0 to 11 do
      D.FillBox(RectV2(Sub[0, 0] + I * 13.3, Sub[0, 1], Sub[0, 0] + (I + 1) * 13.3,
        Sub[1, 1]), C(0.12 + I * 0.02, 0.30 + I * 0.04, 0.58 + I * 0.02, 1.0));
  Sub := RectV2(Card[0, 0] + 350, Card[0, 1] + 38, Card[0, 0] + 470, Card[0, 1] + 158);
  for I := 0 to 4 do
      D.FillEllipse(RectV2(Sub[0, 0] + 10 + I * 10, Sub[0, 1] + 10 + I * 10,
        Sub[1, 0] - 10 - I * 10, Sub[1, 1] - 10 - I * 10),
        C(0.20 + I * 0.12, 0.72, 1.0, 0.50 - I * 0.08));

  D.DrawText('Every pattern is a draw command. No TMRaster, no TBitmap, no DrawPicture.',
    12, RectV2(Card[0, 0] + 520, Card[0, 1] + 54, Card[1, 0] - 18, Card[0, 1] + 88),
    InkColor, False);
  D.DrawText('The same DrawEngine surface that paints the UI paints these cells.',
    12, RectV2(Card[0, 0] + 520, Card[0, 1] + 92, Card[1, 0] - 18, Card[0, 1] + 112),
    MutedColor, False);
  D.DrawText('Textures are draw commands; the host owns the files beside the exe.',
    10, RectV2(Card[0, 0] + 18, Card[1, 1] - 28, Card[1, 0] - 18, Card[1, 1] - 10),
    GreenColor, False);

  DrawFooter(D, Ctx,
    'LIVE TEXTURE: tile / scroll / glow  /  OUTPUT: ' + CanvasLabelLower);
end;

procedure TDemoRasterTextures.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  { Cell counts, not just a title: these are the numbers the three cards claim
    on screen, so a log reader can check the claims without the picture. }
  ALog.Add('cells=checker:dynamic,gradient:24x12,glow:4orbsx5rings');
  ALog.Add('live=TILE,SCROLL,GLOW');
end;

function NewRasterTexturesScene: TDemoScene;
begin
  Result := TDemoRasterTextures.Create;
end;

end.
