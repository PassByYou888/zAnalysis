unit _256_CoordinateSpacesScene;

{
  Render_Demo 256 - Coordinate Spaces: the scene.

  Ported from S:\Render_Demo\_256_CoordinateSpaces\_256_CoordinateSpacesFrm.pas
  (TDemoCoordinateSpaces).

  A pure diagram demo: nothing here uses the engine's scene transform.  The left
  panel projects world coordinates with its own two-line camera (MapX/MapY), the
  right panel draws the same two landmarks at literal screen pixels, and the strip
  under them shows what TDE4V (rectangle + angle) and TV2R4 (four corners) do to
  one card.

  Layout is responsive on purpose.  The source authored the three panels at fixed
  1600 px coordinates (A 62..790, B 810..1538).  In the windowed build the page is
  as narrow as 1240 px, so the two upper panels split the content width evenly and
  the right panel keeps a "panel fit" factor: it is 1.00 on the 1600 page and
  smaller in a window, which is stated in the caption instead of silently
  cropping P and Q.

  Live parameters: CAMX, CAMY, ZOOM.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoCoordinateSpaces = class(TDemoScene)
  private
    FLiveCamX: Single;
    FLiveCamY: Single;
    FLiveZoom: Single;
    FDrawMs: Double;
    procedure DrawTextureCard(D: TDrawEngine; const R: TDERect;
      Angle: Single; Crop: Boolean);
    function MapX(X: Single; const A: TDERect): Single;
    function MapY(Y: Single; const A: TDERect): Single;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewCoordinateSpacesScene: TDemoScene;

implementation

const
  WORLD_WIDTH = 1400;
  WORLD_HEIGHT = 800;
  P_SCENE_X = 420;
  P_SCENE_Y = 240;
  Q_SCENE_X = 620;
  Q_SCENE_Y = 330;
  { Design width of the right panel on the 1600 px page; the fit factor divides
    the live panel width by this. }
  PANEL_DESIGN_W = 728.0;


constructor TDemoCoordinateSpaces.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '40_coordinate_spaces';
  Meta.Title := 'Coordinate Spaces';
  Meta.Subtitle := 'Scene space, screen space, texture space, TDE4V and TV2R4';
  Meta.Description := 'Three direct panels; scene coordinates are projected by the scene itself.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'CAMX', 500.0, 900.0, 680.0, '');
  SetLiveParamSpec(1, 'CAMY', 280.0, 440.0, 360.0, '');
  SetLiveParamSpec(2, 'ZOOM', 0.45, 0.85, 0.62, ' x');
end;

function TDemoCoordinateSpaces.MapX(X: Single; const A: TDERect): Single;
begin
  Result := A[0, 0] + (X - FLiveCamX) * FLiveZoom + (A[1, 0] - A[0, 0]) * 0.5;
end;

function TDemoCoordinateSpaces.MapY(Y: Single; const A: TDERect): Single;
begin
  Result := A[0, 1] + (Y - FLiveCamY) * FLiveZoom + (A[1, 1] - A[0, 1]) * 0.5;
end;

procedure TDemoCoordinateSpaces.DrawTextureCard(D: TDrawEngine; const R: TDERect;
  Angle: Single; Crop: Boolean);
var
  W, H, X, Y: Single;
  I: Integer;
  Sub: TDERect;
  Card: TV2R4;
begin
  W := R[1, 0] - R[0, 0];
  H := R[1, 1] - R[0, 1];

  if Abs(Angle) < 0.1 then
    begin
      if Crop then
        begin
          { Only the top-left quadrant of the source is sampled: the visible
            proof that Sour is a texture rectangle, not the whole texture. }
          Sub := RectV2(R[0, 0], R[0, 1], R[0, 0] + W * 0.5, R[0, 1] + H * 0.5);
          D.FillBox(Sub, C(0.08, 0.34, 0.44, 1.0));
          D.FillBox(RectV2(Sub[0, 0], Sub[1, 1], Sub[1, 0], R[1, 1]),
            C(0.10, 0.06, 0.12, 0.4));
        end
      else
        begin
          D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + W * 0.5, R[0, 1] + H * 0.5),
            C(0.08, 0.34, 0.44, 0.95));
          D.FillBox(RectV2(R[0, 0] + W * 0.5, R[0, 1], R[1, 0], R[0, 1] + H * 0.5),
            C(0.39, 0.21, 0.44, 0.95));
          D.FillBox(RectV2(R[0, 0], R[0, 1] + H * 0.5, R[0, 0] + W * 0.5, R[1, 1]),
            C(0.36, 0.25, 0.12, 0.95));
          D.FillBox(RectV2(R[0, 0] + W * 0.5, R[0, 1] + H * 0.5, R[1, 0], R[1, 1]),
            C(0.10, 0.36, 0.27, 0.95));
        end;
      for I := 0 to 3 do
        begin
          X := R[0, 0] + I * W * 0.25;
          Y := R[0, 1] + I * H * 0.25;
          D.DrawLine(Vec2(X, R[0, 1]), Vec2(X, R[1, 1]),
            C(0.85, 0.95, 1.0, 0.18), 1);
          D.DrawLine(Vec2(R[0, 0], Y), Vec2(R[1, 0], Y),
            C(0.85, 0.95, 1.0, 0.18), 1);
        end;
      D.DrawEllipse(Vec2(R[0, 0] + W * 0.5, R[0, 1] + H * 0.5), 34,
        C(0.92, 0.98, 1.0, 0.82), 2);
      D.DrawEllipse(Vec2(R[0, 0] + W * 0.5, R[0, 1] + H * 0.5), 14,
        C(0.08, 0.52, 0.70, 0.95), 2);
      D.DrawBox(R, C(0.35, 0.82, 0.98, 0.95), 1);
    end
  else
    begin
      { Same card, but described by four rotated corners instead of a rectangle
        plus an angle - the difference TV2R4 exists for. }
      Card := TV2R4.Init(R, Angle);
      D.FillBox(Card, C(0.08, 0.34, 0.44, 0.95));
      D.DrawBox(Card, C(1.0, 0.72, 0.30, 0.95), 1);
      D.DrawCorner(Card, C(1.0, 0.72, 0.30, 0.95), 16, 1);
    end;
end;

procedure TDemoCoordinateSpaces.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  A, B, TPanel, Sub: TDERect;
  P, Q, SP, SQ: TVec2;
  Quad: TV2R4;
  I: Integer;
  T, X, Y, Gap, PanelW, Fit, CardW, CardH, CardX, LegendX, GridTop, GridBottom: Single;
  Watch: Double;
begin
  Watch := PerfMs;
  T := Ctx.Time;
  { A slow drift around the slider value: the panels must show that the camera
    really moves, not only that the sliders exist. }
  FLiveCamX := Ctx.LiveParam[0] + Sin(T * 0.35) * 14.0;
  FLiveCamY := Ctx.LiveParam[1] + Cos(T * 0.28) * 10.0;
  FLiveZoom := Ctx.LiveParam[2];

  DrawHeader(D, Ctx, '40', 'Coordinate Spaces',
    'Scene space, screen space, texture space, TDE4V and TV2R4');

  Gap := 20;
  PanelW := (Ctx.Width - 62 - 62 - Gap) * 0.5;
  A := RectV2(62, 230, 62 + PanelW, 610);
  B := RectV2(A[1, 0] + Gap, 230, Ctx.Width - 62, 610);
  TPanel := RectV2(62, 620, Ctx.Width - 62, Ctx.Height - 92);

  D.FillBox(A, C(0.010, 0.020, 0.034, 1.0));
  D.FillBox(B, C(0.014, 0.026, 0.044, 1.0));
  D.FillBox(TPanel, C(0.016, 0.024, 0.038, 1.0));
  D.DrawBox(A, C(0.28, 0.54, 0.66, 0.90), 1);
  D.DrawBox(B, C(0.28, 0.54, 0.66, 0.90), 1);

  { Left: scene space, projected by this scene's own camera. }
  D.DrawText('SCENE SPACE', 13, RectV2(78, 238, 260, 258), AccentColor, False);
  D.DrawText(Format('CAMERA  %.2fx  /  DIRECT PROJECT', [FLiveZoom]),
    12, RectV2(78, 260, 420, 274), MutedColor, False);

  { World grid: both ends of every line are clamped to the panel, otherwise the
    part of the world outside the panel is drawn over the header and the strip. }
  for I := 0 to (WORLD_WIDTH div 70) do
    begin
      X := I * 70;
      D.DrawLine(
        Vec2(Max(A[0, 0], Min(A[1, 0], MapX(X, A))), Max(A[0, 1], MapY(0, A))),
        Vec2(Max(A[0, 0], Min(A[1, 0], MapX(X, A))), Min(A[1, 1], MapY(WORLD_HEIGHT, A))),
        C(0.34, 0.54, 0.68, 0.24), 1);
    end;
  for I := 0 to (WORLD_HEIGHT div 70) do
    begin
      Y := I * 70;
      D.DrawLine(
        Vec2(Max(A[0, 0], MapX(0, A)), Max(A[0, 1], Min(A[1, 1], MapY(Y, A)))),
        Vec2(Min(A[1, 0], MapX(WORLD_WIDTH, A)), Max(A[0, 1], Min(A[1, 1], MapY(Y, A)))),
        C(0.34, 0.54, 0.68, 0.24), 1);
    end;

  P := Vec2(MapX(P_SCENE_X, A), MapY(P_SCENE_Y, A));
  Q := Vec2(MapX(Q_SCENE_X, A), MapY(Q_SCENE_Y, A));
  D.DrawLine(P, Q, C(0.42, 0.78, 0.92, 0.52), 2);
  D.FillEllipse(RectV2(P[0] - 12, P[1] - 12, P[0] + 12, P[1] + 12),
    C(0.18, 0.80, 1.0, 0.95));
  D.DrawEllipse(P, 26, C(0.50, 0.94, 1.0, 0.85), 2);
  D.DrawLine(Vec2(P[0] - 38, P[1]), Vec2(P[0] + 38, P[1]),
    C(0.55, 0.95, 1.0, 0.80), 1);
  D.DrawLine(Vec2(P[0], P[1] - 38), Vec2(P[0], P[1] + 38),
    C(0.55, 0.95, 1.0, 0.80), 1);
  D.FillEllipse(RectV2(Q[0] - 11, Q[1] - 11, Q[0] + 11, Q[1] + 11),
    C(1.0, 0.62, 0.24, 0.95));
  D.DrawEllipse(Q, 25, C(1.0, 0.82, 0.42, 0.80), 2);
  D.DrawLine(Vec2(Q[0] - 34, Q[1]), Vec2(Q[0] + 34, Q[1]),
    C(1.0, 0.82, 0.45, 0.82), 1);
  D.DrawLine(Vec2(Q[0], Q[1] - 34), Vec2(Q[0], Q[1] + 34),
    C(1.0, 0.82, 0.45, 0.82), 1);
  D.DrawEllipse(Vec2(MapX(FLiveCamX, A), MapY(FLiveCamY, A)), 18,
    C(0.80, 0.55, 1.0, 0.55), 1);
  { The crosshair arms reach 38 px, so the caption starts past them; at 20 px the
    cyan arm ran straight through the first two glyphs. }
  D.DrawText(Format('P %d,%d', [P_SCENE_X, P_SCENE_Y]), 9,
    RectV2(P[0] + 44, P[1] - 12, P[0] + 136, P[1] + 8),
    C(0.55, 0.96, 1.0, 1.0), False);
  D.DrawText(Format('Q %d,%d', [Q_SCENE_X, Q_SCENE_Y]), 9,
    RectV2(Q[0] + 42, Q[1] - 12, Q[0] + 134, Q[1] + 8),
    C(1.0, 0.84, 0.50, 1.0), False);

  { Right: literal screen pixels, same two landmarks, no camera at all. }
  Fit := (B[1, 0] - B[0, 0]) / PANEL_DESIGN_W;
  D.DrawText('SCREEN SPACE', 13, RectV2(B[0, 0] + 16, 238, B[0, 0] + 290, 258),
    AmberColor, False);
  D.DrawText(Format('CAMERA IDENTITY  /  PANEL FIT %.2fx', [Fit]),
    12, RectV2(B[0, 0] + 16, 260, B[0, 0] + 420, 274), MutedColor, False);

  GridTop := B[0, 1] + 40;
  GridBottom := B[1, 1] - 6;
  for I := 0 to 10 do
    begin
      X := B[0, 0] + I * (B[1, 0] - B[0, 0]) / 10;
      D.DrawLine(Vec2(X, GridTop), Vec2(X, GridBottom), C(0.34, 0.46, 0.60, 0.32), 1);
    end;
  for I := 0 to 5 do
    begin
      Y := GridTop + I * (GridBottom - GridTop) / 5;
      D.DrawLine(Vec2(B[0, 0], Y), Vec2(B[1, 0], Y), C(0.34, 0.46, 0.60, 0.32), 1);
    end;

  SP := Vec2(B[0, 0] + P_SCENE_X * Fit, B[0, 1] + P_SCENE_Y * Fit);
  SQ := Vec2(B[0, 0] + Q_SCENE_X * Fit, B[0, 1] + Q_SCENE_Y * Fit);
  D.DrawLine(SP, SQ, C(1.0, 0.72, 0.32, 0.55), 1);
  D.DrawEllipse(SP, 18, C(0.55, 0.94, 1.0, 0.55), 1);
  D.DrawText(Format('P  %d,%d', [P_SCENE_X, P_SCENE_Y]), 10,
    RectV2(SP[0] + 20, SP[1] - 24, Min(B[1, 0] - 4, SP[0] + 150), SP[1] - 4),
    AccentColor, False);
  D.DrawEllipse(SQ, 17, C(1.0, 0.72, 0.34, 0.55), 1);
  { Q sits near the right edge of the screen panel, and DrawText does not clip:
    flip the caption to the left of the point instead of running under the deck. }
  if SQ[0] + 110 > B[1, 0] - 6 then
      Sub := RectV2(SQ[0] - 116, SQ[1] - 24, SQ[0] - 10, SQ[1] - 4)
  else
      Sub := RectV2(SQ[0] + 19, SQ[1] - 24, Min(B[1, 0] - 6, SQ[0] + 150), SQ[1] - 4);
  D.DrawText(Format('Q  %d,%d', [Q_SCENE_X, Q_SCENE_Y]), 10, Sub, AmberColor, False);

  { Texture strip: four cards, then the field legend on the right. }
  D.DrawLine(Vec2(62, 620), Vec2(Ctx.Width - 62, 620),
    C(0.28, 0.44, 0.58, 0.50), 1);
  D.DrawText('TEXTURE SPACE', 13, RectV2(78, 628, 280, 648), GreenColor, False);

  LegendX := Ctx.Width - 62 - 470;
  if LegendX < 760 then
      LegendX := 760;
  CardW := (LegendX - 20 - 94) / 4;
  if CardW > 120 then
      CardW := 120;
  CardX := 94;
  { Rotating a card grows its bounding box (16 deg needs ~1.28x, 28 deg ~1.55x),
    so a rotated card is drawn inside a shrunken box centred on its slot; at full
    slot size the three rotated cards overlapped their neighbours.  The label is
    centred on the slot, not on the shrunken card, so the row still reads straight. }
  CardH := 80;

  DrawTextureCard(D, RectV2(CardX, 670, CardX + CardW, 670 + CardH), 0, False);
  D.DrawText('TDE4V / FULL', 12, RectV2(CardX - 10, 776, CardX + CardW + 10, 790),
    MutedColor, True);
  CardX := CardX + CardW + 18;

  DrawTextureCard(D, RectV2(CardX + CardW * 0.12, 670 + CardH * 0.12,
    CardX + CardW * 0.88, 670 + CardH * 0.88), 16, False);
  D.DrawText('TDE4V / ANGLE 16', 12, RectV2(CardX - 14, 776, CardX + CardW + 14, 790),
    MutedColor, True);
  CardX := CardX + CardW + 18;

  Quad := TV2R4.Init(RectV2(CardX + CardW * 0.18, 670 + CardH * 0.18,
    CardX + CardW * 0.82, 670 + CardH * 0.82), 28);
  D.FillBox(Quad, C(0.20, 0.52, 0.34, 0.28));
  D.DrawBox(Quad, C(0.35, 0.92, 0.58, 0.82), 1);
  D.DrawCorner(Quad, C(0.35, 0.92, 0.58, 0.95), 16, 2);
  D.DrawText('TV2R4 / 4 CORNERS', 12, RectV2(CardX - 14, 776, CardX + CardW + 14, 790),
    GreenColor, True);
  CardX := CardX + CardW + 18;

  DrawTextureCard(D, RectV2(CardX, 670, CardX + CardW, 670 + CardH), 0, True);
  D.DrawText('SOURCE 64..192', 12, RectV2(CardX - 10, 776, CardX + CardW + 10, 790),
    MutedColor, True);

  D.DrawText('TDE4V', 12, RectV2(LegendX, 650, LegendX + 100, 668), AccentColor, False);
  D.DrawText('Left / Top / Right / Bottom / Angle', 12,
    RectV2(LegendX + 100, 651, Ctx.Width - 62, 667), InkColor, False);
  D.DrawText('TV2R4', 12, RectV2(LegendX, 682, LegendX + 100, 700), GreenColor, False);
  D.DrawText('LeftTop / RightTop / RightBottom / LeftBottom', 12,
    RectV2(LegendX + 100, 683, Ctx.Width - 62, 699), InkColor, False);
  D.DrawText('Sour', 12, RectV2(LegendX, 714, LegendX + 100, 728), MutedColor, False);
  D.DrawText('texture pixel rectangle', 12,
    RectV2(LegendX + 100, 714, Ctx.Width - 62, 728), MutedColor, False);
  D.DrawText('Dest', 12, RectV2(LegendX, 730, LegendX + 100, 744), MutedColor, False);
  D.DrawText('screen pixel rectangle', 12,
    RectV2(LegendX + 100, 730, Ctx.Width - 62, 744), MutedColor, False);
  D.DrawText('Camera only transforms scene-space commands.', 12,
    RectV2(LegendX, 756, Ctx.Width - 62, 772), AmberColor, False);

  FDrawMs := PerfMs - Watch;

  DrawFooter(D, Ctx, 'LIVE COORDS: cam x / cam y / zoom');
end;

procedure TDemoCoordinateSpaces.Report(const ALog: TStrings);
begin
  ALog.Add(Format('coordinatespaces: cam=%.0f,%.0f zoom=%.2f queue_ms=%.2f',
    [FLiveCamX, FLiveCamY, FLiveZoom, FDrawMs]));
end;

function NewCoordinateSpacesScene: TDemoScene;
begin
  Result := TDemoCoordinateSpaces.Create;
end;

end.
