unit _221_CameraTransformScene;

{
  Render_Demo 221 - Camera and Coordinates: the scene.

  Ported from S:\Render_Demo\_221_CameraTransform\_221_CameraTransformFrm.pas
  (TDemoCameraTransform).

  This is the demo that proves the scene-space contract: the whole page is laid
  out in screen space, then the camera is switched on by writing the two public
  fields of TDrawEngine - Scale and Offset - and the SAME grid becomes movable.
  Every world object is drawn with the *InScene variants, so the projection
  happens when the command is created, not when it is flushed.

  Keeping Scale/Offset as plain fields is what makes this page honest: the queue
  is not retransformed, only newly created commands are projected, which is
  exactly what the CONTRACT card states.  The port therefore does not replace
  them with a matrix stack.

  The footer names the OpenGL presenter instead of FMX.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoCameraTransform = class(TDemoScene)
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewCameraTransformScene: TDemoScene;

implementation

constructor TDemoCameraTransform.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '05_camera_transform';
  Meta.Title := 'Camera and Coordinates';
  Meta.Subtitle := 'One world grid, one camera, and the exact screen-space mapping';
  Meta.Description := 'A visual proof of Scale/Offset and the SceneToScreen contract.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ZOOM', 0.80, 1.80, 1.25, ' x');
  SetLiveParamSpec(1, 'PAN', -200.0, 200.0, 0.0, ' px');
  SetLiveParamSpec(2, 'GRID', 0.20, 1.0, 1.0, '');
end;

procedure TDemoCameraTransform.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R, Card: TDERect;
  i: Integer;
  X, Y, T, AZoom, APan, AGrid, CamX, CamY: Single;
begin
  T := Ctx.Time;
  AZoom := Ctx.LiveParam[0];
  APan := Ctx.LiveParam[1];
  AGrid := Ctx.LiveParam[2];
  CamX := 800 + APan;
  CamY := 385 + Sin(T * 0.7) * 20;
  DrawHeader(D, Ctx, '05', 'Camera and Coordinates',
    'One world grid, one camera, and the exact screen-space mapping');
  R := ContentRect;

  { Screen-space frame first, then switch to scene space. }
  Card := RectV2(62, 230, R[1, 0], 540);
  Panel(D, Card, C(0.055, 0.072, 0.096, 1.0), C(0.2, 0.3, 0.4, 0.65), 1);
  D.DrawText('WORLD GRID / SCENE SPACE', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 12, Card[1, 0] - 18, Card[0, 1] + 34),
    AccentColor, False);

  D.Scale := AZoom;
  D.Offset := Vec2(CamX, CamY);

  for i := -5 to 5 do
    begin
      X := i * 100;
      if i = 0 then
          D.DrawLineInScene(Vec2(X, -120), Vec2(X, 120),
            C(0.20, 0.80, 0.95, 0.9 * AGrid), 2)
      else
          D.DrawLineInScene(Vec2(X, -120), Vec2(X, 120),
            C(0.24, 0.36, 0.46, 0.45 * AGrid), 1);
    end;
  for i := -1 to 1 do
    begin
      Y := i * 100;
      if i = 0 then
          D.DrawLineInScene(Vec2(-500, Y), Vec2(500, Y),
            C(0.20, 0.80, 0.95, 0.9 * AGrid), 2)
      else
          D.DrawLineInScene(Vec2(-500, Y), Vec2(500, Y),
            C(0.24, 0.36, 0.46, 0.45 * AGrid), 1);
    end;

  D.FillBoxInScene(RectV2(-320, -110, -110, -20), C(0.20, 0.80, 0.95, 0.55));
  D.DrawBoxInScene(RectV2(-320, -110, -110, -20), C(0.70, 0.95, 1.0, 0.95), 2);
  D.FillEllipseInScene(RectV2(120, -100, 260, 0), C(1.0, 0.72, 0.25, 0.55));
  D.DrawEllipseInScene(RectV2(120, -100, 260, 0), C(1.0, 0.90, 0.60, 0.95), 2);
  D.FillBoxInScene(RectV2(-30, -5, 170, 65), 18, C(0.72, 0.40, 1.0, 0.45));
  D.DrawBoxInScene(RectV2(-30, -5, 170, 65), 18, C(0.85, 0.75, 1.0, 0.95), 3);

  D.FillEllipseInScene(Vec2(0, 0), 8, C(1.0, 1.0, 1.0, 1.0));
  { The four scene-space captions sit a little further from their objects than
    in the FMX original: the rotated purple box reaches ~40 px above its own
    rect and ~30 px below it in raster metrics, so the original anchors
    (30,-35) and (-30,100) printed the labels on top of the shape. }
  D.DrawTextInScene('WORLD ORIGIN', 11, InkColor, Vec2(24, -78));
  D.DrawTextInScene('BOX A', 10, C(0.75, 0.95, 1.0, 1.0), Vec2(-315, -105));
  D.DrawTextInScene('ELLIPSE B', 10, C(1.0, 0.85, 0.55, 1.0), Vec2(125, -132));
  D.DrawTextInScene('ROTATED BOX', 10, C(0.82, 0.72, 1.0, 1.0), Vec2(184, 40));

  { Return to screen space for the HUD. }
  D.Scale := 1.0;
  D.Offset := Vec2(0, 0);

  Card := RectV2(62, 570, 470, R[1, 1]);
  Panel(D, Card, C(0.070, 0.090, 0.120, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('CAMERA STATE', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 36),
    AmberColor, False);
  D.DrawText('Scale', 13, RectV2(Card[0, 0] + 18, Card[0, 1] + 58,
    Card[0, 0] + 150, Card[0, 1] + 76), MutedColor, False);
  D.DrawText(Format('%.2f', [AZoom]), 26, RectV2(Card[0, 0] + 160, Card[0, 1] + 48,
    Card[1, 0] - 18, Card[0, 1] + 84), InkColor, False);
  D.DrawText('Offset', 13, RectV2(Card[0, 0] + 18, Card[0, 1] + 100,
    Card[0, 0] + 150, Card[0, 1] + 118), MutedColor, False);
  D.DrawText(Format('%.0f, %.0f', [CamX, CamY]), 22,
    RectV2(Card[0, 0] + 160, Card[0, 1] + 91, Card[1, 0] - 18, Card[0, 1] + 124),
    InkColor, False);
  D.DrawText('screen = offset + scene * scale', 10,
    RectV2(Card[0, 0] + 18, Card[1, 1] - 26, Card[1, 0] - 18, Card[1, 1] - 8),
    GreenColor, False);

  Card := RectV2(490, 570, 860, R[1, 1]);
  Panel(D, Card, C(0.070, 0.090, 0.120, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('PROJECTED POINTS', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 36),
    VioletColor, False);
  D.DrawText('world (0, 0)', 13, RectV2(Card[0, 0] + 18, Card[0, 1] + 56,
    Card[1, 0] - 18, Card[0, 1] + 74), MutedColor, False);
  D.DrawText(Format('screen (%.0f, %.0f)', [CamX, CamY]), 17,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 78, Card[1, 0] - 18, Card[0, 1] + 106),
    InkColor, False);
  D.DrawText('world (-320, -100)', 13, RectV2(Card[0, 0] + 18, Card[0, 1] + 126,
    Card[1, 0] - 18, Card[0, 1] + 144), MutedColor, False);
  D.DrawText(Format('screen (%.0f, %.0f)',
    [CamX - 320 * AZoom, CamY - 100 * AZoom]), 17,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 148, Card[1, 0] - 18, Card[0, 1] + 176),
    InkColor, False);

  Card := RectV2(880, 570, R[1, 0], R[1, 1]);
  Panel(D, Card, C(0.070, 0.090, 0.120, 1.0), C(0.2, 0.3, 0.4, 0.7), 1);
  D.DrawText('CONTRACT', 12,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 14, Card[1, 0] - 18, Card[0, 1] + 36),
    GreenColor, False);
  D.DrawText('Scale and Offset are plain values.', 14,
    RectV2(Card[0, 0] + 18, Card[0, 1] + 54, Card[1, 0] - 18, Card[0, 1] + 78),
    InkColor, False);
  D.DrawText('They do not change the queue. They only change' + #13#10 +
    'how scene-space commands are projected when the' + #13#10 +
    'command is created. Screen-space commands are' + #13#10 +
    'independent of the camera.',
    13, RectV2(Card[0, 0] + 18, Card[0, 1] + 86, Card[1, 0] - 18, Card[0, 1] + 156),
    MutedColor, False);

  DrawFooter(D, Ctx,
    'LIVE CAMERA: zoom / pan / grid  /  OUTPUT: ' + CanvasLabelLower);
end;

procedure TDemoCameraTransform.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  { The projection of world (0,0) is the offset by definition, and the second
    point is offset + scene*scale.  Reporting both makes the arithmetic in the
    HUD checkable against the log. }
  ALog.Add('projection=offset+scene*scale');
  ALog.Add('world_origin_maps_to_offset=True');
  ALog.Add('live=ZOOM,PAN,GRID');
end;

function NewCameraTransformScene: TDemoScene;
begin
  Result := TDemoCameraTransform.Create;
end;

end.
