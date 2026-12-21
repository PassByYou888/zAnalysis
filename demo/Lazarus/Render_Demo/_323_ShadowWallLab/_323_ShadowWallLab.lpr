program _323_ShadowWallLab;

{
  Render_Demo 297 in the Delphi tree, delivered here as _323 because the ported
  project already uses the number 297 for the alpha texture generator.
  The original S:\Render_Demo\_297_ShadowWallLab casts a blurred shadow of every
  photo card with
  D.BeginCaptureShadow.  The Lazarus backend has no such call, so the shadow is
  built here instead: the alpha of each card is lifted into a padded buffer, blurred
  with three box passes per axis, and drawn under the card as a dark plate.

    01 FULL SCREEN CARD WALL
       Six plates tiled three by three, edge to edge, so the stage is a wall of
       pictures.  From the tenth layer on, cards pile up in the middle.  Every card
       travels and zooms on its own ping pong wave and bounces off the stage box,
       and every card lays its shadow on the cards already drawn under it.
    02 COMPOSITE AREA
       Picture and shadow megapixels per card.  The shadow is keyed on the sigma, so
       moving BLUR throws all six plates away and the next frame pays for six blurs:
       the card in the row reads the cold cost against the steady one, which is the
       whole argument for caching a blur per texture instead of per frame.

  Assets, written beside the exe on first run and reused afterwards:
    _323_ShadowWallLab_tex0.png .. _tex5.png

  Live: LAYERS (cards in the pile), OFFSET (shadow offset, px), BLUR (sigma).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _323_ShadowWallLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Alpha Shadow Wall';

  Scene := NewShadowWallScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.