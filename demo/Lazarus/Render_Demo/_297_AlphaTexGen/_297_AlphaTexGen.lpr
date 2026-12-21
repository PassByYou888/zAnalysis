program _297_AlphaTexGen;

{
  Render_Demo 297 - Alpha Cards.  The original
  S:\Render_Demo\_297_AlphaTexGen is a console tool that writes six RGBA cards and
  exits; rule 14 of the port turns a console demo into a UI demo on the same theme,
  so this program builds the same six cards and shows what the tool only described.

    01 CARD PLATE
       Six 512x192 plates, three by two.  Every one is a different photograph painted
       from arithmetic - dusk ridge, cold sea, skyline, misty ridge, dune, aurora -
       and every one shares the same silhouette: a rounded rectangle with the top
       right corner die cut.  The ringed plate has a scan bar, and the selection
       cycles with the clock.
    02 ALPHA MASK
       The selected plate's alpha channel on its own.  The notch in the corner is the
       die cut, and two scan lines are drawn over it: a horizontal line through the
       middle and an anti-diagonal through the cut.  The readings count the alpha
       edges along both, so "a rounded rectangle with one corner removed" is a
       measurement rather than a remark.

  Why the cards exist: the shadow demo blurs this alpha to cast shadows, so a cut
  corner survives the blur while a bounding box would not.  One look at that wall
  says which silhouette the engine actually used.

  Assets, written beside the exe on first run and reused afterwards:
    _297_AlphaTexGen_tex0.png .. _tex5.png

  Live: HOLD (seconds per plate), SCAN (bar speed), GRID (columns).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _297_AlphaTexGenScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Alpha Cards';

  Scene := NewAlphaTexGenScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
