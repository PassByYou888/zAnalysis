program _293_TrailWeightsLab;

{
  Render_Demo 293 - Trail Weights.  Lazarus/FPC port of
  S:\Render_Demo\_293_TrailWeightsLab (Delphi 13 / FMX).

  One motion, three renderers.  The same serpentine is flown three times, once
  per column, each column driven by its own Z.BulletMovementEngine at the same
  speed over the same geometry - so every difference on screen is a difference of
  the renderer, never of the motion.

    01 THREE RENDERERS
       STACK    one sprite per recorded sample, alpha and size ramped with age.
                The 291/292 technique, kept as the reference.
       STREAK   one tapered ribbon through all samples, width and alpha ramped
                with age: no sprite per sample, so nothing can pile up.
       HYBRID   the streak plus the last few samples as sprites, so the head has
                weight without the tail going solid.
    02 WEIGHT CURVE
       The coverage each renderer actually spent per sample - alpha multiplied by
       the area it was spread over.  That is the measurement behind the look: the
       stack deposits most of its alpha on pixels it has already covered.

  The three recorders are also cross-checked against each other: if they disagree
  about the spacing of the same motion, the page is comparing something other
  than the renderer and says so in the log.

  Assets, written beside the exe on first run and reusable afterwards:
    _293_TrailWeightsLab_orb.png

  Live: HISTORY (samples kept), SPEED (px/s), WIDTH (ribbon width, px).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _293_TrailWeightsLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Trail Weights';

  Scene := NewTrailWeightsScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
