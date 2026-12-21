program _296_SideShooterLab;

{
  Render_Demo 296 - Fire Line.  Lazarus/FPC port of
  S:\Render_Demo\_296_SideShooterLab (Delphi 13 / FMX).

  A tiny side scroller where nothing on screen is animated by hand: every bullet
  and every drone is a Z.BulletMovementEngine with its own recorder, and the page
  draws those recorders back.

    01 FIRE LINE
       The ship tracks the nearest drone ahead and fires along its own line.  Each
       round leaves a tapered streak built from its ten node recorder; each drone
       drags a longer, warmer trail from its twenty four node recorder; each kill
       hands that recorder to a ghost slot, so the afterimage is that drone's own
       last second replayed at falling opacity.
    02 SCREEN LOAD
       Bullets and drones alive at the same step, read from the pool after the
       collisions of that step.  The pool ceiling is visible as a flat top rather
       than as a footnote.

  Hits are swept, not sampled: at 1000 px/s a round covers 16.7 px per step against
  a 15 px radius, so a point test would let it fly straight through a drone.

  Assets, written beside the exe on first run and reusable afterwards:
    _296_SideShooterLab_ship.png
    _296_SideShooterLab_drone.png

  Live: FIRE (rounds/s), BSPD (px/s), SPAWN (tenths of a second between drones).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _296_SideShooterLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Fire Line';

  Scene := NewSideShooterScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
