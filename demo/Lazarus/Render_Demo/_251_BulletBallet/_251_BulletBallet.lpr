program _251_BulletBallet;

{
  Render_Demo 251 - Bullet Ballet.  Lazarus/FPC port of
  S:\Render_Demo\_251_BulletBallet (Delphi 13 / FMX).

  TBullet_Pool with nine textured comets and five text bullets; the trails are
  the engine's own step history, replayed by TBullet_*_OverlapShadow.Render.

  Live: SPEED, ORBIT, TRAIL.

  Automation: --auto [-frames=N] | --ui-shot[=<file>] | --deck-test |
              --p0= --p1= --p2= | --speed=
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Motion,
  RenderDemo.Host,
  _251_BulletBalletScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Bullet Ballet';

  Scene := NewBulletBalletScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr.  The
    scene is laid out on the full page width; without the box the right hand
    column is clipped instead of fitted. }
  RunDemo(Scene, True);
end.
