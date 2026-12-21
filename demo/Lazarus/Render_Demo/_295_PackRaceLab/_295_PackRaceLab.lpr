program _295_PackRaceLab;

{
  Render_Demo 295 - Pack Race.  Lazarus/FPC port of
  S:\Render_Demo\_295_PackRaceLab (Delphi 13 / FMX).

  Three engines share one closed track and run three different pace profiles.  The
  page is about order rather than about speed: each engine owns a recorder, each
  recorder feeds its own continuous ribbon, and the running order is kept as
  accumulated distance so a crossing in the curve is a real overtake.

    01 PACK RACE
       The shared track, three ribbons and three heads.  Each runner is pushed
       onto its own lane by a display offset, so three tails a few seconds apart
       do not hide inside each other; geometry and distance are untouched.
    02 LEAD TRACK
       Distance of each comet minus the pack mean, on one axis.  Curves cross
       where the order changes, and the count of those crossings is reported both
       for the visible window and for the whole run.

  Assets, written beside the exe on first run and reusable afterwards:
    _295_PackRaceLab_orb.png

  Live: HISTORY (samples kept), SPEED (px/s base), SPREAD (pace swing, 0..1).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _295_PackRaceLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Pack Race';

  Scene := NewPackRaceScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
