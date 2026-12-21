program _291_TrailChartLab;

{
  Render_Demo 291 - Trail & Signal.  Lazarus/FPC port of
  S:\Render_Demo\_291_TrailChartLab (Delphi 13 / FMX).

  Z.BulletMovementEngine drives one sprite along a closed lemniscate and records
  every step; this page replays that record and plots it:

    01 TRAIL STAGE   one sprite per recorded sample, oldest and faintest first,
                     a ribbon through the samples and a HUD chip on the head
    02 TRAIL SIGNAL  the heading rate the engine computed to follow the path,
                     one chart point per sample, drawn by Z.DrawEngine.Chart

  The engine cannot clip, so the loop amplitude is derived from the free space
  around the sprite and every sample is checked against the stage box; the
  measured count is printed back on the page.

  The sprite is an asset beside the exe: _291_TrailChartLab_comet.png is loaded
  when present, otherwise it is painted and saved there.

  Live: HISTORY (samples kept), SPEED (px/s), FADE (afterimage strength).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _291_TrailChartLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Trail & Signal';

  Scene := NewTrailChartScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
