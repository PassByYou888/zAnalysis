program _294_SpeedRampLab;

{
  Render_Demo 294 - Speed Ramp.  Lazarus/FPC port of
  S:\Render_Demo\_294_SpeedRampLab (Delphi 13 / FMX).

  One engine walks a closed rounded track while the speed commanded into it
  follows a slow swell and lull.  The point is what the tail can tell you: every
  recorded interval is paired with the command that produced it, so the ribbon is
  coloured by the measured pace and the chart draws command against measurement.

    01 SPEED RAMP
       The track the recorder walks, the ribbon through the last N samples and the
       head that leads it.  Colour is the measured pace of each segment between the
       slowest and the fastest pace the current modulation allows, with a
       calibration strip under the track so any pixel can be named.
    02 PACE TRACK
       Commanded pixels per step and measured pixels per step on one axis, plus a
       reference line at the mean.  The two curves must lie on each other: a
       visible gap would mean the ribbon is painted from other numbers than the
       chart.

  Assets, written beside the exe on first run and reusable afterwards:
    _294_SpeedRampLab_orb.png

  Live: HISTORY (samples kept), SPEED (px/s), MOD (swing of the pace, 0..0.9).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _294_SpeedRampLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Speed Ramp';

  Scene := NewSpeedRampScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
