program _263_RotationLab;

{
  Render_Demo 263 - Rotation Lab.  Lazarus/FPC port of
  S:\Render_Demo\_263_RotationLab (Delphi 13 / FMX).

  Z.Geometry.Rotation driven: SetPitch, SetTurn and SetRoll are applied to the
  same body frame in three panels, then read back with the matching Compute*
  functions so the untouched axes can be proven to stay at zero.

  Live: PITCH, TURN, ROLL.

  Automation: --auto [-frames=N] | --ui-shot[=<file>] | --deck-test |
              --p0= --p1= --p2= | --speed=
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _263_RotationLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Rotation Lab';

  Scene := NewRotationScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.