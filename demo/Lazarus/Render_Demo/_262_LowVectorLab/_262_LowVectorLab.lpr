program _262_LowVectorLab;

{
  Render_Demo 262 - Affine Vector and Matrix Lab.  Lazarus/FPC port of
  S:\Render_Demo\_262_LowVectorLab (Delphi 13 / FMX).

  Z.Geometry.Low driven: a rotation matrix on a wire cube, a cross product with
  live spin, and a quaternion slerp triad on the clock.

  Live: SPIN, SLERP END, SLERP RATE.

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
  _262_LowVectorLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Affine Vector and Matrix Lab';

  Scene := NewLowVectorScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.