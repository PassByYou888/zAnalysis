program _267_ImageCodecQualityLab;

{
  Render_Demo 259 - Vector and Shape Lab.  Lazarus/FPC port of
  S:\Render_Demo\_267_ImageCodecQualityLab (Delphi 13 / FMX).

  vec2 arithmetic end to end: add and dot, the projection foot of one vector on
  another, rotation by angle and Mirror across an arbitrary line.

  Live: B ANGLE, B LENGTH, TURN.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _267_ImageCodecQualityLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Codec Quality Lab';

  Scene := NewImageCodecScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
