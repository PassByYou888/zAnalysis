program _283_ImageSamplingLab;

{
  Render_Demo 283 - Image Sampling Lab.  Lazarus/FPC port of
  S:\Render_Demo\_283_ImageSamplingLab (Delphi 13 / FMX).

  The shared 1024 x 640 photograph reduced to 120 .. 480 px wide three ways -
  nearest neighbour, repeated exact halving and an exact area average - plus an
  amplified difference map of the first against the third.  A 1 : 1 loupe shows
  the footprint of one output pixel on the source, and a bar chart shows the
  contrast the 2 px checker keeps under each path.

  Live: TARGET WIDTH, DETAIL X, DIFF GAIN.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _283_ImageSamplingLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Sampling Lab';

  Scene := NewImageSamplingScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.