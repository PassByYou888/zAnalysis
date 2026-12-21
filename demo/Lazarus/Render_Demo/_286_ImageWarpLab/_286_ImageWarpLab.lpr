program _286_ImageWarpLab;

{
  Render_Demo 286 - Image Warp Lab.  Lazarus/FPC port of
  S:\Render_Demo\_286_ImageWarpLab (Delphi 13 / FMX).

  One 288 x 180 bitmap, no mesh and no quad: a warp is N vertical strip
  rectangles, each with its own source and destination rectangle.  Three curves
  are built from that one mechanism - a travelling sine, a lens that squeezes
  columns towards the middle, and a radial ripple - and the page measures what it
  drew: the true curve against the twelve bar staircase, a seam table over five
  strip counts, and the widest step at full bend.

  The picture is an asset beside the exe: _286_ImageWarpLab_photo.png is loaded
  when present, otherwise the built-in landscape is generated and saved there.

  Live: STRIPS, BEND, PHASE.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _286_ImageWarpLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Warp Lab';

  Scene := NewWarpScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.