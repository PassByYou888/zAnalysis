program _277_MotionBlockLab;

{
  Render_Demo 277 - Motion Block Mask Lab.  Lazarus/FPC port of
  S:\Render_Demo\_277_MotionBlockLab (Delphi 13 / FMX).

  Z.MemoryRaster.Motion plus the morphology chain in Z.MemoryRaster: a 16 px
  block grid of mean luma compared against a background model and against the
  next frame, then a binarized residual plane closed, opened and segmented into
  connected pools whose largest area is checked against Pi * 26^2.

  Live: MASK THRESHOLD, MIN SEGMENT.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _277_MotionBlockLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Motion Block Mask Lab';

  Scene := NewMotionBlockScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
