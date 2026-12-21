program _257_TextMatrix;

{
  Render_Demo 257 - Text Matrix.  Lazarus/FPC port of
  S:\Render_Demo\_257_TextMatrix (Delphi 13 / FMX).

  Text at every anchor: DrawText_L/C/R, segmented expressions, DrawTextInScene
  with rotation and zoom, draw-with-shadow, plus DrawTextPackingInScene.

  Live: ROTATE, ZOOM, SHADOW.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _257_TextMatrixScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Text Matrix';

  Scene := NewTextMatrixScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
