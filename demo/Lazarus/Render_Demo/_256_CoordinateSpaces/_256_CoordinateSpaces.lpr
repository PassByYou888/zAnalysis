program _256_CoordinateSpaces;

{
  Render_Demo 256 - Coordinate Spaces.  Lazarus/FPC port of
  S:\Render_Demo\_256_CoordinateSpaces (Delphi 13 / FMX).

  Scene rects in, pixels out: ScreenToScene, ScaleCamera and TDE4V / TV2R4
  rectangles are exercised side by side, including a rotated texture card drawn
  from a shrunk slot so the bounding box stays inside its cell.

  Live: CAMX, CAMY, ZOOM.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _256_CoordinateSpacesScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Coordinate Spaces';

  Scene := NewCoordinateSpacesScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
