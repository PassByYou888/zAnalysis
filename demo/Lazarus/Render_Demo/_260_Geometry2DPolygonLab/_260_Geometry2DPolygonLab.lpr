program _260_Geometry2DPolygonLab;

{
  Render_Demo 260 - Polygon and Packing Lab.  Lazarus/FPC port of
  S:\Render_Demo\_260_Geometry2DPolygonLab (Delphi 13 / FMX).

  Convex hull, constrained triangulation and rectangle packing, all driven by
  Z.Geometry2D with a live point count and a live packing strategy.

  Live: POINTS, PACK STYLE.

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
  _260_Geometry2DPolygonLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Polygon and Packing Lab';

  Scene := NewPolygonLabScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
