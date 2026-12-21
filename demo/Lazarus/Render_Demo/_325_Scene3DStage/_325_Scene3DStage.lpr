program _325_Scene3DStage;

{
  Render_Demo 325 - 3D Scene Stage.

  Second page for Z.DrawEngine.Coord3D.Scene.  _324 shows the node tree; this one
  shows what the graph does to a frame: fit a camera, sort far to near, flush the
  world pass, then flush the overlay pass so a label survives the solid in front
  of it.

    01 ORBIT STAGE    floor, three pedestals, three products and three billboard
                      labels in the overlay pass; the products turn, the
                      pedestals do not.
    02 PAINTER ORDER  five plates at five depths in one graph, emitted and sorted
                      WITHOUT drawing first, so the page can print the first and
                      the last depth of the sort.
    03 OVERLAY PASS   a near box covers a far box that keeps a label; the page
                      measures whether the label's projected point falls inside
                      the near box on screen and reports it.

  Live parameters: YAW, PITCH, DIST.  The host owns SPEED, ANIMATE, RESET,
  SNAPSHOT and the GL / software presentation toggle.

  Files, all beside the exe and prefixed with the exe name, are written by the
  host: _325_Scene3DStage_run.log and _325_Scene3DStage_screen.png.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _325_Scene3DStageScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / 3D Scene Stage';

  Scene := NewScene3DStageScene;
  { Design fixed: the page is authored in 1600 x 900 units; the view beside the
    deck is narrower, so the design box has to be fitted instead of mapped one
    design unit to one pixel, which would crop the right hand panel. }
  RunDemo(Scene, True);
end.
