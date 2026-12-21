program _324_Scene3DGraph;

{
  Render_Demo 324 - 3D Scene Graph.

  Subject: Z.DrawEngine.Coord3D.Scene, the scene management half of the software
  3D system.  Z.DrawEngine.Coord3D projects, but it owns no scene: every frame a
  caller pushes primitives again and nothing remembers where they were.  This
  unit adds a persistent node tree with one world matrix per node, per node
  culling, picking, and a two pass flush (world, then overlay).

  The page has three panels, each with its own TC3SceneGraph:
    01 TREE / INHERITANCE  a turntable group owns six boxes and six billboard
                           labels; two of them print local and world position,
                           so the inheritance is a measured number.
    02 TRANSFORM STACK     one box with yaw / pitch / roll, an axes child and a
                           scaled child box that follows the parent matrix.
    03 CULL / PICK         twenty four boxes on a turning spiral, culled every
                           frame, four fixed screen probes answered by PickRay,
                           and the hit box repainted in the same frame.

  Live parameters: SPIN, TILT, ZOOM.  The host owns SPEED, ANIMATE, RESET,
  SNAPSHOT, and the GL / software presentation toggle; this scene runs on both
  presenters without a line of change.

  Files, all beside the exe and prefixed with the exe name, are written by the
  host: _324_Scene3DGraph_run.log and _324_Scene3DGraph_screen.png.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _324_Scene3DGraphScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / 3D Scene Graph';

  Scene := NewScene3DGraphScene;
  { Design fixed: the page is authored in 1600 x 900 units while the view beside
    the deck is narrower.  Without this flag the backend maps one design unit to
    one surface pixel and the right hand panel is cut off; with it the complete
    design box is fitted, aspect kept, letterboxed. }
  RunDemo(Scene, True);
end.
