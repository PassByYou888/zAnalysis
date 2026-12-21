program _300_VoronoiLab;

{
  Render_Demo 300 - Voronoi Fracture.  The original
  S:\Render_Demo\_300_VoronoiLab cuts every cell against every other site with
  Sutherland-Hodgman and never touches a neighbour graph.  The port keeps exactly
  that, caches the polygons against the cell count, and repairs one real defect of
  the source: the rotation angle of a shard was declared and never assigned, so the
  FMX build spun every shard by whatever the stack held.

    01 CLIPPED CELLS
       Up to three hundred shards of a glass plate, each filled by the area of its
       own polygon and turned about its centroid, with the site of every cell left
       visible as a dot.
    02 CELL AREA
       The distribution that drives the ramp, in sixteen bins.  The cells partition
       the unit square, so their areas must sum to one: that sum is checked on every
       run and is the page's strongest proof that the clip is intact.

  Live: CELLS (site count), EXPLODE (shard offset), SPIN (shard rotation).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _300_VoronoiLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Voronoi Fracture';

  Scene := NewVoronoiScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
