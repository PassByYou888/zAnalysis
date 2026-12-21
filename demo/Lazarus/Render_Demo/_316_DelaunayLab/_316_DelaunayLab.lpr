program _316_DelaunayLab;

{
  Render_Demo 316 - Delaunay Mesh.  The original S:\Render_Demo\_316_DelaunayLab never uses its
  own seed: Scatter hashes four index expressions and none of them carries FSeed, so moving the
  SEED slider throws the whole mesh away and rebuilds the identical one.  Its right hand cell
  divides the triangle count by 2n and calls that "the target", but a Delaunay triangulation of
  n points in general position has 2n - 2 - h triangles, where h is the number of points on the
  convex hull, so the percentage can never reach 100 and the "target" line is unreachable by
  construction.  Its history is sampled with Stride = n div 64 and capped at 64 slots, so at
  n = 140 the last fourteen insertions are never recorded, and the plot pads the missing tail by
  repeating the last value, which draws a flat line that is not data.  The '2n' axis label sits
  at the top of the plot while the 1.0 grid line sits five sixths of the way down.  Its frame
  card adds this frame's insert time to the previous frame's draw time.  And the only correctness
  check looks at the circumcircles of the finished mesh, which is right, but nothing checks that
  the mesh is a triangulation at all.

  The port seeds the scatter with FSeed, records exactly 64 samples at exact insertion indices,
  plots the measured triangle count against Euler's prediction 2n - 2 - h with the hull computed
  at every sample, verifies the identity exactly, verifies Euler's formula V - E + F = 2 and
  3F = 2E - h on the finished mesh, verifies the empty circumcircle property for every triangle
  against every inserted point, and labels the frame card as last.

    01 THE MESH
       The triangulation after the recorded insertions, with the triangles rebuilt by the newest
       point in amber.  Square canvas, one scale for both axes.
    02 TRIANGLES
       Measured triangles per insertion against Euler's prediction 2n - 2 - h.

  Live: POINTS, SEED, RATE.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _316_DelaunayLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Delaunay Mesh';

  Scene := NewDelaunayScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
