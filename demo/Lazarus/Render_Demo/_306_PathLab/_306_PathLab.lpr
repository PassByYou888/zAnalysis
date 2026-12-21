program _306_PathLab;

{
  Render_Demo 306 - A Star on a Grid.  The original S:\Render_Demo\_306_PathLab
  calls its Reset only while `GW*GH > 47*35` or `not Started`; the largest grid it
  allows is 48 x 31 = 1488, well under that bound, and `Started` is only ever set to
  True - so the maze is rebuilt exactly once, in the constructor.  After that no slider
  does anything, and because the search exits on `Found` and nothing clears it, the page
  freezes on the frame the goal is reached.  Its cost histogram divides by the mean
  closed cost times 1.6 and clamps, so every cell past that lands in the last bar, and
  its x axis is a bucket index rather than a cost.  Nothing checked the answer at all.

  The port rebuilds on a parameter change, reopens a finished search after two frames,
  spends a partial budget before the first frame and times it separately, bins against
  the real deepest cost with the cost itself on the axis, and cross-checks every maze
  against a breadth first search - which for unit cost and an admissible heuristic must
  return the same step count.

    01 THE SEARCH
       Walls in cold slate, closed cells shaded by their g against the deepest g, the
       frontier in amber, the answer as one bright polyline walked back through the
       parent links.  Start and goal are single cells.
    02 COST DISTRIBUTION
       How many closed cells sat at each cost, binned over the deepest cost reached.

  Live: GRID, WALLS, EXPAND.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _306_PathLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / A Star on a Grid';

  Scene := NewPathScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
