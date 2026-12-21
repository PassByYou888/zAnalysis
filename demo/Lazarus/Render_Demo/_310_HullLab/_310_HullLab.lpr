program _310_HullLab;

{
  Render_Demo 310 - Convex Hull Sweep.  The original S:\Render_Demo\_310_HullLab draws
  four horizontal lines at fixed fractions of the box and calls them the caliper lines;
  they touch nothing, they are horizontal at every angle, and no caliper is computed for
  them, while the chart's numbers come from real caliper widths over the hull.  It plots
  WidthByAngle * 100 on the chart while the card prints the width itself, and it stretches
  a unit-square measurement across a stage cell three times wider than it is tall.  Its
  footer promises that ten times the points cost about the same, next to an insertion
  sort, which costs a hundred times.

  The port computes the support lines for four real directions, draws the two lines the
  set touches and the diameter between the touching vertices, plots the width in its own
  unit with degrees on the x axis, draws the set square, sorts with a quicksort, and
  measures the scaling claim on the page: 40 against 400 points, minimum of three runs.
  It also checks the hull instead of assuming it - winding, containment of every point, a
  triangulated area against the shoelace one, the isoperimetric bound, the caliper at 0
  and 90 degrees against the bounding box, the sort order, determinism, and the scaling.

    01 THE SET
       Blue scatter, amber hull, and four caliper pairs: each colour is a direction, the
       two lines of a colour are where the set touches that direction, and the short
       segment between the touching vertices is the width it measures.
    02 WIDTH SWEEP
       That width over half a turn, in degrees.

  Live: POINTS, SPREAD, SEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _310_HullLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Convex Hull Sweep';

  Scene := NewHullScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.