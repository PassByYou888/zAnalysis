program _318_ContourLab;

{
  Render_Demo 318 - Marching Squares.  The original S:\Render_Demo\_318_ContourLab has its sixteen
  case table right - all of it was re-derived against the crossing edges before this port - and
  then fails to prove it.  Its self test recomputes, for each endpoint, exactly the linear
  interpolation that placed that endpoint, so a segment sitting on the wrong edge would still pass
  the "every endpoint is on the level" check; and it only ever examines the first endpoint of each
  segment, so half the contour is never looked at.  Its topology test compares every edge key with
  every other key, which is quadratic in the segment count, and it never asks how many separate
  curves the level set has, although the subtitle promises one polyline.  Two silent capacities
  (8192 segments, 16384 keys) fit the grid only if no level ever crosses more than 86 percent of
  its cells.  And the drawing uses one scale horizontally and another vertically, stretching the
  lattice by about 27 percent, so the picture is not the field that was computed.

  The port keeps the table and makes it testable: every endpoint is located on an edge by its own
  coordinates and that edge's two corners must bracket the level, the edges used by each cell must
  equal the edges that cross the level, the level set is cut into connected curves with a union
  find so "one polyline" becomes a number on a card, the capacities are derived from the grid and
  a drop is counted instead of hidden, and the lattice is drawn with a single scale.

    01 THE LEVEL SET
       One segment per crossing cell, joined edge to edge, coloured by how steep the field is
       where the level cuts it.  The lattice frame shows the extent of the field.
    02 COASTLINE
       Segment count against the level over the whole sweep, with the current level as a cursor.

  Live: OCTAVES, ZOOM, SPEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _318_ContourLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Marching Squares';

  Scene := TContourScene.Create;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
