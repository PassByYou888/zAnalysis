program _307_LSystemLab;

{
  Render_Demo 307 - L System Garden.  The original S:\Render_Demo\_307_LSystemLab
  writes each turtle segment with ONE cursor increment while every reader of that
  array steps by two: the drawing loop paints (0,1), (2,3), (4,5) and skips every other
  stroke, and the level histogram samples half the points.  So the source plant is a
  scatter of unconnected dashes, and its segment count and its histogram are both half
  of the truth - consistently wrong, which is why the page never contradicted itself.
  Its caption also claims every level carries four times the segments of the one above
  it; the rule is F -> F[+F]F[-F][F], where the leading F stays at its own level, so
  the counts are C(depth-1,k) * 3^k and peak one level short of the tips.  And its
  string is built by appending, which walks the whole prefix through the allocator once
  per letter.

  The port writes two points per segment so the writer and the readers agree, sizes the
  rewrite buffer once per iteration, and checks three things the page depends on: the
  point count pairs up, the histogram sums to the segment count, and every level's
  count matches C(depth-1,k) * 3^k.

    01 THE PLANT
       One scale for both axes so the angle on the slider is the angle a reader sees;
       bark to leaf as the level climbs; leaf dots only at the tips.
    02 GROWTH BY LEVEL
       Segments owned by each level, read off the turtle walk rather than predicted.

  Live: DEPTH, ANGLE, SHRINK.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _307_LSystemLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / L System Garden';

  Scene := NewLSystemScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.