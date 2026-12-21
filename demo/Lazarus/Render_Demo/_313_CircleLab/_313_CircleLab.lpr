program _313_CircleLab;

{
  Render_Demo 313 - Smallest Enclosing Circle.  The original S:\Render_Demo\_313_CircleLab
  plots Grow * 100 on its chart while the card and the caption print the radius itself, so
  the curve is in a unit nothing on the page names; it falls back to a two point support for
  a degenerate triple without ever comparing all three pairs; and it verifies the answer by
  checking that the points are inside the circle it just built, which a circle ten times too
  big would also pass.

  The port plots the radius, resolves a collinear triple by the widest of its three pairs,
  and proves the circle instead of describing it: the support points must sit on the boundary,
  the sampled growth curve must never fall, the same points in the reversed order must give
  the same circle at a different test count, and on the first forty points the whole answer is
  compared against an exhaustive search over every pair and every triple.

    01 THE CIRCLE
       Blue points, amber circle, pale support points on the boundary, red centre, and the
       method written beside the square the circle lives in.
    02 RADIUS GROWTH
       The radius after each prefix of the point order, in its own unit.

  Live: POINTS, SPREAD, SEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _313_CircleLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Smallest Enclosing Circle';

  Scene := NewCircleScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
