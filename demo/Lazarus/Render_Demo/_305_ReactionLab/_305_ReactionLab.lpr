program _305_ReactionLab;

{
  Render_Demo 305 - Gray Scott Fields.  The original S:\Render_Demo\_305_ReactionLab
  steps its field twice per frame and never warms it up, so a three frame page shows
  the twelve seed dots still sitting where they were dropped; it reads the GRID slider
  into every index but only seeds in the constructor, so moving that slider shears the
  rows into each other; it multiplies its histogram input by three and clamps, which
  throws every cell above 0.333 into the top bucket and every cell that never reacted
  into the bottom one, giving a chart of one bar plus a dead run; it calls a four
  neighbour stencil a "nine point laplacian"; at 96 it draws 2x2 averaged blocks, so
  the page shows a 48x48 field and calls it the field; and it stretches its square grid
  across a 800 by 314 box.  The port warms the field once and times that separately,
  reseeds on a grid change, plots only the cells that reacted over a stated interval,
  calls the stencil five point, writes one texel per cell into a raster drawn as a
  single quad, and keeps the field square - with a zoom of the busiest window and the
  colour scale in the space that leaves.

    01 THE FIELD
       Two scalar fields, feed and kill, explicit Euler, two passes a frame.  A full
       view with the zoom window marked, then that window at magnification, one texel
       per cell drawn as a single quad.
    02 CONCENTRATION
       How much B sits in each of twenty four buckets across 0 to 0.5, over the cells
       that reacted only; the rest are counted on the caption.

  Live: GRID, FEED, KILL.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _305_ReactionLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Gray Scott Fields';

  Scene := NewReactionScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
