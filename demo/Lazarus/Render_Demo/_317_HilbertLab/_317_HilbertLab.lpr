program _317_HilbertLab;

{
  Render_Demo 317 - Hilbert Ranges.  The original S:\Render_Demo\_317_HilbertLab builds a space
  filling index and then asks a tall strip for its cells, which is the right question: in row
  order a tall strip costs one run per row it crosses, so the shape of the query decides whether
  a curve index is worth anything.  What the original never does is measure the answer it claims.
  Its subtitle says the curve needs "a handful" of runs, but the figure is never compared against
  a second derivation, never averaged into a number that is printed, and never swept: the page
  shows one position of the strip and lets the reader assume.  It also scales the run chart's
  vertical range by the maximum of the row series and then special cases only the newest curve
  sample, so a curve reading above every row reading in the window is drawn off the top of the
  plot; it shifts the history one way and then draws index zero at the left, which puts the
  newest sample at the oldest end of the chart; and ORDER is clamped to 2 in the drawing code
  while the slider offers 3 to 5, so the two disagree about what is legal.

  The port keeps the index exactly as it is and puts the claim on trial: the row order count is
  checked against the number of rows the strip actually enters (a second derivation, not a copy
  of the same loop), the curve count is recounted by walking the index in order, the strip is run
  through a full period of ninety six positions and every position is asked whether the curve is
  cheaper, and the card prints the measured ratio instead of the word "handful".

    01 THE CURVE
       The visiting order, blue first and amber last, with the cells the strip caught washed in
       and the strip itself drawn on top.  Square canvas, one scale for both axes.
    02 RUNS PER FRAME
       Disjoint index ranges the same strip needs in curve order and in row order, over the
       window that has actually been measured.

  Live: ORDER, SPEED, WIDTH.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _317_HilbertLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Hilbert Ranges';

  Scene := THilbertScene.Create;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
