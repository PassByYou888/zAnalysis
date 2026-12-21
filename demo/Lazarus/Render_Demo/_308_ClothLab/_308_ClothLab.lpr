program _308_ClothLab;

{
  Render_Demo 308 - Verlet Cloth.  The original S:\Render_Demo\_308_ClothLab pins the
  whole top row, so every column hangs the same length and the hem is a straight line,
  while the caption underneath claims the hem hangs lowest at the middle: the model
  cannot produce the picture the text describes.  It also corrects every link in both
  directions, which makes each one a rigid rod and turns the sheet into a net, and it
  measures strain inside the last solver pass - before that pass has done its work - so
  the residual it prints is always one pass stale.  Its positions were normalized to
  0.80 x 0.62 and then scaled by the cell's width and height, stretching every
  horizontal link 2.7 times against a vertical one on this stage; and its guard
  `AvgSag <= 0.14` compared the mean hem against the initial height of the last row,
  which is 0.76, so it could never fire.

  The port pins only the two top corners, makes links tension-only, measures the
  residual in a separate walk after all passes and reports stretch only (a slack link
  is not a strained link), works in lattice units with a single draw scale, runs four
  substeps a frame so the sheet converges to one percent instead of forty, and warms
  the cloth up for 400 substeps so the first captured frame holds a drape rather than a
  grid of straight lines.

    01 THE CLOTH
       Link colour is strain against the worst link on screen, so the load path from the
       two pins is what lights up; the faint diagonals are the shear links.
    02 SAG ACROSS
       Hem depth per column, in cells below the pin line.

  Live: COLS, RELAX, WIND.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _308_ClothLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Verlet Cloth';

  Scene := NewClothScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.