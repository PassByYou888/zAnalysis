program _320_JuliaLab;

{
  Render_Demo 320 - Julia Raster.  The original S:\Render_Demo\_320_JuliaLab has the arithmetic
  right and picks its constant right: a point on the period three bulb keeps the set connected,
  where a point outside it turns the picture into dust.

  What it gets wrong is small.  The texture is 288 by 112, aspect 2.571, and it was drawn into
  whatever rectangle the cell offered, 826 by 314, aspect 2.630 - a 2.3 percent stretch, which for
  a fractal means slightly oval circles, the same class of defect as a contour drawn under two
  scales.  This port fits the picture to one scale and centres it, and prints the scale on the
  page.

  Its "second loop" check recomputed 48 columns of row zero with a copy of the loop that filled
  the raster, so it could only catch a typo in one of the two copies.  Three checks replace it:
  the histogram identity (bands plus set equals the pixel count), the colour read back from the
  finished raster against the palette of each sampled pixel's own orbit, and every column of row
  zero rather than 48 samples.

  The claim that the cost is pixels times iterations is measured instead of asserted: the inner
  steps actually executed are counted, so the page shows how much of the upper bound the field
  really uses.

    01 THE FIELD
       One orbit per pixel, coloured by how long it takes to escape, at one scale.
    02 ESCAPE BANDS
       Pixels per escape band, each bar carrying the colour of the pixels in it.

  Live: ITER, ZOOM, SPEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _320_JuliaLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Julia Raster';

  Scene := TJuliaScene.Create;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
