program _304_RibbonLab;

{
  Render_Demo 304 - Catmull Rom Ribbon.  The original
  S:\Render_Demo\_304_RibbonLab fills its "curvature" buckets with the absolute x
  component of the unit tangent - a direction histogram, not bending - never uses the
  tension slider it prints, truncates its sample count at S div 16 and leaves the
  remainder holding the previous frame's coordinates, strokes a closed outline without
  its closing segment, and strokes the body at a constant width while the rims breathe.
  The port measures turn per unit arc, drives a cardinal spline from the slider (which
  is Catmull-Rom at 0.5), distributes the sampling remainder, closes the outline, and
  strokes each segment at its local width.

    01 THE STRIP
       Sixteen controls, a periodic spline, two rims offset along the normal, one thick
       segment per sample pair at the local half width, controls left visible.
    02 CURVATURE
       Turn per unit arc, peak per bucket.  Where kappa * halfwidth reaches one the two
       rims cross on the inside of the turn, and that count is reported.

  Live: SAMPLES, WIDTH, TENSION.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _304_RibbonLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Catmull Rom Ribbon';

  Scene := NewRibbonScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.