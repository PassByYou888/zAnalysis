program _227_MandelbrotSet;

{
  Render_Demo 227 - Mandelbrot Set.  Lazarus/FPC port of
  S:\Render_Demo\_227_MandelbrotSet (Delphi 13 / FMX).

  A 320 x 180 escape-time raster rebuilt every frame, coloured by the smooth
  continuous iteration count.  The camera drifts slowly around the seahorse
  valley point, so the picture animates without user input.

  Live: ITER (escape iterations), ZOOM (span divisor), HUE (palette rotation).
  Full-bleed page: the raster is drawn edge to edge and the chrome bands are
  laid over it, so DesignFixed = True.

  Automation: --auto [-frames=N] | --ui-shot[=<file>] | --deck-test |
              --p0= --p1= --p2= | --speed=
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _227_MandelbrotSetScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Mandelbrot Set';

  Scene := NewMandelbrotSetScene;
  RunDemo(Scene, True);
end.
