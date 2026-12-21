program _237_Mandala;

{
  Render_Demo 237 - Radial mandala.  Lazarus/FPC port of
  S:\Render_Demo\_237_Mandala (Delphi 13 / FMX).

  A vector mandala: 72 spokes, five rings, 72 rim ticks, four petal rings
  (18 / 18 / 12 / 8), an eight-point star and 24 glow points, over a static
  fBm backdrop.

  Live: SPIN, SCALE, GLOW.
  Full-bleed page: DesignFixed = True.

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
  _237_MandalaScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Radial Mandala';

  Scene := NewMandalaScene;
  RunDemo(Scene, True);
end.
