program _230_Kaleidoscope;

{
  Render_Demo 230 - Kaleidoscope.  Lazarus/FPC port of
  S:\Render_Demo\_230_Kaleidoscope (Delphi 13 / FMX).

  Polar coordinates with the angle folded into one half-sector and mirrored:
  the result is exactly N-fold symmetric, and SPIN rotates the motif without
  breaking the symmetry.

  Live: SECTORS (fold count), SPIN (degrees), ZOOM.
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
  _230_KaleidoscopeScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Kaleidoscope';

  Scene := NewKaleidoscopeScene;
  RunDemo(Scene, True);
end.
