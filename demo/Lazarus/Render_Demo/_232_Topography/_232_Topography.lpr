program _232_Topography;

{
  Render_Demo 232 - Topographic relief.  Lazarus/FPC port of
  S:\Render_Demo\_232_Topography (Delphi 13 / FMX).

  Five-octave fBm terrain, coloured by altitude, shaded by its own gradient and
  cut by contour bands whose width follows that same gradient.

  Live: FREQ, CONTOUR (band count), FLOW (drift).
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
  _232_TopographyScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Topographic Relief';

  Scene := NewTopographyScene;
  RunDemo(Scene, True);
end.
