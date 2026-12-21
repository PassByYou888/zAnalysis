program _249_NeonHorizon;

{
  Render_Demo 249 - Neon Horizon.  Lazarus/FPC port of
  S:\Render_Demo\_249_NeonHorizon (Delphi 13 / FMX).

  Synthwave: banded sun, ridge silhouettes and a perspective floor grid that
  converges on the vanishing point.

  Live: SUN, GRID, PULSE.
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
  _249_NeonHorizonScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Neon Horizon';

  Scene := NewNeonHorizonScene;
  RunDemo(Scene, True);
end.
