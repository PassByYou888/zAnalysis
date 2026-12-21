program _243_VortexParticles;

{
  Render_Demo 243 - Vortex Particles.  Lazarus/FPC port of
  S:\Render_Demo\_243_VortexParticles (Delphi 13 / FMX).

  Five logarithmic arms, 3200 deterministic particles with tangential trails.

  Live: SPIN, COUNT, GLOW.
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
  _243_VortexParticlesScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Vortex Particles';

  Scene := NewVortexParticlesScene;
  RunDemo(Scene, True);
end.
