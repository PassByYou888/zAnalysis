program _244_GodRays;

{
  Render_Demo 244 - Volumetric Light.  Lazarus/FPC port of
  S:\Render_Demo\_244_GodRays (Delphi 13 / FMX).

  Angular shafts through a warped fog field, with a warm gaussian source.

  Live: SHAFTS, FOG, GLOW.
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
  _244_GodRaysScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Volumetric Light';

  Scene := NewGodRaysScene;
  RunDemo(Scene, True);
end.
