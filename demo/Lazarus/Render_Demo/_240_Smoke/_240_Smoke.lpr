program _240_Smoke;

{
  Render_Demo 240 - Smoke Advection.  Lazarus/FPC port of
  S:\Render_Demo\_240_Smoke (Delphi 13 / FMX).

  Two domain-warp fields displace a turbulent density field; the crest of the
  second field gets an emissive rim.

  Live: WARP, DENSITY, FLOW.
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
  _240_SmokeScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Smoke Advection';

  Scene := NewSmokeScene;
  RunDemo(Scene, True);
end.
