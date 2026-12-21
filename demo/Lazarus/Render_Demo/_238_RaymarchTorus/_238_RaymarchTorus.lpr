program _238_RaymarchTorus;

{
  Render_Demo 238 - Raymarched torus.  Lazarus/FPC port of
  S:\Render_Demo\_238_RaymarchTorus (Delphi 13 / FMX).

  A signed-distance torus, sphere-traced at 480 x 270, shaded with a key light,
  a rim term, a specular highlight and a warm bounce.

  Live: TILT (radians), ZOOM, LIGHT.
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
  _238_RaymarchTorusScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Raymarched Torus';

  Scene := NewRaymarchScene;
  RunDemo(Scene, True);
end.
