program _235_IsometricCity;

{
  Render_Demo 235 - Isometric city.  Lazarus/FPC port of
  S:\Render_Demo\_235_IsometricCity (Delphi 13 / FMX).

  A 15 x 15 lot grid in isometric projection, painted diagonally so occlusion
  is real.  Walls, lit windows, roof outlines and antennas, all deterministic.

  Live: HEIGHT, SCALE, DENSITY.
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
  _235_IsometricCityScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Isometric City';

  Scene := NewIsometricCityScene;
  RunDemo(Scene, True);
end.
