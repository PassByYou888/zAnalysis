program _233_Starfield;

{
  Render_Demo 233 - Nebula starfield.  Lazarus/FPC port of
  S:\Render_Demo\_233_Starfield (Delphi 13 / FMX).

  Two fBm cloud fields, a gaussian galactic band, five density stops, three
  hash-driven star layers and one soft dust lane.

  Live: DENSITY, DRIFT, HUE.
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
  _233_StarfieldScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Nebula Starfield';

  Scene := NewStarfieldScene;
  RunDemo(Scene, True);
end.
