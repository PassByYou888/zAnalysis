program _246_HexMosaic;

{
  Render_Demo 246 - Hex Mosaic.  Lazarus/FPC port of
  S:\Render_Demo\_246_HexMosaic (Delphi 13 / FMX).

  A honeycomb of tinted glass tiles: rim, fill, two bevel facets, one specular
  edge per cell, plus a few emissive dots.

  Live: CELL, GLOW, PULSE.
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
  _246_HexMosaicScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Hex Mosaic';

  Scene := NewHexMosaicScene;
  RunDemo(Scene, True);
end.
