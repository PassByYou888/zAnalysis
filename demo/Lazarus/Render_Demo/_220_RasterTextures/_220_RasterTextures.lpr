program _220_RasterTextures;

{
  Render_Demo 220 - Procedural Textures.  Lazarus/FPC port of
  S:\Render_Demo\_220_RasterTextures (Delphi 13 / FMX).

  Three pattern fields produced only by draw commands: a checker FillBox loop,
  a 24x12 gradient grid, and four orbs of five concentric halo rings.  Nothing
  here allocates a raster or a bitmap.

  Live: TILE (cell size), SCROLL (offset), GLOW (halo alpha).
  The page authors itself in 1600 x 900, so DesignFixed = True.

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
  _220_RasterTexturesScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Procedural Textures';

  Scene := NewRasterTexturesScene;
  RunDemo(Scene, True);
end.
