program _231_VoronoiCells;

{
  Render_Demo 231 - Voronoi cells.  Lazarus/FPC port of
  S:\Render_Demo\_231_VoronoiCells (Delphi 13 / FMX).

  Forty-eight drifting seeds; each texel is painted with the nearest seed's
  colour and the distance gap to the second nearest seed becomes the border.

  Live: WARP (domain bend), EDGE (border weight), SPEED (drift).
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
  _231_VoronoiCellsScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Voronoi Cells';

  Scene := NewVoronoiScene;
  RunDemo(Scene, True);
end.
