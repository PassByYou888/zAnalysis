program _219_VectorPaths;

{
  Render_Demo 219 - Vector Paths.  Lazarus/FPC port of
  S:\Render_Demo\_219_VectorPaths (Delphi 13 / FMX).

  Three cards: a 220 point spiral polyline, a filled 11 point star with an edge,
  and a wave stroked twice (wide smoothed ribbon + thin centre line), plus a
  legend of the four path commands.

  Live: SPIRAL (radius scale), STARSPIN (degrees), WAVE (amplitude/phase).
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
  _219_VectorPathsScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Vector Paths';

  Scene := NewVectorPathsScene;
  RunDemo(Scene, True);
end.
