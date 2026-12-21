program _234_WireframeTorus;

{
  Render_Demo 234 - Wireframe torus.  Lazarus/FPC port of
  S:\Render_Demo\_234_WireframeTorus (Delphi 13 / FMX).

  A vector scene: 64 x 22 torus mesh, look-at / perspective projection, depth
  faded meridians and parallels over a faint floor grid.

  Live: ORBIT (degrees), HEIGHT (eye Z), FOV (degrees).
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
  _234_WireframeTorusScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Wireframe Torus';

  Scene := NewWireframeTorusScene;
  RunDemo(Scene, True);
end.
