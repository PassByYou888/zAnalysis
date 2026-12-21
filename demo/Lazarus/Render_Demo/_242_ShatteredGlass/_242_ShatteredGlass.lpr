program _242_ShatteredGlass;

{
  Render_Demo 242 - Shattered Glass.  Lazarus/FPC port of
  S:\Render_Demo\_242_ShatteredGlass (Delphi 13 / FMX).

  Three impacts, layered wedge shards and jagged ring cracks, all deterministic.

  Live: RADIUS, RAYS, PULSE.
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
  _242_ShatteredGlassScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Shattered Glass';

  Scene := NewShatteredGlassScene;
  RunDemo(Scene, True);
end.
