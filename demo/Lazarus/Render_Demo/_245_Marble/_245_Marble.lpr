program _245_Marble;

{
  Render_Demo 245 - Marble Strata.  Lazarus/FPC port of
  S:\Render_Demo\_245_Marble (Delphi 13 / FMX).

  Domain-warped calcite veins in dark green stone, with gold flecks.

  Live: SCALE, VEINS, FLOW.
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
  _245_MarbleScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Marble Strata';

  Scene := NewMarbleScene;
  RunDemo(Scene, True);
end.
