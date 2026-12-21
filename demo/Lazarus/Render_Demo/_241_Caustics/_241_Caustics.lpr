program _241_Caustics;

{
  Render_Demo 241 - Caustic Web.  Lazarus/FPC port of
  S:\Render_Demo\_241_Caustics (Delphi 13 / FMX).

  Five interfering wave fields; the near-zero sums become the bright filaments.

  Live: SCALE, FLOW, GLOW.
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
  _241_CausticsScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Caustic Web';

  Scene := NewCausticsScene;
  RunDemo(Scene, True);
end.
