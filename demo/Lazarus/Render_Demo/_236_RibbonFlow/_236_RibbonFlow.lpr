program _236_RibbonFlow;

{
  Render_Demo 236 - Ribbon flow.  Lazarus/FPC port of
  S:\Render_Demo\_236_RibbonFlow (Delphi 13 / FMX).

  Static fBm background plus three layers of two-sine ribbons, each stroked as a
  wide faint halo and a narrow bright core.

  Live: FLOW (phase speed), AMP, GLOW.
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
  _236_RibbonFlowScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Ribbon Flow';

  Scene := NewRibbonFlowScene;
  RunDemo(Scene, True);
end.
