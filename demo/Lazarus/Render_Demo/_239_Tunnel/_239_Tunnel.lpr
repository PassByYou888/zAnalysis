program _239_Tunnel;

{
  Render_Demo 239 - Hyperspace tunnel.  Lazarus/FPC port of
  S:\Render_Demo\_239_Tunnel (Delphi 13 / FMX).

  A warped polar field: radius becomes depth, depth drives rings and an fBm
  warp, the angle drives 24 panels, and the centre is a hot vanishing point.

  Live: TWIST, FLOW, RINGS.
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
  _239_TunnelScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Hyperspace Tunnel';

  Scene := NewTunnelScene;
  RunDemo(Scene, True);
end.
