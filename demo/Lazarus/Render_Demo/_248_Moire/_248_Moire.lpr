program _248_Moire;

{
  Render_Demo 248 - Moire Interference.  Lazarus/FPC port of
  S:\Render_Demo\_248_Moire (Delphi 13 / FMX).

  Three rotated gratings with per-channel frequency offsets, plus a fine
  127-cycle texture that keeps the op-art lines visible at 1:1.

  Live: FREQ, ANGLE, FLOW.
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
  _248_MoireScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Moire Interference';

  Scene := NewMoireScene;
  RunDemo(Scene, True);
end.
