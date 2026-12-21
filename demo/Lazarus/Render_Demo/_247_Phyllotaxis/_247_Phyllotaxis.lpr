program _247_Phyllotaxis;

{
  Render_Demo 247 - Phyllotaxis.  Lazarus/FPC port of
  S:\Render_Demo\_247_Phyllotaxis (Delphi 13 / FMX).

  2200 seeds on a golden-angle spiral, composited additively in pixels.

  Live: SEEDS, SCALE, SPIN.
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
  _247_PhyllotaxisScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Phyllotaxis';

  Scene := NewPhyllotaxisScene;
  RunDemo(Scene, True);
end.
