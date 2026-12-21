program _228_Metaballs;

{
  Render_Demo 228 - Metaballs.  Lazarus/FPC port of
  S:\Render_Demo\_228_Metaballs (Delphi 13 / FMX).

  Seven drifting inverse-square fields summed into one fluid boundary, with a
  hard rim at the iso level and a soft palette interior.  The 480 x 270 grid is
  rebuilt every frame over eight row blocks.

  Live: RADIUS (ball scale), SPEED (drift), THRESH (iso level).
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
  _228_MetaballsScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Metaballs';

  Scene := NewMetaballsScene;
  RunDemo(Scene, True);
end.
