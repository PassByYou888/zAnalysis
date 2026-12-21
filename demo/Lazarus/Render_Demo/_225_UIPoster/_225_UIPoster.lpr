program _225_UIPoster;

{
  Render_Demo 225 - UI Poster.  Lazarus/FPC port of
  S:\Render_Demo\_225_UIPoster (Delphi 13 / FMX).

  A full poster page built from type, boxes and bars: no bitmap, no control
  tree, only DrawEngine commands evaluated per frame.

  Live: PROGRESS (build meter), SHIFT (side card offset in px), PULSE (bar
  chart amplitude).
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
  _225_UIPosterScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / UI Poster';

  Scene := NewUIPosterScene;
  RunDemo(Scene, True);
end.
