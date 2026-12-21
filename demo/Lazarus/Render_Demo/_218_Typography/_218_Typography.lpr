program _218_Typography;

{
  Render_Demo 218 - Typography Under Control.  Lazarus/FPC port of
  S:\Render_Demo\_218_Typography (Delphi 13 / FMX).

  A type specimen drawn with DrawText only: a 92 pt editorial statement, a five
  step type scale, a multi-line paragraph and one rotated label.  Three live
  parameters: TRACK (drift), WEIGHT (size multiplier) and ROTATE.

  The page authors itself in 1600 x 900, so the host letterboxes it
  (DesignFixed = True).  See ..\Common\RenderDemo.Host.pas for the rationale.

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
  _218_TypographyScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Typography';

  Scene := NewTypographyScene;
  RunDemo(Scene, True);
end.
