program _224_DirectComposite;

{
  Render_Demo 224 - Direct Composite.  Lazarus/FPC port of
  S:\Render_Demo\_224_DirectComposite (Delphi 13 / FMX).

  One command list per repaint: eight scan bands, three rotated slabs, three
  ellipses, a rotated frame and an eleven point star - all primitives, no
  texture, no bitmap of the subject.

  Live: ROTATE (degrees), SCALE, PULSE (star radius).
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
  _224_DirectCompositeScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Direct Composite';

  Scene := NewDirectCompositeScene;
  RunDemo(Scene, True);
end.
