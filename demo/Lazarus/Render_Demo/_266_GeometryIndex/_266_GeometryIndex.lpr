program _266_GeometryIndex;

{
  Render_Demo 266 - Geometry Suite Index.  Lazarus/FPC port of
  S:\Render_Demo\_266_GeometryIndex (Delphi 13 / FMX).

  A contact sheet, not a lab: five tiles describing the geometry demos and one
  legend tile naming the unit each one exercises.  The source declared GLYPH
  SPIN and never read it; here it turns the glyph accents so the automation
  captures differ per frame.

  Live: GLYPH SPIN.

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
  _266_GeometryIndexScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Geometry Suite Index';

  Scene := NewGeometryIndexScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.