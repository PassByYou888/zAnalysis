program _271_ImagingLearnIndex;

{
  Render_Demo 271 - Imaging and Learning Index.  Lazarus/FPC port of
  S:\Render_Demo\_271_ImagingLearnIndex (Delphi 13 / FMX).

  A contact sheet for the second imaging / learning batch: four tiles with hand
  drawn glyphs, the unit each lab exercises, and the run contract.

  Live: ACCENT.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _271_ImagingLearnIndexScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Imaging and Learning Index';

  Scene := NewImagingLearnIndexScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
