program _270_FilterPipelineLab;

{
  Render_Demo 270 - Filter Pipeline Lab.  Lazarus/FPC port of
  S:\Render_Demo\_270_FilterPipelineLab (Delphi 13 / FMX).

  A 144 x 144 synthetic test image through a blur / Sobel / mask / dither
  pipeline, each stage priced in PSNR.

  Live: SIGMA, EDGE TH.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _270_FilterPipelineLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Filter Pipeline Lab';

  Scene := NewFilterPipelineScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
