program _269_SvmLab;

{
  Render_Demo 269 - SVM Classifier Lab.  Lazarus/FPC port of
  S:\Render_Demo\_269_SvmLab (Delphi 13 / FMX).

  Z.Learn.SVM multiclass RBF classifier over three concentric ring classes, with
  a 42 x 42 decision map, a confusion matrix with precision and recall, and a
  gamma sweep that plots train against held out accuracy.

  Live: C, GAMMA.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _269_SvmLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / SVM Classifier Lab';

  Scene := NewSvmLabScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
