program _199_Learn_RecommendNews;

{ Learn demo 199 - news recommender against a popularity baseline.
  Lazarus/FPC port.

  Chart: topic affinity per reader, content versus popularity slate and the
  cold-reader case; all drawn by Z.DrawEngine into one TMRaster and presented
  by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _199_Learn_RecommendNews_preview.png   chart raster
    _199_Learn_RecommendNews_ui.png        whole-window capture
    _199_Learn_RecommendNews_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _199_Learn_RecommendNews_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _199_Learn_RecommendNews_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.RecommendNews';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.RecommendNews - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.RecommendNews (90 readers, 80 stories, 8 topics).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.Recommend content ranking compared with a popularity baseline.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
