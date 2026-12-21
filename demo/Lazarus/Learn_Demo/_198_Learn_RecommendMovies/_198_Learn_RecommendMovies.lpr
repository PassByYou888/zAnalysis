program _198_Learn_RecommendMovies;

{ Learn demo 198 - movie recommender with a content channel for cold start.
  Lazarus/FPC port.

  Chart: genre affinity of one user, collaborative versus content ranking and
  the cold-start title placement; all drawn by Z.DrawEngine into one TMRaster
  and presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _198_Learn_RecommendMovies_preview.png   chart raster
    _198_Learn_RecommendMovies_ui.png        whole-window capture
    _198_Learn_RecommendMovies_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _198_Learn_RecommendMovies_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _198_Learn_RecommendMovies_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.RecommendMovies';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.RecommendMovies - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.RecommendMovies (150 users, 60 titles, 6 genres).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.Recommend collaborative channel plus genre content channel.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
