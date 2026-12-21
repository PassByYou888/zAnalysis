program _197_Learn_Recommend;

{ Learn demo 197 - retail recommender comparison.  Lazarus/FPC port.

  Chart: sparse user/item matrix, side-by-side recommendation blend comparison
  and cold-start notes; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _197_Learn_Recommend_preview.png   chart raster
    _197_Learn_Recommend_ui.png        whole-window capture
    _197_Learn_Recommend_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _197_Learn_Recommend_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _197_Learn_Recommend_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.Recommend';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.Recommend - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.Recommend (120 users, 40 items, 5 categories).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.Recommend collaborative and content/popularity blends.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
