program _181_Learn_ChurnScoring;

{
  Learn demo 181 - subscription churn propensity with a capacity-limited
  contact budget.  Lazarus/FPC port.

  Chart: score distribution (churn vs stay) and cumulative gains on the left,
  the interpretation panel on the right, KPI row underneath; all drawn by
  Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _181_Learn_ChurnScoring_preview.png   chart raster
    _181_Learn_ChurnScoring_ui.png        whole-window capture
    _181_Learn_ChurnScoring_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _181_Learn_ChurnScoring_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _181_Learn_ChurnScoring_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.ChurnScoring';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.ChurnScoring - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ChurnScoring (700 synthetic subscribers, logit propensity).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn logit classifier, stratified 70/30 split, top-20% contact budget.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
