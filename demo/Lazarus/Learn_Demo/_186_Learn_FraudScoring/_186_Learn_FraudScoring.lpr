program _186_Learn_FraudScoring;

{
  Learn demo 186 - payment fraud scoring with a cost-sensitive alert threshold.
  Lazarus/FPC port.

  Chart: score distribution, precision-recall view, cost curve and KPI row; all
  drawn by Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _186_Learn_FraudScoring_preview.png   chart raster
    _186_Learn_FraudScoring_ui.png        whole-window capture
    _186_Learn_FraudScoring_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _186_Learn_FraudScoring_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _186_Learn_FraudScoring_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.FraudScoring';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.FraudScoring - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.FraudScoring (1400 synthetic payments, 6 transaction features).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn logit, threshold chosen on the training cost curve, PR-AUC on the holdout.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
