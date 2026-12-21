program _182_Learn_CreditScoring;

{
  Learn demo 182 - credit default scoring with multinomial logistic regression.
  Lazarus/FPC port.

  Chart: default-probability distribution on the left, ROC curve with AUC and
  KS annotations on the right; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _182_Learn_CreditScoring_preview.png   chart raster
    _182_Learn_CreditScoring_ui.png        whole-window capture
    _182_Learn_CreditScoring_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _182_Learn_CreditScoring_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _182_Learn_CreditScoring_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.CreditScoring';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.CreditScoring - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.CreditScoring (800 synthetic applicants, 5-D default model).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn ltLogit, stratified 70/30 split, F1 operating point plus KS annotation.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
