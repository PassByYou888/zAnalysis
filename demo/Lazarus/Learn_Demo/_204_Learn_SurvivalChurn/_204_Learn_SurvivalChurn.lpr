program _204_Learn_SurvivalChurn;

{ Learn demo 204 - survival analysis for subscription churn.  Lazarus/FPC port.

  Chart: Kaplan-Meier curves per cohort with censor marks, retention summary
  and the hazard reading; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _204_Learn_SurvivalChurn_preview.png   chart raster
    _204_Learn_SurvivalChurn_ui.png        whole-window capture
    _204_Learn_SurvivalChurn_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _204_Learn_SurvivalChurn_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _204_Learn_SurvivalChurn_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.SurvivalChurn';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.SurvivalChurn - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SurvivalChurn (3 cohorts x 120 users, 12 monthly periods).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.Survival Kaplan-Meier estimates with right censoring.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
