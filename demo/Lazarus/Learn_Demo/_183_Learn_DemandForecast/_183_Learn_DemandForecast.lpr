program _183_Learn_DemandForecast;

{
  Learn demo 183 - retail demand forecast with an LBFGS linear model.
  Lazarus/FPC port.

  Chart: holdout actual versus forecast on the left, residual histogram and
  quality metrics on the right; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _183_Learn_DemandForecast_preview.png   chart raster
    _183_Learn_DemandForecast_ui.png        whole-window capture
    _183_Learn_DemandForecast_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _183_Learn_DemandForecast_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _183_Learn_DemandForecast_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.DemandForecast';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.DemandForecast - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.DemandForecast (730 synthetic days, 12 seasonal features).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn ltLBFGS regression, chronological 540/190 split, seasonal-naive baseline.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
