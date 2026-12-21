program _193_Learn_PredictiveMaintenance;

{
  Learn demo 193 - predictive maintenance with remaining-useful-life regression.
  Lazarus/FPC port.

  Chart: predicted versus actual RUL scatter, residual trend and the metric
  cards; all drawn by Z.DrawEngine into one TMRaster and presented by the
  OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _193_Learn_PredictiveMaintenance_preview.png   chart raster
    _193_Learn_PredictiveMaintenance_ui.png        whole-window capture
    _193_Learn_PredictiveMaintenance_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _193_Learn_PredictiveMaintenance_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _193_Learn_PredictiveMaintenance_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.PredictiveMaintenance';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.PredictiveMaintenance - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PredictiveMaintenance (vibration / temperature / load -> RUL).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn regression on a chronological 75/25 split (no lifetime leakage).' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
