program _179_Learn_AnomalyDetection;

{
  Learn demo 179 - One-Class SVM anomaly detection.  Lazarus/FPC port.

  Chart: test cloud coloured by outcome on the left, ROC and metric block on
  the right; both are drawn by Z.DrawEngine into one TMRaster and presented by
  the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _179_Learn_AnomalyDetection_preview.png   chart raster
    _179_Learn_AnomalyDetection_ui.png        whole-window capture
    _179_Learn_AnomalyDetection_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _179_Learn_AnomalyDetection_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _179_Learn_AnomalyDetection_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.AnomalyDetection';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.AnomalyDetection - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.AnomalyDetection (One-Class SVM on a 2-D sensor cloud).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.SVM TrainOneClassSVM (RBF), nu 0.05, gamma 0.60, rho recalibrated on held-out normals.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
