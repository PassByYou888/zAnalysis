program _196_Learn_QualityInspection;

{
  Learn demo 196 - surface-defect inspection with HOG features and a linear SVM.
  Lazarus/FPC port.

  Chart: contact sheet of test parts with predicted labels, confusion matrix
  and accuracy cards; all drawn by Z.DrawEngine into one TMRaster and presented
  by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _196_Learn_QualityInspection_preview.png   chart raster
    _196_Learn_QualityInspection_ui.png        whole-window capture
    _196_Learn_QualityInspection_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _196_Learn_QualityInspection_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _196_Learn_QualityInspection_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.QualityInspection';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.QualityInspection - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.QualityInspection (synthetic parts: OK / Scratch / Stain).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: 6x6 HOG grid flattened to a spatial vector, one-vs-one linear SVM.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
