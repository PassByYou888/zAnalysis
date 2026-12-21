program _202_Learn_SentimentClassifier;

{ Learn demo 202 - TF-IDF sentiment classifier.  Lazarus/FPC port.

  Chart: vocabulary and document-length overview, the confusion matrix and the
  scored examples; all drawn by Z.DrawEngine into one TMRaster and presented by
  the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _202_Learn_SentimentClassifier_preview.png   chart raster
    _202_Learn_SentimentClassifier_ui.png        whole-window capture
    _202_Learn_SentimentClassifier_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _202_Learn_SentimentClassifier_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _202_Learn_SentimentClassifier_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.SentimentClassifier';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.SentimentClassifier - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SentimentClassifier (800 synthetic reviews, TF-IDF + logistic loss).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: sublinear TF, smooth IDF, L2 rows, Z.Learn logistic regression.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
