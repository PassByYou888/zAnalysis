program _203_Learn_SpamFilter;

{ Learn demo 203 - naive Bayes spam filter.  Lazarus/FPC port.

  Chart: token evidence per class, the confusion matrix and scored message
  examples; all drawn by Z.DrawEngine into one TMRaster and presented by the
  OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _203_Learn_SpamFilter_preview.png   chart raster
    _203_Learn_SpamFilter_ui.png        whole-window capture
    _203_Learn_SpamFilter_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _203_Learn_SpamFilter_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _203_Learn_SpamFilter_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.SpamFilter';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.SpamFilter - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SpamFilter (180 training and 60 test messages).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.TextBayes multinomial naive Bayes with token evidence ranking.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
