program _185_Learn_FormulaLab;

{
  Learn demo 185 - visual formula fitting on top of Z.Learn.Formula.
  Lazarus/FPC port.

  Chart: data series with the fitted curve and a holdout validation card; all
  drawn by Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _185_Learn_FormulaLab_preview.png   chart raster
    _185_Learn_FormulaLab_ui.png        whole-window capture
    _185_Learn_FormulaLab_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _185_Learn_FormulaLab_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _185_Learn_FormulaLab_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.FormulaLab';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.FormulaLab - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.FormulaLab (24 sampled points, cubic fit with holdout).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.Formula ParseXYSeries / FitFormula / EvaluateFormulaSet.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
