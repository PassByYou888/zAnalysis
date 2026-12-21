program _187_Learn_GameDecisionTree;

{
  Learn demo 187 - RTS game AI decision tree.  Lazarus/FPC port.

  Chart: learned tree overview, tactical scene, policy comparison and the
  feature-importance bars; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _187_Learn_GameDecisionTree_preview.png   chart raster
    _187_Learn_GameDecisionTree_ui.png        whole-window capture
    _187_Learn_GameDecisionTree_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _187_Learn_GameDecisionTree_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _187_Learn_GameDecisionTree_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.GameDecisionTree';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.GameDecisionTree - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.GameDecisionTree (1800 tactical samples, 5 actions, CART tree).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.DecisionTree fit, leaf posterior blended with a tactical utility model,' + sLineBreak +
    '         four policies compared in 240 deterministic skirmishes.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
