program _194_Learn_PricingElasticity;

{
  Learn demo 194 - price elasticity and the revenue-maximising price.
  Lazarus/FPC port.

  Chart: price/demand scatter with the fitted curve, revenue parabola with the
  closed-form vertex, and the assumption cards; all drawn by Z.DrawEngine into
  one TMRaster and presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _194_Learn_PricingElasticity_preview.png   chart raster
    _194_Learn_PricingElasticity_ui.png        whole-window capture
    _194_Learn_PricingElasticity_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _194_Learn_PricingElasticity_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _194_Learn_PricingElasticity_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.PricingElasticity';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.PricingElasticity - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PricingElasticity (56 price/demand observations).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.Formula quadratic demand fit, closed-form revenue vertex.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
