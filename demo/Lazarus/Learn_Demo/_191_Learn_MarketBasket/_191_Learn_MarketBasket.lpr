program _191_Learn_MarketBasket;

{
  Learn demo 191 - market-basket association rules.
  Lazarus/FPC port.

  Chart: top rules by lift, item support bars and the interpretation panel; all
  drawn by Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _191_Learn_MarketBasket_preview.png   chart raster
    _191_Learn_MarketBasket_ui.png        whole-window capture
    _191_Learn_MarketBasket_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _191_Learn_MarketBasket_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _191_Learn_MarketBasket_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.MarketBasket';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.MarketBasket - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.MarketBasket (650 synthetic baskets, 14 items).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.AssociationRules, support / confidence / lift ranking.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
