program _192_Learn_PortfolioVaR;

{
  Learn demo 192 - portfolio value at risk with covariance risk contributions.
  Lazarus/FPC port.

  Chart: return distribution with VaR/CVaR markers, risk-contribution bars and
  the metric cards; all drawn by Z.DrawEngine into one TMRaster and presented
  by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _192_Learn_PortfolioVaR_preview.png   chart raster
    _192_Learn_PortfolioVaR_ui.png        whole-window capture
    _192_Learn_PortfolioVaR_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _192_Learn_PortfolioVaR_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _192_Learn_PortfolioVaR_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.PortfolioVaR';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.PortfolioVaR - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PortfolioVaR (500 days, 4 correlated assets, 1,000,000 notional).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: historical and Gaussian VaR/CVaR, w_i * Cov(r_i, r_p) / Var(r_p) risk split.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
