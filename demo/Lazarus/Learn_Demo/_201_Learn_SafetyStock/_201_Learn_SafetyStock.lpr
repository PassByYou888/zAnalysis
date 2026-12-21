program _201_Learn_SafetyStock;

{ Learn demo 201 - safety stock, EOQ and reorder point.  Lazarus/FPC port.

  Chart: demand histogram against the service-level quantile, the cost
  trade-off curve and the planning cards; all drawn by Z.DrawEngine into one
  TMRaster and presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _201_Learn_SafetyStock_preview.png   chart raster
    _201_Learn_SafetyStock_ui.png        whole-window capture
    _201_Learn_SafetyStock_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _201_Learn_SafetyStock_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _201_Learn_SafetyStock_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.SafetyStock';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.SafetyStock - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SafetyStock (365 days of synthetic demand, 95% target service).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: empirical demand, normal z-quantile, safety stock + EOQ + reorder point.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
