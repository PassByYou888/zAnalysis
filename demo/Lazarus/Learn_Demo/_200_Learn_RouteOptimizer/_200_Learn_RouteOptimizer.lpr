program _200_Learn_RouteOptimizer;

{ Learn demo 200 - travelling-salesman route optimiser.  Lazarus/FPC port.

  Chart: nearest-neighbour tour versus the 2-opt tour on the same point set,
  improvement history and the metric cards; all drawn by Z.DrawEngine into one
  TMRaster and presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _200_Learn_RouteOptimizer_preview.png   chart raster
    _200_Learn_RouteOptimizer_ui.png        whole-window capture
    _200_Learn_RouteOptimizer_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _200_Learn_RouteOptimizer_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _200_Learn_RouteOptimizer_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.RouteOptimizer';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.RouteOptimizer - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.RouteOptimizer (14 stops, nearest neighbour plus 2-opt).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.TSP nearest-neighbour seed, 2-opt improvement passes.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
