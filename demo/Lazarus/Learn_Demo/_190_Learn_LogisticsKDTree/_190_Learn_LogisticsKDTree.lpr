program _190_Learn_LogisticsKDTree;

{
  Learn demo 190 - city logistics with a KD-tree nearest-facility lookup.
  Lazarus/FPC port.

  Chart: facility map with delivery clusters, nearest-facility arrows and the
  brute-force validation table; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _190_Learn_LogisticsKDTree_preview.png   chart raster
    _190_Learn_LogisticsKDTree_ui.png        whole-window capture
    _190_Learn_LogisticsKDTree_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _190_Learn_LogisticsKDTree_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _190_Learn_LogisticsKDTree_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.LogisticsKDTree';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.LogisticsKDTree - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.LogisticsKDTree (96 facilities, 600 deliveries, 6 hubs).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.KDTree on an equirectangular projection, validated against Haversine.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
