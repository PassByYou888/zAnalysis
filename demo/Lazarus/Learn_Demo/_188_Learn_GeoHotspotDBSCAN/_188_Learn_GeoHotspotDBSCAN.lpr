program _188_Learn_GeoHotspotDBSCAN;

{
  Learn demo 188 - geographic hotspot detection with DBSCAN.
  Lazarus/FPC port.

  Chart: projected point cloud coloured by cluster, epsilon-neighbourhood
  explanation and cluster table; all drawn by Z.DrawEngine into one TMRaster
  and presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _188_Learn_GeoHotspotDBSCAN_preview.png   chart raster
    _188_Learn_GeoHotspotDBSCAN_ui.png        whole-window capture
    _188_Learn_GeoHotspotDBSCAN_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _188_Learn_GeoHotspotDBSCAN_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _188_Learn_GeoHotspotDBSCAN_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.GeoHotspotDBSCAN';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.GeoHotspotDBSCAN - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.GeoHotspotDBSCAN (560 GPS points, 4 planted hotspots plus noise).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.DBSCAN, eps = 350 m in local metric coordinates, min points = 8.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
