program _195_Learn_ProcessCapability;

{
  Learn demo 195 - process capability (Cp/Cpk/Pp/Ppk).  Lazarus/FPC port.

  Chart: measurement distribution against the spec limits, run chart and the
  capability cards; all drawn by Z.DrawEngine into one TMRaster and presented
  by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _195_Learn_ProcessCapability_preview.png   chart raster
    _195_Learn_ProcessCapability_ui.png        whole-window capture
    _195_Learn_ProcessCapability_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _195_Learn_ProcessCapability_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _195_Learn_ProcessCapability_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.ProcessCapability';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.ProcessCapability - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ProcessCapability (240 parts, LSL 9.40 / target 10.00 / USL 10.60).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: within and overall sigma, normal-tail expected PPM, Cp/Cpk/Pp/Ppk.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
