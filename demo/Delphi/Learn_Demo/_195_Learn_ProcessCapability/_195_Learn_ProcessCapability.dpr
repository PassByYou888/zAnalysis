program _195_Learn_ProcessCapability;
{$APPTYPE GUI}
{
  Learn demo 195 - process capability and SPC control chart.

  Measured part dimensions with a slow drift and two injected excursions are
  summarised with mean, overall/within sigma, Cp, Cpk, Ppk, expected PPM and
  3-sigma control limits; out-of-control points are marked.  Rendering goes
  through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _195_Learn_ProcessCapability_preview.png   chart raster
    _195_Learn_ProcessCapability_ui.png        whole-window capture
    _195_Learn_ProcessCapability_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _195_Learn_ProcessCapability_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _195_Learn_ProcessCapability_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.ProcessCapability - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ProcessCapability (synthetic part measurements with drift).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Cp / Cpk / Ppk, expected PPM and 3-sigma control limits.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild :=
    function(const Width, Height: Integer): TLearnCanvas
    begin
      Result := BuildDemoChart(Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := RunSelfTest;
    end;
  Form.Execute;
end.
