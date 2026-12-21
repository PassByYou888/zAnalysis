program _194_Learn_PricingElasticity;
{$APPTYPE GUI}
{
  Learn demo 194 - price elasticity and revenue optimum.

  Synthetic price/units observations are fitted with a log-log demand curve; the
  point elasticity, the revenue-maximising price and the resulting uplift are
  derived and cross-checked against direct formula evaluation.  Rendering goes
  through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _194_Learn_PricingElasticity_preview.png   chart raster
    _194_Learn_PricingElasticity_ui.png        whole-window capture
    _194_Learn_PricingElasticity_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _194_Learn_PricingElasticity_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _194_Learn_PricingElasticity_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.PricingElasticity - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PricingElasticity (synthetic price/units observations).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: log-log demand fit, point elasticity, revenue optimum.' + sLineBreak +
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
