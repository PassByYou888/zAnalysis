program _183_Learn_DemandForecast;
{$APPTYPE GUI}
{
  Learn demo 183 - daily demand forecast.

  Two years of synthetic retail demand are fitted with an interpretable linear
  model over trend, weekly/annual harmonics, promo, holiday, weekend and
  temperature features; the chronological 540/190 split is compared against a
  seven-day lag baseline.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _183_Learn_DemandForecast_preview.png   chart raster
    _183_Learn_DemandForecast_ui.png        whole-window capture
    _183_Learn_DemandForecast_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _183_Learn_DemandForecast_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _183_Learn_DemandForecast_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.DemandForecast - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.DemandForecast (730 synthetic days, 540/190 split).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn linear regression over 12 calendar/weather features.' + sLineBreak +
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
