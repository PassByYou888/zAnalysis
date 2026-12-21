program _191_Learn_MarketBasket;
{$APPTYPE GUI}
{
  Learn demo 191 - market basket rule mining.

  Synthetic grocery transactions with planted affinities are mined for
  association rules (support, confidence, lift) and the best rules drive the
  suggestion strip for a demo basket.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _191_Learn_MarketBasket_preview.png   chart raster
    _191_Learn_MarketBasket_ui.png        whole-window capture
    _191_Learn_MarketBasket_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _191_Learn_MarketBasket_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _191_Learn_MarketBasket_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.MarketBasket - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.MarketBasket (synthetic transactions, planted affinities).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: association rules with support, confidence and lift ranking.' + sLineBreak +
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
