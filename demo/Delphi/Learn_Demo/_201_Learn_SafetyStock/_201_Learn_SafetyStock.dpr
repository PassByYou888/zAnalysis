program _201_Learn_SafetyStock;
{$APPTYPE GUI}
{
  Learn demo 201 - safety stock and reorder point.

  A daily demand series with trend and seasonality is summarised (mean, sigma),
  then a 95 percent service level with a 7 day lead time gives the z value, the
  safety stock, the economic order quantity, the reorder point and the fill rate
  back-test.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _201_Learn_SafetyStock_preview.png   chart raster
    _201_Learn_SafetyStock_ui.png        whole-window capture
    _201_Learn_SafetyStock_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _201_Learn_SafetyStock_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _201_Learn_SafetyStock_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.SafetyStock - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SafetyStock (synthetic daily demand with seasonality).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: z-based safety stock, EOQ, reorder point and fill-rate back-test.' + sLineBreak +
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
