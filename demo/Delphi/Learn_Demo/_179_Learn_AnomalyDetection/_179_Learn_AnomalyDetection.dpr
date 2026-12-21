program _179_Learn_AnomalyDetection;
{$APPTYPE GUI}
{
  Learn demo 179 - one-class SVM anomaly detection.

  The page keeps the historical Learn geometry but every primitive goes through
  Z.DrawEngine (TLearnCanvas -> TMRaster); one FMX TImage shows the raster.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _179_Learn_AnomalyDetection_preview.png   chart raster
    _179_Learn_AnomalyDetection_ui.png        whole-window capture
    _179_Learn_AnomalyDetection_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _179_Learn_AnomalyDetection_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _179_Learn_AnomalyDetection_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.AnomalyDetection - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.AnomalyDetection (normal-only training cloud).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn.SVM one-class boundary, nu=0.05, gamma=0.60, ROC/AUC sweep.' + sLineBreak +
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
