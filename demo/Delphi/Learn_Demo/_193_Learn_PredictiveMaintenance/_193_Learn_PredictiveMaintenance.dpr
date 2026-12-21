program _193_Learn_PredictiveMaintenance;
{$APPTYPE GUI}
{
  Learn demo 193 - predictive maintenance regression.

  Machine telemetry (vibration, temperature, runtime, load) is generated with a
  known remaining-useful-life trend; a regression model is trained on the early
  split and scored on the held-out split (MAE, RMSE, R2).  Rendering goes
  through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _193_Learn_PredictiveMaintenance_preview.png   chart raster
    _193_Learn_PredictiveMaintenance_ui.png        whole-window capture
    _193_Learn_PredictiveMaintenance_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _193_Learn_PredictiveMaintenance_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _193_Learn_PredictiveMaintenance_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.PredictiveMaintenance - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PredictiveMaintenance (320 synthetic machine records).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: regression on telemetry with a held-out MAE / RMSE / R2 report.' + sLineBreak +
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
