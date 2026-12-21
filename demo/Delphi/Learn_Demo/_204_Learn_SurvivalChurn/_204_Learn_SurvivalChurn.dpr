program _204_Learn_SurvivalChurn;
{$APPTYPE GUI}
{
  Learn demo 204 - survival analysis for churn.

  Three synthetic onboarding cohorts are tracked for twelve months; Kaplan-Meier
  curves, S3/S6/S12 retention and median lifetime are computed and the cohorts
  are compared with a log-rank test.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _204_Learn_SurvivalChurn_preview.png   chart raster
    _204_Learn_SurvivalChurn_ui.png        whole-window capture
    _204_Learn_SurvivalChurn_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _204_Learn_SurvivalChurn_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _204_Learn_SurvivalChurn_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.SurvivalChurn - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SurvivalChurn (3 synthetic cohorts, 12 months of retention).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Kaplan-Meier survival curves plus a log-rank comparison.' + sLineBreak +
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
