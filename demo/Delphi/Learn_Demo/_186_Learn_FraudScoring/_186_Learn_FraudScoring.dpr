program _186_Learn_FraudScoring;
{$APPTYPE GUI}
{
  Learn demo 186 - payment fraud scoring.

  Fraud is rare, so the page reports PR-AUC, recall at the alert budget and the
  dollar cost of missed fraud versus manual review.  The alert threshold is
  chosen on the training cost curve.  Rendering uses Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _186_Learn_FraudScoring_preview.png   chart raster
    _186_Learn_FraudScoring_ui.png        whole-window capture
    _186_Learn_FraudScoring_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _186_Learn_FraudScoring_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _186_Learn_FraudScoring_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.FraudScoring - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.FraudScoring (1400 synthetic card transactions).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn logit model, cost-optimal alert threshold, PR-AUC.' + sLineBreak +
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
