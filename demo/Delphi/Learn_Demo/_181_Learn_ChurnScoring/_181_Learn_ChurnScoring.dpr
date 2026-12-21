program _181_Learn_ChurnScoring;
{$APPTYPE GUI}
{
  Learn demo 181 - subscription churn scoring.

  Propensity is not treatment: the page ranks test customers, fixes the contact
  budget at the top 20% and reports capture, precision, lift and save value.
  Every primitive goes through Z.DrawEngine; one FMX TImage shows the raster.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _181_Learn_ChurnScoring_preview.png   chart raster
    _181_Learn_ChurnScoring_ui.png        whole-window capture
    _181_Learn_ChurnScoring_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _181_Learn_ChurnScoring_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _181_Learn_ChurnScoring_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.ChurnScoring - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ChurnScoring (700 synthetic subscribers, 6 features).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn SVM propensity ranking, top-20% contact budget.' + sLineBreak +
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
