program _202_Learn_SentimentClassifier;
{$APPTYPE GUI}
{
  Learn demo 202 - sentiment classifier.

  A labelled review corpus is vectorised with TF-IDF (fit on the training split
  only), a logistic model is trained and scored with accuracy, precision,
  recall, F1, AUC and Brier; the test set is also drawn as a score histogram
  with the decision threshold.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _202_Learn_SentimentClassifier_preview.png   chart raster
    _202_Learn_SentimentClassifier_ui.png        whole-window capture
    _202_Learn_SentimentClassifier_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _202_Learn_SentimentClassifier_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _202_Learn_SentimentClassifier_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.SentimentClassifier - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SentimentClassifier (synthetic labelled review corpus).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: TF-IDF logistic regression, training-only vocabulary and IDF.' + sLineBreak +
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
