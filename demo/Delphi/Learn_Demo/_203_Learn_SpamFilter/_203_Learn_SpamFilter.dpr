program _203_Learn_SpamFilter;
{$APPTYPE GUI}
{
  Learn demo 203 - naive Bayes spam filter.

  A labelled mail corpus is tokenised, the vocabulary is built from the training
  split, a multinomial naive Bayes model is fitted and the held-out mails are
  scored: confusion counts, accuracy, precision, recall, F1 and the strongest
  spam tokens.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _203_Learn_SpamFilter_preview.png   chart raster
    _203_Learn_SpamFilter_ui.png        whole-window capture
    _203_Learn_SpamFilter_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _203_Learn_SpamFilter_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _203_Learn_SpamFilter_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.SpamFilter - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SpamFilter (180 training mails, 60 test mails).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: multinomial naive Bayes over a training-only vocabulary.' + sLineBreak +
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
