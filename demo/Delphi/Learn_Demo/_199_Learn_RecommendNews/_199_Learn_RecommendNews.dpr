program _199_Learn_RecommendNews;
{$APPTYPE GUI}
{
  Learn demo 199 - news personalisation with a cold-start path.

  Synthetic reading events over a small article catalogue drive a TF-IDF content
  ranker and a popularity baseline; hit rate, NDCG and catalogue coverage are
  compared, and readers without history fall back to a cold-start list.
  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _199_Learn_RecommendNews_preview.png   chart raster
    _199_Learn_RecommendNews_ui.png        whole-window capture
    _199_Learn_RecommendNews_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _199_Learn_RecommendNews_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _199_Learn_RecommendNews_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.RecommendNews - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.RecommendNews (synthetic reading events over a small catalogue).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: TF-IDF content ranker against a popularity baseline, plus cold start.' + sLineBreak +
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
