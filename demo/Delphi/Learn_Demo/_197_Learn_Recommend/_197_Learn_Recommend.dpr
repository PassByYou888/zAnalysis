program _197_Learn_Recommend;
{$APPTYPE GUI}
{
  Learn demo 197 - retail recommendation benchmark.

  A synthetic user/item rating matrix is built and four recommenders are scored
  on the same held-out interactions: item-based CF, user-based CF, SVD latent
  factors and a hybrid blend.  Hit rate, NDCG, the cold-start list and the rank
  of a brand new item are reported.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _197_Learn_Recommend_preview.png   chart raster
    _197_Learn_Recommend_ui.png        whole-window capture
    _197_Learn_Recommend_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _197_Learn_Recommend_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _197_Learn_Recommend_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.Recommend - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.Recommend (synthetic retail rating matrix).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: item-CF, user-CF, SVD and hybrid ranking on one held-out split.' + sLineBreak +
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
