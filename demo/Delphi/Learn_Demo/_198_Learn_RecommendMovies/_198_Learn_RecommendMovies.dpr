program _198_Learn_RecommendMovies;
{$APPTYPE GUI}
{
  Learn demo 198 - movie recommender.

  A synthetic movie rating matrix is scored with item-based CF, SVD latent
  factors and a popularity blend; a user profile gets a top list, similar titles
  and a cold-start list, and a brand new title is ranked.  Rendering goes
  through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _198_Learn_RecommendMovies_preview.png   chart raster
    _198_Learn_RecommendMovies_ui.png        whole-window capture
    _198_Learn_RecommendMovies_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _198_Learn_RecommendMovies_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _198_Learn_RecommendMovies_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.RecommendMovies - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.RecommendMovies (synthetic movie rating matrix).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: item-CF, SVD factors and popularity blend on one held-out split.' + sLineBreak +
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
